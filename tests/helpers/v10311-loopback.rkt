#lang racket/base

;; tests/helpers/v10311-loopback.rkt — W11 loopback peer
;;
;; A deterministic loopback peer for the PRODUCTION controlled provider path.
;; It speaks the OpenAI-compatible streaming wire protocol, echoes the strict
;; q-side request id committed by the campaign permit, and serves the frozen
;; coding-task scripts as SSE tool-call frames. Fault modes exercise real
;; adapter/accounting failure paths without any credential or remote endpoint.

(require json
         racket/list
         racket/port
         racket/string
         racket/tcp
         (only-in "../../benchmarks/eval/campaign-accounting.rkt" current-campaign-permit-hook)
         (only-in "../../benchmarks/mission/missions.rkt" mission-spec-script)
         (only-in "../../benchmarks/eval/coding.rkt" lookup-coding-task coding-task-spec))

(provide call-with-v10311-loopback)

(define model-name "glm-5.3-flash")

(define (task-key body)
  (define text (with-output-to-string (lambda () (write body))))
  (cond
    [(string-contains? text "r13-multifile-interface") 'r13-multi-file]
    [(string-contains? text "r13-debug-two-causes") 'r13-debug]
    [(string-contains? text "r13-recovery-partial") 'r13-recovery]
    [(string-contains? text "r13-tool-families-search") 'r13-tool-families]
    [(or (string-contains? text "service-port") (string-contains? text "default-port"))
     'interface-change]
    [(or (string-contains? text "sum-of-squares") (string-contains? text "test-stats")) 'test-fix]
    [(or (string-contains? text "word-count") (string-contains? text "checks/smoke"))
     'partial-recovery]
    [else 'interface-change]))

(define (task-turns key)
  ((mission-spec-script (coding-task-spec (lookup-coding-task key)))
   (build-path (find-system-path 'temp-dir) "w11-loopback-project")))

(define (turn-usage turn)
  (for/first ([item (in-list turn)]
              #:when (and (pair? item) (eq? (car item) 'usage)))
    (cadr item)))

(define (default-usage turn)
  (define u (or (turn-usage turn) (hasheq 'inputTokens 120 'outputTokens 20)))
  (hasheq 'prompt_tokens
          (hash-ref u 'inputTokens 120)
          'completion_tokens
          (hash-ref u 'outputTokens 20)
          'inputTokens
          (hash-ref u 'inputTokens 120)
          'outputTokens
          (hash-ref u 'outputTokens 20)))

(define (sse-frame jsexpr)
  (bytes-append #"data: " (jsexpr->bytes jsexpr) #"\n\n"))

(define done-frame (bytes-append #"data: [DONE]\n\n"))

;; Indexed OpenAI tool-call deltas. Multiple calls per frame, fragmented
;; arguments and interleaved indices are all legitimate wire shapes; malformed
;; or conflicting batches are injected as explicit fault streams.
(define (tool-call-frame rid deltas)
  (hasheq
   'id
   rid
   'model
   model-name
   'choices
   (list
    (hasheq 'index 0 'finish_reason 'null 'delta (hasheq 'role "assistant" 'tool_calls deltas)))))

(define (split-arguments s)
  (define n (max 1 (quotient (string-length s) 6)))
  (let loop ([rest s]
             [acc '()])
    (cond
      [(zero? (string-length rest)) (reverse acc)]
      [(<= (string-length rest) n) (reverse (cons rest acc))]
      [else (loop (substring rest n) (cons (substring rest 0 n) acc))])))

(define (tool-call-frames turn rid #:stream-mode [stream-mode 'indexed])
  (define text
    (string-join (for/list ([item (in-list turn)]
                            #:when (and (pair? item) (eq? (car item) 'text)))
                   (cadr item))
                 ""))
  (define text-frame
    (hasheq
     'id
     rid
     'model
     model-name
     'choices
     (list (hasheq 'index 0 'finish_reason 'null 'delta (hasheq 'role "assistant" 'content text)))))
  (define calls
    (append* (for/list ([item (in-list turn)]
                        #:when (and (pair? item) (eq? (car item) 'tools)))
               (for/list ([tc (in-list (cadr item))]
                          [i (in-naturals)])
                 (list i (car tc) (jsexpr->string (cadr tc)))))))
  (define (one-delta idx name args [id #f])
    (hasheq 'index
            idx
            'id
            (or id (format "~a-~a" rid idx))
            'type
            "function"
            'function
            (hasheq 'name name 'arguments args)))
  (define call-frames
    (case stream-mode
      [(multi-frame)
       (if (null? calls)
           '()
           (list (tool-call-frame rid
                                  (for/list ([c (in-list calls)])
                                    (one-delta (car c) (cadr c) (caddr c))))))]
      [(fragmented-interleaved)
       (define per-call
         (for/list ([c (in-list calls)])
           (for/list ([frag (in-list (split-arguments (caddr c)))]
                      [j (in-naturals)])
             (one-delta (car c)
                        (if (zero? j)
                            (cadr c)
                            "")
                        frag
                        (if (zero? j)
                            (format "~a-~a" rid (car c))
                            "")))))
       (define steps (apply max 0 (map length per-call)))
       (for/list ([step (in-range steps)])
         (define deltas
           (for/list ([seq (in-list per-call)]
                      #:when (< step (length seq)))
             (list-ref seq step)))
         (tool-call-frame rid deltas))]
      [(malformed-batch)
       (list (tool-call-frame rid
                              (list (hasheq 'id
                                            (format "~a-0" rid)
                                            'type
                                            "function"
                                            'function
                                            (hasheq 'name "read" 'arguments "{}")))))]
      [(conflict-batch)
       (for/list ([id (in-list (list (format "~a-0" rid) (format "~a-conflict" rid)))])
         (tool-call-frame rid (list (one-delta 0 "read" "{}" id))))]
      [(incomplete-batch)
       (if (null? calls)
           '()
           (list (tool-call-frame
                  rid
                  (list (one-delta (car (car calls)) (cadr (car calls)) "not-json")))))]
      [(unbounded-batch)
       (list (tool-call-frame rid
                              (for/list ([i (in-range 65)])
                                (one-delta i "read" "{}"))))]
      [else
       (for/list ([c (in-list calls)])
         (tool-call-frame rid (list (one-delta (car c) (cadr c) (caddr c)))))]))
  (append (list text-frame) call-frames))

(define (final-frame rid turn #:usage [usage (default-usage turn)])
  (define finish
    (if (for/or ([i (in-list turn)])
          (and (pair? i) (eq? (car i) 'tools)))
        "tool_calls"
        "stop"))
  (hasheq 'id
          rid
          'model
          model-name
          'choices
          (list (hasheq 'index 0 'finish_reason finish 'delta (hasheq 'role "assistant" 'content "")))
          'usage
          usage))

(define (read-request in)
  (define header-lines
    (let loop ([acc '()])
      (define line (read-bytes-line in 'any))
      (cond
        [(eof-object? line) (reverse acc)]
        [(zero? (bytes-length line)) (reverse acc)]
        [else (loop (cons line acc))])))
  (define len
    (for/first ([line (in-list header-lines)]
                #:when (regexp-match? #px#"(?i:^content-length:)" line))
      (define m (regexp-match #px#"(?i:^content-length:[ \t]*([0-9]+))" line))
      (and m (string->number (bytes->string/utf-8 (cadr m))))))
  (define body-bytes
    (if len
        (let ([b (make-bytes len)])
          (read-bytes! b in)
          b)
        #""))
  (values body-bytes (bytes->jsexpr body-bytes)))

;; Exact wire slice of a top-level serialized JSON array in the received
;; request body (no re-serialization by the loopback peer).
(define (array-wire-bytes body-bytes field)
  (define m
    (regexp-match-positions (byte-regexp (string->bytes/utf-8 (format "\"~a\":[ \\t]*\\[" field)))
                            body-bytes))
  (if (not m)
      #""
      (let ([start (sub1 (cdar m))])
        (let loop ([i (add1 start)]
                   [depth 1]
                   [in-string? #f]
                   [escape? #f])
          (cond
            [(>= i (bytes-length body-bytes)) (subbytes body-bytes start i)]
            [else
             (define b (bytes-ref body-bytes i))
             (cond
               [in-string?
                (cond
                  [escape? (loop (add1 i) depth #t #f)]
                  [(equal? b (char->integer #\\)) (loop (add1 i) depth #t #t)]
                  [(equal? b (char->integer #\")) (loop (add1 i) depth #f #f)]
                  [else (loop (add1 i) depth #t #f)])]
               [(equal? b (char->integer #\")) (loop (add1 i) depth #t #f)]
               [(equal? b (char->integer #\[)) (loop (add1 i) (add1 depth) #f #f)]
               [(equal? b (char->integer #\]))
                (if (= depth 1)
                    (subbytes body-bytes start (add1 i))
                    (loop (add1 i) (sub1 depth) #f #f))]
               [else (loop (add1 i) depth #f #f)])])))))

(define (write-response out
                        rid
                        body-bytes
                        #:status [status "200 OK"]
                        #:extra-headers [extra-headers '()])
  (display (format (string-append "HTTP/1.1 ~a\r\nContent-Type: text/event-stream\r\n"
                                  "Cache-Control: no-cache\r\nX-Request-Id: ~a\r\n"
                                  "Content-Length: ~a\r\nConnection: close\r\n~a\r\n")
                   status
                   rid
                   (bytes-length body-bytes)
                   (apply string-append (map (lambda (h) (format "~a\r\n" h)) extra-headers)))
           out)
  (write-bytes body-bytes out)
  (flush-output out))

(define (take-request-id! id-box)
  (let loop ([attempts 0])
    (define ids (unbox id-box))
    (cond
      [(pair? ids)
       (begin0 (car ids)
         (set-box! id-box (cdr ids)))]
      [(> attempts 500) "loopback-request"]
      [else
       (sleep 0.01)
       (loop (add1 attempts))])))

(define (serve-request in
                       out
                       request-number
                       state
                       faults
                       count-box
                       id-box
                       stream-mode
                       [usage-sequence #f]
                       [wire-log-box #f]
                       [delay-ms 0]
                       [reply-at #f])
  (when (positive? delay-ms)
    (sleep (/ delay-ms 1000.0)))
  (define-values (body-bytes body) (read-request in))
  (when (box? wire-log-box)
    (define tools (hash-ref body 'tools '()))
    (define tools-wire (array-wire-bytes body-bytes "tools"))
    (define messages-wire (array-wire-bytes body-bytes "messages"))
    (define tool-names
      (sort (for/list ([t (in-list tools)])
              (define fn (hash-ref t 'function t))
              (hash-ref fn 'name "unknown"))
            string<?))
    (set-box! wire-log-box
              (cons (hasheq 'request-bytes
                            (bytes-length body-bytes)
                            'tool-count
                            (length tools)
                            'tool-names
                            tool-names
                            'tools-bytes
                            (for/sum ([t (in-list tools)]) (bytes-length (jsexpr->bytes t)))
                            'tools-array-bytes
                            (bytes-length tools-wire)
                            'messages-array-bytes
                            (bytes-length messages-wire))
                    (unbox wire-log-box))))
  (define rid (take-request-id! id-box))
  (set-box! count-box (add1 (unbox count-box)))
  ;; A scripted reply supplies both the turn and the native usage object,
  ;; including optional reasoning details. Do not seed the default project.
  (define-values (turn native-usage next-state)
    (cond
      [reply-at
       (define-values (turn usage) (reply-at request-number))
       (values turn usage state)]
      [else
       (define key (task-key body))
       (define turns (task-turns key))
       (define idx (hash-ref state key 0))
       (values (list-ref turns (modulo idx (length turns))) #f (hash-set state key (add1 idx)))]))
  (define fault (hash-ref faults request-number #f))
  (define effective-mode
    (if (memq fault '(malformed-batch conflict-batch incomplete-batch unbounded-batch))
        fault
        stream-mode))
  ;; W14: optional deterministic usage sequence reproduces r7's growing
  ;; input-token history offline without any credential or remote peer.
  (define usage
    (if usage-sequence
        (let ([pair (list-ref usage-sequence
                              (min (sub1 request-number) (sub1 (length usage-sequence))))])
          (hasheq 'prompt_tokens
                  (car pair)
                  'completion_tokens
                  (cadr pair)
                  'inputTokens
                  (car pair)
                  'outputTokens
                  (cadr pair)))
        (or native-usage (default-usage turn))))
  (define frames
    (append (map sse-frame
                 (append (tool-call-frames turn rid #:stream-mode effective-mode)
                         (list (final-frame rid turn #:usage usage))))
            (list done-frame)))
  (cond
    [(eq? fault 'http-401) (write-response out rid #"{}" #:status "401 Unauthorized")]
    [(eq? fault 'http-500)
     (write-response out
                     rid
                     (jsexpr->bytes (hasheq 'error (hasheq 'message "loopback injected 500")))
                     #:status "500 Internal Server Error")]
    [(eq? fault 'http-429)
     (write-response out
                     rid
                     (jsexpr->bytes (hasheq 'error
                                            (hasheq 'code
                                                    "concurrency_limit_exceeded"
                                                    'message
                                                    "raw provider text must never be retained")))
                     #:status "429 Too Many Requests"
                     #:extra-headers '("Retry-After: 17" "x-ratelimit-remaining: 0"))]
    [(eq? fault 'http-429-missing-metadata)
     (write-response out rid #"" #:status "429 Too Many Requests")]
    [(eq? fault 'http-429-malformed)
     (write-response out
                     rid
                     #"not-json-secret"
                     #:status "429 Too Many Requests"
                     #:extra-headers '("Retry-After: garbage" "x-ratelimit-remaining: remaining"))]
    [(eq? fault 'timeout)
     ;; A stalled peer that never produces a stream terminator: the adapter
     ;; must fail closed rather than wait forever or invent usage.
     (sleep 3)
     (void)]
    [(eq? fault 'malformed) (write-response out rid #"data: {not-json}\n\n")]
    [(eq? fault 'incomplete) (write-response out rid (bytes-append (first frames)))]
    [(eq? fault 'missing-usage)
     (write-response out
                     rid
                     (bytes-append (sse-frame (final-frame rid turn #:usage (hasheq))) done-frame))]
    [(eq? fault 'identity-mismatch)
     (write-response out
                     rid
                     (apply bytes-append
                            (map (lambda (j) (sse-frame (hash-set j 'model "not-the-pinned-model")))
                                 (append (tool-call-frames turn rid #:stream-mode effective-mode)
                                         (list (final-frame rid turn))))
                            done-frame))]
    [(eq? fault 'bad-usage)
     (write-response out
                     rid
                     (bytes-append (sse-frame (final-frame rid
                                                           turn
                                                           #:usage (hasheq 'prompt_tokens
                                                                           50000
                                                                           'completion_tokens
                                                                           20000
                                                                           'inputTokens
                                                                           50000
                                                                           'outputTokens
                                                                           20000)))
                                   done-frame))]
    [else (write-response out rid (apply bytes-append frames))])
  next-state)

(define (call-with-v10311-loopback proc
                                   #:faults [faults (hasheq)]
                                   #:count-box [count-box (box 0)]
                                   #:id-box [id-box (box '())]
                                   #:stream-mode [stream-mode 'indexed]
                                   #:usage-sequence [usage-sequence #f]
                                   #:wire-log-box [wire-log-box #f]
                                   #:per-request-delay-ms [delay-ms 0]
                                   #:reply-at [reply-at #f])
  (define listener (tcp-listen 0 16 #t "127.0.0.1"))
  (define port
    (call-with-values (lambda () (tcp-addresses listener #t))
                      (lambda (local-address local-port _peer-address _peer-port) local-port)))
  (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
  (define stop (box #f))
  (define state-box (box (hasheq)))
  (define request-box (box 0))
  (define server
    (thread (lambda ()
              (let loop ()
                (when (not (unbox stop))
                  (with-handlers ([exn? void])
                    (define-values (in out) (tcp-accept listener))
                    (set-box! request-box (add1 (unbox request-box)))
                    (set-box! state-box
                              (serve-request in
                                             out
                                             (unbox request-box)
                                             (unbox state-box)
                                             faults
                                             count-box
                                             id-box
                                             stream-mode
                                             usage-sequence
                                             wire-log-box
                                             delay-ms
                                             reply-at))
                    (close-output-port out)
                    (close-input-port in))
                  (loop))))))
  (dynamic-wind void
                (lambda ()
                  ;; The permit precedes the HTTP send. Even a rehearsal that
                  ;; installs no observer should echo the actual request id,
                  ;; not stall for a synthetic fallback id on every request.
                  (define (capture id)
                    (set-box! id-box (list id)))
                  (parameterize ([current-campaign-permit-hook (or (current-campaign-permit-hook)
                                                                   (and (null? (unbox id-box))
                                                                        capture))])
                    (proc endpoint)))
                (lambda ()
                  (set-box! stop #t)
                  (with-handlers ([exn? void])
                    (tcp-close listener))
                  (with-handlers ([exn? void])
                    (kill-thread server)))))
