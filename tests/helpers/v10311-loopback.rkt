#lang racket/base

;; tests/helpers/v10311-loopback.rkt — v1.03.11 W11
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
         (only-in "../../benchmarks/mission/missions.rkt" mission-spec-script)
         (only-in "../../benchmarks/eval/coding.rkt" lookup-coding-task coding-task-spec))

(provide call-with-v10311-loopback)

(define model-name "glm-5.3-flash")

(define (task-key body)
  (define text (with-output-to-string (lambda () (write body))))
  (cond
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

;; One OpenAI tool-call delta per frame: the strict adapter rejects a frame
;; carrying more than one tool delta.
(define (tool-call-frames turn rid)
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
                 (hasheq 'index
                         0
                         'id
                         (format "~a-~a" rid i)
                         'type
                         "function"
                         'function
                         (hasheq 'name (car tc) 'arguments (jsexpr->string (cadr tc))))))))
  (append (list text-frame)
          (for/list ([call (in-list calls)])
            (hasheq 'id
                    rid
                    'model
                    model-name
                    'choices
                    (list (hasheq 'index
                                  0
                                  'finish_reason
                                  'null
                                  'delta
                                  (hasheq 'role "assistant" 'tool_calls (list call))))))))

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
  (bytes->jsexpr body-bytes))

(define (write-response out rid body-bytes #:status [status "200 OK"])
  (display
   (format
    "HTTP/1.1 ~a\r\nContent-Type: text/event-stream\r\nCache-Control: no-cache\r\nX-Request-Id: ~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n"
    status
    rid
    (bytes-length body-bytes))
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

(define (serve-request in out request-number state faults count-box id-box)
  (define body (read-request in))
  (define rid (take-request-id! id-box))
  (set-box! count-box (add1 (unbox count-box)))
  (define key (task-key body))
  (define turns (task-turns key))
  (define idx (hash-ref state key 0))
  (define turn (list-ref turns (modulo idx (length turns))))
  (define fault (hash-ref faults request-number #f))
  (define next-state (hash-set state key (add1 idx)))
  (define frames
    (append (map sse-frame (append (tool-call-frames turn rid) (list (final-frame rid turn))))
            (list done-frame)))
  (cond
    [(eq? fault 'http-500)
     (write-response out
                     rid
                     (jsexpr->bytes (hasheq 'error (hasheq 'message "loopback injected 500")))
                     #:status "500 Internal Server Error")]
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
                                 (append (tool-call-frames turn rid) (list (final-frame rid turn))))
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
                                   #:id-box [id-box (box '())])
  (define listener (tcp-listen 0 16 #t "127.0.0.1"))
  (define port
    (call-with-values (lambda () (tcp-addresses listener #t))
                      (lambda (local-address local-port _peer-address _peer-port) local-port)))
  (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
  (define stop (box #f))
  (define state-box (box (hasheq)))
  (define request-box (box 0))
  (define server
    (thread
     (lambda ()
       (let loop ()
         (when (not (unbox stop))
           (with-handlers ([exn? void])
             (define-values (in out) (tcp-accept listener))
             (set-box! request-box (add1 (unbox request-box)))
             (set-box!
              state-box
              (serve-request in out (unbox request-box) (unbox state-box) faults count-box id-box))
             (close-output-port out)
             (close-input-port in))
           (loop))))))
  (dynamic-wind void
                (lambda () (proc endpoint))
                (lambda ()
                  (set-box! stop #t)
                  (with-handlers ([exn? void])
                    (tcp-close listener))
                  (with-handlers ([exn? void])
                    (kill-thread server)))))
