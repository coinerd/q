;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         json
         "../benchmarks/eval/campaign-accounting.rkt")

(define (fixture proc)
  (define d (make-temporary-file "q-authority~a" 'directory))
  (file-or-directory-permissions d #o700)
  (dynamic-wind void
                (lambda ()
                  (initialize-campaign! d)
                  (proc d))
                (lambda () (delete-directory/files d))))
(define (rows d)
  (hash-ref (campaign-state d) 'attempts))
(define (request dispatch [purpose 'task] [n 100] [m 10])
  (dispatch purpose n m (lambda () (values 'ok (hasheq 'inputTokens n 'outputTokens m)))))
(define (blocked d)
  (define original (campaign-state d))
  (define entered 0)
  (for ([arm '(B T)])
    (check-exn exn:fail?
               (lambda () (call-with-campaign-arm d arm (lambda (_) (set! entered (add1 entered))))))
    (check-equal? entered 0)
    (check-exn exn:fail? (lambda () (initialize-campaign! d)))
    (check-equal? (campaign-state d) original)))
(test-case "a final reasoning subset is counted once; ambiguous or additional charges stay pending"
  (define u (hasheq 'prompt_tokens 40 'completion_tokens 12 'total_tokens 52))
  (define (details n)
    (hash-set u 'completion_tokens_details (hasheq 'reasoning_tokens n)))
  (for ([usage (list (details 10)
                     (details 13)
                     (details -1)
                     (details 0.5)
                     (hash-set u 'reasoning_tokens 3)
                     (hash-remove (details 5) 'total_tokens))]
        [ok? '(#t #f #f #f #f #f)])
    (fixture (lambda (d)
               (define (go)
                 (call-with-campaign-arm d
                                         'B
                                         (lambda (dispatch)
                                           (dispatch 'retry 100 20 (lambda () (values 'ok usage))))))
               (if ok?
                   (check-not-exn go)
                   (check-exn exn:fail? go))
               (define row (first (rows d)))
               (check-equal? (hash-ref row 'actual) (and ok? '(40 12)))
               (check-equal? (hash-ref row 'reasoning-tokens #f) (and ok? 10))
               (define totals (campaign-totals (campaign-state d)))
               (check-equal? (hash-ref totals 'retries) 1)
               (check-equal? (hash-ref totals 'output-tokens) (if ok? 12 20))
               (unless ok?
                 (blocked d))))))

(test-case "a result persistence failure cannot authorize the next arm or replay the first"
  (fixture (lambda (d)
             (check-exn exn:fail?
                        (lambda ()
                          (call-with-campaign-arm d
                                                  'B
                                                  (lambda (dispatch)
                                                    (request dispatch)
                                                    (hasheq 'not-json (void))))))
             (check-equal? (hash-ref (first (rows d)) 'actual) '(100 10))
             (blocked d))))

(require "../llm/model.rkt"
         "../llm/provider.rkt"
         "../llm/openai-compatible.rkt")

;; Physical HTTP, but only to an ephemeral local fixture. No credential lookup,
;; nonlocal address, provider or historical campaign configuration.
(define (exercise-stream d
                         trace
                         [fault #f]
                         #:max-tokens [max-tokens 20]
                         #:capture-error? [capture-error? #f])
  (define cust (make-custodian))
  (define cancel? (memq fault '(setup lazy)))
  (define owner (box #f))
  (define closed (make-semaphore))
  (define (interrupt!)
    (break-thread (unbox owner)))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 1 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define wire? (memq fault '(wire setup)))
       (define endpoint (format "http://127.0.0.1:~a/~a" port (if wire? "api/coding/paas/v4" "v1")))
       (define captured (box #f))
       (thread
        (lambda ()
          (define-values (in out) (tcp-accept listener))
          (define bytes
            (let loop ([n 0])
              (define h (read-line in 'any))
              (match (regexp-match #px"(?i:^Content-Length: *([0-9]+))" h)
                [(list _ v) (loop (string->number v))]
                [_
                 (if (equal? h "")
                     (read-bytes n in)
                     (loop n))])))
          (set-box! captured (list (rows d) (bytes->jsexpr bytes)))
          (cond
            [(eq? fault 'setup) (interrupt!)]
            [else
             (display
              "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nX-Request-ID: private-id\r\n"
              out)
             (when (eq? fault 'header)
               (display "X-Request-ID: bad id\r\n" out))
             (display "\r\n" out)
             (for ([event trace])
               (fprintf out
                        "data: ~a\n\n"
                        (if (symbol? event)
                            "[DONE]"
                            (jsexpr->string event)))
               ;; Cooperatively yield between frames so a large fragmented
               ;; stream cannot starve the parser thread into its idle window.
               (flush-output out)
               (sync/timeout 0.0001 never-evt))
             (flush-output out)])
          (when cancel?
            (when (eof-object? (read-byte in))
              (semaphore-post closed)))
          (close-output-port out)
          (close-input-port in)))
       (define adapter
         (make-openai-compatible-provider
          (hash 'api-key "dummy" 'base-url endpoint 'model "wrong-default")
          #:strict-stream? #t))
       (define req
         (make-model-request '() '() (hasheq 'model "glm-5.3-flash" 'max-tokens max-tokens)))
       (define (start)
         (set-box! owner (current-thread))
         (define next (provider-stream adapter req))
         (if (eq? fault 'lazy)
             (lambda ()
               (begin0 (next)
                 (interrupt!)))
             next))
       (define result
         (with-handlers ([exn:break? (lambda (_) 'cancelled)]
                         [exn:fail? (lambda (e)
                                      (if capture-error?
                                          (list #f (exn-message e))
                                          #f))])
           (call-with-campaign-arm
            d
            'B
            (lambda (dispatch)
              (set-box! owner (current-thread))
              (if wire?
                  (dispatch 'retry 'remaining max-tokens req #:stream-endpoint endpoint)
                  (dispatch 'retry 100 max-tokens start #:stream-endpoint endpoint))))))
       (when cancel?
         (check-equal? result 'cancelled)
         (check-not-false (sync/timeout 2 closed)))
       (check-not-false (unbox captured))
       (match-define (list (list ticket) body) (unbox captured))
       (check-equal? (hash-ref ticket 'reserved)
                     (if wire?
                         (list 110000 max-tokens)
                         (list 100 max-tokens)))
       (check-false (hash-ref ticket 'actual))
       (check-equal? (hash-ref body 'model) "glm-5.3-flash")
       (check-equal? (hash-ref body 'max_tokens) max-tokens)
       (check-true (hash-ref body 'stream))
       (check-true (hash-ref (hash-ref body 'stream_options) 'include_usage))
       (check-false (hash-has-key? body 'reasoning))
       result))
   (lambda () (custodian-shutdown-all cust))))

(test-case "meter a strict loopback stream until DONE; mismatched, partial and uncertain attempts stay reserved"
  (define first-frame (hasheq 'model "glm-5.3-flash" 'id "private-response" 'usage 'null))
  (define stop (hasheq 'choices (list (hasheq 'finish_reason "stop"))))
  (define last-frame
    (hasheq 'usage
            (hasheq 'prompt_tokens
                    40
                    'completion_tokens
                    12
                    'total_tokens
                    52
                    'completion_tokens_details
                    (hasheq 'reasoning_tokens 10))))
  (define good (list first-frame stop last-frame 'done))
  ;; The owned path takes a model request, not a producer thunk. Only
  ;; the external HTTP peer is substituted. Retry must spend a ticket.
  (for ([trace (list good
                     (cdr good)
                     (cons (hasheq 'model "wrong") good)
                     (cons (hasheq 'id "different") good)
                     (drop-right good 1)
                     (list first-frame stop 'done)
                     (list (hash-remove first-frame 'id) stop last-frame 'done))]
        [status '("match" "unavailable"
                          "mismatch"
                          "conflict"
                          "infrastructure-failure"
                          "infrastructure-failure"
                          "unavailable")])
    (fixture (lambda (d)
               (define result (exercise-stream d trace 'wire))
               (define row (first (rows d)))
               (check-equal? (hash-ref row 'identity-disposition #f) status)
               (check-equal? (hash-ref row 'purpose) "retry")
               (check-equal? (hash-ref row 'actual) (and (equal? trace good) '(40 12)))
               (check-false (regexp-match? #rx"private-|different|wrong"
                                           (jsexpr->string (campaign-state d))))
               (unless result
                 (blocked d)))))
  (define tool
    (hasheq 'index 0 'id "call-a" 'type "function" 'function (hasheq 'name "read" 'arguments "{}")))
  (define (tool-frame calls)
    (hasheq 'choices (list (hasheq 'delta (hasheq 'tool_calls calls)))))
  (fixture (lambda (d)
             (define trace
               (list first-frame
                     (tool-frame (list tool))
                     (tool-frame (list (hash-set tool 'index 1)))
                     (hasheq 'choices (list (hasheq 'finish_reason "tool_calls")))
                     last-frame
                     'done))
             (check-false (exercise-stream d trace 'wire))
             (blocked d)))
  (fixture (lambda (d)
             (define trace
               (list first-frame
                     (tool-frame (list tool))
                     (hasheq 'choices (list (hasheq 'finish_reason "tool_calls")))
                     last-frame
                     'done))
             (check-equal? (stream-chunk-delta-tool-call (second (exercise-stream d trace))) tool)))
  (for ([calls (list (list tool (hash-set tool 'index 1))
                     (list (hash-remove tool 'id))
                     (list (hash-set tool 'function (hasheq 'arguments "{}")))
                     (list (hash-set tool 'function (hasheq 'name "read")))
                     (list #f)
                     (list (hasheq))
                     'null)])
    (fixture (lambda (d)
               (check-false (exercise-stream d (cons (tool-frame calls) good)))
               (check-false (hash-ref (first (rows d)) 'actual))
               (blocked d))))
  (for ([fault '(setup lazy header reasoning)])
    (fixture
     (lambda (d)
       (define trace
         (case fault
           [(setup lazy) (list first-frame)]
           [(reasoning)
            (cons (hasheq 'choices (list (hasheq 'delta (hasheq 'reasoning_content 123)))) good)]
           [else good]))
       (check-equal? (exercise-stream d trace fault) (and (memq fault '(setup lazy)) 'cancelled))
       (check-false (hash-ref (first (rows d)) 'actual))
       (check-equal? (hash-ref (campaign-totals (campaign-state d)) 'unresolved-output) 20)
       (blocked d))))
  (for ([status '("match" "unavailable"
                          "mismatch"
                          "mismatch"
                          "conflict"
                          "infrastructure-failure"
                          "infrastructure-failure"
                          "infrastructure-failure"
                          "infrastructure-failure"
                          "infrastructure-failure"
                          "infrastructure-failure")]
        [trace (list good
                     (cdr good)
                     (cons (hasheq 'model "other") good)
                     (list first-frame (hasheq 'model "other") stop last-frame 'done)
                     (cons (hasheq 'id "other") good)
                     (cons (hasheq 'request_id "other") good)
                     (drop-right good 1)
                     (list first-frame stop 'done)
                     (list first-frame last-frame 'done)
                     (list first-frame stop last-frame last-frame 'done)
                     (list first-frame last-frame stop 'done))])
    (fixture
     (lambda (d)
       (define result (exercise-stream d trace))
       (define row (first (rows d)))
       (check-equal? (hash-ref row 'purpose) "retry")
       (check-equal? (hash-ref row 'identity-disposition #f) status)
       (when result
         (check-false (regexp-match? #rx"private-" (format "~s" result))))
       (check-false (regexp-match? #rx"private-" (jsexpr->string (campaign-state d))))
       (if (equal? trace good)
           (begin
             (check-equal? (hash-ref (stream-chunk-provenance (first result)) 'native-request-id)
                           "private-id")
             (check-equal? (hash-ref row 'actual) '(40 12))
             (check-equal? (hash-ref row 'identity-disposition) "match")
             (check-equal? (hash-ref row 'reasoning-tokens) 10))
           (begin
             (check-false result)
             (check-false (hash-ref row 'actual))
             (check-equal? (hash-ref (campaign-totals (campaign-state d)) 'unresolved-output) 20)
             (blocked d)))))))

(test-case "owned adapter refuses overrides, workers, spent authority and failed reservation before dial"
  (for ([fault '(model temperature retry size child verification journal)])
    (fixture
     (lambda (d)
       (define listener (tcp-listen 0 1 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
       (define req
         (make-model-request '()
                             '()
                             (case fault
                               [(model) (hasheq 'model "fallback")]
                               [(temperature) (hasheq 'temperature 0)]
                               [else (hasheq)])))
       (define refused? #f)
       (define guard
         (make-security-guard (current-security-guard)
                              (lambda (_who path modes)
                                (when (and (eq? fault 'journal)
                                           path
                                           (memq 'write modes)
                                           (regexp-match? #rx"[.]supplemental-.*[.]tmp"
                                                          (path->string path)))
                                  (set! refused? #t)
                                  (error 'fixture "injected journal failure")))
                              void))
       (dynamic-wind
        void
        (lambda ()
          (check-exn exn:fail?
                     (lambda ()
                       (call-with-campaign-arm
                        d
                        'B
                        (lambda (dispatch)
                          (when (eq? fault 'retry)
                            (request dispatch 'retry))
                          (when (eq? fault 'size)
                            (request dispatch 'task 109999 1))
                          (parameterize ([current-security-guard guard])
                            (dispatch (if (memq fault '(retry child verification)) fault 'task)
                                      'remaining
                                      1024
                                      req
                                      #:stream-endpoint endpoint))))))
          (check-equal? refused? (eq? fault 'journal))
          (check-false (sync/timeout 0 listener))
          (check-equal? (length (rows d)) (if (memq fault '(retry size)) 1 0))
          (blocked d))
        (lambda () (tcp-close listener)))))))

(test-case "nonlocal fixture endpoint rejected before ticket or callback"
  (fixture (lambda (d)
             (define entered 0)
             (check-exn #rx"unbounded request"
                        (lambda ()
                          (call-with-campaign-arm
                           d
                           'B
                           (lambda (dispatch)
                             (dispatch 'task
                                       200
                                       30
                                       (lambda () (set! entered (add1 entered)))
                                       #:stream-endpoint "https://example.invalid/v1")))))
             (check-equal? entered 0)
             (check-equal? (rows d) '())
             (blocked d))))

(test-case "reasoning deltas without inclusive reasoning accounting strand the reservation"
  (fixture (lambda (d)
             (define trace
               (list (hasheq 'model
                             "glm-5.3-flash"
                             'choices
                             (list (hasheq 'delta (hasheq 'reasoning_content "private-thinking"))))
                     (hasheq 'choices
                             (list (hasheq 'finish_reason "stop"))
                             'usage
                             (hasheq 'prompt_tokens 40 'completion_tokens 12 'total_tokens 52))
                     'done))
             (check-false (exercise-stream d trace))
             (check-false (hash-ref (first (rows d)) 'actual))
             (blocked d))))

(test-case "serialization failure after dispatch retains actual usage"
  (fixture (lambda (d)
             (check-exn exn:fail?
                        (lambda ()
                          (call-with-campaign-arm d
                                                  'B
                                                  (lambda (dispatch)
                                                    (request dispatch 'smoke)
                                                    (jsexpr->string (void))))))
             (check-equal? (hash-ref (first (rows d)) 'actual) '(100 10))
             (blocked d))))
(test-case "crash before reconciliation and restart with outstanding liability"
  (fixture (lambda (d)
             (define ready (make-semaphore))
             (define t
               (thread (lambda ()
                         (call-with-campaign-arm d
                                                 'B
                                                 (lambda (dispatch)
                                                   (dispatch 'task
                                                             200
                                                             30
                                                             (lambda ()
                                                               (semaphore-post ready)
                                                               (sync never-evt))))))))
             (check-not-false (sync/timeout 5 ready))
             (kill-thread t)
             (thread-wait t)
             (check-false (hash-ref (first (rows d)) 'actual))
             (check-equal? (hash-ref (first (rows d)) 'reserved) '(200 30))
             (blocked d))))
(require racket/runtime-path)
(define-runtime-path accounting-module "../benchmarks/eval/campaign-accounting.rkt")
(test-case "actual OS process loss after ticket, before reconciliation; re-entry denied"
  (fixture (lambda (d)
             (define racket (find-executable-path "racket"))
             (define program
               `(begin
                  (require (file ,(path->string (simplify-path accounting-module))))
                  (call-with-campaign-arm ,(path->string d)
                                          'B
                                          (lambda (dispatch)
                                            (dispatch 'retry 100 30 (lambda () (exit 73)))))))
             (check-equal? (system*/exit-code racket "-e" (format "~s" program)) 73)
             (define totals (campaign-totals (campaign-state d)))
             (check-equal? (hash-ref totals 'unresolved-input) 100)
             (check-equal? (hash-ref totals 'observed-input) 0)
             (check-equal? (hash-ref totals 'retries) 1)
             (check-equal? (hash-ref totals 'unresolved-output) 30)
             (blocked d))))
(test-case "producer overrun stops even when caller catches exception"
  (fixture
   (lambda (d)
     (check-exn
      exn:fail?
      (lambda ()
        (call-with-campaign-arm
         d
         'B
         (lambda (dispatch)
           (check-exn
            exn:fail?
            (lambda ()
              (dispatch 'task 3 2 (lambda () (values 'ok (hasheq 'inputTokens 4 'outputTokens 1))))))
           (check-exn exn:fail? (lambda () (request dispatch)))))))
     (check-equal? (hash-ref (first (rows d)) 'actual) '(4 1))
     (blocked d))))
(test-case "duplicate invocation never reopens a completed arm"
  (fixture (lambda (d)
             (call-with-campaign-arm d 'B request)
             (check-exn exn:fail? (lambda () (call-with-campaign-arm d 'B request)))
             (call-with-campaign-arm d 'T request)
             (blocked d)
             (check-equal? (length (rows d)) 2))))
(test-case "two contenders released before admission; only one reservation and one producer"
  (fixture (lambda (d)
             (call-with-campaign-arm
              d
              'B
              (lambda (dispatch)
                (define ready (make-semaphore))
                (define go (make-semaphore))
                (define finish (make-semaphore))
                (define statuses (make-channel))
                (define (contend)
                  (semaphore-post ready)
                  (sync (semaphore-peek-evt go))
                  (with-handlers ([exn:fail? (lambda (_) (channel-put statuses 'denied))])
                    (dispatch 'task
                              200
                              30
                              (lambda ()
                                (channel-put statuses 'entered)
                                (sync (semaphore-peek-evt finish))
                                (values 'ok (hasheq 'inputTokens 120 'outputTokens 5))))))
                (define ts (list (thread contend) (thread contend)))
                (for ([_ ts])
                  (semaphore-wait ready))
                (semaphore-post go)
                (define results
                  (for/list ([_ ts])
                    (sync/timeout 10 statuses)))
                (define pending (rows d))
                (semaphore-post finish)
                (for ([t ts])
                  (thread-wait t))
                (check-equal? (count (lambda (r) (eq? r 'entered)) results) 1)
                (check-equal? (count (lambda (r) (eq? r 'denied)) results) 1)
                (check-equal? (map (lambda (row) (hash-ref row 'actual)) pending) '(#f))
                (check-equal? (map (lambda (row) (hash-ref row 'actual)) (rows d)) '((120 5))))))))
(test-case "concurrent reservation contention does not reach second producer"
  (fixture (lambda (d)
             (call-with-campaign-arm
              d
              'B
              (lambda (dispatch)
                (dispatch 'task
                          100
                          10
                          (lambda ()
                            (define t
                              (thread (lambda ()
                                        (check-exn exn:fail? (lambda () (request dispatch 'child))))))
                            (thread-wait t)
                            (values 'ok (hasheq 'inputTokens 12 'outputTokens 1))))))
             (check-equal? (length (rows d)) 1))))
(test-case "missing, partial, conflicting and malformed usage retain reservation"
  (for ([usage (list #f
                     (hasheq 'inputTokens 0)
                     (hasheq 'inputTokens 0 'outputTokens -1)
                     (hasheq 'inputTokens 10 'prompt_tokens 11 'outputTokens 1))])
    (fixture (lambda (d)
               (check-exn exn:fail?
                          (lambda ()
                            (call-with-campaign-arm
                             d
                             'B
                             (lambda (dispatch)
                               (dispatch 'verification 100 20 (lambda () (values #f usage)))))))
               (check-false (hash-ref (first (rows d)) 'actual))
               (blocked d)))))
(test-case "exhausted cumulative quota includes smoke, child, verification and real retry starts"
  (fixture (lambda (d)
             (for ([arm '(B T)])
               (call-with-campaign-arm d
                                       arm
                                       (lambda (dispatch)
                                         (for ([purpose '(smoke verification retry child)])
                                           (request dispatch purpose))
                                         (for ([_ 8])
                                           (request dispatch))
                                         (check-exn exn:fail? (lambda () (request dispatch))))))
             (check-equal? (length (rows d)) 24)
             (blocked d))))
(test-case "prospective reservation cannot overdraw remaining input, output or retry authority"
  (fixture (lambda (d)
             (call-with-campaign-arm d
                                     'B
                                     (lambda (dispatch)
                                       (request dispatch 'retry 109999 1000)
                                       (check-exn exn:fail? (lambda () (request dispatch 'retry 1 1)))
                                       (check-exn exn:fail? (lambda () (request dispatch 'task 2 1)))
                                       (for ([_ 2])
                                         (request dispatch 'task 0 1024))
                                       (check-exn exn:fail?
                                                  (lambda () (request dispatch 'task 1 953)))
                                       (request dispatch 'task 1 952)))
             (check-equal? (length (rows d)) 4))))

(test-case "documented Z.ai usage details are inclusive and never double-counted"
  (define base (hasheq 'prompt_tokens 400 'completion_tokens 50 'total_tokens 450))
  (define (with-details h)
    (hash-set* h
               'prompt_tokens_details
               (hasheq 'cached_tokens 100)
               'completion_tokens_details
               (hasheq 'reasoning_tokens 20)))
  (check-equal? (usage-pair (with-details base)) '(400 50))
  (check-equal? (usage-pair (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 0)))
                '(400 50))
  (define bad
    (list
     (hash-set (hash-remove base 'total_tokens) 'prompt_tokens_details (hasheq 'cached_tokens 100))
     (hash-set base 'total_tokens 600)
     (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 401))
     (hash-set base 'completion_tokens_details (hasheq 'reasoning_tokens 51))
     (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 100 'unsupported 1))
     (hash-set base 'completion_tokens_details (hasheq 'reasoning_tokens 20 'extra 1))))
  (for ([u (in-list bad)])
    (check-exn exn:fail? (lambda () (usage-pair u)))))

(test-case "post-stream usage failures settle the row and preserve the original error"
  (fixture (lambda (d)
             (define broken
               (hasheq 'prompt_tokens
                       400
                       'completion_tokens
                       50
                       'total_tokens
                       450
                       'prompt_tokens_details
                       (hasheq 'cached_tokens 500)))
             (define message
               (with-handlers ([exn:fail? exn-message])
                 (call-with-campaign-arm d
                                         'B
                                         (lambda (dispatch)
                                           (dispatch 'task 100 20 (lambda () (values 'ok broken)))))
                 #f))
             (check-true (string-contains? message "uncertain usage details"))
             (define row (first (rows d)))
             (check-false (hash-ref row 'actual #f))
             (check-equal? (hash-ref row 'identity-disposition #f) "accounting-failure")
             (check-equal? (hash-ref row 'failure-stage #f) "usage-details")
             (blocked d))))

(test-case "interrupted settlement retargets the original row and preserves the error"
  (fixture (lambda (d)
             (define broken
               (hasheq 'prompt_tokens
                       400
                       'completion_tokens
                       50
                       'total_tokens
                       450
                       'prompt_tokens_details
                       (hasheq 'cached_tokens 500)))
             (define noisy
               (lambda (mutate!)
                 (mutate! (lambda (s)
                            (hash-update
                             s
                             'attempts
                             (lambda (rs)
                               (append rs
                                       (list (hasheq 'arm "B" 'purpose "noise" 'actual '(0 0))))))))))
             (parameterize ([current-campaign-settlement-hook noisy])
               (define message
                 (with-handlers ([exn:fail? exn-message])
                   (call-with-campaign-arm d
                                           'B
                                           (lambda (dispatch)
                                             (dispatch 'task 100 20 (lambda () (values 'ok broken)))))
                   #f))
               (check-true (string-contains? message "uncertain usage details")))
             (define rs (rows d))
             (check-equal? (length rs) 2)
             (check-equal? (hash-ref (first rs) 'identity-disposition #f) "accounting-failure")
             (check-equal? (hash-ref (first rs) 'failure-stage #f) "usage-details")
             (check-equal? (hash-ref (second rs) 'purpose) "noise"))))

(test-case "manifest ceilings clamp reservations and stop before the next physical send"
  (fixture
   (lambda (d)
     (define ok-usage (hasheq 'prompt_tokens 40 'completion_tokens 10 'total_tokens 50))
     (define (send dispatch)
       (dispatch 'task 100 10 (lambda () (values 'ok ok-usage))))
     (parameterize ([current-campaign-limits
                     (hash-set* (current-campaign-limits)
                                'per-run-tokens
                                1000
                                'per-run-requests
                                1
                                'total-tokens
                                1000
                                'total-requests
                                2
                                'cumulative-model-time-ms
                                100000
                                'total-elapsed-ms
                                100000
                                'elapsed-start-ms
                                (inexact->exact (floor (current-inexact-monotonic-milliseconds))))])
       (call-with-campaign-arm d
                               'B
                               (lambda (dispatch)
                                 (send dispatch)
                                 (define message
                                   (with-handlers ([exn:fail? exn-message])
                                     (send dispatch)
                                     #f))
                                 (check-true (string-contains? message
                                                               "ceiling-per-run-requests-exceeded"))))
       (check-equal? (hash-ref (first (rows d)) 'reserved) '(100 10)))
     (check-equal? (length (rows d)) 1))))

(test-case "wire reservations are clamped to the manifest per-run token ceiling"
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
       (thread
        (lambda ()
          (define-values (in out) (tcp-accept listener))
          (read-line in 'any)
          (let loop ([n 0])
            (define h (read-line in 'any))
            (define m (and h (regexp-match #px"(?i:^Content-Length: *([0-9]+))" h)))
            (cond
              [m (loop (string->number (cadr m)))]
              [(equal? h "") (read-bytes n in)]
              [(not h) (void)]
              [else (loop n)]))
          (display
           "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nX-Request-ID: clamp-1\r\n\r\n"
           out)
          (fprintf out
                   "data: ~a\n\n"
                   (jsexpr->string (hasheq 'model
                                           "glm-5.3-flash"
                                           'id
                                           "clamp-1"
                                           'choices
                                           (list (hasheq 'delta (hasheq 'content "done"))))))
          (fprintf out
                   "data: ~a\n\n"
                   (jsexpr->string (hasheq 'choices (list (hasheq 'finish_reason "stop")))))
          (fprintf out
                   "data: ~a\n\n"
                   (jsexpr->string
                    (hasheq 'usage
                            (hasheq 'prompt_tokens 40 'completion_tokens 10 'total_tokens 50))))
          (display "data: [DONE]\n\n" out)
          (flush-output out)
          (close-output-port out)
          (close-input-port in)))
       (define adapter
         (make-openai-compatible-provider
          (hash 'api-key "dummy" 'base-url endpoint 'model "glm-5.3-flash" 'max-tokens 10)
          #:strict-stream? #t))
       (define req (make-model-request '() '() (hasheq 'model "glm-5.3-flash" 'max-tokens 10)))
       (fixture
        (lambda (d)
          (parameterize ([current-campaign-limits
                          (hash-set (current-campaign-limits) 'per-run-tokens 10000)])
            (call-with-campaign-arm d
                                    'B
                                    (lambda (dispatch)
                                      (dispatch 'retry 'remaining 10 req #:stream-endpoint endpoint)))
            (define row (first (rows d)))
            (check-equal? (hash-ref row 'reserved) '(9990 10))
            (check-equal? (hash-ref row 'actual) '(40 10)))))))
   (lambda () (custodian-shutdown-all cust))))

(test-case "cumulative model-time is enforced before dispatch on the wire path"
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define endpoint (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
       (thread (lambda ()
                 (define-values (in out) (tcp-accept listener))
                 (read-line in 'any)
                 (let loop ([n 0])
                   (define h (read-line in 'any))
                   (define m (and h (regexp-match #px"(?i:^Content-Length: *([0-9]+))" h)))
                   (cond
                     [m (loop (string->number (cadr m)))]
                     [(equal? h "") (read-bytes n in)]
                     [(not h) (void)]
                     [else (loop n)]))
                 (display "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n" out)
                 (fprintf out
                          "data: ~a\n\n"
                          (jsexpr->string (hasheq 'model
                                                  "glm-5.3-flash"
                                                  'id
                                                  "time-1"
                                                  'choices
                                                  (list (hasheq 'delta (hasheq 'content "done"))))))
                 (fprintf out
                          "data: ~a\n\n"
                          (jsexpr->string (hasheq 'choices (list (hasheq 'finish_reason "stop")))))
                 (fprintf
                  out
                  "data: ~a\n\n"
                  (jsexpr->string
                   (hasheq 'usage (hasheq 'prompt_tokens 40 'completion_tokens 10 'total_tokens 50))))
                 (display "data: [DONE]\n\n" out)
                 (flush-output out)
                 (close-output-port out)
                 (close-input-port in)))
       (define adapter
         (make-openai-compatible-provider
          (hash 'api-key "dummy" 'base-url endpoint 'model "glm-5.3-flash" 'max-tokens 10)
          #:strict-stream? #t))
       (define req (make-model-request '() '() (hasheq 'model "glm-5.3-flash" 'max-tokens 10)))
       (fixture
        (lambda (d)
          (parameterize ([current-campaign-limits
                          (hash-set* (current-campaign-limits)
                                     'prior-model-time-ms
                                     101
                                     'cumulative-model-time-ms
                                     100
                                     'total-elapsed-ms
                                     100000
                                     'elapsed-start-ms
                                     (inexact->exact
                                      (floor (current-inexact-monotonic-milliseconds))))])
            (define message
              (with-handlers ([exn:fail? exn-message])
                (call-with-campaign-arm
                 d
                 'B
                 (lambda (dispatch) (dispatch 'retry 'remaining 10 req #:stream-endpoint endpoint)))
                #f))
            (check-true (string-contains? message "ceiling-cumulative-model-time-ms-exceeded"))
            ;; No reservation and no physical send: the ceiling was enforced
            ;; before dispatch, not inferred from a completed response.
            (check-equal? (length (rows d)) 0))))))
   (lambda () (custodian-shutdown-all cust))))

(require "helpers/deterministic-clock.rkt")

(define (campaign-clock c)
  (lambda () (exact->inexact (fake-clock-now c))))

(define (nonwire-usage)
  (values 'ok (hasheq 'prompt_tokens 5 'completion_tokens 5 'total_tokens 10)))

(test-case "F1 manifest model-time budget clamps the effective dispatch timeout"
  (define seen '())
  (fixture
   (lambda (d)
     (define c (make-fake-clock #:start-ms 0))
     (parameterize ([current-campaign-monotonic-ms (campaign-clock c)]
                    [current-campaign-wall-ms (campaign-clock c)]
                    [current-campaign-timeout-hook (lambda (s) (set! seen (cons s seen)))]
                    [current-campaign-limits
                     (hasheq 'cumulative-model-time-ms 5000 'prior-model-time-ms 4950)])
       (call-with-campaign-arm d 'B (lambda (dispatch) (dispatch 'retry 10 10 nonwire-usage))))
     (check-equal? (length (rows d)) 1)
     (check-true (pair? seen))
     (check-equal? (apply min seen) 0.05))))
(test-case "F1 elapsed budget also clamps the effective dispatch timeout"
  (define seen '())
  (fixture
   (lambda (d)
     (define c (make-fake-clock #:start-ms 4950))
     (parameterize ([current-campaign-monotonic-ms (campaign-clock c)]
                    [current-campaign-wall-ms (campaign-clock c)]
                    [current-campaign-timeout-hook (lambda (s) (set! seen (cons s seen)))]
                    [current-campaign-limits (hasheq 'total-elapsed-ms 5000 'elapsed-start-ms 0)])
       (call-with-campaign-arm d 'B (lambda (dispatch) (dispatch 'retry 10 10 nonwire-usage))))
     (check-equal? (length (rows d)) 1)
     (check-true (pair? seen))
     (check-equal? (apply min seen) 0.05))))

(test-case "F1 exhausted and exceeded deadlines refuse dispatch before a reservation"
  (for ([limits (list (hasheq 'cumulative-model-time-ms 5000 'prior-model-time-ms 5000)
                      (hasheq 'cumulative-model-time-ms 5000 'prior-model-time-ms 5001))]
        [fragment '("time budget exhausted" "ceiling-cumulative-model-time-ms-exceeded")])
    (fixture
     (lambda (d)
       (define c (make-fake-clock #:start-ms 0))
       (define message
         (parameterize ([current-campaign-monotonic-ms (campaign-clock c)]
                        [current-campaign-wall-ms (campaign-clock c)]
                        [current-campaign-limits limits])
           (with-handlers ([exn:fail? exn-message])
             (call-with-campaign-arm d 'B (lambda (dispatch) (dispatch 'retry 10 10 nonwire-usage)))
             #f)))
       (check-true (string-contains? message fragment))
       (check-equal? (length (rows d)) 0))))
  (for ([now-ms '(5000 5001)]
        [fragment '("time budget exhausted" "ceiling-total-elapsed-ms-exceeded")])
    (fixture
     (lambda (d)
       (define c (make-fake-clock #:start-ms now-ms))
       (define message
         (parameterize ([current-campaign-monotonic-ms (campaign-clock c)]
                        [current-campaign-wall-ms (campaign-clock c)]
                        [current-campaign-limits (hasheq 'total-elapsed-ms 5000 'elapsed-start-ms 0)])
           (with-handlers ([exn:fail? exn-message])
             (call-with-campaign-arm d 'B (lambda (dispatch) (dispatch 'retry 10 10 nonwire-usage)))
             #f)))
       (check-true (string-contains? message fragment))
       (check-equal? (length (rows d)) 0)))))

(test-case "F2 explicit false, null, malformed and contradictory details are rejected"
  (define base (hasheq 'prompt_tokens 40 'completion_tokens 12 'total_tokens 52))
  (check-equal? (usage-pair base) '(40 12))
  (check-equal? (usage-pair (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 5)))
                '(40 12))
  (for ([u (list (hash-set base 'prompt_tokens_details #f)
                 (hash-set base 'prompt_tokens_details 'null)
                 (hash-set base 'prompt_tokens_details 7)
                 (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens #f))
                 (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens "5"))
                 (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 41))
                 (hash-set base 'prompt_tokens_details (hasheq 'cached_tokens 5 'extra 1))
                 (hash-set base 'completion_tokens_details (hasheq 'reasoning_tokens #f))
                 (hash-set base 'completion_tokens_details (hasheq 'reasoning_tokens 13))
                 (hash-set base 'total_tokens 53))])
    (check-exn exn:fail? (lambda () (usage-pair u)))))

(define (settlement-failure-message mutate)
  (fixture (lambda (d)
             (define message
               (parameterize ([current-campaign-settlement-hook (lambda (mutate!) (mutate! mutate))])
                 (with-handlers ([exn:fail? exn-message])
                   (call-with-campaign-arm
                    d
                    'B
                    (lambda (dispatch) (dispatch 'retry 10 10 (lambda () (error 'probe "boom")))))
                   #f)))
             (values message (rows d)))))

(test-case "F3 settlement rejects ambiguous, missing and already-settled targets"
  (define-values (ambiguous rs1)
    (settlement-failure-message
     (lambda (s)
       (define rs (hash-ref s 'attempts))
       (hash-set s 'attempts (append rs (list (hash-set (first rs) 'reserved '(7 7))))))))
  (check-true (string-contains? ambiguous "settlement-unavailable: settlement-ambiguous"))
  (check-true (string-contains? ambiguous "boom"))
  (check-equal? (length rs1) 2)
  (check-true (for/and ([r (in-list rs1)])
                (not (hash-ref r 'actual #f))))
  (define-values (missing rs2) (settlement-failure-message (lambda (s) (hash-set s 'attempts '()))))
  (check-true (string-contains? missing "settlement-unavailable: settlement-missing"))
  (check-equal? (length rs2) 0)
  (define-values (settled rs3)
    (settlement-failure-message
     (lambda (s)
       (hash-update s
                    'attempts
                    (lambda (rs) (list (hash-set* (first rs) 'actual '(7 7) 'end-ms 0)))))))
  (check-true (string-contains? settled "settlement-unavailable: settlement-settled"))
  (check-equal? (hash-ref (first rs3) 'actual) '(7 7))
  (check-equal? (hash-ref (first rs3) 'end-ms) 0))

;; Fragmented streams are legitimate. The bound is derived from the request's
;; output-token cap: one payload frame per token plus fixed framing frames.
(define (fragmented-trace payload-frames #:reason [reason "stop"])
  (define first-frame (hasheq 'model "glm-5.3-flash" 'id "private-response" 'usage 'null))
  (define payload
    (for/list ([i (in-range payload-frames)])
      (hasheq 'choices (list (hasheq 'delta (hasheq 'content "x"))))))
  (define stop (hasheq 'choices (list (hasheq 'finish_reason reason))))
  (define usage-frame
    (hasheq 'usage (hasheq 'prompt_tokens 40 'completion_tokens 12 'total_tokens 52)))
  (append (list first-frame) payload (list stop usage-frame 'done)))

(test-case "valid fragmented streams of 63 through 1024 frames settle with zero unresolved"
  (for ([frames '(63 64 255 1024)])
    (fixture (lambda (d)
               (define result (exercise-stream d (fragmented-trace frames) #:max-tokens 1024))
               (check-equal? (length result) (+ frames 3))
               (define row (first (rows d)))
               (check-equal? (hash-ref row 'actual) '(40 12))
               (check-equal? (hash-ref row 'identity-disposition) "match")
               (define totals (campaign-totals (campaign-state d)))
               (check-equal? (hash-ref totals 'unresolved) 0)
               (check-equal? (hash-ref totals 'input-tokens) 40)
               (check-equal? (hash-ref totals 'output-tokens) 12)))))

(test-case "frame bound derives from output cap and emits a redacted frame-count diagnostic"
  (fixture (lambda (d)
             (define captured
               (exercise-stream d (fragmented-trace 25) #:max-tokens 20 #:capture-error? #t))
             (check-false (first captured))
             (check-true (string-contains? (second captured) "ambiguous stream: frame-count")
                         (second captured))
             (define row (first (rows d)))
             (check-equal? (hash-ref row 'failure-stage) "stream-ambiguous")
             (check-false (hash-ref row 'actual))
             (define totals (campaign-totals (campaign-state d)))
             (check-equal? (hash-ref totals 'unresolved) 1)
             (check-equal? (hash-ref totals 'unresolved-output) 20))))

(test-case "each stream-ambiguous predicate produces a distinct redacted diagnostic"
  (define first-frame (hasheq 'model "glm-5.3-flash" 'id "private-response" 'usage 'null))
  (define stop (hasheq 'choices (list (hasheq 'finish_reason "stop"))))
  (define bad-stop (hasheq 'choices (list (hasheq 'finish_reason "length"))))
  (define delta (hasheq 'choices (list (hasheq 'delta (hasheq 'content "x")))))
  (define usage-frame
    (hasheq 'usage (hasheq 'prompt_tokens 40 'completion_tokens 12 'total_tokens 52)))
  (define cases
    (list (cons "duplicate-usage" (list first-frame stop usage-frame usage-frame 'done))
          (cons "early-usage" (list first-frame usage-frame stop usage-frame 'done))
          (cons "post-finish-delta" (list first-frame stop delta usage-frame 'done))
          (cons "finish-reason" (list first-frame bad-stop usage-frame 'done))))
  (define stages '())
  (for ([entry (in-list cases)])
    (define token (car entry))
    (define trace (cdr entry))
    (define-values (message stage)
      (fixture (lambda (d)
                 (define captured (exercise-stream d trace #:capture-error? #t))
                 (check-false (first captured))
                 (values (second captured) (hash-ref (first (rows d)) 'failure-stage)))))
    (check-true (string-contains? message (format "ambiguous stream: ~a" token)) message)
    (set! stages (cons stage stages)))
  (check-equal? (remove-duplicates stages) '("stream-ambiguous")))

(test-case "reconciliation keeps unresolved reservations and excludes settled superseded reservations"
  (fixture (lambda (d)
             (define usage (hasheq 'prompt_tokens 40 'completion_tokens 10 'total_tokens 50))
             (with-handlers ([exn:fail? void])
               (call-with-campaign-arm d
                                       'B
                                       (lambda (dispatch)
                                         (dispatch 'task 100 10 (lambda () (values 'ok usage)))
                                         (dispatch 'task 100 10 (lambda () (error 'probe "boom"))))))
             (define totals (campaign-totals (campaign-state d)))
             (check-equal? (hash-ref totals 'provider-quota) 2)
             (check-equal? (hash-ref totals 'observed-input) 40)
             (check-equal? (hash-ref totals 'observed-output) 10)
             (check-equal? (hash-ref totals 'unresolved-input) 100)
             (check-equal? (hash-ref totals 'unresolved-output) 10)
             (check-equal? (hash-ref totals 'input-tokens) 140)
             (check-equal? (hash-ref totals 'output-tokens) 20)
             (check-equal? (hash-ref totals 'unresolved) 1))))
