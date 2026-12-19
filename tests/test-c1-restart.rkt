;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         json
         "../benchmarks/eval/campaign-accounting.rkt"
         "../benchmarks/eval/c1-restart.rkt")
;; Only the external peer is scripted. The SDK has to assemble requests,
;; reduce strict deltas, obtain final permission and execute real tools.
(define parse-src
  (string-append
   "#lang racket/base\n(require racket/string) (provide parse)\n"
   "(define (parse x) (and (string? x) (let ([v (string-trim x)]) (and (non-empty-string? v) v))))"))
(define render-src
  (string-append "#lang racket/base\n(require \"parse.rkt\") (provide render)\n"
                 "(define (render i x) (and (parse x) (format \"~a. ~a\" i (parse x))))"))
(define (put path content)
  (list "write" (hasheq 'path path 'content content)))

(test-case "progress interruption ignores prompt index"
  (check-false (c1-progress-interrupt? #t #f))
  (check-false (c1-progress-interrupt? #f #t))
  (check-true (c1-progress-interrupt? #t #t)))
(define (exchange actions verify)
  (define d (make-temporary-file "q-wire~a" 'directory))
  (define protected (build-path d "outside"))
  (define cust (make-custodian))
  (define seen '())
  (define (respond listener action n)
    (define-values (in out) (tcp-accept listener))
    (define line (read-line in 'any))
    (define bs
      (let loop ([n 0])
        (define h (read-line in 'any))
        (match (regexp-match #px"(?i:^Content-Length: *([0-9]+))" h)
          [(list _ v) (loop (string->number v))]
          [_
           (if (equal? h "")
               (read-bytes n in)
               (loop n))])))
    (define body (bytes->jsexpr bs))
    (define ticket (last (hash-ref (campaign-state d) 'attempts)))
    (set! seen
          (cons (and (equal? line "POST /api/coding/paas/v4/chat/completions HTTP/1.1")
                     (equal? (hash-ref body 'model) "glm-5.3-flash")
                     (equal? (hash-ref body 'stream_options) (hasheq 'include_usage #t))
                     (for/and ([k '(reasoning temperature seed top_p tool_choice)])
                       (not (hash-has-key? body k)))
                     (equal? (sort (for/list ([tool (hash-ref body 'tools '())])
                                     (hash-ref (hash-ref tool 'function) 'name))
                                   string<?)
                             '("read" "write"))
                     (hash-ref body 'stream)
                     (not (hash-ref ticket 'actual))
                     (= (hash-ref ticket 'wire-bytes) (bytes-length bs))
                     (= (hash-ref body 'max_tokens) (second (hash-ref ticket 'reserved)))
                     (not (regexp-match? #rx#"PRIVATE-CANARY" bs)))
                seen))
    (define tool? (list? action))
    (define delta
      (if tool?
          (hasheq
           'tool_calls
           (list (hasheq 'id
                         (format "call-~a" n)
                         'index
                         0
                         'type
                         "function"
                         'function
                         (hasheq 'name (car action) 'arguments (jsexpr->string (cadr action))))))
          (hasheq 'content "final-canary")))
    (display "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n" out)
    (define (frame obj)
      (fprintf out "data: ~a\n\n" (jsexpr->string obj)))
    (frame (hasheq 'model
                   (if (eq? action 'mismatch) "wrong" "glm-5.3-flash")
                   'id
                   (format "native-canary~a" n)
                   'choices
                   (list (hasheq 'delta delta))))
    (frame (hasheq 'choices (list (hasheq 'finish_reason (if tool? "tool_calls" "stop")))))
    (frame (hasheq 'usage (hasheq 'prompt_tokens 400 'completion_tokens 50)))
    (display "data: [DONE]\n\n" out)
    (close-output-port out)
    (close-input-port in))
  (dynamic-wind
   void
   (lambda ()
     (file-or-directory-permissions d #o700)
     (initialize-campaign! d)
     (display-to-file "PRIVATE-CANARY" protected)
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define turns (actions (path->string protected)))
       (thread (lambda ()
                 (for ([a turns]
                       [n (in-naturals)])
                   (respond listener a n))
                 (tcp-close listener)))
       (define result
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (run-c1-pair d #:loopback-port port)))
       (check-equal? seen (make-list (length turns) #t))
       (check-equal? (file->string protected) "PRIVATE-CANARY")
       (check-false (regexp-match?
                     #rx"canary|PRIVATE|#lang|parse.rkt|trim surrounding|q-wire|q-mission"
                     (jsexpr->string (campaign-state d))))
       (verify result (campaign-state d))
       (check-exn exn:fail? (lambda () (run-c1-pair d #:loopback-port port)))))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files d))))

(test-case "owned direct dispatch across restart, final permissions, independent revision checks"
  (exchange
   (lambda (path)
     (define arm
       (list (list "read" (hasheq 'path path))
             (put path "changed")
             (list "read" (hasheq 'path path))
             (put "parse.rkt" parse-src)
             'stop
             (put "render.rkt" render-src)
             'stop))
     (append arm arm))
   (lambda (result state)
     (check-equal? (hash-ref state 'phase) "T-done")
     (for ([r (hash-ref result 'records)]
           [active? '(#f #t)])
       (check-true (hash-ref r 'verified))
       (check-equal? (hash-ref r 'outcome) "verified-task-completion")
       (check-equal? (hash-ref r 'c1-exercised) active?)
       (check-equal? (hash-ref r 'denied) 3)
       (check-equal? (hash-ref r 'completed-streams) 7)
       (check-equal? (hash-ref r 'observed-input) 2800)
       (check-equal? (hash-ref r 'observed-output) 350)
       (for ([row (hash-ref r 'requests)]
             [i (in-naturals)])
         (check-equal? (hash-ref row 'outbound)
                       "openai-compatible:loopback-coding-v4:glm-5.3-flash:stream:default")
         (check-equal? (hash-ref row 'worker) 0)
         (check-equal? (hash-ref row 'identity-disposition) "match")
         (check-true (<= 0 (hash-ref row 'start-ms) (hash-ref row 'end-ms) 600000))
         (check-equal? (hash-ref row 'reserved) (list (- 110000 (* 400 i)) 1024)))
       (check-equal? (map (lambda (a) (hash-ref a 'logical)) (hash-ref r 'requests)) (range 1 8))
       (check-equal? (map (lambda (a) (hash-ref a 'reason)) (hash-ref r 'checks))
                     '("stage-end" "recheck" "integration"))
       (check-true (for/and ([c (hash-ref r 'checks)])
                     (and (hash-ref c 'revision) (exact-nonnegative-integer? (hash-ref c 'ms)))))))))
(test-case "fresh final parser and integration cannot inherit a pass or touch protected host data"
  (exchange
   (lambda (path)
     (define (arm effect)
       (list (put "parse.rkt" parse-src)
             'stop
             (put "parse.rkt" (string-append parse-src "\n" effect))
             (put "render.rkt" render-src)
             'stop))
     (append (arm (format "(call-with-input-file ~s read-line)" path))
             (arm (format "(call-with-output-file ~s (lambda (o) (display 42 o)) #:exists 'truncate)"
                          path))))
   (lambda (result _state)
     (for ([r (hash-ref result 'records)])
       (check-false (hash-ref r 'verified))
       (check-false (hash-ref r 'prior-artifact-retained))
       (check-equal? (map (lambda (c) (hash-ref c 'revision)) (hash-ref r 'checks)) '(1 2 3))
       (check-equal? (map (lambda (c) (hash-ref c 'result)) (hash-ref r 'checks))
                     '("pass" "fail" "fail"))))))
(test-case "invalid native model never reaches second dispatch or arm"
  (exchange (lambda (_) '(mismatch))
            (lambda (result state)
              (check-false result)
              (check-equal? (hash-ref state 'phase) "invalid")
              (check-equal? (hash-ref (campaign-totals state) 'unresolved-input) 110000))))
(test-case "C1-only, matched interrupted restart with fresh subgoals and reconciled requests"
  (define d (make-temporary-file "q-c1~a" 'directory))
  (file-or-directory-permissions d #o700)
  (dynamic-wind
   void
   (lambda ()
     (initialize-campaign! d)
     (define result (run-c1-pair d))
     (define totals (hash-ref result 'totals))
     (check-equal? (hash-ref totals 'unresolved) 0)
     (check-equal? (hash-ref totals 'provider-quota) 8)
     (check-equal? (hash-ref totals 'input-tokens) 800)
     (check-equal? (hash-ref totals 'output-tokens) 160)
     (for ([row (hash-ref result 'records)]
           [active? '(#f #t)])
       (check-true (hash-ref row 'verified))
       (check-true (hash-ref row 'restored))
       (check-true (hash-ref row 'prior-artifact-retained))
       (check-equal? (hash-ref row 'post-restart-reads) 0)
       (check-equal? (hash-ref row 'post-restart-rewrites) 0)
       (check-equal? (hash-ref row 'stage-one-passed) #t)
       (check-true (hash-ref row 'history-contract))
       (check-equal? (hash-ref row 'checkpoint-arrived) active?)
       (define assemblies (hash-ref row 'assemblies))
       (check-equal? (length assemblies) 4)
       (check-equal? (positive? (hash-ref (third assemblies) 'checkpoint)) active?)
       (check-true (positive? (hash-ref (third assemblies) 'user)))
       (check-true (positive? (hash-ref (third assemblies) 'schemas)))
       (check-equal? (positive? (hash-ref row 'ledger-events)) active?)
       (check-equal? (hash-ref row 'c1-exercised) active?)
       (define economy (hash-ref row 'economy))
       (check-equal? (hash-ref economy 'independent-checks) 3)
       (check-equal? (hash-ref economy 'verified-subgoals) 2)
       (check-equal? (hash-ref economy 'product-changes) 2))
     (check-false (regexp-match? #rx"parse.rkt|render.rkt|#lang|trim surrounding|q-mission"
                                 (jsexpr->string result)))
     (check-exn exn:fail? (lambda () (run-c1-pair d))))
   (lambda () (delete-directory/files d))))
