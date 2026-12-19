;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         racket/file
         racket/runtime-path
         racket/string
         json
         "../benchmarks/eval/campaign-accounting.rkt"
         "../benchmarks/eval/c1-restart.rkt"
         (only-in "../benchmarks/eval/c1-restart.rkt" failure-outcome current-suppress-checkpoint?)
         (only-in "../benchmarks/eval/v10307-live.rkt"
                  run-stage-a!
                  current-stage-a-head
                  current-stage-a-peer
                  current-stage-a-evidence))

(define parse-src
  (string-append
   "#lang racket/base\n(require racket/string) (provide parse)\n"
   "(define (parse x) (and (string? x) (let ([v (string-trim x)]) (and (non-empty-string? v) v))))"))
(define render-src
  (string-append "#lang racket/base\n(require \"parse.rkt\") (provide render)\n"
                 "(define (render i x) (and (parse x) (format \"~a. ~a\" i (parse x))))"))
(define (put path content)
  (list "write" (hasheq 'path path 'content content)))

(define (serve! listener turns check-body)
  (thread
   (lambda ()
     (for ([a turns]
           [n (in-naturals)])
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
       (check-body (bytes->jsexpr bs))
       (define tool? (list? a))
       (define delta
         (if tool?
             (hasheq 'tool_calls
                     (list (hasheq 'id
                                   (format "call-~a" n)
                                   'index
                                   0
                                   'type
                                   "function"
                                   'function
                                   (hasheq 'name (car a) 'arguments (jsexpr->string (cadr a))))))
             (hasheq 'content "done")))
       (display "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n" out)
       (define (frame obj)
         (fprintf out "data: ~a\n\n" (jsexpr->string obj)))
       (frame
        (hasheq 'model "glm-5.3-flash" 'id (format "id-~a" n) 'choices (list (hasheq 'delta delta))))
       (frame (hasheq 'choices (list (hasheq 'finish_reason (if tool? "tool_calls" "stop")))))
       (frame (hasheq 'usage (hasheq 'prompt_tokens 400 'completion_tokens 50)))
       (display "data: [DONE]\n\n" out)
       (close-output-port out)
       (close-input-port in))
     (tcp-close listener))))

(define (with-campaign-directory thunk)
  (define d (make-temporary-file "q-correction~a" 'directory))
  (file-or-directory-permissions d #o700)
  (dynamic-wind void
                (lambda ()
                  (initialize-campaign! d)
                  (thunk d))
                (lambda () (delete-directory/files d))))

(test-case "progress-driven interruption accepts alternative valid tool sequences"
  (with-campaign-directory
   (lambda (d)
     (define cust (make-custodian))
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 16 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define seen '())
       (define actions
         (append (list (put "parse.rkt" parse-src) 'stop (put "render.rkt" render-src) 'stop)
                 (list (list "read" (hasheq 'path "parse.rkt"))
                       (put "parse.rkt" parse-src)
                       'stop
                       (list "read" (hasheq 'path "render.rkt"))
                       (put "render.rkt" render-src)
                       'stop)))
       (serve! listener
               actions
               (lambda (body)
                 (set! seen
                       (cons (equal? (sort (for/list ([t (hash-ref body 'tools '())])
                                             (hash-ref (hash-ref t 'function) 'name))
                                           string<?)
                                     '("read" "write"))
                             seen))))
       (define outcome-box (box #f))
       (define result
         (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box))
       (check-equal? seen (make-list (length actions) #t))
       (check-false (unbox outcome-box))
       (for ([r (in-list (hash-ref result 'records))])
         (check-true (hash-ref r 'verified))
         (check-equal? (hash-ref r 'outcome) "verified-task-completion")
         (check-true (hash-ref r 'restored)))
       (check-equal? (hash-ref (campaign-totals (campaign-state d)) 'unresolved) 0)))))

(test-case "single-arm recovery run validates without a comparison partner"
  (with-campaign-directory (lambda (d)
                             (define cust (make-custodian))
                             (parameterize ([current-custodian cust])
                               (define listener (tcp-listen 0 16 #t "127.0.0.1"))
                               (define-values (_ port _a _b) (tcp-addresses listener #t))
                               (define actions
                                 (list (put "parse.rkt" parse-src)
                                       'stop
                                       (put "render.rkt" render-src)
                                       'stop
                                       (list "read" (hasheq 'path "parse.rkt"))
                                       (put "parse.rkt" parse-src)
                                       'stop
                                       (list "read" (hasheq 'path "render.rkt"))
                                       (put "render.rkt" render-src)
                                       'stop))
                               (serve! listener actions void)
                               (define outcome-box (box #f))
                               (define result
                                 (run-c1-pair d
                                              #:loopback-port port
                                              #:arms '(B)
                                              #:progress-interrupt? #t
                                              #:outcome-box outcome-box))
                               (check-equal? (length (hash-ref result 'records)) 1)
                               (for ([r (in-list (hash-ref result 'records))])
                                 (check-equal? (hash-ref r 'arm) "B")
                                 (check-equal? (hash-ref r 'outcome) "verified-task-completion")
                                 (check-true (hash-ref r 'restored)))
                               (check-false (unbox outcome-box))))))

(test-case "unexpected unavailable tool is a refusal, never a pass"
  (with-campaign-directory
   (lambda (d)
     (define cust (make-custodian))
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 8 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (serve! listener (list (put "outside" "bad") 'stop) void)
       (define outcome-box (box #f))
       (check-exn
        exn:fail?
        (lambda ()
          (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box)))
       (check-equal? (unbox outcome-box) 'tool-policy-refusal)))))

(test-case "missing C1 exercise is classified, never a pass"
  (with-campaign-directory
   (lambda (d)
     (define cust (make-custodian))
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 16 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define peer (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
       (define settings (hasheq 'thinking (hasheq 'type "enabled") 'reasoning-effort "low"))
       (define actions
         (append*
          (make-list 2 (list (put "parse.rkt" parse-src) 'stop (put "render.rkt" render-src) 'stop))))
       (serve! listener actions void)
       (define outcome-box (box #f))
       (check-exn exn:fail?
                  (lambda ()
                    (parameterize ([current-suppress-checkpoint? #t]
                                   [current-live-authorization (hasheq 'endpoint
                                                                       peer
                                                                       'model
                                                                       "glm-5.3-flash"
                                                                       'api-key
                                                                       "loopback"
                                                                       'simulation?
                                                                       #t
                                                                       'thinking-field
                                                                       (hasheq 'type "enabled")
                                                                       'reasoning-effort-field
                                                                       "low"
                                                                       'manifest-sha256
                                                                       "diag")])
                      (run-c1-pair d
                                   #:endpoint peer
                                   #:arms '(B T)
                                   #:settings settings
                                   #:outcome-box outcome-box))))
       (check-equal? (unbox outcome-box) 'missing-capability-exercise)))))

(test-case "failure classification names every explicit non-pass outcome"
  (check-equal? (failure-outcome "missing-capability-exercise") 'missing-capability-exercise)
  (check-equal? (failure-outcome "task-failure") 'task-failure)
  (check-equal? (failure-outcome "ceiling reached") 'budget-exhaustion)
  (check-equal? (failure-outcome "permission denied") 'tool-policy-refusal)
  (check-equal? (failure-outcome "network error") 'infrastructure-failure)
  (check-equal? (failure-outcome "opaque") 'invalid-experimental-evidence))

(define-runtime-path here ".")
(define (find-manifest dir n)
  (cond
    [(zero? n) #f]
    [(file-exists? (build-path dir ".planning/v10307-research/STAGE-A-MANIFEST.json"))
     (build-path dir ".planning/v10307-research/STAGE-A-MANIFEST.json")]
    [else (find-manifest (simplify-path (build-path dir "..")) (sub1 n))]))

(test-case "loopback simulation cannot claim controlled-real-model evidence"
  (define manifest (or (find-manifest here 6) (error 'test "manifest not found")))
  (define ws (make-temporary-file "q-stage-a-evidence~a" 'directory))
  (file-or-directory-permissions ws #o700)
  (dynamic-wind
   void
   (lambda ()
     (check-exn exn:fail?
                (lambda ()
                  (parameterize ([current-stage-a-head "e8afc91c091da6c770c66b52fd678f05b51c3227"]
                                 [current-stage-a-peer "http://127.0.0.1:1/api/coding/paas/v4"]
                                 [current-stage-a-evidence 'controlled-real-model])
                    (run-stage-a! #:workspace ws #:manifest manifest)))))
   (lambda () (delete-directory/files ws))))

(test-case "full live-driver control flow completes on loopback without a real provider"
  (define manifest (or (find-manifest here 6) (error 'test "manifest not found")))
  (define ws (make-temporary-file "q-stage-a-sim~a" 'directory))
  (file-or-directory-permissions ws #o700)
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 32 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (define peer (format "http://127.0.0.1:~a/api/coding/paas/v4" port))
       (define actions
         (append*
          (make-list 4 (list (put "parse.rkt" parse-src) 'stop (put "render.rkt" render-src) 'stop))))
       (serve! listener actions void)
       (define report
         (parameterize ([current-stage-a-head "e8afc91c091da6c770c66b52fd678f05b51c3227"]
                        [current-stage-a-peer peer]
                        [current-stage-a-evidence 'deterministic-fixture])
           (run-stage-a! #:workspace ws #:manifest manifest)))
       (check-equal? (hash-ref report 'evidence-class) "deterministic-fixture")
       (check-equal? (length (hash-ref report 'runs)) 2)
       (check-equal? (hash-ref report 'run-count) 4)
       (check-equal? (for/list ([pair (in-list (hash-ref report 'runs))])
                       (hash-ref pair 'arms))
                     (list (list "B" "T") (list "T" "B")))
       ;; The complete report must survive JSON serialization and reload.
       (define report-path (build-path ws "stage-a-report.json"))
       (call-with-output-file report-path
                              #:exists 'truncate/replace
                              (lambda (o)
                                (write-json report o)
                                (newline o)))
       (define reloaded (call-with-input-file report-path read-json))
       (check-equal? (hash-ref reloaded 'run-count) 4)
       (check-equal? (for/list ([pair (in-list (hash-ref reloaded 'runs))])
                       (hash-ref pair 'arms))
                     (list (list "B" "T") (list "T" "B")))
       (for ([pair (in-list (hash-ref reloaded 'runs))])
         (check-false (hash-ref pair 'outcome-box))
         (for ([r (in-list (hash-ref (hash-ref pair 'result) 'records))])
           (check-equal? (hash-ref r 'outcome) "verified-task-completion")))
       (check-equal? (length (hash-ref report 'serialized-observations)) 16)
       (for ([o (in-list (hash-ref report 'serialized-observations))])
         (check-equal? (hash-ref o 'reasoning-effort) "low")
         (check-equal? (hash-ref (hash-ref o 'thinking) 'type) "enabled"))))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files ws))))
