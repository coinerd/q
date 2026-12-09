#lang racket/base

;; benchmarks/mission/provider-failures.rkt — deterministic provider failure
;; characterization for v1.02.05 W0/W3. Exercises the production
;; call-with-provider-retry boundary directly with typed provider errors and a
;; zero-scale backoff clock, so outcomes depend on policy rather than timing.

(require racket/base
         racket/list
         racket/string
         json
         (only-in "../../runtime/provider-retry.rkt"
                  call-with-provider-retry
                  current-provider-retry-max-retries)
         (only-in "../../runtime/auto-retry.rkt" current-auto-retry-sleep-scale current-random-source)
         (only-in "../../llm/provider-errors.rkt"
                  raise-provider-error
                  provider-error?
                  provider-error-category)
         (only-in "../../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../../util/event/event.rkt" event-ev event-payload)
         (only-in "../../util/cancellation.rkt"
                  make-cancellation-token
                  cancel-token!
                  cancellation-token-cancelled?))

(define (run-scenario name
                      failure-thunk
                      #:max-retries [max-retries 2]
                      #:cancel-on-retry? [cancel? #f])
  (define bus (make-event-bus))
  (define token (make-cancellation-token))
  (define attempts (box 0))
  (define retry-events (box '()))
  (subscribe! bus
              (lambda (evt)
                (set-box! retry-events (cons (event-payload evt) (unbox retry-events)))
                (when cancel?
                  (cancel-token! token)))
              #:filter (lambda (evt) (equal? (event-ev evt) "auto-retry.start")))
  (define (attempt _ctx _settings)
    (define n (add1 (unbox attempts)))
    (set-box! attempts n)
    (failure-thunk n))
  (define started (current-inexact-milliseconds))
  (define outcome
    (parameterize ([current-auto-retry-sleep-scale 0.0]
                   [current-provider-retry-max-retries max-retries]
                   [current-random-source (lambda () 1.0)])
      (with-handlers ([(lambda (_) #t) (lambda (e)
                                         (cond
                                           [(provider-error? e) (provider-error-category e)]
                                           [(and (exn:fail? e)
                                                 (string-contains? (string-downcase (exn-message e))
                                                                   "cancellation"))
                                            'cancelled]
                                           [else 'error]))])
        (call-with-provider-retry attempt
                                  '()
                                  (hasheq)
                                  bus
                                  "provider-failure-benchmark"
                                  name
                                  30
                                  #:cancellation-token token)
        'success)))
  (define elapsed (- (current-inexact-milliseconds) started))
  (hasheq 'scenario
          name
          'outcome
          (format "~a" outcome)
          'attempts
          (unbox attempts)
          'retries
          (length (unbox retry-events))
          'cancelled?
          (cancellation-token-cancelled? token)
          'elapsed-ms
          elapsed))

(define scenarios
  (list (cons "rate-limit-recovers"
              (lambda (n)
                (if (= n 1)
                    (raise-provider-error "scenario-failure: 429 rate limited" 'rate-limit 429)
                    'provider-result)))
        (cons "transient-5xx-recovers"
              (lambda (n)
                (if (<= n 2)
                    (raise-provider-error "scenario-failure: 503 unavailable" 'server 503)
                    'provider-result)))
        (cons "auth-not-retried"
              (lambda (_n) (raise-provider-error "scenario-failure: 401 unauthorized" 'auth 401)))
        (cons "rate-limit-exhausts"
              (lambda (_n)
                (raise-provider-error "scenario-failure: quota exhausted" 'rate-limit 429)))
        (cons "cancel-during-backoff"
              (lambda (n)
                (if (= n 1)
                    (raise-provider-error "scenario-failure: 429 rate limited" 'rate-limit 429)
                    'provider-result)))))

(define out-file #f)
(let loop ([args (vector->list (current-command-line-arguments))])
  (cond
    [(null? args) (void)]
    [(string=? (car args) "--out")
     (set! out-file (cadr args))
     (loop (cddr args))]
    [else (error 'provider-failures "unknown argument: ~a" (car args))]))

(define results
  (for/list ([scenario (in-list scenarios)])
    (define name (car scenario))
    (run-scenario name
                  (cdr scenario)
                  #:max-retries 2
                  #:cancel-on-retry? (string=? name "cancel-during-backoff"))))

(define payload
  (hasheq
   'meta
   (hasheq 'mission "v1.02.05" 'boundary "production call-with-provider-retry" 'backoff-scale 0.0)
   'results
   results))

(cond
  [out-file
   (call-with-output-file out-file
                          (lambda (port)
                            (write-json payload port)
                            (newline port))
                          #:exists 'replace)
   (printf "provider failure characterization written to ~a\n" out-file)]
  [else
   (write-json payload)
   (newline)])

(for ([r (in-list results)])
  (printf "~a: outcome=~a attempts=~a retries=~a cancelled=~a\n"
          (hash-ref r 'scenario)
          (hash-ref r 'outcome)
          (hash-ref r 'attempts)
          (hash-ref r 'retries)
          (hash-ref r 'cancelled?)))
