#lang racket/base

;; benchmarks/mission/provider-failures.rkt — deterministic provider failure
;; characterization for v1.02.05 W0/W3. Exercises the production
;; call-with-provider-retry boundary directly with typed provider errors and a
;; zero-scale backoff clock, so outcomes depend on policy rather than timing.
;;
;; v1.02.06 W3 (issue #10208): the module is now requirable without side
;; effects — run-scenario is exported and the direct-run CLI/payload code
;; moved into `module+ main`. The five legacy scenarios and the direct-run
;; JSON output are unchanged. For the W3 eval harness, run-scenario gained
;; ADDITIVE optional keywords only (#:partial-recovery?,
;; #:partial-recovery-min-chars, #:health-tracker, #:health-now-proc,
;; #:capture-proc, #:cancel-after-adaptation?); no existing keyword or
;; default changed and the boundary call keeps its legacy initial context
;; and settings.
;;
;; Observation contract for #:capture-proc (W3 eval harness only; absent
;; #:capture-proc the code path is byte-for-byte the legacy one):
;;   {kind: 'event,   name, payload}   — every bus event, oldest first
;;   {kind: 'attempt, n, ctx, settings,
;;    wait-ms, result-ok?}             — per attempt-proc invocation; the
;;                                      (context, settings) pair is recorded,
;;                                      never mutated by the harness, and
;;                                      wait-ms is monotonic time around the
;;                                      scripted failure thunk
;;   {kind: 'final,   exn, outcome,
;;    retry-exhausted?, retry-cancelled?,
;;    provider-error?, category, status-code,
;;    context-keys, partial-messages?,
;;    cancelled?, health-failures}     — final handler classification;
;;                                      exn is #f on success

(require racket/base
         racket/list
         racket/string
         json
         (only-in "../../runtime/provider-retry.rkt"
                  call-with-provider-retry
                  current-provider-retry-max-retries
                  default-partial-recovery-min-chars)
         (only-in "../../runtime/auto-retry.rkt"
                  current-auto-retry-sleep-scale
                  current-random-source
                  classify-error
                  retry-cancelled?
                  find-retry-exhausted
                  retry-exhausted-original-exn)
         (only-in "../../runtime/provider-health.rkt" recent-failure-count)
         (only-in "../../llm/provider-errors.rkt"
                  raise-provider-error
                  provider-error
                  provider-error?
                  provider-error-category
                  provider-error-status-code
                  provider-error-context)
         (only-in "../../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../../util/event/event.rkt" event-ev event-payload)
         (only-in "../../util/exn.rkt"
                  exn:fail:stream-error?
                  exn:fail:stream-error-partial-messages
                  exn:fail:stream-error-original-exn)
         (only-in "../../util/cancellation.rkt"
                  make-cancellation-token
                  cancel-token!
                  cancellation-token-cancelled?)
         (only-in "../../util/version.rkt" q-version))

(provide run-scenario)

;; ------------------------------------------------------------
;; Capture-side classification helpers (W3; used only when
;; #:capture-proc is supplied)
;; ------------------------------------------------------------

(define (sorted-context-keys e)
  (sort (hash-keys (provider-error-context e)) symbol<?))

;; chain-partial-messages?: does the final exception chain still carry
;; partial messages? Walks exn:fail:stream-error wrappers.
(define (chain-partial-messages? e)
  (let loop ([x e])
    (cond
      [(exn:fail:stream-error? x)
       (or (pair? (exn:fail:stream-error-partial-messages x))
           (let ([orig (exn:fail:stream-error-original-exn x)]) (and orig (loop orig))))]
      [else #f])))

;; final-observation: classify the final handler result for the eval
;; harness. `e` is #f on success. retry-exhausted metadata is deep-unwrapped
;; so the wrapped original error drives category/status/context evidence.
(define (final-observation e outcome token health health-now-proc)
  (define rex (and e (find-retry-exhausted e)))
  (define classified (or (and rex (retry-exhausted-original-exn rex)) e))
  (hasheq 'kind
          'final
          'exn
          e
          'outcome
          outcome
          'retry-exhausted?
          (and rex #t)
          'retry-cancelled?
          (and e (retry-cancelled? e))
          'provider-error?
          (and e (provider-error? e))
          'category
          (cond
            [(not e) #f]
            [(provider-error? e) (provider-error-category e)]
            [(and classified (provider-error? classified)) (provider-error-category classified)]
            [else (classify-error classified)])
          'status-code
          (cond
            [(not e) #f]
            [(provider-error? e) (provider-error-status-code e)]
            [(and classified (provider-error? classified)) (provider-error-status-code classified)]
            [else #f])
          'context-keys
          (cond
            [(not e) '()]
            [(provider-error? e) (sorted-context-keys e)]
            [(and classified (provider-error? classified)) (sorted-context-keys classified)]
            [else '()])
          'partial-messages?
          (and e (chain-partial-messages? e))
          'cancelled?
          (cancellation-token-cancelled? token)
          'health-failures
          (if health
              (recent-failure-count health #:now-proc health-now-proc)
              0)))

;; ------------------------------------------------------------
;; Boundary driver
;; ------------------------------------------------------------

(define (run-scenario name
                      failure-thunk
                      #:max-retries [max-retries 2]
                      #:cancel-on-retry? [cancel? #f]
                      #:partial-recovery? [partial-recovery? #f]
                      #:partial-recovery-min-chars
                      [partial-min-chars default-partial-recovery-min-chars]
                      #:health-tracker [health #f]
                      #:health-now-proc [health-now-proc #f]
                      #:capture-proc [capture #f]
                      #:cancel-after-adaptation? [cancel-after-adapt? #f])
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
  ;; W3: full event tap for the eval harness (every bus event, oldest first
  ;; at the driver).
  (when capture
    (subscribe! bus
                (lambda (evt)
                  (capture (hasheq 'kind 'event 'name (event-ev evt) 'payload (event-payload evt))))))
  ;; W3: one-shot cancellation after the first PN-6 adaptation event; the
  ;; token fires during the on-retry callback, so the next backoff raises
  ;; retry-cancelled before any further attempt. cancel-token! is idempotent.
  (when cancel-after-adapt?
    (subscribe! bus
                (lambda (_evt) (cancel-token! token))
                #:filter (lambda (evt) (equal? (event-ev evt) "provider.adaptive-retry"))))
  (define (attempt ctx settings)
    (define n (add1 (unbox attempts)))
    (set-box! attempts n)
    (if capture
        (let ([t0 (current-inexact-milliseconds)])
          (with-handlers ([(lambda (_) #t) (lambda (e)
                                             (define dt (- (current-inexact-milliseconds) t0))
                                             (capture (hasheq 'kind
                                                              'attempt
                                                              'n
                                                              n
                                                              'ctx
                                                              ctx
                                                              'settings
                                                              settings
                                                              'wait-ms
                                                              dt
                                                              'result-ok?
                                                              #f))
                                             (raise e))])
            (define result (failure-thunk n))
            (define dt (- (current-inexact-milliseconds) t0))
            (capture
             (hasheq 'kind 'attempt 'n n 'ctx ctx 'settings settings 'wait-ms dt 'result-ok? #t))
            result))
        (failure-thunk n)))
  (define started (current-inexact-milliseconds))
  (define outcome
    (parameterize ([current-auto-retry-sleep-scale 0.0]
                   [current-provider-retry-max-retries max-retries]
                   [current-random-source (lambda () 1.0)])
      (with-handlers ([(lambda (_) #t)
                       (lambda (e)
                         (define outcome-sym
                           (cond
                             [(provider-error? e) (provider-error-category e)]
                             [(and (exn:fail? e)
                                   (string-contains? (string-downcase (exn-message e))
                                                     "cancellation"))
                              'cancelled]
                             [else 'error]))
                         (when capture
                           (capture (final-observation e outcome-sym token health health-now-proc)))
                         outcome-sym)])
        (call-with-provider-retry attempt
                                  '()
                                  (hasheq)
                                  bus
                                  "provider-failure-benchmark"
                                  name
                                  30
                                  #:partial-recovery partial-recovery?
                                  #:partial-recovery-min-chars partial-min-chars
                                  #:health-tracker health
                                  #:cancellation-token token)
        (when capture
          (capture (final-observation #f 'success token health health-now-proc)))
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

;; ------------------------------------------------------------
;; Legacy direct-run scenarios
;; ------------------------------------------------------------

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

;; ------------------------------------------------------------
;; Direct-run CLI (unchanged behavior; moved out of the module top level
;; so the module can be required without side effects)
;; ------------------------------------------------------------

(module+ main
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
    (hasheq 'meta
            (hasheq 'mission
                    (string-append "v" q-version)
                    'boundary
                    "production call-with-provider-retry"
                    'backoff-scale
                    0.0)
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
            (hash-ref r 'cancelled?))))
