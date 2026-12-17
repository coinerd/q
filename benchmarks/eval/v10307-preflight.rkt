#lang racket/base

;; benchmarks/eval/v10307-preflight.rkt
;; v1.03.07 W4/W5 (#10316/#10317): offline qualification gates and readiness
;; record. This module checks configuration and code seams only; it never
;; runs a provider, consumes quota, promotes a default or publishes anything.

(require json
         (only-in "../../runtime/settings-query.rkt" v103-activation-flag-keys v103-session-flag)
         (only-in "real-provider.rkt"
                  exn:fail:controlled-run?
                  exn:fail:controlled-run-code
                  make-controlled-config
                  make-controlled-identity
                  make-controlled-ceilings
                  make-live-provider-producer
                  evidence-classes
                  assert-evidence-class-separation!)
         (only-in "coding.rkt" current-coding-price-table)
         (only-in "activation-probe.rkt" activation-evidence-class)
         (only-in "v10307-backend.rkt" verify-backend! fixed-backend)
         (only-in "v10307-campaign.rkt" check-plan-caps! campaign-plan)
         (only-in "v10307-workloads.rkt" comparison-workloads workload-definitions))

(provide qualification-gates
         offline-qualification-checks
         qualification-record)

;; Blocking gates are the focused offline suites and the invariant checks.
;; Broad regression is delegated to protected CI, not asserted locally.
(define qualification-gates
  (list
   (hasheq 'name
           "w1-thinking-serialization"
           'command
           "raco test tests/test-openai-compatible.rkt"
           'evidence-class
           "deterministic-fixture"
           'blocking?
           #t)
   (hasheq 'name
           "w1-backend-fixtures"
           'command
           "raco test tests/test-v10307-backend.rkt"
           'evidence-class
           "deterministic-fixture"
           'blocking?
           #t)
   (hasheq 'name
           "w2-workloads"
           'command
           "raco test tests/test-v10307-workloads.rkt"
           'evidence-class
           "deterministic-fixture"
           'blocking?
           #t)
   (hasheq 'name
           "w2-w3-campaign"
           'command
           "raco test tests/test-v10307-campaign.rkt"
           'evidence-class
           "deterministic-fixture"
           'blocking?
           #t)
   (hasheq
    'name
    "existing-controlled-harness"
    'command
    "raco test tests/test-controlled-campaign.rkt tests/test-campaign-accounting.rkt tests/test-eval-real-provider.rkt"
    'evidence-class
    "deterministic-fixture"
    'blocking?
    #t)
   (hasheq 'name
           "protected-ci-regression"
           'command
           "CI workflow (delegated)"
           'evidence-class
           "deterministic-fixture"
           'blocking?
           #t)))

(define (code-of thunk)
  (with-handlers ([exn:fail:controlled-run? exn:fail:controlled-run-code])
    (thunk)
    #f))

;; A controlled config that is authorized only on paper: constructing the
;; producer is safe; invoking it must still refuse network I/O.
(define (closed-config)
  (make-controlled-config #:authorized? #t
                          #:identity
                          (make-controlled-identity #:requested-provider "glm-5.3-flash"
                                                    #:requested-model "glm-5.3-flash"
                                                    #:effective-provider "glm-5.3-flash"
                                                    #:effective-model "glm-5.3-flash"
                                                    #:requested-reasoning (hasheq 'effort "low")
                                                    #:effective-reasoning (hasheq 'effort "low"))
                          #:ceilings (make-controlled-ceilings #:input-tokens 100000
                                                               #:output-tokens 8000
                                                               #:provider-quota 15
                                                               #:spend-usd 0.01
                                                               #:retries 0
                                                               #:wall-ms 300000)
                          #:evidence-class 'deterministic-fixture
                          #:tool-set '("read" "edit" "write" "bash")))

(define (offline-qualification-checks)
  (define config
    (hasheq 'default-provider
            "zai-coding-plan"
            'providers
            (hash "glm-5.3-flash"
                  (hasheq 'base-url
                          (hash-ref fixed-backend 'endpoint)
                          'model
                          (hash-ref fixed-backend 'model)
                          'max-tokens
                          131072))))
  (define defaults-off?
    (for/and ([key (in-list v103-activation-flag-keys)])
      (eq? (v103-session-flag (hash) key) #f)))
  (define live-closed?
    (parameterize ([current-coding-price-table (hash "glm-5.3-flash" (cons 1.0 2.0))])
      (eq? (code-of (lambda ()
                      (define producer
                        (make-live-provider-producer (closed-config) #:provider-config #f))
                      (producer #f #f #f)))
           'authorization-required)))
  (define evidence-separated?
    (and (equal? evidence-classes '(deterministic-fixture observational controlled-real-model))
         (eq? (code-of (lambda ()
                         (assert-evidence-class-separation!
                          (list (hasheq 'evidence-class "deterministic-fixture")
                                (hasheq 'evidence-class "controlled-real-model")))))
              'evidence-class-mixing)
         (eq? activation-evidence-class 'observational)))
  (define plan-valid?
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (check-plan-caps!)
      #t))
  (define backend-ok?
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (eq? (hash-ref (verify-backend! config) 'identity-ok) #t)))
  (define workload-matrix-frozen?
    (and (= 6 (length workload-definitions)) (= 6 (length comparison-workloads))))
  (hasheq 'evidence-class
          "deterministic-fixture"
          'activation-defaults-preserved?
          (and defaults-off? #t)
          'live-provider-closed?
          (and live-closed? #t)
          'evidence-classes-disjoint?
          (and evidence-separated? #t)
          'campaign-plan-caps-valid?
          (and plan-valid? #t)
          'backend-verification-ok?
          (and backend-ok? #t)
          'workload-matrix-frozen?
          (and workload-matrix-frozen? #t)))

(define (qualification-record)
  (define checks (offline-qualification-checks))
  (hasheq
   'evidence-class
   "deterministic-fixture"
   'baseline-commit
   "545540b8a023fba7ffa6536da60b99801870b57b"
   'milestone
   924
   'issues
   (list 10313 10314 10315 10316 10317)
   'gates
   qualification-gates
   'checks
   checks
   'campaign-runs
   (length campaign-plan)
   'live-calls
   0
   'defaults-promoted?
   #f
   'capability-activated?
   #f
   'published?
   #f
   'blockers
   (list
    "written owner authorization with expiry for any live stage"
    "#10270 prerequisites: Z.ai permission for q, exact billing route/model, quota rules, no-overage bounds"
    "fail-closed alias/model/thinking/quota proof at dispatch before every attempted run")))

(module+ main
  (write-json (qualification-record)))
