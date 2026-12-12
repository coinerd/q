#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; tests/test-eval-real-provider.rkt — W1 qualification of the controlled
;; real-model evaluation harness. No paid/network provider is ever called:
;; the harness is qualified with scripted provider impls injected through
;; the runner seam, plus deterministic negative controls.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/string
         (only-in "../benchmarks/mission/provider.rkt"
                  make-scripted-provider
                  scripted-provider-impl
                  sanitize-provider-preview
                  scripted-provider?
                  provider-call-count
                  provider-input-tokens)
         (only-in "../benchmarks/mission/missions.rkt" mission-spec-script mission-spec-name)
         (only-in "../benchmarks/mission/runner.rkt" current-provider-factory)
         (only-in "../llm/provider.rkt" provider-name provider-send)
         (only-in "../llm/model.rkt" make-model-request)
         (only-in "../util/message/message.rkt" make-message message->jsexpr)
         (only-in "../util/content/content-parts.rkt" text-part)
         (only-in "../benchmarks/eval/coding.rkt"
                  lookup-coding-task
                  coding-task-spec
                  coding-additive-keys
                  current-coding-price-table)
         "../benchmarks/eval/real-provider.rkt")

(define scripted-name "scripted-deterministic")
(define default-final-text "Bug fix verified: add now returns the sum of its arguments.")

;; Qualification uses a deterministic price table; no network is involved.
(current-coding-price-table (hash scripted-name (cons 1.0 2.0)))

(define (scripted-impl-producer name)
  (lambda (spec project _sessions)
    (scripted-provider-impl (make-scripted-provider ((mission-spec-script spec) project)
                                                    #:name name))))

(define (claim-only-impl-producer name)
  (lambda (_spec _project _sessions)
    (define script
      (list (list (list 'text default-final-text)
                  (list 'usage (hasheq 'inputTokens 10 'outputTokens 20)))))
    (scripted-provider-impl (make-scripted-provider script #:name name))))

;; A real model will not emit the scripted benchmark's expected final text.
;; Its status is therefore 'mismatch, but independent file checks can still
;; establish completion; this control pins that distinction.
(define (mismatched-final-text-producer name)
  (lambda (spec project _sessions)
    (define script ((mission-spec-script spec) project))
    (define altered
      (for/list ([step (in-list script)])
        (cond
          [(and (pair? step) (pair? (car step)) (eq? (caar step) 'text))
           (list (list 'text "agent says done") (cadr step))]
          [else step])))
    (scripted-provider-impl (make-scripted-provider altered #:name name))))

(define (test-identity #:model [model scripted-name]
                       #:effective-model [effective-model model]
                       #:reasoning [reasoning (hasheq 'effort "default")]
                       #:effective-reasoning [effective-reasoning reasoning])
  (make-controlled-identity #:requested-provider scripted-name
                            #:requested-model model
                            #:effective-provider scripted-name
                            #:effective-model effective-model
                            #:requested-reasoning reasoning
                            #:effective-reasoning effective-reasoning))

(define roomy-ceilings
  (make-controlled-ceilings #:input-tokens 1000000
                            #:output-tokens 1000000
                            #:provider-quota 100
                            #:spend-usd 1000.0
                            #:retries 20
                            #:wall-ms 120000))

(define (test-config #:authorized? [authorized? #t]
                     #:identity [identity (test-identity)]
                     #:ceilings [ceilings roomy-ceilings]
                     #:evidence-class [evidence-class 'controlled-real-model]
                     #:flags
                     [flags (list "--authorize-controlled-run" (format "--model ~a" scripted-name))])
  (make-controlled-config #:authorized? authorized?
                          #:identity identity
                          #:ceilings ceilings
                          #:tool-set (list "read" "edit" "write" "bash")
                          #:evidence-class evidence-class
                          #:flags flags))

(define (code-of thunk)
  (with-handlers ([exn:fail:controlled-run? exn:fail:controlled-run-code])
    (thunk)
    #f))

;; ------------------------------------------------------------
;; Authorization + identity
;; ------------------------------------------------------------

(define authorization-tests
  (test-suite "authorization and identity"
    (test-case "matching requested and effective identity is accepted"
      (define ident (test-identity))
      (check-eq? (check-identity! ident) ident)
      (define cfg (test-config))
      (check-eq? (authorize-controlled-run! cfg) cfg))
    (test-case "identity model mismatch is refused before any run"
      (define ident (test-identity #:model "requested-model" #:effective-model "other-model"))
      (check-equal? (code-of (lambda () (check-identity! ident))) 'identity-model-mismatch)
      (check-equal? (code-of (lambda () (authorize-controlled-run! (test-config #:identity ident))))
                    'identity-model-mismatch))
    (test-case "reasoning-config mismatch is refused"
      (define ident
        (test-identity #:reasoning (hasheq 'effort "high")
                       #:effective-reasoning (hasheq 'effort "default")))
      (check-equal? (code-of (lambda () (check-identity! ident)))
                    'identity-reasoning-config-mismatch))
    (test-case "missing authorization is refused"
      (check-equal? (code-of (lambda () (authorize-controlled-run! (test-config #:authorized? #f))))
                    'authorization-required))
    (test-case "missing and negative ceilings are refused"
      (define incomplete (make-controlled-ceilings #:input-tokens 10 #:output-tokens 10))
      (check-equal? (code-of (lambda () (check-ceilings! incomplete))) 'invalid-ceiling)
      (define negative
        (make-controlled-ceilings #:input-tokens -1
                                  #:output-tokens 10
                                  #:provider-quota 10
                                  #:spend-usd 10.0
                                  #:retries 10
                                  #:wall-ms 10000))
      (check-equal? (code-of (lambda () (check-ceilings! negative))) 'invalid-ceiling))
    (test-case "spend ceiling without a price table is refused"
      (parameterize ([current-coding-price-table #f])
        (check-equal? (code-of (lambda () (authorize-controlled-run! (test-config))))
                      'spend-ceiling-unpriced)))
    (test-case "provider impl that overrides effective identity is refused"
      (define spec (coding-task-spec (lookup-coding-task 'bug-fix)))
      (define impl ((scripted-impl-producer "rogue-provider") spec (current-directory) #f))
      (check-equal? (code-of (lambda () (verify-provider-identity! impl (test-config))))
                    'identity-override-detected))))

;; ------------------------------------------------------------
;; Ceilings + infrastructure classification
;; ------------------------------------------------------------

(define ceiling-tests
  (test-suite "resource ceilings and infra classification"
    (test-case "enforce-ceiling! refuses an overrun with a structured code"
      (check-equal? (enforce-ceiling! 'input-tokens 50 100) 50)
      (check-equal? (code-of (lambda () (enforce-ceiling! 'input-tokens 101 100)))
                    'ceiling-input-tokens-exceeded))
    (test-case "ceiling breach classifies as infra-failure, never capability"
      (define e
        (with-handlers ([exn:fail:controlled-run? values])
          (enforce-ceiling! 'output-tokens 201 200)))
      (check-equal? (classify-controlled-exn e) 'infra-failure)
      (define rec (hasheq 'status 'mismatch 'verified-completion? #f 'infra-failure? #t))
      (check-equal? (classify-terminal-outcome rec) 'infra-failure)
      (check-false (capability-failure? rec)))
    (test-case "a bare success claim with no verification is unverified"
      (define rec (hasheq 'status 'ok 'verified-completion? #f 'final-text default-final-text))
      (check-equal? (classify-terminal-outcome rec) 'unverified-claim)
      (check-equal? (classify-terminal-outcome (hash-set rec 'verified-completion? #t))
                    'verified-completion))))

;; ------------------------------------------------------------
;; Controlled rounds with scripted providers (no network)
;; ------------------------------------------------------------

(define happy-records (box '()))

(define controlled-run-tests
  (test-suite "controlled coding rounds"
    (test-case "a scripted controlled round records identity, tokens, cost and verified completion"
      (parameterize ([current-coding-price-table (hash scripted-name (cons 1.0 2.0))])
        (define cfg (test-config))
        (define rec
          (run-controlled-coding-task (lookup-coding-task 'bug-fix)
                                      0
                                      cfg
                                      (scripted-impl-producer scripted-name)))
        (set-box! happy-records (cons rec (unbox happy-records)))
        (check-equal? (hash-ref rec 'status) 'ok)
        (check-true (hash-ref rec 'verified-completion?))
        (check-equal? (hash-ref rec 'terminal-outcome) 'verified-completion)
        (check-equal? (hash-ref rec 'evidence-class) 'controlled-real-model)
        (check-equal? (hash-ref rec 'variant) 'controlled-real-model)
        (check-equal? (hash-ref rec 'task-id) 'bug-fix)
        (check-false (hash-ref rec 'infra-failure?))
        (check-false (capability-failure? rec))
        ;; identity is exact and symmetric
        (define ident (hash-ref rec 'identity))
        (check-equal? (hash-ref ident 'requested-provider) (hash-ref ident 'effective-provider))
        (check-equal? (hash-ref ident 'requested-model) (hash-ref ident 'effective-model))
        (check-equal? (hash-ref ident 'reasoning-config) (hasheq 'effort "default"))
        ;; frozen additive schema survives the controlled path
        (for ([k (in-list coding-additive-keys)])
          (check-true (hash-has-key? rec k) (format "missing additive key ~a" k)))
        ;; honest accounting from the wrapper, not from the scripted fixture
        (check-true (> (hash-ref rec 'provider-input-tokens) 0))
        (check-true (> (hash-ref rec 'provider-output-tokens) 0))
        (check-true (> (hash-ref rec 'provider-calls) 0))
        (check-true (> (hash-ref rec 'cost-usd) 0))
        (check-equal? (hash-ref rec 'cost-per-completed-task) (hash-ref rec 'cost-usd))
        (check-equal? (hash-ref rec 'tokens-per-completed-task)
                      (+ (hash-ref rec 'provider-input-tokens)
                         (hash-ref rec 'provider-output-tokens)))
        (check-true (> (length (hash-ref rec 'provider-transcript)) 0))))
    (test-case "a ceiling breach during a controlled run is an infra-failure"
      (parameterize ([current-coding-price-table (hash scripted-name (cons 1.0 2.0))])
        (define cfg
          (test-config #:ceilings (make-controlled-ceilings #:input-tokens 1
                                                            #:output-tokens 1000000
                                                            #:provider-quota 100
                                                            #:spend-usd 1000.0
                                                            #:retries 20
                                                            #:wall-ms 120000)))
        (define rec
          (run-controlled-coding-task (lookup-coding-task 'bug-fix)
                                      0
                                      cfg
                                      (scripted-impl-producer scripted-name)))
        (check-true (hash-ref rec 'infra-failure?))
        (check-equal? (hash-ref rec 'terminal-outcome) 'infra-failure)
        (check-false (hash-ref rec 'verified-completion?))
        (check-false (capability-failure? rec))
        (check-equal? (hash-ref rec 'infra-failure-code) 'ceiling-input-tokens-exceeded)))
    (test-case "the evaluated agent's bare success claim is not verified completion"
      (parameterize ([current-coding-price-table (hash scripted-name (cons 1.0 2.0))])
        (define cfg (test-config))
        (define rec
          (run-controlled-coding-task (lookup-coding-task 'bug-fix)
                                      0
                                      cfg
                                      (claim-only-impl-producer scripted-name)))
        (check-equal? (hash-ref rec 'status) 'ok)
        (check-equal? (hash-ref rec 'final-text) default-final-text)
        (check-false (hash-ref rec 'verified-completion?))
        (check-equal? (hash-ref rec 'terminal-outcome) 'unverified-claim)))
    (test-case "independent checks verify completion despite a scripted-status mismatch"
      (parameterize ([current-coding-price-table (hash scripted-name (cons 1.0 2.0))])
        (define cfg (test-config))
        (define rec
          (run-controlled-coding-task (lookup-coding-task 'bug-fix)
                                      0
                                      cfg
                                      (mismatched-final-text-producer scripted-name)))
        (check-equal? (hash-ref rec 'status) 'mismatch)
        (check-true (hash-ref rec 'verified-completion?))
        (check-true (hash-ref rec 'recovery-success?))
        (check-equal? (hash-ref rec 'terminal-outcome) 'verified-completion)
        (check-false (capability-failure? rec))))
    (test-case "two scripted controlled rounds aggregate within one evidence class"
      (parameterize ([current-coding-price-table (hash scripted-name (cons 1.0 2.0))])
        (define cfg (test-config))
        (define rec
          (run-controlled-coding-task (lookup-coding-task 'bug-fix)
                                      1
                                      cfg
                                      (scripted-impl-producer scripted-name)))
        (define agg (aggregate-controlled-records (list rec (car (unbox happy-records)))))
        (check-equal? (hash-ref agg 'evidence-class) 'controlled-real-model)
        (check-equal? (hash-ref agg 'rounds) 2)
        (check-equal? (hash-ref agg 'verified-completions) 2)
        (check-equal? (hash-ref agg 'infra-failures) 0)
        (check-true (hash-ref agg 'all-verified?))
        (check-true (> (hash-ref agg 'total-cost-usd) 0))))))

;; ------------------------------------------------------------
;; Evidence class separation
;; ------------------------------------------------------------

(define class-separation-tests
  (test-suite "evidence class separation"
    (test-case "evidence classes are the declared disjoint set"
      (check-equal? (sort evidence-classes symbol<?)
                    '(controlled-real-model deterministic-fixture observational)))
    (test-case "aggregation across evidence classes is refused"
      (define a (hasheq 'evidence-class 'deterministic-fixture 'status 'ok 'verified-completion? #t))
      (define b (hasheq 'evidence-class 'controlled-real-model 'status 'ok 'verified-completion? #t))
      (check-equal? (assert-evidence-class-separation! (list a a)) 'deterministic-fixture)
      (check-equal? (code-of (lambda () (aggregate-controlled-records (list a b))))
                    'evidence-class-mixing))))

;; ------------------------------------------------------------
;; Redaction + manifest
;; ------------------------------------------------------------

(define redaction-tests
  (test-suite "redacted evidence and manifest"
    (test-case "secret-shaped text is removed by the shared sanitizer"
      (define secrets
        (list (cons "api_key=SUPERSECRET123" "SUPERSECRET123")
              (cons "Bearer sk-live-987654" "sk-live-987654")
              (cons (make-string 40 (integer->char 97)) (make-string 40 (integer->char 97)))))
      (for ([p (in-list secrets)])
        (define text (car p))
        (define secret (cdr p))
        (check-false (string-contains? (sanitize-provider-preview text) secret))
        (check-false (string-contains? (redact-evidence text) secret))))
    (test-case "manifest carries commit, racket version, flags, identity and ceilings"
      (define cfg (test-config #:flags (list "--authorize-controlled-run" "api_key=SUPERSECRET123")))
      (define manifest (build-execution-manifest cfg))
      ;; build-eval-meta deliberately falls back to "unknown" when git is
      ;; unavailable in the runner's environment; accept that documented form.
      (define commit (hash-ref manifest 'commit))
      (check-true (or (equal? commit "unknown") (regexp-match? #px"^[0-9a-f]{40}$" commit))
                  (format "unexpected manifest commit: ~a" commit))
      (check-pred string? (hash-ref manifest 'racket-version))
      (check-equal? (hash-ref manifest 'evidence-class) 'controlled-real-model)
      (check-equal? (hash-ref manifest 'ceilings) (ceilings-record roomy-ceilings))
      (check-equal? (hash-ref manifest 'tool-set) (list "read" "edit" "write" "bash"))
      (check-false (string-contains? (format "~a" manifest) "SUPERSECRET123"))
      (check-not-false (member "--authorize-controlled-run" (hash-ref manifest 'flags))))
    (test-case "recorded provider transcript is redacted"
      (define rec (car (unbox happy-records)))
      (for ([e (in-list (hash-ref rec 'provider-transcript))])
        (for ([k (in-list '(request-preview response-preview))])
          (define v (hash-ref e k #f))
          (when (string? v)
            (check-equal? v (sanitize-provider-preview v))))))))

;; ------------------------------------------------------------
;; Default-seam characterization (review finding B2)
;; ------------------------------------------------------------

(define seam-characterization-tests
  (test-suite "default provider factory preservation"
    (test-case "default factory reproduces the original scripted path"
      (define spec (coding-task-spec (lookup-coding-task 'bug-fix)))
      (define project (make-temporary-file "v103-seam-~a" 'directory))
      (define name (symbol->string (mission-spec-name spec)))
      (define-values (impl accounts _permission) ((current-provider-factory) spec project #f))
      (check-true (scripted-provider? accounts))
      (check-equal? (provider-name impl) name)
      ;; A direct construction of the pre-seam inline path must produce the
      ;; same scripted provider behavior for the same request and fixture.
      (define direct (make-scripted-provider ((mission-spec-script spec) project) #:name name))
      (define request
        (make-model-request
         (list (message->jsexpr
                (make-message "m1" #f 'user 'text (list (text-part "text" "hello")) 0 (hash))))
         '()
         (hash)))
      (check-equal? (provider-send impl request)
                    (provider-send (scripted-provider-impl direct) request))
      (check-equal? (provider-call-count accounts) (provider-call-count direct))
      (check-equal? (provider-input-tokens accounts) (provider-input-tokens direct))
      (delete-directory/files project))))

;; ------------------------------------------------------------
;; Run
;; ------------------------------------------------------------

(run-tests (test-suite "eval real-provider harness"
             authorization-tests
             ceiling-tests
             controlled-run-tests
             class-separation-tests
             redaction-tests
             seam-characterization-tests))
