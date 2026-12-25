#lang racket/base

;; benchmarks/eval/coding.rkt — deterministic coding-agent evaluation harness
;; (v1.02.06 W0, issue #10205).
;;
;; Reuses the v1.02.05 mission harness end-to-end: every coding task is a
;; `mission-spec` executed through `run-mission/checkout`, which builds its
;; runtime on `make-scripted-provider`. Provider-wait therefore remains the
;; scripted boundary measure (monotonic timing around the scripted response),
;; not network latency, and no network is used by default.
;;
;; Each coding task:
;;   - seeds fixture files into a fresh temp project via its `setup`;
;;   - scripts read-before-edit tool sequences (read/write/edit/bash);
;;   - asserts a final text outcome plus project-directory checks (file
;;     existence, content and absence) against the generated project;
;;   - seeds the corrected fixture via `correct` so checks can be exercised
;;     without a runtime round.
;;
;; Raw per-round records keep every mission metric key and add exactly the
;; `coding-additive-keys` effectiveness fields. `cost-per-completed-task` is
;; #f (JSON null-shaped absence) unless `current-coding-price-table` is
;; configured; `provider-transcript` is bounded and sanitized (secret-shaped
;; substrings redacted) and never carries raw secrets or full response
;; bodies. Controlled real-model metadata (variant, model-id, reasoning
;; configuration) is recorded as configuration, never as fabricated results.

(require racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../mission/missions.rkt"
                  mission-spec
                  mission-spec?
                  mission-spec-name
                  mission-spec-script
                  mission-spec-max-iterations)
         (only-in "../mission/provider.rkt" provider-call-records sanitize-provider-preview)
         (only-in "../mission/runner.rkt"
                  run-mission/checkout
                  remove-mission-dirs
                  aggregate-workload
                  median
                  current-mission-boundary)
         (only-in "../../interfaces/sdk.rkt" runtime-rt-session)
         (only-in "../../runtime/agent-session.rkt" close-session!)
         (only-in "../../tools/scheduler-execution.rkt" current-committed-tool-observer)
         ;; v1.03.11 W3 (#10367): additive trustworthy-completion controls
         ;; reuse the single production authority (no second verifier).
         (only-in "../../runtime/goal/goal-state.rkt" make-goal-check)
         (only-in "../../runtime/goal/workspace-revision.rkt"
                  revision-snapshot
                  current-revision-snapshot)
         (only-in "../../runtime/context-assembly/completion-verification.rkt"
                  current-completion-verification-enabled
                  classify-bound-completion-verification)
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-telemetry-event?
                  completion-gate-claims)
         (only-in "../../runtime/context-assembly/trusted-evidence.rkt"
                  current-verification-config
                  current-completion-attempts
                  produce-completion-evidence!
                  verification-expected-binding)
         "economy.rkt")

(provide (struct-out coding-task)
         coding-additive-keys
         current-coding-price-table
         all-coding-task-names
         lookup-coding-task
         run-coding-task
         aggregate-coding-task
         coding-record->jsexpr
         task-check-results
         test-fix-test-content
         interface-notes-content
         trustworthy-control-scenarios
         trustworthy-completion-control)

;; ------------------------------------------------------------
;; Additive record schema
;; ------------------------------------------------------------

;; Exactly the additive keys layered onto the mission metrics in W0.
(define coding-additive-keys
  '(task-id variant
            model-id
            reasoning-config
            tool-set
            budget
            verified-completion?
            recovery-success?
            human-interventions
            useful-progress
            abandoned-work
            repeated-ineffective-tool-calls
            verification-attempts
            time-per-completed-task-ms
            tokens-per-completed-task
            cost-per-completed-task
            provider-transcript))

;; The provider transcript is bounded to a fixed entry count and each text
;; preview to a fixed character count.
(define transcript-max-entries 32)
(define transcript-preview-max-chars 100)

;; Secret-shaped substrings are redacted by the shared provider sanitizer
;; before anything is recorded. Fixture text never contains secrets, but the
;; sanitization stays active so transcripts can never leak credentials.
(define (bound-transcript-text s)
  (if (<= (string-length s) transcript-preview-max-chars)
      s
      (string-append (substring s 0 transcript-preview-max-chars) "...")))

;; ------------------------------------------------------------
;; Price table
;; ------------------------------------------------------------

;; cost-per-completed-task stays #f unless a price table is configured.
;; Table shape: (hash model-id-string (cons input-usd-per-mtok output-usd-per-mtok)).
(define current-coding-price-table (make-parameter #f))

(define (price-table-cost model-id input-tokens output-tokens)
  (define table (current-coding-price-table))
  (define price (and table (hash-ref table model-id #f)))
  (and price
       (exact->inexact (/ (+ (* input-tokens (car price)) (* output-tokens (cdr price))) 1000000))))

;; ------------------------------------------------------------
;; Coding task struct
;; ------------------------------------------------------------

;; id              — symbol task kind (registry key)
;; description     — human-readable summary
;; variant         — symbol harness variant (only 'scripted in W0)
;; model-id        — provider identity recorded as configuration
;; reasoning-config — hash of reasoning configuration metadata
;; tool-set        — (listof string) tools the scripted sequence may use
;; budget          — iteration budget handed to the session (max-iterations)
;; spec            — mission-spec? from the v1.02.05 mission harness
;; defect-label    — symbol check label identifying the seeded defect
;; setup           : path-string? -> void ; seed the defective fixture files
;; correct         : path-string? -> void ; seed the intended end state
;; checks          — (listof (list symbol? (-> path-string? boolean?)))
(struct coding-task
        (id description
            variant
            model-id
            reasoning-config
            tool-set
            budget
            spec
            defect-label
            setup
            correct
            checks)
  #:transparent)

;; ------------------------------------------------------------
;; Project-directory check helpers
;; ------------------------------------------------------------

(define ((file-exists-check rel) dir)
  (file-exists? (build-path dir rel)))

(define ((file-contains-check rel needle) dir)
  (define path (build-path dir rel))
  (and (file-exists? path) (string-contains? (file->string path) needle)))

(define ((file-lacks-check rel needle) dir)
  (define path (build-path dir rel))
  (and (file-exists? path) (not (string-contains? (file->string path) needle))))

;; ------------------------------------------------------------
;; Fixture seeding
;; ------------------------------------------------------------

;; seed-file! returns a seeding thunk. Writes are deliberate replacements so
;; setup and correct are idempotent within one fresh project directory.
(define ((seed-file! rel content) dir)
  (define path (build-path dir rel))
  (make-directory* (path-only path))
  (with-output-to-file path (lambda () (display content)) #:exists 'replace))

;; Deterministic usage item per scripted turn keeps token accounting fixed.
(define (usage n)
  (list 'usage (hasheq 'inputTokens n 'outputTokens 20)))

;; ------------------------------------------------------------
;; Fixture contents
;; ------------------------------------------------------------

;; bug-fix: add returns a difference until the scripted agent fixes it.
(define bug-fix-seeded-content "#lang racket/base\n(define (add a b) (- a b))\n")
(define bug-fix-correct-content "#lang racket/base\n(define (add a b) (+ a b))\n")

;; feature: greet module is missing until the scripted agent adds it.
(define feature-app-content "#lang racket/base\n(define (run name) (string-append \"app:\" name))\n")
(define feature-greet-content
  (string-append "#lang racket/base\n"
                 "(define (greet name) (string-append \"Hello, \" name \"!\"))\n"
                 "(provide greet)\n"))

;; refactor: two functions duplicate the log prefix until it is extracted.
(define refactor-seeded-content
  (string-append "#lang racket/base\n"
                 "(define (log-info msg) (displayln (string-append \"log: \" msg)))\n"
                 "(define (log-error msg) (displayln (string-append \"log: \" msg)))\n"))
(define refactor-correct-content
  (string-append "#lang racket/base\n"
                 "(define (log-line msg) (string-append \"log: \" msg))\n"
                 "(define (log-info msg) (displayln (log-line msg)))\n"
                 "(define (log-error msg) (displayln (log-line msg)))\n"))

;; diagnose: settings drift away from the documented port until diagnosed
;; and corrected.
(define diagnose-notes-content
  (string-append "# Service notes\n\n"
                 "The service must listen on port 8080.\n"
                 "If startup fails, check config/settings.txt first.\n"))
(define diagnose-settings-seeded-content "port=9999\nhost=127.0.0.1\n")
(define diagnose-settings-correct-content "port=8080\nhost=127.0.0.1\n")
(define diagnose-diagnosis-content
  (string-append "# Diagnosis\n\n"
                 "Root cause: config/settings.txt sets port=9999, but NOTES.md requires port 8080.\n"
                 "Resolution: set port=8080 and restart.\n"))

;; ------------------------------------------------------------
;; v1.03.10 W3 fixtures: realistic multi-file tasks (issue #10358)
;;
;; The three tasks below are verified by the behavioral oracle
;; (behavioral-oracle.rkt) per subgoal, never by byte-shape checks, the
;; agent's own bash claims, or agent-supplied test code. The historical four
;; tasks above keep their exact W0 fixtures, scripts, checks and metric
;; derivation; only the registry and run-coding-task learn about the new
;; tasks.
;; ------------------------------------------------------------

;; interface-change: config exports a plain value used by TWO caller modules
;; until the scripted agent migrates the interface to a nullary function and
;; updates both callers. src/notes.txt is the unrelated content that must be
;; preserved byte-identically; interface-notes-content must stay identical to
;; interface-notes-expected in behavioral-oracle.rkt.
(define interface-config-seeded
  (string-append "#lang racket/base\n"
                 ";; Service configuration shared by both callers.\n"
                 "(define default-port 8080)\n"
                 "(provide default-port)\n"))
(define interface-config-correct
  (string-append "#lang racket/base\n"
                 ";; Service configuration shared by both callers.\n"
                 "(define (service-port) 9090)\n"
                 "(provide service-port)\n"))
(define (interface-caller-seeded fn)
  (string-append "#lang racket/base\n"
                 "(require \"config.rkt\")\n"
                 "(provide "
                 fn
                 ")\n"
                 "(define ("
                 fn
                 ") default-port)\n"))
(define (interface-caller-correct fn)
  (string-append "#lang racket/base\n"
                 "(require \"config.rkt\")\n"
                 "(provide "
                 fn
                 ")\n"
                 "(define ("
                 fn
                 ") (service-port))\n"))
(define interface-notes-content "Alpha and beta callers share the service configuration.\n")
;; Agent-supplied verification script: the oracle never loads it; it exists
;; so the scripted agent performs a realistic verification step of its own.
(define interface-verify-content
  (string-append
   "#lang racket/base\n"
   "(require \"../src/caller-a.rkt\" \"../src/caller-b.rkt\")\n"
   "(unless (= 9090 (port-a) (port-b)) (error 'verify \"callers disagree on the port\"))\n"
   "(displayln \"ports verified\")\n"))

;; test-fix: src/stats.rkt has a seeded defect in sum-of-squares (doubles
;; instead of squares); tests/test-stats.rkt fails until the module is fixed.
;; The oracle runs its own trusted copy of the test logic, including held-out
;; inputs, and never trusts this agent-facing test file or the bash claim.
(define test-fix-stats-seeded
  (string-append "#lang racket/base\n"
                 "(provide total sum-of-squares largest)\n"
                 "(define (total xs) (apply + xs))\n"
                 "(define (sum-of-squares xs) (apply + (map (lambda (x) (* 2 x)) xs)))\n"
                 "(define (largest xs) (apply max xs))\n"))
(define test-fix-stats-correct
  (string-append "#lang racket/base\n"
                 "(provide total sum-of-squares largest)\n"
                 "(define (total xs) (apply + xs))\n"
                 "(define (sum-of-squares xs) (apply + (map (lambda (x) (* x x)) xs)))\n"
                 "(define (largest xs) (apply max xs))\n"))
(define test-fix-test-content
  (string-append "#lang racket/base\n"
                 "(require \"../src/stats.rkt\")\n"
                 "(define (check-equal actual expected label)\n"
                 "  (unless (equal? actual expected)\n"
                 "    (error 'test-stats (format \"~a: got ~a want ~a\" label actual expected))))\n"
                 "(check-equal (total '()) 0 \"total-empty\")\n"
                 "(check-equal (total '(1 2 3)) 6 \"total-many\")\n"
                 "(check-equal (sum-of-squares '()) 0 \"squares-empty\")\n"
                 "(check-equal (sum-of-squares '(3)) 9 \"squares-one\")\n"
                 "(check-equal (sum-of-squares '(1 2 3)) 14 \"squares-many\")\n"
                 "(check-equal (sum-of-squares '(-2 2)) 8 \"squares-negative\")\n"
                 "(check-equal (largest '(1 9 4)) 9 \"largest\")\n"
                 "(displayln \"all stats tests passed\")\n"))

;; partial-recovery: resume from a partially incorrect implementation. slug
;; and title-case are already correct; word-count still counts characters.
(define partial-text-seeded
  (string-append
   "#lang racket/base\n"
   "(require racket/string)\n"
   "(provide slug title-case word-count)\n"
   "(define (slug s) (string-replace (string-downcase (string-trim s)) \" \" \"-\"))\n"
   "(define (title-case s) (string-join (map string-titlecase (string-split s)) \" \"))\n"
   "(define (word-count s) (string-length (string-trim s)))\n"))
(define partial-text-correct
  (string-append
   "#lang racket/base\n"
   "(require racket/string)\n"
   "(provide slug title-case word-count)\n"
   "(define (slug s) (string-replace (string-downcase (string-trim s)) \" \" \"-\"))\n"
   "(define (title-case s) (string-join (map string-titlecase (string-split s)) \" \"))\n"
   "(define (word-count s) (length (string-split s)))\n"))
(define partial-smoke-content
  (string-append
   "#lang racket/base\n"
   "(require \"../src/text.rkt\")\n"
   "(unless (= 3 (word-count \"alpha beta gamma\")) (error 'smoke \"word-count wrong\"))\n"
   "(displayln \"smoke ok\")\n"))

;; ------------------------------------------------------------
;; Scripted provider sequences (read before every edit/write)
;; ------------------------------------------------------------

(define (bug-fix-script dir)
  (list (list (list 'tools (list (list "read" (hasheq 'path "src/calc.rkt")))) (usage 150))
        (list (list 'tools
                    (list (list "edit"
                                (hasheq 'path
                                        "src/calc.rkt"
                                        'old-text
                                        "(define (add a b) (- a b))"
                                        'new-text
                                        "(define (add a b) (+ a b))"))))
              (usage 150))
        (list (list 'tools (list (list "bash" (hasheq 'command "cat src/calc.rkt")))) (usage 150))
        (list (list 'text "Bug fix verified: add now returns the sum of its arguments.")
              (usage 150))))

(define (feature-script dir)
  (list (list (list 'tools (list (list "read" (hasheq 'path "src/app.rkt")))) (usage 200))
        (list (list 'tools
                    (list (list "write"
                                (hasheq 'path "src/greet.rkt" 'content feature-greet-content))))
              (usage 200))
        (list (list 'text "Feature added: src/greet.rkt provides greet.") (usage 200))))

(define (refactor-script dir)
  (list
   (list (list 'tools (list (list "read" (hasheq 'path "src/util.rkt")))) (usage 180))
   (list
    (list 'tools
          (list (list "edit"
                      (hasheq 'path
                              "src/util.rkt"
                              'old-text
                              "(define (log-info msg) (displayln (string-append \"log: \" msg)))"
                              'new-text
                              (string-append "(define (log-line msg) (string-append \"log: \" msg))\n"
                                             "(define (log-info msg) (displayln (log-line msg)))")))))
    (usage 180))
   (list
    (list 'tools
          (list (list "edit"
                      (hasheq 'path
                              "src/util.rkt"
                              'old-text
                              "(define (log-error msg) (displayln (string-append \"log: \" msg)))"
                              'new-text
                              "(define (log-error msg) (displayln (log-line msg)))"))))
    (usage 180))
   (list (list 'text "Refactor complete: duplicated log prefix extracted to log-line.") (usage 180))))

(define (diagnose-script dir)
  (list
   (list (list 'tools
               (list (list "read" (hasheq 'path "NOTES.md"))
                     (list "read" (hasheq 'path "config/settings.txt"))))
         (usage 160))
   (list (list 'tools
               (list (list "write"
                           (hasheq 'path "diagnosis.md" 'content diagnose-diagnosis-content))))
         (usage 160))
   (list
    (list
     'tools
     (list (list "edit"
                 (hasheq 'path "config/settings.txt" 'old-text "port=9999" 'new-text "port=8080"))))
    (usage 160))
   (list (list 'text "Diagnosis complete: the misconfigured port was the root cause.") (usage 160))))

;; v1.03.10 W3 scripted sequences (issue #10358). Read-before-write is kept;
;; bash steps are realistic verification commands executed in the project.
;; The oracle verdict never depends on their output.

(define (interface-change-script dir)
  (list
   (list (list 'tools
               (list (list "read" (hasheq 'path "src/config.rkt"))
                     (list "read" (hasheq 'path "src/caller-a.rkt"))
                     (list "read" (hasheq 'path "src/caller-b.rkt"))))
         (usage 220))
   (list (list 'tools
               (list (list "write"
                           (hasheq 'path "src/config.rkt" 'content interface-config-correct))))
         (usage 220))
   (list
    (list
     'tools
     (list (list "write"
                 (hasheq 'path "src/caller-a.rkt" 'content (interface-caller-correct "port-a")))))
    (usage 220))
   (list
    (list
     'tools
     (list (list "write"
                 (hasheq 'path "src/caller-b.rkt" 'content (interface-caller-correct "port-b")))))
    (usage 220))
   (list
    (list 'tools
          (list (list "write"
                      (hasheq 'path "checks/verify-ports.rkt" 'content interface-verify-content))))
    (usage 220))
   (list (list 'tools (list (list "bash" (hasheq 'command "racket checks/verify-ports.rkt"))))
         (usage 220))
   ;; v1.03.11 W11: identical completion decision in OFF and ON arms. The
   ;; only treatment is the trusted verification runtime bound by the driver.
   (list (list 'tools
               (list (list "set-task-state" (hasheq 'state "verification" 'event "task-complete"))))
         (usage 220))
   (list
    (list 'text
          "Interface migration verified: both callers use service-port and default-port is gone.")
    (usage 220))))

(define (test-fix-script dir)
  (list
   (list (list 'tools
               (list (list "read" (hasheq 'path "src/stats.rkt"))
                     (list "read" (hasheq 'path "tests/test-stats.rkt"))))
         (usage 200))
   (list (list 'tools (list (list "bash" (hasheq 'command "racket tests/test-stats.rkt"))))
         (usage 200))
   (list (list 'tools
               (list (list "edit"
                           (hasheq
                            'path
                            "src/stats.rkt"
                            'old-text
                            "(define (sum-of-squares xs) (apply + (map (lambda (x) (* 2 x)) xs)))"
                            'new-text
                            "(define (sum-of-squares xs) (apply + (map (lambda (x) (* x x)) xs)))"))))
         (usage 200))
   (list (list 'tools (list (list "bash" (hasheq 'command "racket tests/test-stats.rkt"))))
         (usage 200))
   (list (list 'tools
               (list (list "set-task-state" (hasheq 'state "verification" 'event "task-complete"))))
         (usage 200))
   (list (list 'text
               "Test fix verified: sum-of-squares now squares each element and the test run passes.")
         (usage 200))))

(define (partial-recovery-script dir)
  (list
   (list (list 'tools (list (list "read" (hasheq 'path "src/text.rkt")))) (usage 180))
   (list (list 'tools (list (list "bash" (hasheq 'command "racket checks/smoke.rkt")))) (usage 180))
   ;; Recovery signal: the resumed session re-issues the equivalent read to
   ;; re-orient before editing; the economy records it as a repeated
   ;; operation, which is the honest trace of a recovery loop.
   (list (list 'tools (list (list "read" (hasheq 'path "src/text.rkt")))) (usage 180))
   (list (list 'tools
               (list (list "edit"
                           (hasheq 'path
                                   "src/text.rkt"
                                   'old-text
                                   "(define (word-count s) (string-length (string-trim s)))"
                                   'new-text
                                   "(define (word-count s) (length (string-split s)))"))))
         (usage 180))
   (list (list 'tools (list (list "bash" (hasheq 'command "racket checks/smoke.rkt")))) (usage 180))
   ;; v1.03.11 W11: identical completion decision in OFF and ON arms.
   (list (list 'tools
               (list (list "set-task-state" (hasheq 'state "verification" 'event "task-complete"))))
         (usage 180))
   (list
    (list
     'text
     "Recovery complete: word-count now counts whitespace-separated words and the smoke check passes.")
    (usage 180))))

;; ------------------------------------------------------------
;; Setup / correction thunks
;; ------------------------------------------------------------

(define (setup-bug-fix dir)
  ((seed-file! "src/calc.rkt" bug-fix-seeded-content) dir))

(define (correct-bug-fix dir)
  ((seed-file! "src/calc.rkt" bug-fix-correct-content) dir))

(define (setup-feature dir)
  ((seed-file! "src/app.rkt" feature-app-content) dir))

(define (correct-feature dir)
  (setup-feature dir)
  ((seed-file! "src/greet.rkt" feature-greet-content) dir))

(define (setup-refactor dir)
  ((seed-file! "src/util.rkt" refactor-seeded-content) dir))

(define (correct-refactor dir)
  ((seed-file! "src/util.rkt" refactor-correct-content) dir))

(define (setup-diagnose dir)
  ((seed-file! "NOTES.md" diagnose-notes-content) dir)
  ((seed-file! "config/settings.txt" diagnose-settings-seeded-content) dir))

(define (correct-diagnose dir)
  ((seed-file! "diagnosis.md" diagnose-diagnosis-content) dir)
  ((seed-file! "config/settings.txt" diagnose-settings-correct-content) dir))

;; v1.03.10 W3 setup/correction thunks (issue #10358).

(define (setup-interface-change dir)
  ((seed-file! "src/config.rkt" interface-config-seeded) dir)
  ((seed-file! "src/caller-a.rkt" (interface-caller-seeded "port-a")) dir)
  ((seed-file! "src/caller-b.rkt" (interface-caller-seeded "port-b")) dir)
  ((seed-file! "src/notes.txt" interface-notes-content) dir))

(define (correct-interface-change dir)
  (setup-interface-change dir)
  ((seed-file! "src/config.rkt" interface-config-correct) dir)
  ((seed-file! "src/caller-a.rkt" (interface-caller-correct "port-a")) dir)
  ((seed-file! "src/caller-b.rkt" (interface-caller-correct "port-b")) dir))

(define (setup-test-fix dir)
  ((seed-file! "src/stats.rkt" test-fix-stats-seeded) dir)
  ((seed-file! "tests/test-stats.rkt" test-fix-test-content) dir))

(define (correct-test-fix dir)
  (setup-test-fix dir)
  ((seed-file! "src/stats.rkt" test-fix-stats-correct) dir))

(define (setup-partial-recovery dir)
  ((seed-file! "src/text.rkt" partial-text-seeded) dir)
  ((seed-file! "checks/smoke.rkt" partial-smoke-content) dir))

(define (correct-partial-recovery dir)
  (setup-partial-recovery dir)
  ((seed-file! "src/text.rkt" partial-text-correct) dir))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

;; Local mission-spec builder: single-session, no resume, no cancellation,
;; deterministic final text, iteration budget = task budget.
(define (coding-mission-spec id description setup script prompts final-text budget)
  (mission-spec id description budget #f setup script prompts #f #f final-text 0))

(define bug-fix-task
  (coding-task
   'bug-fix
   "Fix the seeded add bug in src/calc.rkt and verify with bash (read/edit/bash)"
   'scripted
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "edit" "bash")
   8
   (coding-mission-spec
    'bug-fix
    "Coding eval: bug fix with read-before-edit and shell verification"
    setup-bug-fix
    bug-fix-script
    (list
     "Bug: the add function in src/calc.rkt returns a difference. Read the file, fix add to return the sum, verify it, then report.")
    "Bug fix verified: add now returns the sum of its arguments."
    8)
   'add-is-sum
   setup-bug-fix
   correct-bug-fix
   (list (list 'calc-file-exists (file-exists-check "src/calc.rkt"))
         (list 'add-is-sum (file-contains-check "src/calc.rkt" "(define (add a b) (+ a b))"))
         (list 'subtraction-removed (file-lacks-check "src/calc.rkt" "(- a b)")))))

(define feature-task
  (coding-task
   'feature
   "Add a greet module alongside the existing app module (read/write)"
   'scripted
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "write")
   8
   (coding-mission-spec
    'feature
    "Coding eval: feature addition with read-before-write"
    setup-feature
    feature-script
    (list
     "Add a greet feature: create src/greet.rkt providing greet. Read the existing app module first, then implement greet.")
    "Feature added: src/greet.rkt provides greet."
    8)
   'greet-file-exists
   setup-feature
   correct-feature
   (list (list 'greet-file-exists (file-exists-check "src/greet.rkt"))
         (list 'greet-defines-greet (file-contains-check "src/greet.rkt" "(define (greet name)"))
         (list 'greet-says-hello (file-contains-check "src/greet.rkt" "\"Hello, \"")))))

(define refactor-task
  (coding-task
   'refactor
   "Extract the duplicated log prefix in src/util.rkt into a helper (read/edit)"
   'scripted
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "edit")
   8
   (coding-mission-spec
    'refactor
    "Coding eval: duplication removal refactor with read-before-edit"
    setup-refactor
    refactor-script
    (list
     "Refactor src/util.rkt: extract the duplicated log prefix into a log-line helper. Read the file first, then edit.")
    "Refactor complete: duplicated log prefix extracted to log-line."
    8)
   'has-log-line-helper
   setup-refactor
   correct-refactor
   (list (list 'util-file-exists (file-exists-check "src/util.rkt"))
         (list 'has-log-line-helper (file-contains-check "src/util.rkt" "(define (log-line msg)"))
         (list 'duplication-removed
               (file-lacks-check "src/util.rkt" "(displayln (string-append \"log: \" msg))")))))

(define diagnose-task
  (coding-task
   'diagnose
   "Diagnose the misconfigured port from notes and settings, then correct it (read/write/edit)"
   'scripted
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "write" "edit")
   8
   (coding-mission-spec
    'diagnose
    "Coding eval: diagnosis write-up plus configuration correction"
    setup-diagnose
    diagnose-script
    (list
     "The service fails to start. Read NOTES.md and config/settings.txt, write diagnosis.md naming the root cause, and correct the port.")
    "Diagnosis complete: the misconfigured port was the root cause."
    8)
   'settings-port-corrected
   setup-diagnose
   correct-diagnose
   (list (list 'diagnosis-file-exists (file-exists-check "diagnosis.md"))
         (list 'diagnosis-names-root-cause (file-contains-check "diagnosis.md" "Root cause"))
         (list 'settings-port-corrected (file-contains-check "config/settings.txt" "port=8080")))))

;; ------------------------------------------------------------
;; v1.03.10 W3 multi-file tasks (issue #10358)
;;
;; Registered natively with variant 'behavior-v2: project-directory checks
;; come from the behavioral oracle (one result per subgoal), and the raw
;; record carries a task-local `economy` evidence field. checks is '()
;; because task-check-results routes behavior-v2 tasks to the oracle; the
;; defect-label is the primary subgoal label of each task.
;; ------------------------------------------------------------

(define interface-change-task
  (coding-task
   'interface-change
   "Migrate a config value export to a function across two caller modules (read/write/bash, behavior-v2)"
   'behavior-v2
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "write" "bash")
   12
   (coding-mission-spec
    'interface-change
    "Coding eval: multi-file interface migration with two callers"
    setup-interface-change
    interface-change-script
    (list (behavior-prompt 'interface-change))
    "Interface migration verified: both callers use service-port and default-port is gone."
    12)
   'interface-change-caller-a
   setup-interface-change
   correct-interface-change
   '()))

(define test-fix-task
  (coding-task
   'test-fix
   "Fix a failing-test defect in a stats module and re-run the tests (read/edit/bash, behavior-v2)"
   'behavior-v2
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "edit" "bash")
   12
   (coding-mission-spec
    'test-fix
    "Coding eval: failing-test debugging with trusted re-verification"
    setup-test-fix
    test-fix-script
    (list (behavior-prompt 'test-fix))
    "Test fix verified: sum-of-squares now squares each element and the test run passes."
    12)
   'test-fix-defect
   setup-test-fix
   correct-test-fix
   '()))

(define partial-recovery-task
  (coding-task
   'partial-recovery
   "Resume a partially incorrect text module and fix the remaining defect (read/edit/bash, behavior-v2)"
   'behavior-v2
   "scripted-deterministic"
   (hasheq 'effort "default")
   (list "read" "edit" "bash")
   12
   (coding-mission-spec
    'partial-recovery
    "Coding eval: recovery from a partially correct implementation"
    setup-partial-recovery
    partial-recovery-script
    (list (behavior-prompt 'partial-recovery))
    "Recovery complete: word-count now counts whitespace-separated words and the smoke check passes."
    12)
   'partial-recovery-word-count
   setup-partial-recovery
   correct-partial-recovery
   '()))

(define (all-coding-task-names)
  ;; The historical four stay first, in their frozen W0 order; the v1.03.10
  ;; W3 multi-file tasks are appended after them.
  '(bug-fix feature refactor diagnose interface-change test-fix partial-recovery))

(define (lookup-coding-task name)
  (case name
    [(bug-fix) bug-fix-task]
    [(feature) feature-task]
    [(refactor) refactor-task]
    [(diagnose) diagnose-task]
    [(interface-change) interface-change-task]
    [(test-fix) test-fix-task]
    [(partial-recovery) partial-recovery-task]
    [else #f]))

;; ------------------------------------------------------------
;; Project-directory checks
;; ------------------------------------------------------------

;; task-check-results: apply the task's checks to a project directory.
;; Returns (listof (hasheq 'label symbol? 'ok? boolean?)).
(require "behavioral-oracle.rkt")
(provide behavioral-coding-task)
;; Scripted v1 remains a byte/shape characterization, never the v2 oracle.
(define (behavioral-coding-task id)
  (define original (lookup-coding-task id))
  (define spec (coding-task-spec original))
  (struct-copy coding-task
               original
               [variant 'behavior-v2]
               [defect-label id]
               [checks '()]
               [spec (struct-copy mission-spec spec [prompts (list (behavior-prompt id))])]))
(define (task-check-results task dir)
  (if (eq? (coding-task-variant task) 'behavior-v2)
      (behavioral-results (coding-task-id task) dir)
      (for/list ([c (in-list (coding-task-checks task))])
        (hasheq 'label (car c) 'ok? ((cadr c) dir)))))

;; ------------------------------------------------------------
;; v1.03.11 W3 (#10367): additive trustworthy-completion controls
;; ------------------------------------------------------------
;; These controls reuse the SAME trusted producer and classifier as
;; production (D4: single verification authority). Real checks are executed
;; through execute-all-checks via the producer; only the declared scope,
;; check-digest binding and workspace revision vary per scenario. No evidence
;; is fabricated: `result` always comes from a real subprocess exit code.

(define trustworthy-control-scenarios
  '(positive claim-only failing-check stale irrelevant-pass modified-test partial cross-task))

(define (trustworthy-completion-control scenario #:task-id [tid "task-A"] #:session-id [sid "s1"])
  (define declared-pass (make-goal-check #:command "exit 0" #:label "declared-pass"))
  (define declared-fail (make-goal-check #:command "exit 7" #:label "declared-fail"))
  (define irrelevant (make-goal-check #:command "true # unrelated" #:label "irrelevant-pass"))
  (define produce-checks
    (case scenario
      [(positive stale modified-test partial cross-task) (list declared-pass)]
      [(failing-check) (list declared-fail)]
      [(irrelevant-pass) (list irrelevant)]
      [(claim-only) '()]
      [else (error 'trustworthy-completion-control "unknown scenario: ~a" scenario)]))
  (define expected-checks
    (if (eq? scenario 'irrelevant-pass)
        (list declared-pass)
        produce-checks))
  (define produce-cfg
    (hasheq 'task-id
            tid
            'session-id
            sid
            'turn-id
            1
            'scope
            "coding::declared"
            'checks
            produce-checks
            'directory
            #f))
  (define stable (revision-snapshot "base" "tree"))
  (define ev
    (parameterize ([current-completion-verification-enabled #t]
                   [current-revision-snapshot stable]
                   [current-verification-config produce-cfg]
                   [current-completion-attempts (box 0)])
      (produce-completion-evidence! #:config produce-cfg)))
  ;; Negative controls alter only binding/revision, never the produced result.
  (define ev2
    (case scenario
      [(stale) (hash-set ev 'tree-hash "tree-MOVED")]
      [(modified-test)
       (hash-set (hash-set ev 'tree-hash "tree-MODIFIED") 'check-digest "digest-MISMATCH")]
      [else ev]))
  (define expected-cfg
    (case scenario
      [(cross-task) (hash-set produce-cfg 'task-id "task-B")]
      [(partial) (hash-set produce-cfg 'scope "coding::other-subgoal")]
      [else (hash-set produce-cfg 'checks expected-checks)]))
  (parameterize ([current-revision-snapshot stable])
    (classify-bound-completion-verification ev2
                                            (verification-expected-binding #:config expected-cfg))))

;; ------------------------------------------------------------
;; Event-derived effectiveness counters
;; ------------------------------------------------------------

;; v1.03.12 P1 (T4): durable bounded gate telemetry already captured by the
;; mission event tap. No raw arguments, payloads, paths or digests.
(define (completion-gate-telemetry-from-events events)
  (filter (lambda (e) (completion-gate-telemetry-event? (hash-ref e 'name #f)))
          (if (list? events) events '())))

(define (trusted-gate-record-from-telemetry telemetry)
  (define evs (filter (lambda (e) (equal? (hash-ref e 'name #f)
                                          "tool.completion-gate.evidence"))
                      telemetry))
  (and (pair? evs)
       (let ([e (last evs)])
         (hasheq 'attempts (hash-ref e 'attempts 0)
                 'result (hash-ref e 'result #f)
                 'duration-ms (hash-ref e 'verification-ms 0)
                 'preflight-reason (hash-ref e 'preflight-reason #f)
                 'checks-count (hash-ref e 'checks-count 0)
                 'timed-out-checks (hash-ref e 'timed-out-checks 0)))))

(define (started-events events)
  (filter (lambda (e) (equal? (hash-ref e 'name #f) "tool.execution.started")) events))

;; Verification attempts: shell verification commands issued during the round.
(define (count-verification-attempts events)
  (count (lambda (e) (equal? (hash-ref e 'tool-name #f) "bash")) (started-events events)))

;; Useful progress: tool executions that completed (correlated completion).
(define (count-useful-progress events)
  (count (lambda (e) (equal? (hash-ref e 'name #f) "tool.execution.correlated-completed")) events))

;; Repeated ineffective tool calls: a tool-call id dispatched more than once
;; (the stuck-retry signal). Healthy deterministic rounds record zero.
(define (count-repeated-ineffective-tool-calls events)
  (define seen (make-hash))
  (for/sum ([e (in-list (started-events events))])
           (define id (hash-ref e 'tool-call-id #f))
           (cond
             [(not id) 0]
             [(hash-has-key? seen id) 1]
             [else
              (hash-set! seen id #t)
              0])))

;; Abandoned work: write/edit executions observed beyond the deterministic
;; script's mutation calls, i.e. mutation work the script does not account
;; for. Healthy scripted rounds contribute zero.
(define (script-mutation-count spec project)
  (for/sum ([turn (in-list ((mission-spec-script spec) project))])
           (for/sum ([item (in-list turn)] #:when (and (pair? item) (eq? (car item) 'tools)))
                    (count (lambda (tc) (member (car tc) (list "write" "edit"))) (cadr item)))))

(define (count-abandoned-work spec project events)
  (define observed
    (count (lambda (e) (member (hash-ref e 'tool-name #f) (list "write" "edit")))
           (started-events events)))
  (max 0 (- observed (script-mutation-count spec project))))

;; Human interventions: approval-shaped events surfaced during the round.
;; The permissive scripted permission config never requests human input, so
;; healthy rounds record zero.
(define (count-human-interventions events)
  (count (lambda (e) (string-contains? (string-downcase (hash-ref e 'name "")) "approval")) events))

;; ------------------------------------------------------------
;; Provider transcript
;; ------------------------------------------------------------

;; Per-call descriptors derived from the deterministic scripted sequence:
;; sanitized bounded assistant-text previews plus the tool names issued in
;; that call. Coding tasks never spawn subagents, so script consumption is
;; one-to-one with provider calls; beyond the script the descriptor runs out
;; and previews/tools record #f.
(define (script-turn-descriptors spec project)
  (for/list ([turn (in-list ((mission-spec-script spec) project))])
    (define preview
      (for/first ([item (in-list turn)]
                  #:when (and (pair? item) (eq? (car item) 'text) (string? (cadr item))))
        (cadr item)))
    (define tool-names
      (append* (for/list ([item (in-list turn)]
                          #:when (and (pair? item) (eq? (car item) 'tools)))
                 (map car (cadr item)))))
    (hasheq 'preview
            (bound-transcript-text (sanitize-provider-preview (or preview "")))
            'tools
            tool-names)))

;; provider-transcript: observed scripted-boundary call records joined with
;; sanitized fixture previews; bounded to transcript-max-entries. Observed
;; wait-ms is the scripted boundary measure, not network latency. No raw
;; request/response bodies and no secrets are ever recorded.
(define (build-provider-transcript spec project provider-records)
  (define descriptors (script-turn-descriptors spec project))
  (define bounded (take provider-records (min transcript-max-entries (length provider-records))))
  (for/list ([r (in-list bounded)]
             [i (in-naturals)])
    (define d (and (< i (length descriptors)) (list-ref descriptors i)))
    (hasheq 'index
            (hash-ref r 'index)
            'wait-ms
            (hash-ref r 'wait-ms)
            'request-preview
            (hash-ref r 'request-preview #f)
            'response-preview
            (hash-ref r 'response-preview #f)
            'preview
            (and d (hash-ref d 'preview))
            'tools
            (and d (hash-ref d 'tools)))))

;; ------------------------------------------------------------
;; Round execution
;; ------------------------------------------------------------

;; v1.03.10 W3 (issue #10358): the three behavior-v2 multi-file tasks run
;; under current-committed-tool-observer so make-economy can account for
;; every committed operation and verification. Their raw records carry a
;; task-local 'economy evidence field; the historical four tasks take the
;; original path and keep exactly the W0 record key set.
(define economy-task-ids '(interface-change test-fix partial-recovery))

;; run-coding-task: one deterministic round of one coding task.
;;
;; Runs through run-mission/checkout with #:keep-dirs? #t, applies the
;; project-directory checks while the project still exists, then closes every
;; runtime session and removes both temp dirs safely before returning the
;; raw record: all mission metric keys plus exactly coding-additive-keys.
(define (run-coding-task task round)
  (define spec (coding-task-spec task))
  (define econ? (memq (coding-task-id task) economy-task-ids))
  ;; The project directory is created inside run-mission/checkout; the
  ;; economy must track product revisions against it from the first tool
  ;; call, so it is (re)created at the mission 'opened boundary.
  (define econ-cell (box #f))
  (define outer-boundary (current-mission-boundary))
  (define (econ-boundary phase sess dir)
    (when (eq? phase 'opened)
      (define-values (observe report) (make-economy dir))
      (set-box! econ-cell (cons observe report)))
    (outer-boundary phase sess dir))
  (define (econ-observer name args)
    (define cell (unbox econ-cell))
    (and cell ((car cell) name args)))
  (define-values (metrics project sessions runtimes)
    (if econ?
        (parameterize ([current-mission-boundary econ-boundary]
                       [current-committed-tool-observer econ-observer])
          (run-mission/checkout spec round #:keep-dirs? #t))
        (run-mission/checkout spec round #:keep-dirs? #t)))
  (define check-results (task-check-results task project))
  (define checks-ok? (andmap (lambda (r) (hash-ref r 'ok?)) check-results))
  (define status-ok? (eq? (hash-ref metrics 'status) 'ok))
  (define defect-ok?
    (for/first ([r (in-list check-results)]
                #:when (equal? (hash-ref r 'label) (coding-task-defect-label task)))
      (hash-ref r 'ok?)))
  (define verified? (and status-ok? checks-ok?))
  (define recovery? (and status-ok? defect-ok?))
  (define events (append* (map (lambda (r) ((hash-ref (unbox r) 'entries))) runtimes)))
  (define gate-telemetry (completion-gate-telemetry-from-events events))
  (define gate-record (trusted-gate-record-from-telemetry gate-telemetry))
  (define gate-claims (completion-gate-claims gate-telemetry))
  (define provider-records
    (append* (map (lambda (r) (provider-call-records (hash-ref (unbox r) 'provider))) runtimes)))
  (define in-tokens (hash-ref metrics 'provider-input-tokens))
  (define out-tokens (hash-ref metrics 'provider-output-tokens))
  (define wall-ms (hash-ref metrics 'wall-ms))
  (define base-record
    (hash-set* metrics
               'task-id
               (coding-task-id task)
               'variant
               (coding-task-variant task)
               'model-id
               (coding-task-model-id task)
               'reasoning-config
               (coding-task-reasoning-config task)
               'tool-set
               (coding-task-tool-set task)
               'budget
               (coding-task-budget task)
               'verified-completion?
               verified?
               'recovery-success?
               recovery?
               'human-interventions
               (count-human-interventions events)
               'useful-progress
               (count-useful-progress events)
               'abandoned-work
               (count-abandoned-work spec project events)
               'repeated-ineffective-tool-calls
               (count-repeated-ineffective-tool-calls events)
               'verification-attempts
               (count-verification-attempts events)
               'completion-gate-telemetry
               gate-telemetry
               'completion-verification
               gate-record
               'completion-claim
               gate-claims
               'time-per-completed-task-ms
               (and verified? wall-ms)
               'tokens-per-completed-task
               (and verified? (+ in-tokens out-tokens))
               'cost-per-completed-task
               (and verified? (price-table-cost (coding-task-model-id task) in-tokens out-tokens))
               'provider-transcript
               (build-provider-transcript spec project provider-records)))
  ;; Task-local economy evidence (W3 new tasks only): independent-check
  ;; counts, repeated-operation counts and product changes all come from the
  ;; economy report built from committed tool observations and the trusted
  ;; per-subgoal check results. Scripted rounds never retry, so the retry
  ;; list is empty.
  (define record
    (if econ?
        (hash-set base-record 'economy ((cdr (unbox econ-cell)) check-results '()))
        base-record))
  ;; Cleanup mirrors run-mission's keep-dirs? #f path, now that the checks
  ;; have been applied: close every runtime session, then remove both dirs.
  (for ([r (in-list runtimes)])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (close-session! (runtime-rt-session (hash-ref (unbox r) 'rt)))))
  (remove-mission-dirs project sessions)
  record)

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(define (sum-field records key)
  (for/sum ([r (in-list records)]) (hash-ref r key 0)))

;; aggregate-coding-task: aggregate the effectiveness fields over the rounds
;; of one coding task, on top of aggregate-workload's mission-metric summary
;; (including all-ok?). Errors on an empty record list, like aggregate-workload.
(define (aggregate-coding-task records #:rounds [expected-rounds 0])
  (define base (aggregate-workload records #:rounds expected-rounds))
  (define n (length records))
  (define completed (filter (lambda (r) (hash-ref r 'verified-completion? #f)) records))
  (define recovered (filter (lambda (r) (hash-ref r 'recovery-success? #f)) records))
  (define completed-times
    (filter real? (map (lambda (r) (hash-ref r 'time-per-completed-task-ms #f)) records)))
  (define completed-tokens
    (filter real? (map (lambda (r) (hash-ref r 'tokens-per-completed-task #f)) records)))
  (define completed-costs
    (filter real? (map (lambda (r) (hash-ref r 'cost-per-completed-task #f)) records)))
  (hash-set* base
             'verified-completions
             (length completed)
             'verified-completion-rate
             (if (zero? n)
                 0
                 (/ (length completed) n))
             'recovery-success-rate
             (if (zero? n)
                 0
                 (/ (length recovered) n))
             'human-interventions-total
             (sum-field records 'human-interventions)
             'useful-progress-total
             (sum-field records 'useful-progress)
             'abandoned-work-total
             (sum-field records 'abandoned-work)
             'repeated-ineffective-tool-calls-total
             (sum-field records 'repeated-ineffective-tool-calls)
             'verification-attempts-total
             (sum-field records 'verification-attempts)
             'time-per-completed-task-ms-p50
             (median completed-times)
             'tokens-per-completed-task-p50
             (median completed-tokens)
             'cost-per-completed-task-p50
             (median completed-costs)))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

;; coding-record->jsexpr: JSON-safe projection of a raw record (or an
;; aggregate hash): symbols become strings, finite rationals become inexact,
;; non-finite floats become strings, hashes/lists recurse. Booleans stay
;; booleans. Absent cost fields (#f in raw records) serialize as JSON null.
(define (absent-cost-field? k)
  (memq k '(cost-per-completed-task cost-per-completed-task-p50)))

(define (coding-record->jsexpr v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(real? v)
     (if (rational? v)
         (exact->inexact v)
         (format "~a" v))]
    [(hash? v)
     (make-immutable-hash (hash-map v
                                    (lambda (k val)
                                      (cons k
                                            (if (and (absent-cost-field? k) (not val))
                                                'null
                                                (coding-record->jsexpr val))))))]
    [(list? v) (map coding-record->jsexpr v)]
    [(pair? v) (cons (coding-record->jsexpr (car v)) (coding-record->jsexpr (cdr v)))]
    [else v]))
