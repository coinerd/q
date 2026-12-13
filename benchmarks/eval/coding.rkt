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
                  median)
         (only-in "../../interfaces/sdk.rkt" runtime-rt-session)
         (only-in "../../runtime/agent-session.rkt" close-session!))

(provide (struct-out coding-task)
         coding-additive-keys
         current-coding-price-table
         all-coding-task-names
         lookup-coding-task
         run-coding-task
         aggregate-coding-task
         coding-record->jsexpr
         task-check-results)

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

(define (all-coding-task-names)
  '(bug-fix feature refactor diagnose))

(define (lookup-coding-task name)
  (case name
    [(bug-fix) bug-fix-task]
    [(feature) feature-task]
    [(refactor) refactor-task]
    [(diagnose) diagnose-task]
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
;; Event-derived effectiveness counters
;; ------------------------------------------------------------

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

;; run-coding-task: one deterministic round of one coding task.
;;
;; Runs through run-mission/checkout with #:keep-dirs? #t, applies the
;; project-directory checks while the project still exists, then closes every
;; runtime session and removes both temp dirs safely before returning the
;; raw record: all mission metric keys plus exactly coding-additive-keys.
(define (run-coding-task task round)
  (define spec (coding-task-spec task))
  (define-values (metrics project sessions runtimes)
    (run-mission/checkout spec round #:keep-dirs? #t))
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
  (define provider-records
    (append* (map (lambda (r) (provider-call-records (hash-ref (unbox r) 'provider))) runtimes)))
  (define in-tokens (hash-ref metrics 'provider-input-tokens))
  (define out-tokens (hash-ref metrics 'provider-output-tokens))
  (define wall-ms (hash-ref metrics 'wall-ms))
  (define record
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
               'time-per-completed-task-ms
               (and verified? wall-ms)
               'tokens-per-completed-task
               (and verified? (+ in-tokens out-tokens))
               'cost-per-completed-task
               (and verified? (price-table-cost (coding-task-model-id task) in-tokens out-tokens))
               'provider-transcript
               (build-provider-transcript spec project provider-records)))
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
