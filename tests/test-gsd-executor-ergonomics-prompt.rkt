#lang racket

;; @speed fast  ;; @suite extensions
;; @timeout 330  ;; CL5 P2-D: concurrency-calibrated (p95 215s at --jobs 4; see docs/reports/CL5-P2D-TIMEOUT-MARGIN.json)

;; tests/test-gsd-executor-ergonomics-prompt.rkt — W4 (BUG-0027, BUG-0026)
;;
;; BUG-0027: the single-wave executor prompt must pin the git root (resolved
;; at runtime with the delivery verifier's git-root-for logic) and — only
;; when base-dir is NOT the git root — the correction line telling executors
;; to run git against the root, instead of burning calls on
;; "fatal: Kein Git-Repository" before rediscovering q/.
;; BUG-0026: the prompt must state the sanctioned scratch-file pattern
;; (edit-tool files under tmp/, then delete) so executors stop improvising
;; heredoc scratch writes that the destructive-write guard blocks.
;;
;; Snapshot assertions pin that NO OTHER template text changed: stripping the
;; added lines must yield the exact pre-W4 template bytes.

(require rackunit
         racket/file
         racket/string
         racket/runtime-path
         "helpers/supplemental-go-fixture.rkt"
         (only-in "helpers/private-fixture-templates.rkt" git-quiet!)
         (only-in "../extensions/gsd/supplemental-evidence-controller.rkt" load-supplemental-pointer)
         "../extensions/gsd/plan-snapshot.rkt"
         (only-in "../extensions/gsd/prompts.rkt" executor-reanchor-prompt)
         "../extensions/gsd/command-handlers.rkt"
         (only-in "../extensions/gsd/prompts.rkt" planning-implement-prompt)
         (only-in "../extensions/gsd/plan-context-builder.rkt" find-git-root-dir)
         (only-in "../extensions/gsd/plan-types.rkt" gsd-plan gsd-wave))

;; ============================================================
;; Fixtures
;; ============================================================

(define-runtime-path author-contract-path "../extensions/gsd/supplemental-author-contract.rkt")
(module+ test
  (test-case "supplemental replacement uses authenticated physical scope, including on re-anchor"
    (define make-contract
      (dynamic-require `(submod ,author-contract-path owner) 'make-supplemental-author-contract))
    (define contract-param
      (dynamic-require author-contract-path 'current-supplemental-author-contract))
    (define scope-of (dynamic-require author-contract-path 'supplemental-author-contract-scope))
    (define filter-tools (dynamic-require author-contract-path 'supplemental-author-tool-filter))
    (define admit (dynamic-require author-contract-path 'supplemental-author-tool-admit))
    (check-exn exn:fail? (lambda () (contract-param (hasheq 'files '("arbitrary.rkt")))))
    (call-with-supplemental-fixture
     (lambda (fx)
       (define repo (supplemental-fixture-repo fx))
       (define pointer
         (load-supplemental-pointer (supplemental-fixture-root fx) (supplemental-fixture-plan fx) 1))
       (define (construct [physical repo] [wave 1])
         (make-contract (hash-ref pointer 'task-proposal)
                        (hash-ref pointer 'task-approval)
                        physical
                        "attempt"
                        (supplemental-fixture-root fx)
                        (supplemental-fixture-plan fx)
                        wave))
       (define contract (construct))
       (define render (dynamic-require author-contract-path 'render-supplemental-author-prompt))
       (define frozen-prompt (render contract))
       (check-true
        (string-contains?
         frozen-prompt
         "The exported answer from runtime/local.rkt is 42 on candidate; the pinned baseline answer is 7."))
       (check-true (string-contains? frozen-prompt "The witness expects answer 42, not baseline 7."))
       (check-true (string-contains? frozen-prompt "READ-ONLY"))
       (check-true
        (string-contains?
         frozen-prompt
         (format
          "~s"
          (string-append
           "## Goal\nThe exported answer from runtime/local.rkt is 42 on candidate; the pinned baseline answer is 7.\n\n"
           "## Acceptance Criteria\n- The helper reads the exported production answer.\n"
           "- The witness expects answer 42, not baseline 7.\n"))))
       (check-false (string-contains? frozen-prompt (supplemental-fixture-c0 fx)))
       (check-false (string-contains? frozen-prompt "## Files"))
       (check-exn exn:fail? (lambda () (construct repo 2)))
       ;; Current planning text is not authority for T's behavioral assignment.
       (display-to-file
        "## Goal\nMUTABLE REPLACEMENT\n"
        (build-path (supplemental-fixture-root fx) ".planning" "waves" "W1-supplemental.md")
        #:exists 'truncate)
       (check-equal? (render (construct)) frozen-prompt)
       (define scope (scope-of contract))
       (check-true (immutable? scope))
       (check-equal? (hash-count scope) 4)
       (check-equal? (hash-ref scope 'tests) (fixture-task-paths fx))
       (check-true (andmap immutable? (hash-ref scope 'tests)))
       (define installed
         (list (hasheq 'name "read")
               (hasheq 'name "edit")
               (hasheq 'name "write")
               (hasheq 'name "bash")
               (hasheq 'name "set-task-state")
               (hasheq 'name "custom-mutation")))
       (check-equal? (filter-tools contract installed) (take installed 3))
       (check-equal? (filter-tools contract (list (hasheq 'name "read")))
                     (list (hasheq 'name "read")))
       (check-false (admit contract "write" (hasheq 'path (car (fixture-task-paths fx)))))
       (check-regexp-match #rx"AUTHOR_TOOL_NOT_ALLOWED" (admit contract "bash" (hasheq)))
       (check-regexp-match #rx"AUTHOR_PATH_OUT_OF_SCOPE"
                           (admit contract "edit" (hasheq 'path "runtime/local.rkt")))
       (check-exn exn:fail? (lambda () (construct (supplemental-fixture-root fx))))
       (parameterize ([contract-param contract])
         ;; No logical PLAN or target existence lookup is needed in this lane.
         (define prompt (build-single-wave-prompt "/nonexistent/control" (make-test-plan) 0))
         (define anchor (executor-reanchor-prompt "old-wave" "old-plan" "obsolete goals" ""))
         (for ([text (list prompt anchor)])
           (check-true (string-contains? text (path->string repo)))
           (for ([path (fixture-task-paths fx)])
             (check-true (string-contains? text path))
             (check-false (file-exists? (build-path repo path))))
           (for ([stale '("IMPLEMENT NOW" "q/tui/"
                                          "obsolete goals"
                                          "scratch"
                                          "git commit"
                                          "read-only bash")])
             (check-false (string-contains? text stale)))
           (check-true (string-contains? text "evidence-suite"))
           (check-true (string-contains? text "owner"))))
       (define frozen-body
         (build-path (snapshot-dir (supplemental-fixture-root fx) (supplemental-fixture-plan fx))
                     "waves"
                     "W1-supplemental.md"))
       (define saved (file->string frozen-body))
       (display-to-file (string-replace saved "answer" "tamper") frozen-body #:exists 'truncate)
       (check-exn exn:fail? construct)
       ;; Already constructed immutable intent never consults mutable disk again.
       (check-equal? (render contract) frozen-prompt)
       (delete-file frozen-body)
       (check-exn exn:fail? construct)))))

(module+ test
  (test-case "another frozen wave gets distinct authenticated behavioral intent"
    (define make-contract
      (dynamic-require `(submod ,author-contract-path owner) 'make-supplemental-author-contract))
    (define render (dynamic-require author-contract-path 'render-supplemental-author-prompt))
    (call-with-supplemental-fixture
     (lambda (fx)
       (define pointer
         (load-supplemental-pointer (supplemental-fixture-root fx) (supplemental-fixture-plan fx) 3))
       (define prompt
         (render (make-contract (hash-ref pointer 'task-proposal)
                                (hash-ref pointer 'task-approval)
                                (supplemental-fixture-repo fx)
                                "attempt"
                                (supplemental-fixture-root fx)
                                (supplemental-fixture-plan fx)
                                3)))
       (check-true
        (string-contains? prompt "Distinct frozen behavior: preserve ordered tracker convergence."))
       (check-regexp-match
        #rx"Canary acceptance order.*Authenticated receipt.*Tracker convergence.*No implementation rerun"
        prompt)
       (check-false (string-contains? prompt "FORBIDDEN IMPLEMENTATION COMMAND"))
       (check-false
        (string-contains? prompt "The exported answer from runtime/local.rkt is 42 on candidate")))
     #:wave-index 3
     #:frozen-goal
     (string-append
      "Distinct frozen behavior: preserve ordered tracker convergence.\n\n"
      "## Canary acceptance order\n1. Authenticated receipt.\n2. Tracker convergence.\n\n"
      "## Done\nNo implementation rerun.\n\n"
      "## Implementation\nFORBIDDEN IMPLEMENTATION COMMAND"))))

(define scratch-guidance-line
  "8. Scratch files (BUG-0026): for throwaway experiments use the edit tool to create files under `tmp/`, run them, then delete them.\n")

(define scratch-guidance-sentence
  "for throwaway experiments use the edit tool to create files under `tmp/`, run them, then delete them")

(define git-root-correction-line
  "- run all git commands against the git root (`cd q` or `git -C q`)\n")

(define (make-fixture-dir #:git-at-base? [git-at-base? #f] #:git-at-q? [git-at-q? #f])
  (define dir (make-temporary-file "erg-prompt-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (make-directory* (build-path dir "q" "tui" "keybindings"))
  (call-with-output-file (build-path dir "q" "tui" "keybindings" "key-dispatch.rkt")
                         (lambda (out) (display ";; key-dispatch\n" out)))
  ;; R76 (BUG-0076): the prompt's git-root contract lines resolve through the
  ;; layout-aware helper, which authenticates REAL work trees — a bare .git
  ;; marker is no longer a root. The fixtures therefore git-init the layout
  ;; they simulate (base checkout, or nested q/ two-tier workspace).
  (when git-at-base?
    (git-quiet! dir "init" "--quiet"))
  (when git-at-q?
    (git-quiet! (build-path dir "q") "init" "--quiet"))
  (call-with-output-file
   (build-path dir ".planning" "PLAN.md")
   (lambda (out)
     (display
      "# Plan: Ergonomics Test\n\n## Wave 0: W0 test\n- [Inbox] W0: W0 test → waves/W0-wave.md\n"
      out)))
  (call-with-output-file
   (build-path dir ".planning" "waves" "W0-wave.md")
   (lambda (out)
     (display
      "# Wave 0\nStatus: PENDING\n\n# W0 test\n\n- File: q/tui/keybindings/key-dispatch.rkt\n- File: q/missing-file.rkt\n"
      out)))
  dir)

(define (make-test-plan)
  (gsd-plan (list (gsd-wave 0
                            "W0: test wave"
                            'pending
                            "root cause"
                            (list "q/tui/keybindings/key-dispatch.rkt" "q/missing-file.rkt")
                            '()
                            "raco test"
                            '("done")))
            #f
            '()
            '()))

(define (build-prompt dir)
  (build-single-wave-prompt dir (make-test-plan) 0))

(define (cleanup-tmp dir)
  (delete-directory/files dir #:must-exist? #f))

;; ============================================================
;; Section extraction + normalization (for snapshot assertions)
;; ============================================================

(define (contract-section prompt)
  (define after-header (cadr (regexp-split #rx"## Working Directory Contract" prompt)))
  (car (regexp-split #rx"# Runtime-Enforced Single-Wave Execution" after-header)))

;; Mask environment-dependent values so the snapshot is byte-stable.
(define (normalize-section section)
  (string-replace
   (string-replace (string-replace section #rx"- Git root: [^\n]*" "- Git root: <GITROOT>")
                   #rx"- Project root \\(base-dir\\): [^\n]*"
                   "- Project root (base-dir): <BASE>")
   #rx"- Process working directory: [^\n]*"
   "- Process working directory: <CWD>"))

;; The exact pre-W4 contract section (normalized): the D5/S2b template with
;; NO git-root lines. If W4's splice changes anything but the two added lines,
;; the strip checks below fail.
(define pre-w4-contract-section
  (string-append
   "\n"
   "- Project root (base-dir): <BASE>\n"
   "- Process working directory: <CWD>\n"
   "- Source subdir is 'q' under the project root. Resolve 'File:' paths relative to the project root unless they are absolute.\n"
   "- Declared file targets (existence checked against project root):\n"
   "  * q/tui/keybindings/key-dispatch.rkt [exists]\n"
   "  * q/missing-file.rkt [MISSING]\n"
   "\n"))

;; The exact BUG-0030 checkpoint contract block (normalized) that W4 appends
;; after the declared file targets. Snapshot tests strip it alongside the
;; git-root lines to prove nothing else in the section changed.
(define checkpoint-contract-block
  (string-append
   "## Mid-Wave Checkpoint Contract (BUG-0030)\n"
   "- After EACH completed implementation step with green tests, commit to the delivery branch:\n"
   "  `git add -A && git commit -m \"checkpoint: <step summary>\"`\n"
   "- Checkpoints are normal commits: they do NOT trigger delivery verification, do NOT mark the\n"
   "  wave DONE, and never replace the final completion flow (finish focused checks, then return;\n"
   "  the coordinator runs the declared Verify command through its owned lane).\n"
   "- Keep checkpointing even if you expect to finish the wave: an infra stop mid-wave must find\n"
   "  committed progress, not uncommitted residue.\n\n"))

;; The exact pre-W4 planning-implement-prompt (rules 1-7 + tail, no rule 8).
(define pre-w4-planning-implement-prompt
  (string-append
   "[gsd-planning] EXECUTE the plan below. IMPLEMENT NOW — do NOT explore.\n"
   "\n"
   "CRITICAL RULES:\n"
   "1. Do NOT re-read the plan. It is provided below in full.\n"
   "2. Do NOT write a new plan. Execute the existing one.\n"
   "3. Do NOT use planning-write during implementation.\n"
   "   planning-read is allowed to check STATE or VALIDATION.\n"
   "4. Read each target file BEFORE editing it. You need the current content\n"
   "   to apply edits correctly. Read is necessary and expected.\n"
   "5. After reading, apply the edits specified in the wave doc actions.\n"
   "6. Run focused tests while implementing, but do NOT launch the wave's long Verify command through bash.\n"
   "   After you return, the coordinator runs that exact declaration through the owned verification lane.\n"
   "7. Do NOT call /wave-done; the runtime coordinator owns status transitions only.\n"
   "   It verifies the expected branch, changed wave files, and the owned gate's terminal result.\n"
   "   Only that evidence marks the wave DONE.\n"
   "\n"
   "The plan follows. Start implementing immediately.\n"))

;; ============================================================
;; BUG-0027: git-root contract lines
;; ============================================================

(test-case "BUG-0027: git root pinned + correction line present when base-dir is not the git root"
  (define dir (make-fixture-dir #:git-at-q? #t))
  (dynamic-wind void
                (lambda ()
                  (define prompt (build-prompt dir))
                  (check-true (string-contains? prompt "- Git root: "))
                  (check-true (string-contains? prompt (path->string (build-path dir "q")))
                              "the git root path (base/q) must be pinned")
                  (check-true (string-contains? prompt "run all git commands against the git root"))
                  (check-true (string-contains? prompt git-root-correction-line)))
                (lambda () (cleanup-tmp dir))))

(test-case "BUG-0027: correction line ABSENT when base-dir IS the git root (iff)"
  (define dir (make-fixture-dir #:git-at-base? #t))
  (dynamic-wind void
                (lambda ()
                  (define prompt (build-prompt dir))
                  (check-true (string-contains? prompt "- Git root: ")
                              "git root (== base) is still pinned")
                  (check-false (string-contains? prompt "run all git commands against the git root")
                               "no correction needed when base == git root"))
                (lambda () (cleanup-tmp dir))))

(test-case "BUG-0027: no git root found — none-line, no correction (env-tolerant)"
  (define dir (make-fixture-dir))
  (dynamic-wind
   void
   (lambda ()
     (define prompt (build-prompt dir))
     (define root (find-git-root-dir dir))
     (cond
       [(not root)
        (check-true (string-contains? prompt "- Git root: none found"))
        (check-false (string-contains? prompt "run all git commands against the git root"))]
       [else
        ;; Pathological environment (tmp dir inside a repo): the
        ;; iff contract must still hold.
        (check-equal? (string-contains? prompt "run all git commands against the git root")
                      (not (equal? (simplify-path (path->complete-path root))
                                   (simplify-path (path->complete-path dir)))))]))
   (lambda () (cleanup-tmp dir))))

;; ============================================================
;; BUG-0026: scratch-file guidance
;; ============================================================

(test-case "BUG-0026: single-wave prompt carries the sanctioned scratch-file guidance"
  (define dir (make-fixture-dir #:git-at-q? #t))
  (dynamic-wind void
                (lambda ()
                  (define prompt (build-prompt dir))
                  (check-true (string-contains? prompt scratch-guidance-sentence))
                  (check-true (string-prefix? prompt planning-implement-prompt)
                              "prompt must start with the (extended) template verbatim"))
                (lambda () (cleanup-tmp dir))))

;; ============================================================
;; Snapshot assertions: no other template text changed
;; ============================================================

(test-case "snapshot: contract section = pre-W4 text + git-root lines + checkpoint block (base ≠ root)"
  (define dir (make-fixture-dir #:git-at-q? #t))
  (dynamic-wind
   void
   (lambda ()
     (define section (normalize-section (contract-section (build-prompt dir))))
     (check-equal?
      section
      (string-append
       "\n"
       "- Project root (base-dir): <BASE>\n"
       "- Process working directory: <CWD>\n"
       "- Git root: <GITROOT>\n"
       "- run all git commands against the git root (`cd q` or `git -C q`)\n"
       "- Source subdir is 'q' under the project root. Resolve 'File:' paths relative to the project root unless they are absolute.\n"
       "- Declared file targets (existence checked against project root):\n"
       "  * q/tui/keybindings/key-dispatch.rkt [exists]\n"
       "  * q/missing-file.rkt [MISSING]\n"
       "\n"
       checkpoint-contract-block))
     ;; Stripping the two added lines and the checkpoint block must yield
     ;; the exact pre-W4 section — proves nothing else changed.
     (check-equal?
      (string-replace
       (string-replace (string-replace section "- Git root: <GITROOT>\n" "")
                       "- run all git commands against the git root (`cd q` or `git -C q`)\n"
                       "")
       checkpoint-contract-block
       "")
      pre-w4-contract-section))
   (lambda () (cleanup-tmp dir))))

(test-case "snapshot: contract section = pre-W4 text + git-root line only (base == root)"
  (define dir (make-fixture-dir #:git-at-base? #t))
  (dynamic-wind void
                (lambda ()
                  (define section (normalize-section (contract-section (build-prompt dir))))
                  (check-true (string-contains? section "## Mid-Wave Checkpoint Contract (BUG-0030)")
                              "BUG-0030 block present in base==root fixture too")
                  (check-equal? (string-replace (string-replace section "- Git root: <GITROOT>\n" "")
                                                checkpoint-contract-block
                                                "")
                                pre-w4-contract-section)
                  (check-false (string-contains? section "run all git commands")))
                (lambda () (cleanup-tmp dir))))

;; W4 (#10309): ONE bounded recognition-only guidance line. The snapshot below
;; strips it before comparing with the frozen pre-W4 template, so any OTHER
;; template drift still fails this test. A pin assertion checks exactly one
;; occurrence so the line cannot be silently dropped or duplicated. The marker
;; is version-labelled, so the test pins the full wording but derives the label
;; at runtime; no current-release version literal is hard-coded (BUG-0009).
(define w10306-w4-guidance-rx
  (pregexp (string-append "9\\. \\[v[0-9]+\\.[0-9]+\\.[0-9]+-W4\\] A read-only "
                          "`cd <dir> && grep/sed -n/head \\.\\.\\.` chain "
                          "often has an equivalent native read/grep call with an absolute path "
                          "\\(\\+ offset/limit\\); this only RECOGNIZES that an equivalent exists — "
                          "per-instance flag/pipe judgment and tool choice stay with you, and "
                          "productive compound edit/test/verify sequences are unaffected\\.
")))
(define w10306-w4-guidance-line
  (or (car (regexp-match w10306-w4-guidance-rx planning-implement-prompt))
      (error 'w10306-w4-guidance-line "pinned guidance line missing")))

;; W3 (#10283, current milestone): rule 3 was corrected — planning-read is DENIED in
;; author phases (the tool-call-pre hook refused it 8 times in recorded
;; sessions while the old prompt line promised it). The snapshot below
;; normalizes the deliberate rule-3 delta before comparing with the frozen
;; pre-W4 template, so any OTHER template drift still fails this test.
(define w10303-rule3-new
  (string-append "3. Do NOT use planning-write or planning-read during implementation.\n"
                 "   Planning tools stay denied in author phases; STATE and VALIDATION\n"
                 "   questions are answered by the coordinator, which owns them.\n"))
(define w10303-rule3-old
  (string-append "3. Do NOT use planning-write during implementation.\n"
                 "   planning-read is allowed to check STATE or VALIDATION.\n"))

(test-case "snapshot: planning-implement-prompt = pre-W4 template + rule-3 correction + exactly the scratch line"
  (check-equal? (string-replace
                 (string-replace (string-replace planning-implement-prompt w10306-w4-guidance-line "")
                                 w10303-rule3-new
                                 w10303-rule3-old)
                 scratch-guidance-line
                 "")
                pre-w4-planning-implement-prompt)
  (check-equal? (length (regexp-match* (regexp-quote w10306-w4-guidance-line)
                                       planning-implement-prompt))
                1
                "W4 guidance must be exactly one pinned line")
  (check-true (string-contains? planning-implement-prompt w10303-rule3-new)
              "rule 3 must deny planning-read explicitly")
  (check-false (string-contains? planning-implement-prompt "planning-read is allowed")
               "the prompt must not promise a tool the author-phase policy denies")
  (check-equal? (length (regexp-match* (regexp-quote scratch-guidance-line)
                                       planning-implement-prompt))
                1
                "scratch guidance must be exactly one line"))
