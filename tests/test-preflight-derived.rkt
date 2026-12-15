;; @speed fast
;; @suite default
;; @boundary unit
;; @mutates none

#lang racket

;; q/tests/test-preflight-derived.rkt — W5 derived-preflight qualification.
;; Pins the deterministic classification/reporting contract of
;; scripts/preflight-derived.rkt and its structural refusal to mutate in
;; --check mode.

(require rackunit
         racket/file
         (file "../scripts/preflight-derived.rkt"))

(test-case "check mode is the fail-closed default"
  (check-equal? (mode-from-args '()) 'check)
  (check-equal? (mode-from-args '("--check")) 'check)
  (check-equal? (mode-from-args '("--verify")) 'check)
  (check-equal? (mode-from-args '("--regenerate")) 'regenerate))

(test-case "check mode emits only read-only canonical verifiers"
  (define cmds (commands-for-mode (mode-from-args '("--check"))))
  (check-equal? cmds read-only-commands)
  (check-equal? (map car cmds)
                '("metrics" "release-derived"
                            "metadata-classification"
                            "subsystem-manifest"
                            "tier-ownership"
                            "parameter-inventory"
                            "prompt-pins"))
  (for ([c (in-list cmds)])
    (check-false (mutating-command? c) (format "~s must not mutate" c)))
  (check-equal? (cadddr (first cmds)) "README.md")
  (check-equal? (command-script-path (first cmds)) "scripts/metrics.rkt")
  (check-equal?
   (command-script-path (list "parameter-inventory" "raco" "test" "tests/test-arch-parameters.rkt"))
   "tests/test-arch-parameters.rkt"))

(test-case "regenerate mode emits only canonical generators"
  (define cmds (commands-for-mode 'regenerate))
  (check-equal? cmds regenerate-commands)
  (check-equal? (map command-script-path cmds)
                '("scripts/release-prep.rkt" "scripts/metrics.rkt"
                                             "scripts/sync-readme-status.rkt"
                                             "scripts/subsystem-manifest.rkt"
                                             "scripts/tier-ownership-matrix.rkt"))
  (for ([c (in-list cmds)])
    (check-true (mutating-command? c) (format "~s must be a generator" c))))

(test-case "affected surfaces map changed tracked paths to canonical checks"
  (check-equal? (affected-check-names '("README.md")) '("metrics"))
  (check-equal? (affected-check-names '("tests/test-foo.rkt")) '("tier-ownership"))
  (check-equal? (affected-check-names '("docs/architecture/parameter-inventory.rktd"))
                '("parameter-inventory"))
  (check-equal? (affected-check-names '("agent/iteration/counters.rkt")) '("parameter-inventory"))
  (check-equal? (affected-check-names '("scripts/release-prep.rkt")) '("release-derived"))
  (check-equal? (affected-check-names '(".planning/PLAN.md")) '())
  (check-equal? (affected-check-names '("README.md" "docs/architecture/subsystem-manifest.rktd"))
                '("metrics" "subsystem-manifest")))

(test-case "prompt-pin owners select the prompt-pins check (v1.03.04 W3, #10290)"
  (check-equal? (affected-check-names '("extensions/gsd/prompts.rkt")) '("prompt-pins"))
  ;; The three owner files also match the tests/*.rkt tier-ownership rule;
  ;; both surfaces are kept (a path may affect more than one surface).
  (check-equal? (affected-check-names '("tests/test-gsd-executor-retry-characterization.rkt"))
                '("tier-ownership" "prompt-pins"))
  (check-equal? (affected-check-names '("tests/test-gsd-executor-ergonomics-prompt.rkt"))
                '("tier-ownership" "prompt-pins"))
  (check-equal? (affected-check-names '("tests/test-gsd-planning.rkt"))
                '("tier-ownership" "prompt-pins"))
  (define pins (filter (λ (c) (equal? (car c) "prompt-pins")) read-only-commands))
  (check-equal? (length pins) 1 "exactly one prompt-pins command")
  (check-equal? (command-script-path (car pins)) "tests/test-gsd-executor-retry-characterization.rkt")
  (check-equal? (map car (select-commands (commands-for-mode 'check) '("extensions/gsd/prompts.rkt")))
                '("prompt-pins")))

(test-case "selection never yields a zero-check pass"
  (define all (commands-for-mode 'check))
  (check-equal? (select-commands all '()) all)
  (check-equal? (select-commands all '(".planning/PLAN.md")) all)
  (check-equal? (map car (select-commands all '("README.md"))) '("metrics"))
  (check-equal? (map car (select-commands all '("README.md" "agent/loop.rkt")))
                '("metrics" "parameter-inventory")))

(test-case "classify-status is deterministic"
  (check-eq? (classify-status 0) 'pass)
  (check-eq? (classify-status 1) 'fail)
  (check-eq? (classify-status 127) 'fail))

(test-case "build-report sorts by name and is repeatable"
  (define raw
    (list (list "zeta" 1 "out-z" "err-z") (list "alpha" 0 "out-a" "") (list "mid" 0 "out-m" "")))
  (define report (build-report raw))
  (check-equal? (map (λ (r) (hash-ref r 'name)) report) '("alpha" "mid" "zeta"))
  (check-equal? (map (λ (r) (hash-ref r 'status)) report) '(pass pass fail))
  (check-equal? report (build-report raw))
  (check-equal? report (build-report (reverse raw)))
  (check-equal? (report-exit-code report) 1)
  (check-equal? (report-exit-code (build-report (list (list "a" 0 "" "")))) 0))

(test-case "render-report is byte-stable and names each check"
  (define report (build-report (list (list "b" 1 "" "detail") (list "a" 0 "" ""))))
  (check-equal? (render-report report) (render-report report))
  (define text (render-report report))
  (check-true (string-contains? text "[PASS] a (exit 0)"))
  (check-true (string-contains? text "[FAIL] b (exit 1)"))
  (check-true (string-contains? text "2 check(s), 1 failed")))

(test-case "check mode fails closed on missing canonical scripts without generators"
  (define root (make-temporary-file "preflight-derived-~a" 'directory))
  (dynamic-wind void
                (λ ()
                  (define-values (report code) (run-preflight '("--check") #:root root))
                  (check-equal? code 1 "a missing canonical checker must fail the run")
                  (check-equal? (map (λ (r) (hash-ref r 'name)) report)
                                '("metadata-classification" "metrics"
                                                            "parameter-inventory"
                                                            "prompt-pins"
                                                            "release-derived"
                                                            "subsystem-manifest"
                                                            "tier-ownership"))
                  (for ([r (in-list report)])
                    (check-eq? (hash-ref r 'status) 'fail)
                    (check-equal? (hash-ref r 'exit) 127)
                    (check-equal? (hash-ref r 'error) "missing canonical script"))
                  ;; No tracked artifact was created by the read-only path.
                  (check-equal? (directory-list root) '()))
                (λ ()
                  (with-handlers ([exn:fail? void])
                    (delete-directory/files root)))))
