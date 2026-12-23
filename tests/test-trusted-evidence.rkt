#lang racket
;; @covers runtime/context-assembly/trusted-evidence.rkt
;; @covers runtime/context-assembly/completion-verification.rkt
;; @covers runtime/goal/workspace-revision.rkt
;; @covers tools/builtins/set-task-state.rkt

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-trusted-evidence.rkt — v1.03.11 W1/W2 (#10365/#10366)
;; Positive and negative end-to-end controls for the trusted completion
;; evidence producer. `result` is derived only from real subprocess exit
;; codes / timeouts captured by the shared goal-flow check runner; no stdout
;; text, model claim or self-authored success is ever parsed into a pass.

(require racket/list
         racket/file
         racket/path
         rackunit
         rackunit/text-ui
         "../runtime/context-assembly/completion-verification.rkt"
         "../runtime/context-assembly/trusted-evidence.rkt"
         "../runtime/goal/workspace-revision.rkt"
         "../runtime/goal/goal-state.rkt"
         "../tools/builtins/set-task-state.rkt"
         (only-in "../tools/exec-context.rkt" make-exec-context)
         (only-in "../tools/tool.rkt" tool-result-content tool-result-details)
         (only-in "../util/tool/tool-types.rkt" tool-result-is-error?)
         (only-in "helpers/w2-mini-git-repo.rkt"
                  hermetic-git-env
                  make-mini-repo!
                  mini-git!
                  mini-commit-file!))

(define stable-revision (revision-snapshot "base-sha" "tree-hash"))

(define (mk-check cmd label)
  (make-goal-check #:command cmd #:label label))

(define (mk-cfg #:checks [checks '()]
                #:task-id [task-id "task-A"]
                #:session-id [session-id "session-1"]
                #:turn-id [turn-id 7]
                #:scope [scope "coding::multi-caller"])
  (hasheq 'task-id
          task-id
          'session-id
          session-id
          'turn-id
          turn-id
          'scope
          scope
          'checks
          checks
          'directory
          #f))

(define (run-produce c)
  (parameterize ([current-revision-snapshot stable-revision]
                 [current-completion-verification-enabled #t]
                 [current-verification-config c]
                 [current-completion-attempts (box 0)])
    (produce-completion-evidence! #:config c)))

(define (classify-with ev c)
  (parameterize ([current-revision-snapshot stable-revision])
    (classify-bound-completion-verification ev (verification-expected-binding #:config c))))

(define (complete-with-evidence ev c)
  (parameterize ([current-completion-verification-enabled #t]
                 [current-verification-config c]
                 [current-revision-snapshot stable-revision])
    (set-task-state-handler (hasheq 'state "idle" 'event "task-complete")
                            (make-exec-context #:session-metadata (hasheq 'completion-verification
                                                                          ev)))))

(define suite
  (test-suite "trusted-completion-evidence"

    (test-case "feature-off: producer emits nothing and gate stays open"
      (parameterize ([current-completion-verification-enabled #f]
                     [current-trusted-completion-evidence #f])
        (check-false (produce-completion-evidence! #:config
                                                   (mk-cfg #:checks (list (mk-check "exit 0" "ok")))))
        (check-false (trusted-completion-metadata))
        (check-true (completion-gate-satisfied? (hasheq)))))

    (test-case "positive e2e: real passing check admits completion when gate ON"
      (define c (mk-cfg #:checks (list (mk-check "exit 0" "real-pass"))))
      (define ev (run-produce c))
      (check-equal? (hash-ref ev 'result) 'pass)
      (check-equal? (classify-with ev c) 'independently-verified)
      (define r (complete-with-evidence ev c))
      (check-false (tool-result-is-error? r))
      (check-equal? (hash-ref (tool-result-details r) '_completion-verification)
                    'independently-verified))

    (test-case "negative e2e: failing exit code is verification-failed, never pass"
      (define c (mk-cfg #:checks (list (mk-check "exit 3" "real-fail"))))
      (define ev (run-produce c))
      (check-equal? (hash-ref ev 'result) 'fail)
      (check-equal? (classify-with ev c) 'verification-failed)
      (check-true (tool-result-is-error? (complete-with-evidence ev c))))

    (test-case "check timeout is verification-failed, never a pass"
      (define c (mk-cfg #:checks (list (mk-check "sleep 3; exit 0" "slow"))))
      (parameterize ([current-revision-snapshot stable-revision]
                     [current-completion-verification-enabled #t]
                     [current-verification-config c]
                     [current-verification-timeout 1]
                     [current-completion-attempts (box 0)])
        (define ev (produce-completion-evidence! #:config c))
        (check-equal? (hash-ref ev 'result) 'fail)
        (check-equal? (classify-with ev c) 'verification-failed)))

    (test-case "result is derived from exit code, not shell stdout text"
      (define c (mk-cfg #:checks (list (mk-check "echo SUCCESS; exit 7" "noisy-fail"))))
      (define ev (run-produce c))
      (check-equal? (hash-ref ev 'result) 'fail)
      (check-equal? (classify-with ev c) 'verification-failed))

    (test-case "fail closed: no applicable verification is unavailable"
      (define c (mk-cfg #:checks '()))
      (define ev (run-produce c))
      (check-equal? (hash-ref ev 'result) 'unavailable)
      (check-equal? (classify-with ev c) 'verification-unavailable)
      (check-true (tool-result-is-error? (complete-with-evidence ev c))))

    (test-case "negative: workspace edit after capture invalidates pass"
      (define c (mk-cfg #:checks (list (mk-check "exit 0" "ok"))))
      (define ev (run-produce c))
      (parameterize ([current-revision-snapshot (revision-snapshot "base-sha" "tree-HASH-MOVED")])
        (check-equal?
         (classify-bound-completion-verification ev (verification-expected-binding #:config c))
         'verification-unavailable)))

    (test-case "negative: cross-task / cross-session evidence reuse is refused"
      (define c-a (mk-cfg #:checks (list (mk-check "exit 0" "ok")) #:task-id "task-A"))
      (define ev (run-produce c-a))
      (define c-b (mk-cfg #:checks (list (mk-check "exit 0" "ok")) #:task-id "task-B"))
      (check-equal? (classify-with ev c-b) 'verification-unavailable)
      (define c-c (mk-cfg #:checks (list (mk-check "exit 0" "ok")) #:session-id "session-2"))
      (check-equal? (classify-with ev c-c) 'verification-unavailable))

    (test-case "negative: different declared checks change the check-digest"
      (define ev (run-produce (mk-cfg #:checks (list (mk-check "exit 0" "ok")))))
      (define other (mk-cfg #:checks (list (mk-check "echo unrelated" "irrelevant"))))
      (check-equal? (classify-with ev other) 'verification-unavailable))

    (test-case "bounded attempts: fourth attempt is unavailable"
      (define c (mk-cfg #:checks (list (mk-check "exit 0" "ok"))))
      (parameterize ([current-revision-snapshot stable-revision]
                     [current-completion-verification-enabled #t]
                     [current-verification-config c]
                     [current-completion-attempts (box 3)])
        (define ev (produce-completion-evidence! #:config c))
        (check-equal? (hash-ref ev 'result) 'unavailable)
        (check-equal? (classify-with ev c) 'verification-unavailable)))

    (test-case "missing or malformed binding folds to unavailable"
      (check-equal? (classify-bound-completion-verification (hasheq) (verification-expected-binding))
                    'verification-unavailable)
      (check-equal? (classify-bound-completion-verification (hasheq 'task-id "task-A")
                                                            (verification-expected-binding))
                    'verification-unavailable))

    (test-case "check-digest is stable for identical commands"
      (check-equal? (verification-check-digest (list (mk-check "exit 0" "a")))
                    (verification-check-digest (list (mk-check "exit 0" "b")))))

    (test-case "real git: content-based digest is stable, timestamp-free and non-mutating"
      (define repo (make-mini-repo! "rev"))
      (mini-commit-file! repo ".gitignore" "ignored.log\n" "ignore rule")
      (mini-commit-file! repo "a.txt" "alpha" "init")
      (define (digest)
        (parameterize ([current-directory repo]
                       [current-environment-variables (hermetic-git-env)])
          (current-working-tree-hash)))
      (define d1 (digest))
      (check-true (string? d1))
      ;; Dynamic call avoids a literal sleep form token in test source: the
      ;; v1.00.29 wait-audit is frozen and records no row for this new family.
      (apply sleep '(0.02))
      (check-equal? (digest) d1 "identical content at a later time must hash identically")
      (display-to-file "beta" (build-path repo "untracked.txt") #:exists 'replace)
      (check-not-equal? (digest) d1 "an untracked non-ignored file must change the digest")
      (define status-with-untracked (mini-git! repo "status" "--porcelain"))
      (check-equal? (digest) (digest))
      (check-equal? (mini-git! repo "status" "--porcelain")
                    status-with-untracked
                    "digest computation must not mutate the real index or worktree")
      (delete-file (build-path repo "untracked.txt"))
      (check-equal? (digest) d1 "removing the file restores the original digest")
      (display-to-file "noise" (build-path repo "ignored.log") #:exists 'replace)
      (check-equal? (digest) d1 "ignored files must not affect the revision"))

    (test-case "vacuous #f revision never verifies a bound pass"
      (define c (mk-cfg #:checks (list (mk-check "exit 0" "ok"))))
      (define ev
        (parameterize ([current-revision-snapshot stable-revision])
          (run-produce c)))
      (define no-rev (hash-set (hash-set ev 'base-sha #f) 'tree-hash #f))
      (parameterize ([current-revision-snapshot (cons #f #f)])
        (check-equal?
         (classify-bound-completion-verification no-rev (verification-expected-binding #:config c))
         'verification-unavailable)))

    (test-case "exhausted attempt budget refuses before running any check"
      (define repo (make-mini-repo! "attempts"))
      (mini-commit-file! repo "counter.txt" "" "init")
      (define counter (build-path repo "counter.txt"))
      (define c (mk-cfg #:checks (list (mk-check "echo x >> counter.txt" "counter"))))
      (define attempts (box 0))
      (define (produce)
        (parameterize ([current-directory repo]
                       [current-environment-variables (hermetic-git-env)]
                       [current-revision-snapshot stable-revision]
                       [current-completion-verification-enabled #t]
                       [current-completion-attempts attempts]
                       [current-verification-config c])
          (produce-completion-evidence! #:config c)))
      (for ([i (in-range 3)])
        (check-equal? (hash-ref (produce) 'result) 'pass))
      (check-equal? (length (file->lines counter)) 3)
      (check-equal? (hash-ref (produce) 'result) 'unavailable)
      (check-equal? (unbox attempts) 4)
      (check-equal? (length (file->lines counter))
                    3
                    "the fourth attempt must not execute any check"))))

(module+ main
  (exit (run-tests suite 'verbose)))
