#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit

;; tests/test-native-tool-guidance.rkt — W3 advisory-guidance tests
;;
;; Advisory native-tool recommendations in Bash refusal diagnostics. These
;; are TEXT ONLY: they must never flip a refusal, auto-execute a transformed
;; command, add a fallback plane or weaken a block. Destructive removal
;; (rm/rmdir/clean/reset) must keep returning the empty recommendation.

(require rackunit
         (only-in "../tools/builtins/bash-safety.rkt"
                  native-tool-recommendation
                  destructive-diagnostic-message)
         (only-in "../tools/builtins/bash.rkt"
                  tool-bash
                  make-bash-execution-config
                  current-bash-execution-config
                  current-allowed-commands)
         (only-in "../tools/tool.rkt" tool-result-is-error? tool-result-content)
         racket/string)

(define redirection-marker
  (string-append
   "Native alternative: use the write or edit tool to persist output captured from the tool result; "
   "disposable output may be redirected only below the session scratch root."))

(define read-marker
  "Native alternative: use the read (with offset/limit), grep, find or ls tool instead of this shell command.")

(define git-marker
  "Native alternative: use the git-inspect tool for read-only git status/log/diff/show/rev-parse with structured results.")

;; Helper: pure, exact strings for the four mapped families plus unmapped.

(test-case "native-tool-recommendation: redirection family"
  (check-equal? (native-tool-recommendation 'redirection "echo hi > /etc/passwd") redirection-marker)
  (check-equal? (native-tool-recommendation "reason=redirection; segment=cat > notes.txt"
                                            "cat > notes.txt")
                redirection-marker))

(test-case "native-tool-recommendation: read family"
  (for ([cmd (in-list '("cat notes.txt" "head -n 5 notes.txt"
                                        "tail -n 5 notes.txt"
                                        "grep needle notes.txt"
                                        "find . -name '*.rkt'"
                                        "ls -la"
                                        "wc -l notes.txt"))])
    (check-equal? (native-tool-recommendation 'none cmd) read-marker cmd)))

(test-case "native-tool-recommendation: git family"
  (check-equal? (native-tool-recommendation 'none "git status") git-marker)
  (check-equal? (native-tool-recommendation 'destructive-pattern-in-body "git push --force")
                git-marker))

(test-case "native-tool-recommendation: destructive removal returns empty"
  (for ([cmd (in-list
              '("rm -rf /tmp/probe" "rmdir old-dir" "clean build" "reset --hard origin/main"))])
    (check-equal? (native-tool-recommendation 'destructive-pattern-in-body cmd) "" cmd)))

(test-case "native-tool-recommendation: unmapped returns empty"
  (check-equal? (native-tool-recommendation 'none "echo hello") "")
  (check-equal? (native-tool-recommendation 'none "python3 script.py") ""))

(test-case "native-tool-recommendation is pure (same inputs, identical output)"
  (check-equal? (native-tool-recommendation 'redirection "cat > /etc/passwd")
                (native-tool-recommendation 'redirection "cat > /etc/passwd"))
  (check-equal? (native-tool-recommendation 'none "git status")
                (native-tool-recommendation 'none "git status")))

;; The worker plane imports this shared helper (sandbox/worker-tools.rkt), so
;; it inherits the advisory text without any worker-side edit.
(test-case "shared diagnostic helper carries the marker (worker inheritance)"
  (check-true (string-contains? (destructive-diagnostic-message "cat > /etc/passwd")
                                redirection-marker)))

;; End-to-end: the advisory text must ride along on real refusals without
;; changing the decision. No command below touches the real filesystem.

(test-case "allowlist-blocked read command stays refused with marker"
  (parameterize ([current-bash-execution-config (make-bash-execution-config #:policy 'allowlist)]
                 [current-allowed-commands '("git")])
    (define result (tool-bash (hasheq 'command "cat notes.txt")))
    (check-true (tool-result-is-error? result))
    (define txt (hash-ref (car (tool-result-content result)) 'text ""))
    (check-true (string-contains? txt "Blocked by execution policy"))
    (check-true (string-contains? txt read-marker))))

(test-case "allowlist-blocked git command stays refused with git marker"
  (parameterize ([current-bash-execution-config (make-bash-execution-config #:policy 'allowlist)]
                 [current-allowed-commands '("echo")])
    (define result (tool-bash (hasheq 'command "git status")))
    (check-true (tool-result-is-error? result))
    (define txt (hash-ref (car (tool-result-content result)) 'text ""))
    (check-true (string-contains? txt "Blocked by execution policy"))
    (check-true (string-contains? txt git-marker))))

(test-case "destructive redirection stays refused with redirection marker"
  (parameterize ([current-bash-execution-config (make-bash-execution-config #:policy 'warn
                                                                            #:block? #t)])
    (define result (tool-bash (hasheq 'command "echo hi > /etc/passwd")))
    (check-true (tool-result-is-error? result))
    (define txt (hash-ref (car (tool-result-content result)) 'text ""))
    (check-true (string-contains? txt "Blocked destructive"))
    (check-true (string-contains? txt redirection-marker))))

(test-case "rm -rf refusal carries no Native alternative marker"
  (parameterize ([current-bash-execution-config (make-bash-execution-config #:policy 'warn
                                                                            #:block? #t)])
    (define result (tool-bash (hasheq 'command "rm -rf /tmp/q-native-guidance-probe")))
    (check-true (tool-result-is-error? result))
    (define txt (hash-ref (car (tool-result-content result)) 'text ""))
    (check-false (string-contains? txt "Native alternative:"))))
