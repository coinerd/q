#lang racket

;; @speed fast  ;; @suite default
;; @boundary integration
;; v1.03.06 W1 (#10306): compound-command recognition module tests.
;;
;; RED-first: before the module existed these tests could not compile.
;; Coverage: family refinement (git/raco subcommands), sed -n/-i semantics,
;; cd target classes, abstention triggers, redirection refinement,
;; composition/aggregate determinism, fail-closed emission (no raw text).

(require rackunit
         rackunit/text-ui
         racket/format
         racket/hash
         racket/list
         racket/string
         (only-in "../benchmarks/eval/compound-commands.rkt"
                  analyze-compound
                  aggregate-compounds
                  command-unbalanced?
                  first-abstention-trigger
                  native-coverage-class
                  split-statements
                  strip-comments-outside-quotes))

(define (fams cmd)
  (hash-ref (analyze-compound cmd) 'families))

(define suite
  (test-suite "compound-command recognition"

    (test-case "quote parity counts raw occurrences (escaped quotes count)"
      ;; \" inside a single-quoted context is still a raw double quote for
      ;; the parity check — matches the python research analyzer exactly
      (check-true (command-unbalanced? "echo \"ok"))
      (check-false (command-unbalanced? "echo \"ok\""))
      (check-true (command-unbalanced? "grep 'pattern")))

    (test-case "comment stripping preserves quoted #"
      (check-equal? (strip-comments-outside-quotes "echo '# not a comment'") "echo '# not a comment'")
      (check-equal? (strip-comments-outside-quotes "ls # comment") "ls "))

    (test-case "abstention triggers (conservative, first-match)"
      (check-equal? (first-abstention-trigger "cd x && $(compute)") 'command-substitution)
      (check-equal? (first-abstention-trigger "cat <<EOF") 'heredoc)
      (check-equal? (first-abstention-trigger "for f in *; do echo $f; done") 'control-block)
      (check-equal? (first-abstention-trigger "sudo make install") 'privileged-or-indirect)
      (check-equal? (first-abstention-trigger "find . -exec rm {} \\;") 'find-exec)
      (check-equal? (first-abstention-trigger "server &") 'background)
      (check-equal? (first-abstention-trigger "f() { echo; }") 'function-def)
      (check-false (first-abstention-trigger "grep -rn needle src/")))

    (test-case "git subcommand refinement"
      (check-equal? (fams "git status && git log --oneline") '(git-status git-log))
      (check-equal? (fams "git add -A && git commit -m msg") '(git-add git-commit))
      (check-equal? (fams "git merge-base main dev") '(git-merge-base)))

    (test-case "raco subcommand refinement"
      (check-equal? (fams "raco make main.rkt") '(raco-make))
      (check-equal? (fams "raco test tests/x.rkt") '(raco-test))
      (check-equal? (fams "raco fmt .") '(raco-fmt)))

    (test-case "sed -n vs -i"
      ;; sed -n prints (recognition: native-covered read); sed -i mutates
      (check-equal? (hash-ref (analyze-compound "sed -n 5p file") 'native-coverage)
                    (hasheq 'covered 1))
      (check-equal? (hash-ref (analyze-compound "sed -i s/a/b/ file") 'native-coverage)
                    (hasheq 'gap-mutating 1)))

    (test-case "cd target classes"
      (check-equal? (hash-ref (analyze-compound "cd /abs/dir && grep x") 'cd-target-classes)
                    '(absolute))
      (check-equal? (hash-ref (analyze-compound "cd ../.. && ls") 'cd-target-classes) '(upward))
      (check-equal? (hash-ref (analyze-compound "cd ../up && ls") 'cd-target-classes) '(relative))
      (check-equal? (hash-ref (analyze-compound "cd ~/x && ls") 'cd-target-classes) '(home))
      (check-equal? (hash-ref (analyze-compound "cd $WORK && ls") 'cd-target-classes) '(env-var))
      (check-equal? (hash-ref (analyze-compound "cd ./deep && ls") 'cd-target-classes)
                    '(relative-deep)))

    (test-case "read-only + redirection upgrades to mutating recognition"
      (check-equal? (hash-ref (hash-ref (analyze-compound "grep x > out.txt") 'class-counts)
                              'read-only-with-redirection)
                    1))

    (test-case "execution families recognized as by-design bash"
      (check-true (hash-ref (analyze-compound "racket main.rkt --version") 'has-execution))
      (check-equal? (hash-ref (analyze-compound "racket main.rkt") 'native-coverage)
                    (hasheq 'by-design-bash 1)))

    (test-case "analyze-compound fails closed on unbalanced quotes"
     (check-equal? (hash-ref (analyze-compound "grep 'unterminated") 'abstained)
                   'unbalanced-quotes))

   (test-case "unknown families abstain to unknown-family"
      (define cc (hash-ref (analyze-compound "zorp --mystery") 'class-counts))
      (check-equal? (hash-ref cc 'unknown-family) 1))

    (test-case "emitted structure carries no raw command text"
      (define rec (analyze-compound "grep -rn needle src/calc.rkt"))
      (define rec-str (format "~a" rec))
      (check-false (string-contains? rec-str "needle") "raw argument leaked")
      (check-false (string-contains? rec-str "src/calc.rkt") "raw path leaked")
      ;; families survive (bounded enum)
      (check-equal? (hash-ref rec 'families) '(grep)))

    (test-case "quote-aware splitting: separators inside quotes are not stages"
      ;; real defect found during qualification: pipes/; inside '...' or "..."
      ;; must not be treated as compound separators (shell semantics preserved)
      (define-values (ok1 stmts1) (split-statements "sed -n '140,175p;225,245p' file.rkt"))
      (check-true ok1)
      (check-equal? (for/sum ([s (in-list stmts1)]) (length s))
                    1
                    "semicolons inside single quotes are one stage")
      (define-values (ok2 stmts2) (split-statements "grep -rn \"a|b\" src | head"))
      (check-true ok2)
      (check-equal? (for/sum ([s (in-list stmts2)]) (length s))
                    2
                    "pipe inside double quotes does not split; the real one does")
      (check-equal? (hash-ref (analyze-compound "grep -rn \"a|b\" src | head") 'families)
                    '(grep head)))

    (test-case "composition: pipeline and sequence segments are distinct"
      (define-values (ok stmts)
        (split-statements "find /a -maxdepth 1 | head -50; echo ok; find /b | head"))
      (check-true ok)
      (check-equal? (length stmts) 3)
      (check-equal? (for/sum ([s (in-list stmts)]) (length s)) 5))

    (test-case "aggregate determinism: same corpus -> identical aggregate"
      (define cmds
        '("grep -rn needle" "racket main.rkt" "cd /x && sed -n 3p f" "git add -A && git commit"))
      (define records
        (for/list ([c (in-list cmds)]
                   [i (in-naturals)])
          (hash-union (analyze-compound c) (hasheq 'sid (format "~a" i)))))
      (define a1 (aggregate-compounds records))
      (define a2 (aggregate-compounds records))
      (check-equal? a1 a2 "aggregate must be deterministic")
      (check-equal? (hash-ref a1 'bash-commands) 4)
      (check-equal? (hash-ref a1 'cd-leading-compounds) 1 "only the cd-leading compound counts"))))

(run-tests suite)
