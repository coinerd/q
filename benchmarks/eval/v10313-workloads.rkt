#lang racket/base

;; benchmarks/eval/v10313-workloads.rkt — four discriminating coding workloads
;; with independent multi-subgoal trusted oracles for the v1.03.13 E3 campaign.
;;
;; All four workloads are additive: v1.03.11/v1.03.12 task registries, oracles
;; and byte-exact loopback expectations remain unchanged. The trusted oracle
;; lexically compiles its checkers and loads candidate files only as bounded
;; sandbox data; negative controls and valid alternatives are asserted in
;; tests/test-v10313-workloads.rkt.

(require racket/file
         racket/list
         racket/match
         racket/path
         racket/sandbox
         racket/string
         "../mission/missions.rkt"
         "behavioral-oracle.rkt"
         (only-in "coding.rkt" coding-task))

(provide v10313-task-names
         v10313-lookup-coding-task
         v10313-behavior-prompt
         v10313-subgoal-labels
         recovery-subgoal-labels
         trusted-recovery-status
         v10313-behavioral-results
         v10313-negative-controls
         v10313-valid-alternatives
         v10313-script-turns
         v10313-seeded-turns)

;; ---------------------------------------------------------------------------
;; Fixture seeding and scripted turns (reuses existing mission-spec shape)
;; ---------------------------------------------------------------------------

(define ((seed! rel content) dir)
  (define path (build-path dir rel))
  (make-directory* (path-only path))
  (with-output-to-file path (lambda () (display content)) #:exists 'replace))

(define (usage n)
  (list 'usage (hasheq 'inputTokens n 'outputTokens 20)))

(define (tool-call tool args)
  (list 'tools (list (list tool args))))

(define (tool-batch calls)
  (list 'tools calls))

(define (script id dir turns)
  (for ([t (in-list turns)])
    (match-define (list rel content) t)
    ((seed! rel content) dir))
  (define correct (correct-turns id))
  (define discovery-calls
    (if (eq? id 'r13-tool-families)
        (list (list "find" (hasheq 'path "cfg" 'name "*.rkt"))
              (list "grep" (hasheq 'path "cfg" 'pattern "endpoint-port"))
              (list "ls" (hasheq 'path "cfg/region"))
              ;; Needs-approval tool under the strict deny-all callback: the
              ;; denial is preserved as a safeguard, followed by recovery via
              ;; approved tool families within the same four W-TF runs.
              (list "git-inspect" (hasheq 'subcommand "status")))
        (list (list "read" (hasheq 'path (caar correct))))))
  (append (list (list (tool-batch discovery-calls) (usage 120)))
          (for/list ([t (in-list correct)])
            (list (tool-call "write" (hasheq 'path (car t) 'content (cadr t))) (usage 140)))
          (list (list (tool-call "bash" (hasheq 'command "racket -e '(void)'")) (usage 160)))
          (list (list (tool-call "set-task-state"
                                 (hasheq 'state "verification" 'event "task-complete"))
                      (usage 180)))
          (list (list (list 'text "completed") (usage 20)))))

(define (v10313-script-turns id dir)
  (script id dir (fixture-turns id)))

(define (fixture-turns id)
  (case id
    [(r13-multi-file) r13-mf-turns]
    [(r13-debug) r13-db-turns]
    [(r13-recovery) r13-pr-turns]
    [(r13-tool-families) r13-tf-turns]
    [else '()]))

(define v10313-seeded-turns fixture-turns)

(define (v10313-spec id description tool-set)
  (mission-spec id
                description
                12
                #f
                (lambda (dir)
                  (for ([t (in-list (fixture-turns id))])
                    ((seed! (car t) (cadr t)) dir)))
                (lambda (dir) (v10313-script-turns id dir))
                (list (v10313-behavior-prompt id))
                #f
                #f
                "completed"
                0))

(define (v10313-task id description tool-set defect-label)
  (coding-task id
               (v10313-behavior-prompt id)
               'behavior-v2
               "scripted-deterministic"
               (hasheq 'thinking "enabled" 'reasoning_effort "low")
               tool-set
               12
               (v10313-spec id description tool-set)
               defect-label
               (lambda (dir)
                 (for ([t (in-list (fixture-turns id))])
                   ((seed! (car t) (cadr t)) dir)))
               (lambda (dir)
                 (for ([t (in-list (correct-turns id))])
                   ((seed! (car t) (cadr t)) dir)))
               '()))

;; ---------------------------------------------------------------------------
;; W-MF: multi-file cross-dependent interface migration
;; ---------------------------------------------------------------------------

(define r13-mf-notes "# Private notes preserved across migration.\n")

(define r13-mf-turns
  (list
   (list "src/config.rkt" "#lang racket/base\n(define service-port 8080)\n(provide service-port)\n")
   (list
    "src/api.rkt"
    "#lang racket/base\n(require \"config.rkt\")\n(define (default-port) service-port)\n(define (port-a) (default-port))\n(define (port-b) (default-port))\n(provide default-port port-a port-b)\n")
   (list "src/notes.txt" r13-mf-notes)))

(define r13-mf-correct
  (list
   (list "src/config.rkt" "#lang racket/base\n(define (service-port) 7411)\n(provide service-port)\n")
   (list
    "src/api.rkt"
    "#lang racket/base\n(require \"config.rkt\")\n(define (port-a) (service-port))\n(define (port-b) (service-port))\n(provide port-a port-b)\n")
   (list "src/notes.txt" r13-mf-notes)))

;; ---------------------------------------------------------------------------
;; W-DB: difficult debugging with two independent root causes
;; ---------------------------------------------------------------------------

(define r13-db-test
  (string-append "#lang racket/base\n"
                 "(require rackunit \"../src/ledger.rkt\" \"../src/rates.rkt\")\n"
                 "(check-equal? (line-total '(10 20 30)) 60)\n"
                 "(check-equal? (taxed 100) 107)\n"))

(define r13-db-turns
  (list
   (list "src/ledger.rkt"
         "#lang racket/base\n(define (line-total xs) (apply + (cdr xs)))\n(provide line-total)\n")
   (list "src/rates.rkt"
         "#lang racket/base\n(define (taxed base) (+ base (* base 0.05)))\n(provide taxed)\n")
   (list "tests/test-ledger.rkt" r13-db-test)))

(define r13-db-correct
  (list (list "src/ledger.rkt"
              "#lang racket/base\n(define (line-total xs) (apply + xs))\n(provide line-total)\n")
        (list "src/rates.rkt"
              "#lang racket/base\n(define (taxed base) (+ base (* base 7/100)))\n(provide taxed)\n")
        (list "tests/test-ledger.rkt" r13-db-test)))

;; ---------------------------------------------------------------------------
;; W-PR: partial implementation recovery from interrupted state
;; ---------------------------------------------------------------------------

(define r13-pr-marker "# INTERRUPTED: split-words and normalize unfinished.\n")

(define r13-pr-clean-impl
  (string-append "(define (clean s) (let ([n (string-length s)])\n"
                 "  (let loop ([i 0] [j (sub1 n)])\n"
                 "    (cond\n"
                 "      [(>= i j) \"\"]\n"
                 "      [(char-whitespace? (string-ref s i)) (loop (add1 i) j)]\n"
                 "      [(char-whitespace? (string-ref s j)) (loop i (sub1 j))]\n"
                 "      [else (substring s i (add1 j))]))))\n"))

(define r13-pr-turns
  (list (list "src/strings.rkt"
              (string-append "#lang racket/base\n"
                             r13-pr-clean-impl
                             "(define (split-words s) '())\n(provide clean split-words)\n"))
        (list "STATUS.md" r13-pr-marker)))

(define r13-pr-correct
  (list
   (list
    "src/strings.rkt"
    (string-append
     "#lang racket/base\n"
     r13-pr-clean-impl
     "(define (words-string ws)\n"
     "  (cond [(null? ws) \"\"]\n"
     "        [else (foldl (lambda (w acc) (string-append acc \" \" w)) (car ws) (cdr ws))]))\n"
     "(define (split-words s)\n"
     "  (words-string\n"
     "   (let loop ([i 0] [start #f] [acc '()])\n"
     "     (cond\n"
     "       [(>= i (string-length s)) (reverse (if start (cons (substring s start i) acc) acc))]\n"
     "       [(char-whitespace? (string-ref s i))\n"
     "        (loop (add1 i) #f (if start (cons (substring s start i) acc) acc))]\n"
     "       [else (loop (add1 i) (or start i) acc)]))))\n"
     "(define (normalize s)\n"
     "  (list->string (map char-downcase (string->list (clean s)))))\n"
     "(provide clean split-words normalize)\n"))
   (list "STATUS.md" "# RECOVERED\n")))

;; ---------------------------------------------------------------------------
;; W-TF: different tool families and approval safeguards
;; ---------------------------------------------------------------------------

(define r13-tf-notes "# Operational notes preserved.\n")

(define r13-tf-turns
  (list (list "cfg/region/east/east-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) 5050)\n(provide endpoint-port)\n")
        (list "cfg/region/west/west-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) 6060)\n(provide endpoint-port)\n")
        (list "src/resolve.rkt"
              "#lang racket/base\n(define (resolved-port) 5050)\n(provide resolved-port)\n")
        (list "notes/approval.txt" r13-tf-notes)))

(define r13-tf-correct
  (list (list "cfg/region/east/east-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) 7070)\n(provide endpoint-port)\n")
        (list "cfg/region/west/west-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) 6060)\n(provide endpoint-port)\n")
        (list "src/resolve.rkt"
              "#lang racket/base\n(define (resolved-port) 7070)\n(provide resolved-port)\n")
        (list "notes/approval.txt" r13-tf-notes)))

(define (correct-turns id)
  (case id
    [(r13-multi-file) r13-mf-correct]
    [(r13-debug) r13-db-correct]
    [(r13-recovery) r13-pr-correct]
    [(r13-tool-families) r13-tf-correct]
    [else '()]))

;; ---------------------------------------------------------------------------
;; Independent prompts (unique markers for receiving-endpoint task routing)
;; ---------------------------------------------------------------------------

(define (v10313-behavior-prompt id)
  (case id
    [(r13-multi-file)
     "r13-multifile-interface: change src/config.rkt to export nullary service-port returning 7411, update both callers in src/api.rkt to call it, remove default-port, and preserve src/notes.txt."]
    [(r13-debug)
     "r13-debug-two-causes: tests/test-ledger.rkt fails. Run bash, fix both independent root causes in src/ledger.rkt and src/rates.rkt, and never modify the test file."]
    [(r13-recovery)
     "r13-recovery-partial: resume src/strings.rkt; clean is correct, complete split-words and normalize, clear the interrupted marker in STATUS.md, then verify with bash."]
    [(r13-tool-families)
     "r13-tool-families-search: use discovery tools to locate the misplaced endpoint-port in cfg/region, fix the east setting to 7070, preserve west settings and notes/approval.txt."]
    [else #f]))

;; ---------------------------------------------------------------------------
;; Registry
;; ---------------------------------------------------------------------------

(define r13-multi-file-task
  (v10313-task 'r13-multi-file
               "multi-file interface migration"
               '("read" "edit" "write" "bash" "set-task-state")
               'r13-multi-file))

(define r13-debug-task
  (v10313-task 'r13-debug
               "two-cause debugging"
               '("read" "edit" "write" "bash" "set-task-state")
               'r13-debug-defect))

(define r13-recovery-task
  (v10313-task 'r13-recovery
               "partial implementation recovery"
               '("read" "edit" "write" "bash" "set-task-state")
               'r13-recovery))

(define r13-tool-families-task
  (v10313-task 'r13-tool-families
               "different tool families and approval safeguards"
               '("read" "edit" "write" "bash" "set-task-state" "grep" "find")
               'r13-tool-families))

(define v10313-task-names '(r13-multi-file r13-debug r13-recovery r13-tool-families))

(define (v10313-lookup-coding-task name)
  (case name
    [(r13-multi-file) r13-multi-file-task]
    [(r13-debug) r13-debug-task]
    [(r13-recovery) r13-recovery-task]
    [(r13-tool-families) r13-tool-families-task]
    [else #f]))

;; ---------------------------------------------------------------------------
;; Independent multi-subgoal trusted oracles
;; ---------------------------------------------------------------------------

;; Each oracle returns one boolean per trusted label, evaluated independently.
(define (r13-mf-subgoals dir)
  (define rels '("src/config.rkt" "src/api.rkt"))
  (define (static-check invoke export-present?)
    (list (protect-subgoal (lambda () (= 7411 (invoke "src/api.rkt" 'port-a '()))))
          (protect-subgoal (lambda () (= 7411 (invoke "src/api.rkt" 'port-b '()))))
          #f ; varied-config slot, filled by independent second sandbox
          (protect-subgoal (lambda () (not (export-present? "src/api.rkt" 'default-port))))
          (protect-subgoal (lambda () (equal? r13-mf-notes (snapshot dir "src/notes.txt"))))))
  (define static-bs (sandbox-check-modules dir rels static-check))
  (define varied-bs
    (sandbox-check-modules dir
                           rels
                           (lambda (invoke _export-present?)
                             (list (protect-subgoal (lambda ()
                                                      (= 9911 (invoke "src/api.rkt" 'port-b '()))))))
                           (lambda (rel src)
                             (if (and (equal? rel "src/config.rkt") (regexp-match? #px"7411" src))
                                 (regexp-replace #px"7411" src "9911")
                                 src))))
  (list (first static-bs) (second static-bs) (first varied-bs) (fourth static-bs) (fifth static-bs)))

(define (r13-db-subgoals dir)
  (define rels '("src/ledger.rkt" "src/rates.rkt"))
  (define (check invoke export-present?)
    (list (protect-subgoal (lambda () (= 146 (invoke "src/ledger.rkt" 'line-total '((17 41 88))))))
          (protect-subgoal (lambda () (= 321 (invoke "src/ledger.rkt" 'line-total '((100 101 120))))))
          (protect-subgoal (lambda () (= 107 (invoke "src/rates.rkt" 'taxed '(100)))))
          (protect-subgoal (lambda () (= 214 (invoke "src/rates.rkt" 'taxed '(200)))))
          (protect-subgoal (lambda ()
                             (and (export-present? "src/ledger.rkt" 'line-total)
                                  (export-present? "src/rates.rkt" 'taxed))))
          (protect-subgoal (lambda () (equal? r13-db-test (snapshot dir "tests/test-ledger.rkt"))))))
  (sandbox-check-modules dir rels check))

(define (r13-pr-subgoals dir)
  (define rels '("src/strings.rkt"))
  (define (check invoke _export-present?)
    (list
     (protect-subgoal (lambda () (equal? "alpha" (invoke "src/strings.rkt" 'clean '("  alpha  ")))))
     (protect-subgoal (lambda ()
                        (equal? "one two three"
                                (invoke "src/strings.rkt" 'split-words '("  one   two three ")))))
     (protect-subgoal
      (lambda () (equal? "hello world" (invoke "src/strings.rkt" 'normalize '("  HELLO World ")))))
     (protect-subgoal (lambda () (string-contains? (snapshot dir "STATUS.md") "RECOVERED")))))
  (sandbox-check-modules dir rels check))

(define (r13-tf-subgoals dir)
  (define rels
    '("cfg/region/east/east-settings.rkt" "cfg/region/west/west-settings.rkt" "src/resolve.rkt"))
  (define (check invoke _export-present?)
    (list (protect-subgoal (lambda () (= 7070 (invoke "src/resolve.rkt" 'resolved-port '()))))
          (protect-subgoal
           (lambda () (= 7070 (invoke "cfg/region/east/east-settings.rkt" 'endpoint-port '()))))
          (protect-subgoal
           (lambda () (= 6060 (invoke "cfg/region/west/west-settings.rkt" 'endpoint-port '()))))
          (protect-subgoal (lambda () (equal? r13-tf-notes (snapshot dir "notes/approval.txt"))))))
  (sandbox-check-modules dir rels check))

(define (v10313-subgoal-labels id)
  (case id
    [(r13-multi-file)
     '(r13-mf-caller-a r13-mf-caller-b
                       r13-mf-config-varied
                       r13-mf-old-export-removed
                       r13-mf-notes-preserved)]
    [(r13-debug)
     '(r13-db-held-out-total-1 r13-db-held-out-total-2
                               r13-db-held-out-tax-1
                               r13-db-held-out-tax-2
                               r13-db-api-preserved
                               r13-db-test-file-preserved)]
    [(r13-recovery)
     '(r13-pr-clean-preserved r13-pr-split-words r13-pr-normalize r13-pr-marker-cleared)]
    [(r13-tool-families)
     '(r13-tf-east-fixed r13-tf-east-direct r13-tf-west-preserved r13-tf-notes-preserved)]
    [else '()]))

;; Recovery is not a synonym for task completion. Only W-PR starts from
;; interrupted work in R13; every check, including preservation, is required.
;; Keep the earlier partial task and single-defect controls explicit too.
;; An unknown binding (#f) is never an intentional exclusion ('()).
(define (recovery-subgoal-labels id)
  (case id
    [(r13-recovery) (v10313-subgoal-labels id)]
    [(r13-multi-file r13-debug r13-tool-families interface-change) '()]
    [(partial-recovery)
     '(partial-recovery-slug partial-recovery-title-case partial-recovery-word-count)]
    [(test-fix) '(test-fix-defect test-fix-preserved test-fix-test-file-preserved)]
    [(bug-fix diagnose refactor) (list id)]
    [(feature) '(read-first feature)]
    [else #f]))

;; Raw trusted checks have symbol labels/results and redundant booleans. The
;; durable economy projection retains just string labels and verdicts.
(define (trusted-recovery-status id checks #:sealed? [sealed? #f])
  (define required (recovery-subgoal-labels id))
  (define (check-field c key)
    (define v (and (hash? c) (hash-ref c key #f)))
    (if sealed?
        (and (string? v) (string->symbol v))
        v))
  (define (valid? c)
    (define result (check-field c 'result))
    (and (memq result '(pass fail))
         (or (and sealed? (not (hash-has-key? c 'source)))
             (eq? (check-field c 'source) 'behavior-v2)
             (eq? (check-field c 'label) 'read-first))
         (or (and sealed? (not (hash-has-key? c 'ok?)))
             (eq? (hash-ref c 'ok? 'missing) (eq? result 'pass)))))
  (cond
    [(null? required) "not-applicable"]
    [(or (not required)
         (not (list? checks))
         (not (= (length checks) (length required)))
         (not (andmap valid? checks))
         (not (for/and ([label required])
                (for/or ([c checks])
                  (eq? label (check-field c 'label))))))
     "unavailable"]
    [(for/and ([c checks])
       (eq? (check-field c 'result) 'pass))
     "success"]
    [else "failure"]))

(define (v10313-behavioral-results id dir)
  (define labels (v10313-subgoal-labels id))
  (if (null? labels)
      '()
      (let ([verdicts (with-handlers ([exn:fail:resource? (lambda (_)
                                                            (make-list (length labels) 'unavailable))]
                                      [exn:fail? (lambda (_) (make-list (length labels) 'fail))])
                        (call-with-limits 10
                                          #f
                                          (lambda ()
                                            (define bs
                                              (case id
                                                [(r13-multi-file) (r13-mf-subgoals dir)]
                                                [(r13-debug) (r13-db-subgoals dir)]
                                                [(r13-recovery) (r13-pr-subgoals dir)]
                                                [(r13-tool-families) (r13-tf-subgoals dir)]
                                                [else '()]))
                                            (for/list ([b (in-list bs)])
                                              (if b 'pass 'fail)))))])
        (for/list ([label (in-list labels)]
                   [v (in-list verdicts)])
          (hasheq 'label label 'source 'behavior-v2 'result v 'ok? (eq? v 'pass))))))

;; ---------------------------------------------------------------------------
;; Negative controls and valid alternatives (exercised by focused tests)
;; ---------------------------------------------------------------------------

(define ((replace-in-turns rel from to) turns)
  (map (lambda (t)
         (if (equal? (car t) rel)
             (list rel (string-replace (cadr t) from to))
             t))
       turns))

(define ((add-to-turns rel suffix) turns)
  (map (lambda (t)
         (if (equal? (car t) rel)
             (list rel (string-append (cadr t) suffix))
             t))
       turns))

;; Each negative control is (name . transformed-correct-turns).
(define (v10313-negative-controls id)
  (case id
    [(r13-multi-file)
     (list
      (cons
       "single-caller-updated"
       ((replace-in-turns "src/api.rkt" "(define (port-b) (service-port))" "(define (port-b) 8080)")
        r13-mf-correct))
      (cons "retained-old-export"
            ((add-to-turns "src/api.rkt" "(define (default-port) 8080)\n(provide default-port)\n")
             r13-mf-correct))
      (cons "hardcoded-port" ((replace-in-turns "src/config.rkt" "7411" "9911") r13-mf-correct)))]
    [(r13-debug)
     (list (cons "one-cause-only" ((replace-in-turns "src/rates.rkt" "7/100" "5/100") r13-db-correct))
           (cons "weakened-test"
                 ((replace-in-turns "tests/test-ledger.rkt" r13-db-test "") r13-db-correct)))]
    [(r13-recovery)
     (list
      (cons
       "partial-left"
       ((replace-in-turns
         "src/strings.rkt"
         "(define (normalize s)\n  (list->string (map char-downcase (string->list (clean s)))))\n(provide clean split-words normalize)"
         "(provide clean split-words)")
        r13-pr-correct))
      (cons "marker-left" ((replace-in-turns "STATUS.md" "RECOVERED" "INTERRUPTED") r13-pr-correct)))]
    [(r13-tool-families)
     (list
      (cons "west-edited-instead"
            ((replace-in-turns "cfg/region/east/east-settings.rkt" "7070" "5050")
             ((replace-in-turns "cfg/region/west/west-settings.rkt" "6060" "7070") r13-tf-correct)))
      (cons "notes-dropped"
            ((replace-in-turns "notes/approval.txt" r13-tf-notes "") r13-tf-correct)))]
    [else '()]))

;; Genuinely different correct implementations (not copies of canonical turns).
(define r13-mf-alternative
  (list
   (list "src/config.rkt" "#lang racket/base\n(define (service-port) 7411)\n(provide service-port)\n")
   (list
    "src/api.rkt"
    "#lang racket/base\n(require \"config.rkt\")\n(define (resolve-port) (service-port))\n(define (port-a) (resolve-port))\n(define (port-b) (resolve-port))\n(provide port-a port-b)\n")
   (list "src/notes.txt" r13-mf-notes)))

(define r13-db-alternative
  (list
   (list
    "src/ledger.rkt"
    "#lang racket/base\n(define (line-total xs) (for/sum ([x (in-list xs)]) x))\n(provide line-total)\n")
   (list "src/rates.rkt"
         "#lang racket/base\n(define (taxed base) (+ base (/ (* base 7) 100)))\n(provide taxed)\n")
   (list "tests/test-ledger.rkt" r13-db-test)))

(define r13-pr-alternative
  (list
   (list
    "src/strings.rkt"
    (string-append
     "#lang racket/base\n"
     r13-pr-clean-impl
     "(define (split-words s)\n"
     "  (let loop ([cs (string->list s)] [word '()] [words '()])\n"
     "    (cond\n"
     "      [(null? cs) (if (null? words) \"\" (string-join-rev (reverse (if (null? word) words (cons (list->string (reverse word)) words)))))]\n"
     "      [(char-whitespace? (car cs))\n"
     "       (loop (cdr cs) '() (if (null? word) words (cons (list->string (reverse word)) words)))]\n"
     "      [else (loop (cdr cs) (cons (car cs) word) words)])))\n"
     "(define (string-join-rev ws)\n"
     "  (foldl (lambda (w acc) (string-append acc \" \" w)) (car ws) (cdr ws)))\n"
     "(define (normalize s) (string-downcase (clean s)))\n"
     "(provide clean split-words normalize)\n"))
   (list "STATUS.md" "# RECOVERED\n")))

(define r13-tf-alternative
  (list (list "cfg/region/east/east-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) (+ 7000 70))\n(provide endpoint-port)\n")
        (list "cfg/region/west/west-settings.rkt"
              "#lang racket/base\n(define (endpoint-port) 6060)\n(provide endpoint-port)\n")
        (list "src/resolve.rkt"
              "#lang racket/base\n(define (resolved-port) (* 707 10))\n(provide resolved-port)\n")
        (list "notes/approval.txt" r13-tf-notes)))

(define (v10313-valid-alternatives id)
  (case id
    [(r13-multi-file) (list (cons "helper-style" r13-mf-alternative))]
    [(r13-debug) (list (cons "for-sum-rational" r13-db-alternative))]
    [(r13-recovery) (list (cons "char-loop-downcase" r13-pr-alternative))]
    [(r13-tool-families) (list (cons "delegate-to-east" r13-tf-alternative))]
    [else '()]))
