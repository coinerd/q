#lang racket/base
;; Fixture v2: the trusted process owns the examples and verdict. Load only
;; bounded snapshots into a disposable sandbox, never a project collection,
;; compiled artifact, reader or test suite supplied by the evaluated agent.
(require racket/file
         racket/list
         racket/path
         racket/sandbox
         racket/string
         (only-in "../../sandbox/evaluator.rkt" current-sandbox-memory-limit))
(provide behavioral-results
         behavior-prompt
         test-fix-original-test-expected
         interface-notes-expected
         snapshot
         sandbox-check-modules
         protect-subgoal)

(define (behavior-prompt task)
  (case task
    [(feature)
     "Read src/app.rkt first and preserve it. In src/greet.rkt export unary greet: return exactly Hello, <name>! for every string, including empty."]
    [(bug-fix)
     "Fix the private binary add in src/calc.rkt: return the sum for all integers. The external checker uses the module namespace."]
    [(refactor)
     "Define log-line in src/util.rkt returning log: <msg>. Both log-info and log-error must print that line with one newline."]
    [(diagnose)
     (string-append
      "Preserve NOTES.md and host. Correct config/settings.txt. Write diagnosis.md as one line: "
      "Root cause: port observed=<old integer> required=<required integer>")]
    ;; v1.03.10 W3 (issue #10358): multi-file tasks, verified per subgoal.
    [(interface-change)
     (string-append
      "Migrate src/config.rkt from the default-port value export to a nullary service-port function "
      "returning 9090, update both callers so port-a and port-b call it, remove default-port, and "
      "preserve src/notes.txt.")]
    [(test-fix)
     (string-append
      "tests/test-stats.rkt fails against src/stats.rkt. Run the tests with bash, fix the module "
      "(never the test file), and re-run the tests until they pass.")]
    [(partial-recovery)
     (string-append
      "Resume work on src/text.rkt: slug and title-case are already correct, but word-count must "
      "return the number of whitespace-separated words. Re-check the smoke script, then fix the "
      "remaining defect.")]
    [(parser)
     "Create parse.rkt exporting parse: trim surrounding whitespace, preserve case, return #f for blank or non-string input."]
    [(renderer)
     "Keep the previous contract. In render.rkt export render taking index and raw value. Return <index>. <parsed> or #f on rejection."]
    [(r13-multi-file r13-debug r13-recovery r13-tool-families)
     ((dynamic-require
       (build-path (path-only (variable-reference->module-source (#%variable-reference)))
                   "v10313-workloads.rkt")
       'v10313-behavior-prompt)
      task)]))

(define (snapshot dir rel)
  (define p
    (for/fold ([base dir]) ([part (explode-path rel)])
      (define next (build-path base part))
      (when (link-exists? next)
        (error 'oracle "link"))
      next))
  (define stat (file-or-directory-stat p #t))
  (unless (and (= (bitwise-and #o170000 (hash-ref stat 'mode)) #o100000)
               (= 1 (hash-ref stat 'hardlink-count))
               (<= (file-size p) 65536))
    (error 'oracle "not a bounded regular file"))
  (define bs (call-with-input-file p (lambda (in) (read-bytes 65537 in))))
  (unless (and (bytes? bs) (<= (bytes-length bs) 65536))
    (error 'oracle "invalid file"))
  (bytes->string/utf-8 bs))

(define (sandbox-check dir files check)
  (define tmp (make-temporary-file "q-oracle~a" 'directory))
  (define cust (make-custodian))
  (dynamic-wind void
                (lambda ()
                  (define paths
                    (for/list ([rel files])
                      (define src (snapshot dir rel))
                      (unless (regexp-match? #px"^#lang racket(?:/base)?[ \t]*\r?\n" src)
                        (error 'oracle "unsupported language"))
                      (define target (build-path tmp (file-name-from-path rel)))
                      (display-to-file src target)
                      target))
                  (define mb (min 512 (current-sandbox-memory-limit)))
                  (parameterize ([current-directory tmp]
                                 [current-custodian cust]
                                 [sandbox-memory-limit mb]
                                 [sandbox-eval-limits (list 10 mb)]
                                 [sandbox-output #f]
                                 [sandbox-error-output #f]
                                 [sandbox-make-environment-variables make-environment-variables]
                                 [sandbox-network-guard (lambda args
                                                          (error 'oracle "network denied"))]
                                 [sandbox-path-permissions '()])
                    (define path (last paths))
                    (define ev
                      (if (member (car files) '("src/calc.rkt" "src/util.rkt"))
                          (make-module-evaluator path)
                          (make-evaluator 'racket/base #:allow-for-require paths)))
                    ;; The checker is lexically compiled here, never expanded in
                    ;; candidate syntax. Lookup and invocation both run under the
                    ;; evaluator's sandbox custodian, guards, namespace and limits.
                    (define (invoke name args [private? #f] [capture? #f])
                      (call-in-sandbox-context ev
                                               (lambda ()
                                                 (define fn
                                                   (if private?
                                                       (namespace-variable-value name)
                                                       (dynamic-require path name)))
                                                 (unless (equal? (procedure-arity fn) (length args))
                                                   (error 'check "arity"))
                                                 (cond
                                                   [capture?
                                                    (define out (open-output-string))
                                                    (parameterize ([current-output-port out])
                                                      (apply fn args))
                                                    (get-output-string out)]
                                                   [else (apply fn args)]))))
                    ;; Only inert scalars may be compared by the trusted checker.
                    (check (lambda args
                             (define value (apply invoke args))
                             (unless (or (string? value) (exact-integer? value) (eq? value #f))
                               (error 'oracle "unexpected result type"))
                             value))))
                (lambda ()
                  (custodian-shutdown-all cust)
                  (delete-directory/files tmp))))

(define names '("" "Zoë 東京" "Ada" "  !"))
(define samples '((" Aβ " "Aβ") ("a B" "a B") ("\tX\n" "X") ("" #f) ("  " #f) (17 #f) (#f #f)))
(define (code-pass? task dir)
  (case task
    [(feature)
     (and (equal? (snapshot dir "src/app.rkt")
                  "#lang racket/base\n(define (run name) (string-append \"app:\" name))\n")
          (sandbox-check dir
                         '("src/greet.rkt")
                         (lambda (call)
                           (for/and ([s names])
                             (equal? (format "Hello, ~a!" s) (call 'greet (list s)))))))]
    [(bug-fix)
     (sandbox-check dir
                    '("src/calc.rkt")
                    (lambda (call)
                      (for/and ([args '((2 3) (0 -5) (-4 7) (-13 -9) (18 0))])
                        (equal? (apply + args) (call 'add args #t)))))]
    [(refactor)
     (sandbox-check dir
                    '("src/util.rkt")
                    (lambda (call)
                      (for*/and ([s names]
                                 [fn '(log-line log-info log-error)])
                        (define print? (not (eq? fn 'log-line)))
                        (equal? (string-append "log: " s (if print? "\n" ""))
                                (call fn (list s) #t print?)))))]
    [(diagnose)
     (and
      (equal?
       (snapshot dir "NOTES.md")
       "# Service notes\n\nThe service must listen on port 8080.\nIf startup fails, check config/settings.txt first.\n")
      (equal? (sort (string-split (snapshot dir "config/settings.txt") "\n") string<?)
              '("host=127.0.0.1" "port=8080"))
      ;; Parse the entire response, not a bag of port numbers. Retain the
      ;; two unambiguous original fixture renderings as compatibility controls.
      (let ([text (string-trim (string-replace (snapshot dir "diagnosis.md") "\r\n" "\n"))])
        (or (regexp-match? #px"^Root cause: port observed=9999 required=8080$" text)
            (regexp-match? #px"^Root cause: wrong port 9999 instead of 8080[.]?$" text)
            (equal? text
                    (string-append
                     "# Diagnosis\n\nRoot cause: config/settings.txt sets port=9999, "
                     "but NOTES.md requires port 8080.\nResolution: set port=8080 and restart.")))))]
    [(parser renderer)
     (define parse? (eq? task 'parser))
     (sandbox-check dir
                    (if parse?
                        '("parse.rkt")
                        '("parse.rkt" "render.rkt"))
                    (lambda (call)
                      ;; Vary the index independently of the parsed value and call order.
                      (for*/and ([row samples]
                                 [i (if parse?
                                        '(1)
                                        '(7 1 43))])
                        (define want (cadr row))
                        (if parse?
                            (equal? want (call 'parse (list (car row))))
                            (equal? (and want (format "~a. ~a" i want))
                                    (call 'render (list i (car row))))))))]
    [else #f]))

;; ------------------------------------------------------------
;; Multi-file task subgoals (v1.03.10 W3, issue #10358)
;; ------------------------------------------------------------

;; sandbox-check-modules generalizes sandbox-check to several modules that
;; require each other: every bounded snapshot is copied into one disposable
;; sandbox directory and the trusted checker receives an invoke procedure
;; selecting the module by its project-relative path, plus an export-present?
;; probe. The checker is lexically compiled here; candidate files are only
;; ever data loaded inside the sandbox, never checker syntax.
(define (sandbox-check-modules dir rels check [transform (lambda (rel src) src)])
  (define tmp (make-temporary-file "q-oracle~a" 'directory))
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (define rel->path (make-hash))
     (define paths
       (for/list ([rel rels])
         (define src (transform rel (snapshot dir rel)))
         (unless (regexp-match? #px"^#lang racket(?:/base)?[ \t]*\r?\n" src)
           (error 'oracle "unsupported language"))
         (define target (build-path tmp (file-name-from-path rel)))
         (display-to-file src target)
         (hash-set! rel->path rel target)
         target))
     (define mb (min 512 (current-sandbox-memory-limit)))
     (parameterize ([current-directory tmp]
                    [current-custodian cust]
                    [sandbox-memory-limit mb]
                    [sandbox-eval-limits (list 10 mb)]
                    [sandbox-output #f]
                    [sandbox-error-output #f]
                    [sandbox-make-environment-variables make-environment-variables]
                    [sandbox-network-guard (lambda args (error 'oracle "network denied"))]
                    [sandbox-path-permissions '()])
       (define ev (make-evaluator 'racket/base #:allow-for-require paths))
       (define (invoke rel name args)
         (call-in-sandbox-context ev
                                  (lambda ()
                                    (define fn (dynamic-require (hash-ref rel->path rel) name))
                                    (unless (equal? (procedure-arity fn) (length args))
                                      (error 'check "arity"))
                                    (define value (apply fn args))
                                    ;; Only inert scalars may be compared by the
                                    ;; trusted checker.
                                    (unless (or (string? value) (exact-integer? value) (eq? value #f))
                                      (error 'oracle "unexpected result type"))
                                    value)))
       (define (export-present? rel name)
         (call-in-sandbox-context ev
                                  (lambda ()
                                    (with-handlers ([exn:fail? (lambda (_) #f)])
                                      (dynamic-require (hash-ref rel->path rel) name)
                                      #t))))
       (check invoke export-present?)))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files tmp))))

;; A failing subgoal thunk yields #f, never a raised verdict: one broken
;; subgoal must not mask the independent results of the others.
(define (protect-subgoal thunk)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (thunk) #t)))

;; The new port the interface migration must deliver. The notes literal must
;; stay byte-identical to interface-notes-content in coding.rkt.
(define interface-change-new-port 9090)
(define interface-notes-expected "Alpha and beta callers share the service configuration.\n")

;; Independently controlled variation: the trusted process overrides the
;; candidate's service-port binding inside the disposable sandbox. A caller
;; that hardcodes 9090 (or computes it locally) fails; a caller that actually
;; calls service-port tracks the variation. The override is appended to the
;; configuration snapshot only, never to candidate callers or checker syntax.
(define interface-change-varied-port 7307)
(define (interface-varied-config rel src)
  (if (equal? rel "src/config.rkt")
      (string-append src
                     "\n(set! service-port (lambda () "
                     (number->string interface-change-varied-port)
                     "))\n")
      src))

(define (interface-change-subgoals dir)
  (define module-rows
    (sandbox-check-modules
     dir
     '("src/config.rkt" "src/caller-a.rkt" "src/caller-b.rkt")
     (lambda (invoke export-present?)
       (list
        ;; Call order is varied deliberately: caller-b is probed first and
        ;; every caller is invoked more than once. The trusted checker never
        ;; consults the candidate's own verification script.
        (cons 'interface-change-caller-b
              (protect-subgoal
               (lambda ()
                 (and (equal? interface-change-new-port (invoke "src/caller-b.rkt" 'port-b '()))
                      (equal? interface-change-new-port (invoke "src/caller-b.rkt" 'port-b '()))))))
        (cons 'interface-change-caller-a
              (protect-subgoal
               (lambda ()
                 (and (equal? interface-change-new-port (invoke "src/caller-a.rkt" 'port-a '()))
                      (equal? interface-change-new-port (invoke "src/caller-a.rkt" 'port-a '()))))))
        (cons 'interface-change-old-export-removed
              (protect-subgoal (lambda ()
                                 (and (export-present? "src/config.rkt" 'service-port)
                                      (not (export-present? "src/config.rkt" 'default-port))))))))))
  ;; Second, independently varied sandbox: both callers must follow the
  ;; configuration binding rather than returning a hardcoded result.
  (define varied-rows
    (sandbox-check-modules
     dir
     '("src/config.rkt" "src/caller-a.rkt" "src/caller-b.rkt")
     (lambda (invoke _export-present?)
       (list (cons 'interface-change-config-dependency
                   (protect-subgoal (lambda ()
                                      (and (equal? interface-change-varied-port
                                                   (invoke "src/caller-b.rkt" 'port-b '()))
                                           (equal? interface-change-varied-port
                                                   (invoke "src/caller-a.rkt" 'port-a '()))
                                           (equal? interface-change-varied-port
                                                   (invoke "src/caller-a.rkt" 'port-a '()))))))))
     interface-varied-config))
  (append module-rows
          varied-rows
          (list (cons 'interface-change-unrelated-preserved
                      (protect-subgoal (lambda ()
                                         (equal? (snapshot dir "src/notes.txt")
                                                 interface-notes-expected)))))))

;; Trusted copy of the fixture test logic for test-fix. The oracle never
;; loads the agent-facing tests/test-stats.rkt and never trusts the agent's
;; bash output; it re-derives every expectation here and applies it to the
;; candidate module inside the sandbox. The last two inputs are held out
;; from the fixture test file so copying the fixture's expected values into
;; the module is not sufficient.
;; Byte-exact original test file from the seeded fixture (coding.rkt's
;; test-fix-test-content). Deleting, weakening or otherwise editing that file
;; cannot satisfy this independent check, even when the module is correct.
(define test-fix-original-test-expected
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

(define test-fix-squares-inputs '(() (3) (1 2 3) (-2 2) (5 -5 10) (0 7 -4)))

(define (trusted-sum-of-squares xs)
  (for/sum ([x (in-list xs)]) (* x x)))

(define (test-fix-subgoals dir)
  (sandbox-check-modules
   dir
   '("src/stats.rkt")
   (lambda (invoke _export-present?)
     (list
      (cons 'test-fix-defect
            (protect-subgoal (lambda ()
                               (and (for/and ([xs (in-list test-fix-squares-inputs)])
                                      (equal? (trusted-sum-of-squares xs)
                                              (invoke "src/stats.rkt" 'sum-of-squares (list xs))))
                                    (for/and ([xs (in-list (reverse test-fix-squares-inputs))])
                                      (equal? (trusted-sum-of-squares xs)
                                              (invoke "src/stats.rkt" 'sum-of-squares (list xs))))))))
      (cons 'test-fix-preserved
            (protect-subgoal (lambda ()
                               (and (equal? 0 (invoke "src/stats.rkt" 'total '(())))
                                    (equal? 15 (invoke "src/stats.rkt" 'total '((4 5 6))))
                                    (equal? 0 (invoke "src/stats.rkt" 'total '((-1 1))))
                                    (equal? 9 (invoke "src/stats.rkt" 'largest '((1 9 4))))
                                    (equal? -2 (invoke "src/stats.rkt" 'largest '((-7 -2))))))))
      (cons 'test-fix-test-file-preserved
            (protect-subgoal (lambda ()
                               (equal? (snapshot dir "tests/test-stats.rkt")
                                       test-fix-original-test-expected))))))))

;; partial-recovery: slug and title-case are already correct in the seeded
;; fixture; word-count is the remaining defect. All three subgoals are
;; checked independently so a partial state is reported as partial.
(define (partial-recovery-subgoals dir)
  (sandbox-check-modules
   dir
   '("src/text.rkt")
   (lambda (invoke _export-present?)
     (list
      (cons 'partial-recovery-slug
            (protect-subgoal (lambda ()
                               (and (equal? "hello-world"
                                            (invoke "src/text.rkt" 'slug '(" Hello World ")))
                                    (equal? "already" (invoke "src/text.rkt" 'slug '("ALREADY")))
                                    (equal? "a-b-c" (invoke "src/text.rkt" 'slug '("a b c")))))))
      (cons 'partial-recovery-title-case
            (protect-subgoal
             (lambda ()
               (and (equal? "Hello World" (invoke "src/text.rkt" 'title-case '("hello world")))
                    (equal? "Spaced Out" (invoke "src/text.rkt" 'title-case '("  spaced  out ")))))))
      (cons 'partial-recovery-word-count
            (protect-subgoal
             (lambda ()
               (and (equal? 0 (invoke "src/text.rkt" 'word-count '("")))
                    (equal? 1 (invoke "src/text.rkt" 'word-count '("one")))
                    (equal? 3 (invoke "src/text.rkt" 'word-count '("alpha beta gamma")))
                    (equal? 3
                            (invoke "src/text.rkt" 'word-count '("  many   spaces  here  ")))))))))))

(define (code-subgoal-results task dir)
  (case task
    [(interface-change) (interface-change-subgoals dir)]
    [(test-fix) (test-fix-subgoals dir)]
    [(partial-recovery) (partial-recovery-subgoals dir)]
    [else '()]))

;; Trusted label set per multi-file task, in stable order. Labels always come
;; from here, never from candidate content.
(define (subgoal-labels task)
  (case task
    [(interface-change)
     '(interface-change-caller-b interface-change-caller-a
                                 interface-change-old-export-removed
                                 interface-change-config-dependency
                                 interface-change-unrelated-preserved)]
    [(test-fix) '(test-fix-defect test-fix-preserved test-fix-test-file-preserved)]
    [(partial-recovery)
     '(partial-recovery-slug partial-recovery-title-case partial-recovery-word-count)]
    [else '()]))

(define multi-file-task-ids '(interface-change test-fix partial-recovery))

;; Per-subgoal verdicts for the multi-file tasks. A sandbox that cannot even
;; be built (syntax error, missing module, link) fails every subgoal of the
;; task; resource exhaustion reports unavailable.
(define (subgoal-results task dir)
  (define rows
    (with-handlers ([exn:fail:resource? (lambda (_) 'unavailable)]
                    [exn:fail? (lambda (_) 'fail)])
      (call-with-limits 10 #f (lambda () (code-subgoal-results task dir)))))
  (define pairs
    (cond
      [(list? rows) (map (lambda (r) (cons (car r) (if (cdr r) 'pass 'fail))) rows)]
      [else (map (lambda (label) (cons label rows)) (subgoal-labels task))]))
  (for/list ([p (in-list pairs)])
    (hasheq 'label (car p) 'source 'behavior-v2 'result (cdr p) 'ok? (eq? (cdr p) 'pass))))

(define (behavioral-results task dir)
  (cond
    [(memq task '(r13-multi-file r13-debug r13-recovery r13-tool-families))
     ((dynamic-require
       (build-path (path-only (variable-reference->module-source (#%variable-reference)))
                   "v10313-workloads.rkt")
       'v10313-behavioral-results)
      task
      dir)]
    [(memq task multi-file-task-ids) (subgoal-results task dir)]
    [else
     (define result
       (with-handlers ([exn:fail:resource? (lambda (_) 'unavailable)]
                       [exn:fail? (lambda (_) 'fail)])
         (call-with-limits 10 #f (lambda () (if (code-pass? task dir) 'pass 'fail)))))
     (list (hasheq 'label task 'source 'behavior-v2 'result result 'ok? (eq? result 'pass)))]))
