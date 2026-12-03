#lang racket/base

;; @speed fast  ;; @suite arch
;; @boundary unit
;; @mutates temp

;; tests/test-arch-gate-characterization.rkt — #10109 gate-scope characterization.
;;
;; These tests pin what the live architecture checks actually do. They do not
;; assert that every predicate is desirable; see docs/architecture/gate-scope.md.

(require rackunit
         racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         json
         "helpers/arch-utils.rkt"
         "../scripts/architecture-baseline-helpers.rkt")

(define-runtime-path arch-report-script "../scripts/arch-report.rkt")
(define-runtime-path fitness-source "../tests/test-arch-fitness.rkt")
(define-runtime-path boundary-source "../tests/test-arch-boundaries.rkt")

(define (write-source! dir name content)
  (define path (build-path dir name))
  (make-directory* (path-only path))
  (display-to-file content path #:exists 'replace)
  path)

(define (run-arch-report root)
  (define racket (find-executable-path "racket"))
  (check-not-false racket)
  (define out (open-output-string))
  (define err (open-output-string))
  (define env (current-environment-variables))
  (environment-variables-set! env #"Q_DIR" (string->bytes/utf-8 (path->string root)))
  (define ok?
    (parameterize ([current-environment-variables env]
                   [current-output-port out]
                   [current-error-port err])
      (system* racket (path->string arch-report-script) "--json")))
  (check-true ok? (get-output-string err))
  (define datum (read-json (open-input-string (get-output-string out))))
  (check-true (hash? datum))
  datum)

(test-case "arch-report scans nested nodes but its boundary predicate stays inert"
  (define root (make-temporary-file "arch-report-probe-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (define direct
       (write-source! root "llm/direct.rkt" "#lang racket/base\n(require \"../tools/x.rkt\")\n"))
     (write-source! root
                    "llm/prefixed.rkt"
                    "#lang racket/base\n(require (prefix-in p: \"../tools/x.rkt\"))\n")
     (write-source! root
                    "llm/nested-only-in.rkt"
                    (string-append "#lang racket/base\n"
                                   "(require (only-in (prefix-in q \"../tools/x.rkt\") x))\n"))
     (write-source! root "llm/collection.rkt" "#lang racket/base\n(require racket/string)\n")
     (define nested
       (write-source! root
                      "llm/sub/nested.rkt"
                      "#lang racket/base\n(require \"../../tools/x.rkt\")\n"))
     ;; An unreadable module must not make the private parser fail loudly.
     (write-source! root "llm/broken.rkt" "#lang racket/base\n(require\n")
     (write-source! root "tools/x.rkt" "#lang racket/base\n(provide x)\n")

     (define report (run-arch-report root))
     ;; Recursive walk: nested source nodes are counted and checked for
     ;; STABILITY annotations even when the layer predicate sees no edge.
     (check-not-false (member "llm/sub/nested.rkt" (hash-ref report 'unannotated-details)))
     (check-equal? (hash-ref report 'boundary-violations)
                   0
                   "relative require paths simplify to absolute paths, so layer-of never matches")
     (check-equal? (hash-ref report 'violation-details) '())

     ;; The shared ARC-F02 parser does see the prefixed edge; arch-report's
     ;; private parser does not. This is a latent divergence while the
     ;; boundary predicate is inert, not a new red gate.
     (check-true (imports-from? (extract-requires direct) '("../tools/")))
     (check-true (imports-from? (extract-requires nested) '("../../tools/")))
     (define prefixed-paths
       (append* (map require-spec->paths (extract-requires (build-path root "llm" "prefixed.rkt")))))
     (check-not-false (member "../tools/x.rkt" prefixed-paths)))
   (lambda () (delete-directory/files root))))

(test-case "flat scans miss nested TUI, extension and LLM modules"
  (for ([dir (in-list '("tui" "extensions" "llm"))])
    (define flat (map (lambda (p) (path->string (find-relative-path q-dir p))) (rkt-files-in dir)))
    (define recursive
      (map (lambda (p) (path->string (find-relative-path q-dir p))) (rkt-files-in-recursive dir)))
    (define nested (remove* flat recursive))
    (check-true (pair? nested)
                (format "~a must have nested .rkt nodes outside the flat gate scan" dir)))
  ;; The boundary/fitness gates call the flat helper for these three layers.
  (for ([snippet (in-list '("(rkt-files-in \"tui\")" "(rkt-files-in \"extensions\")"
                                                     "(rkt-files-in \"llm\")"))])
    (check-true (or (string-contains? (file->string fitness-source) snippet)
                    (string-contains? (file->string boundary-source) snippet))
                (format "gate source must contain ~a" snippet))))

(test-case "baseline fan-in counts distinct inbound modules, not textual requires"
  (define a-source
    (string-append "#lang racket/base\n" "(require \"b.rkt\")\n" "(require \"b.rkt\")\n"))
  (define b-source "#lang racket/base\n(provide b)\n")
  (define c-source "#lang racket/base\n(require \"b.rkt\")\n")
  (define snapshot
    (build-architecture-snapshot
     "probe"
     (list (cons "a.rkt" a-source) (cons "b.rkt" b-source) (cons "c.rkt" c-source))
     '()
     #:last 1))
  (define modules (car (cdr (assoc 'modules snapshot))))
  (define (entry path)
    (findf (lambda (m) (string=? (cadr (assoc 'path m)) path)) modules))
  ;; Two distinct inbound modules (a and c), although three (require ...) lines.
  (check-equal? (cadr (assoc 'dependency-fan-in (entry "b.rkt"))) 2)
  ;; Outgoing edges are deduplicated as well.
  (check-equal? (cadr (assoc 'dependency-fan-out (entry "a.rkt"))) 1)
  (check-equal? (length (regexp-match* #px"\\(require\\b" (string-append a-source c-source))) 3))

(define (complexity-score path)
  ;; Mirrors tests/test-arch-fitness.rkt's private hotspot heuristic.
  (define content (file->string path))
  (define lines (length (string-split content "\n")))
  (define hits
    (for/sum
     ((pattern (in-list '("[(]define" "[(]lambda" "[(]let" "[(]match" "[(]cond" "[(]struct"))))
     (length (regexp-match* (pregexp pattern) content))))
  (* lines hits))

(test-case "hotspot block check is top-ten membership, not a score predicate"
  (define policy
    (call-with-input-file (build-path q-dir "docs" "architecture" "dependency-policy.rktd") read))
  (define hotspot (cdr (assoc 'hotspot-budget policy)))
  (define block-threshold (cdr (assoc 'block-threshold hotspot)))
  (define risk-notes (map car (cdr (assoc 'risk-notes hotspot))))
  (define scored
    (sort
     (for*/list ([dir (in-list '("runtime" "agent" "llm" "tools" "tui" "interfaces" "extensions"))]
                 [file (in-list (rkt-files-in dir))])
       (cons (path->string (find-relative-path q-dir file)) (complexity-score file)))
     >
     #:key cdr))
  (define top-ten (take scored (min 10 (length scored))))
  (define above-threshold-without-note
    (for/list ([entry (in-list scored)]
               #:when (and (> (cdr entry) block-threshold) (not (member (car entry) risk-notes))))
      entry))
  (check-equal? block-threshold 20000)
  ;; The hard gate only rejects unnoted entries in the first ten rows: files
  ;; above the documented threshold can remain unnoted outside that window.
  (check-true (pair? above-threshold-without-note))
  (check-equal? (filter (lambda (entry) (not (member (car entry) risk-notes))) top-ten) '()))

(test-case "agent imports LLM contracts while the policy declares a zero-exception boundary"
  (define imports
    (sort (remove-duplicates (for*/list ([file (in-list (rkt-files-in-recursive "agent"))]
                                         [spec (in-list (extract-requires file))]
                                         [path (in-list (require-spec->paths spec))]
                                         #:when (or (string-prefix? path "../llm/")
                                                    (string-prefix? path "llm/")))
                               path))
          string<?))
  (define policy
    (call-with-input-file (build-path q-dir "docs" "architecture" "dependency-policy.rktd") read))
  (define agent-layer (cdr (assoc 'agent (cdr (assoc 'layers policy)))))
  (check-true (pair? imports))
  (check-not-false (member "../llm/model.rkt" imports))
  (check-not-false (member "../llm/provider.rkt" imports))
  (check-equal? (cdr (assoc 'forbidden-from agent-layer)) '(llm))
  (check-equal? (cdr (assoc 'max-exceptions agent-layer)) 2)
  (check-equal? (cdr (assoc 'agent (cdr (assoc 'known-exceptions policy)))) '()))

(test-case "ARC-F01 residual breadth is flat scanning, not the fixed quote defect"
  (for ([dir (in-list '("runtime" "agent" "tools"))])
    (check-true (> (length (rkt-files-in-recursive dir)) (length (rkt-files-in dir)))
                (format "~a has nested nodes outside the cycle gate's flat scan" dir)))
  ;; The quoted-path capture fix remains in place; this test does not reopen it.
  (check-true (string-contains? (file->string fitness-source) "#:match-select cadr"))
  ;; build-require-graph still enumerates only the flat helper.
  (check-true (string-contains? (file->string fitness-source) "(build-require-graph root-dir)"))
  (check-true (string-contains? (file->string fitness-source) "(rkt-files-in root-dir)")))
