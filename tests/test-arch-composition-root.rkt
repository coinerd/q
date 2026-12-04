#lang racket
;; @speed fast  ;; @suite arch
;; BOUNDARY: integration
;; tests/test-arch-composition-root.rkt — Composition root boundary tests (R-2)
;;
;; Verifies that composition root files (agent-session.rkt, session-lifecycle.rkt)
;; don't exceed reasonable cross-layer import budgets beyond documented exceptions.
;; Refs: #8850, R-2

(require rackunit
         rackunit/text-ui
         (only-in "helpers/arch-utils.rkt" extract-requires q-dir)
         "../scripts/arch-extract.rkt"
         racket/file
         racket/list
         racket/string)

;; ── Composition root files ────────────────────────────────────────

(define composition-roots '("runtime/agent-session.rkt" "runtime/session/session-lifecycle.rkt"))

;; ══════════════════════════════════════════════════════════════════
;; R-2: Cross-layer import budget
;; ══════════════════════════════════════════════════════════════════
;; Composition roots may import from other layers, but the total
;; number of cross-layer imports (outside runtime/ and util/)
;; should be bounded and tracked.

(define (extract-require-paths filepath)
  ;; ARC-F02-F03-R1 (#10127 follow-up): use the shared parser. The former
  ;; private flattener dropped local paths nested inside
  ;; (only-in (prefix-in q "...")) and treated collection symbols as edges.
  (append* (for/list ([spec (in-list (extract-requires filepath))])
             (require-spec->paths spec))))

(define (cross-layer-imports filepath)
  ;; Count requires outside runtime/ and util/
  ;; @boundary unit
  (define paths (extract-require-paths filepath))
  (for/sum
   ([p (in-list paths)])
   (cond
     [(regexp-match? #rx"^\\.\\./(agent|llm|browser|tools|extensions|tui|gui|skills)/" p) 1]
     [(regexp-match? #rx"^\\.\\./\\.\\./(agent|llm|browser|tools|extensions|tui|gui|skills)/" p) 1]
     [else 0])))

(define (cross-layer-import-details filepath)
  (define paths (extract-require-paths filepath))
  (filter
   (lambda (p)
     (or (regexp-match? #rx"^\\.\\./(agent|llm|browser|tools|extensions|tui|gui|skills)/" p)
         (regexp-match? #rx"^\\.\\./\\.\\./(agent|llm|browser|tools|extensions|tui|gui|skills)/" p)))
   (remove-duplicates paths)))

;; ── Tests ─────────────────────────────────────────────────────────

(define composition-root-tests
  (test-suite "Composition root cross-layer import budget (R-2)"

    (for ([root (in-list composition-roots)])
      (define full-path (build-path q-dir root))
      (define count (cross-layer-imports full-path))
      (define details (cross-layer-import-details full-path))

      (printf "~a: ~a cross-layer imports~n" root count)
      (for ([d (in-list details)])
        (printf "  - ~a~n" d))

      (test-case (format "~a cross-layer import budget" root)
        ;; Budget: ≤15 cross-layer imports per composition root
        ;; This is a tracking test, not a strict gate — it documents the current state.
        (check <=
               count
               15
               (format
                "~a has ~a cross-layer imports (budget: 15). Consider extracting to wiring module."
                root
                count))))))

(test-case "nested compound requires are counted; collection symbols are not"
  (define fixture (make-temporary-file "arch-composition-compound-~a.rkt"))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file
      (string-append "#lang racket/base\n(require racket/list)\n(require \"../util/ids.rkt\")\n"
                     (string-join (for/list ([i (in-range 16)])
                                    (format "(require (only-in (prefix-in q \"../agent/f~a.rkt\") a))"
                                            i))
                                  "\n")
                     "\n")
      fixture
      #:exists 'replace)
     (define details (cross-layer-import-details fixture))
     (check-equal? (length details) 16 "nested local requires must all be counted")
     (check-equal? (length (remove-duplicates details)) 16)
     (check-false (member "racket/list" details) "collection symbol is not a local layer edge")
     (check-equal? (cross-layer-imports fixture) 16)
     ;; A composition root with this import list would fail the live budget.
     (check-true (> (cross-layer-imports fixture) 15) "over-budget fixture must be discriminating"))
   (lambda ()
     (with-handlers ([exn:fail? void])
       (delete-file fixture)))))

(define all-tests
  (test-suite "Architecture composition root tests (R-2)"
    composition-root-tests))

(module+ main
  (run-tests all-tests 'verbose))

(module+ test
  (require rackunit/text-ui)
  (run-tests all-tests))
