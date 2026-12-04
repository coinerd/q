#lang racket

;; @speed fast  ;; @suite arch
;; @boundary unit
;; @mutates temp

;; ARC-F02-F03-R2 gate fixtures (#10126-#10129).
;;
;; These tests drive the real scripts/arch-report.rkt gate against a temporary
;; Q_DIR, so a private-reader regression or a non-recursive scan cannot pass
;; by only fixing a test helper.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/path
         racket/string
         racket/system
         json
         "helpers/arch-utils.rkt")

(define script (build-path q-dir "scripts" "arch-report.rkt"))

(define (write-source! root rel body)
  (define p (build-path root rel))
  (make-directory* (path-only p))
  (display-to-file (string-append "#lang racket/base\n" body "\n") p #:exists 'replace)
  p)

(define (arch-report-json root)
  (define tmp (make-temporary-file "arch-report-r2-~a.json"))
  (define command
    (format "Q_DIR=~a racket ~a --json > ~a"
            (path->string (simplify-path root))
            (path->string script)
            (path->string tmp)))
  (unless (system command)
    (error 'arch-report-json "gate failed for ~a" root))
  (define result (call-with-input-file tmp read-json))
  (delete-file tmp)
  result)

(define (violations report)
  (hash-ref report 'agent-llm-violation-details))

(define (violation-paths report)
  (sort (map first (violations report)) string<?))

(define reconciliation-suite
  (test-suite "arch-reconciliation-r2"

    (test-case "arch-report uses one shared reader for only-in, prefix-in and require/typed"
      (define root
        (build-path q-dir "tmp" (format "arch-r2-reader-~a" (current-inexact-milliseconds))))
      (dynamic-wind
       void
       (lambda ()
         (write-source! root "llm/contract.rkt" "(provide x)\n(define x 1)")
         (write-source! root "llm/concrete.rkt" "(provide y)\n(define y 2)")
         (write-source! root
                        "agent/nested/only.rkt"
                        "(require (only-in \"../../llm/concrete.rkt\" y))")
         (write-source! root "agent/prefixed.rkt" "(require (prefix-in p \"../llm/concrete.rkt\"))")
         (write-source! root "agent/typed.rkt" "(require/typed \"../llm/concrete.rkt\" [z integer?])")
         (check-equal? (violation-paths (arch-report-json root))
                       '("agent/nested/only.rkt" "agent/prefixed.rkt" "agent/typed.rkt")))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files root)))))

    (test-case "agent-to-LLM gate allows stable contracts and narrow only-in helper only"
      (define root
        (build-path q-dir "tmp" (format "arch-r2-policy-~a" (current-inexact-milliseconds))))
      (dynamic-wind
       void
       (lambda ()
         (for ([rel (in-list '("llm/model.rkt" "llm/provider.rkt"
                                               "llm/provider-errors.rkt"
                                               "llm/token-budget.rkt"
                                               "llm/stream.rkt"
                                               "llm/openai-compatible.rkt"))])
           (write-source! root rel "(provide x)\n(define x 1)"))
         (write-source! root
                        "agent/allowed.rkt"
                        "(require \"../llm/model.rkt\" (only-in \"../llm/token-budget.rkt\" x))")
         (write-source! root
                        "agent/narrow.rkt"
                        "(require (only-in \"../llm/stream.rkt\" accumulate-tool-call-deltas))")
         (write-source! root "agent/broad-stream.rkt" "(require \"../llm/stream.rkt\")")
         (write-source! root
                        "agent/concrete.rkt"
                        "(require (only-in \"../llm/openai-compatible.rkt\" x))")
         (check-equal? (violation-paths (arch-report-json root))
                       '("agent/broad-stream.rkt" "agent/concrete.rkt")))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files root)))))

    (test-case "real agent imports satisfy the owner-approved narrow contract rule"
      (define report (arch-report-json q-dir))
      (check-equal? (violations report) '())
      (check-equal? (hash-ref report 'agent-llm-violations) 0))

    (test-case "every target of a compound require is enforced in either order"
      (define root
        (build-path q-dir "tmp" (format "arch-r2-compound-~a" (current-inexact-milliseconds))))
      (dynamic-wind
       void
       (lambda ()
         (for ([rel (in-list '("llm/model.rkt" "llm/stream.rkt"
                                               "llm/openai-compatible.rkt"
                                               "llm/gemini.rkt"))])
           (write-source! root rel "(provide x a)\n(define x 1)\n(define a 1)"))
         (write-source!
          root
          "agent/permitted-first.rkt"
          "(require (for-syntax \"../llm/model.rkt\" \"../llm/openai-compatible.rkt\"))")
         (write-source!
          root
          "agent/forbidden-first.rkt"
          "(require (for-syntax \"../llm/openai-compatible.rkt\" \"../llm/model.rkt\"))")
         (write-source!
          root
          "agent/multi-wrapper.rkt"
          (string-append
           "(require (for-syntax (only-in \"../llm/stream.rkt\" accumulate-tool-call-deltas))\n"
           "         (only-in \"../llm/gemini.rkt\" x))"))
         (write-source! root
                        "agent/narrow-control.rkt"
                        "(require (only-in \"../llm/stream.rkt\" accumulate-tool-call-deltas))")
         (define report (arch-report-json root))
         (define concrete
           (sort (for/list ([v (in-list (violations report))]
                            #:when (equal? (third v) "forbidden-concrete-implementation"))
                   (list (first v) (second v)))
                 (lambda (a b) (string<? (car a) (car b)))))
         (check-equal? concrete
                       '(("agent/forbidden-first.rkt" "llm/openai-compatible.rkt")
                         ("agent/multi-wrapper.rkt" "llm/gemini.rkt")
                         ("agent/permitted-first.rkt" "llm/openai-compatible.rkt")))
         (check-false (member "agent/narrow-control.rkt" (violation-paths report))
                      "narrow stable helper stays allowed"))
       (lambda ()
         (with-handlers ([exn:fail? void])
           (delete-directory/files root)))))

    (test-case "block threshold check is independent of top-ten ranking"
      (define policy
        (call-with-input-file (build-path q-dir "docs" "architecture" "dependency-policy.rktd") read))
      (define hotspot (cdr (assoc 'hotspot-budget policy)))
      (define threshold (cdr (assoc 'block-threshold hotspot)))
      (define notes (map car (cdr (assoc 'risk-notes hotspot))))
      (define fitness-source (file->string (build-path q-dir "tests" "test-arch-fitness.rkt")))
      (check-equal? threshold 20000)
      (check-true (or (string-contains? fitness-source "> (cdr entry) block-threshold")
                      (string-contains? fitness-source
                                        "(> (compute-hotspot-score f) block-threshold)"))
                  "blocking predicate must test the declared threshold")
      (check-false (string-contains? fitness-source "(in-list top-10)")
                   "top-ten ranking must not select blocking candidates")
      (check-true (string-contains? fitness-source "live over-threshold fixture fails the gate")
                  "declared threshold must also have a live acceptance fixture")
      (for ([entry (in-list notes)])
        (check-true (file-exists? (build-path q-dir entry))
                    (format "risk note target missing: ~a" entry))))))

(run-tests reconciliation-suite)
