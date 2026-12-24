;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; v1.03.11 W16: failing-first evidence-integrity qualification.
;; Every acceptance predicate must have an individually identifiable, bounded,
;; redacted diagnostic. Legitimate observations are not generic failures.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/path
         "../benchmarks/eval/evidence-diagnostics.rkt"
         "../util/tool-outcomes.rkt"
         "../benchmarks/eval/controlled-campaign.rkt"
         (only-in "../benchmarks/eval/v10311-driver.rkt" make-v10311-cfg)
         (only-in "../benchmarks/eval/real-provider.rkt" controlled-config-tool-set))

(define clean-economy
  (hasheq 'complete
          #t
          'retry-classes
          '()
          'checks
          '()
          'independent-checks
          3
          'observer-attempts
          4
          'observer-commits
          4
          'observer-saturated?
          #f
          'check-limit-exceeded?
          #f
          'retry-limit-exceeded?
          #f
          'oracle-unavailable?
          #f))

(define (diag-code economy #:rows [rows (list 1 2 3)] #:bytes [bytes 1000] #:outcomes [outcomes '()])
  (define d
    (classify-evidence-diagnostic #:expected-rows 3
                                  #:rows rows
                                  #:economy economy
                                  #:result-bytes bytes
                                  #:tool-outcomes outcomes))
  (and d (hash-ref d 'code)))

(define here (path->directory-path (simple-form-path (current-directory))))
(define repo
  (if (directory-exists? (build-path here "benchmarks"))
      here
      (simplify-path (build-path here ".."))))

(define evidence-integrity-tests
  (test-suite "v1.03.11 W16 evidence integrity"

    (test-case "clean evidence has no diagnostic"
      (check-false (diag-code clean-economy)))

    (test-case "row-count mismatch is a typed defect"
      (check-eq? (diag-code clean-economy #:rows (list 1 2)) 'evidence-row-count))

    (test-case "retry classes are individually classified"
      (check-eq? (diag-code (hash-set clean-economy 'retry-classes (list "network")))
                 'evidence-retry-class))

    (test-case "oversized evidence is classified by size"
      (check-eq? (diag-code clean-economy #:bytes 131073) 'evidence-size))

    (test-case "observer saturation is a bounded observation"
      (check-eq?
       (diag-code
        (hash-set* clean-economy 'observer-saturated? #t 'observer-attempts 65 'observer-commits 65))
       'observer-saturation))

    (test-case "start/commit mismatch with denial is a permission observation"
      (check-eq?
       (diag-code (hash-set* clean-economy 'observer-attempts 5 'observer-commits 4 'complete #f)
                  #:outcomes '(attempted attempted committed denied-safe-mode))
       'permission-refusal))

    (test-case "start/commit mismatch without a refusal is a defect"
      (check-eq?
       (diag-code (hash-set* clean-economy 'observer-attempts 5 'observer-commits 4 'complete #f)
                  #:outcomes '(attempted attempted committed))
       'observer-start-commit-mismatch))

    (test-case "verification check limit is an observation"
      (check-eq?
       (diag-code (hash-set* clean-economy 'check-limit-exceeded? #t 'independent-checks 33))
       'verification-check-limit))

    (test-case "observation retry limit is an observation"
      (check-eq? (diag-code (hash-set* clean-economy 'retry-limit-exceeded? #t 'retry-classes '()))
                 'observation-retry-limit))

    (test-case "unavailable oracle results stay visible as a distinct outcome"
      (define d
        (classify-evidence-diagnostic #:expected-rows 3
                                      #:rows (list 1 2 3)
                                      #:economy
                                      (hash-set* clean-economy
                                                 'oracle-unavailable?
                                                 #t
                                                 'complete
                                                 #f
                                                 'checks
                                                 (list (hasheq 'label "a" 'result "unavailable")
                                                       (hasheq 'label "b" 'result "pass")))
                                      #:result-bytes 1000))
      (check-eq? (hash-ref d 'code) 'oracle-unavailable)
      (check-equal? (hash-ref (hash-ref d 'detail) 'unavailable-checks) 1))

    (test-case "gate non-exercise is a distinct outcome"
      (check-eq?
       (diag-code (hash-set* clean-economy 'independent-checks 0 'gate-exercised? #f 'complete #f))
       'gate-non-exercise))

    (test-case "invalid arguments and observer failures are identifiable"
      (check-eq? (diag-code (hash-set* clean-economy 'complete #f)
                            #:outcomes '(attempted rejected-invalid-arguments))
                 'invalid-arguments)
      (check-eq? (diag-code (hash-set* clean-economy 'complete #f)
                            #:outcomes '(attempted committed observer-failure))
                 'observer-failure))

    (test-case "operation stages distinguish attempted, committed, executed, completed"
      (define s
        (tool-outcome-summary '(attempted attempted
                                          committed
                                          executed
                                          completed
                                          denied-capability
                                          rejected-invalid-arguments
                                          observer-failure)))
      (check-equal? (hash-ref s 'attempted) 2)
      (check-equal? (hash-ref s 'committed) 1)
      (check-equal? (hash-ref s 'executed) 1)
      (check-equal? (hash-ref s 'completed) 1)
      (check-equal? (hash-ref s 'denied) 1)
      (check-equal? (hash-ref s 'rejected) 1)
      (check-equal? (hash-ref s 'observer-failures) 1)
      (check-equal? (hash-ref s 'non-committed) 1))

    (test-case "advisory observer cannot affect execution and is redacted"
      (define seen '())
      (parameterize ([current-tool-outcome-observer (lambda (class name)
                                                      (set! seen (cons (list class name) seen))
                                                      (error 'observer "must not break execution"))])
        (note-tool-outcome! 'attempted "bash")
        (note-tool-outcome! 'not-a-class "bash")
        (note-tool-outcome! 'denied-hook 42))
      (check-equal? (reverse seen) '((attempted "bash"))))

    (test-case "both arms receive the same completion instruction and tool set"
      ;; The only OFF/ON treatment is the trusted completion-verification
      ;; runtime. Tool availability and instructions are shared by construction.
      (define cfg (make-v10311-cfg 'deterministic-fixture))
      (check-equal? (controlled-config-tool-set cfg)
                    '("read" "edit" "write" "bash" "set-task-state")))))

(module+ main
  (exit (run-tests evidence-integrity-tests)))
