;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         json
         "../benchmarks/eval/campaign-accounting.rkt"
         "../benchmarks/eval/c1-restart.rkt")
(test-case "C1-only, matched interrupted restart with fresh subgoals and reconciled requests"
  (define d (make-temporary-file "q-c1~a" 'directory))
  (file-or-directory-permissions d #o700)
  (dynamic-wind
   void
   (lambda ()
     (initialize-campaign! d)
     (define result (run-c1-pair d))
     (define totals (hash-ref result 'totals))
     (check-equal? (hash-ref totals 'unresolved) 0)
     (check-equal? (hash-ref totals 'provider-quota) 8)
     (check-equal? (hash-ref totals 'input-tokens) 800)
     (check-equal? (hash-ref totals 'output-tokens) 160)
     (for ([row (hash-ref result 'records)]
           [active? '(#f #t)])
       (check-true (hash-ref row 'verified))
       (check-true (hash-ref row 'restored))
       (check-true (hash-ref row 'prior-artifact-retained))
       (check-equal? (hash-ref row 'post-restart-reads) 0)
       (check-equal? (hash-ref row 'post-restart-rewrites) 0)
       (check-equal? (hash-ref row 'stage-one-passed) #t)
       (check-true (hash-ref row 'history-contract))
       (check-equal? (hash-ref row 'checkpoint-arrived) active?)
       (define assemblies (hash-ref row 'assemblies))
       (check-equal? (length assemblies) 4)
       (check-equal? (positive? (hash-ref (third assemblies) 'checkpoint)) active?)
       (check-true (positive? (hash-ref (third assemblies) 'user)))
       (check-true (positive? (hash-ref (third assemblies) 'schemas)))
       (check-equal? (positive? (hash-ref row 'ledger-events)) active?)
       (check-equal? (hash-ref row 'c1-exercised) active?)
       (define economy (hash-ref row 'economy))
       (check-equal? (hash-ref economy 'independent-checks) 3)
       (check-equal? (hash-ref economy 'verified-subgoals) 2)
       (check-equal? (hash-ref economy 'product-changes) 2))
     (check-false (regexp-match? #rx"parse.rkt|render.rkt|#lang|trim surrounding|q-mission"
                                 (jsexpr->string result)))
     (check-exn exn:fail? (lambda () (run-c1-pair d))))
   (lambda () (delete-directory/files d))))
