;; @speed fast
;; @suite default
;; @boundary unit
;; @mutates none
#lang racket
(require rackunit
         json
         "../benchmarks/eval/economy.rkt")
(require "../agent/event-structs.rkt"
         "../agent/event-json.rkt")
(test-case "typed retry event survives serialization and the reason allowlist"
  (define evt
    (make-auto-retry-start-event #:attempt 1
                                 #:max-retries 2
                                 #:delay-ms 10
                                 #:error "CANARY"
                                 #:error-type 'timeout
                                 #:session-id "s"
                                 #:turn-id "t"))
  (define-values (_ report) (make-economy (current-directory)))
  (define r (report '() (list (hash-ref (typed-event->jsexpr evt) 'errorType))))
  (check-equal? (hash-ref r 'retry-classes) '("timeout"))
  (check-false (string-contains? (jsexpr->string r) "CANARY")))
(test-case "same final arguments, not call IDs; a successful retry is not ineffective"
  (define d (make-temporary-file "q-observe~a" 'directory))
  (define-values (observe report) (make-economy d))
  (define args (hasheq 'path "parse.rkt" 'nested (hasheq 'secret "CANARY")))
  (define (write! failed?)
    ((observe "write" args) failed?))
  (write! #t)
  (write! #t)
  (define done (observe "write" args))
  (display-to-file "CANARY" (build-path d "parse.rkt"))
  (done #f)
  ((observe "bash" (hasheq 'command "CANARY")) #f)
  (define r (report '() '("timeout" "network" "CANARY")))
  (check-equal? (hash-ref r 'repeated-operations) 2)
  (check-equal? (hash-ref r 'product-changes) 1)
  (check-equal? (hash-ref r 'independent-checks) 0)
  (check-equal? (hash-ref r 'verified-subgoals) 0)
  (check-equal? (hash-ref r 'retry-classes) '("timeout" "network" "unknown"))
  (check-false (string-contains? (jsexpr->string r) "CANARY"))
  (define (history earlier final)
    (report (list (hasheq 'label 'parser 'result earlier) (hasheq 'label 'parser 'result final)) '()))
  (check-equal? (hash-ref (history 'pass 'fail) 'verified-subgoals) 0)
  (check-equal? (hash-ref (history 'pass 'pass) 'verified-subgoals) 1)
  (check-false (hash-ref (history 'unavailable 'pass) 'complete))
  (for ([_ 65])
    (write! #t))
  (check-false (hash-ref (report '() '()) 'complete))
  (delete-directory/files d))
