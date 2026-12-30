;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; tests/test-v10311-admission-accounting.rkt — W14 failing-first regression.
;;
;; Reproduces the r7 `fixture: assembly coverage` failure offline with a
;; realistic growing request history, then requires that a locally rejected
;; request is classified as bounded admission exhaustion instead of hiding as
;; an unclassified local fixture defect. No credential or remote peer is used.

(require rackunit
         racket/file
         racket/list
         racket/path
         json
         (only-in "../tests/helpers/v10311-loopback.rkt" call-with-v10311-loopback)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  initialize-campaign!
                  current-campaign-limits
                  current-live-authorization
                  campaign-state
                  campaign-totals
                  campaign-admission-rejections)
         (only-in "../benchmarks/eval/controlled-campaign.rkt" call-with-offline-pair)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  make-controlled-config
                  make-controlled-identity
                  make-controlled-ceilings
                  run-controlled-coding-task
                  current-monetary-accounting?)
         (only-in "../benchmarks/eval/coding.rkt" behavioral-coding-task))

(define repo (simplify-path (build-path (current-directory) "..")))

;; r7 measured history (wire request 1..9). The tenth request grew past the
;; remaining byte bound. For the offline reproduction the same growing shape is
;; replayed against a lower per-run ceiling so the collapse is deterministic.
(define r7-usage
  '((6392 30) (6568 27)
              (6685 47)
              (6768 130)
              (7103 95)
              (7238 48)
              (7388 31)
              (7432 56)
              (7528 52)
              (7600 50)
              (7700 50)
              (7800 50)
              (7900 50)
              (8000 50)
              (8100 50)))

(define (limits #:per-run-tokens [per-run 40000])
  (hasheq 'input-tokens
          110000
          'output-tokens
          4000
          'provider-quota
          15
          'retries
          1
          'spend-usd
          1.26
          'per-send-output-tokens
          3333
          'arm-time-ms
          600000
          'campaign-time-ms
          1200000
          'per-run-tokens
          per-run
          'per-run-requests
          15
          'total-tokens
          1800000
          'total-requests
          270
          'cumulative-model-time-ms
          1080000
          'total-elapsed-ms
          10800000
          'prior-tokens
          0
          'prior-requests
          0
          'prior-model-time-ms
          0
          'elapsed-start-ms
          #f))

(define cfg
  (make-controlled-config
   #:authorized? #t
   #:evidence-class 'deterministic-fixture
   #:identity (make-controlled-identity #:requested-provider "glm-5.3-flash"
                                        #:effective-provider "glm-5.3-flash"
                                        #:requested-model "glm-5.3-flash"
                                        #:effective-model "glm-5.3-flash"
                                        #:requested-reasoning "thinking=enabled;reasoning_effort=low"
                                        #:effective-reasoning "thinking=enabled;reasoning_effort=low")
   #:ceilings (make-controlled-ceilings #:input-tokens 100000
                                        #:output-tokens 100000
                                        #:provider-quota 15
                                        #:spend-usd #f
                                        #:retries 0
                                        #:wall-ms 60000)
   #:tool-set '("read" "edit" "write" "bash" "set-task-state")))

(define (fresh-root)
  (define root
    (build-path (find-system-path 'temp-dir) (format "q-w14-admission-~a" (random 1000000000))))
  (make-directory* root)
  (file-or-directory-permissions root #o700)
  root)

(define (run-repro root #:per-run-tokens [per-run 40000] #:faults [faults (hasheq)])
  (list 'record
        (call-with-v10311-loopback
         (lambda (endpoint)
           (parameterize ([current-live-authorization #f]
                          [current-campaign-limits (limits #:per-run-tokens per-run)]
                          [current-monetary-accounting? #f])
             (call-with-offline-pair
              root
              'task
              (lambda (_arm run-cfg make-producer)
                (define rec
                  (run-controlled-coding-task (behavioral-coding-task 'interface-change)
                                              0
                                              run-cfg
                                              (make-producer void)
                                              #:repo-dir repo))
                (define t (campaign-totals (campaign-state root) "B"))
                (hasheq 'task
                        "interface-change"
                        'verified
                        (hash-ref rec 'verified-completion? #f)
                        'economy
                        (hash-ref rec 'economy (hasheq))
                        'infra-failure?
                        (and (hash-ref rec 'infra-failure? #f) #t)
                        'completed-streams
                        (hash-ref t 'completed-streams 0)
                        'observed-input
                        (hash-ref t 'observed-input 0)
                        'observed-output
                        (hash-ref t 'observed-output 0)
                        'physical-requests
                        (hash-ref t 'physical-requests 0)
                        'settled-failures
                        (hash-ref t 'settled-failures 0)
                        'unsettled
                        (hash-ref t 'unsettled 0)))
              #:endpoint endpoint
              #:arms '(B)
              #:settings #f
              #:evidence-class 'deterministic-fixture
              #:config cfg)))
         #:usage-sequence r7-usage
         #:faults faults)))

(test-case "r7 tenth-request admission arithmetic is exactly 33,049 bytes"
  ;; 63,102 measured input + 516 measured output + 3,333 output reservation.
  (define used-in 63102)
  (define used-out 516)
  (define out 3333)
  (check-equal? (- 100000 (+ used-in used-out out)) 33049)
  (check-equal? (+ used-in used-out) 63618)
  ;; Request 9 was admitted with bound 40,629 and 33,282 serialized bytes.
  (check-equal? (- 100000 (+ 55574 464 out)) 40629)
  (check-true (< 33282 40629)))

(test-case "bounded admission exhaustion is classified, not an assembly-coverage defect"
  (define root (fresh-root))
  (initialize-campaign! root)
  (define outcome
    (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
      (run-repro root)))
  ;; Failing-first: the base head raises `fixture: assembly coverage` here.
  (check-false (and (eq? (car outcome) 'error) (regexp-match? #px"assembly coverage" (cadr outcome)))
               "locally rejected request must not be reported as assembly coverage")
  (check-equal? (car outcome) 'record)
  (define record (cadr outcome))
  (define arm-record (first (hash-ref record 'records)))
  (define rejections (hash-ref arm-record 'local-rejections #f))
  (check-true (and (list? rejections) (positive? (length rejections)))
              "a locally rejected request must be traced explicitly")
  (for ([r (in-list rejections)])
    (check-equal? (hash-ref r 'reason #f) "admission-bound"))
  ;; Durable redacted rejection evidence preserves exact size and bound
  ;; without inflating physical request totals or retaining raw bodies.
  (define durable (campaign-admission-rejections (campaign-state root)))
  (check-true (and (list? durable) (= (length durable) (length rejections))))
  (for ([r (in-list durable)])
    (check-equal? (hash-ref r 'reason) "admission-bound")
    (check-equal? (hash-ref r 'wire-bytes) (hash-ref (car rejections) 'wire-bytes))
    (check-equal? (hash-ref r 'bound) (hash-ref (car rejections) 'bound))
    (check-true (exact-nonnegative-integer? (hash-ref r 'offset-ms)))
    (check-false (hash-has-key? r 'body))
    (check-false (hash-has-key? r 'messages)))
  (check-equal? (hash-ref arm-record 'admission-outcome #f) "budget-exhaustion")
  ;; Strict reconciliation: assemblies = completed + settled failures + rejections.
  (define assemblies (length (hash-ref arm-record 'assemblies)))
  (define completed (hash-ref arm-record 'completed-streams))
  (define failed (hash-ref arm-record 'settled-failures))
  (check-equal? assemblies (+ completed failed (length rejections)))
  ;; Physical sends never include the locally rejected request.
  (define totals (hash-ref record 'totals))
  (check-equal? (hash-ref totals 'physical-requests) (+ completed failed))
  (check-equal? (hash-ref totals 'unresolved) 0)
  ;; All safety ceilings still hold.
  (check-true (<= (hash-ref totals 'input-tokens) 100000))
  (check-true (<= (hash-ref totals 'provider-quota) 15))
  (delete-directory/files root))

(test-case "a normal completion is not misclassified as budget exhaustion"
  (define root (fresh-root))
  (initialize-campaign! root)
  (define outcome
    (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
      (run-repro root #:per-run-tokens 100000)))
  (check-equal? (car outcome) 'record)
  (define arm-record (first (hash-ref (cadr outcome) 'records)))
  (check-equal? (hash-ref arm-record 'admission-outcome #f) "complete")
  (check-true (null? (hash-ref arm-record 'local-rejections #f)))
  (delete-directory/files root))
