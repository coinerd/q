#lang racket/base

;; benchmarks/eval/working-set-economy.rkt
;; v1.03.06 W2 (#10307): deterministic working-set economy measurement.
;;
;; Evidence class: deterministic-fixture. All numbers are synthetic estimates
;; over in-memory fixtures — NOT realized model-token savings, NOT provider
;; measurements, NOT replay-derived productivity claims. The harness exists
;; to make the research probe reproducible as a committed artifact.

(require json
         racket/list
         (only-in "../../runtime/working-set.rkt"
                  make-working-set
                  working-set-add!
                  working-set-reset!
                  working-set-entry-count
                  working-set-token-count))

(provide economy-evidence-class
         run-economy-probe)

(define economy-evidence-class 'deterministic-fixture)

;; Build a working set with `count` synthetic file entries of `tokens-each`.
(define (build-set count tokens-each)
  (define ws (make-working-set #:max-entries 16 #:max-tokens 8000))
  (for ([i (in-range count)])
    (working-set-add! ws (format "src/file-~a.rkt" i) (format "msg-~a" i) tokens-each))
  ws)

;; Re-derivation proxy: sum of token estimates for `count` synthetic re-reads.
;; This models provider-side read cost only; it is an estimate, not a claim.
(define (rederivation-estimate count tokens-each)
  (* count tokens-each))

(define (timed thunk)
  (define-values (result _cpu _real _gc) (time-apply thunk '()))
  (values (car result) _real))

(define (run-economy-probe #:counts [counts '(5 20 50)])
  (define ceilings
    (for/list ([n (in-list counts)])
      (define ws (build-set n 500))
      (hasheq 'requested-files
              n
              'entries
              (working-set-entry-count ws)
              'token-estimate
              (working-set-token-count ws))))
  ;; reset overhead on a saturated 50-file set (trimmed to ceiling)
  (define saturated (build-set 50 250))
  (define-values (_reset-result reset-ms) (timed (lambda () (working-set-reset! saturated))))
  (define after-reset ((lambda () (working-set-entry-count saturated))))
  (hasheq 'evidence-class
          (symbol->string economy-evidence-class)
          'ceiling
          (hasheq 'entries 16 'token-estimate 8000)
          'ceilings
          ceilings
          'reset-ms
          reset-ms
          'entries-after-reset
          after-reset
          'rederivation-50-files-estimate
          (rederivation-estimate 50 500)
          'note
          (string-append "synthetic in-memory estimates only; no realized model-token "
                         "savings, provider measurements, or replay-derived claims")))

(module+ main
  (write-json (run-economy-probe))
  (newline))
