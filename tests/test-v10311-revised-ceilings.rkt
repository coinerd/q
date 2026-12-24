;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none

#lang racket

;; tests/test-v10311-revised-ceilings.rkt — W15 failing-first regression.
;;
;; Verifies, without any credential or remote peer, that the revised r8 D2
;; ceilings are reconciled through the execution path: 150,000 combined tokens
;; per run, an explicit 3,333-token per-send output cap that does NOT scale,
;; all 15 physical request positions under realistic growing histories, r7's
;; exact 100,000-token collapse, late exhaustion, cumulative stops, and the
;; distinct per-run-exhaustion continuation outcome. On base f00c40bc1 this
;; file fails to compile because the shared admission seam, manifest-derived
;; config and continuation policy do not exist.

(require rackunit
         racket/list
         (only-in "../benchmarks/eval/campaign-accounting.rkt" admission-bound)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  make-v10311-cfg
                  v10311-manifest-limits
                  remaining-quota?
                  budget-exhaustion-continuable?
                  BUDGET-EXHAUSTION-CONTINUATION-POLICY)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  controlled-config-ceilings
                  controlled-ceilings-input-tokens
                  controlled-ceilings-output-tokens
                  controlled-ceilings-provider-quota
                  controlled-ceilings-wall-ms))

(define revised-ceilings
  (hasheq 'per_run_tokens
          150000
          'per_run_requests
          15
          'per_run_model_time_ms
          60000
          'total_tokens
          1800000
          'physical_provider_requests
          270
          'cumulative_model_time_ms
          1080000
          'total_elapsed_ms
          10800000
          ;; Explicit and frozen: MUST NOT be derived from per_run_tokens.
          'per_send_output_tokens
          3333))

(define (campaign-limits #:per-run [per-run 150000] #:total [total 1800000])
  (hasheq 'input-tokens
          per-run
          'output-tokens
          per-run
          'provider-quota
          15
          'per-send-output-tokens
          3333
          'retries
          0
          'spend-usd
          #f
          'arm-time-ms
          60000
          'campaign-time-ms
          10800000
          'per-run-tokens
          per-run
          'per-run-requests
          15
          'total-tokens
          total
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

;; One realistic growing history: prompt/completion usage grows ~320/~1 per
;; request while serialized request bytes grow ~200 per request. This models
;; a coding session that includes its own transcript in each next request.
(define (growing-position i)
  (define prompt (+ 5800 (* 320 i)))
  (define completion (+ 55 i))
  (define wire (+ 26000 (* 200 i)))
  (list prompt completion wire))

(define (hasheq-copy-without h key)
  (for/hasheq ([(k v) (in-hash h)]
               #:unless (eq? k key))
    (values k v)))

(define (bound-at limits positions position)
  (define before (take positions (sub1 position)))
  (define used-in (for/sum ([p (in-list before)]) (first p)))
  (define used-out (for/sum ([p (in-list before)]) (second p)))
  (define-values (in out) (admission-bound limits used-in used-out #t 0 3333))
  (values in out (third (list-ref positions (sub1 position)))))

(test-case "revised manifest drives config and explicit per-send cap stays 3333"
  (define limits (v10311-manifest-limits revised-ceilings '() 1798119556000 0.0))
  (check-equal? (hash-ref limits 'per-run-tokens) 150000)
  (check-equal? (hash-ref limits 'per-send-output-tokens) 3333)
  (check-equal? (hash-ref limits 'total-tokens) 1800000)
  ;; Legacy manifest without the explicit field keeps the historical 3333.
  (define legacy (hasheq-copy-without revised-ceilings 'per_send_output_tokens))
  (check-equal? (hash-ref (v10311-manifest-limits legacy '() 0 0.0) 'per-send-output-tokens) 3333)
  (define cfg (make-v10311-cfg 'deterministic-fixture revised-ceilings))
  (define c (controlled-config-ceilings cfg))
  (check-equal? (controlled-ceilings-input-tokens c) 150000)
  (check-equal? (controlled-ceilings-output-tokens c) 150000)
  (check-equal? (controlled-ceilings-provider-quota c) 15)
  (check-equal? (controlled-ceilings-wall-ms c) 60000)
  ;; The still-funded default preserves historic fixture behavior.
  (check-equal? (controlled-ceilings-input-tokens
                 (controlled-config-ceilings (make-v10311-cfg 'deterministic-fixture)))
                100000))

(test-case "all 15 request positions admit under the revised 150k ceiling"
  (define limits (campaign-limits))
  (define positions
    (for/list ([i (in-range 1 16)])
      (growing-position i)))
  (for ([i (in-range 1 16)])
    (define-values (in out wire) (bound-at limits positions i))
    (check-true (positive? in) (format "position ~a has a positive bound" i))
    (check-true (positive? out) (format "position ~a has output headroom" i))
    (check-equal? out 3333)
    (check-true (<= wire in) (format "position ~a: ~a serialized bytes <= ~a bound" i wire in))))

(test-case "the frozen 100k ceiling reproduces an r7-shaped late collapse"
  ;; r7: 63,102 input + 516 output + 3,333 reservation leaves 33,049 bytes;
  ;; request 10's ~33,800 serialized bytes are rejected before any physical send.
  (define r7-limits (campaign-limits #:per-run 100000))
  (check-equal? (- 100000 (+ 63102 516 3333)) 33049)
  (check-true (> 33800 (- 100000 (+ 63102 516 3333))))
  (define-values (in10 out10) (admission-bound r7-limits 55574 464 #t 0 3333))
  (check-equal? in10 40629)
  (check-equal? out10 3333)
  (check-true (< 33282 in10))
  ;; The same growing history that completes all 15 positions at 150k
  ;; exhausts at 100k — the revised ceiling is what buys the margin.
  (define positions
    (for/list ([i (in-range 1 16)])
      (growing-position i)))
  (define exhausts
    (for/list ([i (in-range 1 16)])
      (define-values (in _out wire) (bound-at r7-limits positions i))
      (and (> wire in) i)))
  (check-true (and (pair? (filter values exhausts)) (<= (first (filter values exhausts)) 12))))

(test-case "late budget exhaustion under the revised ceiling is bounded"
  ;; A history whose serialized bytes grow faster than the available bound
  ;; must be rejected at a late position, never silently physical-sent.
  (define limits (campaign-limits))
  (define positions
    (for/list ([i (in-range 1 16)])
      (list (+ 7000 (* 420 i)) 60 (+ 24000 (* 1500 i)))))
  (define rejected
    (for/list ([i (in-range 1 16)])
      (define-values (in _out wire) (bound-at limits positions i))
      (and (> wire in) i)))
  (check-true (pair? (filter values rejected)))
  (check-true (>= (first (filter values rejected)) 12)))

(test-case "cumulative exhaustion stops; per-run exhaustion continues safely"
  (define clean-state (hasheq 'attempts '()))
  (define token-state
    (hasheq 'attempts
            (list (hasheq 'reserved
                          (list 1800000 100)
                          'actual
                          #f
                          'arm
                          "A"
                          'purpose
                          "request"
                          'identity-disposition
                          "match"))))
  (define request-state
    (hasheq 'attempts
            (for/list ([i (in-range 269)])
              (hasheq 'reserved (list 100 1) 'actual #f 'arm "A" 'purpose "request"))))
  (check-true (remaining-quota? (list clean-state) revised-ceilings 0))
  (check-false (remaining-quota? (list token-state) revised-ceilings 0))
  (check-false (remaining-quota? (list request-state) revised-ceilings 0))
  (check-true (budget-exhaustion-continuable? #t #t #t))
  (check-false (budget-exhaustion-continuable? #t #f #t))
  (check-false (budget-exhaustion-continuable? #t #t #f))
  (check-false (budget-exhaustion-continuable? #f #t #t))
  (check-equal? (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'no-retries) #t)
  (check-equal? (hash-ref BUDGET-EXHAUSTION-CONTINUATION-POLICY 'no-replacement-runs) #t))
