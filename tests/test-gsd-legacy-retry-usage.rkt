#lang racket/base

;; tests/test-gsd-legacy-retry-usage.rkt — Audit-Fixture GSD-F2-N1 (#10101)
;; @covers extensions/gsd/system-adapters.rkt
;;
;; @suite gsd
;; @speed fast
;; @boundary integration
;;
;; The legacy timeout retry reuses one durable attempt across FRESH
;; sessions. Each invocation spends model budget, so the attempt boundary
;; must SUM per-invocation consumption before the ceiling check. Draining
;; the in-process observation after the first invocation must not let the
;; second invocation's fresh usage replace (and thereby hide) that spend.
;;
;; Owned phase accounting is a different shape: its cumulative observation
;; is PEEKED between phases and replaced idempotently. Controls below pin
;; that behavior untouched, alongside the non-timeout path.

(require json
         rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../util/version.rkt" q-version)
         (only-in "../extensions/gsd/campaign-budgets.rkt" current-campaign-usage-observation)
         (only-in "../extensions/gsd/campaign-state.rkt"
                  campaign-plan-id
                  migrate-campaign!
                  begin-attempt!
                  campaign-budget-pause-kind
                  campaign-record-budget-pause
                  campaign-record-waves
                  set-campaign-record-execution-policy!
                  stamp-wave-usage!
                  usage-datum
                  wave-usage-cost-usd
                  wave-usage-total-tokens)
         (only-in "../extensions/gsd/campaign-repository.rkt" persist-campaign! load-campaign-record)
         (only-in "../extensions/gsd/campaign-request.rkt" make-campaign-request)
         (only-in "../extensions/gsd/freshness.rkt" campaign-freshness current-gsd-freshness-check)
         (only-in "../extensions/gsd/campaign-result.rkt" campaign-result-status)
         (only-in "../extensions/gsd/policy.rkt"
                  current-gsd-wave-timeout-seconds
                  current-gsd-wave-timeout-retries)
         (only-in "../extensions/gsd/go-orchestrator.rkt" execute-campaign-request!)
         (only-in "../extensions/gsd/system-adapters.rkt" run-wave-with-timeout)
         (only-in "../extensions/gsd/wave-runner-port.rkt"
                  make-wave-runner-port
                  wave-execution-outcome
                  wave-execution-outcome-kind))

(define (make-tmp-campaign-dir)
  (define dir (make-temporary-file "legacy-retry-usage-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (call-with-output-file (build-path dir ".planning" "PLAN.md")
                         (lambda (out)
                           (display "# Plan: Legacy Retry\n\n## Waves\n\n" out)
                           (display "- [Inbox] W0: Wave 0 → waves/W0-wave.md\n" out))
                         #:exists 'truncate)
  (call-with-output-file (build-path dir ".planning" "waves" "W0-wave.md")
                         (lambda (out)
                           (display "# Wave 0\n\nGoal: wave 0\n\n## Verify\n\nraco test .\n" out))
                         #:exists 'truncate)
  dir)

(define (write-ceiling! dir max-cost)
  (make-directory* (build-path dir ".q"))
  (call-with-output-file
   (build-path dir ".q" "config.json")
   (lambda (out) (write-json (hasheq 'gsd (hasheq 'campaign (hasheq 'max-cost max-cost))) out))
   #:exists 'replace))

(define (seed-campaign! dir)
  (define rec (migrate-campaign! dir))
  ;; Explicitly legacy: the owned phase lane is never a timeout-rerun lane.
  (set-campaign-record-execution-policy! rec #f)
  (persist-campaign! dir rec)
  rec)

;; Each spec is (cons sleep-seconds cost). The slow first invocation is
;; killed at the attempt boundary, but its usage is observed before the
;; outcome conversion — the exact #10071 fixture shape.
(define (make-prompt specs)
  (define calls (box 0))
  (lambda (_)
    (define i (unbox calls))
    (set-box! calls (add1 i))
    (define spec (list-ref specs (min i (sub1 (length specs)))))
    (when (positive? (car spec))
      (sleep (car spec)))
    (make-loop-result
     '()
     'completed
     (hasheq 'usage
             (hash 'prompt_tokens 100 'completion_tokens 50 'total_tokens 150 'cost (cdr spec))))))

(define fresh-f (campaign-freshness q-version q-version "origin-head-fixture" #f #f))

(define (run-scenario! dir rec prompt)
  (define request (make-campaign-request dir rec (lambda (_) "W0") (lambda (_) #t)))
  (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)]
                 [current-gsd-wave-timeout-seconds 0.01]
                 [current-gsd-wave-timeout-retries 1])
    (execute-campaign-request! request prompt)))

(define (with-campaign proc)
  (define dir (make-tmp-campaign-dir))
  (dynamic-wind void
                (lambda () (proc dir (seed-campaign! dir)))
                (lambda () (delete-directory/files dir #:must-exist? #f))))

(define legacy-retry-usage-suite
  (test-suite "GSD-F2-N1: legacy timeout reruns sum per-invocation spend"

    (test-case "two timed-out invocations each under budget; the sum crosses it"
      (with-campaign (lambda (dir rec)
                       (write-ceiling! dir 4.0)
                       (define dispatches (box 0))
                       (define prompt
                         (let ([inner (make-prompt (list (cons 0.1 2.5) (cons 0 2.5)))])
                           (lambda (x)
                             (set-box! dispatches (add1 (unbox dispatches)))
                             (inner x))))
                       (define result (run-scenario! dir rec prompt))
                       (check-equal? (unbox dispatches) 2 "below-ceiling first timeout must rerun")
                       (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
                       (define wave (car (campaign-record-waves reloaded)))
                       (check-= (wave-usage-cost-usd wave)
                                5.0
                                0.000001
                                "each invocation spends $2.50; the reused attempt must bill $5.00")
                       (check-equal? (wave-usage-total-tokens wave)
                                     300
                                     "token consumption must accumulate across the reuse")
                       (define pause (campaign-record-budget-pause reloaded))
                       (check-not-false pause
                                        "the $5.00 cumulative spend must cross the $4.00 ceiling")
                       (when pause
                         (check-eq? (campaign-budget-pause-kind pause) 'max-cost))
                       (check-eq? (campaign-result-status result) 'wave-cancelled))))

    (test-case "timeout then success: both invocations are billed, no false pause"
      (with-campaign (lambda (dir rec)
                       (write-ceiling! dir 8.0)
                       (define dispatches (box 0))
                       (define prompt
                         (let ([inner (make-prompt (list (cons 0.1 2.0) (cons 0 3.0)))])
                           (lambda (x)
                             (set-box! dispatches (add1 (unbox dispatches)))
                             (inner x))))
                       (run-scenario! dir rec prompt)
                       (check-equal? (unbox dispatches) 2 "successful rerun is still a rerun")
                       (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
                       (define wave (car (campaign-record-waves reloaded)))
                       (check-= (wave-usage-cost-usd wave) 5.0 0.000001)
                       (check-equal? (wave-usage-total-tokens wave) 300)
                       (check-false (campaign-record-budget-pause reloaded)
                                    "$5.00 is inside the $8.00 ceiling"))))

    (test-case "non-timeout invocation leaves the observation untouched (control)"
      ;; The carry is created only by the timed-out branch. A normal
      ;; invocation must see exactly the datum its own runner recorded.
      (define observed (cons 7 (usage-datum 100 50 150 2.0 #f)))
      (define b (box observed))
      (define port (make-wave-runner-port (lambda (_) (wave-execution-outcome 'done "ok"))))
      (parameterize ([current-campaign-usage-observation b])
        (define outcome (run-wave-with-timeout port 5 7))
        (check-eq? (wave-execution-outcome-kind outcome) 'done)
        (check-equal? (unbox b) observed)))

    (test-case "owned cumulative replacement stays idempotent (control)"
      ;; Stamps of the same cumulative datum replace, never double count;
      ;; this is the owned-phase shape preserved by the legacy-only carry.
      (with-campaign
       (lambda (dir rec)
         (define plan-id (campaign-plan-id rec))
         (begin-attempt! rec 0 1)
         (persist-campaign! dir rec)
         (define (stamp! tokens cost)
           (define fresh (load-campaign-record dir plan-id))
           (stamp-wave-usage! fresh 0 (usage-datum tokens (quotient tokens 2) tokens cost #f))
           (persist-campaign! dir fresh))
         (stamp! 100 1.0)
         (stamp! 100 1.0)
         (stamp! 250 3.0)
         (define wave (car (campaign-record-waves (load-campaign-record dir plan-id))))
         (check-equal? (wave-usage-total-tokens wave) 250)
         (check-= (wave-usage-cost-usd wave) 3.0 0.000001))))))

(module+ test
  (void (run-tests legacy-retry-usage-suite)))
