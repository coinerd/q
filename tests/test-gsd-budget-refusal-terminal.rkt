#lang racket/base

;; @suite gsd
;; @speed fast
;; @boundary integration

;; tests/test-gsd-budget-refusal-terminal.rkt — Audit-Fixture GSD-F1 (#10063)
;; @covers extensions/gsd/go-orchestrator.rkt
;;
;; The /go-entry budget resume gate evaluated its refusal cond in
;; statement position: the denial campaign-result was constructed and
;; discarded, and sequencing fell through to the freshness check, the
;; durable build-identity stamp, and full campaign execution. A campaign
;; paused by a crossed ceiling therefore kept dispatching model turns.
;; The gate is terminal: a refusal returns the error result immediately
;; and nothing downstream runs — no dispatch, no stamp, no durable-byte
;; mutation. A raised ceiling still clears the pause durably and proceeds
;; (successful-resume control).

(require json
         rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../extensions/gsd/campaign-state.rkt"
                  campaign-plan-id
                  migrate-campaign!
                  begin-attempt!
                  stamp-wave-usage!
                  usage-datum
                  budget-pause-violation?
                  pause-campaign-for-budget!
                  campaign-budget-pause-kind
                  campaign-budget-pause-message
                  campaign-record-budget-pause
                  set-campaign-record-execution-policy!)
         (only-in "../extensions/gsd/campaign-repository.rkt" persist-campaign! load-campaign-record)
         (only-in "../extensions/gsd/campaign-result.rkt"
                  campaign-result-status
                  campaign-result-message
                  campaign-result-completed-waves)
         (only-in "../extensions/gsd/campaign-request.rkt" make-campaign-request)
         (only-in "../extensions/gsd/freshness.rkt" campaign-freshness current-gsd-freshness-check)
         (only-in "../extensions/gsd/go-orchestrator.rkt" execute-campaign-request!)
         (only-in "../util/version.rkt" q-version))

;; Same fixture shape as tests/test-gsd-go-orchestrator.rkt: every
;; referenced wave document must exist (BUG-0052).
(define (make-tmp-campaign-dir n-waves)
  (define dir (make-temporary-file "budget-ref-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (call-with-output-file (build-path dir ".planning" "PLAN.md")
                         (lambda (out)
                           (display "# Plan: Budget refusal\n\n## Waves\n\n" out)
                           (for ([i (in-range n-waves)])
                             (fprintf out "- [Inbox] W~a: Wave ~a → waves/W~a-wave.md\n" i i i)))
                         #:exists 'truncate)
  (for ([i (in-range n-waves)])
    (call-with-output-file
     (build-path dir ".planning" "waves" (format "W~a-wave.md" i))
     (lambda (out) (fprintf out "# Wave ~a\n\nGoal: wave ~a\n\n## Verify\n\nraco test .\n" i i))
     #:exists 'truncate))
  dir)

(define (seed-paused-campaign! dir cost-observed)
  (define rec (migrate-campaign! dir))
  (set-campaign-record-execution-policy! rec #f)
  ;; Spend past the 4.0 ceiling on W0, then pause durably with the same
  ;; machinery production uses at attempt boundaries.
  (begin-attempt! rec 0 42)
  (stamp-wave-usage! rec 0 (usage-datum 100 50 150 cost-observed #f))
  (define pause (budget-pause-violation? rec 4.0 #f))
  (check-eq? (and pause (campaign-budget-pause-kind pause))
             'max-cost
             "fixture: ceiling crossing expected")
  (pause-campaign-for-budget! rec pause)
  (persist-campaign! dir rec)
  (values rec pause))

;; Project settings live at .q/config.json (util/config-paths priority).
(define (write-ceiling! dir max-cost)
  (make-directory* (build-path dir ".q"))
  (call-with-output-file
   (build-path dir ".q" "config.json")
   (lambda (out) (write-json (hasheq 'gsd (hasheq 'campaign (hasheq 'max-cost max-cost))) out))
   #:exists 'replace))

;; Durable-byte snapshot: EVERY file under the campaign dir, ordered, so
;; "nothing was written after refusal" is byte-exact — not just .rktd:
;; run-campaign!'s pre-loop reconciles rewrite PLAN.md/STATE.md/wave-doc
;; Status lines before any dispatch, and a re-broken gate that mutates
;; wave docs without dispatching must still fail the byte check.
(define (durable-bytes dir)
  (sort (for/list ([p (in-list (find-files file-exists? dir))])
          (cons (path->string (find-relative-path dir p)) (file->string p)))
        string<?
        #:key car))

(define fresh-f
  ;; running == checkout == q-version: derived, never a hard-coded literal.
  (campaign-freshness q-version q-version "origin-head-fixture" #f #f))

(define budget-refusal-suite
  (test-suite "GSD-F1: campaign budget refusal is terminal at the /go entry"

    (test-case "unchanged ceiling: refusal answers without dispatch, stamp, or durable mutation"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define-values (rec pause) (seed-paused-campaign! dir 5.0))
                      (define pause-msg (campaign-budget-pause-message pause))
                      (write-ceiling! dir 4.0) ; unchanged ceiling: still violated
                      (define before (durable-bytes dir))
                      (define dispatches (box 0))
                      (define request
                        (make-campaign-request dir rec (lambda (_) "W0") (lambda (_) #t)))
                      (define result
                        (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)])
                          (execute-campaign-request! request
                                                     (lambda (_)
                                                       (set-box! dispatches (add1 (unbox dispatches)))
                                                       (make-loop-result '() 'completed (hasheq))))))
                      ;; Terminal refusal: the named budget reason surfaces as
                      ;; the campaign result.
                      (check-eq? (campaign-result-status result) 'error)
                      (check-equal? (campaign-result-message result) pause-msg)
                      (check-equal? (campaign-result-completed-waves result) '())
                      ;; Zero dispatches: no model turn may run past a refusal.
                      (check-equal? (unbox dispatches) 0 "campaign dispatched despite budget refusal")
                      ;; Zero durable-byte mutation: no stamp, no wave write,
                      ;; no attempt ledger change after the refusal.
                      (check-equal? (durable-bytes dir)
                                    before
                                    "durable campaign bytes mutated after budget refusal"))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "successful resume control: raised ceiling clears the pause and proceeds"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define-values (rec _pause) (seed-paused-campaign! dir 5.0))
                      (write-ceiling! dir 50.0) ; raised: pause must clear
                      (define dispatches (box 0))
                      (define request
                        (make-campaign-request dir rec (lambda (_) "W0") (lambda (_) #t)))
                      (define result
                        (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)])
                          (execute-campaign-request! request
                                                     (lambda (_)
                                                       (set-box! dispatches (add1 (unbox dispatches)))
                                                       (make-loop-result '() 'completed (hasheq))))))
                      ;; The gate let execution through (whatever the owned
                      ;; executor makes of the fake prompt is out of scope).
                      (check-true (> (unbox dispatches) 0) "resume control must dispatch")
                      (check-not-eq? (campaign-result-status result)
                                     'error
                                     "raised ceiling must not answer the budget refusal")
                      ;; The clear is durable.
                      (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
                      (check-false (and reloaded (campaign-record-budget-pause reloaded))
                                   "cleared pause must be durable"))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))))

(module+ test
  (void (run-tests budget-refusal-suite)))
