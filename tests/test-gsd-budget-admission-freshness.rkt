#lang racket/base

;; @suite gsd
;; @speed fast
;; @boundary integration
;; @covers extensions/gsd/campaign-budgets.rkt

;; tests/test-gsd-budget-admission-freshness.rkt — Audit-Fixture GSD-F1-N1/N2
;; (#10100).
;;
;; N1: a /go request is registered with a campaign-record snapshot. A pause
;; persisted AFTER that snapshot was never consulted by the entry gate: the
;; stale record said "unpaused", so the campaign was admitted past a durable
;; refusal (and ran lease-owner effects before the later worker guard).
;; N2: the resume gate asked only whether the OLD pause kind was still under
;; its ceiling. Raising a cost ceiling therefore cleared a cost pause even
;; when the SAME durable record already crossed the token ceiling.
;;
;; Both fixtures drive the real admission path (execute-campaign-request!),
;; not a helper: they observe dispatch count, typed result and durable bytes.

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

(define (make-tmp-campaign-dir n-waves)
  (define dir (make-temporary-file "budget-admission-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (call-with-output-file (build-path dir ".planning" "PLAN.md")
                         (lambda (out)
                           (display "# Plan: Budget admission\n\n## Waves\n\n" out)
                           (for ([i (in-range n-waves)])
                             (fprintf out "- [Inbox] W~a: Wave ~a → waves/W~a-wave.md\n" i i i)))
                         #:exists 'truncate)
  (for ([i (in-range n-waves)])
    (call-with-output-file
     (build-path dir ".planning" "waves" (format "W~a-wave.md" i))
     (lambda (out) (fprintf out "# Wave ~a\n\nGoal: wave ~a\n\n## Verify\n\nraco test .\n" i i))
     #:exists 'truncate))
  dir)

(define (seed-campaign! dir #:tokens [tokens 0] #:cost [cost #f])
  (define rec (migrate-campaign! dir))
  (set-campaign-record-execution-policy! rec #f)
  (begin-attempt! rec 0 42)
  (stamp-wave-usage! rec 0 (usage-datum 100 50 tokens cost #f))
  (persist-campaign! dir rec)
  rec)

;; Pause the DURABLE record after the request snapshot exists (N1), using
;; exactly the ceiling machinery an owned attempt boundary uses.
(define (pause-durable-campaign! dir plan-id cost-ceiling)
  (define fresh (load-campaign-record dir plan-id))
  (define pause (budget-pause-violation? fresh cost-ceiling #f))
  (check-not-false pause "fixture: ceiling crossing expected")
  (pause-campaign-for-budget! fresh pause)
  (persist-campaign! dir fresh)
  (campaign-budget-pause-message pause))

;; Pause a record before the request is built (N2 terminal / resume controls).
(define (seed-paused-campaign! dir #:tokens [tokens 150] #:cost [cost 5.0])
  (define rec (seed-campaign! dir #:tokens tokens #:cost cost))
  (define pause (budget-pause-violation? rec 4.0 #f))
  (check-not-false pause "fixture: cost ceiling crossing expected")
  (pause-campaign-for-budget! rec pause)
  (persist-campaign! dir rec)
  (values rec (campaign-budget-pause-message pause)))

;; Project settings live at .q/config.json (util/config-paths priority).
(define (write-ceilings! dir max-cost max-tokens)
  (make-directory* (build-path dir ".q"))
  (call-with-output-file
   (build-path dir ".q" "config.json")
   (lambda (out)
     (write-json (hasheq 'gsd (hasheq 'campaign (hasheq 'max-cost max-cost 'max-tokens max-tokens)))
                 out))
   #:exists 'replace))

;; Byte-exact durable snapshot of EVERY file, so lease-owner effects that
;; mutate projections without dispatching a model turn still fail the check.
(define (durable-bytes dir)
  (sort (for/list ([p (in-list (find-files file-exists? dir))])
          (cons (path->string (find-relative-path dir p)) (file->string p)))
        string<?
        #:key car))

(define fresh-f
  ;; running == checkout == q-version: derived, never a hard-coded literal.
  (campaign-freshness q-version q-version "origin-head-fixture" #f #f))

(define (make-request dir rec)
  (make-campaign-request dir rec (lambda (_) "W0") (lambda (_) #t)))

(define (admit! dir rec dispatches)
  (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)])
    (execute-campaign-request! (make-request dir rec)
                               (lambda (_)
                                 (set-box! dispatches (add1 (unbox dispatches)))
                                 (make-loop-result '() 'completed (hasheq))))))

(define admission-suite
  (test-suite "GSD-F1-N1/N2: authoritative durable budget admission"

    (test-case "N1 RED: cached unpaused request must miss no newer durable pause"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind
       void
       (lambda ()
         (define rec (seed-campaign! dir #:tokens 150 #:cost 5.0))
         (define request (make-request dir rec)) ; stale, unpaused snapshot
         (define pause-msg (pause-durable-campaign! dir (campaign-plan-id rec) 4.0))
         (write-ceilings! dir 4.0 #f)
         (define before (durable-bytes dir))
         (define dispatches (box 0))
         (define result
           (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)])
             (execute-campaign-request! request
                                        (lambda (_)
                                          (set-box! dispatches (add1 (unbox dispatches)))
                                          (make-loop-result '() 'completed (hasheq))))))
         (check-equal? (unbox dispatches)
                       0
                       "stale unpaused request was admitted past a durable pause")
         (check-equal? (durable-bytes dir) before "lease-owner effects ran after a durable refusal")
         (check-eq? (campaign-result-status result) 'error)
         (check-equal? (campaign-result-message result) pause-msg)
         (check-equal? (campaign-result-completed-waves result) '()))
       (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "N2 RED: clearing a cost pause must recheck the token ceiling"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind
       void
       (lambda ()
         (define-values (rec _cost-msg) (seed-paused-campaign! dir #:tokens 150 #:cost 5.0))
         ;; Cost ceiling raised, token ceiling newly (or already) crossed.
         (write-ceilings! dir 50.0 100)
         (define fresh (load-campaign-record dir (campaign-plan-id rec)))
         (define token-pause (budget-pause-violation? fresh 50.0 100))
         (check-not-false token-pause "fixture: token ceiling crossing expected")
         (define token-msg (campaign-budget-pause-message token-pause))
         (define before (durable-bytes dir))
         (define dispatches (box 0))
         (define result (admit! dir rec dispatches))
         (check-equal? (unbox dispatches) 0 "cost clearance ignored a crossed token ceiling")
         (check-equal? (durable-bytes dir) before "cost clearance ran effects past a token refusal")
         (check-eq? (campaign-result-status result) 'error)
         (check-equal? (campaign-result-message result) token-msg)
         (check-equal? (campaign-result-completed-waves result) '()))
       (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "control: fresh unpaused campaign under both ceilings admits"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define rec (seed-campaign! dir #:tokens 50 #:cost 1.0))
                      (write-ceilings! dir 4.0 1000)
                      (define dispatches (box 0))
                      (define result (admit! dir rec dispatches))
                      (check-true (> (unbox dispatches) 0) "under-budget campaign must dispatch")
                      (check-not-eq? (campaign-result-status result)
                                     'error
                                     "fresh unpaused campaign must not be refused"))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "control: successful resume after genuine clearance of both ceilings"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define-values (rec _cost-msg)
                        (seed-paused-campaign! dir #:tokens 150 #:cost 5.0))
                      (write-ceilings! dir 50.0 1000) ; both ceilings now clear
                      (define dispatches (box 0))
                      (define result (admit! dir rec dispatches))
                      (check-true (> (unbox dispatches) 0) "genuine clearance must dispatch")
                      (check-not-eq? (campaign-result-status result)
                                     'error
                                     "genuine clearance must not answer a budget refusal")
                      (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
                      (check-false (and reloaded (campaign-record-budget-pause reloaded))
                                   "genuine clearance must clear the pause durably"))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "control: unchanged ceiling keeps the pause terminal"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define-values (rec pause-msg)
                        (seed-paused-campaign! dir #:tokens 150 #:cost 5.0))
                      (write-ceilings! dir 4.0 1000)
                      (define before (durable-bytes dir))
                      (define dispatches (box 0))
                      (define result (admit! dir rec dispatches))
                      (check-eq? (campaign-result-status result) 'error)
                      (check-equal? (campaign-result-message result) pause-msg)
                      (check-equal? (unbox dispatches) 0)
                      (check-equal? (durable-bytes dir) before))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))))

(module+ test
  (void (run-tests admission-suite)))
