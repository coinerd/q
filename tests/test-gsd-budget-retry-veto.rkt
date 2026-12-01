#lang racket/base

;; tests/test-gsd-budget-retry-veto.rkt — Audit-Fixture GSD-F2 (#10071)
;; @covers extensions/gsd/go-orchestrator.rkt
;;
;; @suite gsd
;; @speed fast
;; @boundary integration
;;
;; The legacy timeout-retry path in run-with-timeout-retry re-dispatched
;; a timed-out wave without consulting the durable budget pause that
;; pause-campaign-if-over-budget! had just persisted at the same attempt
;; boundary — a paused campaign kept spending model turns on retries. A
;; durable pause vetoes the retry: exactly one invocation, then the
;; loop-level pause clause stops the campaign. Below-budget timeouts keep
;; their fresh-session retry. The owned lane is structurally excluded
;; from timeout retries by the pre-existing (not owned-phases?) clause,
;; which this fix does not touch; owned entry additionally requires the
;; author/fence machinery (make-wave-worktree! from origin/main,
;; phase guards), so a runtime owned control is not reachable from a
;; synthetic campaign and is covered by the guard suites instead.

(require json
         rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../util/version.rkt" q-version)
         (only-in "../extensions/gsd/campaign-state.rkt"
                  campaign-plan-id
                  migrate-campaign!
                  campaign-budget-pause-kind
                  campaign-record-budget-pause
                  set-campaign-record-execution-policy!)
         (only-in "../extensions/gsd/campaign-repository.rkt" persist-campaign! load-campaign-record)
         (only-in "../extensions/gsd/campaign-request.rkt" make-campaign-request)
         (only-in "../extensions/gsd/freshness.rkt" campaign-freshness current-gsd-freshness-check)
         (only-in "../extensions/gsd/campaign-result.rkt" campaign-result-status)
         (only-in "../extensions/gsd/policy.rkt"
                  current-gsd-wave-timeout-seconds
                  current-gsd-wave-timeout-retries)
         (only-in "../extensions/gsd/go-orchestrator.rkt" execute-campaign-request!))

(define (make-tmp-campaign-dir n-waves)
  (define dir (make-temporary-file "retry-veto-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (call-with-output-file (build-path dir ".planning" "PLAN.md")
                         (lambda (out)
                           (display "# Plan: Retry veto\n\n## Waves\n\n" out)
                           (for ([i (in-range n-waves)])
                             (fprintf out "- [Inbox] W~a: Wave ~a → waves/W~a-wave.md\n" i i i)))
                         #:exists 'truncate)
  (for ([i (in-range n-waves)])
    (call-with-output-file
     (build-path dir ".planning" "waves" (format "W~a-wave.md" i))
     (lambda (out) (fprintf out "# Wave ~a\n\nGoal: wave ~a\n\n## Verify\n\nraco test .\n" i i))
     #:exists 'truncate))
  dir)

(define (write-ceiling! dir max-cost)
  (make-directory* (build-path dir ".q"))
  (call-with-output-file
   (build-path dir ".q" "config.json")
   (lambda (out) (write-json (hasheq 'gsd (hasheq 'campaign (hasheq 'max-cost max-cost))) out))
   #:exists 'replace))

(define (seed-campaign! dir execution-policy)
  (define rec (migrate-campaign! dir))
  (set-campaign-record-execution-policy! rec execution-policy)
  (persist-campaign! dir rec)
  rec)

;; First dispatch overshoots the 0.01s wave budget (timed-out) while the
;; runner lambda still observes the raw loop-result's usage — the exact
;; attempt-boundary shape that persists a durable pause and then reaches
;; the retry condition. Later dispatches answer immediately.
(define (make-timing-prompt-inner! usage-cost)
  (define calls (box 0))
  (lambda (_)
    (set-box! calls (add1 (unbox calls)))
    (if (= (unbox calls) 1)
        (begin
          (sleep 0.1)
          (make-loop-result
           '()
           'completed
           (hasheq
            'usage
            (hash 'prompt_tokens 100 'completion_tokens 50 'total_tokens 150 'cost usage-cost))))
        (make-loop-result '() 'completed (hasheq 'usage (hash 'cost 0.01))))))

(define fresh-f
  ;; running == checkout == q-version: derived, never a hard-coded literal.
  (campaign-freshness q-version q-version "origin-head-fixture" #f #f))

(define (run-veto-scenario! dir rec prompt-fn)
  (define request (make-campaign-request dir rec (lambda (_) "W0") (lambda (_) #t)))
  (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)]
                 [current-gsd-wave-timeout-seconds 0.01]
                 [current-gsd-wave-timeout-retries 1])
    (execute-campaign-request! request prompt-fn)))

(define retry-veto-suite
  (test-suite "GSD-F2: durable budget pause vetoes the legacy timeout retry"

    (test-case "timed-out with budget-crossing usage: exactly one invocation, durable pause"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind
       void
       (lambda ()
         (define rec (seed-campaign! dir #f))
         (write-ceiling! dir 4.0)
         (define dispatches (box 0))
         (define prompt
           (let ([inner (make-timing-prompt-inner! 5.0)])
             (lambda (_)
               (set-box! dispatches (add1 (unbox dispatches)))
               (inner _))))
         (define result (run-veto-scenario! dir rec prompt))
         ;; The durable pause persisted at the attempt boundary
         ;; must stop the campaign — no retry dispatch.
         (check-equal? (unbox dispatches) 1 "legacy timeout retried after a durable budget pause")
         (check-eq? (campaign-result-status result) 'wave-cancelled)
         ;; The pause is durable and named.
         (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
         (define pause (and reloaded (campaign-record-budget-pause reloaded)))
         (check-not-false pause "budget pause must be durable")
         (when pause
           (check-eq? (campaign-budget-pause-kind pause) 'max-cost)))
       (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "below-budget timeout still retries (control)"
      (define dir (make-tmp-campaign-dir 1))
      (dynamic-wind void
                    (lambda ()
                      (define rec (seed-campaign! dir #f))
                      (write-ceiling! dir 4.0)
                      (define dispatches (box 0))
                      (define prompt
                        (let ([inner (make-timing-prompt-inner! 0.5)])
                          (lambda (_)
                            (set-box! dispatches (add1 (unbox dispatches)))
                            (inner _))))
                      (run-veto-scenario! dir rec prompt)
                      ;; No pause persisted, so the fresh-session retry runs.
                      (check-equal? (unbox dispatches) 2 "below-budget retry must be preserved")
                      (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
                      (check-false (and reloaded (campaign-record-budget-pause reloaded))
                                   "below-budget attempts must not pause"))
                    (lambda () (delete-directory/files dir #:must-exist? #f))))))

(module+ test
  (void (run-tests retry-veto-suite)))
