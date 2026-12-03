#lang racket/base

;; tests/test-gsd-durable-cancel-callback.rkt — Audit-Fixture GSD-F2-N2 (#10099)
;; @covers extensions/gsd/go-orchestrator.rkt
;; @covers extensions/gsd/system-adapters.rkt
;;
;; @suite gsd
;; @speed fast
;; @boundary integration
;;
;; The production /go cancellation surface builds a wave-runner port whose
;; cancel-requested? callback must be (-> boolean?).  The callback reloads the
;; durable campaign record from disk; a REAL persisted cancellation record is a
;; campaign-cancellation STRUCT (its fields are a string reason and an exact
;; integer timestamp), not a boolean.  Returning that struct violated the
;; boolean-range port contract on the FIRST poll after the timeout worker had
;; been spawned, so the cancellation never reached stop-runner!: no cancel! was
;; invoked, the worker was not retired, and the exception escaped the campaign.
;; The test below persists the cancellation from inside the spawned worker,
;; then checks the boolean-normalized production boundary: bounded retirement,
;; exactly one prompt dispatch, no verifier/completion after cancellation, and
;; an uncancelled control that still runs through the #f path.

(require json
         rackunit
         rackunit/text-ui
         racket/file
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../util/version.rkt" q-version)
         (only-in "../extensions/gsd/campaign-state.rkt"
                  campaign-plan-id
                  migrate-campaign!
                  campaign-record-cancellation
                  campaign-cancellation?
                  make-campaign-cancellation
                  set-campaign-cancellation!
                  campaign-record-waves
                  campaign-wave-status
                  set-campaign-record-execution-policy!)
         (only-in "../extensions/gsd/campaign-repository.rkt"
                  persist-campaign!
                  load-campaign-record)
         (only-in "../extensions/gsd/campaign-request.rkt" make-campaign-request)
         (only-in "../extensions/gsd/freshness.rkt"
                  campaign-freshness
                  current-gsd-freshness-check)
         (only-in "../extensions/gsd/campaign-result.rkt" campaign-result-status)
         (only-in "../extensions/gsd/policy.rkt"
                  current-gsd-wave-timeout-seconds
                  current-gsd-wave-timeout-retries)
         (only-in "../extensions/gsd/system-adapters.rkt" current-gsd-timeout-wait)
         (only-in "../extensions/gsd/go-orchestrator.rkt"
                  execute-campaign-request!
                  current-gsd-wave-cancel!))

(define fresh-f
  ;; running == checkout == q-version: derived, never a hard-coded literal.
  (campaign-freshness q-version q-version "origin-head-fixture" #f #f))

(define (make-tmp-campaign-dir)
  (define dir (make-temporary-file "gsd-cancel-callback-~a" 'directory))
  (make-directory* (build-path dir ".planning" "waves"))
  (call-with-output-file (build-path dir ".planning" "PLAN.md")
                         (lambda (out)
                           (display "# Plan: Cancel callback\n\n## Waves\n\n" out)
                           (display "- [Inbox] W0: Wave 0 → waves/W0-wave.md\n" out))
                         #:exists 'truncate)
  (call-with-output-file (build-path dir ".planning" "waves" "W0-wave.md")
                         (lambda (out)
                           (display "# Wave 0\n\nGoal: wave 0\n\n## Verify\n\nraco test .\n" out))
                         #:exists 'truncate)
  dir)

(define (seed-campaign! dir)
  (define rec (migrate-campaign! dir))
  ;; Ordinary (non-owned) wave lane: owned lanes require an author/fence
  ;; worktree fixture that is irrelevant to the cancellation port boundary.
  (set-campaign-record-execution-policy! rec #f)
  (persist-campaign! dir rec)
  rec)

;; Cap the shared timeout seam so the bounded grace period stays fast. The
;; production adapter/callback wiring is unchanged; only clock/wait values move.
(define (run-request! request prompt-fn cancel!)
  (parameterize ([current-gsd-freshness-check (lambda (_) fresh-f)]
                 [current-gsd-wave-timeout-seconds 5]
                 [current-gsd-wave-timeout-retries 0]
                 [current-gsd-timeout-wait
                  (lambda (evt secs) (sync/timeout (min 0.01 secs) evt))]
                 [current-gsd-wave-cancel! cancel!])
    (execute-campaign-request! request prompt-fn)))

;; The real durable fixture: a loaded record, one campaign-cancellation struct,
;; and a disk round-trip before the callback reloads it. No synthetic boolean.
(define (persist-real-cancellation! dir rec)
  (define live (or (load-campaign-record dir (campaign-plan-id rec)) rec))
  (set-campaign-cancellation! live (make-campaign-cancellation "operator" 12345))
  (persist-campaign! dir live)
  (load-campaign-record dir (campaign-plan-id rec)))

(define (wait-for-retirement! worker)
  ;; Bound the check without a raw sleep: the wait-audit stays untouched.
  (let loop ([attempts 0])
    (or (thread-dead? worker)
        (and (< attempts 100)
             (begin
               (sync/timeout 0.01 (thread-dead-evt worker))
               (loop (add1 attempts)))))))

(define durable-cancel-suite
  (test-suite "GSD-F2-N2: durable cancellation normalizes at the runner port"

    (test-case "real persisted cancellation after worker spawn retires the worker once"
      (define dir (make-tmp-campaign-dir))
      (dynamic-wind
       void
       (lambda ()
         (define rec (seed-campaign! dir))
         (define started (make-semaphore 0))
         (define release (make-semaphore 0))
         (define prompts (box 0))
         (define verifications (box 0))
         (define cancels (box 0))
         (define worker-box (box #f))
         (define persisted-box (box #f))
         (define request
           (make-campaign-request dir
                                  rec
                                  (lambda (_) "W0")
                                  (lambda (_)
                                    (set-box! verifications (add1 (unbox verifications)))
                                    #t)))
         (define prompt
           (lambda (_)
             (set-box! prompts (add1 (unbox prompts)))
             (set-box! worker-box (current-thread))
             ;; Cancellation lands only AFTER run-wave-with-timeout spawned
             ;; this worker; the callback's next poll reloads it from disk.
             (set-box! persisted-box
                       (campaign-cancellation?
                        (campaign-record-cancellation
                         (persist-real-cancellation! dir rec))))
             (semaphore-post started)
             (sync release)
             (make-loop-result '() 'completed (hasheq))))
         (define cancel!
           (lambda ()
             (set-box! cancels (add1 (unbox cancels)))
             (semaphore-post release)))
         (define result (run-request! request prompt cancel!))
         (check-true (unbox persisted-box) "fixture must persist a real cancellation record")
         (check-equal? (unbox prompts) 1 "no re-dispatch after durable cancellation")
         (check-equal? (unbox cancels) 1 "the worker must be cancelled exactly once")
         (check-equal? (unbox verifications) 0 "cancelled work must never be verified")
         (check-eq? (campaign-result-status result) 'wave-cancelled)
         (check-not-false (unbox worker-box) "the timeout worker must have been spawned")
         (check-true (wait-for-retirement! (unbox worker-box))
                     "cancelled worker must be retired in bounded time")
         (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
         (check-true (and reloaded
                          (campaign-cancellation?
                           (campaign-record-cancellation reloaded))))
         (define wave (and reloaded (car (campaign-record-waves reloaded))))
         (check-not-false wave)
         (when wave
           (check-eq? (campaign-wave-status wave) 'interrupted)))
       (lambda () (delete-directory/files dir #:must-exist? #f))))

    (test-case "uncancelled control keeps the boolean #f path and runs once"
      (define dir (make-tmp-campaign-dir))
      (dynamic-wind
       void
       (lambda ()
         (define rec (seed-campaign! dir))
         (define prompts (box 0))
         (define verifications (box 0))
         (define cancels (box 0))
         (define request
           (make-campaign-request dir
                                  rec
                                  (lambda (_) "W0")
                                  (lambda (_)
                                    (set-box! verifications (add1 (unbox verifications)))
                                    #t)))
         (define prompt
           (lambda (_)
             (set-box! prompts (add1 (unbox prompts)))
             (make-loop-result '() 'completed (hasheq))))
         (define cancel! (lambda () (set-box! cancels (add1 (unbox cancels)))))
         (define result (run-request! request prompt cancel!))
         (check-equal? (unbox prompts) 1)
         (check-equal? (unbox cancels) 0 "absent cancellation must not cancel the worker")
         (check-equal? (unbox verifications) 1)
         (check-not-eq? (campaign-result-status result) 'error)
         (define reloaded (load-campaign-record dir (campaign-plan-id rec)))
         (check-false (and reloaded (campaign-record-cancellation reloaded))))
       (lambda () (delete-directory/files dir #:must-exist? #f))))))

(module+ test
  (void (run-tests durable-cancel-suite)))
