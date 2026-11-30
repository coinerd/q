#lang racket/base
;; @speed fast
;; @suite extensions
;; @covers extensions/gsd/go-orchestrator.rkt
;; @covers extensions/gsd/delivery-handoff.rkt
(require rackunit
         racket/file
         racket/format
         racket/string
         "../extensions/gsd/campaign-state.rkt"
         "../extensions/gsd/campaign-repository.rkt"
         "../extensions/gsd/delivery-handoff.rkt"
         "../extensions/gsd/delivery-journal.rkt"
         (only-in "helpers/private-fixture-templates.rkt" git-quiet! hermetic-identity!)
         (only-in "../extensions/gsd/wave-completion.rkt" load-outbox)
         (only-in "../extensions/gsd/go-orchestrator.rkt"
                  run-campaign!
                  campaign-result-status
                  campaign-result-message
                  make-campaign-request
                  register-campaign-request!
                  execute-campaign-token!
                  current-gsd-freshness-check
                  campaign-freshness)
         (only-in "../util/loop-result.rkt" make-loop-result)
         (only-in "../extensions/gsd/delivery-receipt.rkt"
                  current-gsd-remote-published
                  delivery-receipt-blocker
                  verify-campaign-delivery
                  committed-delivery-snapshot
                  verify-with-delivery-receipt
                  recover-legacy-delivery-receipt!
                  durable-receipt-head)
         "../extensions/gsd/delivery-coordinator.rkt")

(define (call-with-campaign count proc)
  (define dir (make-temporary-file "delivery-runtime-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (make-directory* (build-path dir ".planning/waves"))
     (call-with-output-file
      (build-path dir ".planning/PLAN.md")
      (lambda (out)
        (display "# Plan: Delivery test\n\n## Waves\n\n" out)
        (for ([i (in-range count)])
          (fprintf out "- [Inbox] W~a: Test → waves/W~a-test.md\n" i i)
          (display-to-file "# Test\n\nGoal: test\n\n## Verify\n\nraco test .\n"
                           (build-path dir ".planning/waves" (format "W~a-test.md" i))))))
     (define rec (migrate-campaign! dir))
     ;; Legacy plain-runner delivery fixture, not owned-red worktree execution.
     (set-campaign-record-execution-policy! rec #f)
     (persist-campaign! dir rec)
     (proc dir rec))
   (lambda () (delete-directory/files dir))))

(define (delivered base plan idx)
  (define journal (load-delivery-journal base plan idx))
  (define receipt (and journal (hash-ref journal 'receipt #f)))
  (define proof (hasheq 'status "delivered" 'plan-id plan 'wave idx 'merge-sha (make-string 40 #\a)))
  (if receipt
      (hash-set* proof
                 'delivery-head-sha
                 (hash-ref receipt 'head)
                 'delivery-branch
                 (hash-ref receipt 'branch)
                 'attempt-id
                 (hash-ref receipt 'attempt-id #f)
                 'attempt-fence
                 (hash-ref receipt 'attempt-fence #f)
                 'binding-generation
                 (length (hash-ref journal 'receipt-history '())))
      proof))
(define (pending _ _p _w)
  (hasheq 'status "delivery-pending" 'reason "implementation PR pending"))

;; An all-done campaign with a durable Verify receipt (used by C1 delivery-only
;; entry test below: /go must enter final delivery, never rerun implementation).
(define (done-record dir)
  (define rec (migrate-campaign! dir))
  ;; Legacy delivery-only fixture uses the shared checkout.
  (set-campaign-record-execution-policy! rec #f)
  (set-campaign-wave-status! (car (campaign-record-waves rec)) 'done)
  (set-campaign-wave-current-attempt! (car (campaign-record-waves rec))
                                      (campaign-attempt "attempt-1" 7 0))
  (set-campaign-fence-token! rec 7)
  (set-campaign-wave-delivery-branch! (car (campaign-record-waves rec)) "campaign/test")
  (set-campaign-wave-delivery-head-sha! (car (campaign-record-waves rec)) (make-string 40 #\a))
  (persist-campaign! dir rec)
  (record-delivery-receipt! dir
                            (campaign-plan-id rec)
                            0
                            (hasheq 'repo
                                    "git@github.com:example/q.git"
                                    'branch
                                    "campaign/test"
                                    'origin
                                    "https://github.com/example/q.git"
                                    'evidence
                                    "docs/reports/gsd-wave-evidence/a-w0.rktd"
                                    'head
                                    (make-string 40 #\a)
                                    'tree
                                    (make-string 40 #\b)
                                    'verified-at
                                    42
                                    'attempt-id
                                    "attempt-1"
                                    'attempt-fence
                                    7))
  (persist-delivery-handoff! dir
                             (campaign-plan-id rec)
                             (car (campaign-record-waves rec))
                             "fixture: delivered implementation parked for readback")
  rec)

(module+ test
  (test-case "shared-checkout Verify records the exact committed provenance without rerunning implementation"
    (call-with-campaign
     1
     (lambda (dir rec)
       (define repo (build-path dir "q"))
       (make-directory repo)
       (git-quiet! repo "init" "-q")
       (hermetic-identity! repo)
       (git-quiet! repo "checkout" "-b" "campaign/test")
       (git-quiet! repo "remote" "add" "origin" "https://github.com/example/q.git")
       (display-to-file "payload" (build-path repo "payload"))
       (git-quiet! repo "add" "payload")
       (git-quiet! repo "commit" "-qm" "verified implementation")
       (define runs 0)
       (parameterize ([current-gsd-remote-published (lambda (_repo _branch _head) #t)])
         (run-campaign! dir
                        rec
                        #:runner (lambda (_)
                                   (set! runs (add1 runs))
                                   'ok)
                        #:verifier (lambda (_) #t)
                        #:delivery-reader pending))
       (define journal (load-delivery-journal dir (campaign-plan-id rec) 0))
       (check-true (hash? journal))
       (check-equal? (hash-ref (hash-ref journal 'receipt) 'branch) "campaign/test")
       (parameterize ([current-gsd-remote-published (lambda (_repo _branch _head) #t)])
         (run-campaign! dir
                        rec
                        #:runner (lambda (_)
                                   (set! runs (add1 runs))
                                   'ok)
                        #:delivery-reader pending))
       (check-equal? runs 1)
       (define durable (load-campaign-record dir (campaign-plan-id rec)))
       (check-false (delivery-receipt-blocker journal
                                              durable
                                              (campaign-plan-id rec)
                                              0
                                              (campaign-fence-token durable)))
       (check-equal? journal (load-delivery-journal dir (campaign-plan-id rec) 0))
       (check-eq? (campaign-wave-status (car (campaign-record-waves durable))) 'awaiting-delivery)
       (check-equal? (load-outbox dir (campaign-plan-id rec)) '())
       ;; Delivered-shaped readback cannot substitute for terminal journal state.
       (check-eq? (campaign-result-status
                   (run-campaign! dir
                                  durable
                                  #:runner (lambda (_) (error 'test "verified implementation reran"))
                                  #:delivery-reader delivered))
                  'wave-blocked)
       ;; The injected reader represents authenticated controller readback in
       ;; this test. A journal stage alone cannot authorize completion.
       (update-delivery-journal! dir (campaign-plan-id rec) 0 (hasheq 'stage "delivered"))
       (define completed
         (run-campaign! dir
                        durable
                        #:runner (lambda (_) (error 'test "verified implementation reran"))
                        #:delivery-reader delivered))
       (check-eq? (campaign-result-status completed) 'campaign-complete)
       (check-equal? runs 1)
       (check-eq? (campaign-wave-status (car (campaign-record-waves
                                              (load-campaign-record dir (campaign-plan-id rec)))))
                  'done))))
  (test-case "unreceipted first wave stays blocked before successor even on delivered-shaped readback"
    (call-with-campaign
     2
     (lambda (dir rec)
       (define runs '())
       (define (runner idx)
         (set! runs (cons idx runs))
         'ok)
       (define stopped
         (run-campaign! dir rec #:runner runner #:verifier (lambda (_) #t) #:delivery-reader pending))
       (check-eq? (campaign-result-status stopped) 'wave-blocked)
       (check-equal? runs '(0))
       (define plan (campaign-plan-id rec))
       (define saved (load-campaign-record dir plan))
       (check-eq? (campaign-wave-status (car (campaign-record-waves saved))) 'awaiting-delivery)
       (define attempt-count (campaign-wave-attempt-count (car (campaign-record-waves saved))))
       (define resumed
         (run-campaign! dir
                        saved
                        #:runner runner
                        #:verifier (lambda (_) #t)
                        #:delivery-reader delivered))
       (check-eq? (campaign-result-status resumed) 'wave-blocked)
       (check-equal? runs '(0))
       (check-equal? attempt-count
                     (campaign-wave-attempt-count
                      (car (campaign-record-waves (load-campaign-record dir plan)))))
       (check-eq? (hash-ref (call-with-input-file (delivery-handoff-path dir plan 0) read) 'status)
                  'delivery-pending))))
  (test-case "unreceipted final wave cannot complete; resume never reruns or duplicates outbox"
    (call-with-campaign
     1
     (lambda (dir rec)
       (define count 0)
       (define (runner _)
         (set! count (add1 count))
         'ok)
       (check-eq?
        (campaign-result-status
         (run-campaign! dir rec #:runner runner #:verifier (lambda (_) #t) #:delivery-reader pending))
        'wave-blocked)
       (define plan (campaign-plan-id rec))
       (define ledger (file->bytes (delivery-handoff-path dir plan 0)))
       (define outbox (load-outbox dir plan))
       (check-eq?
        (campaign-result-status (run-campaign! dir rec #:runner runner #:delivery-reader pending))
        'wave-blocked)
       (check-equal? ledger (file->bytes (delivery-handoff-path dir plan 0)))
       (check-eq?
        (campaign-result-status (run-campaign! dir rec #:runner runner #:delivery-reader delivered))
        'wave-blocked)
       (check-equal? count 1)
       (check-equal? outbox (load-outbox dir plan)))))
  ;; ============================================================
  ;; B2b: injectable delivery-coordinator seam at the wave-blocked checkpoint
  ;; ============================================================
  (test-case "a coordinator claiming ok without durable progress cannot advance the loop"
    (call-with-campaign
     2
     (lambda (dir rec)
       (define runs '())
       (define ran-coordinator? #f)
       (define (runner idx)
         (set! runs (cons idx runs))
         'ok)
       (define blocked
         (run-campaign! dir rec #:runner runner #:verifier (lambda (_) #t) #:delivery-reader pending))
       (check-eq? (campaign-result-status blocked) 'wave-blocked)
       (check-equal? runs '(0))
       ;; Coordinator text and a delivered-shaped reader are insufficient:
       ;; no Verify receipt exists and no journal stage can advance.
       (define resumed
         (run-campaign! dir
                        rec
                        #:runner runner
                        #:verifier (lambda (_) #t)
                        #:delivery-reader (lambda (b p w)
                                            (if ran-coordinator?
                                                (delivered b p w)
                                                (pending b p w)))
                        #:delivery-coordinator (lambda (b p w)
                                                 (set! ran-coordinator? #t)
                                                 (delivery-outcome 'ok "advanced one stage"))))
       (check-eq? (campaign-result-status resumed) 'wave-blocked)
       (check-equal? runs '(0)))))
  ;; B2c: seeded-journal effect control. The fake-success variants are the
  ;; fabricated 'ok and 'review-infra-retry progress claims: both are
  ;; "success-like" to the coordinator but neither writes the durable journal.
  ;; The checkpoint must block, never advance, and produce ZERO effects — the
  ;; journal snapshot (stage + counters), the campaign attempt/fence, the
  ;; implementation runner and the completion outbox all stay unchanged.
  (test-case "fabricated ok/review-infra-retry progress without a journal write is blocked and inert"
    (for ([kind (in-list '(ok review-infra-retry))])
      (call-with-campaign
       1
       (lambda (dir rec)
         (define done (done-record dir))
         (define plan (campaign-plan-id done))
         ;; Seed a durable journal snapshot the coordinator never moves.
         (update-delivery-journal! dir plan 0 (hasheq 'stage "implementation-review"))
         (define record-before (load-campaign-record dir plan))
         (define wave-before (car (campaign-record-waves record-before)))
         (define journal-before (load-delivery-journal dir plan 0))
         (check-equal? (hash-ref journal-before 'stage #f) "implementation-review")
         (define runs 0)
         (define coordinator-calls 0)
         ;; Snapshot the completion outbox AT the checkpoint: pass-start
         ;; reconciliation may legitimately backfill an already-done wave, but
         ;; the fabricated success below must add nothing after it.
         (define outbox-at-checkpoint #f)
         (define result
           (run-campaign! dir
                          done
                          #:runner (lambda (_)
                                     (set! runs (add1 runs))
                                     'ok)
                          #:verifier (lambda (_) #t)
                          #:delivery-reader (lambda (b p w) (pending b p w))
                          #:delivery-coordinator
                          (lambda (b p w)
                            (set! coordinator-calls (add1 coordinator-calls))
                            (cond
                              [(= coordinator-calls 1)
                               (set! outbox-at-checkpoint (load-outbox b p))
                               (delivery-outcome
                                kind
                                "fabricated progress: nothing durable moved")]
                              [else
                               ;; A second visit means the fabricated success was
                               ;; wrongly treated as an advance (an on-advance
                               ;; re-entry). Stop the pass so the assertion fails
                               ;; instead of spinning forever.
                               (delivery-outcome 'blocked "unexpected checkpoint re-entry")]))))
         ;; Blocked, and the loop did not re-enter the checkpoint (an
         ;; 'advance would have continued the pass instead of stopping).
         (check-eq? (campaign-result-status result) 'wave-blocked)
         (check-equal? coordinator-calls 1 "no on-advance re-entry")
         (check-equal? runs 0 "no implementation rerun")
         ;; The durable journal is byte-identical: no stage and no counter moved.
         (define journal-after (load-delivery-journal dir plan 0))
         (check-equal? journal-after journal-before)
         (check-equal? (hash-ref journal-after 'stage #f) "implementation-review")
         (check-equal? (hash-ref journal-after 'review-infra-count #f)
                       (hash-ref journal-before 'review-infra-count #f))
         (check-equal? (hash-ref journal-after 'model-calls #f)
                       (hash-ref journal-before 'model-calls #f))
         ;; The same attempt/fence is still live and the campaign is not cancelled.
         (define record-after (load-campaign-record dir plan))
         (define wave-after (car (campaign-record-waves record-after)))
         (check-equal? (campaign-wave-current-attempt wave-after)
                       (campaign-wave-current-attempt wave-before))
         (check-equal? (campaign-fence-token record-after)
                       (campaign-fence-token record-before))
         (check-false (campaign-record-cancellation record-after))
         ;; No completion outbox effect after the checkpoint.
         (check-true (list? outbox-at-checkpoint))
         (check-equal? (load-outbox dir plan) outbox-at-checkpoint)))))
  (test-case "typed coordinator stops return typed wave-blocked without advancing"
    (for ([kind (in-list '(awaiting-review retryable blocked))])
      (call-with-campaign 1
                          (lambda (dir rec)
                            (define runs 0)
                            (define result
                              (run-campaign! dir
                                             rec
                                             #:runner (lambda (_)
                                                        (set! runs (add1 runs))
                                                        'ok)
                                             #:verifier (lambda (_) #t)
                                             #:delivery-reader pending
                                             #:delivery-coordinator
                                             (lambda (b p w) (delivery-outcome kind "reason"))))
                            (check-eq? (campaign-result-status result) 'wave-blocked)
                            (check-equal? runs 1)
                            (check-equal? (campaign-result-message result) "reason")))))
  (test-case "coordinator claiming delivered without readback proof is fail-closed"
    (call-with-campaign
     1
     (lambda (dir rec)
       (define result
         (run-campaign! dir
                        rec
                        #:runner (lambda (_) 'ok)
                        #:verifier (lambda (_) #t)
                        #:delivery-reader pending
                        #:delivery-coordinator
                        (lambda (b p w) (delivery-outcome 'delivered "already delivered"))))
       (check-eq? (campaign-result-status result) 'wave-blocked)
       (check-false (string-contains? (campaign-result-message result) "already delivered")))))
  (test-case "all implementation waves done: /go enters final delivery and completes without any rerun"
    (call-with-campaign
     1
     (lambda (dir rec)
       (define rec-done (done-record dir))
       (define plan (campaign-plan-id rec-done))
       ;; All waves done; readback pending on first check, delivered after
       ;; the coordinator's single ok step. The campaign must complete via
       ;; delivery with the implementation runner NEVER invoked again.
       (define runs 0)
       (define coordinated? #f)
       (define result
         (run-campaign! dir
                        rec-done
                        #:runner (lambda (_)
                                   (set! runs (add1 runs))
                                   'ok)
                        #:verifier (lambda (_) #t)
                        #:delivery-reader (lambda (b p w)
                                            (if coordinated?
                                                (delivered b p w)
                                                (pending b p w)))
                        #:delivery-coordinator
                        (lambda (b p w)
                          (update-delivery-journal! b p w (hasheq 'stage "delivered"))
                          (set! coordinated? #t)
                          (delivery-outcome 'ok "delivery advanced"))))
       (check-eq? (campaign-result-status result) 'campaign-complete)
       (check-equal? runs 0)
       (check-true coordinated?))))
  (test-case "no coordinator wired preserves the block-only wave-blocked behavior"
    (call-with-campaign 1
                        (lambda (dir rec)
                          (define result
                            (run-campaign! dir
                                           rec
                                           #:runner (lambda (_) 'ok)
                                           #:verifier (lambda (_) #t)
                                           #:delivery-reader pending))
                          (check-eq? (campaign-result-status result) 'wave-blocked)
                          (check-true (string? (campaign-result-message result))))))
  (test-case "delivery pending message is distinct from implementation failure with handoff + action hint"
    (call-with-campaign 1
                        (lambda (dir rec)
                          (void (run-campaign! dir
                                               rec
                                               #:runner (lambda (_) 'ok)
                                               #:verifier (lambda (_) #t)
                                               #:delivery-reader pending))
                          (define plan (campaign-plan-id rec))
                          (define w (car (campaign-record-waves (load-campaign-record dir plan))))
                          (define message
                            (pending-delivery-message dir plan (cons w "implementation PR pending")))
                          (check-true (string-contains? message "verified; delivery pending:"))
                          (check-true (string-contains? message "Coordinator handoff:"))
                          (check-true (string-contains? message "delivery pending"))
                          (check-false (string-contains? message "FAILED")))))
  (test-case "wrong campaign/wave or missing/short SHA cannot satisfy final delivery"
    (for ([mutate (in-list (list (lambda (p) (hash-set p 'plan-id (make-string 64 #\b)))
                                 (lambda (p) (hash-set p 'wave 9))
                                 (lambda (p) (hash-set p 'merge-sha "abc"))
                                 (lambda (p) (hash-remove p 'merge-sha))))])
      (call-with-campaign 1
                          (lambda (dir rec)
                            (define result
                              (run-campaign! dir
                                             rec
                                             #:runner (lambda (_) 'ok)
                                             #:verifier (lambda (_) #t)
                                             #:delivery-reader
                                             (lambda (b p w) (mutate (delivered b p w)))))
                            (check-eq? (campaign-result-status result) 'wave-blocked)))))
  (test-case "cancellation/fence replacement during authenticated readback wins over completion"
    (for ([kind '(cancel fence disappear)])
      (call-with-campaign
       1
       (lambda (dir rec)
         (define result
           (run-campaign!
            dir
            rec
            #:runner (lambda (_) 'ok)
            #:verifier (lambda (_) #t)
            #:delivery-reader
            (lambda (b p w)
              (define current (load-campaign-record b p))
              (case kind
                [(cancel)
                 (set-campaign-cancellation! current (make-campaign-cancellation "stop" 1))
                 (persist-campaign! b current)]
                [(fence)
                 (set-campaign-fence-token! current (add1 (campaign-fence-token current)))
                 (persist-campaign! b current)]
                [(disappear)
                 (delete-file (build-path b ".planning/campaigns" (string-append p ".rktd")))])
              (delivered b p w))))
         (check-eq? (campaign-result-status result) 'wave-cancelled)))))
  (test-case "a later runner mutation invalidates prior loop's cached synchronized proof"
    (call-with-campaign 2
                        (lambda (dir rec)
                          (define valid? #t)
                          (define result
                            (run-campaign! dir
                                           rec
                                           #:verifier (lambda (_) #t)
                                           #:runner (lambda (idx)
                                                      (when (= idx 1)
                                                        (set! valid? #f))
                                                      'ok)
                                           #:delivery-reader (lambda (b p w)
                                                               (if valid?
                                                                   (delivered b p w)
                                                                   (pending b p w)))))
                          (check-eq? (campaign-result-status result) 'wave-blocked))))
  (test-case "handoff path rejects symlink ancestors and invalid wave indices"
    (define dir (make-temporary-file "handoff-links-~a" 'directory))
    (dynamic-wind
     void
     (lambda ()
       (check-exn exn:fail? (lambda () (delivery-handoff-path dir (make-string 64 #\a) "../escape")))
       (make-directory* (build-path dir "outside"))
       (make-file-or-directory-link (build-path dir "outside") (build-path dir ".planning"))
       (check-exn exn:fail? (lambda () (delivery-handoff-path dir (make-string 64 #\a) 0))))
     (lambda () (delete-directory/files dir))))
  (test-case "delivery-coordinator survives the registry token path (TUI/SDK fresh session)"
    ;; The /go-wired coordinator is carried ON the campaign request (8th
    ;; field); the token path used by TUI and the SDK must not drop it. The
    ;; coordinator actually invoked by the checkpoint proves the round trip
    ;; and its typed blocker surfaces as the campaign result.
    (call-with-campaign
     1
     (lambda (dir rec)
       (define done (done-record dir))
       (define invoked 0)
       (define request
         (make-campaign-request dir
                                done
                                (lambda (_) "W0")
                                (lambda (_) #t)
                                #:delivery-reader (lambda (b p w) (pending b p w))
                                #:delivery-coordinator
                                (lambda (b p w)
                                  (set! invoked (add1 invoked))
                                  (delivery-outcome 'blocked
                                                    "token-path coordinator saw the checkpoint"))))
       (define token (register-campaign-request! request))
       (define result
         (parameterize ([current-gsd-freshness-check
                         (lambda (_) (campaign-freshness "1.00.30" "1.00.30" "0" #f #f))])
           (execute-campaign-token! token
                                    (lambda (prompt)
                                      (values 'session (make-loop-result '() 'completed (hasheq)))))))
       (check-true (positive? invoked))
       (check-eq? (campaign-result-status result) 'wave-blocked)
       (check-true (string-contains? (campaign-result-message result)
                                     "token-path coordinator saw the checkpoint")))))
  (test-case "cancelled campaign exits wave-cancelled without coordinator delivery"
    ;; W3: the pure campaign decision returns `cancel` for a pre-cancelled
    ;; record before any authenticated readback or lane effect, so the
    ;; coordinator is never reached and cannot fabricate delivery. The
    ;; cancellation fact is re-read from durable state, never inferred from
    ;; message text. This test pins the top-level early-exit + no-coordinator-run.
    (call-with-campaign 1
                        (lambda (dir rec)
                          (define done (done-record dir))
                          (define plan (campaign-plan-id done))
                          (define cancelled (load-campaign-record dir plan))
                          (set-campaign-cancellation! cancelled (make-campaign-cancellation "stop" 1))
                          (persist-campaign! dir cancelled)
                          (define result
                            (run-campaign! dir
                                           done
                                           #:runner (lambda (_) 'ok)
                                           #:verifier (lambda (_) #t)
                                           #:delivery-reader (lambda (b p w) (pending b p w))
                                           #:delivery-coordinator
                                           (lambda (b p w) (delivery-outcome 'ok "must never run"))))
                          (check-eq? (campaign-result-status result) 'wave-cancelled)))))
