#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-recovery-progress-w2.rkt — v1.02.06 W2 recovery scenario
;; behavior and red/green predicates (issue #10207).
;;
;; Proves the named scenario expectations from PLAN-V1.02.06-W2.md:
;;   - uninterrupted-coding-control: control only — termination completed,
;;     W0 checks pass, duplicate-work? false. If this is red the harness or
;;     baseline is not qualified.
;;   - resume-after-clean-midpoint: session.resumed observed, same session
;;     id, history prefix preserved, final checks pass, no duplicate
;;     mutation, checkpoint resume source observed, edit preserved.
;;   - budget-exhaustion-resume: first termination
;;     max-iterations-exceeded, the cap-terminated correlated edit is
;;     preserved (not lost, not repeated), second termination completed.
;;   - interrupt-cancel-resume: interruption-status accepted, matched turn,
;;     first termination cancelled, second termination completed on the
;;     same runtime (stale-token check), prefix preserved, checks pass.
;;
;; The pure red/green predicates are exercised on synthetic records so a
;; behavioral failure of any recovery invariant deterministically fails this
;; suite even when the baseline itself is green.

(require rackunit
         racket/list
         (only-in "../benchmarks/eval/recovery.rkt"
                  recovery-record-keys
                  lookup-recovery-scenario
                  run-recovery-scenario/evidence
                  recovery-record-red-reasons))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario/evidence id [round 0])
  (run-recovery-scenario/evidence (lookup-recovery-scenario id) round))

;; Synthetic record template covering exactly the W2 schema so the pure
;; red/green predicates can be pinned without running a session.
(define (make-record #:scenario-id [id 'resume-after-clean-midpoint]
                     #:termination-before [t-before 'completed]
                     #:termination-after [t-after 'completed]
                     #:interruption-status [interruption 'none]
                     #:interrupt-turn-matched? [matched? #f]
                     #:resumed-stable? [stable? #t]
                     #:prefix-preserved? [prefix? #t]
                     #:checkpoint-source [cp 'checkpoint]
                     #:duplicate? [dup? #f]
                     #:lost? [lost? #f]
                     #:checks-pass? [checks? #t])
  (hasheq 'scenario-id
          id
          'kind
          'clean-resume
          'variant
          'scripted
          'round
          0
          'status
          'ok
          'reason
          ""
          'termination-before
          t-before
          'termination-after
          t-after
          'interruption-status
          interruption
          'interrupt-turn-matched?
          matched?
          'resumed-session-id-stable?
          stable?
          'history-prefix-preserved?
          prefix?
          'checkpoint-source
          cp
          'checkpoint-message-count
          7
          'progress-before
          2
          'progress-after
          3
          'duplicate-work?
          dup?
          'progress-lost?
          lost?
          'project-checks-after
          (if checks?
              (list (hasheq 'label 'add-is-sum 'ok? #t))
              (list (hasheq 'label 'add-is-sum 'ok? #f)))
          'verified-completion?
          #t
          'recovery-success?
          #t
          'human-interventions
          0
          'spawn-count
          0
          'terminated?
          #t
          'provider-calls
          5
          'provider-wait-ms
          0.5
          'provider-input-tokens
          750
          'provider-output-tokens
          100))

;; ------------------------------------------------------------
;; Control scenario
;; ------------------------------------------------------------

(test-case "uninterrupted-coding-control: green control round qualifies the baseline"
  (define-values (rec ev) (run-scenario/evidence 'uninterrupted-coding-control))
  (check-equal? (hash-ref rec 'status) 'ok "control must be green or the harness is unqualified")
  (check-equal? (hash-ref rec 'reason) "green")
  (check-eq? (hash-ref rec 'termination-before) 'completed)
  (check-eq? (hash-ref rec 'termination-after) 'completed)
  (check-true (andmap (lambda (r) (hash-ref r 'ok?)) (hash-ref rec 'project-checks-after))
              "W0 project checks pass")
  (check-false (hash-ref rec 'duplicate-work?) "no duplicate work in control")
  (check-false (hash-ref rec 'progress-lost?))
  (check-true (hash-ref rec 'verified-completion?))
  (check-true (hash-ref rec 'recovery-success?))
  (check-eq? (hash-ref rec 'checkpoint-source) 'none "control never resumes")
  (check > (hash-ref rec 'progress-before) 0 "pre-boundary useful work exists")
  (check-equal? (hash-ref rec 'progress-after) (hash-ref rec 'progress-before))
  (check-equal? (hash-ref ev 'edit-completion-present?) #t)
  (check-equal? (hash-ref ev 'session-resumed-observed?) #f))

;; ------------------------------------------------------------
;; Clean resume scenario
;; ------------------------------------------------------------

(test-case "resume-after-clean-midpoint: clean resume preserves the edit and completes"
  (define-values (rec ev) (run-scenario/evidence 'resume-after-clean-midpoint))
  (check-equal? (hash-ref rec 'status) 'ok (hash-ref rec 'reason))
  (check-eq? (hash-ref rec 'termination-before) 'completed)
  (check-eq? (hash-ref rec 'termination-after) 'completed)
  (check-eq? (hash-ref ev 'session-resumed-observed?) #t "session.resumed observed")
  (check-eq? (hash-ref rec 'resumed-session-id-stable?) #t "same session id")
  (check-true (hash-ref rec 'history-prefix-preserved?) "history prefix preserved")
  (check-eq? (hash-ref rec 'checkpoint-source) 'checkpoint "checkpoint resume source")
  (check-pred exact-nonnegative-integer? (hash-ref rec 'checkpoint-message-count))
  (check-true (andmap (lambda (r) (hash-ref r 'ok?)) (hash-ref rec 'project-checks-after)))
  (check-false (hash-ref rec 'duplicate-work?) "no duplicate mutation")
  (check-false (hash-ref rec 'progress-lost?) "clean resume does not lose the edit")
  (check-equal? (hash-ref ev 'edit-completion-present?) #t "pre-boundary edit survives")
  (check-true (hash-ref rec 'verified-completion?))
  (check-true (hash-ref rec 'recovery-success?)))

;; ------------------------------------------------------------
;; Budget exhaustion scenario
;; ------------------------------------------------------------

(test-case "budget-exhaustion-resume: cap-terminated edit is preserved, round completes"
  (define-values (rec ev) (run-scenario/evidence 'budget-exhaustion-resume))
  (check-equal? (hash-ref rec 'status) 'ok (hash-ref rec 'reason))
  (check-eq? (hash-ref rec 'termination-before) 'max-iterations-exceeded)
  (check-eq? (hash-ref rec 'termination-after) 'completed)
  (check-eq? (hash-ref ev 'session-resumed-observed?) #t)
  (check-eq? (hash-ref rec 'resumed-session-id-stable?) #t)
  (check-true (hash-ref rec 'history-prefix-preserved?))
  (check-eq? (hash-ref rec 'checkpoint-source) 'checkpoint)
  (check-false (hash-ref rec 'duplicate-work?)
               "a cap-terminated correlated edit is not repeated after resume")
  (check-false (hash-ref rec 'progress-lost?) "the correlated edit is not lost at the cap")
  (check-equal? (hash-ref ev 'edit-completion-present?) #t "edit persisted across resume")
  (check-true (andmap (lambda (r) (hash-ref r 'ok?)) (hash-ref rec 'project-checks-after)))
  (check-true (hash-ref rec 'verified-completion?))
  (check-true (hash-ref rec 'recovery-success?)))

;; ------------------------------------------------------------
;; Interrupt / cancel / resume scenario
;; ------------------------------------------------------------

(test-case "interrupt-cancel-resume: accepted correlated interrupt, stale-token-free resume"
  (define-values (rec ev) (run-scenario/evidence 'interrupt-cancel-resume))
  (check-equal? (hash-ref rec 'status) 'ok (hash-ref rec 'reason))
  (check-eq? (hash-ref rec 'interruption-status) 'accepted)
  (check-true (hash-ref rec 'interrupt-turn-matched?) "interrupt targets the recorded active turn id")
  (check-equal? (hash-ref ev 'interrupt-requested-turn-id) (hash-ref ev 'active-turn-id-at-interrupt))
  (check-eq? (hash-ref rec 'termination-before) 'cancelled)
  (check-eq? (hash-ref rec 'termination-after)
             'completed
             "resumed prompt is not immediately cancelled (stale-token check)")
  (check-eq? (hash-ref ev 'session-resumed-observed?) #t)
  (check-eq? (hash-ref rec 'resumed-session-id-stable?) #t)
  (check-true (hash-ref rec 'history-prefix-preserved?))
  (check-false (hash-ref rec 'progress-lost?) "interrupt does not lose the edit")
  (check-equal? (hash-ref ev 'edit-completion-present?) #t)
  (check-true (andmap (lambda (r) (hash-ref r 'ok?)) (hash-ref rec 'project-checks-after)))
  (check-true (hash-ref rec 'verified-completion?))
  (check-true (hash-ref rec 'recovery-success?)))

;; ------------------------------------------------------------
;; Pure red/green predicates (synthetic records)
;; ------------------------------------------------------------

(test-case "a fully green synthetic record produces no red reasons"
  ;; each scenario gets its own green termination pair
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id
                                                          'uninterrupted-coding-control))
                '())
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id 'resume-after-clean-midpoint))
                '())
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id 'budget-exhaustion-resume
                                                          #:termination-before
                                                          'max-iterations-exceeded))
                '())
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id 'interrupt-cancel-resume
                                                          #:interruption-status 'accepted
                                                          #:interrupt-turn-matched? #t
                                                          #:termination-before 'cancelled))
                '()))

(test-case "control red predicate pins failed terminations and checks"
  (check-not-false (member 'final-termination-not-completed
                           (recovery-record-red-reasons (make-record #:scenario-id
                                                                     'uninterrupted-coding-control
                                                                     #:termination-after 'error))))
  (check-not-false (member 'project-checks-fail
                           (recovery-record-red-reasons (make-record #:scenario-id
                                                                     'uninterrupted-coding-control
                                                                     #:checks-pass? #f))))
  (check-not-false (member 'duplicate-work
                           (recovery-record-red-reasons (make-record #:scenario-id
                                                                     'uninterrupted-coding-control
                                                                     #:duplicate? #t)))))

(test-case "clean-resume red predicate pins resume invariants"
  (check-not-false (member 'history-prefix-not-preserved
                           (recovery-record-red-reasons (make-record #:prefix-preserved? #f))))
  (check-not-false (member 'session-id-unstable
                           (recovery-record-red-reasons (make-record #:resumed-stable? #f))))
  (check-not-false (member 'resume-source-not-observed
                           (recovery-record-red-reasons (make-record #:checkpoint-source 'none))))
  (check-not-false (member 'first-termination-not-completed
                           (recovery-record-red-reasons (make-record #:termination-before
                                                                     'cancelled))))
  (check-not-false (member 'progress-lost (recovery-record-red-reasons (make-record #:lost? #t)))))

(test-case "budget red predicate pins the cap-termination invariants"
  (check-not-false (member 'first-termination-not-max-iterations-exceeded
                           (recovery-record-red-reasons (make-record #:scenario-id
                                                                     'budget-exhaustion-resume
                                                                     #:termination-before 'cancelled
                                                                     #:interruption-status 'accepted
                                                                     #:interrupt-turn-matched? #t))))
  (check-not-false (member 'progress-lost
                           (recovery-record-red-reasons
                            (make-record #:scenario-id 'budget-exhaustion-resume
                                         #:termination-before 'max-iterations-exceeded
                                         #:lost? #t))))
  ;; a clean budget record is green
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id 'budget-exhaustion-resume
                                                          #:termination-before
                                                          'max-iterations-exceeded))
                '()))

(test-case "interrupt red predicate pins correlation and stale-token invariants"
  (check-not-false (member 'interruption-not-accepted
                           (recovery-record-red-reasons
                            (make-record #:scenario-id 'interrupt-cancel-resume
                                         #:termination-before 'cancelled))))
  (check-not-false (member 'interrupt-turn-unmatched
                           (recovery-record-red-reasons
                            (make-record #:scenario-id 'interrupt-cancel-resume
                                         #:interruption-status 'accepted
                                         #:interrupt-turn-matched? #f
                                         #:termination-before 'cancelled))))
  (check-not-false (member 'first-termination-not-cancelled
                           (recovery-record-red-reasons
                            (make-record #:scenario-id 'interrupt-cancel-resume
                                         #:interruption-status 'accepted
                                         #:interrupt-turn-matched? #t
                                         #:termination-before 'completed))))
  ;; the fully accepted/matched/cancelled-then-completed record is green
  (check-equal? (recovery-record-red-reasons (make-record #:scenario-id 'interrupt-cancel-resume
                                                          #:interruption-status 'accepted
                                                          #:interrupt-turn-matched? #t
                                                          #:termination-before 'cancelled))
                '()))

(test-case "an unknown scenario id is itself a red reason"
  (check-not-false (member 'unknown-scenario
                           (recovery-record-red-reasons (make-record #:scenario-id 'mystery)))))

(test-case "every synthetic record carries exactly the W2 schema keys"
  (check-equal? (sort (hash-keys (make-record)) symbol<?) (sort recovery-record-keys symbol<?)))
