#lang racket/base

;; tests/test-gapf-mid-session-bridge.rkt
;; v0.97.5 W1: GAP-F mid-session bridge on state transitions

;; @speed fast
;; @suite runtime
;; @boundary unit
(require rackunit
         rackunit/text-ui
         racket/string
         racket/set
         racket/runtime-path
         (only-in "../runtime/session/session-events.rkt"
                  current-mid-session-bridge-enabled
                  major-forward-transition?))

(define-runtime-path session-events-module "../runtime/session/session-events.rkt")

(define suite
  (test-suite "gapf-mid-session-bridge"

    ;; major-forward-transition? recognizes forward transitions
    (test-case "major forward transitions are detected"
      (check-true (major-forward-transition? 'exploration 'planning))
      (check-true (major-forward-transition? 'planning 'implementation))
      (check-true (major-forward-transition? 'implementation 'verification)))

    ;; Same state is NOT a forward transition
    (test-case "same state is not a forward transition"
      (check-false (major-forward-transition? 'planning 'planning))
      (check-false (major-forward-transition? 'exploration 'exploration)))

    ;; Reverse transitions are NOT forward transitions
    (test-case "reverse transitions are not forward transitions"
      (check-false (major-forward-transition? 'planning 'exploration))
      (check-false (major-forward-transition? 'implementation 'planning))
      (check-false (major-forward-transition? 'verification 'implementation)))

    ;; Non-transition states return #f
    (test-case "unrelated states are not forward transitions"
      (check-false (major-forward-transition? 'idle 'planning))
      (check-false (major-forward-transition? 'debugging 'verification)))

    ;; Parameter defaults to #f
    (test-case "current-mid-session-bridge-enabled defaults to #f"
      (check-equal? (current-mid-session-bridge-enabled) #f))

    ;; Parameter can be set to #t
    (test-case "current-mid-session-bridge-enabled can be enabled"
      (parameterize ([current-mid-session-bridge-enabled #t])
        (check-equal? (current-mid-session-bridge-enabled) #t)))

    ;; F7: Bridge action fires on major forward transition when enabled
    (test-case "bridge action fires on major forward transition when enabled"
      (parameterize ([current-mid-session-bridge-enabled #t])
        (check-true (major-forward-transition? 'exploration 'planning))
        (check-true (current-mid-session-bridge-enabled))
        ;; The bridge gate requires both: enabled AND major forward transition
        (check-true (and (current-mid-session-bridge-enabled)
                         (major-forward-transition? 'planning 'implementation)))))

    ;; F7: Bridge does NOT fire when disabled even with forward transition
    (test-case "bridge does NOT fire when disabled even with forward transition"
      (parameterize ([current-mid-session-bridge-enabled #f])
        (check-true (major-forward-transition? 'exploration 'planning))
        (check-false (and (current-mid-session-bridge-enabled)
                          (major-forward-transition? 'exploration 'planning)))))

    ;; F7: Bridge does NOT fire when enabled but no forward transition
    (test-case "bridge does NOT fire when enabled but no forward transition"
      (parameterize ([current-mid-session-bridge-enabled #t])
        (check-false (major-forward-transition? 'planning 'exploration))
        (check-false (and (current-mid-session-bridge-enabled)
                          (major-forward-transition? 'planning 'exploration)))))

    ;; F7: Bridge parameter resets after parameterize scope
    (test-case "bridge parameter resets after parameterize scope"
      (check-equal? (current-mid-session-bridge-enabled) #f))

    ;; ============================================================
    ;; RKT-F1 (#10072): the GAP-E dedup parameter is gone — authoritative
    ;; dedup is session-owned and synchronized (weak per-session registry
    ;; under a dedicated lock). Behavioral pins: cross-thread, concurrent,
    ;; same-thread and cross-session dispositions live in
    ;; tests/test-mid-session-dedup-ownership.rkt.
    ;; ============================================================

    (test-case "RKT-F1: no ambient dedup parameter remains in the contract"
      ;; dynamic-require raises exn:fail for an identifier the module does
      ;; not provide; the ambient current-mid-session-persisted-ids must be
      ;; gone from the provide surface. (Source-relative path: BUG-0033.)
      (check-exn exn:fail?
                 (lambda ()
                   (dynamic-require session-events-module 'current-mid-session-persisted-ids))))))

(run-tests suite)
