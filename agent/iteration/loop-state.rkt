#lang typed/racket

;; agent/iteration/loop-state.rkt — loop state structs
;;
;; v0.29.5 W2: Removed parameter indirection and lazy-require.
;; v0.29.16 W0: Introduced loop-infra and loop-counters structs.
;; v0.30.2 W0: Migrated to Typed Racket (TR beachhead).
;; v0.33.0 W3: Removed dead DI resolve functions (RA-06).
;;
;; TR BOUNDARY:
;; This is a #lang typed/racket module. Untyped consumers receive
;; auto-generated contracts from TR boundary system.
;; Opaque types (EventBus, ToolRegistry, ExtRegistry, CancellationToken)
;; are defined via #:opaque to avoid any-wrap/c issues with TR boundaries.

;; loop-infra
(provide loop-infra
         loop-infra?
         loop-infra-ctx
         loop-infra-ext-reg
         loop-infra-reg
         loop-infra-bus
         loop-infra-session-id
         loop-infra-log-path
         loop-infra-token
         ;; loop-counters
         loop-counters
         loop-counters?
         loop-counters-iteration
         loop-counters-consecutive-tool-count
         loop-counters-seen-paths
         loop-counters-edited-paths
         loop-counters-intent-retry-count
         loop-counters-consecutive-error-count
         loop-counters-recent-tool-names
         loop-counters-explore-count
         loop-counters-implement-count
         loop-counters-stall-retry-count
         loop-counters-recent-error-classes
         loop-counters-last-corrected-error-class
         ;; iteration-snapshot
         iteration-snapshot
         iteration-snapshot?
         iteration-snapshot-counters
         iteration-snapshot-ws
         iteration-snapshot-config
         iteration-snapshot-sess
         iteration-snapshot-max-iterations
         iteration-snapshot-max-iterations-hard
         make-initial-counters)

;; ── Opaque types for untyped struct values ────────────────────
;; These avoid TR's any-wrap/c failure with opaque structs.

;; W6: the context list is a list of messages, not arbitrary Any. An opaque
;; predicate avoids TR deep-wrapping every message on every struct-copy and
;; accessor call along the long-session hot path.
(require/typed "../../util/message/message.rkt" [#:opaque Message message?])

(require/typed "../event-bus.rkt" [#:opaque EventBus event-bus?])

(require/typed "../../util/tool/tool-registry-struct.rkt" [#:opaque ToolRegistry tool-registry?])

(require/typed "../../util/extension/extension-types.rkt" [#:opaque ExtRegistry extension-registry?])

(require/typed "../../util/cancellation.rkt" [#:opaque CancellationToken cancellation-token?])

(require/typed "../../util/types/session-config.rkt" [#:opaque SessionConfig session-config?])

(require/typed "../../util/types/session-types.rkt" [#:opaque AgentSession agent-session?])

(require/typed "../../util/types/working-set.rkt" [#:opaque WorkingSet working-set?])

;; ── Typed imports from untyped modules ──────────────────────────

;; ── Loop state structs (v0.29.16 W0) ──────────────────────────
;;
;; Captures iteration-loop state that was previously threaded as
;; 26 positional parameters through dispatch-loop-action.
;; See AUDIT-v0.29.15 W4 for the 26-param code smell analysis.

;; Infrastructure that doesn't change across iterations.
(struct loop-infra
        ([ctx : (Listof Message)] [ext-reg : (U ExtRegistry #f)]
                                  [reg : (U ToolRegistry #f)]
                                  [bus : EventBus]
                                  [session-id : String]
                                  [log-path : Path-String]
                                  [token : (U CancellationToken #f)])
  #:transparent)

;; Counters and accumulators that evolve across iterations.
(struct loop-counters
        ([iteration : Nonnegative-Integer]
         [consecutive-tool-count : Nonnegative-Integer]
         [seen-paths : (Listof String)] ; plain list — avoids TR boundary issues with racket/set
         [edited-paths
          :
          (Listof String)] ; BUG-0016: files edited in the current consecutive-tool streak
         [intent-retry-count : Nonnegative-Integer]
         [consecutive-error-count : Nonnegative-Integer]
         [recent-tool-names : (Listof Any)]
         [explore-count : Nonnegative-Integer]
         [implement-count : Nonnegative-Integer]
         [stall-retry-count : Nonnegative-Integer]
         [recent-error-classes : (Listof String)]
         [last-corrected-error-class : (U String #f)])
  #:transparent)

;; Constructor helper: create initial counters from defaults.
;; Uses empty list for seen-paths (no set required).
(define (make-initial-counters)
  :
  loop-counters
  (loop-counters 0 0 '() '() 0 0 '() 0 0 0 '() #f))

;; v0.37.4 (FA-04): Bundle loop-evolving parameters into a single struct
;; to avoid threading 6+ positional parameters through interpret-step.
(struct iteration-snapshot
        ([counters : loop-counters] [ws : (U WorkingSet #f)]
                                    [config : (U SessionConfig #f)]
                                    [sess : (U AgentSession #f)]
                                    [max-iterations : Nonnegative-Integer]
                                    [max-iterations-hard : Nonnegative-Integer])
  #:transparent)
