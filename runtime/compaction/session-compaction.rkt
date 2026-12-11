#lang racket/base

;; runtime/session-compaction.rkt — session-aware context compaction
;; STABILITY: internal
;;
;; Extracted from agent-session.rkt (ARCH-05).
;; Token budget checking and compaction triggering.

(require racket/contract
         (only-in "../session/session-config.rkt" config-max-context-tokens)
         "../../llm/token-budget.rkt"
         "compactor.rkt"
         ;; W3 (#10220): preserve owned paths/entities in durable summaries.
         (only-in "compaction-knowledge.rkt" entity-preservation-enabled?)
         (only-in "../../util/message/message.rkt" message-role message-content)
         (only-in "../../util/content/content-parts.rkt" content-part->jsexpr)
         (only-in "../../util/hook-types.rkt" hook-result-action)
         (only-in "../runtime-helpers.rkt" emit-session-event! maybe-dispatch-hooks)
         "../../agent/event-emitter.rkt"
         "../../agent/event-structs/iteration-events.rkt"
         "../session/session-types.rkt")
(require (only-in "../session/session-types.rkt"
                  session->provider-facet
                  session-provider-facet-config))
(require "../session/session-mutation.rkt")
(require (only-in "../../util/time.rkt" now-epoch-ms))

(provide (contract-out [maybe-compact-context
                        (-> agent-session? (listof any/c) integer? (listof any/c))])
         compact-context-mid-turn)

;; ============================================================
;; Compaction dispatch
;; ============================================================

;;; maybe-compact-context : agent-session? (listof message?) integer?
;;;                        -> (listof message?)
;;;
;;; Checks if context token count exceeds budget threshold. If so (and
;;; not in recursive-compaction guard or stale-usage cooldown), dispatches
;;; 'session-before-compact hook, runs compact-history, emits compaction
;;; events, and returns compacted message list. Otherwise returns input
;;; unchanged.
(define (maybe-compact-context sess context-with-system token-budget-threshold)
  (define bus (session-tool-facet-event-bus (session->tool-facet sess)))
  (define sid (session-identity-facet-session-id (session->identity-facet sess)))

  (define raw-messages
    (for/list ([msg (in-list context-with-system)])
      (hasheq 'role
              (symbol->string (message-role msg))
              'content
              (map content-part->jsexpr (message-content msg)))))
  (define token-count (estimate-context-tokens raw-messages))
  (cond
    [(not (should-compact? token-count token-budget-threshold)) context-with-system]
    [else
     ;; #770: Stale usage guard — skip if compaction just completed
     (define last-compact (agent-session-last-compaction-time sess))
     (define now-ms (now-epoch-ms))
     (cond
       [(and last-compact (< (- now-ms last-compact) 2000))
        context-with-system] ; too soon after last compaction
       [(not (try-claim-compaction! sess #t)) context-with-system] ; explicit prompt-owned claim
       [else
        (define started? (box #f))
        (dynamic-wind void
                      (lambda ()
                        (with-handlers ([exn? (lambda (e)
                                                (when (unbox started?)
                                                  (with-handlers ([exn? (lambda (_) (void))])
                                                    (emit-typed-event! bus
                                                                       (make-compaction-event
                                                                        #:session-id sid
                                                                        #:turn-id #f
                                                                        #:timestamp (now-epoch-ms)
                                                                        #:reason "compaction-failed"
                                                                        #:tokens-before token-count
                                                                        #:tokens-after token-count))))
                                                (raise e))])
                          (define-values (result succeeded?)
                            (maybe-compact-context-internal sess
                                                            context-with-system
                                                            token-count
                                                            token-budget-threshold
                                                            bus
                                                            sid
                                                            started?))
                          (when succeeded?
                            (emit-typed-event! bus
                                               (make-compaction-event #:session-id sid
                                                                      #:turn-id #f
                                                                      #:timestamp (now-epoch-ms)
                                                                      #:reason "compaction-complete"
                                                                      #:tokens-before token-count
                                                                      #:tokens-after token-count))
                            (guarded-set-last-compaction-time! sess (now-epoch-ms)))
                          result))
                      (lambda () (release-compaction! sess)))])]))

;; Internal compaction logic (extracted for dynamic-wind)
(define (maybe-compact-context-internal sess
                                        context-with-system
                                        token-count
                                        token-budget-threshold
                                        bus
                                        sid
                                        started?)
  ;; Dispatch 'session-before-compact hook
  (define compact-payload
    (hasheq 'session-id
            sid
            'token-count
            token-count
            'budget-threshold
            token-budget-threshold
            'message-count
            (length context-with-system)))
  (define-values (_amended-compact compact-hook-res)
    (maybe-dispatch-hooks (agent-session-extension-registry sess)
                          'session-before-compact
                          compact-payload))
  (cond
    [(and compact-hook-res (eq? (hook-result-action compact-hook-res) 'block))
     (values context-with-system #f)]
    [else
     (set-box! started? #t)
     (emit-typed-event! bus
                        (make-compaction-event #:session-id sid
                                               #:turn-id #f
                                               #:timestamp (now-epoch-ms)
                                               #:reason "budget-exceeded"
                                               #:tokens-before token-count
                                               #:tokens-after token-count))
     (emit-session-event! bus
                          sid
                          "compaction.warning"
                          (hasheq 'tokenCount token-count 'budgetThreshold token-budget-threshold))
     (define compact-result
       (compact-history context-with-system
                        #:preserve-entities?
                        (entity-preservation-enabled? (session-provider-facet-config
                                                       (session->provider-facet sess)))))
     (emit-session-event! bus
                          sid
                          "compaction.completed"
                          (hasheq 'removedCount
                                  (compaction-result-removed-count compact-result)
                                  'keptCount
                                  (length (compaction-result-kept-messages compact-result))
                                  'tokenCount
                                  token-count))
     (values (compaction-result->message-list compact-result) #t)]))

;; ============================================================
;; Mid-turn compaction (v0.28.21 W3)
;; ============================================================

;;; compact-context-mid-turn : agent-session? (listof message?) -> (listof message?)
;;;
;;; Lightweight mid-turn compaction. Reuses maybe-compact-context
;;; but is designed to be called from check-mid-turn-budget! when
;;; context exceeds 90% budget during tool-call loops.
;;; Returns compacted context or original if compaction not possible.
(define (compact-context-mid-turn sess context)
  (define max-tokens
    (config-max-context-tokens (session-provider-facet-config (session->provider-facet sess))))
  (define budget-threshold (inexact->exact (floor (* max-tokens 0.9))))
  (maybe-compact-context sess context budget-threshold))
