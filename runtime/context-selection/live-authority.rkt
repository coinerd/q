#lang racket/base
;; runtime/context-selection/live-authority.rkt — v1.02.08 W2 (#10219)
;;
;; A thin, feature-gated bridge from the existing pure context-selection
;; authority to the live checkpoint producer. The authority remains pure; this
;; module only supplies session facts at a boundary and renders the authority's
;; own checkpoint decision. No second selector, no new cache, no new budget.

(require racket/dict
         racket/list
         "../context-assembly/task-checkpoint.rkt"
         ;; W3 (#10220): filter expired/sensitive/superseded/stale memory
         ;; before it reaches the single authority, observe-only.
         (only-in "../compaction/compaction-knowledge.rkt"
                  memory-staleness-filter-enabled?
                  filter-stale-memory-items)
         "authority.rkt"
         (only-in "../settings-query.rkt" v103-session-flag))

(provide context-authority-enabled?
         authority-checkpoint-message
         authority-decision-trace)

(define (context-authority-enabled? cfg)
  (and cfg
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (eq? #t (v103-session-flag cfg 'context-selection-authority-enabled?)))))

;; Produce the active-task checkpoint message from the single authority's
;; decision. The message itself is rendered by the authority's pure
;; include-checkpoint helper using the existing canonical budget; no new
;; budget and no second selection path are introduced.
(define (authority-checkpoint-message cp
                                      #:memory [memory '()]
                                      #:project [project '()]
                                      #:ws [ws '()]
                                      #:messages [messages '()]
                                      #:config [cfg #f]
                                      #:workspace-revision [revision #f])
  (define memory*
    (if (memory-staleness-filter-enabled? cfg)
        (filter-stale-memory-items memory revision (current-seconds))
        memory))
  (define authority (selection-authority (length messages) #f messages cp memory* project "" ws))
  (define result (authority-selection-result authority))
  (define msg
    (and (selection-result-checkpoint-included? result)
         (include-checkpoint cp #:token-budget DEFAULT-CHECKPOINT-TOKEN-BUDGET)))
  (values msg authority))

;; Additive, provider-independent decision trace. Never persisted as a new
;; format and never sent as raw tool output.
(define (authority-decision-trace authority)
  (if (authority-selection? authority)
      (append (authority-selection-trace authority)
              (selection-result-reasoning (authority-selection-result authority)))
      '()))
