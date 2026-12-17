#lang racket/base

;; benchmarks/eval/activation-probe.rkt
;; v1.03.06 W3 (#10308): seam-resolution observability for C1-C9.
;;
;; Recognition/observability only. This module does NOT change activation
;; defaults, does NOT install any capability, and does NOT emit runtime
;; events. "reached" and "exercised" are documented static facts from the
;; v1.03.06 activation matrix (call sites + existing test files), not
;; runtime measurements. "resolved" is measured through the real production
;; seam `v103-session-flag` against the supplied config.

(require (only-in "../../runtime/settings-query.rkt" v103-session-flag v103-activation-flag-keys))

(provide activation-evidence-class
         v103-activation-flag-keys
         capability-ids
         capability-flag-key
         resolve-capability
         capability-exercise-record
         probe-activation)

(define activation-evidence-class 'observational)

;; capability id -> v103 activation flag key (or #f when not flag-gated)
(define capability-flag-key
  (hasheq 'C1
          'task-ledger-enabled?
          'C2
          'context-selection-authority-enabled?
          'C3
          'compaction-entity-preservation-enabled?
          'C4
          'memory-staleness-filter-enabled?
          'C5
          #f ; mas.verifier.enabled — default #t, GSD-only
          'C6
          'contribution-acceptance-enabled?
          'C7
          #f ; mid-turn subset — always-on, no flag
          'C8
          #f ; native tool guidance — policy, always registered
          'C9
          #f)) ; delegation guidance — --parallel flag

(define capability-ids '(C1 C2 C3 C4 C5 C6 C7 C8 C9))

;; Static documented facts from the activation matrix. Kept as data here so
;; the probe is reproducible and cannot drift into a new framework.
(define static-facts
  (hasheq 'C1
          (hasheq 'reached
                  #t
                  'reach-site
                  'tool-coordinator.rkt
                  'exercised
                  #t
                  'observable
                  'task-ledger-jsonl
                  'benefit
                  'missing)
          'C2
          (hasheq 'reached
                  #t
                  'reach-site
                  'session-checkpoint.rkt
                  'exercised
                  #t
                  'observable
                  'authority-checkpoint
                  'benefit
                  'missing)
          'C3
          (hasheq 'reached
                  #t
                  'reach-site
                  'session-compaction.rkt/compactor
                  'exercised
                  #t
                  'observable
                  'summary-appendix
                  'benefit
                  'missing)
          'C4
          (hasheq 'reached
                  #t
                  'reach-site
                  'inside-C2
                  'exercised
                  #t
                  'observable
                  'filtered-memory
                  'benefit
                  'missing)
          'C5
          (hasheq 'reached
                  #t
                  'reach-site
                  "verifier-gate.rkt (GSD-only)"
                  'exercised
                  #t
                  'observable
                  'gate-outcomes
                  'benefit
                  'partial-gsd-only)
          'C6
          (hasheq 'reached
                  #f
                  'reach-site
                  'no-production-installer
                  'exercised
                  #t
                  'observable
                  'none-reachable
                  'benefit
                  'missing)
          'C7
          (hasheq 'reached
                  #t
                  'reach-site
                  "step-executor.rkt (mid-turn always-on)"
                  'exercised
                  #t
                  'observable
                  'iteration-events
                  'benefit
                  'shadow-only)
          'C8
          (hasheq 'reached
                  #t
                  'reach-site
                  'execution-policy.rkt
                  'exercised
                  #t
                  'observable
                  'tool-surface
                  'benefit
                  'observational)
          'C9
          (hasheq 'reached
                  #t
                  'reach-site
                  'guidance-injection
                  'exercised
                  #t
                  'observable
                  'guidance-text
                  'benefit
                  'missing)))

;; Resolve a capability's flag through the real production seam. Config may
;; be a hash fixture or a session-config struct (both are dicts).
(define (resolve-capability cfg id)
  (define key (hash-ref capability-flag-key id #f))
  (if key
      (v103-session-flag cfg key)
      #f))

;; Produce a bounded, serializable observability record for one capability.
(define (capability-exercise-record cfg id)
  (define facts (hash-ref static-facts id))
  (define key (hash-ref capability-flag-key id #f))
  (define resolved (resolve-capability cfg id))
  (hasheq 'id
          (symbol->string id)
          'flag-key
          (and key (symbol->string key))
          'configured?
          (and key #t) ; flag path exists; value is in `resolved`
          'resolved?
          (if key
              (eq? resolved #t)
              #f)
          'reached
          (hash-ref facts 'reached)
          'reach-site
          (hash-ref facts 'reach-site)
          'exercised
          (hash-ref facts 'exercised)
          'observable
          (symbol->string (hash-ref facts 'observable))
          'benefit
          (symbol->string (hash-ref facts 'benefit))
          'evidence-class
          (symbol->string activation-evidence-class)))

;; Probe all capabilities against a config; returns a list of bounded records.
(define (probe-activation cfg)
  (for/list ([id (in-list capability-ids)])
    (capability-exercise-record cfg id)))
