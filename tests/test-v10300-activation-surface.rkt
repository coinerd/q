#lang racket

;; v1.03.00 W2 (#10255): activation surface and C6 acceptance boundary.
;; Every test is deterministic; no provider calls and no network access.

(require rackunit
         racket/file
         "../runtime/settings-core.rkt"
         "../runtime/settings-query.rkt"
         "../runtime/settings.rkt"
         "../runtime/task-memory/task-ledger-store.rkt"
         "../runtime/task-memory/types.rkt"
         "../runtime/compaction/compaction-knowledge.rkt"
         "../runtime/context-selection/live-authority.rkt"
         "../runtime/session/session-config.rkt"
         "../runtime/collaboration/delegation-acceptance.rkt"
         "../tools/builtins/spawn-coordinator.rkt")

(define (settings-with-activation enabled?)
  (make-minimal-settings #:overrides
                         (hasheq 'v1
                                 (hasheq 'activation
                                         (for/hash ([k (in-list v103-activation-flag-keys)])
                                           (values k enabled?))))))

(define all-enabled-settings (settings-with-activation #t))
(define empty-settings (make-minimal-settings))

(define (cfg-for settings)
  (hasheq 'settings settings))

(define (completed-job-result)
  (hasheq 'jobId
          "job-1"
          'childId
          "child-1"
          'success
          #t
          'terminalStatus
          "completed"
          'resultPresent?
          #t
          'contentDigest
          "abc123"
          'toolCallId
          "call-1"
          'sessionId
          "session-1"))

(test-case "v1.03 activation flags default to #f"
  (for ([key (in-list v103-activation-flag-keys)])
    (check-false (v103-activation-setting empty-settings key) (format "~a must default off" key)))
  (define cfg (cfg-for empty-settings))
  (check-false (task-ledger-enabled? cfg))
  (check-false (entity-preservation-enabled? cfg))
  (check-false (memory-staleness-filter-enabled? cfg))
  (check-false (context-authority-enabled? cfg)))

(test-case "documented settings enable all four production gates"
  (define cfg (cfg-for all-enabled-settings))
  (check-true (task-ledger-enabled? cfg))
  (check-true (entity-preservation-enabled? cfg))
  (check-true (memory-staleness-filter-enabled? cfg))
  (check-true (context-authority-enabled? cfg)))

(test-case "explicit session-config value overrides settings"
  (define cfg (hasheq 'settings all-enabled-settings 'task-ledger-enabled? #f))
  (check-false (task-ledger-enabled? cfg))
  (check-true (entity-preservation-enabled? cfg)))

(test-case "session-config conversion preserves activation keys"
  (define original
    (hasheq 'task-ledger-enabled?
            #t
            'context-selection-authority-enabled?
            #t
            'compaction-entity-preservation-enabled?
            #t
            'memory-staleness-filter-enabled?
            #t
            'contribution-acceptance-enabled?
            #t))
  (define round-trip (session-config->hash (hash->session-config original)))
  (for ([k (in-hash-keys original)])
    (check-true (hash-ref round-trip k #f) (format "~a preserved" k))))

(test-case "C6 default verifier never accepts a bare success claim"
  (define acceptor
    (make-delegation-acceptor #:cfg (cfg-for empty-settings)
                              #:session-dir (make-temporary-file "v103-c6-~a" 'directory)
                              #:verifier default-delegation-verifier))
  (define decision (acceptor (completed-job-result)))
  (check-equal? (hash-ref decision 'decision) 'unavailable)
  (check-equal? (hash-ref decision 'verification-status) 'unavailable)
  (check-false (hash-ref decision 'ledger-appended?)))

(test-case "C6 rejects verified-looking result without artifacts or correlation"
  (define acceptor
    (make-delegation-acceptor #:cfg (cfg-for all-enabled-settings)
                              #:session-dir (make-temporary-file "v103-c6-~a" 'directory)
                              #:verifier (lambda (_) 'verified)
                              #:artifact-check (lambda (_) #f)))
  (define decision (acceptor (completed-job-result)))
  (check-equal? (hash-ref decision 'decision) 'rejected))

(test-case "C6 accepts only independently verified, correlated artifacts"
  (define dir (make-temporary-file "v103-c6-~a" 'directory))
  (define cfg (cfg-for all-enabled-settings))
  (define acceptor
    (make-delegation-acceptor #:cfg cfg
                              #:session-dir dir
                              #:verifier (lambda (_) 'verified)
                              #:artifact-check (lambda (_) #t)))
  (define job (completed-job-result))
  (define decision (acceptor job))
  (check-equal? (hash-ref decision 'decision) 'accepted)
  (check-equal? (hash-ref decision 'evidence-class) 'deterministic-fixture)
  (check-equal? job (completed-job-result) "acceptor must not mutate the job result")
  (define events (load-task-ledger-events dir))
  (check-equal? (length events) 1)
  (check-equal? (task-ledger-event-event-kind (car events)) 'verification-passed)
  (check-equal? (task-ledger-event-correlation-id (car events)) (hash-ref decision 'correlation-id)))

(test-case "C6 acceptor parameter defaults off (feature-off byte-identical)"
  (check-false (current-contribution-acceptor)))

(test-case "safe contribution evidence excludes raw content"
  (define evidence
    (safe-contribution-evidence (hash-set (completed-job-result) 'content "SECRET-TEXT")))
  (check-false (hash-has-key? evidence 'content))
  (check-equal? (hash-ref evidence 'terminal-status) "completed"))
