#lang racket/base

;; runtime/context-assembly/turn-context.rkt — Turn-level context assembly helpers
;; STABILITY: internal
;; CONSUMERS: context-assembly facade, agent-session
;;
;; Extracted from turn-orchestrator.rkt (v0.96.0 W2) for single-responsibility.
;; Contains: symbol->task-state, assemble-context/pure,
;;           prepare-turn-context-state, emit-context-assembly-events!.

(require racket/format
         racket/list
         racket/path
         racket/promise
         racket/set
         (only-in racket/string string-join string-trim)
         ;; Message/content types
         (only-in "../../util/message/message.rkt"
                  message-id
                  message-kind
                  message-content
                  message-role)
         (only-in "../../util/content/content-parts.rkt"
                  text-part?
                  text-part-text
                  tool-call-part?
                  tool-call-part-id
                  tool-call-part-name
                  tool-call-part-arguments
                  tool-result-part?
                  tool-result-part-tool-call-id
                  tool-result-part-content
                  tool-result-part-is-error?)
         ;; Event emission
         "../../agent/event-emitter.rkt"
         "../../agent/event-structs/iteration-events.rkt"
         "../../agent/event-structs/session-events.rkt"
         ;; Context assembly core
         (only-in "../context/context-assembly.rkt"
                  build-tiered-context-with-hooks
                  tiered-context->message-list
                  tiered-context?
                  tiered-context-tier-a
                  tiered-context-tier-b
                  tiered-context-tier-c)
         (only-in "../context-assembly/context-floor.rkt"
                  tiered-context-with-tier-a
                  build-tiered-context
                  make-tiered-context/ordered
                  tiered-context-cache
                  tiered-context-cache-compaction?
                  tiered-context-cache-source
                  tiered-context-cache-tier-b-count
                  tiered-context-cache-tier-c-count
                  tiered-context-cache-ws-messages
                  tiered-context-cache-tc
                  unpinned-source-prefix
                  same-message-list?
                  extend-tiered-context)
         (only-in "../context-assembly/operational-checkpoint.rkt"
                  make-empty-checkpoint
                  checkpoint-set-repo-root
                  checkpoint-set-planning-root
                  checkpoint-set-planning-authority
                  checkpoint-set-error
                  supercedes-generic-planning?
                  inject-checkpoint-message)
         (only-in "../context-assembly/serialization.rkt"
                  gsd-progress-message?
                  build-tiered-context/state-aware
                  current-task-state-aware-assembly?)
         ;; Working set
         (only-in "../working-set.rkt"
                  working-set-resolve-messages
                  working-set-entry-count
                  working-set-token-count)
         ;; Session config accessors
         (only-in "../session/session-config.rkt"
                  config-tier-b-count
                  config-tier-c-count
                  config-max-tokens
                  config-working-set
                  config-task-state-aware?
                  config-context-assembly-profile
                  config-project-dir
                  config-repo-root
                  config-planning-root
                  apply-context-assembly-profile!
                  context-assembly-options?
                  context-assembly-options-task-state-aware?
                  context-assembly-options-graph-conclusion-selection?
                  context-assembly-options-conclusion-token-budget)
         ;; Session state accessors (read-only)
         (only-in "../session/session-types.rkt"
                  agent-session-task-fsm-state
                  agent-session-task-conclusions
                  agent-session-recent-tool-calls
                  agent-session-lifecycle)
         ;; Lifecycle state (session-owned cross-turn state)
         (only-in "../session/lifecycle-state.rkt"
                  lifecycle-state-prev-task-fsm-state
                  set-lifecycle-state-prev-task-fsm-state!
                  consume-pending-force-reset!
                  consume-reflection-event!)
         ;; Session mutation (for auto-distill persistence)
         (only-in "../session/session-mutation.rkt"
                  guarded-set-working-set-evolved!
                  guarded-set-task-conclusions!)
         ;; Hook types
         (only-in "../../util/hook-types.rkt" hook-result? hook-result-action)
         ;; Token estimation
         (only-in "../../llm/token-budget.rkt" estimate-context-tokens)
         ;; WS evolution
         (only-in "../context-assembly/ws-evolution.rkt"
                  evolve-working-set-for-state/result
                  evolution-result?
                  reset-working-set!)
         (only-in "../context-assembly/state-aware-builder.rkt" current-ws-evolution-enabled?)
         (only-in "../context-assembly/rollback-actions.rkt"
                  current-rollback-state
                  make-default-rollback-state
                  reset-rollback-warning-count!
                  effective-auto-distill?
                  tool-error-class->string)
         ;; Auto-distillation
         (only-in "../context-assembly/auto-distillation.rkt"
                  auto-distill
                  current-auto-distillation-enabled?)
         ;; W2 (#10219): authority-owned selection inputs participate in the
         ;; incremental assembly cache key; feature-off leaves them #f.
         (only-in "../context-selection/live-authority.rkt" context-authority-enabled?)
         ;; Task-state singletons
         (only-in "../context-assembly/task-state.rkt"
                  task-idle
                  task-exploration
                  task-planning
                  task-implementation
                  task-verification
                  task-debugging))

(provide symbol->task-state
         assembly-selection-input-fingerprint
         assemble-context/pure
         prepare-turn-context-state
         emit-context-assembly-events!
         content-part->text)

;; ============================================================
;; Task state conversion
;; ============================================================

;; Convert a raw state symbol to the canonical fsm-state? struct.
;; The runtime stores task-fsm-state as raw symbols, but downstream consumers
;; (ws-evolution, state-aware-builder) expect fsm-state? structs.
(define (symbol->task-state sym)
  (case sym
    [(idle) task-idle]
    [(exploration) task-exploration]
    [(planning) task-planning]
    [(implementation) task-implementation]
    [(verification) task-verification]
    [(debugging) task-debugging]
    [else #f]))

;; ============================================================
;; Pure context assembly
;; ============================================================

(define OP-CHECKPOINT-ID "op-checkpoint")

(define (without-operational-checkpoint messages)
  (filter (lambda (m) (not (equal? (message-id m) OP-CHECKPOINT-ID))) messages))

;; ------------------------------------------------------------------
;; v1.02.04 W2 — session-scoped incremental assembly cache
;; ------------------------------------------------------------------

(struct assembly-input-key
        (config-fingerprint ws-object
                            tier-b-count
                            tier-c-count
                            max-tokens
                            project-dir
                            ws
                            task-state
                            conclusions
                            ca-options
                            recent-tool-calls
                            reflection-evt
                            state-aware?
                            authority-selection-inputs)
  #:transparent)

(struct checkpoint-context-cache (source config authority repo outcomes pending) #:transparent)
(struct assembly-context-cache (key tc-cache checkpoint-cache) #:transparent)

(define assembly-caches (make-weak-hasheq))

;; W2 (#10219): the authority-owned selection inputs that must invalidate the
;; incremental cache. Feature-off yields #f and leaves the existing key bytes
;; untouched.
(define (assembly-selection-input-fingerprint config task-state conclusions history)
  (and (context-authority-enabled? config) (list task-state conclusions (length history))))

;; Incremental reuse only pays for histories long enough to amortize the
;; prefix/config key work. Short tool batches and single-tool missions stay on
;; the direct path so provider-visible latency is never regressed.
(define MIN-INCREMENTAL-HISTORY 8)

(define (prefix-messages? prefix full)
  ;; v1.03.08 W2: append-only histories reuse the same immutable message
  ;; structs, so `eq?` short-circuits the expensive message-id accessor.
  (let loop ([p prefix]
             [f full])
    (cond
      [(null? p) #t]
      [(null? f) #f]
      [(or (eq? (car p) (car f)) (equal? (message-id (car p)) (message-id (car f))))
       (loop (cdr p) (cdr f))]
      [else #f])))

(define (tail-after-prefix prefix full)
  (let loop ([p prefix]
             [f full])
    (if (null? p)
        f
        (loop (cdr p) (cdr f)))))

(define (same-assembly-input-key? a b)
  (and (equal? (assembly-input-key-config-fingerprint a) (assembly-input-key-config-fingerprint b))
       (eq? (assembly-input-key-ws-object a) (assembly-input-key-ws-object b))
       (eq? (assembly-input-key-tier-b-count a) (assembly-input-key-tier-b-count b))
       (eq? (assembly-input-key-tier-c-count a) (assembly-input-key-tier-c-count b))
       (equal? (assembly-input-key-max-tokens a) (assembly-input-key-max-tokens b))
       (equal? (assembly-input-key-project-dir a) (assembly-input-key-project-dir b))
       (same-message-list? (assembly-input-key-ws a) (assembly-input-key-ws b))
       (eq? (assembly-input-key-task-state a) (assembly-input-key-task-state b))
       (eq? (assembly-input-key-conclusions a) (assembly-input-key-conclusions b))
       (equal? (assembly-input-key-ca-options a) (assembly-input-key-ca-options b))
       (eq? (assembly-input-key-recent-tool-calls a) (assembly-input-key-recent-tool-calls b))
       (eq? (assembly-input-key-reflection-evt a) (assembly-input-key-reflection-evt b))
       (eq? (assembly-input-key-state-aware? a) (assembly-input-key-state-aware? b))
       ;; W2 (#10219): authority-owned selection inputs must invalidate the
       ;; incremental cache. Feature-off leaves this field #f, so the key is
       ;; unchanged byte-for-byte for existing callers.
       (equal? (assembly-input-key-authority-selection-inputs a)
               (assembly-input-key-authority-selection-inputs b))))

(define (has-compaction-summary? messages)
  (and (findf (lambda (m) (eq? (message-kind m) 'compaction-summary)) messages) #t))

(define (path-value->string value)
  (cond
    [(path? value) (path->string value)]
    [(string? value) value]
    [else #f]))

(define (assembly-config-fingerprint config)
  (list (path-value->string (config-repo-root config))
        (path-value->string (config-planning-root config))
        (path-value->string (config-project-dir config))
        (config-tier-b-count config)
        (config-tier-c-count config)
        (config-max-tokens config)))

(define (argument-ref arguments key)
  (and (hash? arguments)
       (or (hash-ref arguments key #f) (hash-ref arguments (symbol->string key) #f))))

(define (tool-call-artifact-path part planning-root)
  (define name (tool-call-part-name part))
  (define arguments (tool-call-part-arguments part))
  (cond
    [(equal? name "read") (path-value->string (argument-ref arguments 'path))]
    [(equal? name "planning-read")
     (define artifact (path-value->string (argument-ref arguments 'artifact)))
     (define base-dir (path-value->string (argument-ref arguments 'base_dir)))
     (define effective-planning-root
       (if base-dir
           (path->string (build-path base-dir ".planning"))
           planning-root))
     (and artifact
          (if (or (not effective-planning-root) (absolute-path? (string->path artifact)))
              artifact
              (path->string (build-path effective-planning-root artifact))))]
    [else #f]))

(define (result-content->string content)
  (cond
    [(string? content) content]
    [(hash? content)
     (define text (or (hash-ref content 'text #f) (hash-ref content "text" #f)))
     (if text
         (result-content->string text)
         "")]
    [(list? content) (string-join (map result-content->string content) "\n")]
    [else ""]))

(define (absolute-result-path content)
  (define candidate (string-trim (result-content->string content)))
  (and (not (string=? candidate ""))
       (not (regexp-match? #px"[\r\n]" candidate))
       (absolute-path? (string->path candidate))
       candidate))

;; Return the most recent canonical coordinates proven by successful,
;; correlated tool results. Failed or merely requested calls confer no
;; authority.
(define (coordinate-discoveries-from messages
                                     planning-root
                                     initial-authority
                                     initial-repo
                                     #:pending [initial-pending #f])
  (define pending
    (if initial-pending
        (hash-copy initial-pending)
        (make-hash)))
  (define latest-authority initial-authority)
  (define latest-repo initial-repo)
  (for ([m (in-list messages)])
    (when (eq? (message-role m) 'assistant)
      (for ([part (in-list (message-content m))]
            #:when (tool-call-part? part))
        (define id (tool-call-part-id part))
        (define path (tool-call-artifact-path part planning-root))
        (define command (argument-ref (tool-call-part-arguments part) 'command))
        (cond
          [(and id path (supercedes-generic-planning? path))
           (hash-set! pending id (cons 'planning path))]
          [(and
            id
            (equal? (tool-call-part-name part) "bash")
            (string? command)
            (regexp-match?
             #px"(?:^|[[:space:]])git(?:[[:space:]].*)?rev-parse[[:space:]]+--show-toplevel(?:[[:space:]]|$)"
             command))
           (hash-set! pending id (cons 'repo #t))])))
    (for ([part (in-list (message-content m))]
          #:when (and (tool-result-part? part) (not (tool-result-part-is-error? part))))
      (define discovery (hash-ref pending (tool-result-part-tool-call-id part) #f))
      (when discovery
        (case (car discovery)
          [(planning) (set! latest-authority (cdr discovery))]
          [(repo)
           (define discovered (absolute-result-path (tool-result-part-content part)))
           (when discovered
             (set! latest-repo discovered))]))))
  (values latest-authority latest-repo pending))

(define (successful-coordinate-discoveries messages planning-root)
  (define-values (authority repo _pending) (coordinate-discoveries-from messages planning-root #f #f))
  (values authority repo))

(define (recent-tool-result-classes messages)
  (define outcomes
    (for/list ([m (in-list messages)]
               #:when (and (eq? (message-role m) 'tool)
                           (ormap tool-result-part? (message-content m))))
      (define error-part
        (findf (lambda (part) (and (tool-result-part? part) (tool-result-part-is-error? part)))
               (message-content m)))
      (if error-part
          (tool-error-class->string (format "~a" (tool-result-part-content error-part)))
          "success")))
  (take-right outcomes (min 8 (length outcomes))))

(define (checkpoint-error-episode outcomes)
  ;; Mirror the correction state machine: before a threshold crossing, count
  ;; equivalent errors within the bounded window; after crossing, a later
  ;; success/different class starts a fresh episode.
  (let loop ([remaining outcomes]
             [history '()]
             [corrected #f])
    (cond
      [(null? remaining) (values history corrected)]
      [else
       (define item (car remaining))
       (define recovered? (and corrected (not (string=? item corrected))))
       (define base-history
         (if recovered?
             '()
             history))
       (define base-corrected (if recovered? #f corrected))
       (define combined (append base-history (list item)))
       (define next-history (take-right combined (min 8 (length combined))))
       (define crosses?
         (and (not base-corrected)
              (not (string=? item "success"))
              (>= (count (lambda (seen) (string=? seen item)) next-history) 3)))
       (loop (cdr remaining) next-history (if crosses? item base-corrected))])))

(define (checkpoint-with-recent-errors checkpoint messages #:outcomes [outcomes #f])
  (define outcome-list (or outcomes (recent-tool-result-classes messages)))
  (define-values (episode _corrected) (checkpoint-error-episode outcome-list))
  (cond
    [(null? episode) checkpoint]
    [(string=? (last episode) "success") checkpoint]
    [else
     (define latest (last episode))
     (define equivalent-count (count (lambda (item) (string=? item latest)) episode))
     (for/fold ([cp checkpoint]) ([_i (in-range equivalent-count)])
       (checkpoint-set-error cp latest))]))

(define (checkpoint-from-discoveries config authority discovered-repo outcomes)
  (define fallback-repo (path-value->string (config-repo-root config)))
  (define fallback-planning (path-value->string (config-planning-root config)))
  (define discovered-planning
    (and authority
         (let ([parent (path-only (string->path authority))]) (and parent (path->string parent)))))
  (define repo-root (or discovered-repo fallback-repo))
  (define planning-root (or discovered-planning fallback-planning))
  (define with-repo
    (if repo-root
        (checkpoint-set-repo-root (make-empty-checkpoint) repo-root)
        (make-empty-checkpoint)))
  (define with-planning
    (if planning-root
        (checkpoint-set-planning-root with-repo planning-root)
        with-repo))
  (define with-authority
    (if authority
        (checkpoint-set-planning-authority with-planning authority)
        with-planning))
  (checkpoint-with-recent-errors with-authority #f #:outcomes outcomes))

(define (fresh-operational-checkpoint config messages)
  (define fallback-planning (path-value->string (config-planning-root config)))
  (define-values (authority discovered-repo)
    (successful-coordinate-discoveries messages fallback-planning))
  (checkpoint-from-discoveries config
                               authority
                               discovered-repo
                               (recent-tool-result-classes messages)))

;; Pure context assembly: no side effects, no session mutation.
;; Returns (values assembled-messages hook-result tiered-context).
(define (assemble-context/pure ctx-to-use
                               config-raw
                               #:hook-dispatcher [hook-dispatcher #f]
                               #:task-state [task-state #f]
                               #:conclusions [conclusions '()]
                               #:state-aware? [state-aware? #f]
                               #:ca-options [ca-options #f]
                               #:recent-tool-calls [recent-tool-calls '()]
                               #:reflection-event [reflection-evt #f]
                               #:session [session #f])
  (define config config-raw)
  ;; An assembled checkpoint may be passed back as history by compatibility
  ;; callers. It is ephemeral: discard it before every fresh assembly.
  (define history (without-operational-checkpoint ctx-to-use))
  (define tier-b-count (config-tier-b-count config))
  (define tier-c-count (config-tier-c-count config))
  (define max-tokens (config-max-tokens config))
  (define project-dir (config-project-dir config))
  (define ws (config-working-set config))
  (define ws-messages
    (if ws
        (working-set-resolve-messages ws history message-id)
        '()))
  (define state-aware-enabled
    (or state-aware?
        (current-task-state-aware-assembly?)
        (and ca-options (context-assembly-options-task-state-aware? ca-options))))
  (define fallback-planning (path-value->string (config-planning-root config)))
  (define effective-ws-box (box ws-messages))
  (define cache-key
    (and session
         (>= (length history) MIN-INCREMENTAL-HISTORY)
         (not hook-dispatcher)
         (not reflection-evt)
         (assembly-input-key
          (assembly-config-fingerprint config)
          ws
          tier-b-count
          tier-c-count
          max-tokens
          project-dir
          ws-messages
          task-state
          conclusions
          ca-options
          recent-tool-calls
          reflection-evt
          state-aware-enabled
          (assembly-selection-input-fingerprint config task-state conclusions history))))
  (define cached (and cache-key (hash-ref assembly-caches session #f)))
  (define cache-usable?
    (and cached
         (same-assembly-input-key? cache-key (assembly-context-cache-key cached))
         (prefix-messages? (tiered-context-cache-source (assembly-context-cache-tc-cache cached))
                           history)
         (prefix-messages?
          (checkpoint-context-cache-source (assembly-context-cache-checkpoint-cache cached))
          history)))
  (define (make-tc-cache tc ws-to-cache [compaction? (has-compaction-summary? history)])
    (tiered-context-cache history
                          tier-b-count
                          tier-c-count
                          ws-to-cache
                          compaction?
                          tc
                          (unpinned-source-prefix history tc ws-to-cache)))
  (define (apply-cache! key tc-cache cp-cache)
    (when key
      (hash-set! assembly-caches session (assembly-context-cache key tc-cache cp-cache))))
  (define (full-assembly)
    (define base-box (box #f))
    (define-values (tc hook-result)
      (cond
        ;; v0.76.3: State-aware assembly when enabled (global flag, per-session rollout, or explicit options)
        [(and state-aware-enabled task-state)
         (values (build-tiered-context/state-aware history
                                                   #:tier-b-count tier-b-count
                                                   #:tier-c-count tier-c-count
                                                   #:working-set-messages ws-messages
                                                   #:task-state task-state
                                                   #:conclusions conclusions
                                                   #:ca-options ca-options
                                                   #:recent-tool-calls recent-tool-calls
                                                   #:project-dir project-dir
                                                   #:session-config config
                                                   #:reflection-event reflection-evt
                                                   #:base-context-box base-box
                                                   #:effective-ws-box effective-ws-box)
                 #f)]
        ;; Standard assembly path
        [else
         (build-tiered-context-with-hooks history
                                          #:hook-dispatcher hook-dispatcher
                                          #:tier-b-count tier-b-count
                                          #:tier-c-count tier-c-count
                                          #:max-tokens max-tokens
                                          #:working-set-messages ws-messages)]))
    (define-values (authority discovered-repo pending)
      (coordinate-discoveries-from history fallback-planning #f #f))
    (define outcomes (recent-tool-result-classes history))
    (define checkpoint (checkpoint-from-discoveries config authority discovered-repo outcomes))
    (define tc-cache (make-tc-cache (or (unbox base-box) tc) (unbox effective-ws-box)))
    (define cp-cache
      (checkpoint-context-cache history config authority discovered-repo outcomes pending))
    (apply-cache! cache-key tc-cache cp-cache)
    (values tc hook-result tc-cache cp-cache checkpoint))
  (define-values (tc hook-result _tc-cache _cp-cache checkpoint)
    (cond
      [cache-usable?
       (define tc-cached (assembly-context-cache-tc-cache cached))
       (define cp-cached (assembly-context-cache-checkpoint-cache cached))
       (define tail (tail-after-prefix (tiered-context-cache-source tc-cached) history))
       (define extended-tc
         (extend-tiered-context tc-cached
                                tail
                                #:tier-b-count tier-b-count
                                #:tier-c-count tier-c-count))
       (if extended-tc
           (let ()
             (define-values (tail-authority tail-repo pending)
               (coordinate-discoveries-from tail
                                            fallback-planning
                                            (checkpoint-context-cache-authority cp-cached)
                                            (checkpoint-context-cache-repo cp-cached)
                                            #:pending (checkpoint-context-cache-pending cp-cached)))
             (define tail-outcomes (recent-tool-result-classes tail))
             (define all-outcomes
               (append (checkpoint-context-cache-outcomes cp-cached) tail-outcomes))
             (define outcomes (take-right all-outcomes (min 8 (length all-outcomes))))
             (define checkpoint
               (checkpoint-from-discoveries config tail-authority tail-repo outcomes))
             (define tc-on-hit
               (if (and state-aware-enabled task-state)
                   (build-tiered-context/state-aware history
                                                     #:tier-b-count tier-b-count
                                                     #:tier-c-count tier-c-count
                                                     #:working-set-messages ws-messages
                                                     #:task-state task-state
                                                     #:conclusions conclusions
                                                     #:ca-options ca-options
                                                     #:recent-tool-calls recent-tool-calls
                                                     #:project-dir project-dir
                                                     #:session-config config
                                                     #:reflection-event reflection-evt
                                                     #:base-context extended-tc
                                                     #:effective-ws-box effective-ws-box)
                   extended-tc))
             (define new-tc-cache
               (make-tc-cache extended-tc
                              (unbox effective-ws-box)
                              (tiered-context-cache-compaction? tc-cached)))
             (define new-cp-cache
               (checkpoint-context-cache history config tail-authority tail-repo outcomes pending))
             (apply-cache! cache-key new-tc-cache new-cp-cache)
             (values tc-on-hit #f new-tc-cache new-cp-cache checkpoint))
           (full-assembly))]
      [else (full-assembly)]))
  ;; Use the tiered-context constructor helper rather than prepending only to
  ;; the provider list. This keeps Tier A telemetry and provider ordering in
  ;; agreement.
  (define final-tc
    (tiered-context-with-tier-a tc (inject-checkpoint-message checkpoint (tiered-context-tier-a tc))))
  (values (tiered-context->message-list final-tc) hook-result final-tc))

;; v0.97.6 F3: Extracted from prepare-turn-context-state for testability.
;; Converts a content part (text-part or tool-result-part) to a plain string.
;; tool-call-part and unknown types are intentionally discarded —
;; tool calls have no useful summary text for distillation purposes.
(define (content-part->text part)
  (cond
    [(text-part? part) (text-part-text part)]
    [(and (tool-result-part? part) (not (tool-result-part-is-error? part)))
     (define c (tool-result-part-content part))
     (define raw
       (cond
         [(string? c) c]
         [(hash? c) (~a c)]
         [(list? c) (string-join (map ~a c) " ")]
         [else ""]))
     (if (> (string-length raw) 500)
         (string-append (substring raw 0 497) "...")
         raw)]
    [else ""]))

;; ============================================================
;; Turn context state preparation
;; ============================================================

;; Prepare task state, conclusions (with auto-distill), and WS evolution
;; for context assembly. Mutates session state when auto-distill adds conclusions
;; or WS evolution produces a new working set.
(define (prepare-turn-context-state ctx-to-use config-raw session)
  (define ws-early (config-working-set config-raw))
  (define task-state-raw (and session (agent-session-task-fsm-state session)))
  (define task-state (or (symbol->task-state task-state-raw) task-state-raw))
  (define conclusions (and session (agent-session-task-conclusions session)))
  ;; v0.77.9 T2.1: Auto-distill uncovered WS entries when enabled
  ;; v0.99.87: Use effective-auto-distill? which combines base configuration
  ;; with rollback-state.force-distill-active?. Rollback no longer mutates
  ;; current-auto-distillation-enabled?.
  (define auto-distill-effective?
    (effective-auto-distill? (current-auto-distillation-enabled?) (current-rollback-state)))
  (define augmented-conclusions
    (if (and auto-distill-effective? session conclusions task-state ws-early)
        (let ([ws-msgs (working-set-resolve-messages ws-early ctx-to-use message-id)])
          ;; v0.79.2 GAP-3: Build content summaries for richer auto-distill text
          ;; GAP-C: Include tool-result-parts in content summaries
          (define summaries
            (for/hash ([m (in-list ws-msgs)])
              (define parts (map content-part->text (message-content m)))
              (define full-text (string-join (filter (lambda (s) (> (string-length s) 0)) parts) " "))
              (values (message-id m) full-text)))
          (append conclusions
                  (auto-distill (map message-id ws-msgs) conclusions task-state-raw summaries)))
        (or conclusions '())))
  ;; v0.78.2 G3: Persist auto-distilled conclusions back to session
  (when (and auto-distill-effective?
             session
             (pair? augmented-conclusions)
             conclusions
             (> (length augmented-conclusions) (length conclusions)))
    (guarded-set-task-conclusions! session augmented-conclusions))
  ;; R0: Check pending force-reset flag — set by session-events subscriber
  ;; when tool.set-task-state.completed event had force-reset: #t.
  ;; v0.99.88: Session-owned via lifecycle-state. consume-pending-force-reset!
  ;; atomically reads+clears the flag (one-shot semantics).
  ;; Exception semantics: consume-before-reset — if reset throws, the signal
  ;; is consumed and will NOT retry next turn.
  (define force-reset?
    (and session ws-early (consume-pending-force-reset! (agent-session-lifecycle session))))
  (when force-reset?
    (reset-working-set! ws-early))
  ;; v0.78.2 G2: WS evolution — evolve working set on state transition
  ;; MF1 (GAP-5): Guard at call site — skip when same state to avoid
  ;; unnecessary snapshot + evolve-working-set overhead.
  ;; GAP-B v0.97.10: Removed idle guard — idle transitions must trigger
  ;; WS reset via the any→idle rule in ws-evolution.rkt.
  ;; v0.99.88: Previous task state is session-owned via lifecycle-state.
  (define ws-old-state
    (and session (lifecycle-state-prev-task-fsm-state (agent-session-lifecycle session))))
  (when (and (current-ws-evolution-enabled?)
             ws-early
             session
             task-state
             ;; GAP-5: Skip same-state transitions (first transition: old=#f → proceed)
             (or (not ws-old-state) (not (eq? ws-old-state task-state))))
    (define result
      (evolve-working-set-for-state/result ws-early ws-old-state task-state augmented-conclusions))
    (set-lifecycle-state-prev-task-fsm-state! (agent-session-lifecycle session) task-state)
    (when (and (evolution-result? result) session)
      (guarded-set-working-set-evolved! session result)))
  ;; v0.96.13 W4: Transition detection — trigger deterministic distillation on state change
  ;; Also resets the loop warning counter on state transition
  ;; v0.99.86: Reset warning count in rollback-state only (canonical).
  ;; MF1-1 fix: Use ws-old-state (captured before WS mutation).
  (when (and task-state ws-old-state (not (eq? ws-old-state task-state)))
    ;; State transition detected — reset warning counter
    (reset-rollback-warning-count!))
  ;; v0.99.89: Consume reflection event from session lifecycle-state.
  ;; One-shot: consumed before preamble construction. Last-write-wins.
  ;; Consumed here (session available) and returned to caller for explicit
  ;; passage to assemble-context/pure and build-state-awareness-preamble.
  (define reflection-evt (and session (consume-reflection-event! (agent-session-lifecycle session))))
  (values task-state-raw task-state augmented-conclusions reflection-evt))

;; ============================================================
;; Context assembly telemetry
;; ============================================================

;; Emit telemetry events for context assembly results.
;; Fires: working-set.injected, context.assembled, context-assembly-detail.
(define (emit-context-assembly-events! bus
                                       session-id
                                       iteration
                                       ctx-to-use
                                       ctx-assembled
                                       tc-struct
                                       ws
                                       config-raw)
  ;; v0.26.0: Emit working-set.injected event
  (when ws
    (emit-typed-event! bus
                       (make-working-set-injected-event #:session-id session-id
                                                        #:turn-id ""
                                                        #:timestamp (current-inexact-milliseconds)
                                                        #:entries (working-set-entry-count ws)
                                                        #:tokens (working-set-token-count ws))))
  ;; Emit context.assembled event. Lengths are computed once: both event
  ;; payloads need them and each list walk is O(history) on long sessions.
  (define total-history-len (length ctx-to-use))
  (define assembled-len (length ctx-assembled))
  (define ctx-token-count-promise
    (delay
      (estimate-context-tokens ctx-assembled)))
  (emit-typed-event! bus
                     (make-context-assembled-event
                      #:session-id session-id
                      #:turn-id ""
                      #:timestamp (current-inexact-milliseconds)
                      #:iteration iteration
                      #:total-messages total-history-len
                      #:assembled-messages assembled-len
                      #:token-count (force ctx-token-count-promise)
                      #:working-set-entries (if ws
                                                (working-set-entry-count ws)
                                                0)
                      #:working-set-tokens (if ws
                                               (working-set-token-count ws)
                                               0)))
  ;; v0.45.5: Emit detailed assembly metrics
  (define tier-a-len (length (tiered-context-tier-a tc-struct)))
  (define tier-b-len (length (tiered-context-tier-b tc-struct)))
  (define tier-c-len (length (tiered-context-tier-c tc-struct)))
  ;; A mutable hash has the same equal?-key membership semantics as the
  ;; former immutable set, without the generic-set contract traversal that
  ;; dominated long-session telemetry.
  (define assembled-ids (make-hash))
  (for ([m (in-list ctx-assembled)])
    (hash-set! assembled-ids (message-id m) #t))
  ;; v1.03.08 W2: build the excluded-id list and role histogram in one pass
  ;; over `ctx-to-use`; the previous two passes doubled the per-turn O(history)
  ;; scan while producing identical event fields.
  (define excluded-rev '())
  (define user-count 0)
  (define assistant-count 0)
  (define tool-count 0)
  (for ([m (in-list ctx-to-use)]
        #:when (not (hash-has-key? assembled-ids (message-id m))))
    (set! excluded-rev (cons (message-id m) excluded-rev))
    (case (message-role m)
      [(user) (set! user-count (add1 user-count))]
      [(assistant tool) (set! assistant-count (add1 assistant-count))]
      [else (set! tool-count (add1 tool-count))]))
  (define excluded-id-list (reverse excluded-rev))
  ;; P5: Compact excluded-ids summary instead of flat CSV
  ;; Format: "count:by-role:N_USER,N_ASST,N_TOOL;samples:id1,id2,id3,...|idN-2,idN-1,idN"
  (define role-counts (format "~a,~a,~a" user-count assistant-count tool-count))
  (define excluded-ids-str
    (let ([n (length excluded-id-list)])
      (cond
        [(zero? n) ""]
        [(<= n 6) (format "~a:~a" role-counts (string-join excluded-id-list ","))]
        [else
         (define first-3 (take excluded-id-list 3))
         (define last-3 (take-right excluded-id-list 3))
         (format "~a:~a|~a" role-counts (string-join first-3 ",") (string-join last-3 ","))])))
  (define summary-len
    (for/sum ([m (in-list ctx-assembled)] #:when (eq? (message-kind m) 'compaction-summary))
             (for/sum ([p (in-list (message-content m))] #:when (text-part? p))
                      (string-length (text-part-text p)))))
  (define gsd-pinned (for/sum ([m (in-list ctx-assembled)] #:when (gsd-progress-message? m)) 1))
  (emit-typed-event! bus
                     (make-context-assembly-detail-event
                      #:session-id session-id
                      #:turn-id ""
                      #:timestamp (current-inexact-milliseconds)
                      #:total-messages total-history-len
                      #:tier-a-count tier-a-len
                      #:tier-b-count tier-b-len
                      #:tier-c-count tier-c-len
                      ;; Tier A can intentionally overlap retention tiers (for
                      ;; example, a working-set result already in history).
                      ;; Exclusions are raw source records not present in the
                      ;; provider-ordered output, never a subtraction of tier sizes.
                      #:excluded-count (length excluded-id-list)
                      #:excluded-ids excluded-ids-str
                      #:summary-length summary-len
                      #:gsd-pinned-count gsd-pinned
                      #:ws-entry-count (if ws
                                           (working-set-entry-count ws)
                                           0)
                      #:ws-tokens (if ws
                                      (working-set-token-count ws)
                                      0)
                      #:cache-hit-p #f)))
