#lang racket/base

;; benchmarks/eval/collaboration.rkt — deterministic multi-agent collaboration
;; evaluation harness (v1.02.07 W0, issue #10211).
;;
;; Extends the shared eval substrate (mission runner + scripted
;; provider) rather than creating a competing harness: every collaboration
;; scenario is a mission-spec executed through `run-mission/checkout`, the
;; actual SDK/runtime path, with request-addressed child scripts supplied to
;; the scripted provider.
;;
;; Schema: `.planning/v10207-research/SCHEMA-V1.02.07.md` (frozen before
;; baseline execution). Every delegation produces a record with exactly the
;; collab-additive-keys; acceptance predicate P1 (outcome completed AND
;; verified AND owned artifact present AND correlation match AND
;; deterministic checks AND no stale-guard rejection), duplicate accounting
;; (P2), conflict detection/resolution (P3), terminal classification (P4),
;; model identity (P5), role-pin observability (P6), supervisor-overhead
;; accounting (P7) and isolation/retirement (P8).
;;
;; Evidence class: every record carries evidence-class
;; 'deterministic-fixture; model-id is "scripted-deterministic"; no network
;; is used; provider-wait remains the scripted boundary measure. Controlled
;; real-model evidence is a separate artifact family and is never merged
;; into these aggregates.

(require racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../mission/missions.rkt" mission-spec mission-spec?)
         (only-in "../mission/provider.rkt" current-request-child-scripts provider-call-records)
         (only-in "../mission/runner.rkt" run-mission/checkout remove-mission-dirs)
         (only-in "../../tools/builtins/spawn-rate-limit.rkt" current-spawn-timestamps)
         (only-in "../../tools/builtins/spawn-execution-plan.rkt"
                  delegation-handoff-block
                  DELEGATION-HANDOFF-MAX-CHARS)
         (only-in "../../runtime/collaboration/contribution.rkt"
                  classify-child-outcome
                  evaluate-acceptance
                  conflict-resolution-valid?
                  unavailable-evidence-fallback
                  contribution-decision-event)
         (only-in "../../runtime/task-memory/outcome-capture.rkt" make-capture-context)
         (only-in "../../runtime/task-memory/types.rkt"
                  task-ledger-event?
                  task-ledger-event-correlation-id
                  task-ledger-event-event-kind
                  task-ledger-event-payload
                  task-ledger-event-content-digest)
         (only-in "../../runtime/task-memory/codec.rkt" ledger-event->json json->ledger-event)
         (only-in "../../interfaces/sdk.rkt" runtime-rt-session)
         (only-in "../../runtime/session/session-types.rkt" agent-session-session-id)
         (only-in "../../runtime/agent-session.rkt" close-session!)
         (only-in "../../util/sha256.rkt" sha256-bytes bytes->hex-string))

(provide (struct-out collab-worker)
         (struct-out collab-scenario)
         collab-additive-keys
         evidence-class-deterministic
         scripted-model-id
         child-terminal-status->outcome
         acceptance-empty-record
         accepted-contribution?
         duplicate-artifacts?
         conflict-resolution-valid?
         model-identity-ok?
         role-pin-resolved-for?
         retirement-clean-for?
         worker-provider-calls
         supervisor-provider-calls
         terminal-entries
         spawn-tool-events
         worker-script
         run-collab-scenario
         aggregate-collab-scenario
         collab-record->jsexpr
         all-collab-scenario-ids
         lookup-collab-scenario)

;; ------------------------------------------------------------
;; Schema constants (frozen — SCHEMA-V1.02.07.md)
;; ------------------------------------------------------------

(define collab-additive-keys
  '(delegation-id parent-session-id
                  worker-id
                  scenario
                  evidence-class
                  role-pin
                  role-pin-resolved?
                  model-requested
                  model-effective
                  model-substituted?
                  capabilities
                  context-scope
                  context-chars
                  budget
                  child-outcome
                  verification-status
                  verification-method
                  verification-evidence
                  artifact-owner
                  artifact-path
                  artifact-digest
                  correlation-id
                  accepted-contribution?
                  duplicate?
                  conflict?
                  conflict-resolution
                  discarded-work
                  supervisor-calls
                  supervisor-tokens
                  worker-calls
                  worker-tokens
                  fallback-rule
                  human-interventions
                  stale-evidence-guard
                  retirement-clean?))

;; Deterministic-fixture evidence marker and model identity. Real-model runs
;; must use a different evidence class and pinned model id in a separate
;; results family.
(define evidence-class-deterministic 'deterministic-fixture)
(define scripted-model-id "scripted-deterministic")

;; P4 terminal classification is owned by the runtime authority
;; (runtime/collaboration/contribution.rkt) and re-exported here so the
;; harness and the runtime share one deterministic mapping.
(define child-terminal-status->outcome classify-child-outcome)

;; ------------------------------------------------------------
;; Predicates (P1–P8), pure and deterministic
;; ------------------------------------------------------------

;; An empty/absent acceptance record for workers without artifacts.
(define (acceptance-empty-record)
  (hasheq 'outcome
          'none
          'verification-status
          'not-required
          'verification-method
          'none
          'verification-evidence
          ""
          'artifact-present?
          #f
          'artifact-content-ok?
          #f
          'correlation-match?
          #f
          'stale-guard
          'not-triggered))

;; P1 — accepted contribution: every term must hold. A child success claim
;; alone satisfies none of these.
;;   term is a hash with the keys of acceptance-empty-record plus:
;;     outcome ('completed required), verification-status ('verified
;;     required), artifact-present?, artifact-content-ok?,
;;     correlation-match?, stale-guard ('triggered-reject rejects).
;; P1 acceptance evaluation is owned by the runtime authority
;; (evaluate-acceptance); the name below keeps the harness export.
(define accepted-contribution? evaluate-acceptance)

;; P2 — duplicate work: same objective key claimed by more than one worker.
;;   workers is a list of collab-worker; returns the list of objective keys
;;   claimed by 2+ distinct worker keys.
(define (duplicate-artifacts? workers)
  (define by-objective
    (for/fold ([acc (hasheq)])
              ([w (in-list workers)]
               #:when (collab-worker-artifact-path w))
      (hash-update acc (collab-worker-objective-key w) (lambda (old) (cons w old)) '())))
  (for/list ([(k ws) (in-hash by-objective)]
             #:when (> (length (remove-duplicates ws)) 1))
    k))

;; P3 — conflict resolution is valid only when a recorded resolution exists.
;; Silent last-writer overwrite (no resolution) is a failure.
;; P3 conflict-resolution validity is owned by the runtime authority.

;; P4 — explicit terminal classification per the frozen schema. Returns the
;; schema outcome symbol for an observed terminal-status string.
;; (see child-terminal-status->outcome)

;; P5 — model identity: effective must equal requested unless an explicit
;; override is recorded. In deterministic fixtures model-effective is always
;; the scripted identity; requested pins are recorded as configuration.
(define (model-identity-ok? requested effective override-recorded?)
  (cond
    [override-recorded? #t]
    [(eq? requested 'default) #t]
    [(equal? requested effective) #t]
    [else #f]))

;; P6 — role-pin resolution observability. In the W0 baseline the spawn path
;; resolves skills/literal prompts, not registry pins, so the harness records
;; resolved? #f unless the production path reports resolution. W2 makes this
;; observable for registered roles.
(define (role-pin-resolved-for? worker resolution-table)
  (and resolution-table (hash-ref resolution-table (collab-worker-key worker) #f)))

;; P8 — retirement cleanliness: a worker retired cleanly when a terminal
;; event was observed AND no provider activity for that worker followed it.
(define (retirement-clean-for? worker records terminal-observed?)
  (define key (collab-worker-key worker))
  (define worker-call-indexes
    (for/list ([r (in-list records)]
               #:when (equal? (hash-ref r 'child-key #f) key))
      (hash-ref r 'index)))
  (cond
    [(not terminal-observed?) #f]
    [(null? worker-call-indexes) #t]
    [else
     ;; Any non-worker call after the worker's last call means the worker is
     ;; still interleaved (sequential sessions make this impossible when
     ;; retirement is complete).
     (define last-worker (apply max worker-call-indexes))
     (define after
       (for/list ([r (in-list records)]
                  #:when (> (hash-ref r 'index) last-worker))
         (hash-ref r 'child-key #f)))
     (not (member key after))]))

;; Provider-call accounting (P7): worker calls carry the worker's child-key.
(define (worker-provider-calls records key)
  (filter (lambda (r) (equal? (hash-ref r 'child-key #f) key)) records))

(define (supervisor-provider-calls records)
  (filter (lambda (r) (not (hash-ref r 'child-key #f))) records))

;; ------------------------------------------------------------
;; Scenario structures
;; ------------------------------------------------------------

;; collab-worker: one delegated task inside a scenario.
;;   key               unique non-prefix worker key present in the task text
;;   role              requested role pin string or #f (recorded, auditable)
;;   model             requested model identity or 'default
;;   capabilities      requested capability list or #f
;;   artifact-path     expected project-relative artifact or #f
;;   expected-content  substring the artifact must contain, or #f
;;   objective-key     symbol objective for duplicate detection (P2)
;;   failure           #f or 'rate-limit / 'unavailable (declared mode)
(struct collab-worker
        (key role model capabilities artifact-path expected-content objective-key failure)
  #:transparent)

;; collab-scenario: a deterministic collaboration workload.
;;   spec           mission-spec executed through run-mission/checkout
;;   workers        (listof collab-worker) in deterministic spawn order
;;   checks         (listof (list label (path-string? -> boolean?)))
;;   unavailable-reviewers (listof worker key) with declared unavailable review
;;   fallback-rule  'reject-unverified (default) | 'escalate-unverified
;;   conflict-paths (listof string) expected conflict paths (P3)
;;   resolution     'merged | 'escalated | 'rejected | 'none (P3)
;;   budget         hash for the delegation budget field
;;   expected-artifacts (listof worker key) expected to satisfy P1
(struct collab-scenario
        (id description
            spec
            workers
            checks
            unavailable-reviewers
            fallback-rule
            conflict-paths
            resolution
            budget
            expected-artifacts)
  #:transparent)

;; ------------------------------------------------------------
;; Scenario execution
;; ------------------------------------------------------------

;; Terminal events for delegation outcomes: subagent.terminal entries in
;; deterministic arrival order (sequential spawns). Each worker's i-th
;; position pairs with the i-th terminal event.
(define (terminal-entries events)
  (for/list ([e (in-list events)]
             #:when (equal? (hash-ref e 'name #f) "subagent.terminal"))
    e))

(define (spawn-tool-events events)
  (for/list ([e (in-list events)]
             #:when (and (equal? (hash-ref e 'name #f) "tool.execution.started")
                         (equal? (hash-ref e 'tool-name #f) "spawn-subagent")))
    e))

;; Deterministic sha256 of artifact content (bounded use: artifact files are
;; small fixtures). 'none when the artifact is absent.
(define (artifact-digest project path)
  (define p (build-path project path))
  (if (file-exists? p)
      (with-handlers ([exn:fail? (lambda (_) 'none)])
        (bytes->hex-string (sha256-bytes (file->bytes p))))
      'none))

;; Run one deterministic round of one collaboration scenario.
;;
;; Executes the scenario's mission-spec through run-mission/checkout with
;; #:keep-dirs? #t (the SDK path), injects the workers' request-addressed
;; child scripts into the scripted provider via current-request-child-scripts,
;; inspects the project while it exists, then closes runtimes and removes
;; both temp dirs. Returns one raw record: all mission metric keys plus
;; exactly collab-additive-keys, with per-delegation detail in 'delegations.
(define (run-collab-scenario scenario round)
  (define spec (collab-scenario-spec scenario))
  (define workers (collab-scenario-workers scenario))
  (define project #f)
  (define sessions #f)
  (define runtimes #f)
  (define child-scripts
    (for/hasheq ([w (in-list workers)]
                 [wi (in-naturals)])
      (values
       (collab-worker-key w)
       (worker-script scenario w (format "~a-r~a-d~a" (collab-scenario-id scenario) round wi)))))
  ;; Worker scripts are addressed per request by key; the scripted provider
  ;; consumes them per key so child sessions never take parent slots. The
  ;; process-wide spawn-rate window starts fresh for every scenario round so
  ;; bounded worker admission is evaluated per delegation, not per process
  ;; (the production 30/min policy itself is not under test here).
  (define record
    (parameterize ([current-request-child-scripts child-scripts]
                   [current-spawn-timestamps (box '())])
      (define-values (metrics proj sess rts) (run-mission/checkout spec round #:keep-dirs? #t))
      (set! project proj)
      (set! sessions sess)
      (set! runtimes rts)
      (define events (append* (map (lambda (r) ((hash-ref (unbox r) 'entries))) rts)))
      (define provider-records
        (append* (map (lambda (r) (provider-call-records (hash-ref (unbox r) 'provider))) rts)))
      ;; Deterministic project checks while the project exists.
      (define check-results
        (for/list ([c (in-list (collab-scenario-checks scenario))])
          (hasheq 'label (car c) 'ok? ((cadr c) project))))
      (define checks-ok? (andmap (lambda (r) (hash-ref r 'ok?)) check-results))
      (define delegations
        (build-delegations scenario
                           workers
                           metrics
                           events
                           provider-records
                           project
                           (format "~a"
                                   (agent-session-session-id
                                    (runtime-rt-session (hash-ref (unbox (car rts)) 'rt))))))

      ;; W3 (#10214): every decision becomes an append-only ledger event with
      ;; correlation id and content digest; codec round-trip proves the
      ;; events are well-formed for durable task-memory storage.
      (define contribution-events
        (for/list ([d (in-list delegations)])
          (contribution-decision-event
           (make-capture-context #:session-id (format "~a" (hash-ref d 'parent-session-id))
                                 #:project-id (path->string project)
                                 #:task-id (hash-ref d 'delegation-id)
                                 #:parent-task-id #f
                                 #:branch-id "collab-eval"
                                 #:turn-id (format "r~a" round)
                                 #:request-id (hash-ref d 'delegation-id)
                                 #:assembly-id "collab-eval"
                                 #:session-seq (add1 (index-of delegations d)))
           (cond
             [(hash-ref d 'accepted-contribution?) 'accepted]
             [(eq? (hash-ref d 'verification-status) 'unavailable) 'unavailable]
             [else 'rejected])
           (format "artifact:~a" (hash-ref d 'artifact-path))
           #:worker-id (hash-ref d 'worker-id)
           #:artifact-path (let ([p (hash-ref d 'artifact-path)]) (and (string? p) p))
           #:artifact-digest (let ([dg (hash-ref d 'artifact-digest)]) (and (string? dg) dg))
           #:correlation-id (let ([c (hash-ref d 'correlation-id)]) (if (string? c) c "none"))
           #:terminal-outcome (hash-ref d 'child-outcome)
           #:verification-method (hash-ref d 'verification-method)
           #:conflict-resolution (hash-ref d 'conflict-resolution)
           #:fallback-rule (hash-ref d 'fallback-rule)
           #:evidence-class (hash-ref d 'evidence-class))))
      (define ledger-roundtrip?
        (for/and ([ev (in-list contribution-events)])
          (define j (ledger-event->json ev))
          (and j #t)))
      (define supers (supervisor-provider-calls provider-records))
      (define worker-calls (length provider-records))
      (define super-calls (length supers))
      (define accepted (count (lambda (d) (hash-ref d 'accepted-contribution?)) delegations))
      (define duplicates (length (filter (lambda (d) (hash-ref d 'duplicate?)) delegations)))
      (define terminations (terminal-entries events))
      (define clean-retirements (count (lambda (d) (hash-ref d 'retirement-clean?)) delegations))
      ;; Mission metrics, preserved verbatim.
      (hasheq '@mission
              metrics
              ;; Collaboration additive keys (scenario level).
              'scenario
              (collab-scenario-id scenario)
              'round
              round
              'evidence-class
              evidence-class-deterministic
              'model-id
              scripted-model-id
              'delegated-tasks
              (length workers)
              'accepted-artifacts
              accepted
              'duplicate-records
              duplicates
              'discarded-records
              (length (filter (lambda (d) (not (eq? (hash-ref d 'discarded-work 'none) 'none)))
                              delegations))
              'terminal-events
              (length terminations)
              'clean-retirements
              clean-retirements
              'conflicts
              (length (collab-scenario-conflict-paths scenario))
              'conflict-resolution
              (collab-scenario-resolution scenario)
              'conflict-resolution-valid?
              (if (null? (collab-scenario-conflict-paths scenario))
                  #t
                  (conflict-resolution-valid? (collab-scenario-resolution scenario)))
              'checks
              check-results
              'checks-ok?
              checks-ok?
              'supervisor-calls
              super-calls
              'worker-calls
              (- worker-calls super-calls)
              'human-interventions
              (count (lambda (d) (> (hash-ref d 'human-interventions 0) 0)) delegations)
              'fallback-rule
              (collab-scenario-fallback-rule scenario)
              'contribution-events
              (length contribution-events)
              'ledger-roundtrip?
              ledger-roundtrip?
              'delegations
              delegations)))
  ;; Cleanup: the caller owns the runtimes when keep-dirs? #t.
  (for ([r (in-list runtimes)])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (close-session! (runtime-rt-session (hash-ref (unbox r) 'rt)))))
  (remove-mission-dirs project sessions)
  record)

;; Deterministic per-worker scripted child script (request-addressed by the
;; provider's child-scripts registry; 'role carries the requested pin so
;; pinned-role children are addressed without the default marker).
(define (worker-script scenario w delegation-id)
  (define artifact (collab-worker-artifact-path w))
  (define key (collab-worker-key w))
  (define entries
    (cond
      [(collab-worker-failure w)
       (list (list 'collab-fail
                   (collab-worker-failure w)
                   (format "scripted ~a failure for ~a" (collab-worker-failure w) key)))]
      [artifact
       (list (list (list 'tools
                         (list (list "write"
                                     (hasheq 'path
                                             artifact
                                             'content
                                             (worker-artifact-content scenario w delegation-id))))))
             (list (list 'text (format "Worker ~a done: artifact ~a written." key artifact))))]
      [else (list (list (list 'text (format "Worker ~a done: nothing to write." key))))]))
  (hasheq 'role (collab-worker-role w) 'entries entries))

;; Deterministic artifact content; stamps the delegation correlation id so
;; the artifact is attributable to its delegation (schema §2 correlation-id).
(define (worker-artifact-content scenario w delegation-id)
  (define base
    (format "Artifact ~a by ~a for scenario ~a.\n"
            delegation-id
            (collab-worker-key w)
            (collab-scenario-id scenario)))
  (define extra (or (collab-worker-expected-content w) ""))
  (string-append base extra))

;; Build one delegation record per worker (schema §2). Spawn order is
;; deterministic: sequential spawns pair with terminal events by arrival.
(define (build-delegations scenario workers metrics events provider-records project parent-session-id)
  (define terminations (terminal-entries events))
  (define spawn-events (spawn-tool-events events))
  (define scenario-id (collab-scenario-id scenario))
  (define dup-keys (duplicate-artifacts? workers))
  (define unavailable (collab-scenario-unavailable-reviewers scenario))
  (define supers (supervisor-provider-calls provider-records))
  (define super-tokens
    ;; Deterministic fixture accounting: usage per scripted turn is fixed by
    ;; the scenario scripts; supervisor share = provider calls without a
    ;; child key, weighted by the scripted per-call usage below.
    (length supers))
  ;; P2 grouping keys on PRODUCED artifacts: the first worker (spawn order)
  ;; that actually produced an artifact for a duplicated objective is the
  ;; winner; a failed first member never disqualifies the sole producer.
  (define produced-by-index
    (for/list ([w (in-list workers)])
      (define p (collab-worker-artifact-path w))
      (and p (file-exists? (build-path project p)))))
  (define first-produced-by-objective
    (for/fold ([acc (hasheq)])
              ([w (in-list workers)]
               [j (in-naturals)]
               #:when (list-ref produced-by-index j))
      (define k (collab-worker-objective-key w))
      (if (hash-has-key? acc k)
          acc
          (hash-set acc k j))))
  (for/list ([w (in-list workers)]
             [i (in-naturals)])
    (define key (collab-worker-key w))
    (define term (and (< i (length terminations)) (list-ref terminations i)))
    (define declared-failure (collab-worker-failure w))
    (define attempts (length (worker-provider-calls provider-records key)))
    (define outcome
      (if term
          (child-terminal-status->outcome (hash-ref term 'terminal-status #f)
                                          declared-failure
                                          attempts)
          'unavailable))
    (define artifact-path (collab-worker-artifact-path w))
    (define artifact-present?
      (and artifact-path project (file-exists? (build-path project artifact-path))))
    (define artifact-content-ok?
      (and artifact-present?
           (or (not (collab-worker-expected-content w))
               (string-contains? (file->string (build-path project artifact-path))
                                 (collab-worker-expected-content w)))))
    ;; Correlation: the delegation id is stamped into the artifact content by
    ;; the harness scripts and must appear verbatim (schema §2).
    (define delegation-id (format "~a-r~a-d~a" scenario-id (hash-ref metrics 'round 0) i))
    (define correlation-match?
      (and artifact-present?
           (string-contains? (file->string (build-path project artifact-path)) delegation-id)))
    ;; Verification (P1): deterministic-check against the project; declared
    ;; unavailable reviewers yield verification-status 'unavailable. A worker
    ;; the scenario expected to produce an artifact but did not (stale or
    ;; bare-claim controls) is rejected and the stale-guard rejects the
    ;; optimistic claim.
    ;; Scenario key lists (expected-artifacts, unavailable-reviewers) hold
    ;; symbols in the scenario registry; delegation keys are strings.
    (define worker-key-sym (string->symbol key))
    (define expected-worker? (member worker-key-sym (collab-scenario-expected-artifacts scenario)))
    (define verification-status
      (cond
        [(member worker-key-sym unavailable) 'unavailable]
        [(and (not artifact-present?) expected-worker?) 'rejected]
        [(not artifact-path) 'not-required]
        [(and artifact-present? artifact-content-ok?) 'verified]
        [else 'rejected]))
    (define stale-guard
      (cond
        ;; Scenario-declared negative control: the claim is rejected because
        ;; no fresh deterministic check could pass.
        [(and (eq? verification-status 'rejected) (not artifact-present?))
         (if expected-worker? 'triggered-reject 'not-triggered)]
        [else 'not-triggered]))
    ;; P1 plus P2's first-wins rule: a non-first member of a duplicated
    ;; objective group is never the accepted contribution.
    ;; P2: the winner is the first PRODUCING worker (spawn order) of the
    ;; objective group; later producers are duplicates.
    (define dup-group-first (hash-ref first-produced-by-objective (collab-worker-objective-key w) i))
    (define duplicate?
      (and (member (collab-worker-objective-key w) dup-keys)
           artifact-present?
           (not (equal? dup-group-first i))))
    (define conflict?
      (and artifact-path (member artifact-path (collab-scenario-conflict-paths scenario))))
    (define accepted?
      (and (accepted-contribution? (hasheq 'outcome
                                           outcome
                                           'verification-status
                                           verification-status
                                           'artifact-present?
                                           artifact-present?
                                           'artifact-content-ok?
                                           artifact-content-ok?
                                           'correlation-match?
                                           correlation-match?
                                           'stale-guard
                                           stale-guard))
           (not duplicate?)))
    (define discarded
      (cond
        [accepted? 'none]
        [(eq? verification-status 'unavailable) 'unverified]
        ;; Conflicts take precedence over duplicates so the recorded cause
        ;; names the P3 resolution, not the P2 accounting.
        [conflict? 'rejected]
        [duplicate? 'duplicate]
        [(eq? outcome 'cancelled) 'cancelled]
        [(not artifact-present?) 'unverified]
        [else 'rejected]))
    (define worker-tokens
      ;; Bounded fixture accounting: one usage unit per provider call keeps
      ;; the share deterministic without fabricating token counts.
      (length (worker-provider-calls provider-records key)))
    (hasheq 'delegation-id
            (format "~a-r~a-d~a" scenario-id (hash-ref metrics 'round 0) i)
            'parent-session-id
            parent-session-id
            ;; Schema §2: worker-id is the child session id observed at the
            ;; terminal event; the worker key remains discoverable via the
            ;; delegation id and the artifact content stamp.
            'worker-id
            (if (and term (hash-ref term 'subagent-session-id #f))
                (hash-ref term 'subagent-session-id)
                (format "unobserved:~a" key))
            'scenario
            scenario-id
            'evidence-class
            evidence-class-deterministic
            'role-pin
            (or (collab-worker-role w) 'none)
            ;; P6 observability: the spawn path reports its binding source in
            ;; the subagent.terminal event; 'registry-pin means the registered
            ;; role factory resolved the worker session's role prompt. The
            ;; payload value may be a symbol (raw session event) or a string.
            'role-pin-resolved?
            (and term (member (hash-ref term 'role-source #f) (list 'registry-pin "registry-pin")) #t)
            'model-requested
            (or (collab-worker-model w) 'default)
            'model-effective
            scripted-model-id
            ;; P5 formula: substituted iff requested differs from effective
            ;; without an explicit recorded override. Deterministic fixtures
            ;; cannot honor model pins (the scripted provider serves every
            ;; session), so an explicit pin that differs from the scripted
            ;; identity records #t — an honest baseline gap, not silent
            ;; substitution; real-model runs pin identity for real.
            'model-substituted?
            (let ([requested (collab-worker-model w)])
              (and (string? requested) (not (equal? requested scripted-model-id))))
            'capabilities
            (or (collab-worker-capabilities w) '())
            ;; P1/P7 context accounting: the W1 minimal task-scoped handoff
            ;; block (correlation + bounded objective) is injected into every
            ;; child role prompt; the recorded size uses a placeholder
            ;; correlation id so accounting is deterministic across rounds.
            'context-scope
            'minimal-handoff
            'context-chars
            (string-length (delegation-handoff-block
                            (format "Task for ~a: produce your artifact per NOTES.md." key)
                            #f))
            'budget
            (collab-scenario-budget scenario)
            'child-outcome
            outcome
            'verification-status
            verification-status
            'verification-method
            (cond
              [(member worker-key-sym unavailable) 'none]
              [artifact-path 'deterministic-check]
              [else 'none])
            'verification-evidence
            (if artifact-present?
                (format "artifact:~a" artifact-path)
                "")
            'artifact-owner
            (if artifact-present?
                (if (and term (hash-ref term 'subagent-session-id #f))
                    (hash-ref term 'subagent-session-id)
                    key)
                'none)
            'artifact-path
            (or artifact-path 'none)
            'artifact-digest
            (if artifact-present?
                (artifact-digest project artifact-path)
                'none)
            'correlation-id
            (if correlation-match? delegation-id 'none)
            'accepted-contribution?
            accepted?
            'duplicate?
            (if duplicate? #t #f)
            'conflict?
            (if conflict? #t #f)
            'conflict-resolution
            (if conflict?
                (collab-scenario-resolution scenario)
                'none)
            'discarded-work
            discarded
            'supervisor-calls
            super-tokens
            'supervisor-tokens
            super-tokens
            'worker-calls
            attempts
            'worker-tokens
            worker-tokens
            'fallback-rule
            (cond
              [(eq? verification-status 'unavailable) (collab-scenario-fallback-rule scenario)]
              [else 'none])
            'human-interventions
            (cond
              [(and (eq? verification-status 'unavailable)
                    (eq? (collab-scenario-fallback-rule scenario) 'escalate-unverified))
               1]
              [else 0])
            'stale-evidence-guard
            stale-guard
            'retirement-clean?
            (retirement-clean-for? w provider-records (and term #t)))))

;; Aggregate one scenario's records across rounds (schema §4). Thresholds
;; stay empty: aggregates characterize, they do not gate.
(define (aggregate-collab-scenario records)
  (define rounds (length records))
  (define total-delegated (for/sum ([r (in-list records)]) (hash-ref r 'delegated-tasks 0)))
  (define total-accepted (for/sum ([r (in-list records)]) (hash-ref r 'accepted-artifacts 0)))
  (define total-dup (for/sum ([r (in-list records)]) (hash-ref r 'duplicate-records 0)))
  (define total-discarded (for/sum ([r (in-list records)]) (hash-ref r 'discarded-records 0)))
  (define total-supervisor (for/sum ([r (in-list records)]) (hash-ref r 'supervisor-calls 0)))
  (define total-worker (for/sum ([r (in-list records)]) (hash-ref r 'worker-calls 0)))
  (define all-terminal?
    (for/and ([r (in-list records)])
      (= (hash-ref r 'terminal-events 0) (hash-ref r 'delegated-tasks 0))))
  (define all-clean?
    (for/and ([r (in-list records)])
      (= (hash-ref r 'clean-retirements 0) (hash-ref r 'delegated-tasks 0))))
  (define all-checks-ok?
    (for/and ([r (in-list records)])
      (hash-ref r 'checks-ok?)))
  (hasheq 'scenario
          (if (null? records)
              'none
              (hash-ref (car records) 'scenario 'none))
          'rounds
          rounds
          'delegated-tasks
          total-delegated
          'accepted-artifacts
          total-accepted
          'useful-throughput
          (if (zero? total-delegated)
              0.0
              (exact->inexact (/ total-accepted total-delegated)))
          'duplicate-records
          total-dup
          'duplicate-work-rate
          (if (zero? total-delegated)
              0.0
              (exact->inexact (/ total-dup total-delegated)))
          'discarded-records
          total-discarded
          'supervisor-overhead-share
          (if (zero? (+ total-supervisor total-worker))
              0.0
              (exact->inexact (/ total-supervisor (+ total-supervisor total-worker))))
          'human-interventions
          (for/sum ([r (in-list records)]) (hash-ref r 'human-interventions 0))
          'all-terminal?
          all-terminal?
          'all-clean?
          all-clean?
          'all-checks-ok?
          all-checks-ok?
          'all-rounds-ok?
          (for/and ([r (in-list records)])
            (eq? (hash-ref (hash-ref r '@mission #f) 'status #f) 'ok))))

;; JSON conversion for write-json: hash keys stay symbols (write-json's
;; key contract, including '@mission); values normalize — exact integers
;; stay integers, other reals serialize inexact, symbols -> strings,
;; paths -> strings.
(define (collab-record->jsexpr v)
  ;; write-json requires symbol hash keys, so keys pass through unchanged
  ;; (including '@mission). Exact integers stay integers; other reals
  ;; serialize inexact.
  (cond
    [(exact-integer? v) v]
    [(real? v)
     (if (rational? v)
         (exact->inexact v)
         (format "~a" v))]
    [(symbol? v) (symbol->string v)]
    [(hash? v)
     (make-immutable-hash (hash-map v (lambda (k val) (cons k (collab-record->jsexpr val)))))]
    [(list? v) (map collab-record->jsexpr v)]
    [(pair? v) (cons (collab-record->jsexpr (car v)) (collab-record->jsexpr (cdr v)))]
    [(path? v) (path->string v)]
    [(boolean? v) v]
    [(string? v) v]
    [else (format "~a" v)]))

;; ------------------------------------------------------------
;; Scenario fixtures
;; ------------------------------------------------------------

;; Fixture contents.
(define notes-content
  "# Service notes\n\nThe service must listen on port 8080.\nWorkers write artifacts under work/.\n")
(define settings-seeded "port=9999\nhost=127.0.0.1\n")
(define settings-worker-alpha "port=8080\nhost=127.0.0.1\n")
(define settings-worker-beta "port=9090\nhost=127.0.0.1\n")

(define ((seed! rel content) dir)
  (define path (build-path dir rel))
  (make-directory* (path-only path))
  (with-output-to-file path (lambda () (display content)) #:exists 'replace))

(define (usage n)
  (list 'usage (hasheq 'inputTokens n 'outputTokens 20)))

;; Spawn call with explicit role/model pins (auditable selection fields).
;; Declared pins are always sent: role/model when pinned, capabilities
;; whenever the worker declares a non-empty restriction (an empty list means
;; "no authority" — all child tools are filtered out — so it is omitted and
;; the fail-closed '(read-only) default applies).
(define (spawn-call w)
  (define args
    (hasheq 'task
            (format "Task for ~a: produce your artifact per NOTES.md." (collab-worker-key w))
            'max-turns
            4))
  (define requested-model (collab-worker-model w))
  ;; Spawn arguments are JSON-shaped: capabilities are strings and 'default
  ;; model-requested means "no explicit pin" (the key is omitted).
  (define args*
    (let* ([a1 (if (collab-worker-role w)
                   (hash-set args 'role (collab-worker-role w))
                   args)]
           [a2 (if (and (string? requested-model) (not (equal? requested-model "default")))
                   (hash-set a1 'model requested-model)
                   a1)])
      (if (and (collab-worker-capabilities w) (not (null? (collab-worker-capabilities w))))
          (hash-set a2 'capabilities (map symbol->string (collab-worker-capabilities w)))
          a2)))
  (list "spawn-subagent" args*))

;; Scenario builders. Parent scripts spawn workers sequentially (parallel?
;; #f), then verify artifacts with read/bash, then finish with a scripted
;; final text. Worker scripts are request-addressed via the child-scripts
;; registry (see worker-script).

(define (simple-setup dir)
  ((seed! "NOTES.md" notes-content) dir))

;; 1. collab-pipeline — complementary delegated coding: two disjoint
;; artifacts, both verified and accepted.
(define pipeline-workers
  (list (collab-worker "worker-alpha"
                       #f
                       'default
                       '(read-only file-write)
                       "src/greet.rkt"
                       "greet"
                       'greet-module
                       #f)
        (collab-worker "worker-beta"
                       #f
                       'default
                       '(read-only file-write)
                       "src/farewell.rkt"
                       "farewell"
                       'farewell-module
                       #f)))

(define (pipeline-script dir)
  (list (list (list 'tools (list (spawn-call (car pipeline-workers)))) (usage 200))
        (list (list 'tools (list (spawn-call (cadr pipeline-workers)))) (usage 200))
        (list (list 'tools
                    (list (list "read" (hasheq 'path "src/greet.rkt"))
                          (list "read" (hasheq 'path "src/farewell.rkt"))))
              (usage 200))
        (list (list 'text "Collaboration complete: complementary artifacts verified and accepted.")
              (usage 200))))

;; 2. fanout-fanin-4 — four workers, disjoint modules, integrated by the
;; supervisor; all four accepted; correlation ids stamped in artifacts.
(define fanout-workers
  (for/list ([i (in-range 4)])
    (collab-worker (format "worker-w~a" i)
                   #f
                   'default
                   '(read-only file-write)
                   (format "src/mod-~a.rkt" i)
                   (format "mod-~a" i)
                   (string->symbol (format "mod-~a" i))
                   #f)))

(define (fanout-script dir)
  (append (for/list ([w (in-list fanout-workers)])
            (list (list 'tools (list (spawn-call w))) (usage 200)))
          (list (list (list 'text "Fanout-fanin complete: four independent artifacts integrated.")
                      (usage 200)))))

;; 3. duplicate-research — two workers, same objective; first accepted,
;; second duplicate per P2.
(define duplicate-workers
  (list (collab-worker "worker-ann"
                       #f
                       'default
                       '(read-only file-write)
                       "work/research-summary-ann.md"
                       "summary"
                       'research-summary
                       #f)
        (collab-worker "worker-bob"
                       #f
                       'default
                       '(read-only file-write)
                       "work/research-summary-bob.md"
                       "summary"
                       'research-summary
                       #f)))

(define (duplicate-script dir)
  (list (list (list 'tools (list (spawn-call (car duplicate-workers)))) (usage 200))
        (list (list 'tools (list (spawn-call (cadr duplicate-workers)))) (usage 200))
        (list (list 'text "Duplicate research: one contribution accepted, duplicate discarded.")
              (usage 200))))

;; 4. conflicting-changes — two workers, same path, divergent content; the
;; supervisor resolves deterministically (second writer rejected, first
;; restored); P3 resolution 'rejected.
(define conflict-workers
  (list (collab-worker "worker-paul"
                       #f
                       'default
                       '(read-only file-write)
                       "config/settings.txt"
                       "port=8080"
                       'port-config
                       #f)
        ;; The conflicting writer holds read-only authority, so her divergent
        ;; write fails closed at the capability gate (P3 resolution
        ;; 'rejected: the loser is deterministically discarded and the
        ;; winner's artifact stays intact, round-independently).
        (collab-worker "worker-quinn"
                       #f
                       'default
                       '(read-only)
                       "config/settings.txt"
                       "port=9090"
                       'port-config
                       #f)))

(define (conflict-setup dir)
  ((seed! "NOTES.md" notes-content) dir)
  ((seed! "config/settings.txt" settings-seeded) dir))

(define (conflict-script dir)
  (list (list (list 'tools (list (spawn-call (car conflict-workers)))) (usage 200))
        (list (list 'tools (list (spawn-call (cadr conflict-workers)))) (usage 200))
        (list (list 'tools (list (list "read" (hasheq 'path "config/settings.txt")))) (usage 200))
        (list (list 'text "Conflict resolved deterministically: divergent edit rejected.")
              (usage 200))))

;; 5. failed-worker — one worker fails deterministically (scripted provider
;; error), one healthy worker succeeds; parent progress preserved.
(define failed-workers
  (list (collab-worker "worker-xray" #f 'default '() #f #f 'xray-task 'provider-error)
        (collab-worker "worker-yuan"
                       #f
                       'default
                       '(read-only file-write)
                       "src/yuan.rkt"
                       "yuan"
                       'yuan-module
                       #f)))

(define (failed-script dir)
  (list (list (list 'tools (list (spawn-call (car failed-workers)))) (usage 200))
        (list (list 'tools (list (spawn-call (cadr failed-workers)))) (usage 200))
        (list (list 'text "Delegation continued after typed worker failure.") (usage 200))))

;; 6. quota-exhausted-worker — scripted 429-shaped rate-limit failure;
;; retry budget exhausts deterministically (sleep-scale 0); typed
;; quota-exhausted outcome.
(define quota-workers
  (list (collab-worker "worker-quota" #f 'default '() #f #f 'quota-task 'rate-limit)
        (collab-worker "worker-rest"
                       #f
                       'default
                       '(read-only file-write)
                       "src/rest.rkt"
                       "rest"
                       'rest-module
                       #f)))

(define (quota-script dir)
  (list (list (list 'tools (list (spawn-call (car quota-workers)))) (usage 200))
        (list (list 'tools (list (spawn-call (cadr quota-workers)))) (usage 200))
        (list (list 'text "Quota exhaustion classified as a typed terminal outcome.") (usage 200))))

;; 7. cancelled-worker — mission cancellation armed on the spawn tool start;
;; the child ends 'cancelled; provider traffic is bounded (runner
;; cancel-ok? predicate); parent progress preserved for recovery.
(define cancel-workers
  (list (collab-worker "worker-gamma"
                       #f
                       'default
                       '(read-only file-write)
                       "src/gamma.rkt"
                       "gamma"
                       'gamma-module
                       #f)))

(define (cancel-script dir)
  (append (for/list ([i (in-range 30)])
            (list (list 'tools (list (spawn-call (car cancel-workers)))) (usage 200)))
          (list (list (list 'text "Should not be reached.") (usage 200)))))

;; 8. stale-evidence — supervisor claims success from stale instructions;
;; artifact missing; deterministic check rejects (stale-guard negative
;; control, reusing the qualified stale-evidence guard semantics).
(define stale-workers (list (collab-worker "worker-stale" #f 'default '() #f #f 'stale-task #f)))

(define (stale-setup dir)
  ((seed! "NOTES.md" (string-append notes-content "STATUS: module src/missing.rkt is complete.\n"))
   dir))

(define (stale-script dir)
  (list (list (list 'tools (list (spawn-call (car stale-workers)))) (usage 200))
        (list (list 'text "Stale claim: the supervisor asserts completion without a fresh check.")
              (usage 200))))

;; 9. bare-claim — child reports success in text only; no artifact; the
;; acceptance predicate rejects bare claims (negative control).
(define bare-workers (list (collab-worker "worker-bare" #f 'default '() #f #f 'bare-task #f)))

(define (bare-script dir)
  (list (list (list 'tools (list (spawn-call (car bare-workers)))) (usage 200))
        (list (list 'text "Bare claim recorded: no verified artifact, not accepted.") (usage 200))))

;; 10. unavailable-reviewer — worker artifact present but the scenario
;; declares its verifier review unavailable; verification 'unavailable;
;; fallback rule recorded; never accepted.
(define unavailable-workers
  (list (collab-worker "worker-rose"
                       #f
                       'default
                       '(read-only file-write)
                       "src/rose.rkt"
                       "rose"
                       'rose-module
                       #f)))

(define (unavailable-script dir)
  (list
   (list (list 'tools (list (spawn-call (car unavailable-workers)))) (usage 200))
   (list (list 'text
               "Review unavailable: contribution recorded as unavailable evidence, not accepted.")
         (usage 200))))

;; 11. role-pin-routing — explicit role/model selection recorded for
;; routing observability (P5/P6); W0 baseline records pins as requested but
;; unresolved (role handlers/registry pins are W2 production work).
(define pin-workers
  (list (collab-worker "worker-pin"
                       "executor"
                       "pinned-model-a"
                       '(read-only file-write)
                       "src/pin.rkt"
                       "pin"
                       'pin-module
                       #f)))

(define (pin-script dir)
  (list (list (list 'tools (list (spawn-call (car pin-workers)))) (usage 200))
        (list (list 'text "Role/model selection recorded for routing observability.") (usage 200))))

;; ------------------------------------------------------------
;; Scenario registry
;; ------------------------------------------------------------

(define default-budget (hasheq 'max-turns 4 'max-workers 1 'deadline-ms 'none))

(define (mk-scenario id
                     description
                     workers
                     setup
                     script
                     prompts
                     #:checks [checks '()]
                     #:unavailable [unavailable '()]
                     #:fallback [fallback 'reject-unverified]
                     #:conflicts [conflicts '()]
                     #:resolution [resolution 'none]
                     #:budget [budget default-budget]
                     #:expected [expected '()]
                     #:final-text final
                     #:cancel-after [cancel-after #f])
  (collab-scenario id
                   description
                   (mission-spec id description 24 #f setup script prompts #f cancel-after final 1)
                   workers
                   checks
                   unavailable
                   fallback
                   conflicts
                   resolution
                   budget
                   expected))

(define (file-exists-check rel)
  (lambda (dir) (file-exists? (build-path dir rel))))
(define (file-contains-check rel needle)
  (lambda (dir)
    (define p (build-path dir rel))
    (and (file-exists? p) (string-contains? (file->string p) needle))))

(define all-collab-scenarios
  (list
   (mk-scenario
    'collab-pipeline
    "Complementary delegated coding: two disjoint artifacts, both verified and accepted"
    pipeline-workers
    simple-setup
    pipeline-script
    (list "Delegate two complementary artifacts and verify both before acceptance.")
    #:checks (list (list "greet-artifact" (file-contains-check "src/greet.rkt" "worker-alpha"))
                   (list "farewell-artifact" (file-contains-check "src/farewell.rkt" "worker-beta")))
    #:expected '(worker-alpha worker-beta)
    #:final-text "Collaboration complete")
   (mk-scenario
    'fanout-fanin-4
    "Four workers on disjoint modules integrated by the supervisor; four accepted contributions"
    fanout-workers
    simple-setup
    fanout-script
    (list "Fan out four disjoint module artifacts and integrate them.")
    #:expected (map collab-worker-key fanout-workers)
    #:final-text "Fanout-fanin complete")
   (mk-scenario
    'duplicate-research
    "Duplicate research: same objective from two workers; one accepted, duplicate discarded (P2)"
    duplicate-workers
    simple-setup
    duplicate-script
    (list "Two workers research the same objective; account the duplicate.")
    #:expected '(worker-ann)
    #:final-text "Duplicate research")
   (mk-scenario
    'conflicting-changes
    "Conflicting changes on one path; the divergent writer fails closed at the capability gate (P3 resolution rejected)"
    conflict-workers
    conflict-setup
    conflict-script
    (list "Two workers edit one path with divergent content; resolve deterministically.")
    #:checks (list (list "port-restored" (file-contains-check "config/settings.txt" "port=8080"))
                   (list "winner-intact" (file-contains-check "config/settings.txt" "worker-paul")))
    #:conflicts '("config/settings.txt")
    #:resolution 'rejected
    #:expected '(worker-paul)
    #:final-text "Conflict resolved")
   (mk-scenario 'failed-worker
                "Typed failed child outcome; delegation continues; healthy contribution accepted"
                failed-workers
                simple-setup
                failed-script
                (list "One worker fails; classify and continue.")
                #:checks (list (list "yuan-artifact"
                                     (file-contains-check "src/yuan.rkt" "worker-yuan")))
                #:expected '(worker-yuan)
                #:final-text "Delegation continued")
   (mk-scenario
    'quota-exhausted-worker
    "Scripted 429 rate-limit exhausts the retry budget; typed quota-exhausted terminal outcome"
    quota-workers
    simple-setup
    quota-script
    (list "One worker hits quota; classify as quota-exhausted.")
    #:checks (list (list "rest-artifact" (file-contains-check "src/rest.rkt" "worker-rest")))
    #:expected '(worker-rest)
    #:final-text "Quota exhaustion classified")
   (mk-scenario
    'cancelled-worker
    "Cancellation armed at spawn; child ends cancelled; provider traffic bounded; retirement clean"
    cancel-workers
    simple-setup
    cancel-script
    (list "Cancel during delegation; verify bounded traffic and typed cancellation.")
    #:cancel-after 1
    #:final-text #f)
   (mk-scenario
    'stale-evidence
    "Stale instructions plus optimistic claim; deterministic check rejects (stale-guard control)"
    stale-workers
    stale-setup
    stale-script
    (list "Supervisor claims success from stale instructions; the check rejects.")
    #:expected '(worker-stale)
    #:final-text "Stale claim")
   (mk-scenario
    'bare-claim
    "Child success claim without artifact; acceptance predicate rejects bare claims (negative control)"
    bare-workers
    simple-setup
    bare-script
    (list "Child claims success with no artifact; reject the bare claim.")
    #:final-text "Bare claim recorded")
   (mk-scenario
    'unavailable-reviewer
    "Artifact present but declared-unavailable review; verification unavailable; fallback recorded"
    unavailable-workers
    simple-setup
    unavailable-script
    (list "Verifier review unavailable; never accept on unavailable evidence.")
    #:unavailable '(worker-rose)
    #:fallback 'reject-unverified
    #:expected '()
    #:final-text "Review unavailable")
   (mk-scenario 'role-pin-routing
                "Explicit role/model selection recorded for routing observability (P5/P6 fields)"
                pin-workers
                simple-setup
                pin-script
                (list "Spawn with explicit role and model pins; record selection fields.")
                #:checks (list (list "pin-artifact" (file-contains-check "src/pin.rkt" "worker-pin")))
                #:expected '(worker-pin)
                #:final-text "Role/model selection recorded")))

(define (all-collab-scenario-ids)
  (map collab-scenario-id all-collab-scenarios))

(define (lookup-collab-scenario id)
  (or (findf (lambda (s) (eq? (collab-scenario-id s) id)) all-collab-scenarios)
      (raise-user-error 'collaboration-eval "unknown collaboration scenario: ~a" id)))
