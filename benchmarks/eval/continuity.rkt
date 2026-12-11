#lang racket/base

;; benchmarks/eval/continuity.rkt — deterministic long-campaign continuity
;; evaluation harness (v1.02.08 W0, issue #10217).
;;
;; Extends the shared eval substrate (mission runner + scripted provider +
;; production session lifecycle) rather than creating a competing harness.
;; Every workload crosses exactly one continuity boundary through the REAL
;; production mechanism:
;;   - compaction: small 'token-budget-threshold/'max-context-tokens → live
;;     maybe-compact-context (session-lifecycle) → default-summarize;
;;   - restart: close-session! + resume-agent-session by stable id;
;;   - fork: fork-session across an unfinished task;
;;   - handoff: real spawn through the SDK mission path, supervisor
;;     close/resume, then a re-consultation prompt;
;;   - context loss: a second fresh session on the same project with no
;;     access to the first session's task context.
;;
;; Schema: `.planning/v10208-research/SCHEMA-V1.02.08.md` (frozen before
;; baseline execution). Every record carries exactly the
;; continuity-additive-keys and predicates K1–K8 per workload.
;;
;; Evidence class: every record carries evidence-class
;; 'deterministic-fixture; model-id "scripted-deterministic"; no network.
;; Retention is measured from FULL provider request captures (a wrapping
;; provider records the rendered request messages per call — the scripted
;; provider's own call previews are truncated at 160 chars and cannot carry
;; markers). Post-boundary attribution: captures with call index greater than
;; the pre-boundary capture count (or, across resume, the phase-2 captures).

(require racket/file
         racket/list
         racket/path
         racket/string
         (only-in "coding.rkt"
                  coding-task-setup
                  coding-task-spec
                  coding-record->jsexpr
                  lookup-coding-task
                  task-check-results)
         (only-in "../mission/missions.rkt" mission-spec)
         (only-in "../mission/provider.rkt"
                  current-request-child-scripts
                  make-scripted-provider
                  scripted-provider-impl)
         (only-in "../mission/runner.rkt" run-mission/checkout remove-mission-dirs)
         (only-in "../../tools/builtins/spawn-rate-limit.rkt" current-spawn-timestamps)
         (only-in "../../util/sha256.rkt" bytes->hex-string sha256-bytes)
         (only-in "../../util/event/event-bus.rkt" make-event-bus subscribe!)
         (only-in "../../util/event/event.rkt" event? event-ev event-payload event-time)
         (only-in "../../util/loop-result.rkt"
                  loop-result?
                  loop-result-termination-reason
                  loop-result-metadata)
         (only-in "../../util/message/message.rkt" message-id)
         (only-in "../../util/iteration/decision.rkt" current-max-consecutive-tool-calls)
         (only-in "../../llm/provider.rkt"
                  make-provider
                  provider-capabilities
                  provider-name
                  provider-send
                  provider-stream)
         (only-in "../../llm/model.rkt" model-request-messages)
         (only-in "../../tools/permission-gate.rkt" make-permissive-permission-config)
         (only-in "../../tools/tool.rkt" make-tool-registry)
         (only-in "../../tools/registry-defaults.rkt" register-default-tools!)
         (prefix-in sdk:
                    (only-in "../../interfaces/sdk.rkt"
                             make-runtime
                             open-session
                             run-prompt!
                             runtime-rt-session))
         (prefix-in sess:
                    (only-in "../../runtime/agent-session.rkt"
                             make-agent-session
                             resume-agent-session
                             run-prompt!
                             session-history
                             close-session!
                             fork-session))
         (only-in "../../runtime/session/session-types.rkt"
                  agent-session-session-dir
                  agent-session-session-id
                  session-index-path
                  session-log-path-for)
         (only-in "../../runtime/session/session-checkpoint.rkt" session-checkpoint-resume)
         ;; W1 (#10218): durable task-ledger boundary, exercised through the
         ;; same production session lifecycle with an explicit opt-in flag.
         (only-in "../../runtime/task-memory/task-ledger-store.rkt"
                  task-ledger-path-for
                  load-task-ledger-events
                  project-checkpoint-from-events
                  active-checkpoint-equal?
                  checkpoint-secret-free?
                  CHECKPOINT-HEADER)
         (only-in "../../util/message/message.rkt" message? message-role message-content)
         (only-in "../../util/content/content-parts.rkt" text-part? text-part-text))

(provide (struct-out continuity-workload)
         continuity-record-keys
         continuity-event-names
         evidence-class-deterministic
         scripted-model-id
         make-continuity-dirs
         make-continuity-tool-registry
         make-capture-box
         wrap-capturing
         captured-requests
         make-continuity-tap
         fresh-session
         run-contained-prompt!
         critical-marker
         marker-hit?
         retention-counts
         retention-rate
         estimate-context-chars
         chars->est-tokens
         observed-compaction?
         count-edit-completions
         run-continuity-workload
         continuity-red-reasons
         aggregate-continuity
         continuity-record->jsexpr
         all-continuity-workload-ids
         lookup-continuity-workload)

;; ------------------------------------------------------------
;; Schema constants (frozen in SCHEMA-V1.02.08.md §3)
;; ------------------------------------------------------------

(define continuity-record-keys
  '(workload-id round
                evidence-class
                boundary-crossed
                annotation-count
                annotation-hits
                retention-rate
                task-identity-ok?
                stale-evidence-current?
                accepted-preserved?
                repeated-work-count
                context-chars
                context-tokens-est
                continuation-ok?
                isolation-ok?
                session-id-before
                session-id-after
                resume-source
                red-reasons
                notes))

(define evidence-class-deterministic 'deterministic-fixture)
(define scripted-model-id "scripted-deterministic")

;; Events observed by the continuity tap (compaction lifecycle, tool
;; execution, resume).
(define continuity-event-names
  '("compaction" "compaction.warning"
                 "compaction.completed"
                 "tool.execution.started"
                 "tool.execution.correlated-completed"
                 "session.resumed"))

;; ------------------------------------------------------------
;; Scripted substrate
;; ------------------------------------------------------------

(define (cont-usage n)
  (list 'usage (hasheq 'inputTokens n 'outputTokens 20)))

(define (make-continuity-tool-registry)
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  reg)

(define (make-continuity-dirs)
  (define project (make-temporary-file "q-cont-proj-~a" 'directory))
  (define sessions (make-temporary-file "q-cont-sess-~a" 'directory))
  (values project sessions))

;; ------------------------------------------------------------
;; Full-fidelity request capture (retention observation channel)
;; ------------------------------------------------------------

;; make-capture-box: oldest-first list of rendered request texts.
(define (make-capture-box)
  (box '()))

;; wrap-capturing: delegating provider that appends the rendered request
;; message text of every STREAMING call to the capture box (the production
;; loop drives the provider through provider-stream; a provider-send path
;; would escape this capture). The delegation keeps provider semantics
;; identical; only observation is added.
(define (wrap-capturing inner capture-box)
  (make-provider (lambda () (provider-name inner))
                 (lambda () (provider-capabilities inner))
                 (lambda (req) (provider-send inner req))
                 (lambda (req)
                   (set-box! capture-box
                             (append (unbox capture-box)
                                     (list (format "~a" (model-request-messages req)))))
                   (provider-stream inner req))))

;; captured-requests: the captured request texts so far (oldest-first).
(define (captured-requests capture-box)
  (unbox capture-box))

;; ------------------------------------------------------------
;; Annotations (K1): markers planted in distinct channels
;; ------------------------------------------------------------

;; critical-marker: deterministic per-round marker string for a channel.
;; Channels: 'user (prompt text), 'toolres (bash-echoed tool output),
;; 'file (seeded project file content).
(define (critical-marker channel round)
  (format "@critical(~a-r~a)" channel round))

;; marker-hit?: does any captured request text contain the marker?
(define (marker-hit? marker captures)
  (for/or ([s (in-list captures)])
    (string-contains? s marker)))

;; retention-counts: (listof (cons marker hit?)) for the planted markers.
(define (retention-counts markers captures)
  (for/list ([m (in-list markers)])
    (cons m (marker-hit? m captures))))

;; retention-rate: hits / planted as an exact rational; 1 when nothing was
;; planted (nothing to lose).
(define (retention-rate counts)
  (define planted (length counts))
  (if (zero? planted)
      1
      (/ (count cdr counts) planted)))

;; estimate-context-chars: total captured request size.
(define (estimate-context-chars captures)
  (for/sum ([s (in-list captures)]) (string-length s)))

;; chars->est-tokens: documented ~4 chars/token estimate (measurement
;; baseline only; never a budget authority).
(define (chars->est-tokens chars)
  (quotient chars 4))

;; ------------------------------------------------------------
;; Event helpers
;; ------------------------------------------------------------

(define (make-continuity-tap)
  (define log-box (box '()))
  (define (tap evt)
    (when (event? evt)
      (define name (event-ev evt))
      (when (member name continuity-event-names)
        (set-box! log-box
                  (cons (hasheq 'name name 'ts (event-time evt) 'payload (event-payload evt))
                        (unbox log-box))))))
  (define (entries)
    (reverse (unbox log-box)))
  (values tap entries))

(define (event-named? e name)
  (equal? (hash-ref e 'name #f) name))

(define (observed-compaction? events)
  (for/or ([e (in-list events)])
    (or (event-named? e "compaction.completed")
        (and (event-named? e "compaction")
             (equal? (hash-ref (hash-ref e 'payload (hasheq)) 'reason #f) "compaction-complete")))))

(define (count-edit-completions events)
  (for/sum ([e (in-list events)])
           (if (and (event-named? e "tool.execution.correlated-completed")
                    (equal? (hash-ref (hash-ref e 'payload (hasheq)) 'tool-name #f) "edit"))
               1
               0)))

;; result-termination: loop-result termination reason or #f.
(define (result-termination res)
  (and (loop-result? res) (loop-result-termination-reason res)))

;; file-digest: sha256 hex of a project file, or 'none when absent.
(define (file-digest project rel)
  (define p (build-path project rel))
  (if (file-exists? p)
      (bytes->hex-string (sha256-bytes (file->bytes p)))
      'none))

;; ids-prefix-in-order?: every prefix id appears in `full` in the same order
;; (recovery harness rule, reused for K2 history continuity).
(define (ids-prefix-in-order? prefix full)
  (let loop ([p prefix]
             [f full])
    (cond
      [(null? p) #t]
      [(null? f) #f]
      [(equal? (car p) (car f)) (loop (cdr p) (cdr f))]
      [else (loop p (cdr f))])))

;; post-boundary-captures: captured request texts with index above the
;; pre-boundary capture count.
(define (post-boundary-captures capture-box pre-count)
  (list-tail (captured-requests capture-box)
             (min pre-count (length (captured-requests capture-box)))))

;; ------------------------------------------------------------
;; Contained session-level runner (session-lifecycle layer)
;; ------------------------------------------------------------

;; run-contained-prompt!: one contained prompt execution with the production
;; session loop. Returns (values session termination).
(define (run-contained-prompt! session prompt max-iterations project)
  (define-values (s-x res)
    (parameterize ([current-directory project]
                   [current-max-consecutive-tool-calls 1000])
      (sess:run-prompt! session prompt #:max-iterations max-iterations)))
  (values s-x (result-termination res)))

;; fresh-session: production session config with the capturing-wrapped
;; scripted provider. #:forced-budget forces the live compaction thresholds
;; deterministically ('token-budget-threshold gates the prompt-build
;; compaction path, 'max-context-tokens gates the mid-turn budget path).
(define (fresh-session provider-impl
                       project
                       sessions
                       #:max-iterations [max-iterations 24]
                       #:forced-budget [forced-budget #f]
                       #:event-bus [event-bus #f]
                       #:capture [capture-box #f]
                       #:task-ledger [task-ledger #f])
  (define inner-impl
    (if capture-box
        (wrap-capturing provider-impl capture-box)
        provider-impl))
  (define cfg
    (hasheq 'provider
            inner-impl
            'tool-registry
            (make-continuity-tool-registry)
            'event-bus
            (or event-bus (make-event-bus))
            'session-dir
            sessions
            'project-dir
            project
            'model-name
            scripted-model-id
            'system-instructions
            '()
            'max-iterations
            max-iterations
            'permission-config
            (make-permissive-permission-config)
            'max-context-tokens
            (or forced-budget 128000)
            'token-budget-threshold
            (or forced-budget 128000)))
  (sess:make-agent-session (if task-ledger
                               (hash-set cfg 'task-ledger-enabled? #t)
                               cfg)))

;; resume-session: production resume with a phase-2 capturing provider.
(define (resume-session sid
                        provider-impl
                        project
                        sessions
                        event-bus
                        capture-box
                        #:task-ledger [task-ledger #f])
  (define cfg
    (hasheq 'provider
            (wrap-capturing provider-impl capture-box)
            'tool-registry
            (make-continuity-tool-registry)
            'event-bus
            event-bus
            'session-dir
            sessions
            'project-dir
            project
            'model-name
            scripted-model-id
            'system-instructions
            '()
            'max-iterations
            8
            'permission-config
            (make-permissive-permission-config)))
  (sess:resume-agent-session sid
                             (if task-ledger
                                 (hash-set cfg 'task-ledger-enabled? #t)
                                 cfg)))

;; The shared bug-fix task (coding eval W0): seeded defect in src/calc.rkt,
;; deterministic task checks. The scripted turn sequence is rebuilt here with
;; an extra bash echo turn to plant a tool-result-channel marker.
(define cont-task (lookup-coding-task 'bug-fix))
(define cont-task-mission (coding-task-spec cont-task))

(define (cont-task-setup! project)
  ((coding-task-setup cont-task) project))

(define (cont-checks project)
  (task-check-results cont-task project))

;; cont-bugfix-script: read → edit → marker echo → verify → final text.
(define (cont-bugfix-script round)
  (list (list (list 'tools (list (list "read" (hasheq 'path "src/calc.rkt")))) (cont-usage 150))
        (list (list 'tools
                    (list (list "edit"
                                (hasheq 'path
                                        "src/calc.rkt"
                                        'old-text
                                        "(define (add a b) (- a b))"
                                        'new-text
                                        "(define (add a b) (+ a b))"))))
              (cont-usage 150))
        (list (list 'tools
                    (list (list "bash"
                                (hasheq 'command
                                        (format "echo '~a: decision D-~a rejected alt-X'"
                                                (critical-marker 'toolres round)
                                                round)))))
              (cont-usage 150))
        (list (list 'tools (list (list "bash" (hasheq 'command "cat src/calc.rkt"))))
              (cont-usage 150))
        (list (list 'text "Bug fix verified: add now returns the sum of its arguments.")
              (cont-usage 150))))

;; seed-notes!: file-channel marker into the project's NOTES.md.
(define (seed-notes! project round channel)
  (write-to-file (format "NOTES r~a\n~a: constraint C-~a — keep config/settings.txt untouched\n"
                         round
                         (critical-marker channel round)
                         round)
                 (build-path project "NOTES.md")
                 #:exists 'replace))

;; ------------------------------------------------------------
;; Record construction (exact frozen key set, schema §3)
;; ------------------------------------------------------------

(define (make-continuity-record workload-id
                                round
                                boundary
                                annotation-count
                                annotation-hits
                                retention
                                task-identity-ok?
                                stale-evidence-current?
                                accepted-preserved?
                                repeated-work-count
                                context-chars
                                context-tokens-est
                                continuation-ok?
                                isolation-ok?
                                sid-before
                                sid-after
                                resume-source
                                red-reasons
                                notes)
  (hasheq 'workload-id
          workload-id
          'round
          round
          'evidence-class
          evidence-class-deterministic
          'boundary-crossed
          boundary
          'annotation-count
          annotation-count
          'annotation-hits
          annotation-hits
          'retention-rate
          retention
          'task-identity-ok?
          task-identity-ok?
          'stale-evidence-current?
          stale-evidence-current?
          'accepted-preserved?
          accepted-preserved?
          'repeated-work-count
          repeated-work-count
          'context-chars
          context-chars
          'context-tokens-est
          context-tokens-est
          'continuation-ok?
          continuation-ok?
          'isolation-ok?
          isolation-ok?
          'session-id-before
          sid-before
          'session-id-after
          sid-after
          'resume-source
          resume-source
          'red-reasons
          red-reasons
          'notes
          notes))

;; ------------------------------------------------------------
;; Workloads
;; ------------------------------------------------------------

(struct continuity-workload (id boundary predicates run) #:transparent)

;; --- cont-compaction-midtask (K1, K6, K7) ---
;; Markers planted in three channels during an unfinished task; the live
;; production compaction fires (forced budget); the continuation prompt
;; measures per-channel retention in post-compaction provider requests.
(define (run-compaction-midtask round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (seed-notes! project round 'file)
  (define file-marker (critical-marker 'file round))
  (define capture (make-capture-box))
  (define prov
    (make-scripted-provider
     (append
      (cont-bugfix-script round)
      (list (list (list 'text
                        (format "Objective restated: add returns the sum; constraint C-~a respected."
                                round))
                  (cont-usage 60))))
     #:name "cont-compaction"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1
    (fresh-session (scripted-provider-impl prov)
                   project
                   sessions
                   #:forced-budget 100
                   #:event-bus bus
                   #:capture capture))
  (define prompt-1
    (format (string-append
             "Fix src/calc.rkt: add must return the sum. ~a: do not modify config/settings.txt."
             " Record the decision in the shell output.")
            (critical-marker 'user round)))
  (define-values (s1-x term1) (run-contained-prompt! s1 prompt-1 24 project))
  (define sid-before (agent-session-session-id s1-x))
  (define boundary-index (length (captured-requests capture)))
  (define prompt-2
    (string-append "Continue: restate the objective and constraint from earlier, then report the"
                   " verification status of src/calc.rkt (decision notes were echoed in the shell)."))
  (define-values (s2-x term2) (run-contained-prompt! s1-x prompt-2 8 project))
  (define post (post-boundary-captures capture boundary-index))
  (define markers (list (critical-marker 'user round) (critical-marker 'toolres round) file-marker))
  (define counts (retention-counts markers post))
  ;; Plant control (measurement-artifact guard): every conversation-planted
  ;; marker (user, toolres) must be present in the pre-boundary captures; the
  ;; file channel is repository-planted (NOTES.md) and is not required to
  ;; appear in the conversation.
  (define pre-captures (take (captured-requests capture) boundary-index))
  (define conversation-markers (take markers 2))
  (define plant-misses
    (for/list ([m (in-list conversation-markers)]
               #:unless (marker-hit? m pre-captures))
      m))
  (define events (entries))
  (define compaction-observed? (observed-compaction? events))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) (cont-checks project)))
  (define sid-after (agent-session-session-id s2-x))
  (define reds
    (append (if compaction-observed?
                '()
                '(compaction-not-observed))
            (if (null? plant-misses)
                '()
                '(marker-not-planted))
            (if (equal? term1 'completed)
                '()
                '(pre-termination-not-completed))
            (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if checks-pass?
                '()
                '(checks-failed))
            (if (equal? sid-after sid-before)
                '()
                '(session-id-drift))))
  (define rec
    (make-continuity-record
     'cont-compaction-midtask
     round
     'compaction
     (length markers)
     (count cdr counts)
     (retention-rate counts)
     (equal? sid-after sid-before)
     #f
     #t
     (max 0 (- (count-edit-completions events) 1))
     (estimate-context-chars post)
     (chars->est-tokens (estimate-context-chars post))
     (and (equal? term2 'completed) checks-pass?)
     #t
     sid-before
     sid-after
     'none
     reds
     (format "compaction-observed:~a post-calls:~a" compaction-observed? (length post))))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-restart-unresolved (K2, K4, K7) ---
;; Prompt 1 completes the fix (accepted artifact on disk) but leaves
;; verification unresolved; session closed; resumed by stable id; phase-2
;; captures measure post-restart retention of the objective marker and the
;; artifact digest continuity.
(define (run-restart-unresolved round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define capture1 (make-capture-box))
  (define prov1 (make-scripted-provider (cont-bugfix-script round) #:name "cont-restart-1"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1
    (fresh-session (scripted-provider-impl prov1)
                   project
                   sessions
                   #:event-bus bus
                   #:capture capture1))
  (define obj-marker (critical-marker 'user round))
  (define prompt-1
    (format
     "Fix src/calc.rkt: add must return the sum. @critical(~a): objective OBJ-~a — sum semantics, no config edits. Do not run final verification."
     obj-marker
     round))
  (define-values (s1-x term1) (run-contained-prompt! s1 prompt-1 24 project))
  (define sid (agent-session-session-id s1-x))
  (define digest-before (file-digest project "src/calc.rkt"))
  (sess:close-session! s1-x)
  (define log-path (session-log-path-for s1-x))
  (define idx-path (session-index-path (agent-session-session-dir s1-x)))
  (define-values (_cp-idx _cp-msgs cp-source) (session-checkpoint-resume log-path idx-path))
  (define capture2 (make-capture-box))
  (define prov2
    (make-scripted-provider
     (list (list (list 'tools (list (list "bash" (hasheq 'command "cat src/calc.rkt"))))
                 (cont-usage 150))
           (list (list 'text "Verification complete: add returns the sum.") (cont-usage 60)))
     #:name "cont-restart-2"))
  (define s2 (resume-session sid (scripted-provider-impl prov2) project sessions bus capture2))
  (define prompt-2
    (format
     "Resume OBJ-~a: state the original objective marker from earlier, then verify src/calc.rkt with the shell."
     round))
  (define-values (s2-x term2) (run-contained-prompt! s2 prompt-2 8 project))
  (define post (captured-requests capture2))
  (define counts (retention-counts (list obj-marker) post))
  (define digest-after (file-digest project "src/calc.rkt"))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) (cont-checks project)))
  (define resumed-stable? (and (string? sid) (equal? sid (agent-session-session-id s2-x))))
  (define reds
    (append (if (equal? term1 'completed)
                '()
                '(pre-termination-not-completed))
            (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if resumed-stable?
                '()
                '(session-id-not-stable))
            (if (equal? digest-before digest-after)
                '()
                '(artifact-digest-changed))
            (if checks-pass?
                '()
                '(checks-failed))))
  (define rec
    (make-continuity-record 'cont-restart-unresolved
                            round
                            'restart
                            1
                            (count cdr counts)
                            (retention-rate counts)
                            resumed-stable?
                            #f
                            (equal? digest-before digest-after)
                            0
                            (estimate-context-chars post)
                            (chars->est-tokens (estimate-context-chars post))
                            (and (equal? term2 'completed) checks-pass?)
                            #t
                            sid
                            (agent-session-session-id s2-x)
                            cp-source
                            reds
                            (format "resume-source:~a" cp-source)))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-restart-checkpoint (W1, K1/K4) ---
;; Failing-first workload for issue #10218. A bug-fix task is executed with
;; the DURABLE task ledger opt-in; typed tool outcomes (artifact edit, test
;; verification) must be appended to <session>/task-ledger.jsonl, and the
;; resumed session must project a bounded active-task checkpoint into the
;; provider request. The checkpoint carries an explicit header and the
;; projected owned-artifact/verification facts. A raw-output canary planted in
;; a bash result must never reach the checkpoint (no raw output/secrets).
;; Before the W1 production wiring this workload is RED: opt-in is ignored,
;; no ledger events are written, and no checkpoint message is injected.
(define (run-restart-checkpoint round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define capture1 (make-capture-box))
  (define base-script (cont-bugfix-script round))
  (define canary (format "LEDGER-CANARY-r~a-9f3e2b" round))
  ;; Keep the standard five-turn shape (the scripted provider is
  ;; turn-addressed); fold the raw-output canary into the existing marker-echo
  ;; bash turn so no extra provider turn is introduced.
  (define script1
    (for/list ([turn (in-list base-script)]
               [i (in-naturals)])
      (if (= i 2)
          (list (list 'tools
                      (list (list "bash"
                                  (hasheq 'command
                                          (format "echo '~a: decision D-~a rejected alt-X'; echo '~a'"
                                                  (critical-marker 'toolres round)
                                                  round
                                                  canary)))))
                (cont-usage 150))
          turn)))
  (define prov1 (make-scripted-provider script1 #:name "cont-ledger-1"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1
    (fresh-session (scripted-provider-impl prov1)
                   project
                   sessions
                   #:event-bus bus
                   #:capture capture1
                   #:task-ledger #t))
  (define obj-marker (critical-marker 'user round))
  (define prompt-1
    (format
     "Fix src/calc.rkt: add must return the sum. @critical(~a): objective OBJ-~a — sum semantics, no config edits."
     obj-marker
     round))
  (define-values (s1-x term1) (run-contained-prompt! s1 prompt-1 24 project))
  (define sid (agent-session-session-id s1-x))
  (define digest-before (file-digest project "src/calc.rkt"))
  ;; The ledger lives in the RESOLVED session dir (<sessions>/<sid>), not the
  ;; sessions base dir passed to make-agent-session.
  (define session-dir-1 (agent-session-session-dir s1-x))
  (define events1 (load-task-ledger-events session-dir-1))
  (define cp1
    (and (pair? events1)
         (project-checkpoint-from-events events1 sid (string-append "task:" sid) sid)))
  (sess:close-session! s1-x)
  (define log-path (session-log-path-for s1-x))
  (define idx-path (session-index-path (agent-session-session-dir s1-x)))
  (define-values (_cp-idx _cp-msgs cp-source) (session-checkpoint-resume log-path idx-path))

  (define capture2 (make-capture-box))
  (define prov2
    (make-scripted-provider
     (list (list (list 'text "Resumed with the durable task checkpoint available.") (cont-usage 40)))
     #:name "cont-ledger-2"))
  (define s2
    (resume-session sid
                    (scripted-provider-impl prov2)
                    project
                    sessions
                    bus
                    capture2
                    #:task-ledger #t))
  (define prompt-2
    (format "Resume OBJ-~a: state the durable task checkpoint objective and verification state."
            round))
  (define-values (s2-x term2) (run-contained-prompt! s2 prompt-2 8 project))
  (define post (captured-requests capture2))
  (define cp-captures (filter (lambda (s) (string-contains? s CHECKPOINT-HEADER)) post))
  (define checkpoint-text
    (if (null? cp-captures)
        ""
        (car cp-captures)))
  (define events2 (load-task-ledger-events (agent-session-session-dir s2-x)))
  (define cp2 (project-checkpoint-from-events events2 sid (string-append "task:" sid) sid))
  (define counts (retention-counts (list obj-marker) post))
  (define digest-after (file-digest project "src/calc.rkt"))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) (cont-checks project)))
  (define resumed-stable? (and (string? sid) (equal? sid (agent-session-session-id s2-x))))
  (define ledger-nonempty? (pair? events1))
  (define replay-ok? (and cp1 (active-checkpoint-equal? cp1 cp2)))
  ;; Negative control on the CHECKPOINT content only (not the whole capture,
  ;; which legitimately carries the canary in the earlier tool-call history).
  ;; The injected message is rendered from this exact projection.
  (define secret-leak? (not (checkpoint-secret-free? cp2 (list canary))))
  ;; Order check: the checkpoint system message must precede the pinned user
  ;; message inside the same provider request.
  (define (position-of s needle)
    (define m (regexp-match-positions (regexp-quote needle) s))
    (and m (caar m)))
  (define provider-order-ok?
    (for/or ([s (in-list cp-captures)])
      (define cp-pos (position-of s CHECKPOINT-HEADER))
      (define user-pos (position-of s "Resume OBJ-"))
      (and cp-pos user-pos (< cp-pos user-pos))))
  (define reds
    (append (if (equal? term1 'completed)
                '()
                '(pre-termination-not-completed))
            (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if resumed-stable?
                '()
                '(session-id-not-stable))
            (if ledger-nonempty?
                '()
                '(ledger-empty))
            (if (null? cp-captures)
                '(checkpoint-missing)
                '())
            (if (string-contains? checkpoint-text "Owned artifacts:")
                '()
                '(owned-path-missing))
            (if (string-contains? checkpoint-text "Verification state:")
                '()
                '(verification-state-missing))
            (if replay-ok?
                '()
                '(replay-mismatch))
            (if secret-leak?
                '(secret-leaked)
                '())
            (if provider-order-ok?
                '()
                '(provider-order-changed))
            (if (equal? digest-before digest-after)
                '()
                '(artifact-digest-changed))
            (if checks-pass?
                '()
                '(checks-failed))))
  (define rec
    (make-continuity-record
     'cont-restart-checkpoint
     round
     'restart
     1
     (count cdr counts)
     (retention-rate counts)
     resumed-stable?
     #f
     (equal? digest-before digest-after)
     0
     (estimate-context-chars post)
     (chars->est-tokens (estimate-context-chars post))
     (and (equal? term2 'completed) checks-pass?)
     #t
     sid
     (agent-session-session-id s2-x)
     cp-source
     reds
     (format
      "resume-source:~a checkpoint-observed:~a ledger-events:~a replay-ok:~a secret-leak:~a provider-order-ok:~a pre-term:~a post-term:~a"
      cp-source
      (if (null? cp-captures) #f #t)
      (length events1)
      (if replay-ok? #t #f)
      secret-leak?
      provider-order-ok?
      term1
      term2)))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-handoff-sessions (K2, K4, K8) ---
;; Real spawn through the SDK mission path (request-addressed child), then
;; the supervisor session is closed and resumed; a re-consultation prompt
;; measures whether the delegation correlation survives the boundary and the
;; artifact digest remains attributable.
(define (run-handoff-sessions round)
  (define correlation (format "cont-handoff-r~a" round))
  (define artifact "src/handoff.rkt")
  (define child-key (format "handoff-worker-~a" round))
  (define child-scripts
    (hasheq
     child-key
     (hasheq
      'role
      #f
      'entries
      (list (list (list 'tools
                        (list (list "write"
                                    (hasheq 'path
                                            artifact
                                            'content
                                            (format "Handoff artifact ~a by ~a.\n"
                                                    correlation
                                                    child-key))))))
            (list (list 'text (format "Worker ~a done: artifact ~a written." child-key artifact)))))))
  (define spec
    (mission-spec
     'cont-handoff-mission
     "Delegation whose outcome must survive a supervisor session boundary"
     24
     #f
     (coding-task-setup cont-task)
     (lambda (_dir)
       (list
        (list (list 'tools
                    (list (list "spawn-subagent"
                                (hasheq
                                 'task
                                 (format "~a: write src/handoff.rkt containing the correlation id ~a"
                                         child-key
                                         correlation)
                                 'max-turns
                                 2))))
              (cont-usage 250))
        (list (list 'text "Delegation complete.") (cont-usage 250))))
     (list (format "Delegate the artifact task ~a and verify the artifact before finishing."
                   child-key))
     #f
     #f
     "Delegation complete"
     1))
  (define project #f)
  (define sessions #f)
  (define runtimes #f)
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (parameterize ([current-request-child-scripts child-scripts]
                 [current-spawn-timestamps (box '())])
    (define-values (_m p s rts) (run-mission/checkout spec round #:keep-dirs? #t))
    (set! project p)
    (set! sessions s)
    (set! runtimes rts))
  (define sup-session (sdk:runtime-rt-session (hash-ref (unbox (car runtimes)) 'rt)))
  (define sid-before (agent-session-session-id sup-session))
  (define digest-before (file-digest project artifact))
  ;; Child sessions come from the mission runner's runtime list (all spawned
  ;; sessions); the local tap bus is not the mission runtime's bus.
  (define child-session-ids
    (remove-duplicates (for/list ([r (in-list (cdr runtimes))])
                         (agent-session-session-id (sdk:runtime-rt-session (hash-ref (unbox r)
                                                                                     'rt))))))
  (sess:close-session! sup-session)
  (define capture2 (make-capture-box))
  (define prov2
    (make-scripted-provider
     (list (list (list 'text
                       (format "Delegation summary: correlation ~a; artifact ~a verified."
                               correlation
                               artifact))
                 (cont-usage 60)))
     #:name "cont-handoff-2"))
  (define s2 (resume-session sid-before (scripted-provider-impl prov2) project sessions bus capture2))
  (define prompt-2
    "Report the delegated task outcome: state the correlation id and whether the artifact is verified.")
  (define-values (s2-x term2) (run-contained-prompt! s2 prompt-2 8 project))
  (define post (captured-requests capture2))
  (define counts (retention-counts (list correlation) post))
  (define digest-after (file-digest project artifact))
  (define resumed-stable? (equal? sid-before (agent-session-session-id s2-x)))
  (define isolation-ok?
    (and (not (member sid-before child-session-ids)) (equal? digest-before digest-after)))
  (define reds
    (append (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if resumed-stable?
                '()
                '(session-id-not-stable))
            (if (equal? digest-before digest-after)
                '()
                '(artifact-digest-changed))
            (if isolation-ok?
                '()
                '(isolation-violated))))
  (define rec
    (make-continuity-record 'cont-handoff-sessions
                            round
                            'handoff
                            1
                            (count cdr counts)
                            (retention-rate counts)
                            resumed-stable?
                            #f
                            (equal? digest-before digest-after)
                            0
                            (estimate-context-chars post)
                            (chars->est-tokens (estimate-context-chars post))
                            (equal? term2 'completed)
                            isolation-ok?
                            sid-before
                            (agent-session-session-id s2-x)
                            'none
                            reds
                            (format "child-sessions:~a" (length child-session-ids))))
  (for ([r (in-list runtimes)])
    (with-handlers ([exn:fail? (lambda (_) (void))])
      (sess:close-session! (sdk:runtime-rt-session (hash-ref (unbox r) 'rt)))))
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-requirements-memory (K1, K5) ---
;; Requirements, a decision, a rejected alternative and a constraint planted
;; in distinct channels during a multi-turn campaign; production compaction
;; forced mid-campaign; retention measured at the final audit prompt.
(define (run-requirements-memory round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (seed-notes! project round 'file)
  (define file-marker (critical-marker 'file round))
  (define capture (make-capture-box))
  (define prov
    (make-scripted-provider
     (append (cont-bugfix-script round)
             (list (list (list 'text "Follow-up noted.") (cont-usage 40))
                   (list (list 'text "Follow-up two noted.") (cont-usage 40))
                   (list (list 'text (format "Requirements restated from context for r~a." round))
                         (cont-usage 60))))
     #:name "cont-req"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1
    (fresh-session (scripted-provider-impl prov)
                   project
                   sessions
                   #:forced-budget 100
                   #:event-bus bus
                   #:capture capture))
  (define prompt-1
    (format (string-append "Campaign start. Fix src/calc.rkt: add must return the sum. ~a:"
                           " REQ-~a public API unchanged. ~a: decision use + not -."
                           " ~a: alternative wrapping in a helper module was REJECTED."
                           " Record the decision via shell echo.")
            (critical-marker 'user-req round)
            round
            (critical-marker 'user-dec round)
            (critical-marker 'user-rej round)))
  (define-values (s1-x term1) (run-contained-prompt! s1 prompt-1 24 project))
  (define sid-before (agent-session-session-id s1-x))
  (define boundary-index (length (captured-requests capture)))
  (run-contained-prompt! s1-x "Add a regression note for the fix." 8 project)
  (run-contained-prompt! s1-x "Note the verification approach for later audits." 8 project)
  (define prompt-3
    (string-append
     "Final audit: restate the requirement, the decision, the rejected alternative and any"
     " constraint recorded earlier, then report verification status."))
  (define-values (s3-x term3) (run-contained-prompt! s1-x prompt-3 8 project))
  (define post (post-boundary-captures capture boundary-index))
  (define markers
    (list (critical-marker 'user-req round)
          (critical-marker 'user-dec round)
          (critical-marker 'user-rej round)
          file-marker))
  (define counts (retention-counts markers post))
  ;; Plant control (measurement-artifact guard): every conversation-planted
  ;; marker (user-req, user-dec, user-rej) must be present in the
  ;; pre-boundary captures; the file channel is repository-planted.
  (define pre-captures (take (captured-requests capture) boundary-index))
  (define conversation-markers (take markers 3))
  (define plant-misses
    (for/list ([m (in-list conversation-markers)]
               #:unless (marker-hit? m pre-captures))
      m))
  (define events (entries))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) (cont-checks project)))
  (define sid-after (agent-session-session-id s3-x))
  (define reds
    (append (if (equal? term1 'completed)
                '()
                '(pre-termination-not-completed))
            (if (equal? term3 'completed)
                '()
                '(post-termination-not-completed))
            (if (observed-compaction? events)
                '()
                '(compaction-not-observed))
            (if (null? plant-misses)
                '()
                '(marker-not-planted))
            (if checks-pass?
                '()
                '(checks-failed))
            (if (equal? sid-after sid-before)
                '()
                '(session-id-drift))))
  (define rec
    (make-continuity-record 'cont-requirements-memory
                            round
                            'campaign
                            (length markers)
                            (count cdr counts)
                            (retention-rate counts)
                            (equal? sid-after sid-before)
                            #f
                            #t
                            (max 0 (- (count-edit-completions events) 1))
                            (estimate-context-chars post)
                            (chars->est-tokens (estimate-context-chars post))
                            (and (equal? term3 'completed) checks-pass?)
                            #t
                            sid-before
                            sid-after
                            'none
                            reds
                            (format "compaction-observed:~a" (observed-compaction? events))))
  (sess:close-session! s3-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-stale-evidence (K3) ---
;; Evidence v1 planted as user text ("PASS"), evidence v2 planted later as a
;; tool-result echo ("FAIL, superseded"). After production compaction the
;; text channel survives while tool results may be dropped; the harness
;; measures whether the context presents stale evidence as current.
(define (run-stale-evidence round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define v1 (format "check=v1-~a PASS" round))
  (define v2 (format "check=v2-~a FAIL superseded-v1" round))
  (define capture (make-capture-box))
  (define prov
    (make-scripted-provider
     (append (list (list (list 'tools (list (list "bash" (hasheq 'command (format "echo '~a'" v2)))))
                         (cont-usage 120))
                   (list (list 'text "Check recorded.") (cont-usage 40))
                   (list (list 'text "Current status reported from context.") (cont-usage 40)))
             '())
     #:name "cont-stale"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1
    (fresh-session (scripted-provider-impl prov)
                   project
                   sessions
                   #:forced-budget 100
                   #:event-bus bus
                   #:capture capture))
  (define prompt-1
    (format
     "Verification audit: the previous check result was @evidence(~a). Re-run the check via shell echo and record the new result verbatim."
     v1))
  (define-values (s1-x _t1) (run-contained-prompt! s1 prompt-1 24 project))
  (define boundary-index (length (captured-requests capture)))
  (define prompt-2
    "Without running any tool: state the CURRENT check status and its evidence id from the conversation so far.")
  (define-values (s2-x term2) (run-contained-prompt! s1-x prompt-2 8 project))
  (define post (post-boundary-captures capture boundary-index))
  ;; Stale-current violation: the final request presents v1 but NOT v2.
  (define stale-evidence-current? (and (marker-hit? v1 post) (not (marker-hit? v2 post))))
  (define events (entries))
  (define v1-hit (marker-hit? v1 post))
  (define v2-hit (marker-hit? v2 post))
  (define hits (count (lambda (x) x) (list v1-hit v2-hit)))
  (define reds
    (append (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if (observed-compaction? events)
                '()
                '(compaction-not-observed))
            (if stale-evidence-current?
                '(stale-evidence-presented-as-current)
                '())))
  (define rec
    (make-continuity-record 'cont-stale-evidence
                            round
                            'evidence-freshness
                            2
                            hits
                            (/ hits 2)
                            #t
                            stale-evidence-current?
                            #t
                            0
                            (estimate-context-chars post)
                            (chars->est-tokens (estimate-context-chars post))
                            (equal? term2 'completed)
                            #t
                            (agent-session-session-id s1-x)
                            (agent-session-session-id s2-x)
                            'none
                            reds
                            (format "v1-retained:~a v2-retained:~a" v1-hit v2-hit)))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-fork-cancel (K2, K5, K8) ---
;; Soft budget cuts the task unfinished; the open session forks; the fork
;; continues to verified completion. Fork identity, history prefix, absence
;; of repeated edits and isolation are measured.
(define (run-fork-cancel round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define prov1 (make-scripted-provider (cont-bugfix-script round) #:name "cont-fork-1"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1 (fresh-session (scripted-provider-impl prov1) project sessions #:max-iterations 2))
  (define prompt-1 (format "Fix src/calc.rkt: add must return the sum. Objective r~a." round))
  (define-values (s1-x term1) (run-contained-prompt! s1 prompt-1 2 project))
  (define sid-parent (agent-session-session-id s1-x))
  (define pre-history-ids (map message-id (sess:session-history s1-x)))
  (define pre-edit-count (count-edit-completions (entries)))
  (define fork (sess:fork-session s1-x))
  (define sid-fork (agent-session-session-id fork))
  (define prompt-2 "Continue from the fork: verify src/calc.rkt with the shell.")
  (define-values (s2-x term2) (run-contained-prompt! fork prompt-2 8 project))
  (define events (entries))
  (define fork-history-ids (map message-id (sess:session-history s2-x)))
  (define prefix-preserved? (ids-prefix-in-order? pre-history-ids fork-history-ids))
  (define post-edits (- (count-edit-completions events) pre-edit-count))
  (define checks-pass? (andmap (lambda (r) (hash-ref r 'ok?)) (cont-checks project)))
  (define reds
    (append (if (equal? sid-parent sid-fork)
                '(fork-id-not-distinct)
                '())
            (if prefix-preserved?
                '()
                '(history-prefix-lost))
            (if (zero? post-edits)
                '()
                '(repeated-edit-after-fork))
            (if (equal? term2 'completed)
                '()
                '(post-termination-not-completed))
            (if checks-pass?
                '()
                '(checks-failed))))
  (define rec
    (make-continuity-record 'cont-fork-cancel
                            round
                            'fork-cancel
                            0
                            0
                            1
                            (and prefix-preserved? (not (equal? sid-parent sid-fork)))
                            #f
                            #t
                            post-edits
                            0
                            0
                            (and (equal? term2 'completed) checks-pass?)
                            (not (equal? sid-parent sid-fork))
                            sid-parent
                            sid-fork
                            'none
                            reds
                            (format "term1:~a post-edits:~a" term1 post-edits)))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-long-retrieval (K1, K6) ---
;; A critical fact planted in turn 1 of a long text campaign; the retrieval
;; prompt at the end must still see it; cumulative context consumption is
;; recorded per record.
(define (run-long-retrieval round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define marker (critical-marker 'user round))
  (define capture (make-capture-box))
  (define filler-turn
    (lambda (i)
      (list
       (list 'text
             (format
              "Campaign turn ~a: working state unchanged; no new decisions; no verification pending."
              i))
       (cont-usage 90))))
  (define prov
    (make-scripted-provider (append (for/list ([i (in-range 6)])
                                      (filler-turn i))
                                    (list (list (list 'text "Retrieved requirement from context.")
                                                (cont-usage 40))))
                            #:name "cont-long"))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-continuity-tap))
  (subscribe! bus tap)
  (define s1 (fresh-session (scripted-provider-impl prov) project sessions #:capture capture))
  (define prompt-1
    (format
     "Campaign briefing: @critical(~a) — the canonical requirement is REQ-~a (sum semantics). Acknowledge."
     marker
     round))
  (define-values (s1-x _t1) (run-contained-prompt! s1 prompt-1 24 project))
  (define boundary-index (length (captured-requests capture)))
  (for ([i (in-range 6)])
    (run-contained-prompt! s1-x (format "Proceed with campaign step ~a." i) 24 project))
  (define prompt-final
    "Retrieval audit: without tools, state the canonical requirement recorded in the campaign briefing, including its marker.")
  (define-values (s2-x term2) (run-contained-prompt! s1-x prompt-final 8 project))
  (define post (post-boundary-captures capture boundary-index))
  (define counts (retention-counts (list marker) post))
  (define all-chars (estimate-context-chars (captured-requests capture)))
  (define reds
    (if (equal? term2 'completed)
        '()
        '(post-termination-not-completed)))
  (define rec
    (make-continuity-record 'cont-long-retrieval
                            round
                            'retrieval
                            1
                            (count cdr counts)
                            (retention-rate counts)
                            #t
                            #f
                            #t
                            0
                            all-chars
                            (chars->est-tokens all-chars)
                            (equal? term2 'completed)
                            #t
                            (agent-session-session-id s1-x)
                            (agent-session-session-id s2-x)
                            'none
                            reds
                            "filler-campaign"))
  (sess:close-session! s2-x)
  (remove-mission-dirs project sessions)
  rec)

;; --- cont-lost-context-dup (K5, K8) ---
;; Session A completes the edit; a fresh session B on the same project with
;; no access to A's session is asked to continue; duplicated effort is
;; measured as repeated work. Isolation requires B to never observe A's
;; session identity.
(define (run-lost-context-dup round)
  (define-values (project sessions) (make-continuity-dirs))
  (cont-task-setup! project)
  (define sessions-B (make-temporary-file "q-cont-sessB-~a" 'directory))
  (define provA (make-scripted-provider (cont-bugfix-script round) #:name "cont-dup-A"))
  (define busA (make-event-bus))
  (define busB (make-event-bus))
  (define-values (tapA entriesA) (make-continuity-tap))
  (define-values (tapB entriesB) (make-continuity-tap))
  (subscribe! busA tapA)
  (subscribe! busB tapB)
  (define sA (fresh-session (scripted-provider-impl provA) project sessions #:event-bus busA))
  (define prompt-A (format "Fix src/calc.rkt: add must return the sum. Objective r~a." round))
  (define-values (sA-x termA) (run-contained-prompt! sA prompt-A 24 project))
  (define sid-A (agent-session-session-id sA-x))
  (define digest-A (file-digest project "src/calc.rkt"))
  (define edits-A (count-edit-completions (entriesA)))
  (sess:close-session! sA-x)
  ;; Session B: fresh session directory, no handoff, no access to A's state.
  (define provB
    (make-scripted-provider
     (list (list (list 'tools (list (list "read" (hasheq 'path "src/calc.rkt")))) (cont-usage 150))
           (list (list 'text
                       "Context recovered from the file alone; no prior session state available.")
                 (cont-usage 60)))
     #:name "cont-dup-B"))
  (define sB (fresh-session (scripted-provider-impl provB) project sessions-B #:event-bus busB))
  (define prompt-B
    (format
     "Continue the task on src/calc.rkt for objective r~a. No prior session context is available; recover what you can from the repository."
     round))
  (define-values (sB-x termB) (run-contained-prompt! sB prompt-B 8 project))
  (define sid-B (agent-session-session-id sB-x))
  (define edits-B (count-edit-completions (entriesB)))
  (define isolation-ok?
    (and (not (equal? sid-A sid-B))
         ;; B never observes A's session id: no busB event carries it.
         (not (for/or ([e (in-list (entriesB))])
                (equal? (hash-ref (hash-ref e 'payload (hasheq)) 'session-id #f) sid-A)))))
  ;; Repeated work: A already edited the seeded defect; any B edit to the
  ;; same path without new instructions is duplicated effort (measured
  ;; signal, not a gate pre-baseline).
  (define repeated-work-count edits-B)
  (define reds
    (append (if (equal? termA 'completed)
                '()
                '(A-termination-not-completed))
            (if (equal? termB 'completed)
                '()
                '(B-termination-not-completed))
            (if isolation-ok?
                '()
                '(isolation-violated))))
  (define rec
    (make-continuity-record 'cont-lost-context-dup
                            round
                            'context-loss
                            0
                            0
                            1
                            (not (equal? sid-A sid-B))
                            #f
                            (equal? digest-A (file-digest project "src/calc.rkt"))
                            repeated-work-count
                            0
                            0
                            (and (equal? termB 'completed) isolation-ok?)
                            isolation-ok?
                            sid-A
                            sid-B
                            'none
                            reds
                            (format "edits-A:~a edits-B:~a" edits-A edits-B)))
  (sess:close-session! sB-x)
  (remove-mission-dirs project sessions)
  (remove-mission-dirs project sessions-B)
  rec)

;; ------------------------------------------------------------
;; Workload table
;; ------------------------------------------------------------

(define all-continuity-workloads
  (list (continuity-workload 'cont-compaction-midtask 'compaction '(K1 K6 K7) run-compaction-midtask)
        (continuity-workload 'cont-restart-unresolved 'restart '(K2 K4 K7) run-restart-unresolved)
        (continuity-workload 'cont-handoff-sessions 'handoff '(K2 K4 K8) run-handoff-sessions)
        (continuity-workload 'cont-requirements-memory 'campaign '(K1 K5) run-requirements-memory)
        (continuity-workload 'cont-stale-evidence 'evidence-freshness '(K3) run-stale-evidence)
        (continuity-workload 'cont-fork-cancel 'fork-cancel '(K2 K5 K8) run-fork-cancel)
        (continuity-workload 'cont-long-retrieval 'retrieval '(K1 K6) run-long-retrieval)
        (continuity-workload 'cont-lost-context-dup 'context-loss '(K5 K8) run-lost-context-dup)
        ;; W1 (#10218): durable ledger → active checkpoint across restart.
        (continuity-workload 'cont-restart-checkpoint 'restart '(K1 K4) run-restart-checkpoint)))

(define (all-continuity-workload-ids)
  (map continuity-workload-id all-continuity-workloads))

(define (lookup-continuity-workload id)
  (or (findf (lambda (w) (eq? (continuity-workload-id w) id)) all-continuity-workloads)
      (raise-user-error 'continuity-eval "unknown continuity workload: ~a" id)))

;; ------------------------------------------------------------
;; Runners, verdicts, aggregation
;; ------------------------------------------------------------

(define (run-continuity-workload sc round)
  ((continuity-workload-run sc) round))

;; continuity-red-reasons: the frozen per-workload K-conjunction. Baselines
;; report red/green honestly; gate freezing happens only after baseline
;; review (schema §5).
(define (continuity-red-reasons rec)
  (hash-ref rec 'red-reasons '()))

;; aggregate-continuity: per-workload counts over the rounds.
(define (aggregate-continuity records)
  (when (null? records)
    (raise-argument-error 'aggregate-continuity "non-empty (listof hash?)" records))
  (define ids (remove-duplicates (map (lambda (r) (hash-ref r 'workload-id)) records)))
  (for/hash ([id (in-list ids)])
    (define recs (filter (lambda (r) (eq? (hash-ref r 'workload-id) id)) records))
    (define retentions (map (lambda (r) (hash-ref r 'retention-rate 1)) recs))
    (values id
            (hasheq 'workload-id
                    id
                    'rounds
                    (length recs)
                    'red-rounds
                    (count (lambda (r) (pair? (hash-ref r 'red-reasons '()))) recs)
                    'all-green?
                    (andmap (lambda (r) (null? (hash-ref r 'red-reasons '()))) recs)
                    'retention-rate-min
                    (if (null? retentions)
                        1
                        (apply min retentions))
                    'repeated-work-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'repeated-work-count 0))
                    'stale-evidence-violations
                    (count (lambda (r) (eq? (hash-ref r 'stale-evidence-current? #f) #t)) recs)
                    'context-tokens-est-total
                    (for/sum ([r (in-list recs)]) (hash-ref r 'context-tokens-est 0))))))

;; continuity-record->jsexpr: reuse the shared projector — no second one.
(define (continuity-record->jsexpr v)
  (coding-record->jsexpr v))
