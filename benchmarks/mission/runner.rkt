#lang racket/base

;; benchmarks/mission/runner.rkt — mission execution, instrumentation and
;; metric computation.
;;
;; A mission run:
;;   1. builds a fresh temp project + session dir (deterministic fixtures);
;;   2. creates scripted providers and instrumented runtimes via the SDK;
;;   3. taps the event bus for tool/turn lifecycle timestamps;
;;   4. runs the mission prompts through the production session loop;
;;   5. computes phase metrics: provider-wait vs tool-coverage vs q-local
;;      overhead, dispatch latencies, turn gaps, CPU/GC/memory, request and
;;      token counts, and the deterministic outcome check. Provider-wait is
;;      measured at the provider boundary: for streaming responses it includes
;;      per-chunk q-side reducer work between generator pulls.

(require racket/file
         racket/format
         racket/list
         racket/dict
         racket/port
         racket/contract
         racket/string
         json
         "provider.rkt"
         "missions.rkt"
         (only-in "../../interfaces/sdk.rkt"
                  make-runtime
                  open-session
                  run-prompt!
                  runtime-rt-session
                  make-cancellation-token
                  cancel-token!)
         (only-in "../../util/event/event-bus.rkt" make-event-bus subscribe!)
         ;; v1.03.12 P1 (T1-T4): allowlisted bounded gate telemetry only.
         (only-in "../../runtime/context-assembly/completion-gate-telemetry.rkt"
                  completion-gate-telemetry-event?
                  completion-gate-telemetry-allowed-fields
                  valid-completion-gate-event?
                  json-safe-telemetry-event)
         (only-in "../../util/iteration/decision.rkt" current-max-consecutive-tool-calls)
         (only-in "../../util/event/event.rkt"
                  event?
                  event-event
                  event-payload
                  event-time
                  event-session-id)
         (only-in "../../util/loop-result.rkt" loop-result? loop-result-messages)
         (only-in "../../util/message/message.rkt" message? message-role message-content)
         (only-in "../../util/content/content-parts.rkt" text-part? text-part-text)
         (only-in "../../tools/permission-gate.rkt" make-permissive-permission-config)
         (only-in "../../runtime/agent-session.rkt" close-session!)
         (only-in "../../runtime/session/session-types.rkt"
                  agent-session-config
                  agent-session-session-id)
         (only-in "../../runtime/session/session-mutation.rkt" guarded-set-config!))

(provide (contract-out
          [run-mission (->* (mission-spec? exact-nonnegative-integer?) (#:keep-dirs? boolean?) hash?)]
          [run-mission/checkout
           (->* (mission-spec? exact-nonnegative-integer?)
                (#:keep-dirs? boolean?
                              #:prompt-seconds (or/c #f exact-positive-integer?)
                              #:interrupt-when (or/c #f procedure?))
                (values hash? path? path? (listof any/c)))]
          [remove-mission-dirs (-> path-string? path-string? void?)]
          [aggregate-workload (->* ((listof hash?)) (#:rounds exact-nonnegative-integer?) hash?)]
          [read-vmhwm-kb (-> exact-nonnegative-integer?)]
          [median (-> (listof real?) (or/c real? #f))]
          [percentile (-> (listof real?) real? (or/c real? #f))]
          [interval-coverage-ms (-> (listof (cons/c real? real?)) real?)]))

;; v1.03.00 W1: provider-factory seam. The default factory reproduces the
;; original scripted-provider path exactly; controlled real-model runs inject
;; a factory that returns a wrapped real provider impl plus its accounting.
;; Eval-only hooks. No new runtime event payloads, and no policy decisions.
(define current-mission-boundary (make-parameter void))
(define current-mission-retry (make-parameter void))
(provide current-mission-boundary
         current-mission-retry
         current-provider-factory
         current-mission-config-extras
         provider-accounting-records
         provider-accounting-input-tokens
         provider-accounting-output-tokens)

;; ------------------------------------------------------------
;; Event tap
;; ------------------------------------------------------------

;; Records the lifecycle events needed for phase attribution. Payloads are
;; trimmed to the fields used by metric computation to bound memory.
(provide make-event-tap)

(define (make-event-tap)
  (define log-box (box '()))
  (define (tap evt)
    (when (event? evt)
      (define name (event-event evt))
      (when (equal? name "auto-retry.start")
        (define payload (event-payload evt))
        ((current-mission-retry)
         (and (hash? payload) (hash-ref payload 'errorType (hash-ref payload 'error-type #f)))))
      (when (completion-gate-telemetry-event? name)
        (define payload (event-payload evt))
        (when (valid-completion-gate-event? payload)
          (define bounded
            (for/hasheq ([k (in-list completion-gate-telemetry-allowed-fields)]
                         #:when (hash-has-key? payload k))
              (values k (hash-ref payload k))))
          (set-box! log-box (cons (json-safe-telemetry-event
                                   (hash-set* bounded 'name name 'ts (event-time evt)))
                                  (unbox log-box)))))
      (when (member name
                    '("tool.execution.started" "tool.execution.completed"
                                               "tool.execution.correlated-completed"
                                               "turn.completed"
                                               "model.stream.completed"
                                               "context.assembled"
                                               "session.updated"
                                               "session.started"
                                               "tool.dispatch.timeout"
                                               "subagent.terminal"))
        (define payload (event-payload evt))
        ;; Typed events serialize camelCase JSON keys; raw session events
        ;; use the q-internal hyphenated keys. Normalize both here.
        (define (payload-ref hyphen camel)
          (and (hash? payload) (hash-ref payload hyphen (hash-ref payload camel #f))))
        (define entry
          (hasheq 'name
                  name
                  'ts
                  (event-time evt)
                  'tool-call-id
                  (payload-ref 'tool-call-id 'toolCallId)
                  'tool-name
                  (payload-ref 'tool-name 'toolName)
                  'duration-ms
                  (payload-ref 'duration-ms 'durationMs)))
        ;; v1.02.07 W0 (#10211): typed subagent terminal fields when present,
        ;; consumed by the collaboration harness for delegation outcomes.
        ;; Existing entries keep their exact shape; these keys only appear on
        ;; subagent.terminal events.
        (define entry*
          (if (equal? name "subagent.terminal")
              (hash-set* entry
                         'terminal-status
                         (payload-ref 'terminal-status 'terminalStatus)
                         'subagent-session-id
                         (payload-ref 'session-id 'sessionId)
                         'child-id
                         (payload-ref 'child-id 'childId)
                         'turns-used
                         (payload-ref 'turns-used 'turnsUsed)
                         'content-digest
                         (payload-ref 'content-digest 'contentDigest)
                         'model-digest
                         (payload-ref 'model-digest 'modelDigest)
                         'role-source
                         (payload-ref 'role-source 'roleSource))
              entry))
        (set-box! log-box (cons entry* (unbox log-box))))))
  (define (entries)
    (reverse (unbox log-box)))
  (values tap entries))

;; ------------------------------------------------------------
;; Metric helpers
;; ------------------------------------------------------------

(define (interval-coverage-ms intervals)
  ;; intervals: (listof (cons start end)); returns union wall coverage
  (define sorted (sort (filter (lambda (iv) (<= (car iv) (cdr iv))) intervals) < #:key car))
  (let loop ([ivs sorted]
             [total 0.0]
             [cur-start #f]
             [cur-end #f])
    (cond
      [(null? ivs)
       (if cur-start
           (+ total (- cur-end cur-start))
           total)]
      [else
       (define iv (car ivs))
       (cond
         [(not cur-start) (loop (cdr ivs) total (car iv) (cdr iv))]
         [(<= (car iv) cur-end) (loop (cdr ivs) total cur-start (max cur-end (cdr iv)))]
         [else (loop (cdr ivs) (+ total (- cur-end cur-start)) (car iv) (cdr iv))])])))

(define (median xs)
  (define sorted (sort (filter real? xs) <))
  (cond
    [(null? sorted) #f]
    [(even? (length sorted))
     (/ (+ (list-ref sorted (sub1 (/ (length sorted) 2))) (list-ref sorted (/ (length sorted) 2))) 2)]
    [else (list-ref sorted (floor (/ (length sorted) 2)))]))

(define (percentile xs p)
  (define sorted (sort (filter real? xs) <))
  (if (null? sorted)
      #f
      (list-ref sorted
                (min (sub1 (length sorted)) (inexact->exact (floor (* (/ p 100) (length sorted))))))))

(define (mean xs)
  (define real-xs (filter real? xs))
  (if (null? real-xs)
      #f
      (/ (apply + real-xs) (length real-xs))))

(define (read-vmhwm-kb)
  (with-handlers ([exn:fail? (lambda (_) 0)])
    (define status (file->lines "/proc/self/status"))
    (define line (findf (lambda (l) (string-prefix? l "VmHWM:")) status))
    (if line
        (let ([m (regexp-match #rx"[0-9]+" line)])
          (if m
              (string->number (car m))
              0))
        0)))

;; ------------------------------------------------------------
;; Phase attribution helpers
;; ------------------------------------------------------------

;; Dispatch latency for each tool start: distance from the most recent
;; provider call end at or before the tool start.
(define (dispatch-latencies tool-starts provider-records)
  (define ends (map (lambda (r) (hash-ref r 't-end)) provider-records))
  (for/list ([ts (in-list tool-starts)])
    (define prior
      (for/fold ([best #f])
                ([e (in-list ends)]
                 #:when (and (<= e ts) (or (not best) (> e best))))
        e))
    (if prior
        (- ts prior)
        #f)))

;; Turn gaps: gap between consecutive provider calls (q-local work between
;; provider requests).
(define (turn-gaps provider-records)
  (let loop ([recs provider-records]
             [prev-end #f]
             [gaps '()])
    (cond
      [(null? recs) (reverse gaps)]
      [else
       (define r (car recs))
       (define gap
         (if prev-end
             (- (hash-ref r 't-start) prev-end)
             #f))
       (loop (cdr recs)
             (hash-ref r 't-end)
             (if gap
                 (cons gap gaps)
                 gaps))])))

(define (provider-wait-total records)
  (for/sum ([r (in-list records)]) (hash-ref r 'wait-ms)))

;; Harness preview serialization is measured at the provider boundary and is
;; neither provider wait nor q-local reasoning work. Injected accounting
;; sources that do not report it contribute zero.
(define (provider-preview-total records)
  (for/sum ([r (in-list records)]) (hash-ref r 'preview-ms 0.0)))

;; Tool intervals are matched by tool-call-id, not position: completion
;; order differs from start order in parallel batches. The correlated
;; completion event carries the authoritative duration-ms.
(define (tool-intervals events)
  (define starts
    (for/hash ([e (in-list events)]
               #:when (and (equal? (hash-ref e 'name) "tool.execution.started")
                           (hash-ref e 'tool-call-id #f)))
      (values (hash-ref e 'tool-call-id) (hash-ref e 'ts))))
  (for/list ([e (in-list events)]
             #:when (equal? (hash-ref e 'name) "tool.execution.correlated-completed"))
    (define id (hash-ref e 'tool-call-id #f))
    (define start (and id (hash-ref starts id #f)))
    (define duration (hash-ref e 'duration-ms 0))
    (if (and start (real? duration))
        (cons start (+ start (max 0 duration)))
        (cons 0 0))))

;; ------------------------------------------------------------
;; Mission execution
;; ------------------------------------------------------------

(define (make-temp-mission-dirs)
  (define project (make-temporary-file "q-mission-proj-~a" 'directory))
  (define sessions (make-temporary-file "q-mission-sess-~a" 'directory))
  (values project sessions))

(define (remove-mission-dirs project sessions)
  (with-handlers ([exn:fail? (lambda (_) (void))])
    (delete-directory/files project #:must-exist? #f))
  (with-handlers ([exn:fail? (lambda (_) (void))])
    (delete-directory/files sessions #:must-exist? #f)))

;; ------------------------------------------------------------
;; Provider-factory seam (v1.03.00 W1)
;; ------------------------------------------------------------

;; A factory receives the mission spec and the two temp dirs and returns
;; three values: the gen:provider impl, an accounting source, and the
;; permission config. The default below is the original scripted path, so
;; all existing scripted benchmarks stay byte-identical.
(define (default-provider-factory spec project _sessions)
  (define script ((mission-spec-script spec) project))
  (define prov (make-scripted-provider script #:name (symbol->string (mission-spec-name spec))))
  (values (scripted-provider-impl prov) prov (make-permissive-permission-config)))

(define current-provider-factory (make-parameter default-provider-factory))

;; v1.03.00 W3: per-mission session-config additions. The default is empty so
;; every existing scripted benchmark stays byte-identical; controlled arms set
;; only the explicitly documented activation flags for that arm.
(define current-mission-config-extras (make-parameter (hasheq)))

;; Generic accounting accessors. A scripted-provider source takes the exact
;; same code path as before; an injected source is a hash of thunks with the
;; same semantics (call-records / input-tokens / output-tokens).
(define (provider-accounting-records src)
  (cond
    [(scripted-provider? src) (provider-call-records src)]
    [(hash? src) ((hash-ref src 'call-records (lambda () '())))]
    [else '()]))

(define (provider-accounting-input-tokens src)
  (cond
    [(scripted-provider? src) (provider-input-tokens src)]
    [(hash? src) ((hash-ref src 'input-tokens (lambda () 0)))]
    [else 0]))

(define (provider-accounting-output-tokens src)
  (cond
    [(scripted-provider? src) (provider-output-tokens src)]
    [(hash? src) ((hash-ref src 'output-tokens (lambda () 0)))]
    [else 0]))

;; One instrumented runtime: provider + bus + tap + token. Backed by a
;; mutable hash so the resume path can swap in the reopened runtime.
(define (make-instrumented-runtime spec project sessions)
  (define-values (provider-impl provider-accounting permission-config)
    ((current-provider-factory) spec project sessions))
  (define bus (make-event-bus))
  (define-values (tap entries) (make-event-tap))
  (subscribe! bus tap)
  (define token (make-cancellation-token))
  (define init-start (current-inexact-milliseconds))
  (define rt
    (make-runtime #:provider provider-impl
                  #:session-dir sessions
                  #:event-bus bus
                  #:max-iterations (mission-spec-max-iterations spec)
                  #:permission-config permission-config
                  #:cancellation-token token
                  #:project-dir project))
  (define rt-open (open-session rt))
  (for ([(key value) (in-hash (current-mission-config-extras))])
    (define sess (runtime-rt-session rt-open))
    (guarded-set-config! sess (dict-set (agent-session-config sess) key value)))
  (when (mission-spec-parallel? spec)
    (define sess (runtime-rt-session rt-open))
    (guarded-set-config! sess (dict-set (agent-session-config sess) 'parallel-tools #t)))
  ((current-mission-boundary) 'opened (runtime-rt-session rt-open) project)
  (define init-ms (- (current-inexact-milliseconds) init-start))
  (define info (make-hasheq))
  (hash-set! info 'provider provider-accounting)
  (hash-set! info 'bus bus)
  (hash-set! info 'entries entries)
  (hash-set! info 'token token)
  (hash-set! info 'rt rt-open)
  (hash-set! info 'init-ms init-ms)
  (hash-set! info 'resume-ms 0)
  (box info))

(define (extract-result-text result)
  (cond
    [(string? result) result]
    [(loop-result? result)
     (define msgs (loop-result-messages result))
     (define asst (filter (lambda (m) (and (message? m) (eq? (message-role m) 'assistant))) msgs))
     (if (null? asst)
         ""
         (string-join (for/list ([p (in-list (message-content (last asst)))]
                                 #:when (text-part? p))
                        (text-part-text p))
                      ""))]
    [else (format "~a" result)]))

;; run-mission/checkout: execute one round of one workload and return
;; (values metrics project sessions runtimes). With #:keep-dirs? #f (default)
;; the sessions are closed and the temp dirs removed before returning, and
;; the returned handles are dead; with #t the caller owns cleanup
;; (close-session! per runtime + remove-mission-dirs).
(require (only-in racket/sandbox call-with-limits))
(define (run-mission/checkout spec
                              round
                              #:keep-dirs? [keep-dirs? #f]
                              #:prompt-seconds [seconds #f]
                              #:interrupt-when [interrupt-when #f])
  (define name (mission-spec-name spec))
  (define-values (project sessions) (make-temp-mission-dirs))
  ((mission-spec-setup spec) project)
  (define prompts (mission-spec-prompts spec))
  (define resume? (mission-spec-resume? spec))
  (define cancel-after (mission-spec-cancel-after-tool-events spec))
  (define concurrent (if (equal? name 'concurrent-2) 2 1))

  ;; One runtime per concurrent session.
  (define runtimes
    (for/list ([i (in-range concurrent)])
      (make-instrumented-runtime spec project sessions)))
  (define init-ms (for/sum ([r (in-list runtimes)]) (hash-ref (unbox r) 'init-ms)))

  ;; Cancellation arming on the first runtime (single-session cancel workload).
  (define tool-start-count (box 0))
  (when (exact-nonnegative-integer? cancel-after)
    (subscribe! (hash-ref (unbox (car runtimes)) 'bus)
                (lambda (evt)
                  (when (and (event? evt) (equal? (event-event evt) "tool.execution.started"))
                    (set-box! tool-start-count (add1 (unbox tool-start-count)))
                    (when (>= (unbox tool-start-count) cancel-after)
                      (cancel-token! (hash-ref (unbox (car runtimes)) 'token)))))))

  ;; Session id for resume workloads: read from the session struct.
  (define sid
    (and resume?
         (agent-session-session-id (runtime-rt-session (hash-ref (unbox (car runtimes)) 'rt)))))

  (define half
    (if resume?
        (max 1 (quotient (length prompts) 2))
        (length prompts)))
  (define cpu0 (current-process-milliseconds))
  (define gc0 (current-gc-milliseconds))
  (define mission-start (current-inexact-milliseconds))

  ;; Run prompts round-robin across runtimes; concurrent missions interleave
  ;; prompts on independent sessions, everything else runs on runtime 0.
  (define final-texts '())
  (define restarted? (box #f))
  (for ([prompt (in-list prompts)]
        [pi (in-naturals)])
    (define rtd (list-ref runtimes (modulo pi concurrent)))
    (define p-start (current-inexact-milliseconds))
    (define-values (_rt-next result)
      (parameterize ([current-directory project]
                     [current-max-consecutive-tool-calls 1000])
        (define (run!)
          (run-prompt! (hash-ref (unbox rtd) 'rt) prompt))
        (if seconds
            (call-with-limits seconds #f run!)
            (run!))))
    (define p-end (current-inexact-milliseconds))
    (set! final-texts (cons (extract-result-text result) final-texts))
    ;; Resume workloads close and reopen the session once. Without an
    ;; explicit callback the historical fixed half-point is preserved.
    ;; With a callback, interruption is driven by independently verified
    ;; partial progress rather than a scripted tool sequence.
    (define resume-now
      (and resume?
           (not (unbox restarted?))
           (if interrupt-when
               (interrupt-when project
                               (runtime-rt-session (hash-ref (unbox rtd) 'rt))
                               pi
                               result
                               (length (provider-accounting-records (hash-ref (unbox rtd)
                                                                              'provider))))
               (= pi (sub1 half)))))
    (when resume-now
      (set-box! restarted? #t)
      (define rt-cur (hash-ref (unbox rtd) 'rt))
      (close-session! (runtime-rt-session rt-cur))
      (define r-start (current-inexact-milliseconds))
      (unless (string? sid)
        (error 'run-mission/checkout "resume workload: no session id captured"))
      ((current-mission-boundary) 'closed (runtime-rt-session rt-cur) project)
      (define rt-resumed (open-session rt-cur sid))
      (define resumed (runtime-rt-session rt-resumed))
      (for ([(key value) (in-hash (current-mission-config-extras))])
        (guarded-set-config! resumed (dict-set (agent-session-config resumed) key value)))
      ((current-mission-boundary) 'reopened resumed project)
      (hash-set! (unbox rtd) 'rt rt-resumed)
      (hash-set! (unbox rtd) 'resume-ms (- (current-inexact-milliseconds) r-start))))

  (define mission-end (current-inexact-milliseconds))
  (define cpu1 (current-process-milliseconds))
  (define gc1 (current-gc-milliseconds))

  ;; Outcome validation: final-texts is newest-first, so the last prompt's
  ;; text is `car`. Cancellation and spawn workloads get structural checks
  ;; in addition to the scripted final text.
  (define expected (mission-spec-final-text spec))
  (define last-text (and (pair? final-texts) (car final-texts)))
  (define all-events (append* (map (lambda (r) ((hash-ref (unbox r) 'entries))) runtimes)))
  (define all-provider-records
    (append* (map (lambda (r) (provider-accounting-records (hash-ref (unbox r) 'provider)))
                  runtimes)))
  (define spawn-count
    (for/sum ([e (in-list all-events)] #:when
                                       (and (equal? (hash-ref e 'name) "tool.execution.started")
                                            (equal? (hash-ref e 'tool-name #f) "spawn-subagent")))
             1))
  (define text-ok?
    (cond
      [(not expected) #t]
      [else (and (string? last-text) (string-contains? last-text expected))]))
  (define spawn-ok? (>= spawn-count (mission-spec-expected-min-spawns spec)))
  (define cancel-ok?
    (or (not (exact-nonnegative-integer? cancel-after))
        (<= (length all-provider-records) (+ cancel-after 2))))
  (define expected-ok? (and text-ok? spawn-ok? cancel-ok?))

  (define metrics
    (compute-metrics name
                     round
                     all-events
                     all-provider-records
                     mission-start
                     mission-end
                     init-ms
                     (hash-ref (unbox (car runtimes)) 'resume-ms)
                     (- cpu1 cpu0)
                     (- gc1 gc0)
                     (for/sum ([r (in-list runtimes)])
                              (provider-accounting-input-tokens (hash-ref (unbox r) 'provider)))
                     (for/sum ([r (in-list runtimes)])
                              (provider-accounting-output-tokens (hash-ref (unbox r) 'provider)))
                     expected-ok?
                     last-text))
  (unless keep-dirs?
    (for ([r (in-list runtimes)])
      (with-handlers ([exn:fail? (lambda (_) (void))])
        (close-session! (runtime-rt-session (hash-ref (unbox r) 'rt))))))
  (unless keep-dirs?
    (remove-mission-dirs project sessions))
  (values metrics project sessions runtimes))

;; run-mission: behavior-preserving wrapper around run-mission/checkout that
;; discards the checkout handles and returns only the metrics hash.
(define (run-mission spec round #:keep-dirs? [keep-dirs? #f])
  (define-values (metrics _project _sessions _runtimes)
    (run-mission/checkout spec round #:keep-dirs? keep-dirs?))
  metrics)

;; compute-metrics: assemble the metrics hash from raw event log + provider
;; records + wall/CPU observations.
(define (compute-metrics name
                         round
                         events
                         provider-records
                         mission-start
                         mission-end
                         init-ms
                         resume-ms
                         cpu-ms
                         gc-ms
                         input-tokens
                         output-tokens
                         expected-ok?
                         final-text)
  (define tool-starts
    (for/list ([e (in-list events)]
               #:when (equal? (hash-ref e 'name) "tool.execution.started"))
      (hash-ref e 'ts)))
  (define intervals (tool-intervals events))
  (define total-wall (- mission-end mission-start))
  (define provider-wait (provider-wait-total provider-records))
  (define provider-preview (provider-preview-total provider-records))
  (define tool-coverage (interval-coverage-ms intervals))
  (define dispatch-lat (dispatch-latencies tool-starts provider-records))
  (define gaps (turn-gaps provider-records))
  (hasheq 'workload
          name
          'round
          round
          'status
          (if expected-ok? 'ok 'mismatch)
          'wall-ms
          total-wall
          'init-ms
          init-ms
          'resume-ms
          resume-ms
          'provider-calls
          (length provider-records)
          'provider-wait-ms
          provider-wait
          'tool-coverage-ms
          tool-coverage
          'tool-count
          (length intervals)
          'provider-input-tokens
          input-tokens
          'provider-output-tokens
          output-tokens
          'q-local-overhead-ms
          (- total-wall provider-wait tool-coverage)
          'provider-preview-ms
          provider-preview
          'q-local-excl-preview-ms
          (- total-wall provider-wait tool-coverage provider-preview)
          'dispatch-latency-mean-ms
          (mean dispatch-lat)
          'dispatch-latency-p50-ms
          (median dispatch-lat)
          'dispatch-latency-max-ms
          (let ([reals (filter real? dispatch-lat)]) (and (pair? reals) (apply max reals)))
          'turn-gap-mean-ms
          (mean gaps)
          'turn-gap-p50-ms
          (median gaps)
          'turn-gap-max-ms
          (let ([reals (filter real? gaps)]) (and (pair? reals) (apply max reals)))
          'turn-gaps-ms
          gaps
          'cpu-ms
          cpu-ms
          'gc-ms
          gc-ms
          'mem-hwm-kb
          (read-vmhwm-kb)
          'final-text
          final-text))

;; aggregate-workload: per-workload aggregate over rounds.
(define (aggregate-workload rounds #:rounds [expected-rounds 0])
  (when (null? rounds)
    (error 'aggregate-workload "no rounds recorded"))
  (define wall-ms-list (map (lambda (h) (hash-ref h 'wall-ms)) rounds))
  (define q-local-list (map (lambda (h) (hash-ref h 'q-local-overhead-ms)) rounds))
  (define q-local-excl-list
    (map (lambda (h) (hash-ref h 'q-local-excl-preview-ms (hash-ref h 'q-local-overhead-ms))) rounds))
  (define provider-preview-list (map (lambda (h) (hash-ref h 'provider-preview-ms 0.0)) rounds))
  (define provider-wait-list (map (lambda (h) (hash-ref h 'provider-wait-ms)) rounds))
  (define tool-cov-list (map (lambda (h) (hash-ref h 'tool-coverage-ms)) rounds))
  (define dispatch-list
    (filter values (map (lambda (h) (hash-ref h 'dispatch-latency-p50-ms)) rounds)))
  (define gap-list (filter values (map (lambda (h) (hash-ref h 'turn-gap-p50-ms)) rounds)))
  (define init-list (map (lambda (h) (hash-ref h 'init-ms)) rounds))
  (define resume-list (filter values (map (lambda (h) (hash-ref h 'resume-ms)) rounds)))
  (define cpu-list (map (lambda (h) (hash-ref h 'cpu-ms)) rounds))
  (define gc-list (map (lambda (h) (hash-ref h 'gc-ms)) rounds))
  (hasheq 'rounds
          (length rounds)
          'wall-ms-p50
          (median wall-ms-list)
          'wall-ms-p90
          (percentile wall-ms-list 90)
          'q-local-overhead-ms-p50
          (median q-local-list)
          'q-local-excl-preview-ms-p50
          (median q-local-excl-list)
          'provider-preview-ms-p50
          (median provider-preview-list)
          'q-local-overhead-ms-p90
          (percentile q-local-list 90)
          'provider-wait-ms-p50
          (median provider-wait-list)
          'tool-coverage-ms-p50
          (median tool-cov-list)
          'dispatch-latency-p50
          (median dispatch-list)
          'turn-gap-p50
          (median gap-list)
          'init-ms-p50
          (median init-list)
          'resume-ms-p50
          (median resume-list)
          'cpu-ms-p50
          (median cpu-list)
          'gc-ms-p50
          (median gc-list)
          'all-ok?
          (andmap (lambda (h) (eq? (hash-ref h 'status) 'ok)) rounds)))
