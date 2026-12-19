#lang racket/base
;; Deterministic exposure, not a model comparison. Same immutable spec in both
;; arms. The boundary callbacks observe real session objects, not a replay.
(require racket/file
         racket/list
         racket/string
         racket/bytes
         "controlled-campaign.rkt"
         (only-in "campaign-accounting.rkt" campaign-state)
         "real-provider.rkt"
         "behavioral-oracle.rkt"
         "economy.rkt"
         "../mission/runner.rkt"
         "../mission/missions.rkt"
         (only-in "../../llm/model.rkt" model-request-messages model-request-tools)
         (only-in "../../tools/scheduler-execution.rkt" current-committed-tool-observer)
         (only-in "../../runtime/agent-session.rkt" close-session!)
         "../../runtime/session/session-types.rkt"
         "../../runtime/task-memory/task-ledger-store.rkt"
         "../../runtime/task-memory/types.rkt"
         (only-in "../../util/message/message.rkt" message-content)
         (only-in "../../util/content/content-parts.rkt" text-part-text))
(provide run-c1-pair
         failure-outcome
         c1-progress-interrupt?
         current-suppress-checkpoint?)

;; Test seam only: production never suppresses an observed checkpoint.
(define current-suppress-checkpoint? (make-parameter #f))

(define parser
  (string-append
   "#lang racket/base\n(require racket/string)\n(provide parse)\n"
   "(define (parse x) (and (string? x) (let ([s (string-trim x)]) (and (not (equal? s \"\")) s))))\n"))
(define renderer
  "#lang racket/base\n(require \"parse.rkt\")\n(provide render)\n(define (render n x) (define s (parse x)) (and s (format \"~a. ~a\" n s)))\n")
(define (script _dir)
  (define (write-turn path src)
    (list (list 'tools (list (list "write" (hasheq 'path path 'content src))))))
  (list (write-turn "parse.rkt" parser)
        '((text "Stage one."))
        (write-turn "render.rkt" renderer)
        '((text "Stage two."))))
(define spec
  (mission-spec 'c1-restart
                "C1 interrupted integration"
                6
                #f
                (lambda (dir)
                  (unless (null? (directory-list dir))
                    (error 'fixture "dirty seed")))
                script
                (list (behavior-prompt 'parser) (behavior-prompt 'renderer))
                #t
                #f
                #f
                0))
;; Live/wire tasks are goal-directed, not scripted. The prompts name only
;; operations the harness actually permits; they never mention the capability
;; under test or the checkpoint produced by session restoration.
(define wire-parser-prompt
  (string-append (behavior-prompt 'parser)
                 " Work only in the current project directory. The only available tools are"
                 " read and write. Use write to create parse.rkt as a complete Racket module;"
                 " read is available if you need to inspect it. Do not use a shell, an edit"
                 " tool, delegation, or any path outside the project. Any correct"
                 " implementation is acceptable; reply when you are finished."))
(define wire-render-prompt
  (string-append (behavior-prompt 'renderer)
                 " Work only in the current project directory. The only available tools are"
                 " read and write. Keep parse.rkt intact and use write to create render.rkt as"
                 " a complete Racket module. Do not use a shell, an edit tool, delegation, or"
                 " any path outside the project. Any correct implementation is acceptable;"
                 " reply when you are finished."))
(define wire-spec
  (mission-spec 'c1-restart
                "C1 interrupted integration (autonomous)"
                12
                #f
                (lambda (dir)
                  (unless (null? (directory-list dir))
                    (error 'fixture "dirty seed")))
                (lambda (_dir) '())
                (list wire-parser-prompt wire-render-prompt)
                #t
                #f
                #f
                0))
(define (require-proof value reason)
  (unless value
    (error 'c1 "missing evidence: ~a" reason)))
(define (bytes-prefix? bs prefix)
  (and (>= (bytes-length bs) (bytes-length prefix))
       (bytes=? prefix (subbytes bs 0 (bytes-length prefix)))))
(define (parser-passed? dir)
  (define outcomes (behavioral-results 'parser dir))
  (and (pair? outcomes)
       (for/and ([r (in-list outcomes)])
         (hash-ref r 'ok? #f))))
;; Progress is driven only by verified parser success, never by prompt index.
(define (c1-progress-interrupt? enabled? parser-passed?)
  (and enabled? parser-passed?))

(define (failure-outcome message)
  (cond
    [(string-contains? message "missing-capability-exercise") 'missing-capability-exercise]
    [(or (string-contains? message "accounting uncertainty")
         (string-contains? message "accounting failure"))
     'accounting-uncertainty]
    [(string-contains? message "task-failure") 'task-failure]
    [(or (string-contains? message "ceiling")
         (string-contains? message "deadline")
         (string-contains? message "overflow")
         (string-contains? message "unbounded"))
     'budget-exhaustion]
    [(or (string-contains? message "denied") (string-contains? message "permission"))
     'tool-policy-refusal]
    [(or (string-contains? message "stream")
         (string-contains? message "identity")
         (string-contains? message "auth")
         (string-contains? message "network")
         (string-contains? message "infrastructure"))
     'infrastructure-failure]
    [else 'invalid-experimental-evidence]))
(define (unresolved-attempts root arm)
  ;; A settled failure row has no measured actual either, but it carries an
  ;; explicit disposition and end-ms. Only rows with neither are unresolved.
  (for/list ([row (in-list (hash-ref (campaign-state root) 'attempts '()))]
             #:when (and (equal? (symbol->string arm) (hash-ref row 'arm #f))
                         (not (hash-ref row 'actual #f))
                         (not (hash-ref row 'identity-disposition #f))))
    row))
(define (classify-exn! outcome-box root arm denied e)
  (when outcome-box
    (set-box! outcome-box
              (cond
                [(pair? (unresolved-attempts root arm)) 'accounting-uncertainty]
                [(positive? denied) 'tool-policy-refusal]
                [else (failure-outcome (exn-message e))]))))
(define (prepend-accounting-uncertainty root arm e)
  (if (and (pair? (unresolved-attempts root arm))
           (not (string-prefix? (exn-message e) "accounting uncertainty:")))
      (exn:fail (format "accounting uncertainty: unresolved attempt; ~a" (exn-message e))
                (exn-continuation-marks e))
      e))
(require racket/set
         (only-in "../../tools/registry.rkt" tool-names unregister-tool!)
         (only-in "../../tools/permission-gate.rkt" make-default-permission-config))
(define (run-c1-pair root
                     #:loopback-port [port #f]
                     #:endpoint [target #f]
                     #:arms [arms '(B T)]
                     #:settings [settings #f]
                     #:evidence-class [evidence-class 'deterministic-fixture]
                     #:progress-interrupt? [progress-interrupt? #f]
                     #:outcome-box [outcome-box #f])
  (define previous-id #f)
  (define previous-dir #f)
  (define schemas #f)
  (define wire? (or port target))
  (define active-spec (if target wire-spec spec))
  (define wire-tools '("read" "write"))
  (call-with-offline-pair
   root
   'task
   #:loopback-port port
   #:endpoint target
   #:arms arms
   #:settings settings
   #:evidence-class evidence-class
   (lambda (arm cfg make-producer)
     (define enabled? (eq? arm 'T))
     (define denied 0)
     (define approved 0)
     (define check-rows '())
     ;; No shell, delegated tool, host edit backup or arbitrary path. These
     ;; are the final immutable arguments after scheduler validation.
     (define (allow? name args)
       (define rel (hash-ref args 'path #f))
       (cond
         [(and (member name '("read" "write"))
               (member rel
                       (if restored?
                           '("parse.rkt" "render.rkt")
                           '("parse.rkt")))
               (equal? (simplify-path (current-directory)) (path->directory-path previous-dir))
               (not (link-exists? (build-path previous-dir rel))))
          (set! approved (add1 approved))
          #t]
         [else
          (set! denied (add1 denied))
          #f]))
     (define effective
       (if wire?
           (struct-copy controlled-config
                        cfg
                        [tool-set wire-tools]
                        [flags '(bounded-r)]
                        [permission-config
                         (make-default-permission-config #:auto-approved (set)
                                                         #:callback allow?
                                                         #:policy-mode 'strict)])
           cfg))
     (define dirs (box #f))
     (define session #f)
     (define original #f)
     (define prefix #f)
     (define durable '())
     (define expected #f)
     (define checks '())
     (define restored? #f)
     (define resumed-requests 0)
     (define arrived? #f)
     (define history? #f)
     (define prior-parser #f)
     (define reads 0)
     (define rewrites 0)
     (define retries '())
     (define-values (observe report) (make-economy root))
     (define (track name args)
       (when restored?
         (cond
           [(equal? name "read") (set! reads (add1 reads))]
           [(and (member name '("edit" "write")) (equal? (hash-ref args 'path #f) "parse.rkt"))
            (set! rewrites (add1 rewrites))]))
       (observe name args))
     (define (parser-revision dir)
       (define path (build-path dir "parse.rkt"))
       (and (file-exists? path)
            (not (link-exists? path))
            (<= (file-size path) 65536)
            (call-with-input-file path sha256-bytes)))
     (define (check! dir label)
       (define start (current-inexact-monotonic-milliseconds))
       (define outcomes (behavioral-results label dir))
       (set! checks (append checks outcomes))
       (when wire?
         (define integration? (eq? label 'renderer))
         (define revision
           (cond
             [integration? 3]
             [(equal? prior-parser (parser-revision dir)) 1]
             [else 2]))
         (define reason
           (cond
             [integration? "integration"]
             [restored? "recheck"]
             [else "stage-end"]))
         (define ms (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) start))))
         (set! check-rows
               (cons (hasheq 'revision
                             revision
                             'reason
                             reason
                             'ms
                             ms
                             'result
                             (symbol->string (hash-ref (car outcomes) 'result)))
                     check-rows))))
     (define (boundary phase sess dir)
       (set! session sess)
       (when wire?
         (define registry (agent-session-tool-registry sess))
         (define allowed (controlled-config-tool-set effective))
         (for ([name (tool-names registry)]
               #:unless (member name allowed))
           (unregister-tool! registry name))
         (require-proof (equal? (sort allowed string<?) (sort (tool-names registry) string<?))
                        'tool-set))
       (define sid (agent-session-session-id sess))
       (define store (agent-session-session-dir sess))
       (define events (load-task-ledger-events store))
       (require-proof (eq? enabled? (task-ledger-enabled? (agent-session-config sess)))
                      'effective-config)
       (case phase
         [(opened)
          (require-proof
           (and (null? events) (not (equal? previous-id sid)) (not (equal? previous-dir dir)))
           'isolation)
          (set! previous-id sid)
          (set! previous-dir dir)
          (set! original sess)
          (set!-values (observe report) (make-economy dir))]
         [(closed)
          (set! prior-parser (parser-revision dir))
          (check! dir 'parser)
          (set! prefix (file->bytes (session-log-path-for sess)))
          (set! durable events)
          (require-proof (eq? enabled? (pair? events)) 'classified-append)
          (for ([e events])
            (require-proof (and (equal? sid (task-ledger-event-session-id e))
                                (equal? sid (task-ledger-event-branch-id e))
                                (equal? (string-append "task:" sid) (task-ledger-event-task-id e)))
                           'scope))]
         [(reopened)
          (require-proof (and (not (eq? original sess))
                              (equal? previous-id sid)
                              (equal? previous-dir dir)
                              (positive? (bytes-length prefix))
                              (bytes-prefix? (file->bytes (session-log-path-for sess)) prefix)
                              (equal? durable events))
                         'stable-prefix)
          (when enabled?
            (define cp (project-checkpoint-from-events events sid (string-append "task:" sid) sid))
            (set! expected (text-part-text (car (message-content (checkpoint->message cp)))))
            (require-proof (string-contains? expected "parse.rkt") 'artifact-knowledge))
          (when (current-suppress-checkpoint?)
            (set! arrived? #f))
          (set! restored? #t)]))
     (define (request req)
       (unless schemas
         (set! schemas (model-request-tools req)))
       (require-proof (equal? schemas (model-request-tools req)) 'tool-schemas)
       (when restored?
         (when (zero? resumed-requests)
           (for ([m (model-request-messages req)])
             (define text (hash-ref m 'content #f))
             (when (string? text)
               (when (and (equal? (hash-ref m 'role) "user")
                          (string-contains? text (behavior-prompt 'parser)))
                 (set! history? #t))
               (when (and (equal? (hash-ref m 'role) "system")
                          (string-contains? text "# Active task checkpoint"))
                 (require-proof (and expected (string-contains? text expected)) 'matching-checkpoint)
                 (unless (current-suppress-checkpoint?)
                   (set! arrived? #t))))))
         ;; Missing prior task history is always invalid. Whether the C1
         ;; checkpoint arrived is classified at the end of the arm so a
         ;; missing capability exercise gets its own outcome class.
         (when wire?
           (require-proof history? 'resumed-context))
         (set! resumed-requests (add1 resumed-requests)))
       (when wire?
         (require-proof (and (null? retries)
                             (for/and ([c checks])
                               (not (eq? (hash-ref c 'result) 'unavailable))))
                        'stage-authority)))
     ;; Interrupt on the first independently verified parser-passing partial
     ;; state, regardless of prompt index. The production runner still owns
     ;; close-session!/open-session restoration. Index-zero-only interruption
     ;; made multi-prompt runs skip the required resumption branch entirely.
     (define (progress? project _session _index _final _calls)
       (c1-progress-interrupt? progress-interrupt? (parser-passed? project)))
     (define factory
       (make-controlled-provider-factory effective (make-producer request) #:dirs-box dirs))
     (define guard
       (if wire?
           (make-security-guard
            (current-security-guard)
            void
            (lambda (_who host dest mode)
              (define loopback-port
                (and
                 target
                 (let ([m (regexp-match #px"^http://127[.]0[.]0[.]1:([0-9]{1,5})/api/coding/paas/v4$"
                                        target)])
                   (and m (string->number (cadr m))))))
              (unless (and
                       (eq? mode 'client)
                       (cond
                         [(not target) (and (equal? host "127.0.0.1") (equal? dest port))]
                         [loopback-port (and (equal? host "127.0.0.1") (equal? dest loopback-port))]
                         [else (and (equal? host "api.z.ai") (equal? dest 443))]))
                (error 'fixture "egress denied"))))
           (current-security-guard)))
     (with-handlers ([exn:fail? (lambda (e)
                                  (classify-exn! outcome-box root arm denied e)
                                  (raise (prepend-accounting-uncertainty root arm e)))])
       (dynamic-wind
        void
        (lambda ()
          (define-values (metrics project sessions runtimes)
            (with-handlers ([exn:fail? (lambda (e)
                                         (classify-exn! outcome-box root arm denied e)
                                         (raise e))])
              (parameterize ([current-provider-factory factory]
                             [current-mission-boundary boundary]
                             [current-mission-retry (lambda (r)
                                                      (when (< (length retries) 17)
                                                        (set! retries (cons r retries))))]
                             [current-security-guard guard]
                             [current-environment-variables (if wire?
                                                                (make-environment-variables)
                                                                (current-environment-variables))]
                             [current-committed-tool-observer track])
                (run-mission/checkout active-spec
                                      0
                                      #:keep-dirs? #t
                                      #:prompt-seconds (and wire? 300)
                                      #:interrupt-when (and progress-interrupt? progress?)))))
          ;; Accounting uncertainty is primary. An unresolved row makes any
          ;; resumption or lifecycle judgment secondary and untrustworthy.
          (define pending (unresolved-attempts root arm))
          (when (pair? pending)
            (error 'c1 "accounting uncertainty: unresolved attempt"))
          ;; A settled failure is the fault. It must be reported before the
          ;; resumption proof, which otherwise mislabels it as missing evidence.
          (define failed-rows
            (for/list ([row (in-list (hash-ref (campaign-state root) 'attempts '()))]
                       #:when (and (equal? (symbol->string arm) (hash-ref row 'arm #f))
                                   (member (hash-ref row 'identity-disposition #f)
                                           '("infrastructure-failure" "accounting-failure"
                                                                      "conflict"
                                                                      "mismatch"
                                                                      "unavailable"))))
              row))
          (when (pair? failed-rows)
            (define row (car failed-rows))
            (define disposition (hash-ref row 'identity-disposition))
            (error 'c1
                   "~a: ~a (~a)"
                   (if (equal? disposition "accounting-failure")
                       "accounting failure"
                       "provider infrastructure failure")
                   disposition
                   (hash-ref row 'failure-stage "unclassified")))
          (require-proof
           (and restored?
                (if wire?
                    (and (positive? resumed-requests) (<= 2 (hash-ref metrics 'provider-calls) 12))
                    (and (= resumed-requests 2) (= 4 (hash-ref metrics 'provider-calls)))))
           'resumption)
          (require-proof history? 'prior-contract)
          (require-proof (bytes-prefix? (file->bytes (session-log-path-for session)) prefix)
                         'append-only)
          (check! project 'parser)
          (check! project 'renderer)
          (define economy (report checks (reverse retries)))
          (define operations (length (hash-ref economy 'operations)))
          (require-proof (if wire?
                             (and (= approved operations)
                                  (= (+ approved denied) (hash-ref metrics 'tool-count))
                                  (<= (+ approved denied) 64))
                             (= 2 operations (hash-ref metrics 'tool-count)))
                         'tool-coverage)
          (define verification-ok? (andmap (lambda (r) (hash-ref r 'ok?)) checks))
          (define task-complete?
            (and verification-ok? prior-parser (equal? prior-parser (parser-revision project))))
          (define c1-exercised? (and arrived? (pair? durable)))
          (define outcome
            (cond
              [(not task-complete?) (if (positive? denied) 'tool-policy-refusal 'task-failure)]
              [(not (eq? arrived? enabled?)) 'missing-capability-exercise]
              [else 'verified-task-completion]))
          ;; A missing capability exercise is never exported as evidence. Other
          ;; non-pass outcomes remain inspectable offline; the live driver
          ;; rejects every outcome except verified-task-completion.
          (when (eq? outcome 'missing-capability-exercise)
            (require-proof #f (symbol->string outcome)))
          (define fresh-events (load-task-ledger-events (agent-session-session-dir session)))
          (require-proof (if enabled?
                             (and (> (length fresh-events) (length durable))
                                  (equal? durable (take fresh-events (length durable))))
                             (null? fresh-events))
                         'ledger-continuation)
          (hash-set* (if wire?
                         (hasheq 'checks
                                 (reverse check-rows)
                                 'denied
                                 denied
                                 'completed-streams
                                 (hash-ref metrics 'provider-calls)
                                 'observed-input
                                 (hash-ref metrics 'provider-input-tokens)
                                 'observed-output
                                 (hash-ref metrics 'provider-output-tokens))
                         (hasheq))
                     'task
                     "c1-restart-v2"
                     'stage-one-passed
                     (hash-ref (first checks) 'ok?)
                     'prior-artifact-retained
                     (and prior-parser (equal? prior-parser (parser-revision project)))
                     'post-restart-reads
                     reads
                     'post-restart-rewrites
                     rewrites
                     'economy
                     economy
                     'restored
                     restored?
                     'history-contract
                     history?
                     'checkpoint-arrived
                     arrived?
                     'ledger-events
                     (length durable)
                     'c1-exercised
                     c1-exercised?
                     'outcome
                     (symbol->string outcome)
                     'verified
                     (eq? outcome 'verified-task-completion)))
        (lambda ()
          (when session
            (close-session! session))
          (when (unbox dirs)
            (remove-mission-dirs (car (unbox dirs)) (cdr (unbox dirs))))))))))
