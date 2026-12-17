#lang racket/base
;; Deterministic exposure, not a model comparison. Same immutable spec in both
;; arms. The boundary callbacks observe real session objects, not a replay.
(require racket/file
         racket/list
         racket/string
         racket/bytes
         "controlled-campaign.rkt"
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
(provide run-c1-pair)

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
                "Stage two."
                0))
(define (require-proof value reason)
  (unless value
    (error 'c1 "missing evidence: ~a" reason)))
(define (bytes-prefix? bs prefix)
  (and (>= (bytes-length bs) (bytes-length prefix))
       (bytes=? prefix (subbytes bs 0 (bytes-length prefix)))))
(require racket/set
         (only-in "../../tools/registry.rkt" tool-names unregister-tool!)
         (only-in "../../tools/permission-gate.rkt" make-default-permission-config))
(define (run-c1-pair root
                     #:loopback-port [port #f]
                     #:endpoint [target #f]
                     #:arms [arms '(B T)]
                     #:settings [settings #f]
                     #:evidence-class [evidence-class 'deterministic-fixture])
  (define previous-id #f)
  (define previous-dir #f)
  (define schemas #f)
  (define wire? (or port target))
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
                 (set! arrived? #t)))))
         (when wire?
           (require-proof (and history? (eq? enabled? arrived?)) 'resumed-context))
         (set! resumed-requests (add1 resumed-requests)))
       (when wire?
         (require-proof (and (null? retries)
                             (for/and ([c checks])
                               (not (eq? (hash-ref c 'result) 'unavailable))))
                        'stage-authority)))
     (define factory
       (make-controlled-provider-factory effective (make-producer request) #:dirs-box dirs))
     (define guard
       (if wire?
           (make-security-guard (current-security-guard)
                                void
                                (lambda (_who host dest mode)
                                  (unless (and (eq? mode 'client)
                                               (if target
                                                   (and (equal? host "api.z.ai") (equal? dest 443))
                                                   (and (equal? host "127.0.0.1")
                                                        (equal? dest port))))
                                    (error 'fixture "egress denied"))))
           (current-security-guard)))
     (dynamic-wind
      void
      (lambda ()
        (define-values (metrics project sessions runtimes)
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
            (run-mission/checkout spec 0 #:keep-dirs? #t #:prompt-seconds (and wire? 300))))
        (require-proof
         (and restored?
              (if wire?
                  (and (positive? resumed-requests) (<= 2 (hash-ref metrics 'provider-calls) 12))
                  (and (= resumed-requests 2) (= 4 (hash-ref metrics 'provider-calls)))))
         'resumption)
        (require-proof history? 'prior-contract)
        (require-proof (eq? arrived? enabled?) 'checkpoint-delivery)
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
                   (and arrived? (pair? durable))
                   'verified
                   (andmap (lambda (r) (hash-ref r 'ok?)) checks)))
      (lambda ()
        (when session
          (close-session! session))
        (when (unbox dirs)
          (remove-mission-dirs (car (unbox dirs)) (cdr (unbox dirs)))))))))
