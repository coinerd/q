#lang racket/base
;; v2 offline qualification. The old CLI and credential path are retired.
;; There is deliberately no producer/config override on the dispatch path.
(require racket/cmdline
         racket/generator
         racket/list
         json
         "coding.rkt"
         "real-provider.rkt"
         "campaign-accounting.rkt"
         "../mission/provider.rkt"
         "../mission/missions.rkt"
         (only-in "../mission/runner.rkt" current-mission-config-extras current-mission-retry)
         "../../llm/provider.rkt"
         "../../llm/model.rkt")
(provide run-campaign
         call-with-offline-pair
         load-campaign-config
         campaign-ceilings-check!
         jsonable)

;; Historical characterization only. Never used to authorize or price v2.
(define (load-campaign-config
         [path (build-path (current-directory) "benchmarks/eval/controlled-campaign-config.rktd")])
  (define (decode v)
    (cond
      [(or (boolean? v) (number? v) (string? v)) v]
      [(and (pair? v) (list? v))
       (case (car v)
         [(quote) (cadr v)]
         [(hasheq) (apply hasheq (map decode (cdr v)))]
         [(hash) (apply hash (map decode (cdr v)))]
         [(cons) (apply cons (map decode (cdr v)))]
         [else (error 'fixture "unsupported historical config")])]
      [else (error 'fixture "invalid historical config")]))
  (parameterize ([read-accept-reader #f]
                 [read-accept-lang #f]
                 [read-accept-graph #f])
    (decode (call-with-input-file path read))))
(define (jsonable v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(path? v) (path->string v)]
    [(hash? v)
     (for/hasheq ([(k x) (in-hash v)])
       (values (if (symbol? k)
                   k
                   (string->symbol (format "~a" k)))
               (jsonable x)))]
    [(pair? v) (cons (jsonable (car v)) (jsonable (cdr v)))]
    [else v]))
(define (campaign-ceilings-check! totals campaign _cfg)
  (for ([field ceiling-field-names])
    (enforce-ceiling! field (hash-ref totals field 0) (hash-ref campaign field))))

(define model "glm-5.3-flash")
(define cfg
  (make-controlled-config #:authorized? #t
                          #:evidence-class 'deterministic-fixture
                          #:identity
                          (make-controlled-identity #:requested-provider model
                                                    #:effective-provider model
                                                    #:requested-model model
                                                    #:effective-model model
                                                    #:requested-reasoning "default-no-override"
                                                    #:effective-reasoning "default-no-override")
                          #:ceilings (make-controlled-ceilings #:input-tokens 110000
                                                               #:output-tokens 4000
                                                               #:provider-quota 12
                                                               #:spend-usd 1.26
                                                               #:retries 1
                                                               #:wall-ms 600000)
                          #:tool-set '("read" "edit" "write" "bash")))

;; A fixture turn has a single declared final usage snapshot, no adapter
;; retries and no transport. Only this bounded scripted stream is buffered;
;; a live stream cannot be qualified by its normalized chunks.
(define (producer dispatch purpose on-request [register! void])
  (lambda (spec project _sessions)
    (define script ((mission-spec-script spec) project))
    (register! (length script))
    (for ([turn script])
      (for ([item turn]
            #:when (eq? (car item) 'usage))
        (define u (cadr item))
        (unless (and (<= 0 (hash-ref u 'inputTokens) 1024) (<= 0 (hash-ref u 'outputTokens) 256))
          (error 'fixture "usage outside fixture bounds"))))
    (define impl (scripted-provider-impl (make-scripted-provider script #:name model)))
    (define remaining (length script))
    (define (send req thunk)
      (unless (positive? remaining)
        (error 'fixture "unscheduled request"))
      (set! remaining (sub1 remaining))
      (on-request req)
      (dispatch purpose 1024 256 thunk))
    (make-provider
     (lambda () (provider-name impl))
     (lambda () (provider-capabilities impl))
     (lambda (req)
       (send req
             (lambda ()
               (define response (provider-send impl req))
               (unless (equal? model (model-response-model response))
                 (error 'fixture "wrong identity"))
               (values response (model-response-usage response)))))
     (lambda (req)
       (define chunks
         (send req
               (lambda ()
                 (define next (provider-stream impl req))
                 (let loop ([prior '()]
                            [done? #f]
                            [usage #f])
                   (define c (next))
                   (cond
                     [(not c)
                      (unless done?
                        (error 'fixture "partial stream"))
                      (values (reverse prior) usage)]
                     [(or done?
                          (>= (length prior) 64)
                          (and (stream-chunk-usage c) (not (stream-chunk-done? c))))
                      (error 'fixture "ambiguous stream")]
                     [else (loop (cons c prior) (stream-chunk-done? c) (stream-chunk-usage c))])))))
       (generator ()
                  (for ([c chunks])
                    (yield c))
                  #f)))))

(require racket/string
         (only-in "../../llm/token-budget.rkt" estimate-text-tokens))
;; Estimate JSON components once each. No prompts, schemas or identifiers
;; retained; these diagnostics never participate in reservation arithmetic.
(define (assembly req)
  (define (size datum)
    (estimate-text-tokens (jsexpr->string datum)))
  (define totals
    (hasheq 'schemas
            (size (model-request-tools req))
            'checkpoint
            0
            'system
            0
            'user
            0
            'assistant
            0
            'tool
            0
            'other
            0))
  (for/fold ([h totals]) ([m (model-request-messages req)])
    (define text (hash-ref m 'content #f))
    (define group
      (case (hash-ref m 'role #f)
        [("system")
         (if (and (string? text) (string-contains? text "# Active task checkpoint"))
             'checkpoint
             'system)]
        [("user") 'user]
        [("assistant") 'assistant]
        [("tool") 'tool]
        [else 'other]))
    (hash-update h group (lambda (n) (+ n (size m))))))
(define (call-with-offline-pair root purpose run)
  (define records
    (for/list ([arm '(B T)])
      (call-with-campaign-arm
       root
       arm
       (lambda (dispatch)
         (parameterize ([current-coding-price-table (hash model (cons 10 40))]
                        [current-request-child-scripts (hasheq)]
                        [current-mission-config-extras
                         (hasheq 'task-ledger-enabled?
                                 (eq? arm 'T)
                                 'context-selection-authority-enabled?
                                 #f
                                 'compaction-entity-preservation-enabled?
                                 #f
                                 'memory-staleness-filter-enabled?
                                 #f
                                 'contribution-acceptance-enabled?
                                 #f)])
           (define expected 0)
           (define (register! n)
             (unless (and (zero? expected) (<= 1 n 12))
               (error 'fixture "unscheduled worker or attempt"))
             (set! expected n))
           (define assemblies '())
           (define (make-producer observe)
             (producer dispatch
                       purpose
                       (lambda (req)
                         (set! assemblies (cons (assembly req) assemblies))
                         (observe req))
                       register!))
           (define raw (run arm cfg make-producer))
           (unless (= (length assemblies) expected)
             (error 'fixture "assembly coverage"))
           (define record (hash-set raw 'assemblies (reverse assemblies)))
           (define rows
             (filter (lambda (r) (equal? (symbol->string arm) (hash-ref r 'arm)))
                     (hash-ref (campaign-state root) 'attempts)))
           (define result (hash-set* record 'arm (symbol->string arm) 'requests rows))
           (unless (and (= expected (length rows))
                        (null? (hash-ref (hash-ref result 'economy) 'retry-classes))
                        (<= (bytes-length (jsexpr->bytes result)) 131072)
                        (hash-ref (hash-ref result 'economy) 'complete))
             (error 'fixture "incomplete evidence"))
           result)))))
  (hasheq 'version
          2
          'evidence-class
          "deterministic-fixture"
          'records
          records
          'totals
          (campaign-totals (campaign-state root))))

(define (run-campaign #:root root
                      #:stage [stage 'smoke]
                      #:task [task 'bug-fix]
                      #:repo-dir [repo (current-directory)])
  (unless (and (memq stage '(smoke task)) (memq task (all-coding-task-names)))
    (error 'fixture "unsupported schedule"))
  (call-with-offline-pair root
                          stage
                          (lambda (_arm config make-producer)
                            (define rec
                              (run-controlled-coding-task (behavioral-coding-task task)
                                                          0
                                                          config
                                                          (make-producer void)
                                                          #:repo-dir repo))
                            (when (hash-ref rec 'infra-failure?)
                              (error 'fixture "infrastructure failure"))
                            (hasheq 'task
                                    (symbol->string task)
                                    'verified
                                    (hash-ref rec 'verified-completion?)
                                    'economy
                                    (hash-ref rec 'economy)))))

(module+ main
  (command-line
   #:program "q controlled campaign"
   #:args ()
   (displayln "Live campaign closed. Only deterministic offline qualification is available.")))
