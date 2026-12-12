#lang racket/base

;; benchmarks/eval/controlled-campaign.rkt — v1.03.00 W3 campaign driver.
;; Every run uses the frozen coding harness and the controlled-real-provider
;; harness in this directory. No default network call: the live producer is
;; built only when --authorize-controlled-run is supplied.
;;
;; Usage:
;;   racket benchmarks/eval/controlled-campaign.rkt --stage smoke \
;;     --authorize-controlled-run --out smoke.json
;;   racket benchmarks/eval/controlled-campaign.rkt --stage pilot \
;;     --tasks bug-fix --rounds 2 --authorize-controlled-run --out pilot.json
;;   racket benchmarks/eval/controlled-campaign.rkt --stage smoke --dry-run

(require racket/cmdline
         racket/date
         racket/file
         racket/list
         racket/path
         racket/string
         json
         "coding.rkt"
         "real-provider.rkt"
         (only-in "../mission/runner.rkt" current-mission-config-extras)
         (only-in "run.rkt" build-eval-meta))

(provide run-campaign
         load-campaign-config
         campaign-ceilings-check!
         jsonable)

;; ------------------------------------------------------------
;; Frozen configuration (no secrets)
;; ------------------------------------------------------------

(define (config-path-from-repo repo)
  (build-path repo "benchmarks" "eval" "controlled-campaign-config.rktd"))

(define (load-campaign-config [path (config-path-from-repo (current-directory))])
  ;; The tracked config is a trusted code datum (hasheq with quoted values);
  ;; eval in a fresh base namespace so read does not return a mere list.
  (define cfg (eval (call-with-input-file path read) (make-base-namespace)))
  (unless (hash? cfg)
    (error 'load-campaign-config "expected a hash in ~a" path))
  (for ([key (in-list '(provider-alias provider-name
                                       model
                                       reasoning
                                       base-url
                                       max-tokens
                                       tool-set
                                       per-run
                                       campaign
                                       price-table
                                       a3-flags))])
    (unless (hash-has-key? cfg key)
      (error 'load-campaign-config "missing key ~a in ~a" key path)))
  cfg)

(define (jsonable v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(path? v) (path->string v)]
    [(hash? v)
     (for/hash ([(k x) (in-hash v)])
       (values (if (symbol? k)
                   k
                   (string->symbol (format "~a" k)))
               (jsonable x)))]
    [(list? v) (map jsonable v)]
    [(pair? v) (cons (jsonable (car v)) (jsonable (cdr v)))]
    [else v]))

(define (campaign-ceilings-check! totals campaign cfg)
  (for ([field (in-list ceiling-field-names)])
    (enforce-ceiling! (string->symbol (format "campaign-~a" field))
                      (hash-ref totals field 0)
                      (hash-ref campaign field #f))))

;; ------------------------------------------------------------
;; Campaign execution
;; ------------------------------------------------------------

(define (arm-config arm cfg authorize? per-run)
  (define flags
    (list "--authorize-controlled-run"
          (format "--arm=~a" arm)
          (format "--provider-alias=~a" (hash-ref cfg 'provider-alias))))
  (make-controlled-config
   #:authorized? authorize?
   #:identity (make-controlled-identity #:requested-provider (hash-ref cfg 'provider-name)
                                        #:requested-model (hash-ref cfg 'model)
                                        #:effective-provider (hash-ref cfg 'provider-name)
                                        #:effective-model (hash-ref cfg 'model)
                                        #:requested-reasoning (hash-ref cfg 'reasoning)
                                        #:effective-reasoning (hash-ref cfg 'reasoning))
   #:ceilings (make-controlled-ceilings #:input-tokens (hash-ref per-run 'input-tokens)
                                        #:output-tokens (hash-ref per-run 'output-tokens)
                                        #:provider-quota (hash-ref per-run 'provider-quota)
                                        #:spend-usd (hash-ref per-run 'spend-usd)
                                        #:retries (hash-ref per-run 'retries)
                                        #:wall-ms (hash-ref per-run 'wall-ms))
   #:tool-set (hash-ref cfg 'tool-set)
   #:evidence-class 'controlled-real-model
   #:flags flags))

(define (zero-totals)
  (for/fold ([h (hasheq)]) ([field (in-list ceiling-field-names)])
    (hash-set h field 0)))

(define (record->totals rec)
  (hasheq 'input-tokens
          (hash-ref rec 'provider-input-tokens 0)
          'output-tokens
          (hash-ref rec 'provider-output-tokens 0)
          'provider-quota
          (hash-ref rec 'provider-quota-used 0)
          'spend-usd
          (or (hash-ref rec 'cost-usd) 0)
          'retries
          (hash-ref rec 'retries 0)
          'wall-ms
          (hash-ref rec 'wall-ms 0)))

(define (add-totals a b)
  (for/fold ([h (hasheq)]) ([field (in-list ceiling-field-names)])
    (hash-set h field (+ (hash-ref a field 0) (hash-ref b field 0)))))

(define (stage-plan stage)
  (case stage
    [(smoke) (values '(a1 a3) (list "bug-fix") 1)]
    [(pilot) (values '(a1 a3) (list "bug-fix" "feature" "refactor") 2)]
    [else (error 'run-campaign "unknown stage: ~a" stage)]))

(define (run-campaign #:config [cfg (load-campaign-config)]
                      #:stage [stage 'smoke]
                      #:tasks [tasks #f]
                      #:rounds [rounds #f]
                      #:producer [producer-builder #f]
                      #:repo-dir [repo (current-directory)]
                      #:authorize? [authorize? #f]
                      #:max-runs [max-runs #f])
  (define-values (default-arms default-tasks default-rounds) (stage-plan stage))
  (define arms default-arms)
  (define task-names (or tasks default-tasks))
  (define round-count (or rounds default-rounds))
  (define per-run (hash-ref cfg 'per-run))
  (define campaign (hash-ref cfg 'campaign))
  (define records '())
  (define totals (zero-totals))
  (define infra-streak 0)
  (define abort-reason #f)
  (define producer
    (or producer-builder
        (lambda (arm-cfg)
          (make-live-provider-producer arm-cfg
                                       #:project-dir repo
                                       #:base-url (hash-ref cfg 'base-url)
                                       #:max-tokens (hash-ref cfg 'max-tokens)
                                       #:credential-name (hash-ref cfg 'provider-alias)))))
  (for* ([round (in-range round-count)]
         [arm (in-list arms)]
         [name (in-list task-names)]
         #:break (or abort-reason (and max-runs (>= (length records) max-runs))))
    (define task (lookup-coding-task (string->symbol name)))
    (with-handlers ([exn:fail:controlled-run?
                     (lambda (e)
                       (set! abort-reason
                             (hasheq 'kind
                                     'campaign-ceiling-abort
                                     'code
                                     (symbol->string (exn:fail:controlled-run-code e))
                                     'message
                                     (exn-message e))))])
      (campaign-ceilings-check! totals campaign cfg))
    (unless abort-reason
      (define arm-cfg (arm-config arm cfg authorize? per-run))
      (define extras
        (if (eq? arm 'a3)
            (hash-ref cfg 'a3-flags)
            (hasheq)))
      (define rec
        (parameterize ([current-coding-price-table (hash-ref cfg 'price-table)]
                       [current-mission-config-extras extras])
          (run-controlled-coding-task task round arm-cfg (producer arm-cfg) #:repo-dir repo)))
      (set! records (cons rec records))
      (set! totals (add-totals totals (record->totals rec)))
      (set! infra-streak
            (if (eq? (classify-terminal-outcome rec) 'infra-failure)
                (add1 infra-streak)
                0))
      (when (>= infra-streak 2)
        (set! abort-reason (hasheq 'kind 'consecutive-infra-abort 'infra-streak infra-streak)))))
  (define ordered (reverse records))
  (hasheq 'meta
          (build-eval-meta repo)
          'stage
          (symbol->string stage)
          'arms
          (map symbol->string arms)
          'tasks
          (map string->symbol task-names)
          'rounds
          round-count
          'requested-runs
          (or max-runs (* (length arms) (length task-names) round-count))
          'completed-runs
          (length ordered)
          'abort
          abort-reason
          'totals
          totals
          'aggregate
          (if (null? ordered)
              (hasheq 'evidence-class 'missing 'rounds 0)
              (aggregate-controlled-records ordered))
          'records
          ordered))

;; ------------------------------------------------------------
;; CLI
;; ------------------------------------------------------------

(module+ main
  (define repo (path->directory-path (simple-form-path (current-directory))))
  (define stage 'smoke)
  (define tasks-arg #f)
  (define rounds-arg #f)
  (define max-runs-arg #f)
  (define out-file #f)
  (define authorized? #f)
  (define dry-run? #f)
  (command-line #:program "q controlled campaign"
                #:once-each [("--stage") s "smoke or pilot" (set! stage (string->symbol s))]
                [("--tasks") ts "comma-separated task names" (set! tasks-arg (string-split ts ","))]
                [("--rounds") r "paired rounds per task" (set! rounds-arg (string->number r))]
                [("--max-runs")
                 n
                 "cap the number of live runs in this execution"
                 (set! max-runs-arg (string->number n))]
                [("--out") f "write JSON envelope" (set! out-file f)]
                [("--authorize-controlled-run") "authorize live provider calls" (set! authorized? #t)]
                [("--dry-run") "print frozen configuration; contact no provider" (set! dry-run? #t)])
  (define cfg (load-campaign-config (config-path-from-repo repo)))
  (cond
    [dry-run?
     (displayln (format "stage ~a | alias ~a | adapter ~a | model ~a | reasoning ~a | auth ~a"
                        stage
                        (hash-ref cfg 'provider-alias)
                        (hash-ref cfg 'provider-name)
                        (hash-ref cfg 'model)
                        (hash-ref cfg 'reasoning)
                        authorized?))
     (displayln (format "per-run ~a" (hash-ref cfg 'per-run)))
     (displayln (format "campaign ~a" (hash-ref cfg 'campaign)))]
    [(not authorized?)
     (raise-user-error 'controlled-campaign "--authorize-controlled-run is required")]
    [else
     (define result
       (run-campaign #:config cfg
                     #:stage stage
                     #:tasks tasks-arg
                     #:rounds rounds-arg
                     #:repo-dir repo
                     #:authorize? #t
                     #:max-runs max-runs-arg))
     (displayln (format "completed ~a/~a runs; aggregate ~a"
                        (hash-ref result 'completed-runs)
                        (hash-ref result 'requested-runs)
                        (hash-ref result 'aggregate)))
     (when (hash-ref result 'abort)
       (displayln (format "abort: ~a" (hash-ref result 'abort))))
     (when out-file
       (call-with-output-file out-file
                              (lambda (out)
                                (write-json (jsonable result) out)
                                (newline out))
                              #:exists 'truncate))]))
