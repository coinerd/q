#lang racket

;; @covers benchmarks/eval/campaign-accounting.rkt
;; @covers benchmarks/eval/controlled-campaign.rkt
;; @covers benchmarks/eval/real-provider.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require json
         rackunit
         (submod "../benchmarks/eval/campaign-sites.rkt" test-support)
         (only-in "../benchmarks/eval/campaign-sites.rkt" campaign-failure-site)
         (submod "../benchmarks/eval/real-provider.rkt" test-support)
         racket/runtime-path
         "helpers/v10311-loopback.rkt"
         "../benchmarks/eval/campaign-accounting.rkt"
         (only-in "../benchmarks/eval/coding.rkt" behavioral-coding-task current-coding-price-table)
         (only-in "../benchmarks/eval/controlled-campaign.rkt" call-with-offline-pair jsonable)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  current-monetary-accounting?
                  current-typed-timeout?
                  current-campaign-provider-model-limit-ms
                  run-controlled-coding-task)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  live-reconciliation-extras
                  make-v10311-cfg
                  v10311-manifest-limits)
         (only-in "../benchmarks/eval/v10313-e3-attribution.rkt"
                  e3-projection-unavailable-names
                  v10313-permission-config
                  v10313-tool-set)
         (only-in "../benchmarks/eval/v10313-workloads.rkt" v10313-script-turns)
         (only-in "../llm/model.rkt" model-request model-request-tools)
         (only-in "../llm/openai-compatible.rkt" openai-build-request-body)
         "../llm/provider.rkt"
         (only-in "../runtime/goal/goal-state.rkt" make-goal-check)
         (only-in "../runtime/worker-tool-advertisement.rkt"
                  current-policy-tool-projection-enabled
                  current-conclusively-unavailable-tools))

;; Sanitized r16 multi-file R1, arm B: physical ledger only, not report copies.
;; Input, output (inclusive of reasoning), reasoning, wire bytes, arm-relative
;; start/end ms, reserved input/output. No raw messages or tool sequence survived.
(define samples
  (list '(1805 31 5 7819 36 1755 121667 3333)
        '(1922 92 91 8497 1859 3459 119831 3333)
        '(2086 51 50 9370 3503 4863 117817 3333)
        '(2187 42 41 9902 5143 6299 115680 3333)
        '(2249 20 19 10301 7069 8167 113451 3333)
        '(2281 165 8 10650 10671 12781 111182 3333)
        '(2459 21 20 11535 12877 13864 108736 3333)
        '(2506 74 73 11966 13911 15322 106256 3333)
        '(2673 20 19 12769 16084 17424 103676 3333)
        '(2762 183 182 13431 19642 22001 100983 3333)))

(test-case "r16 retained arithmetic: only measured input and output consume the next reservation"
  (parameterize ([current-monetary-accounting? #f])
    (define-values (used last-end model-ms)
      (for/fold ([used 0]
                 [previous 0]
                 [model 0])
                ([s (in-list samples)])
        (match-define (list in out reasoning wire start end bound cap) s)
        (check-equal? (list bound cap) (list (- 125000 used 3333) 3333))
        (check-true (and (<= wire bound) (<= in bound) (<= reasoning out cap)))
        (check-true (<= previous start end))
        (values (+ used in out) end (+ model (- end start)))))
    (define (sum field)
      (for/sum ([s (in-list samples)]) (field s)))
    (check-equal? (map sum (list first second third fourth)) '(22930 699 508 106240))
    (check-equal? (list used (- 125000 used)) '(23629 101371))
    (check-equal? (list model-ms last-end (- last-end model-ms)) '(15140 22001 6861))))

(define-runtime-path repo "..")
(define-runtime-path oracle "../benchmarks/eval/v10311-check.rkt")
(define-runtime-path manifest "fixtures/v10315-audit/MANIFEST.json")

;; Keep the projected tools, but replace unavailable messages with inert ASCII
;; padding BEFORE production assembly, serialization and physical admission.
(define (sized-request req bytes)
  (define (request n)
    (model-request (list (hasheq 'role "user" 'content (make-string n #\x)))
                   (model-request-tools req)
                   (hasheq 'model "glm-5.3-flash" 'max-tokens 3333)))
  (define base (openai-build-request-body (request 0) #:stream? #t))
  (request (- bytes (bytes-length (jsexpr->bytes base)))))

(define (run-arm root endpoint sent)
  (define ceilings
    (hash-set (hash-ref (call-with-input-file manifest read-json) 'ceilings) 'per_run_tokens 125000))
  (define workload "r13-multi-file")
  (define cfg
    (make-v10311-cfg 'deterministic-fixture
                     ceilings
                     #:timing-version 2
                     #:tool-set (v10313-tool-set workload)
                     #:permission-config (v10313-permission-config workload)))
  (define check
    (make-goal-check #:label "behavioral-oracle:r13-multi-file"
                     #:command (format "~s ~s r13-multi-file"
                                       (path->string (find-system-path 'exec-file))
                                       (path->string oracle))))
  (define gate
    (hasheq 'enabled?
            #t
            'task-id
            "fixture"
            'scope
            "v10311::fixture"
            'checks
            (list check)
            'timeout
            60))
  (define (run arm config make-producer)
    (define factory (make-producer void))
    (define (sized-factory spec project sessions)
      (define impl (factory spec project sessions))
      (make-provider (lambda () (provider-name impl))
                     (lambda () (provider-capabilities impl))
                     (lambda (_) (error 'fixture "streaming required"))
                     (lambda (req)
                       (define bytes (fourth (list-ref samples (unbox sent))))
                       (provider-stream impl (sized-request req bytes)))))
    (define rec
      (run-controlled-coding-task (behavioral-coding-task 'r13-multi-file)
                                  0
                                  config
                                  sized-factory
                                  #:repo-dir repo))
    (hash-set* (live-reconciliation-extras root arm)
               'verified
               (hash-ref rec 'verified-completion?)
               'tokens
               (hash-ref rec 'tokens-per-completed-task)
               'economy
               (jsonable (hash-ref rec 'economy))))
  (parameterize ([current-campaign-limits
                  (v10311-manifest-limits ceilings '() 0 0 #:timing-version 2)]
                 [current-typed-timeout? #t]
                 [current-campaign-provider-model-limit-ms (hash-ref ceilings 'per_run_model_time_ms)]
                 [current-policy-tool-projection-enabled #t]
                 [current-conclusively-unavailable-tools (e3-projection-unavailable-names workload)])
    (call-with-offline-pair root
                            'task
                            run
                            #:arms '(B)
                            #:endpoint endpoint
                            #:config cfg
                            #:gate-runtimes (hasheq 'B gate))))

;; The retained ledger stopped in B, without a terminal record. This synthetic
;; successful continuation exercises the boundaries, not the unknown cause.
(for ([stop '(#f post-settlement
                 verification
                 evidence-assembly
                 reconciliation
                 evidence-validation
                 terminal-persistence)])
  (test-case (format "r16 exact ten-settlement prefix: synthetic stop at ~a" (or stop 'none))
    (parameterize ([current-monetary-accounting? #f]
                   [current-coding-price-table #f]
                   [current-live-authorization #f])
      (define tmp (make-temporary-file "q-trajectory~a" 'directory))
      (define root (build-path tmp "ledger"))
      (define sent (box 0))
      (define ids (box '()))
      (define wire (box (list)))
      ;; Advance the virtual clock at permit and peer reply, never by sleeping.
      (define ms 0)
      (define (permit id)
        (set! ms (fifth (list-ref samples (unbox sent))))
        (set-box! ids (list id)))
      (dynamic-wind
       void
       (lambda ()
         (make-directory root)
         (file-or-directory-permissions root #o700)
         (initialize-campaign! root)
         ;; Three extra read-only turns precede the frozen seven-turn script.
         (define script (v10313-script-turns 'r13-multi-file tmp))
         (define turns (append (make-list 3 (first script)) script))
         (define (reply n)
           (match-define (list in out reasoning _ _ end _ _) (list-ref samples (sub1 n)))
           (set! ms end)
           (values (list-ref turns (sub1 n))
                   (hasheq 'prompt_tokens
                           in
                           'completion_tokens
                           out
                           'total_tokens
                           (+ in out)
                           'completion_tokens_details
                           (hasheq 'reasoning_tokens reasoning))))
         (define injected #f)
         (define (interrupt site)
           (when (and (eq? stop site) (= (unbox sent) 10))
             (set! injected (exn:fail "synthetic interruption" (current-continuation-marks)))
             (raise injected)))
         (define result
           (with-handlers ([exn:fail? values])
             (parameterize ([current-site-hook interrupt]
                            [current-pricing-observer (lambda ()
                                                        (error 'fixture "unexpected pricing"))]
                            [current-campaign-monotonic-ms (lambda () ms)]
                            [current-campaign-wall-ms (lambda () ms)]
                            [current-campaign-permit-hook permit])
               (call-with-v10311-loopback (lambda (endpoint) (run-arm root endpoint sent))
                                          #:id-box ids
                                          #:count-box sent
                                          #:wire-log-box wire
                                          #:reply-at reply))))
         (define state (campaign-state root))
         (define rows (hash-ref state 'attempts))
         (check-equal? (unbox sent) 10)
         (check-equal? (for/list ([entry (in-list (reverse (unbox wire)))])
                         (hash-ref entry 'request-bytes))
                       (map fourth samples))
         (check-equal? (length rows) 10)
         (for ([row (in-list rows)]
               [s (in-list samples)]
               [i (in-naturals 1)])
           (check-equal?
            (list (hash-ref row 'arm) (hash-ref row 'logical) (hash-ref row 'identity-disposition))
            (list "B" i "match"))
           (check-equal? (append (hash-ref row 'actual)
                                 (for/list ([key '(reasoning-tokens wire-bytes start-ms end-ms)])
                                   (hash-ref row key))
                                 (hash-ref row 'reserved))
                         s))
         (check-equal? (attempt-model-time rows) 15140)
         (for ([row rows]
               [n (in-naturals 1)])
           (define checkpoint (hash-ref row 'settlement-checkpoint))
           (check-equal? (hash-ref checkpoint 'arm-requests) n)
           (check-equal? (hash-ref checkpoint 'model-ms) (attempt-model-time (take rows n)))
           (for ([key '(observed-input observed-output)]
                 [extract (list first second)])
             (check-equal? (hash-ref checkpoint key) (for/sum ([s (take samples n)]) (extract s)))))
         (cond
           [stop
            (check-pred exn:fail? result)
            (check-eq? result injected)
            (check-eq? (campaign-failure-site result) stop)
            (check-equal? (hash-ref state 'phase) "B")
            (check-false (hash-has-key? state 'B))]
           [else
            (check-equal? (hash-ref state 'phase) "B-done")
            (define record (hash-ref state 'B))
            (check-equal? (hash-ref result 'records) (list record))
            (check-equal? (hash-ref record 'requests) rows)
            (check-equal? (length (hash-ref record 'assemblies)) 10)
            (check-equal? (hash-ref record 'admission-outcome) "complete")
            (check-equal? (for/list ([k '(physical-sends completed-streams
                                                         observed-input
                                                         observed-output
                                                         settled-failures
                                                         unsettled
                                                         verified
                                                         tokens)])
                            (hash-ref record k))
                          '(10 10 22930 699 0 0 #t 23629))]))
       (lambda () (delete-directory/files tmp))))))
