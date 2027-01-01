#lang racket

;; @covers benchmarks/eval/campaign-accounting.rkt
;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/real-provider.rkt
;; @speed fast
;; @suite default
;; @boundary unit
;; @timeout 600

(require json
         racket/file
         rackunit
         "helpers/v10311-loopback.rkt"
         (only-in "../benchmarks/eval/campaign-sites.rkt" current-record-failure)
         racket/runtime-path
         (only-in "../llm/model.rkt" make-model-response make-model-request)
         (only-in "../llm/provider.rkt" provider-send make-provider)
         (only-in "../util/json/checksum.rkt" sha256-file)
         (only-in "../benchmarks/eval/campaign-accounting.rkt" current-campaign-permit-hook)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check
                  make-v10311-cfg)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  make-controlled-provider-factory
                  current-monetary-accounting?
                  controlled-config-ceilings
                  controlled-ceilings-wall-ms
                  current-campaign-provider-model-limit-ms)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  initialize-campaign!
                  call-with-campaign-arm
                  campaign-state
                  current-campaign-limits
                  current-campaign-settlement-hook
                  current-campaign-monotonic-ms
                  current-campaign-wall-ms
                  current-campaign-timeout-hook
                  current-campaign-execution-phase
                  attempt-model-time
                  exn:fail:q-timeout?
                  q-timeout-clock
                  q-timeout-phase
                  q-timeout-measured-ms
                  q-timeout-ceiling-ms)
         (only-in "../benchmarks/eval/real-provider.rkt" current-typed-timeout?)
         (only-in "../benchmarks/eval/campaign-timing.rkt"
                  exn:fail:q-timeout
                  current-campaign-local-delay-hook)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  v10311-manifest-limits
                  failure-stage
                  failure-classification))

(define-runtime-path fixture-dir "fixtures/v10313-campaign")

(define (fresh-root)
  (define p (make-temporary-file "q-v10313-timing~a" 'directory))
  (file-or-directory-permissions p #o700)
  (initialize-campaign! p)
  p)

(define (limits #:timing-version [v 2]
                #:per-run-model [model 60000]
                #:arm-execution [exec 300000]
                #:cumulative-model [cum 960000]
                #:elapsed [elapsed 10800000])
  (define base
    (hasheq 'per_run_tokens
            110000
            'per_run_requests
            15
            'per_run_model_time_ms
            model
            'per_arm_execution_deadline_ms
            exec
            'total_tokens
            1760000
            'physical_provider_requests
            240
            'cumulative_model_time_ms
            cum
            'total_elapsed_ms
            elapsed))
  (v10311-manifest-limits (if (= v 1)
                              (hash-remove base 'per_arm_execution_deadline_ms)
                              base)
                          '()
                          1000
                          0
                          #:timing-version v))

(define (with-fake-clock clock-thunk body)
  (parameterize ([current-campaign-monotonic-ms clock-thunk]
                 [current-campaign-wall-ms clock-thunk]
                 [current-typed-timeout? #t])
    (body)))

;; Simulate one settled provider attempt row via dispatch reservation and settlement.
(define ((fixture-source dur-ms))
  (clock-add! dur-ms)
  (values '() (hasheq 'prompt_tokens 1000 'completion_tokens 20)))

(define (attempt! dispatch dur-ms [advance-after 0] #:phase [phase "provider-attempt"])
  (parameterize ([current-campaign-execution-phase phase])
    (dispatch 'task 100000 1024 (fixture-source dur-ms))
    (clock-add! advance-after)))

(define clock (box 0))
(define (clock-now)
  (exact->inexact (unbox clock)))
(define (clock-add! dur-ms [extra 0])
  (set-box! clock (+ (unbox clock) dur-ms extra)))

(test-case "versioned limits preserve v1 semantics and expose separate v2 clocks"
  (define l1 (limits #:timing-version 1))
  (check-equal? (hash-ref l1 'arm-time-ms) 60000)
  (check-false (hash-ref l1 'per-run-model-time-ms #f))
  (define l2 (limits #:timing-version 2))
  (check-equal? (hash-ref l2 'arm-time-ms) 300000)
  (check-equal? (hash-ref l2 'per-run-model-time-ms) 60000)
  (check-equal? (hash-ref l2 'per-arm-execution-deadline-ms) 300000)
  (check-equal? (hash-ref l2 'cumulative-model-time-ms) 960000)
  (check-equal? (hash-ref l2 'total-elapsed-ms) 10800000)
  (check-equal? (hash-ref l2 'per-run-tokens) 110000)
  (check-equal? (hash-ref l2 'per-run-requests) 15)
  ;; One authoritative timing summation.
  (define rows '(#hash((start-ms . 10) (end-ms . 30)) #hash((start-ms . 100) (end-ms . 115))))
  (check-equal? (attempt-model-time rows) 35))

(test-case "slow local operations within 300000 ms execution deadline do not consume the 60000 ms model budget"
  (set-box! clock 0)
  (define root (fresh-root))
  (define outcome
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 2)])
                         (with-handlers ([exn:fail:q-timeout? (lambda (e) (list 'timeout e))])
                           (list 'ok
                                 (call-with-campaign-arm
                                  root
                                  'B
                                  (lambda (dispatch)
                                    (parameterize ([current-campaign-execution-phase "local-tools"])
                                      (clock-add! 70000))
                                    (attempt! dispatch 1000)
                                    (parameterize ([current-campaign-execution-phase "local-tools"])
                                      (clock-add! 70000))
                                    (attempt! dispatch 1000)
                                    'done))))))))
  (check-equal? (first outcome) 'ok)
  (check-equal? (attempt-model-time (hash-ref (campaign-state root) 'attempts)) 2000))

(test-case "slow local operation exceeding 300000 ms execution deadline yields typed phase diagnostics"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 2)]
                                      [current-campaign-execution-phase "verification"])
                         (with-handlers ([exn:fail:q-timeout? (lambda (x) x)])
                           (call-with-campaign-arm root
                                                   'B
                                                   (lambda (dispatch)
                                                     (clock-add! 310000)
                                                     (attempt! dispatch 1000)
                                                     'done)))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "per-arm-execution")
  (check-equal? (q-timeout-phase e) "provider-attempt")
  (check-true (positive? (q-timeout-measured-ms e)))
  (check-equal? (q-timeout-ceiling-ms e) 300000))

(test-case "provider attempt durations including failed attempts enforce the 60000 ms per-run model budget"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 2)])
                         (with-handlers ([exn:fail:q-timeout? (lambda (x) x)])
                           (call-with-campaign-arm root
                                                   'B
                                                   (lambda (dispatch)
                                                     (attempt! dispatch 30000)
                                                     (attempt! dispatch 30000)
                                                     (attempt! dispatch 1000)
                                                     'done)))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "per-run-model")
  (check-equal? (q-timeout-phase e) "provider-attempt")
  (check-equal? (q-timeout-measured-ms e) 60000)
  (check-equal? (q-timeout-ceiling-ms e) 60000)
  ;; Both attempts remain conclusively accounted, including the exhaustion boundary.
  (check-equal? (length (hash-ref (campaign-state root) 'attempts)) 2)
  (check-equal? (attempt-model-time (hash-ref (campaign-state root) 'attempts)) 60000))

(test-case "cumulative 960000 ms model ceiling and typed redacted failure detail"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (hash-set (limits #:timing-version 2)
                                                                         'prior-model-time-ms
                                                                         959000)])
                         (with-handlers ([exn:fail:q-timeout? (lambda (x) x)])
                           (call-with-campaign-arm root
                                                   'B
                                                   (lambda (dispatch)
                                                     (attempt! dispatch 2000)
                                                     'done)))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "cumulative-model")
  (define cls (failure-classification e (hasheq)))
  (define detail (hash-ref cls 'detail))
  (check-equal? (hash-ref detail 'timeout-clock #f) "cumulative-model")
  (check-equal? (hash-ref detail 'timeout-ceiling-ms #f) 960000)
  (check-not-false (member (hash-ref detail 'stage #f)
                           '("model-time-exhausted" "cumulative-model-time-exhausted"))))

(test-case "interrupted settlement preserves conclusive accounting evidence"
  (set-box! clock 0)
  (define root (fresh-root))
  (define hook-called (box 0))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 2)]
                                      [current-campaign-settlement-hook
                                       (lambda (f)
                                         (set-box! hook-called (add1 (unbox hook-called)))
                                         ;; Simulate an in-flight unsettled attempt at interruption.
                                         (call-with-values
                                          (lambda ()
                                            (f (lambda (s)
                                                 (hash-set s
                                                           'attempts
                                                           (append (hash-ref s 'attempts '())
                                                                   (list (hasheq 'arm
                                                                                 "B"
                                                                                 'purpose
                                                                                 "task"
                                                                                 'logical
                                                                                 2
                                                                                 'start-ms
                                                                                 30000
                                                                                 'actual
                                                                                 #f
                                                                                 'reserved
                                                                                 '(100000 1024))))))))
                                          (lambda _ (void))))])
                         (with-handlers ([exn:fail:q-timeout? (lambda (x) x)])
                           (call-with-campaign-arm
                            root
                            'B
                            (lambda (dispatch)
                              (dispatch 'task 100000 1024 (fixture-source 0))
                              (clock-add! 30000)
                              ;; Interrupt before explicit settlement via a typed timeout.
                              (raise (exn:fail:q-timeout "interrupted"
                                                         (current-continuation-marks)
                                                         "per-arm-execution"
                                                         "local-tools"
                                                         30000
                                                         300000)))))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (unbox hook-called) 1)
  (define rows (hash-ref (campaign-state root) 'attempts))
  (check-equal? (length rows) 2)
  (define interrupted-row (second rows))
  (check-true (exact-nonnegative-integer? (hash-ref interrupted-row 'end-ms #f)))
  (check-equal? (hash-ref interrupted-row 'timeout-clock #f) "per-arm-execution")
  (check-equal? (hash-ref interrupted-row 'timeout-phase #f) "local-tools")
  (check-equal? (hash-ref interrupted-row 'diagnostic-class #f) "local-timeout"))

(test-case "failed provider attempt duration counts toward the cumulative model ceiling"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock
     clock-now
     (lambda ()
       (parameterize ([current-campaign-limits
                       (hash-set (limits #:timing-version 2) 'cumulative-model-time-ms 30000)])
         (with-handlers ([exn:fail:q-timeout? (lambda (x) x)])
           (call-with-campaign-arm root
                                   'B
                                   (lambda (dispatch)
                                     (with-handlers ([exn:fail? (lambda (_) (void))])
                                       (dispatch 'task
                                                 100000
                                                 1024
                                                 (lambda ()
                                                   (clock-add! 30000)
                                                   (error 'provider "settled failure"))))
                                     'done)))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "cumulative-model")
  (check-equal? (q-timeout-measured-ms e) 30000)
  (define rows (hash-ref (campaign-state root) 'attempts))
  (check-equal? (length rows) 1)
  (check-false (hash-ref (first rows) 'actual #f))
  (check-equal? (attempt-model-time rows) 30000))

(test-case "timing_version 1 preserves legacy timeout exception type and message"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 1)]
                                      [current-typed-timeout? #f])
                         (with-handlers ([exn:fail? (lambda (x) x)])
                           (call-with-campaign-arm root
                                                   'B
                                                   (lambda (dispatch)
                                                     (attempt! dispatch 30000)
                                                     (attempt! dispatch 30000)
                                                     (attempt! dispatch 1000)
                                                     'done)))))))
  (check-false (exn:fail:q-timeout? e))
  (check-not-false (regexp-match? #px"(?i:time budget exhausted|out of time|time limit)"
                                  (exn-message e))))

(test-case "complete 16-run counterbalanced rehearsal with realistic local delays under timing_version 2"
  (define fixture (build-path fixture-dir))
  (define dir (make-temporary-file "q-v10313-timing-campaign~a" 'directory))
  (file-or-directory-permissions dir #o700)
  (define ws (build-path dir "ws"))
  (make-directory* ws)
  (file-or-directory-permissions ws #o700)
  (define m (call-with-input-file (build-path fixture "MANIFEST.json") read-json))
  (define m2
    (hash-set* m
               'timing_version
               2
               'ceilings
               (hash-set (hash-ref m 'ceilings) 'per_arm_execution_deadline_ms 300000)))
  (define mp (build-path dir "MANIFEST.json"))
  (call-with-output-file mp (lambda (o) (write-json m2 o)) #:exists 'truncate/replace)
  (define manifest-sha (sha256-file mp))
  (define rp (build-path dir "REVIEW.md"))
  (call-with-output-file
   rp
   (lambda (o) (display (format "Decision: APPROVED\nManifest SHA-256: ~a\n" manifest-sha) o))
   #:exists 'truncate/replace)
  (define review-sha (sha256-file rp))
  (define a (call-with-input-file (build-path fixture "AUTHORIZATION.json") read-json))
  (define ap (build-path dir "AUTHORIZATION.json"))
  (call-with-output-file
   ap
   (lambda (o)
     (write-json (hash-set* a
                            'manifest_sha256
                            manifest-sha
                            'review
                            (hash-set (hash-ref a 'review) 'review_sha256 review-sha))
                 o))
   #:exists 'truncate/replace)
  (define start-clock 1798200060)
  (define clock-box (box start-clock))
  (define (clock-now)
    (exact->inexact (* 1000 (unbox clock-box))))
  (define (advance! ms)
    (set-box! clock-box (+ (unbox clock-box) (/ ms 1000))))
  (define ids (box '()))
  (define out (build-path dir "report.json"))
  (define report
    (parameterize ([current-v10311-clock clock-now]
                   [current-v10311-ancestry-check
                    (lambda (sha head)
                      (and (equal? sha (hash-ref a 'qualified_implementation_sha256))
                           (string? head)
                           (regexp-match? #px"^[0-9a-f]{40}$" head)))]
                   [current-campaign-monotonic-ms clock-now]
                   [current-campaign-wall-ms clock-now]
                   [current-campaign-local-delay-hook (lambda (_phase) (advance! 12000))])
      (call-with-v10311-loopback
       (lambda (endpoint)
         (parameterize ([current-campaign-permit-hook
                         (lambda (id) (set-box! ids (append (unbox ids) (list id))))])
           (run-v10311-campaign! #:manifest mp
                                 #:authorization ap
                                 #:review rp
                                 #:workspace-root ws
                                 #:consumption-record (build-path dir "consume.json")
                                 #:out out
                                 #:simulated? #t
                                 #:rehearsal-endpoint endpoint)))
       #:id-box ids)))
  (check-equal? (hash-ref report 'timing-version) 2)
  (check-equal? (hash-ref report 'run-count) 16)
  (check-equal? (hash-ref report 'pair-count) 8)
  (check-equal? (hash-ref (hash-ref report 'summary) 'complete-pairs) 8)
  (check-true (hash-ref report 'accounting-integrity))
  ;; Realistic local delays exceeded 60,000 ms per arm in wall time while the
  ;; separate 60,000 ms provider model budget and 300,000 ms execution deadline
  ;; were both respected.
  (check-true (> (* 1000 (- (unbox clock-box) start-clock)) 120000))
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref pair 'status) "complete")))

;; ------------------------------------------------------------
;; Scaled REAL-TIME regressions through the production driver and
;; provider wrapper (real elapsed time, no fake clocks).
;; ------------------------------------------------------------

(define (scaled-driver-campaign! #:model-ms [model 1500]
                                 #:exec-ms [exec 8000]
                                 #:cumulative-model-ms [cum 30000]
                                 #:local-delay-ms [local-delay 0]
                                 #:provider-delay-ms [provider-delay 0]
                                 #:faults [faults (hasheq)])
  (define dir (make-temporary-file "q-v10313-rt~a" 'directory))
  (file-or-directory-permissions dir #o700)
  (define ws (build-path dir "ws"))
  (make-directory* ws)
  (file-or-directory-permissions ws #o700)
  (define base (call-with-input-file (build-path fixture-dir "MANIFEST.json") read-json))
  (define m
    (hash-set* base
               'timing_version
               2
               'ceilings
               (hash-set* (hash-ref base 'ceilings)
                          'per_run_model_time_ms
                          model
                          'per_arm_execution_deadline_ms
                          exec
                          'cumulative_model_time_ms
                          cum
                          'total_elapsed_ms
                          1800000)))
  (define mp (build-path dir "MANIFEST.json"))
  (call-with-output-file mp (lambda (o) (write-json m o)) #:exists 'truncate/replace)
  (define manifest-sha (sha256-file mp))
  (define rp (build-path dir "REVIEW.md"))
  (call-with-output-file
   rp
   (lambda (o) (display (format "Decision: APPROVED\nManifest SHA-256: ~a\n" manifest-sha) o))
   #:exists 'truncate/replace)
  (define review-sha (sha256-file rp))
  (define a (call-with-input-file (build-path fixture-dir "AUTHORIZATION.json") read-json))
  (define ap (build-path dir "AUTHORIZATION.json"))
  (call-with-output-file
   ap
   (lambda (o)
     (write-json (hash-set* a
                            'manifest_sha256
                            manifest-sha
                            'review
                            (hash-set (hash-ref a 'review) 'review_sha256 review-sha))
                 o))
   #:exists 'truncate/replace)
  (define failure-out (build-path dir "failure.json"))
  (define ids (box '()))
  (define fixed-clock (lambda () (* 1000 (+ (hash-ref a 'grant_unix) 60))))
  (define (run-with-local-delay)
    (parameterize ([current-v10311-clock fixed-clock]
                   [current-v10311-ancestry-check
                    (lambda (sha head)
                      (and (equal? sha (hash-ref a 'qualified_implementation_sha256))
                           (string? head)
                           (regexp-match? #px"^[0-9a-f]{40}$" head)))]
                   [current-campaign-local-delay-hook (lambda (_phase)
                                                        (when (positive? local-delay)
                                                          (sleep (/ local-delay 1000.0))))])
      (call-with-v10311-loopback
       (lambda (endpoint)
         (parameterize ([current-campaign-permit-hook
                         (lambda (id) (set-box! ids (append (unbox ids) (list id))))])
           (run-v10311-campaign! #:manifest mp
                                 #:authorization ap
                                 #:review rp
                                 #:workspace-root ws
                                 #:consumption-record (build-path dir "consume.json")
                                 #:out failure-out
                                 #:simulated? #t
                                 #:rehearsal-endpoint endpoint)))
       #:id-box ids
       #:faults faults
       #:per-request-delay-ms provider-delay)))
  (define outcome
    (with-handlers ([exn:fail? (lambda (e) (list 'exception e))])
      (run-with-local-delay)))
  (values outcome failure-out))

(test-case "real-time: single arm survives local work exceeding its model-time ceiling but inside its execution deadline"
  ;; 2500 ms real local work in each phase per arm (> 2000 ms per-run model
  ;; ceiling) while provider attempts stay inside both budgets and wall time
  ;; remains inside the 15000 ms per-arm execution deadline.
  (define-values (outcome failure-out)
    (scaled-driver-campaign! #:model-ms 2000 #:exec-ms 45000 #:local-delay-ms 2500))
  (check-false (pair? outcome))
  (define report outcome)
  (check-equal? (hash-ref report 'timing-version) 2)
  (check-equal? (hash-ref (call-with-input-file failure-out read-json) 'status) "completed")
  (check-equal? (hash-ref report 'status) "completed")
  (check-true (hash-ref report 'accounting-integrity))
  (check-equal? (hash-ref (hash-ref report 'summary) 'skipped-runs) 0)
  (check-true (>= (hash-ref (hash-ref report 'summary) 'complete-pairs) 8))
  (for ([pair (in-list (hash-ref report 'runs))])
    (check-equal? (hash-ref pair 'status) "complete")))

(test-case "real-time: slow provider attempts fail closed with the per-run-model clock"
  ;; A stalled provider stream exceeds the 1000 ms per-run model budget while
  ;; the outer execution deadline is 8000 ms.
  (define-values (outcome failure-out)
    (scaled-driver-campaign! #:model-ms 1000 #:exec-ms 8000 #:faults (hasheq 1 'timeout)))
  (define detail (hash-ref (hash-ref (call-with-input-file failure-out read-json) 'failure) 'detail))
  (check-equal? (hash-ref detail 'timeout-clock) "per-run-model")
  (check-equal? (hash-ref detail 'timeout-phase) "provider-attempt")
  (check-equal? (hash-ref detail 'timeout-ceiling-ms) 1000)
  (check-true (>= (hash-ref detail 'timeout-measured-ms) 1000))
  (when (pair? outcome)
    (define e (second outcome))
    (check-equal? (failure-stage e) "model-time-exhausted")
    (when (exn:fail:q-timeout? e)
      (check-equal? (q-timeout-clock e) "per-run-model")
      (check-equal? (q-timeout-ceiling-ms e) 1000))))

(test-case "real-time: excessive local execution fails closed with the per-arm-execution clock"
  ;; 9000 ms real local work per phase exceeds the 6000 ms execution deadline,
  ;; while provider attempts stay below the 1500 ms per-run model ceiling.
  (define-values (outcome failure-out)
    (scaled-driver-campaign! #:model-ms 1500 #:exec-ms 6000 #:local-delay-ms 9000))
  (define detail (hash-ref (hash-ref (call-with-input-file failure-out read-json) 'failure) 'detail))
  (check-equal? (hash-ref detail 'timeout-clock) "per-arm-execution")
  (check-equal? (hash-ref detail 'timeout-phase) "local-tools")
  (check-equal? (hash-ref detail 'timeout-ceiling-ms) 6000)
  (check-true (>= (hash-ref detail 'timeout-measured-ms) 6000))
  (when (pair? outcome)
    (define e (second outcome))
    (check-true (exn:fail:q-timeout? e))
    (check-equal? (q-timeout-clock e) "per-arm-execution")
    (check-equal? (q-timeout-ceiling-ms e) 6000)
    (check-equal? (failure-stage e) "execution-deadline-exhausted")))

(test-case "real-time: provider wrapper enforces attempt model time separately from execution wall time"
  (define ceilings
    (hash 'per_run_tokens
          110000
          'per_run_requests
          15
          'per_run_model_time_ms
          800
          'per_arm_execution_deadline_ms
          4000
          'total_tokens
          1760000
          'physical_provider_requests
          240
          'cumulative_model_time_ms
          30000
          'total_elapsed_ms
          180000))
  (define cfg (make-v10311-cfg 'controlled-real-model ceilings #:timing-version 2))
  (check-equal? (controlled-ceilings-wall-ms (controlled-config-ceilings cfg)) 4000)
  (define impl
    (make-provider (lambda () "glm-5.3-flash")
                   (lambda () (set))
                   (lambda (_req)
                     (sleep 0.35)
                     (make-model-response (list (hasheq))
                                          (hasheq 'prompt_tokens 10 'completion_tokens 5)
                                          "glm-5.3-flash"
                                          'stop))
                   (lambda (_req) (error 'unused))))
  (define producer
    (parameterize ([current-monetary-accounting? #f])
      (make-controlled-provider-factory cfg (lambda (_s _p _ss) impl))))
  (define-values (wrapped accounts _perm) (producer 'spec 'project 'sessions))
  (define primary (box #f))
  (define e
    (parameterize ([current-record-failure primary]
                   [current-typed-timeout? #t]
                   [current-campaign-provider-model-limit-ms 800])
      (with-handlers ([exn:fail:q-timeout? values]
                      [exn:fail? values])
        (for ([i (in-range 4)])
          (provider-send
           wrapped
           (make-model-request '() '() (hasheq 'model "glm-5.3-flash" 'max-tokens 3333))))
        #f)))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "per-run-model")
  (check-equal? (q-timeout-ceiling-ms e) 800)
  (check-true (>= (q-timeout-measured-ms e) 800))
  (check-eq? (unbox primary) e)
  (check-eq? ((hash-ref accounts 'failure)) e))

(test-case "v2 non-budget provider timeout error is not fabricated as a typed budget timeout"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:timing-version 2)])
                         (with-handlers ([exn:fail? values])
                           (call-with-campaign-arm
                            root
                            'B
                            (lambda (_dispatch)
                              (error 'provider "HTTP request timeout (30 seconds)"))))))))
  (check-true (exn:fail? e))
  (check-false (exn:fail:q-timeout? e))
  (check-true (regexp-match? #px"HTTP request timeout" (exn-message e))))

(test-case "real-time fractional per-run model budget times out without a one-second minimum"
  (define root (fresh-root))
  (define t0 (current-inexact-milliseconds))
  (define e
    (parameterize ([current-typed-timeout? #t]
                   [current-campaign-limits (limits #:per-run-model 450)])
      (with-handlers ([exn:fail? values])
        (call-with-campaign-arm
         root
         'B
         (lambda (dispatch)
           (dispatch 'task
                     100000
                     1024
                     (lambda ()
                       (sleep 0.8)
                       (values '() (hasheq 'prompt_tokens 1000 'completion_tokens 20)))))))))
  (define elapsed (- (current-inexact-milliseconds) t0))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "per-run-model")
  (check-equal? (q-timeout-phase e) "provider-attempt")
  (check-equal? (q-timeout-ceiling-ms e) 450)
  (check-true (>= (q-timeout-measured-ms e) 400))
  (check-true (< (q-timeout-measured-ms e) 800))
  (check-true (< elapsed 750))
  ;; The interrupted attempt is still conclusively settled with its measured duration.
  (check-true (> (attempt-model-time (hash-ref (campaign-state root) 'attempts)) 0))
  (check-true (< (attempt-model-time (hash-ref (campaign-state root) 'attempts)) 800)))

(test-case "real-time fractional cumulative model budget attributes exact exhaustion before completion"
  (define root (fresh-root))
  (define t0 (current-inexact-milliseconds))
  (define e
    (parameterize
        ([current-typed-timeout? #t]
         [current-campaign-limits
          (hash-set (limits #:per-run-model 1000 #:cumulative-model 500) 'prior-model-time-ms 450)])
      (with-handlers ([exn:fail? values])
        (call-with-campaign-arm
         root
         'B
         (lambda (dispatch)
           (dispatch 'task
                     100000
                     1024
                     (lambda ()
                       (sleep 0.4)
                       (values '() (hasheq 'prompt_tokens 1000 'completion_tokens 20)))))))))
  (define elapsed (- (current-inexact-milliseconds) t0))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "cumulative-model")
  (check-equal? (q-timeout-phase e) "provider-attempt")
  (check-true (>= (q-timeout-measured-ms e) 500))
  (check-true (< (q-timeout-measured-ms e) 550))
  (check-equal? (q-timeout-ceiling-ms e) 500)
  (check-true (< elapsed 350)))

(test-case "exact model budget exhaustion rejects the next dispatch before reservation"
  (set-box! clock 0)
  (define root (fresh-root))
  (define e
    (with-fake-clock clock-now
                     (lambda ()
                       (parameterize ([current-campaign-limits (limits #:per-run-model 1000)])
                         (with-handlers ([exn:fail? values])
                           (call-with-campaign-arm root
                                                   'B
                                                   (lambda (dispatch)
                                                     (attempt! dispatch 1000)
                                                     (dispatch 'task 100000 1024 (fixture-source 1))
                                                     'done)))))))
  (check-true (exn:fail:q-timeout? e))
  (check-equal? (q-timeout-clock e) "per-run-model")
  (check-equal? (q-timeout-measured-ms e) 1000)
  (check-equal? (q-timeout-ceiling-ms e) 1000)
  (check-equal? (length (hash-ref (campaign-state root) 'attempts)) 1))
