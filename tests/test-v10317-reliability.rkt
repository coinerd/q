#lang racket

;; @covers benchmarks/eval/v10311-driver.rkt
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @covers benchmarks/eval/controlled-campaign.rkt
;; @covers benchmarks/eval/campaign-sites.rkt
;; @speed fast
;; @suite default
;; @boundary integration
;; @timeout 1800

(require rackunit
         json
         (only-in "../llm/provider-errors.rkt" provider-error)
         "helpers/v10311-loopback.rkt"
         (only-in "../util/json/checksum.rkt" sha256-file)
         "../benchmarks/eval/v10311-driver.rkt"
         (only-in "../benchmarks/eval/real-provider.rkt"
                  exn:fail:controlled-run
                  current-campaign-provider-model-limit-ms
                  current-monetary-accounting?)
         (submod "../benchmarks/eval/real-provider.rkt" test-support)
         (only-in "../benchmarks/eval/campaign-sites.rkt" current-record-failure)
         (submod "../benchmarks/eval/campaign-sites.rkt" test-support)
         (only-in "../benchmarks/eval/campaign-timing.rkt"
                  current-campaign-local-delay-hook
                  exn:fail:q-timeout
                  [exn:fail:q-timeout? timeout?])
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  campaign-state
                  transport-failure-stage
                  campaign-totals
                  initialize-campaign!
                  call-with-campaign-arm
                  current-campaign-settlement-hook
                  current-campaign-permit-hook))

(define (load p)
  (call-with-input-file p read-json))
(define (save p data)
  (call-with-output-file p (lambda (out) (write-json data out))))
(define private "sensitive-accounting-payload")

(define (inject!)
  (error 'fixture private))
(define (detail report)
  (hash-ref (hash-ref report 'failure) 'detail))

;; Exact-ceiling disposable rehearsal. Trap any entry to either pricing function
;; before the function reads a table, including after the outer handler unwinds.
(define (exercise observe
                  inspect
                  #:blocked? [blocked? #f]
                  #:usage [usage #f]
                  #:faults [faults (hasheq)]
                  #:total [total 1760000]
                  #:reverse? [reverse? #f])
  (define d (make-temporary-file "q-r17~a" 'directory))
  (define ws (build-path d "ws"))
  (define mp (build-path d "manifest.json"))
  (define ap (build-path d "authorization.json"))
  (define rp (build-path d "review.md"))
  (define out (build-path d "report.json"))
  (define diag (build-path d "report.json.diagnostics.json"))
  (define m (load "fixtures/v10315-audit/MANIFEST.json"))
  (define a (load "fixtures/v10313-campaign/AUTHORIZATION.json"))
  (define ceilings (hash-set* (hash-ref m 'ceilings) 'per_run_tokens 125000 'total_tokens total))
  (define root (build-path ws (hash-ref (first (hash-ref m 'runs)) 'workspace_key)))
  (define invoked 0)
  (define ids (box (list)))
  (dynamic-wind
   void
   (lambda ()
     (define runs (hash-ref m 'runs))
     (save mp
           (hash-set* m
                      'ceilings
                      ceilings
                      'runs
                      (if reverse?
                          (for/list ([r runs])
                            (hash-set r 'arm (if (equal? (hash-ref r 'arm) "ON") "OFF" "ON")))
                          runs)))
     (call-with-output-file
      rp
      (lambda (o) (fprintf o "Decision: APPROVED\nManifest SHA-256: ~a\n" (sha256-file mp))))
     (save ap
           (hash-set* a
                      'manifest_sha256
                      (sha256-file mp)
                      'net_ceilings
                      ceilings
                      'review
                      (hash-set (hash-ref a 'review) 'review_sha256 (sha256-file rp))))
     (when blocked?
       (make-directory out))
     (parameterize ([current-site-hook observe]
                    [current-campaign-permit-hook (lambda (id) (set-box! ids (list id)))]
                    [current-pricing-observer (lambda ()
                                                (set! invoked (add1 invoked))
                                                (error 'price "forbidden"))]
                    [current-v10311-clock (lambda () 1798200060000.0)]
                    [current-v10311-ancestry-check
                     (lambda (s _) (equal? s (hash-ref a 'qualified_implementation_sha256)))])
       (define outcome
         (with-handlers ([exn:fail? values])
           (call-with-v10311-loopback (lambda (endpoint)
                                        (run-v10311-campaign! #:manifest mp
                                                              #:authorization ap
                                                              #:review rp
                                                              #:workspace-root ws
                                                              #:consumption-record
                                                              (build-path d "fixture-only.json")
                                                              #:out out
                                                              #:simulated? #t
                                                              #:rehearsal-endpoint endpoint))
                                      #:faults faults
                                      #:usage-sequence usage
                                      #:id-box ids)))
       (define report
         (cond
           [(file-exists? out) (load out)]
           [(file-exists? diag) (load diag)]
           [else #f]))
       (when (and (file-exists? out) (file-exists? diag))
         (check-equal? (file->bytes out) (file->bytes diag)))
       (check-false (string-contains? (format "~a" report) private))
       (inspect outcome report root)
       (check-equal? invoked 0)))
   (lambda () (delete-directory/files d))))

(test-case "successful physical rows cannot turn a captured timeout into a completed arm"
  (define timeout
    (exn:fail:q-timeout private
                        (current-continuation-marks)
                        "per-run-model"
                        "local-tools"
                        60000
                        60000))
  (exercise (lambda (site)
              (when (eq? site 'evidence-assembly)
                (box-cas! (current-record-failure) #f timeout))
              (when (eq? site 'terminal-persistence)
                (inject!)))
            (lambda (e report root)
              (check-eq? e timeout)
              (check-false (hash-has-key? (hash-ref report 'context) 'secondary-site))
              (define state (campaign-state root))
              (check-equal? (hash-ref state 'phase) "B")
              (check-true (pair? (hash-ref state 'attempts))))))

(test-case "a typed preflight stop survives mission conversion and secondary evidence failure"
  (for ([secondary? '(#f #t)])
    (define captured #f)
    (exercise (lambda (site)
                (case site
                  [(local-tools) (current-campaign-provider-model-limit-ms 0)]
                  [(evidence-assembly)
                   (set! captured (unbox (current-record-failure)))
                   (when secondary?
                     (inject!))]))
              (lambda (e report root)
                (check-true (timeout? e))
                (check-eq? e captured)
                (check-equal? (hash-ref (detail report) 'timeout-clock) "per-run-model")
                (check-equal? (hash-ref (detail report) 'continuation) "stop")
                (when secondary?
                  (check-equal? (hash-ref (hash-ref report 'context) 'secondary-site)
                                "evidence-assembly"))
                (define s (campaign-state root))
                (check-equal? (hash-ref s 'phase) "B")
                (check-equal? (hash-ref s 'attempts) '())))))

(test-case "unknown provider HTTP status is not a transient server failure"
  (for ([status '(500 599 600 999)])
    (define e (provider-error "unavailable" (current-continuation-marks) (hasheq) 'server status))
    (check-equal? (transport-failure-stage e) (if (< status 600) "http-server" "http-other"))))

(test-case "B cumulative rejection blocks even a smaller T request before physical dispatch"
  (define n 0)
  (exercise (lambda (site)
              (when (eq? site 'local-tools)
                (set! n (add1 n))
                (when (> n 2)
                  (inject!))))
            (lambda (e r root)
              (define state (campaign-state root))
              (define rejection (first (hash-ref state 'admission-rejections)))
              (check-equal? (hash-ref rejection 'arm) "B")
              (check-equal? (hash-ref rejection 'governing-bound) "cumulative")
              (check-equal? (hash-ref (detail r) 'stop-reason) "cumulative-exhaustion")
              (check-equal? (map (lambda (a) (hash-ref a 'arm)) (hash-ref state 'attempts)) '("B"))
              (check-equal? (hash-ref (detail r) 'continuation) "stop"))
            #:usage '((109000 50) (100 20))
            #:total 125000
            #:reverse? #t))

(test-case "reject path-like and overlong workspace keys before creating any directories"
  (define m (load "fixtures/v10315-audit/MANIFEST.json"))
  (for ([key (list "../escape" "a/b" "a\\b" "." (make-string 200 #\x))])
    (define runs (hash-ref m 'runs))
    (define first-key (hash-ref (first runs) 'workspace_key))
    (check-exn exn:fail?
               (lambda ()
                 (validate-v10313-manifest! (hash-set m
                                                      'runs
                                                      (for/list ([r runs])
                                                        (if (equal? (hash-ref r 'workspace_key)
                                                                    first-key)
                                                            (hash-set r 'workspace_key key)
                                                            r))))))))

(for ([kind '(refusal mixed cumulative)])
  (test-case (format "non-isolated ~a must stop at first pair" kind)
    (define n 0)
    (exercise
     (lambda (site)
       (when (eq? site 'local-tools)
         (set! n (add1 n))
         (when (> n 2)
           (inject!))))
     (lambda (e r root)
       (define s (campaign-state root))
       (case kind
         [(refusal)
          (check-equal? (hash-ref (first (hash-ref s 'attempts)) 'failure-stage) "http-auth")]
         [(mixed)
          (check-true (hash-ref (hash-ref s 'B) 'infra-failure?))
          (check-equal? (hash-ref (last (hash-ref s 'attempts)) 'failure-stage) "http-server")]
         [(cumulative) (check-equal? (hash-ref (last (hash-ref s 'admission-rejections)) 'arm) "T")])
       (check-equal? n (if (eq? kind 'refusal) 1 2))
       (check-equal? (hash-ref (detail r) 'continuation) "stop")
       (when (eq? kind 'cumulative)
         (check-equal? (hash-ref (detail r) 'stop-reason)
                       "cumulative-exhaustion"
                       (format "~a"
                               (list (map (lambda (a) (hash-ref a 'arm)) (hash-ref s 'attempts))
                                     (hash-ref r 'failure))))
         (check-equal? (hash-ref (last (hash-ref s 'admission-rejections)) 'governing-bound)
                       "cumulative")))
     #:faults (case kind
                [(refusal) (hasheq 1 'http-401)]
                [(mixed) (hasheq 2 'http-500)]
                [else (hasheq)])
     #:usage (case kind
               [(mixed) '((120000 50))]
               [(cumulative) (append (make-list 7 '(8000 50)) '((63000 50)))]
               [else #f])
     #:total (if (eq? kind 'cumulative) 125000 1760000))))

(test-case "legacy quota recovery and exhaustion checks never request pricing"
  (define m (load "fixtures/v10315-audit/MANIFEST.json"))
  (define ceilings (hash-ref m 'ceilings))
  (define states (list (hasheq 'attempts '())))
  (parameterize ([current-pricing-observer (lambda () (error 'price "forbidden"))])
    (check-true (remaining-quota? states ceilings (current-inexact-monotonic-milliseconds)))
    (check-not-false (v10311-manifest-limits ceilings states 0 0 #:timing-version 2))))

(test-case "unknown controlled codes and detail payloads do not escape the diagnostic vocabulary"
  (define e
    (exn:fail:controlled-run private (current-continuation-marks) (string->symbol private) #f))
  (check-false (string-contains? (format "~a" (failure-classification e (hasheq))) private)))

(test-case "local network exception without a failed send cannot continue"
  (define n 0)
  (exercise (lambda (site)
              (when (eq? site 'post-settlement)
                (set! n (add1 n))
                (raise (exn:fail:network "unavailable" (current-continuation-marks)))))
            (lambda (e r root)
              (check-pred exn:fail:network? e)
              (check-equal? n 1)
              (check-equal? (hash-ref (detail r) 'failure-site) "post-settlement")
              (check-equal? (hash-ref (detail r) 'continuation) "stop"))))

(test-case "T setup failure cannot inherit exhausted B attribution"
  (define n 0)
  (exercise (lambda (site)
              (when (eq? site 'local-tools)
                (set! n (add1 n))
                (when (= n 2)
                  (inject!))))
            (lambda (e r root)
              (check-exn (regexp private) (lambda () (raise e)))
              (check-equal? (hash-ref (hash-ref r 'context) 'ledger-arm) "T")
              (define partial (hash-ref (load (build-path root "pair-report.json")) 'e3-evidence))
              (check-equal? (map (lambda (rec) (hash-ref rec 'arm)) (hash-ref partial 'records))
                            '("B"))
              (check-equal? (hash-ref (first (hash-ref partial 'records)) 'evidence-diagnostic)
                            (hash-ref (hash-ref (campaign-state root) 'B) 'evidence-diagnostic))
              (check-equal? (hash-ref (hash-ref r 'context) 'failed-rows) '()))
            #:usage '((120000 50))))

(test-case "independent same-arm assembly mismatch after rejection is not exhaustion"
  (define n 0)
  (exercise (lambda (site)
              (when (eq? site 'reconciliation)
                (set! n (add1 n))
                (if (= n 1)
                    (raise (exn:fail:controlled-run "fixture: assembly coverage"
                                                    (current-continuation-marks)
                                                    'assembly-coverage
                                                    #f))
                    (inject!))))
            (lambda (e r root)
              (check-equal? n 1)
              (check-equal? (hash-ref (hash-ref r 'failure) 'code) "assembly-coverage")
              (check-equal? (hash-ref (detail r) 'continuation) "stop"))
            #:usage '((120000 50))))

(for ([secondary? '(#f #t)])
  (test-case (format "failed attempt retains primary identity and liability, secondary ~a" secondary?)
    (define root (make-temporary-file "r17-failed~a" 'directory))
    (define original (exn:fail:contract private (current-continuation-marks)))
    (dynamic-wind
     void
     (lambda ()
       (file-or-directory-permissions root #o700)
       (parameterize ([current-monetary-accounting? #f]
                      [current-campaign-settlement-hook
                       (and secondary? (lambda (_) (error 'secondary "storage")))])
         (initialize-campaign! root)
         (check-eq? (with-handlers ([exn:fail? values])
                      (call-with-campaign-arm
                       root
                       'B
                       (lambda (dispatch) (dispatch 'task 2000 256 (lambda () (raise original))))))
                    original)
         (define state (campaign-state root))
         (define row (first (hash-ref state 'attempts)))
         (check-equal? (hash-ref (campaign-totals state) 'encumbered-input) 2000)
         (check-false (hash-ref row 'actual))
         (unless secondary?
           (check-equal? (hash-ref (hash-ref row 'settlement-checkpoint) 'status) "failed"))))
     (lambda () (delete-directory/files root)))))

(test-case "typed interruption preserves the timeout and settles the pending prefix, or retains liability"
  (for ([broken? '(#f #t)])
    (define root (make-temporary-file "r17-timeout~a" 'directory))
    (define timeout
      (exn:fail:q-timeout private
                          (current-continuation-marks)
                          "per-arm-execution"
                          "local-tools"
                          300000
                          300000))
    (define (interrupt change!)
      (change! (lambda (s)
                 (hash-set s
                           'attempts
                           (list (hasheq 'arm
                                         "B"
                                         'purpose
                                         "task"
                                         'logical
                                         1
                                         'start-ms
                                         0
                                         'actual
                                         #f
                                         'reserved
                                         '(1000 256))))))
      (when broken?
        (error 'secondary "storage")))
    (dynamic-wind void
                  (lambda ()
                    (file-or-directory-permissions root #o700)
                    (parameterize ([current-monetary-accounting? #f]
                                   [current-campaign-settlement-hook interrupt])
                      (initialize-campaign! root)
                      (check-eq? (with-handlers ([exn:fail? values])
                                   (call-with-campaign-arm root 'B (lambda (_) (raise timeout))))
                                 timeout)
                      (define state (campaign-state root))
                      (define row (first (hash-ref state 'attempts)))
                      (check-equal? (hash-ref (campaign-totals state) 'unsettled) (if broken? 1 0))
                      (check-equal? (hash-ref (campaign-totals state) 'encumbered-input) 1000)
                      (unless broken?
                        (check-equal? (hash-ref row 'timeout-clock) "per-arm-execution")
                        (check-equal? (hash-ref (hash-ref row 'settlement-checkpoint) 'status)
                                      "failed"))))
                  (lambda () (delete-directory/files root)))))

(test-case "a secondary journal failure cannot replace a typed primary or authorize continuation"
  (define original (exn:fail:controlled-run private (current-continuation-marks) 'accounting #f))
  (exercise (lambda (site)
              (when (eq? site 'terminal-fsync)
                (set-box! (current-record-failure) original)
                (error 'fixture "secondary")))
            (lambda (e r root)
              (check-eq? e original)
              (check-equal? (hash-ref (hash-ref r 'failure) 'code) "accounting")
              (check-equal? (hash-ref (hash-ref r 'context) 'secondary-site) "terminal-fsync")
              (check-equal? (hash-ref (detail r) 'continuation) "stop")
              (check-equal? (hash-ref (campaign-state root) 'phase) "B"))))

(test-case "16-arm reports reproduce final sealed records, pair-local ordered surfaces and disjoint timing"
  (exercise
   void
   (lambda (outcome r root)
     (when (exn? outcome)
       (raise outcome))
     (define pairs (hash-ref r 'runs))
     (check-equal? (length pairs) 8)
     (for ([pair pairs])
       (define state
         (campaign-state (simplify-path (build-path root 'up (hash-ref pair 'workspace-key)))))
       (define e3 (hash-ref pair 'e3-evidence))
       (define sealed (list (hash-ref state 'B) (hash-ref state 'T)))
       (for ([rec sealed]
             [export (hash-ref e3 'records)])
         (for ([key '(evidence-diagnostic operation-stages evidence-bytes recovery-status)])
           (check-equal? (hash-ref export key #f) (hash-ref rec key)))
         (check-equal? (hash-ref rec 'recovery-status)
                       (if (equal? (hash-ref rec 'task) "r13-recovery") "success" "not-applicable")))
       (check-equal? (hash-ref e3 'surface-log)
                     (append* (for/list ([rec sealed])
                                (for/list ([row (hash-ref rec 'provider-tool-surface)])
                                  (hash-set* row
                                             'arm
                                             (hash-ref rec 'arm)
                                             'treatment-arm
                                             (hash-ref rec 'treatment-arm)
                                             'workload
                                             (hash-ref rec 'task))))))
       (for ([arm '(B T)])
         (define t (hash-ref (hash-ref pair 'arm-timing) arm))
         (check-true (hash-ref t 'clock-valid?))
         (define phases (hash-ref t 'phase-ms))
         (for ([p '(mission-setup local-tools
                                  tool-execution
                                  permission-check
                                  assembly-evidence
                                  request-assembly
                                  admission
                                  provider-attempt
                                  verification
                                  terminal-fsync
                                  terminal-reload)])
           (check-true (hash-has-key? phases p)))
         (check-equal? (hash-ref t 'elapsed-ms) (apply + (hash-values phases))))))))

(test-case "arm 16 interrupted at persistence preserves 15 terminal records and the final settled prefix"
  (define n 0)
  (exercise (lambda (site)
              (when (eq? site 'terminal-persistence)
                (set! n (add1 n))
                (when (= n 16)
                  (inject!))))
            (lambda (e r root)
              (check-exn (regexp private) (lambda () (raise e)))
              (check-equal? n 16)
              (define timing (hash-ref (hash-ref r (quote context)) (quote arm-timing)))
              (for ([arm (quote (B T))])
                (define t (hash-ref timing arm))
                (check-true (hash-ref t (quote clock-valid?)))
                (check-equal? (hash-ref t (quote elapsed-ms))
                              (apply + (hash-values (hash-ref t (quote phase-ms))))))
              (check-false (hash-has-key? (hash-ref (hash-ref timing (quote T)) (quote phase-ms))
                                          (quote terminal-write)))
              (define progress (load (build-path root "campaign-progress.json")))
              (check-equal? (hash-ref progress 'complete-pairs) 7)
              (check-equal? (hash-ref progress 'incomplete-pairs) 1)
              (define dir (simplify-path (build-path root 'up)))
              (define states
                (for/list ([p (directory-list dir #:build? #t)])
                  (campaign-state p)))
              (check-equal? (length states) 8)
              (check-equal? (count (lambda (s) (hash-has-key? s 'B)) states) 8)
              (check-equal? (count (lambda (s) (hash-has-key? s 'T)) states) 7)
              (for* ([state states]
                     [row (hash-ref state 'attempts)])
                (check-equal? (hash-ref (hash-ref row 'settlement-checkpoint) 'status) "measured")))))

;; Sites are exercised on the actual driver path, not by calling the mark helper.
(for ([target (in-list sites)])
  (test-case (format "injected ~a preserves primary and stops" target)
    (define secondary? (memq target '(failure-report diagnostics)))
    (define primary (if secondary? 'local-tools target))
    (define seen '())
    (exercise
     (lambda (site)
       (set! seen (cons site seen))
       (cond
         [(eq? primary site) (inject!)]
         [(eq? target site) (error 'secondary "report sink failed")]))
     (lambda (e r root)
       (check-not-false (memq target seen))
       (check-exn (regexp private) (lambda () (raise e)))
       (check-equal? (hash-ref (detail r) 'failure-site) (symbol->string primary))
       (when (eq? target 'post-settlement)
         (define state (campaign-state root))
         (check-equal? (hash-ref state 'phase) "B")
         (check-equal? (length (hash-ref state 'attempts)) 1)
         (check-equal? (hash-ref (hash-ref (car (hash-ref state 'attempts)) 'settlement-checkpoint)
                                 'status)
                       "measured"))
       (when (eq? target 'report)
         (check-equal? (hash-ref (load (build-path root "campaign-progress.json")) 'complete-pairs)
                       8))))))

(test-case "non-hash, mutable and adversarial controlled details cannot obscure or leak the primary error"
  (for ([value (list #f
                     'provider-quota
                     private
                     (make-hash)
                     (hasheq 'value private 'stage private 'expected 4))])
    (define e (exn:fail:controlled-run private (current-continuation-marks) 'accounting value))
    (define failure (failure-classification e (hasheq)))
    (check-equal? (hash-ref failure 'code) "accounting")
    (check-false (string-contains? (format "~a" failure) private))))

(test-case "subscription failure, recovery and both reports never enter pricing; last checkpoint survives"
  (parameterize ([current-campaign-local-delay-hook (lambda (phase)
                                                      (when (equal? phase "verification")
                                                        (inject!)))])
    (exercise void
              (lambda (e r root)
                (check-exn (regexp private) (lambda () (raise e)))
                (define state (campaign-state root))
                (define totals (campaign-totals state))
                (check-false (hash-ref totals 'spend-usd))
                (check-equal? (hash-ref (hash-ref r 'ledger) 'totals) totals)
                (check-equal? (hash-ref state 'phase) "B")
                (for ([row (hash-ref state 'attempts)]
                      [i (in-naturals 1)])
                  (define checkpoint (hash-ref row 'settlement-checkpoint))
                  (check-equal? (hash-ref checkpoint 'arm-requests) i)
                  (check-equal? (hash-ref checkpoint 'status) "measured"))))))

(test-case "unwritable main report cannot replace the original; diagnostic sibling still written"
  (parameterize ([current-campaign-local-delay-hook (lambda (_) (inject!))])
    (exercise void
              (lambda (e r _root)
                (check-exn (regexp private) (lambda () (raise e)))
                (check-equal? (hash-ref r 'status) "failed"))
              #:blocked? #t)))
