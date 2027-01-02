#lang racket
;; @covers benchmarks/eval/campaign-accounting.rkt
;; @covers benchmarks/eval/controlled-campaign.rkt
;; @covers extensions/gsd/supplemental-evidence-store.rkt
;; @speed fast
;; @suite default
;; @boundary integration

(require rackunit
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  initialize-campaign!
                  campaign-state
                  call-with-campaign-arm)
         (only-in "../benchmarks/eval/real-provider.rkt"
                  current-monetary-accounting?
                  exn:fail:controlled-run?
                  exn:fail:controlled-run-code)
         (only-in "../benchmarks/eval/campaign-sites.rkt" campaign-failure-site)
         (submod "../benchmarks/eval/campaign-sites.rkt" test-support)
         (only-in "../extensions/gsd/supplemental-evidence-store.rkt" bytes-for))

(define (fixture value inspect [hook void])
  (define d (make-temporary-file "terminal~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (file-or-directory-permissions d #o700)
                  (parameterize ([current-monetary-accounting? #f]
                                 [current-site-hook hook])
                    (initialize-campaign! d)
                    (define result
                      (with-handlers ([exn:fail? values])
                        (call-with-campaign-arm
                         d
                         'B
                         (lambda (dispatch)
                           (dispatch 'task
                                     100
                                     10
                                     (lambda ()
                                       (values 'ok (hasheq 'inputTokens 99 'outputTokens 9))))
                           value))))
                    (define state (campaign-state d))
                    (check-equal? (file->bytes (build-path d "campaign.json")) (bytes-for state))
                    (define row (first (hash-ref state 'attempts)))
                    (check-equal? (hash-ref (hash-ref row 'settlement-checkpoint) 'observed-input) 99)
                    (inspect result state)))
                (lambda () (delete-directory/files d))))

(for ([code
       '(accounting ceiling-provider-quota-exceeded budget-exhaustion infra-failure #f "accounting")])
  (test-case (format "terminal round trip: ~a" code)
    (fixture (hasheq 'infra-failure-code code 'infra-failure? (and code #t) 'evidence-bytes 0)
             (lambda (result state)
               (check-false (exn? result))
               (check-equal? result (hash-ref state 'B))
               (check-equal? (hash-ref result 'infra-failure-code)
                             (if (symbol? code)
                                 (symbol->string code)
                                 code))
               (check-equal? (hash-ref result 'evidence-bytes) (bytes-length (bytes-for result)))))))

(test-case "noncanonical values and untrusted codes rejected without leaking or completing"
  (for ([value (list (hasheq 'infra-failure-code 'secret-value)
                     (hasheq 'infra-failure-code "secret-value")
                     (hasheq 'nested (list 'secret-value))
                     (hasheq 'nested 0.1)
                     (hasheq 'nested (make-hash))
                     (hasheq 'nested (void))
                     (hasheq 'nested
                             (for/fold ([x 0]) ([_ (in-range 64)])
                               (list x))))])
    (fixture value
             (lambda (e s)
               (check-true (exn:fail:controlled-run? e))
               (check-eq? (exn:fail:controlled-run-code e) 'terminal-invalid)
               (check-false (string-contains? (exn-message e) "secret-value"))
               (check-equal? (hash-ref s 'phase) "B")))))

(test-case "actual canonical terminal limit including enrichment and own size"
  (define base (hasheq 'text "" 'evidence-bytes 131072))
  (for ([size '(131072 131073 1048577)])
    (fixture (hash-set base 'text (make-string (- size (bytes-length (bytes-for base))) #\x))
             (lambda (result state)
               (if (= size 131072)
                   (check-equal? (hash-ref result 'evidence-bytes) size)
                   (begin
                     (check-true (exn:fail:controlled-run? result))
                     (check-eq? (exn:fail:controlled-run-code result) 'evidence-size)
                     (check-false (hash-has-key? state 'B))))))))

(for ([target '(terminal-lock terminal-read
                              terminal-idle
                              terminal-quota
                              terminal-encode
                              terminal-seal
                              terminal-write
                              terminal-fsync
                              terminal-rename
                              terminal-directory-sync
                              terminal-reload)])
  (test-case (format "durable prefix across ~a failure" target)
    (define injected #f)
    (fixture
     (hasheq 'evidence-bytes 0)
     (lambda (result state)
       (check-true (exn? injected))
       (check-eq? result injected)
       (check-eq? (campaign-failure-site result) target)
       (check-equal? (hash-ref state 'phase)
                     (if (memq target '(terminal-directory-sync terminal-reload)) "B-done" "B")))
     (lambda (site)
       (when (eq? target site)
         (set! injected (exn:fail "secret-value" (current-continuation-marks)))
         (raise injected))))))
