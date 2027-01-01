#lang racket

;; @covers benchmarks/eval/campaign-sites.rkt
;; @covers benchmarks/eval/campaign-timing.rkt
;; @speed fast
;; @suite default
;; @boundary unit

(require rackunit
         json
         "../benchmarks/eval/campaign-sites.rkt"
         (submod "../benchmarks/eval/campaign-sites.rkt" test-support)
         "../benchmarks/eval/campaign-timing.rkt")

(define (check-phases snapshot expected)
  (define totals (hash-ref snapshot 'phase-ms))
  (check-equal? totals expected)
  (check-equal? (hash-ref snapshot 'elapsed-ms) (apply + (hash-values totals)))
  (check-true (hash-ref snapshot 'clock-valid?))
  (check-true (jsexpr? snapshot)))

(module+ test
  (test-case "passive permission and tool phases never wrap authority or replace outcomes"
    (define observe (dynamic-require "../util/tool-outcomes.rkt" 'current-tool-phase-observer))
    (define measured (dynamic-require "../util/tool-outcomes.rkt" 'call-with-tool-phase))
    (for ([start (list (lambda (_) (values)) (lambda (_) (values void void)))])
      (parameterize ([observe start])
        (check-equal? (measured 'tool-execution (lambda () 7)) 7)))
    (for ([start (list (lambda (_) (raise 'clock-failed))
                       (lambda (_) (lambda () (raise 'clock-failed))))])
      (parameterize ([observe start])
        (check-false (measured 'permission-request (lambda () #f)))
        (check-exn #rx"original"
                   (lambda () (measured 'tool-execution (lambda () (error 'fixture "original")))))))
    (for ([broken '(entry exit neither)])
      (define seen '())
      (define (start site)
        (set! seen (cons site seen))
        (when (eq? broken 'entry)
          (error 'fixture "entry"))
        (lambda ()
          (when (eq? broken 'exit)
            (error 'fixture "exit"))))
      (parameterize ([observe start])
        (check-false (measured 'permission-check (lambda () #f)))
        (check-exn #rx"original"
                   (lambda () (measured 'tool-execution (lambda () (error 'fixture "original")))))
        (check-equal? seen '(tool-execution permission-check)))))

  (test-case "disabled timing preserves marks, hooks, values and validation"
    (check-false (current-campaign-phase-meter))
    (define seen '())
    (parameterize ([current-site-hook (lambda (site) (set! seen (cons site seen)))])
      (define-values (a b) (at-campaign-site 'local-tools (lambda () (values 1 2))))
      (check-equal? (list a b) '(1 2))
      (check-exn (lambda (e) (eq? 'settlement (campaign-failure-site e)))
                 (lambda () (at-campaign-site 'settlement (lambda () (error 'fixture)))))
      (check-exn #rx"unknown operation" (lambda () (at-campaign-site 'secret void)))
      (check-equal? seen '(settlement local-tools))))

  (test-case "floor cumulative time once; repeated and nested sites resume exclusively"
    (define t 100.25)
    (define meter (make-campaign-phase-meter #:clock (lambda () t)))
    (parameterize ([current-campaign-phase-meter meter])
      (set! t 101.75)
      (define-values (a b)
        (at-campaign-site 'local-tools
                          (lambda ()
                            (set! t 103.5)
                            (at-campaign-site 'verification (lambda () (set! t 106.375)))
                            (set! t 107.75)
                            (at-campaign-site 'local-tools (lambda () (set! t 109.375)))
                            (set! t 110.25)
                            (values 7 8))))
      (check-equal? (list a b) '(7 8)))
    (set! t 112.25)
    (check-phases (campaign-phase-snapshot meter #:finish? #t)
                  (hasheq 'unattributed 3 'local-tools 6 'verification 3)))

  (test-case "inherited workers overlap; an older exit never pops the newer site"
    (define t 0)
    (define meter (make-campaign-phase-meter #:clock (lambda () t)))
    (define ready (make-semaphore))
    (define (worker site go)
      (define th
        (thread (lambda ()
                  (at-campaign-site site
                                    (lambda ()
                                      (semaphore-post ready)
                                      (semaphore-wait go))))))
      (semaphore-wait ready)
      th)
    (parameterize ([current-campaign-phase-meter meter])
      (at-campaign-site 'local-tools
                        (lambda ()
                          (define a (make-semaphore))
                          (define b (make-semaphore))
                          (set! t 3)
                          (define one (worker 'pre-dispatch a))
                          (set! t 7)
                          (define two (worker 'provider-attempt b))
                          (set! t 9)
                          (semaphore-post a)
                          (thread-wait one)
                          (set! t 11)
                          (semaphore-post b)
                          (thread-wait two)
                          (set! t 15))))
    (check-phases (campaign-phase-snapshot meter)
                  (hasheq 'unattributed 0 'local-tools 7 'pre-dispatch 4 'provider-attempt 4)))

  (test-case "hard stop skips dynamic-wind; snapshot closes dead site and freezes on demand"
    (define t 0)
    (define meter (make-campaign-phase-meter #:clock (lambda () t)))
    (define ready (make-semaphore))
    (define owner (make-custodian))
    (define th
      (parameterize ([current-campaign-phase-meter meter]
                     [current-custodian owner])
        (thread (lambda ()
                  (at-campaign-site 'provider-attempt
                                    (lambda ()
                                      (semaphore-post ready)
                                      (sync never-evt)))))))
    (semaphore-wait ready)
    (set! t 14)
    (custodian-shutdown-all owner)
    (thread-wait th)
    (check-phases (campaign-phase-snapshot meter) (hasheq 'unattributed 0 'provider-attempt 14))
    (set! t 22)
    (define final (campaign-phase-snapshot meter #:finish? #t))
    (check-phases final (hasheq 'unattributed 8 'provider-attempt 14))
    (set! t 85)
    (parameterize ([current-campaign-phase-meter meter])
      (at-campaign-site 'report void))
    (check-equal? final (campaign-phase-snapshot meter)))

  (test-case "a supervisor can freeze an interrupted arm while its worker is still unwinding"
    (define t 0)
    (define reads 0)
    (define meter
      (make-campaign-phase-meter #:clock (lambda ()
                                           (set! reads (add1 reads))
                                           t)))
    (define ready (make-semaphore))
    (define resume (make-semaphore))
    (define worker
      (parameterize ([current-campaign-phase-meter meter])
        (thread (lambda ()
                  (at-campaign-site 'local-tools
                                    (lambda ()
                                      (semaphore-post ready)
                                      (semaphore-wait resume)))))))
    (semaphore-wait ready)
    (set! t 3)
    (define checkpoint (campaign-phase-snapshot meter))
    (set! t 6)
    (define final (campaign-phase-snapshot meter #:finish? #t))
    (define reads-at-finish reads)
    (define next (make-campaign-phase-meter #:clock (lambda () t)))
    (parameterize ([current-campaign-phase-meter next])
      (at-campaign-site 'verification
                        (lambda ()
                          (set! t 9)
                          (semaphore-post resume)
                          (thread-wait worker)
                          (set! t 11))))
    (check-phases checkpoint (hasheq 'unattributed 0 'local-tools 3))
    (check-phases final (hasheq 'unattributed 0 'local-tools 6))
    (check-equal? final (campaign-phase-snapshot meter #:finish? #t))
    (check-equal? reads reads-at-finish)
    (check-phases (campaign-phase-snapshot next #:finish? #t)
                  (hasheq 'unattributed 0 'verification 5)))

  (test-case "hook failure preserves exception identity and site without retaining details"
    (define t 0)
    (define meter (make-campaign-phase-meter #:clock (lambda () t)))
    (define primary #f)
    (define caught
      (with-handlers ([exn:fail? values])
        (parameterize ([current-campaign-phase-meter meter]
                       [current-site-hook (lambda (site)
                                            (when (eq? site 'settlement)
                                              (set! t 5)
                                              (set! primary
                                                    (exn:fail "secret" (current-continuation-marks)))
                                              (raise primary)))])
          (at-campaign-site 'pre-dispatch
                            (lambda ()
                              (set! t 2)
                              (at-campaign-site 'settlement void))))))
    (check-eq? caught primary)
    (check-eq? (campaign-failure-site caught) 'settlement)
    (define snap (campaign-phase-snapshot meter #:finish? #t))
    (check-phases snap (hasheq 'unattributed 0 'pre-dispatch 2 'settlement 3))
    (check-false (regexp-match? #rx"secret" (jsexpr->string snap))))

  (test-case "break unwinds a worker without swallowing or replacing its exception"
    (define t 0)
    (define meter (make-campaign-phase-meter #:clock (lambda () t)))
    (define ready (make-semaphore))
    (define caught #f)
    (define worker
      (parameterize ([current-campaign-phase-meter meter])
        (thread (lambda ()
                  (with-handlers ([exn:break? (lambda (e) (set! caught e))])
                    (at-campaign-site 'verification
                                      (lambda ()
                                        (semaphore-post ready)
                                        (sync never-evt))))))))
    (semaphore-wait ready)
    (set! t 7)
    (break-thread worker)
    (thread-wait worker)
    (check-pred exn:break? caught)
    (check-eq? (campaign-failure-site caught) 'verification)
    (set! t 10)
    (check-phases (campaign-phase-snapshot meter #:finish? #t)
                  (hasheq 'unattributed 3 'verification 7)))

  (test-case "default clock: bounded allowlisted totals only, even after repeated observations"
    (define meter (make-campaign-phase-meter))
    (parameterize ([current-campaign-phase-meter meter])
      (check-exn #rx"unknown operation" (lambda () (at-campaign-site 'secret void)))
      (for* ([site (in-list sites)]
             [i (in-range 3)])
        (at-campaign-site site void)))
    (define snap (campaign-phase-snapshot meter #:finish? #t))
    (define totals (hash-ref snap 'phase-ms))
    (check-equal? (hash-count snap) 3)
    (check-equal? (hash-count totals) (add1 (length sites)))
    (for ([site (in-list (cons 'unattributed sites))])
      (check-pred exact-nonnegative-integer? (hash-ref totals site)))
    (check-phases snap totals))

  (test-case "invalid timing cannot mask an operation failure or leak clock details"
    (for ([bad (list (lambda () (error 'clock "secret"))
                     (lambda () +nan.0)
                     (lambda () -1)
                     (lambda () 1e100))])
      (define clock (lambda () 0))
      (define meter (make-campaign-phase-meter #:clock (lambda () (clock))))
      (define primary (exn:fail "primary" (current-continuation-marks)))
      (check-exn (lambda (e) (eq? e primary))
                 (lambda ()
                   (parameterize ([current-campaign-phase-meter meter])
                     (at-campaign-site 'report
                                       (lambda ()
                                         (set! clock bad)
                                         (raise primary))))))
      (define snap (campaign-phase-snapshot meter #:finish? #t))
      (check-false (hash-ref snap 'clock-valid?))
      (check-equal? (hash-ref snap 'elapsed-ms) 0)
      (check-false (regexp-match? #rx"secret" (jsexpr->string snap))))))
