;; @speed fast
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         json
         "../benchmarks/eval/campaign-accounting.rkt")

(define (fixture proc)
  (define d (make-temporary-file "q-authority~a" 'directory))
  (file-or-directory-permissions d #o700)
  (dynamic-wind void
                (lambda ()
                  (initialize-campaign! d)
                  (proc d))
                (lambda () (delete-directory/files d))))
(define (rows d)
  (hash-ref (campaign-state d) 'attempts))
(define (request dispatch [purpose 'task] [n 100] [m 10])
  (dispatch purpose n m (lambda () (values 'ok (hasheq 'inputTokens n 'outputTokens m)))))
(define (blocked d)
  (define original (campaign-state d))
  (define entered 0)
  (for ([arm '(B T)])
    (check-exn exn:fail?
               (lambda () (call-with-campaign-arm d arm (lambda (_) (set! entered (add1 entered))))))
    (check-equal? entered 0)
    (check-exn exn:fail? (lambda () (initialize-campaign! d)))
    (check-equal? (campaign-state d) original)))
(test-case "serialization failure after dispatch retains actual usage"
  (fixture (lambda (d)
             (check-exn exn:fail?
                        (lambda ()
                          (call-with-campaign-arm d
                                                  'B
                                                  (lambda (dispatch)
                                                    (request dispatch 'smoke)
                                                    (jsexpr->string (void))))))
             (check-equal? (hash-ref (first (rows d)) 'actual) '(100 10))
             (blocked d))))
(test-case "crash before reconciliation and restart with outstanding liability"
  (fixture (lambda (d)
             (define ready (make-semaphore))
             (define t
               (thread (lambda ()
                         (call-with-campaign-arm d
                                                 'B
                                                 (lambda (dispatch)
                                                   (dispatch 'task
                                                             200
                                                             30
                                                             (lambda ()
                                                               (semaphore-post ready)
                                                               (sync never-evt))))))))
             (check-not-false (sync/timeout 5 ready))
             (kill-thread t)
             (thread-wait t)
             (check-false (hash-ref (first (rows d)) 'actual))
             (check-equal? (hash-ref (first (rows d)) 'reserved) '(200 30))
             (blocked d))))
(require racket/runtime-path)
(define-runtime-path accounting-module "../benchmarks/eval/campaign-accounting.rkt")
(test-case "actual OS process loss after ticket, before reconciliation; re-entry denied"
  (fixture (lambda (d)
             (define racket (find-executable-path "racket"))
             (define program
               `(begin
                  (require (file ,(path->string (simplify-path accounting-module))))
                  (call-with-campaign-arm ,(path->string d)
                                          'B
                                          (lambda (dispatch)
                                            (dispatch 'retry 100 30 (lambda () (exit 73)))))))
             (check-equal? (system*/exit-code racket "-e" (format "~s" program)) 73)
             (define totals (campaign-totals (campaign-state d)))
             (check-equal? (hash-ref totals 'unresolved-input) 100)
             (check-equal? (hash-ref totals 'observed-input) 0)
             (check-equal? (hash-ref totals 'retries) 1)
             (check-equal? (hash-ref totals 'unresolved-output) 30)
             (blocked d))))
(test-case "producer overrun stops even when caller catches exception"
  (fixture
   (lambda (d)
     (check-exn
      exn:fail?
      (lambda ()
        (call-with-campaign-arm
         d
         'B
         (lambda (dispatch)
           (check-exn
            exn:fail?
            (lambda ()
              (dispatch 'task 3 2 (lambda () (values 'ok (hasheq 'inputTokens 4 'outputTokens 1))))))
           (check-exn exn:fail? (lambda () (request dispatch)))))))
     (check-equal? (hash-ref (first (rows d)) 'actual) '(4 1))
     (blocked d))))
(test-case "duplicate invocation never reopens a completed arm"
  (fixture (lambda (d)
             (call-with-campaign-arm d 'B request)
             (check-exn exn:fail? (lambda () (call-with-campaign-arm d 'B request)))
             (call-with-campaign-arm d 'T request)
             (blocked d)
             (check-equal? (length (rows d)) 2))))
(test-case "two contenders released before admission; only one reservation and one producer"
  (fixture (lambda (d)
             (call-with-campaign-arm
              d
              'B
              (lambda (dispatch)
                (define ready (make-semaphore))
                (define go (make-semaphore))
                (define finish (make-semaphore))
                (define statuses (make-channel))
                (define (contend)
                  (semaphore-post ready)
                  (sync (semaphore-peek-evt go))
                  (with-handlers ([exn:fail? (lambda (_) (channel-put statuses 'denied))])
                    (dispatch 'task
                              200
                              30
                              (lambda ()
                                (channel-put statuses 'entered)
                                (sync (semaphore-peek-evt finish))
                                (values 'ok (hasheq 'inputTokens 120 'outputTokens 5))))))
                (define ts (list (thread contend) (thread contend)))
                (for ([_ ts])
                  (semaphore-wait ready))
                (semaphore-post go)
                (define results
                  (for/list ([_ ts])
                    (sync/timeout 10 statuses)))
                (define pending (rows d))
                (semaphore-post finish)
                (for ([t ts])
                  (thread-wait t))
                (check-equal? (count (lambda (r) (eq? r 'entered)) results) 1)
                (check-equal? (count (lambda (r) (eq? r 'denied)) results) 1)
                (check-equal? (map (lambda (row) (hash-ref row 'actual)) pending) '(#f))
                (check-equal? (map (lambda (row) (hash-ref row 'actual)) (rows d)) '((120 5))))))))
(test-case "concurrent reservation contention does not reach second producer"
  (fixture (lambda (d)
             (call-with-campaign-arm
              d
              'B
              (lambda (dispatch)
                (dispatch 'task
                          100
                          10
                          (lambda ()
                            (define t
                              (thread (lambda ()
                                        (check-exn exn:fail? (lambda () (request dispatch 'child))))))
                            (thread-wait t)
                            (values 'ok (hasheq 'inputTokens 12 'outputTokens 1))))))
             (check-equal? (length (rows d)) 1))))
(test-case "missing, partial, conflicting and malformed usage retain reservation"
  (for ([usage (list #f
                     (hasheq 'inputTokens 0)
                     (hasheq 'inputTokens 0 'outputTokens -1)
                     (hasheq 'inputTokens 10 'prompt_tokens 11 'outputTokens 1))])
    (fixture (lambda (d)
               (check-exn exn:fail?
                          (lambda ()
                            (call-with-campaign-arm
                             d
                             'B
                             (lambda (dispatch)
                               (dispatch 'verification 100 20 (lambda () (values #f usage)))))))
               (check-false (hash-ref (first (rows d)) 'actual))
               (blocked d)))))
(test-case "exhausted cumulative quota includes smoke, child, verification and real retry starts"
  (fixture (lambda (d)
             (for ([arm '(B T)])
               (call-with-campaign-arm d
                                       arm
                                       (lambda (dispatch)
                                         (for ([purpose '(smoke verification retry child)])
                                           (request dispatch purpose))
                                         (for ([_ 8])
                                           (request dispatch))
                                         (check-exn exn:fail? (lambda () (request dispatch))))))
             (check-equal? (length (rows d)) 24)
             (blocked d))))
(test-case "prospective reservation cannot overdraw remaining input, output or retry authority"
  (fixture (lambda (d)
             (call-with-campaign-arm d
                                     'B
                                     (lambda (dispatch)
                                       (request dispatch 'retry 109999 1000)
                                       (check-exn exn:fail? (lambda () (request dispatch 'retry 1 1)))
                                       (check-exn exn:fail? (lambda () (request dispatch 'task 2 1)))
                                       (for ([_ 2])
                                         (request dispatch 'task 0 1024))
                                       (check-exn exn:fail?
                                                  (lambda () (request dispatch 'task 1 953)))
                                       (request dispatch 'task 1 952)))
             (check-equal? (length (rows d)) 4))))
