;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         racket/file
         racket/string
         json
         "../benchmarks/eval/campaign-accounting.rkt"
         "../benchmarks/eval/c1-restart.rkt"
         (only-in "../benchmarks/eval/c1-restart.rkt" failure-outcome))

(define (read-body in)
  (let loop ([n 0])
    (define h (read-line in 'any))
    (define m (regexp-match #px"(?i:^Content-Length: *([0-9]+))" h))
    (cond
      [m (loop (string->number (cadr m)))]
      [(equal? h "") (read-bytes n in)]
      [else (loop n)])))

(define (serve-incomplete! listener)
  (thread (lambda ()
            (define-values (in out) (tcp-accept listener))
            (read-line in 'any)
            (read-body in)
            (define frame1
              (hasheq 'model
                      "glm-5.3-flash"
                      'id
                      "native-1"
                      'choices
                      (list (hasheq 'delta (hasheq 'content "partial")))))
            (define frame2 (hasheq 'choices (list (hasheq 'finish_reason "stop"))))
            (display "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n" out)
            (fprintf out "data: ~a\n\n" (jsexpr->string frame1))
            (fprintf out "data: ~a\n\n" (jsexpr->string frame2))
            (display "data: [DONE]\n\n" out)
            (close-output-port out)
            (close-input-port in)
            (tcp-close listener))))

(define (serve-status! listener status)
  (thread (lambda ()
            (define-values (in out) (tcp-accept listener))
            (read-line in 'any)
            (read-body in)
            (fprintf out
                     "HTTP/1.1 ~a test\r\nContent-Type: text/plain\r\nContent-Length: 2\r\n\r\nno"
                     status)
            (close-output-port out)
            (close-input-port in)
            (tcp-close listener))))

(test-case "failure classification names explicit infrastructure errors"
  (check-equal? (failure-outcome "provider infrastructure failure: infrastructure-failure")
                'infrastructure-failure)
  (check-equal? (failure-outcome "accounting failure: accounting-failure") 'accounting-uncertainty)
  (for ([stage '("time-expired" "http-context-too-large" "provider-context-too-large")])
    (check-equal?
     (failure-outcome (format "provider infrastructure failure: infrastructure-failure (~a)" stage))
     'infrastructure-failure)))

(test-case "transport failure is settled and classified before resumption evidence"
  (define d (make-temporary-file "q-transport~a" 'directory))
  (file-or-directory-permissions d #o700)
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (initialize-campaign! d)
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (serve-incomplete! listener)
       (define outcome-box (box #f))
       (define message
         (with-handlers ([exn:fail? exn-message])
           (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box)
           #f))
       (check-equal? (unbox outcome-box) 'infrastructure-failure)
       (check-true (string-contains? message "stream-incomplete"))
       (check-false (string-contains? message "native-1"))
       (check-false (string-contains? message "partial"))
       (define attempts (hash-ref (campaign-state d) 'attempts '()))
       (check-equal? (length attempts) 1)
       (define row (car attempts))
       (check-false (hash-ref row 'actual #f))
       (check-true (hash-has-key? row 'end-ms))
       (check-equal? (hash-ref row 'identity-disposition #f) "infrastructure-failure")
       (check-equal? (hash-ref row 'failure-stage #f) "stream-incomplete")))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files d))))

(test-case "unresolved accounting dominates transport failure classification"
  (define d (make-temporary-file "q-transport-unresolved~a" 'directory))
  (file-or-directory-permissions d #o700)
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (initialize-campaign! d)
     (parameterize ([current-custodian cust]
                    [current-campaign-settlement-hook
                     (lambda (mutate!)
                       (mutate! (lambda (s)
                                  (hash-update s
                                               'attempts
                                               (lambda (rs)
                                                 (for/list ([r (in-list rs)])
                                                   (hash-update r 'start-ms add1)))))))])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (serve-incomplete! listener)
       (define outcome-box (box #f))
       (define message
         (with-handlers ([exn:fail? exn-message])
           (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box)
           #f))
       (check-equal? (unbox outcome-box) 'accounting-uncertainty)
       (check-true (string-contains? message "accounting uncertainty"))
       (define row (car (hash-ref (campaign-state d) 'attempts '())))
       (check-false (hash-ref row 'actual #f))
       (check-false (hash-ref row 'identity-disposition #f))))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files d))))

(test-case "HTTP auth failure reports a redacted stage token"
  (define d (make-temporary-file "q-transport-auth~a" 'directory))
  (file-or-directory-permissions d #o700)
  (define cust (make-custodian))
  (dynamic-wind
   void
   (lambda ()
     (initialize-campaign! d)
     (parameterize ([current-custodian cust])
       (define listener (tcp-listen 0 4 #t "127.0.0.1"))
       (define-values (_ port _a _b) (tcp-addresses listener #t))
       (serve-status! listener 401)
       (define outcome-box (box #f))
       (define message
         (with-handlers ([exn:fail? exn-message])
           (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box)
           #f))
       (check-equal? (unbox outcome-box) 'infrastructure-failure)
       (check-true (string-contains? message "http-status-rejected"))
       (check-false (string-contains? message "no"))
       (define row (car (hash-ref (campaign-state d) 'attempts '())))
       (check-equal? (hash-ref row 'failure-stage #f) "http-status-rejected")))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files d))))
