;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         racket/file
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

(test-case "failure classification names explicit infrastructure errors"
  (check-equal? (failure-outcome "provider infrastructure failure: infrastructure-failure")
                'infrastructure-failure))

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
       (check-exn
        exn:fail?
        (lambda ()
          (run-c1-pair d #:loopback-port port #:progress-interrupt? #t #:outcome-box outcome-box)))
       (check-equal? (unbox outcome-box) 'infrastructure-failure)
       (define attempts (hash-ref (campaign-state d) 'attempts '()))
       (check-equal? (length attempts) 1)
       (define row (car attempts))
       (check-false (hash-ref row 'actual #f))
       (check-true (hash-has-key? row 'end-ms))
       (check-equal? (hash-ref row 'identity-disposition #f) "infrastructure-failure")))
   (lambda ()
     (custodian-shutdown-all cust)
     (delete-directory/files d))))
