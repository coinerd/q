#lang racket

;; tests/test-error-classify-errno.rkt — v1.02 milestone W3 (#10153).
;;
;; Pins the structured errno refinement of the network domain in
;; util/error/error-classify.rkt:
;; - Category outputs are unchanged for every input today's code classifies
;;   (the domain symbol stays 'network; trigger conditions are untouched).
;; - ECONNREFUSED produces the exact same user message as the message-regex
;;   branch does today ("Could not connect to the API server.").
;; - The SSL/certificate message regex keeps priority over errno refinement.
;; - Other known errnos refine the generic fallback message on runtimes with
;;   exn-classify-errno (9.1+); unknown errnos keep the generic message.
;; - On runtimes without the API (8.10) the refinement is inert: every input
;;   behaves byte-identically to the pre-W3 behavior.

(require rackunit
         racket/base
         (only-in "../util/error/error-classify.rkt" classify-error))

;; Availability probe mirroring the implementation's dynamic resolution.
(define errno-api-available?
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (dynamic-require 'racket/base 'exn-classify-errno)
         (dynamic-require 'racket/base 'exn:fail:network:errno?)
         #t)))

(define (mk-errno-exn msg errno-sym)
  ((dynamic-require 'racket/base 'exn:fail:network:errno) msg (current-continuation-marks) errno-sym))

(define (mk-network-exn msg)
  (exn:fail:network msg (current-continuation-marks)))

(define (domain-of e)
  (and (classify-error e) (car (classify-error e))))
(define (message-of e)
  (and (classify-error e) (cadr (classify-error e))))

;; Constant from the pre-W3 behavior; the refused path must stay identical.
(define refused-message "Could not connect to the API server.")
(define generic-message "A network error occurred.")

(test-case "message-only exceptions keep byte-identical behavior on every runtime"
  (check-equal? (message-of (mk-network-exn "connect: connection refused")) refused-message)
  (check-equal? (message-of (mk-network-exn "ssl certificate verify failed"))
                "SSL/TLS certificate error when connecting to API.")
  (check-equal? (message-of (mk-network-exn "connection timed out")) generic-message)
  (check-equal? (message-of (mk-network-exn "some network hiccup")) generic-message)
  (check-equal? (domain-of (mk-network-exn "connect: connection refused")) 'network))

(when errno-api-available?
  (test-case "ECONNREFUSED keeps the exact pre-W3 user message"
    (check-equal? (message-of (mk-errno-exn "errno hit" (cons 111 'posix))) refused-message)
    (check-equal? (domain-of (mk-errno-exn "errno hit" (cons 111 'posix))) 'network))

  (test-case "SSL message regex keeps priority over errno refinement"
    (check-equal? (message-of (mk-errno-exn "ssl certificate problem" (cons 111 'posix)))
                  "SSL/TLS certificate error when connecting to API."))

  (test-case "known non-refused errnos refine the generic message (9.1+ only)"
    (check-equal? (message-of (mk-errno-exn "timeout" (cons 110 'posix)))
                  "The connection to the server timed out.")
    (check-equal? (message-of (mk-errno-exn "unreachable" (cons 113 'posix)))
                  "The server is currently unreachable.")
    (check-equal? (message-of (mk-errno-exn "reset" (cons 104 'posix)))
                  "The connection was reset by the server."))

  (test-case "gai and unknown errnos keep the generic message"
    ;; exn-classify-errno returns #f for gai codes; the generic network
    ;; message is the portable fallback.
    (check-equal? (message-of (mk-errno-exn "gai failure" (cons -2 'gai))) generic-message)
    (check-equal? (message-of (mk-errno-exn "weird" (cons 9999 'posix))) generic-message))

  (test-case "refined inputs keep the network domain and suggestions shape"
    (define c (classify-error (mk-errno-exn "timeout" (cons 110 'posix))))
    (check-equal? (car c) 'network)
    (check-equal? (length (caddr c)) 3)))
