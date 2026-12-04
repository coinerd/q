#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary integration

;; RKT-F2-R1 (#10123): real RPC secondary-session close must not tear down the
;; surviving default session's blackboard subscription. The sessions here are
;; created by the real run-rpc handlers and real fork construction; no test
;; fixture supplies ownership parameters to close-session!.

(require rackunit
         racket/file
         racket/port
         racket/string
         json
         (only-in "../main.rkt" [build-runtime-from-cli build-runtime-from-cli/raw])
         (only-in "../interfaces/cli.rkt" parse-cli-args)
         (only-in "../wiring/run-json-rpc.rkt" run-rpc)
         (only-in "../runtime/session/session-config.rkt" session-config->hash)
         (only-in "../agent/blackboard.rkt"
                  current-blackboard
                  read-blackboard
                  blackboard-state-wave-status)
         (only-in "../agent/blackboard-subscriber.rkt"
                  stop-blackboard-subscriber!
                  stop-blackboard-session-subscription!
                  blackboard-subscription-entries
                  blackboard-subscription-owners)
         (only-in "../util/event/event-bus.rkt" publish!)
         (only-in "../util/event/event.rkt" make-event)
         (only-in "helpers/test-sandbox.rkt"
                  with-test-sandbox
                  test-sandbox-project-dir
                  test-sandbox-session-dir))

(define (owned-registration-count)
  (length (or (blackboard-subscription-entries) '())))

(define (rpc-request id method params)
  (jsexpr->string (hasheq 'jsonrpc "2.0" 'id id 'method (symbol->string method) 'params params)))

(define (rpc-response-value out id)
  (let loop ()
    (define line (read-line out))
    (when (eof-object? line)
      (error 'rpc-response-value "RPC stream closed before response ~a" id))
    (define parsed
      (with-handlers ([exn:fail:read? (lambda (_) #f)])
        (read-json (open-input-string (or line "")))))
    (if (and (hash? parsed) (equal? (hash-ref parsed 'id #f) id) (not (hash-has-key? parsed 'method)))
        (hash-ref parsed 'result #f)
        (loop))))

(define (call-rpc req-in res-out next-id method params)
  (define id (format "r~a" next-id))
  (displayln (rpc-request id method params) req-in)
  (flush-output req-in)
  (rpc-response-value res-out id))

(define (emit-wave! bus label)
  (void (publish! bus
                  (make-event 'gsd.wave.started
                              (current-inexact-milliseconds)
                              "rpc-blackboard-ownership"
                              #f
                              (hasheq 'wave label)))))

(define (wave-visible? bb label)
  (define state (read-blackboard bb))
  (and state (hash-has-key? (blackboard-state-wave-status state) label)))

(define (run-rpc-fixture action)
  (with-test-sandbox
   (lambda (sb)
     (define cfg
       (parse-cli-args (vector "--project-dir"
                               (path->string (test-sandbox-project-dir sb))
                               "--session-dir"
                               (path->string (test-sandbox-session-dir sb)))))
     ;; run-rpc mutates its runtime config with the UI channel; the canonical
     ;; builder returns a session-config, so present the same keys as a fresh
     ;; mutable hash. No ownership state is supplied here.
     (define rt (make-hash (hash->list (session-config->hash (build-runtime-from-cli/raw cfg)))))
     (define bus (dict-ref rt 'event-bus))
     (define-values (req-in req-out) (make-pipe))
     (define-values (res-in res-out) (make-pipe))
     (define worker
       (thread (lambda ()
                 (parameterize ([current-input-port req-in]
                                [current-output-port res-out])
                   (run-rpc cfg rt)))))
     (dynamic-wind void
                   (lambda () (action rt bus res-in req-out))
                   (lambda ()
                     (close-output-port req-out)
                     (thread-wait worker)
                     (close-input-port res-in)
                     (close-output-port res-out)
                     ;; Test isolation uses only owner-scoped teardown.
                     (for ([owner (in-list (blackboard-subscription-owners))])
                       (stop-blackboard-session-subscription! owner))
                     (stop-blackboard-subscriber!))))
   #:isolate-home? #t))

(test-case "RPC session.open secondary close preserves the default runtime blackboard"
  (run-rpc-fixture
   (lambda (rt bus res-in req-out)
     (define bb (current-blackboard))
     (check-true (and bb #t) "real CLI wiring must install a runtime blackboard")
     (define opened (call-rpc req-out res-in 1 'session.open (hasheq)))
     (define secondary-id (hash-ref opened 'sessionId #f))
     (check-true (string? secondary-id) "real RPC session.open must return a session id")
     (check-equal? (owned-registration-count)
                   2
                   "default and secondary sessions must own distinct registrations")
     (emit-wave! bus "rpc-before-close")
     (check-true (wave-visible? bb "rpc-before-close"))
     (define closed (call-rpc req-out res-in 2 'session.close (hasheq 'sessionId secondary-id)))
     (check-equal? (hash-ref closed 'status #f) "closed")
     (check-equal? (owned-registration-count)
                   1
                   "only the closed secondary registration may be detached")
     (emit-wave! bus "rpc-after-close")
     (check-true (wave-visible? bb "rpc-after-close")
                 "surviving default session must keep receiving fresh events"))))

(test-case "RPC fork close preserves the default runtime blackboard"
  (run-rpc-fixture (lambda (rt bus res-in req-out)
                     (define bb (current-blackboard))
                     (check-true (and bb #t))
                     (define forked (call-rpc req-out res-in 1 'fork (hasheq)))
                     (define fork-id (hash-ref forked 'newSessionId #f))
                     (check-true (string? fork-id) "real RPC fork must return a new session id")
                     (check-equal? (owned-registration-count)
                                   2
                                   "actual fork construction must own a distinct registration")
                     (emit-wave! bus "fork-before-close")
                     (check-true (wave-visible? bb "fork-before-close"))
                     (define closed
                       (call-rpc req-out res-in 2 'session.close (hasheq 'sessionId fork-id)))
                     (check-equal? (hash-ref closed 'status #f) "closed")
                     (check-equal? (owned-registration-count) 1)
                     (emit-wave! bus "fork-after-close")
                     (check-true (wave-visible? bb "fork-after-close")
                                 "default blackboard must survive close of a real fork"))))
