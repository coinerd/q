#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; BOUNDARY: integration

;; tests/test-stream-error-wrapping.rkt -- A6-02 + A7-02: streaming error wrapping tests

(require racket/generator
         rackunit
         rackunit/text-ui
         "../llm/provider-errors.rkt"
         "../llm/http-helpers.rkt"
         "../agent/streaming-message.rkt"
         "../util/message/protocol-types.rkt"
         (only-in "../util/content/content-parts.rkt" text-part?)
         "../agent/state.rkt"
         "../util/event/event-bus.rkt"
         "../util/event/event-access.rkt"
         "../llm/provider.rkt"
         "../llm/model.rkt"
         (only-in "../llm/openai-compatible.rkt" openai-wrap-stream-error)
         (only-in "../agent/loop-stream.rkt" stream-from-provider)
         (only-in "../util/exn.rkt"
                  exn:fail:stream-error?
                  exn:fail:stream-error-partial-text
                  exn:fail:stream-error-partial-messages
                  exn:fail:stream-error-original-exn)
         (only-in "../llm/stream.rkt"
                  exn:fail:network:peer-closed
                  exn:fail:network:peer-closed?
                  exn:fail:network:peer-closed-phase
                  exn:fail:network:peer-closed-data-received?
                  exn:fail:network:peer-closed-content-chars
                  exn:fail:network:peer-closed-elapsed-ms
                  exn:fail:network:timeout:stream
                  exn:fail:network:timeout:stream?
                  exn:fail:network:timeout:stream-received-heartbeats?
                  exn:fail:network:timeout:stream-received-any-data?
                  exn:fail:network:timeout:stream-phase
                  exn:fail:network:timeout:stream-output-chars)
         (only-in "../runtime/auto-retry.rkt" retryable-error? stall-severity))

(define stream-error-suite
  (test-suite "streaming error wrapping"

    ;; ── Struct contract tests (A6-02) ──

    ;; Test 1: provider-error struct is exn:fail subtype
    (test-case "provider-error is exn:fail"
      (check-exn exn:fail? (lambda () (raise-provider-error "test" 'network))))

    ;; Test 2: provider-error category is 'network for streaming
    (test-case "provider-error has network category"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-equal? (provider-error-category e) 'network)
                                         (check-false (provider-error-status-code e)))])
        (raise-provider-error "network failure" 'network #f)))

    ;; Test 3: raise-provider-error defaults status-code to #f
    (test-case "raise-provider-error without status-code defaults to #f"
      (with-handlers ([provider-error? (lambda (e) (check-false (provider-error-status-code e)))])
        (raise-provider-error "no status" 'timeout)))

    ;; Test 4: provider-error roundtrip preserves message
    (test-case "provider-error preserves original message"
      (with-handlers ([provider-error?
                       (lambda (e) (check-true (string-contains? (exn-message e) "test message")))])
        (raise-provider-error "test message for roundtrip" 'network)))

    ;; Test 5: provider-error is transparent
    (test-case "provider-error is transparent struct"
      (with-handlers ([provider-error? (lambda (e) (check-true (vector? (struct->vector e))))])
        (raise-provider-error "transparency test" 'auth 401)))

    ;; ── Wrapping pattern tests (A7-02) ──

    ;; Test 6: Wrapping pattern converts raw exn:fail to provider-error
    (test-case "wrapping pattern: raw exn:fail becomes provider-error"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-true (string-contains? (exn-message e) "raw error"))
                                         (check-equal? (provider-error-category e) 'network))])
        (with-handlers ([exn:fail? (lambda (e)
                                     (if (provider-error? e)
                                         (raise e)
                                         (raise (provider-error (format "Wrapped: ~a" (exn-message e))
                                                                (current-continuation-marks)
                                                                (hash)
                                                                'network
                                                                #f))))])
          (raise (exn:fail "raw error" (current-continuation-marks))))))

    ;; Test 7: Wrapping pattern passes through existing provider-error
    (test-case "wrapping pattern: provider-error passes through without re-wrapping"
      (with-handlers ([provider-error? (lambda (e)
                                         ;; Must see ORIGINAL provider-error, not re-wrapped
                                         (check-equal? (provider-error-category e) 'timeout)
                                         (check-equal? (provider-error-status-code e) 408))])
        (with-handlers ([exn:fail? (lambda (e)
                                     (if (provider-error? e)
                                         (raise e)
                                         (raise (provider-error (format "Wrapped: ~a" (exn-message e))
                                                                (current-continuation-marks)
                                                                (hash)
                                                                'network
                                                                #f))))])
          (raise (provider-error "timeout error" (current-continuation-marks) (hash) 'timeout 408)))))

    ;; Test 8: check-provider-status! wraps 4xx as provider-error
    (test-case "check-provider-status! wraps 4xx as provider-error"
      (with-handlers ([exn:fail? (lambda (e)
                                   (check-pred provider-error? e)
                                   (check-equal? (provider-error-status-code e) 400))])
        (check-provider-status! "Test" #"HTTP/1.1 400 Bad Request" #"{}")))

    ;; Test 9: check-provider-status! passes 2xx through
    (test-case "check-provider-status! passes 200 through"
      (check-equal? (check-provider-status! "Test" #"HTTP/1.1 200 OK" #"{}") (void)))
    ;; ── openai-compatible stream-phase wrapping (v0.99.76 fix) ──

    ;; Test: openai-wrap-stream-error converts a raw stream/network exn:fail into
    ;; a provider-error with category 'network so the auto-retry layer treats the
    ;; SSL/connection reset (e.g. "error reading from stream port ... errno=104")
    ;; as retryable instead of leaking it to the prompt.
    (test-case "openai-wrap-stream-error wraps raw exn:fail as network provider-error"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-equal? (provider-error-category e) 'network)
                                         (check-false (provider-error-status-code e))
                                         (check-true (string-contains? (exn-message e)
                                                                       "Stream read error")))])
        (openai-wrap-stream-error
         (exn:fail "error reading from stream port\n system error: connection reset; errno=104"
                   (current-continuation-marks)))))

    ;; Test: openai-wrap-stream-error passes through existing provider-error unchanged
    (test-case "openai-wrap-stream-error passes through provider-error unchanged"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-equal? (provider-error-category e) 'timeout)
                                         (check-equal? (provider-error-status-code e) 408))])
        (openai-wrap-stream-error
         (provider-error "timeout during stream" (current-continuation-marks) (hash) 'timeout 408))))

    ;; ── openai-compatible stream-phase wrapping (v0.99.76 fix) ──

    ;; Test: openai-wrap-stream-error converts a raw stream/network exn:fail into
    ;; a provider-error with category 'network so the auto-retry layer treats the
    ;; SSL/connection reset (e.g. "error reading from stream port ... errno=104")
    ;; as retryable instead of leaking it to the prompt.
    (test-case "openai-wrap-stream-error wraps raw exn:fail as network provider-error"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-equal? (provider-error-category e) 'network)
                                         (check-false (provider-error-status-code e))
                                         (check-true (string-contains? (exn-message e)
                                                                       "Stream read error")))])
        (openai-wrap-stream-error
         (exn:fail "error reading from stream port\n system error: connection reset; errno=104"
                   (current-continuation-marks)))))

    ;; Test: openai-wrap-stream-error passes through existing provider-error unchanged
    (test-case "openai-wrap-stream-error passes through provider-error unchanged"
      (with-handlers ([provider-error? (lambda (e)
                                         (check-equal? (provider-error-category e) 'timeout)
                                         (check-equal? (provider-error-status-code e) 408))])
        (openai-wrap-stream-error
         (provider-error "timeout during stream" (current-continuation-marks) (hash) 'timeout 408))))

    ;; ── Audit-Fixture #10065 (PROV-F02): structured peer-close identity ──

    ;; Test: a structured peer-close exception must survive the adapter
    ;; wrapper with its subtype and metadata intact. llm/stream.rkt defines
    ;; exn:fail:network:peer-closed as a SIBLING of
    ;; exn:fail:network:timeout:stream (both under exn:fail:network:timeout),
    ;; so the timeout:stream passthrough clause does not cover it — the
    ;; wrapper used to erase the identity into a plain network
    ;; provider-error, and downstream peer-closed-aware retry
    ;; classification (retryable-error?'s dedicated BUG-0019 clause) could
    ;; no longer match it.
    (test-case "openai-wrap-stream-error preserves peer-closed identity and metadata"
      (define caught
        (with-handlers ([exn:fail? (lambda (e) e)])
          (openai-wrap-stream-error (exn:fail:network:peer-closed "peer closed mid-stream"
                                                                  (current-continuation-marks)
                                                                  'content
                                                                  #t
                                                                  42
                                                                  1234))))
      (check-pred exn:fail:network:peer-closed?
                  caught
                  "peer-closed exception must not be re-wrapped into provider-error")
      (check-equal? (exn:fail:network:peer-closed-phase caught) 'content)
      (check-equal? (exn:fail:network:peer-closed-data-received? caught) #t)
      (check-equal? (exn:fail:network:peer-closed-content-chars caught) 42)
      (check-equal? (exn:fail:network:peer-closed-elapsed-ms caught) 1234)
      ;; Downstream retry classification by identity still matches.
      (check-true (retryable-error? caught) "peer-close is a transient transport fault"))

    ;; Test (control): the stream-timeout passthrough keeps working —
    ;; timeout:stream liveness metadata survives untouched.
    (test-case "openai-wrap-stream-error preserves timeout:stream liveness metadata (control)"
      (define caught
        (with-handlers ([exn:fail? (lambda (e) e)])
          (openai-wrap-stream-error (exn:fail:network:timeout:stream "stall mid-stream"
                                                                     (current-continuation-marks)
                                                                     #f
                                                                     #t
                                                                     'thinking
                                                                     999))))
      (check-pred exn:fail:network:timeout:stream? caught)
      (check-equal? (exn:fail:network:timeout:stream-received-heartbeats? caught) #f)
      (check-equal? (exn:fail:network:timeout:stream-received-any-data? caught) #t)
      (check-equal? (exn:fail:network:timeout:stream-phase caught) 'thinking)
      (check-equal? (exn:fail:network:timeout:stream-output-chars caught) 999)
      ;; Downstream circuit-breaker classification reads the preserved metadata
      ;; directly (retryable-error? for timeout:stream is message-fallback based).
      (check-eq? (stall-severity caught) 'partial-output))

    ;; ── v0.45.10 NF2: Partial message persistence tests ──

    ;; Test 10: stream-from-provider adds partial message to loop-state on error
    (test-case "NF1: partial message persisted to loop-state on stream error"
      ;; Create a provider that streams one chunk then raises
      (define error-prov
        (make-provider (lambda () "error-mock")
                       (lambda () (hash 'streaming #t 'token-counting #t))
                       (lambda (req) (hasheq))
                       (lambda (req)
                         (generator ()
                                    (yield (make-stream-chunk "Hello partial" #f #f #f))
                                    (raise (exn:fail "stream timeout"
                                                     (current-continuation-marks)))))))
      (define bus (make-event-bus))
      (define st (make-loop-state "test-session" "test-turn"))
      ;; Subscribe to events to avoid them piling up
      (define events-received (box '()))
      (subscribe! bus (lambda (evt) (set-box! events-received (cons evt (unbox events-received)))))
      ;; stream-from-provider should raise after adding partial message
      (check-exn exn:fail?
                 (lambda ()
                   (stream-from-provider error-prov
                                         (make-model-request '() #f (hasheq))
                                         bus
                                         "test-session"
                                         "test-turn"
                                         st
                                         #f ;; no hook dispatcher
                                         #f))) ;; no cancellation token
      ;; Verify partial message was added to loop-state
      (define msgs (loop-state-messages st))
      (check-equal? (length msgs) 1)
      (define partial-msg (car msgs))
      (check-equal? (message-role partial-msg) 'assistant)
      (check-equal? (message-kind partial-msg) 'message)
      (check-true (hash-ref (message-meta partial-msg) 'partial #f))
      ;; Verify content contains the partial text
      (define content (message-content partial-msg))
      (check-true (and (list? content) (= (length content) 1)))
      (check-equal? (text-part-text (car content)) "Hello partial"))

    ;; Test 11: no partial message when stream error with no text
    (test-case "NF1: no partial message when stream error with empty text"
      ;; Create a provider that raises before emitting any content
      (define error-prov-no-text
        (make-provider (lambda () "error-mock-empty")
                       (lambda () (hash 'streaming #t 'token-counting #t))
                       (lambda (req) (hasheq))
                       (lambda (req)
                         (generator ()
                                    (raise (exn:fail "stream error before content"
                                                     (current-continuation-marks)))))))
      (define bus2 (make-event-bus))
      (define st2 (make-loop-state "test-session2" "test-turn2"))
      (subscribe! bus2 (lambda (evt) (void)))
      (check-exn exn:fail?
                 (lambda ()
                   (stream-from-provider error-prov-no-text
                                         (make-model-request '() #f (hasheq))
                                         bus2
                                         "test-session2"
                                         "test-turn2"
                                         st2
                                         #f
                                         #f)))
      ;; Verify NO message was added to loop-state
      (check-equal? (loop-state-messages st2) '()))

    (test-case "NF1: stream-from-provider wraps error with exn:fail:stream-error"
      ;; When stream-from-provider catches a provider error after partial text,
      ;; it wraps the exception with recovery data instead of using a parameter.
      (define error-prov
        (make-provider (lambda () "wrap-mock")
                       (lambda () (hash 'streaming #t 'token-counting #t))
                       (lambda (req) (hasheq))
                       (lambda (req)
                         (generator ()
                                    (yield (make-stream-chunk "Partial text" #f #f #f))
                                    (raise (exn:fail "stream error" (current-continuation-marks)))))))
      (define bus (make-event-bus))
      (define st (make-loop-state "wrap-session" "wrap-turn"))
      (subscribe! bus (lambda (evt) (void)))
      (define caught
        (with-handlers ([exn:fail? (lambda (e) e)])
          (stream-from-provider error-prov
                                (make-model-request '() #f (hasheq))
                                bus
                                "wrap-session"
                                "wrap-turn"
                                st
                                #f
                                #f)))
      ;; Verify the exception is exn:fail:stream-error
      (check-pred exn:fail:stream-error? caught)
      ;; Verify it carries partial text
      (check-equal? (exn:fail:stream-error-partial-text caught) "Partial text")
      ;; Verify it carries partial messages from loop-state
      (define msgs (exn:fail:stream-error-partial-messages caught))
      (check-equal? (length msgs) 1)
      ;; Verify it wraps the original exception
      (check-pred exn:fail? (exn:fail:stream-error-original-exn caught)))

    (test-case "NF1: stream error without partial text carries #f"
      ;; When no text was received before the error, partial-text is #f
      (define error-prov
        (make-provider
         (lambda () "empty-mock")
         (lambda () (hash 'streaming #t 'token-counting #t))
         (lambda (req) (hasheq))
         (lambda (req)
           (generator () (raise (exn:fail "immediate error" (current-continuation-marks)))))))
      (define bus (make-event-bus))
      (define st (make-loop-state "empty-session" "empty-turn"))
      (subscribe! bus (lambda (evt) (void)))
      (define caught
        (with-handlers ([exn:fail? (lambda (e) e)])
          (stream-from-provider error-prov
                                (make-model-request '() #f (hasheq))
                                bus
                                "empty-session"
                                "empty-turn"
                                st
                                #f
                                #f)))
      (check-pred exn:fail:stream-error? caught)
      (check-false (exn:fail:stream-error-partial-text caught)))

    ;; ============================================================

    (test-case "v0.45.13 L3: thinking-only stream does NOT persist partial message"
      ;; When a stream has thinking content but no text content and errors,
      ;; the partial message is NOT persisted. This is by design: the error
      ;; handler checks streaming-message-text, not thinking.
      ;; This test documents the behavior for future reference.
      (define thinking-only-prov
        (make-provider
         (lambda () "thinking-only-mock")
         (lambda () (hash 'streaming #t 'token-counting #t))
         (lambda (req) (hasheq))
         (lambda (req)
           (generator ()
                      ;; Send a chunk with thinking but no text
                      (yield (make-stream-chunk #f #f #f #f #:delta-thinking "Deep thinking..."))
                      ;; Then error
                      (raise (exn:fail "stream timeout" (current-continuation-marks)))))))
      (define bus (make-event-bus))
      (define st (make-loop-state "test-session-t" "test-turn-t"))
      (define events-collected (box '()))
      (subscribe! bus (lambda (evt) (set-box! events-collected (cons evt (unbox events-collected)))))
      (check-exn exn:fail?
                 (lambda ()
                   (stream-from-provider thinking-only-prov
                                         (make-model-request '() #f (hasheq))
                                         bus
                                         "test-session-t"
                                         "test-turn-t"
                                         st
                                         #f
                                         #f)))
      ;; Verify thinking was actually processed: a stream-thinking event was emitted
      (define thinking-events
        (filter (lambda (e) (equal? (event-type-ref e) "model.stream.thinking"))
                (unbox events-collected)))
      (check-true (>= (length thinking-events) 1)
                  "thinking content was processed (stream-thinking event emitted)")
      ;; Verify NO message was persisted — thinking-only content is not saved
      ;; This is the current behavior. If changed, this test should be updated.
      (check-equal? (loop-state-messages st) '()))

    (test-case "v0.45.13 L3: text+thinking stream persists full message"
      ;; When a stream has BOTH text and thinking and errors,
      ;; the partial message IS persisted with the text content.
      (define both-prov
        (make-provider
         (lambda () "both-mock")
         (lambda () (hash 'streaming #t 'token-counting #t))
         (lambda (req) (hasheq))
         (lambda (req)
           (generator ()
                      ;; Send text+thinking chunk
                      (yield (make-stream-chunk "Hello" #f #f #f #:delta-thinking "Thinking..."))
                      ;; Then error
                      (raise (exn:fail "stream error" (current-continuation-marks)))))))
      (define bus2 (make-event-bus))
      (define st2 (make-loop-state "test-session-b" "test-turn-b"))
      (subscribe! bus2 (lambda (evt) (void)))
      (check-exn exn:fail?
                 (lambda ()
                   (stream-from-provider both-prov
                                         (make-model-request '() #f (hasheq))
                                         bus2
                                         "test-session-b"
                                         "test-turn-b"
                                         st2
                                         #f
                                         #f)))
      ;; Verify partial message WAS persisted — text is present
      (define msgs (loop-state-messages st2))
      (check-equal? (length msgs) 1)
      (define content (message-content (car msgs)))
      (check-true (and (list? content) (= (length content) 1)))
      (check-equal? (text-part-text (car content)) "Hello")
      ;; Verify thinking is NOT in the persisted partial message content
      ;; (only text parts are persisted, thinking is not saved as content)
      (check-true (andmap text-part? content)
                  "partial message contains only text parts, no thinking parts"))

    ;; ============================================================
    ;; v0.45.13 M1: Recovery data attached to exception
    ;; ============================================================

    (test-case "M1: stream-from-provider attaches partial messages to exception"
      ;; Verify that stream-from-provider wraps errors with exn:fail:stream-error
      ;; carrying partial messages from the loop-state.
      (define error-prov
        (make-provider (lambda () "integration-mock")
                       (lambda () (hash 'streaming #t 'token-counting #t))
                       (lambda (req) (hasheq))
                       (lambda (req)
                         (generator ()
                                    (yield (make-stream-chunk "Integration text" #f #f #f))
                                    (raise (exn:fail "integration stream error"
                                                     (current-continuation-marks)))))))
      (define bus (make-event-bus))
      (define st (make-loop-state "int-session" "int-turn"))
      (subscribe! bus (lambda (evt) (void)))
      (define caught
        (with-handlers ([exn:fail? (lambda (e) e)])
          (stream-from-provider error-prov
                                (make-model-request '() #f (hasheq))
                                bus
                                "int-session"
                                "int-turn"
                                st
                                #f
                                #f)))
      ;; Verify partial message was persisted to loop-state
      (define msgs (loop-state-messages st))
      (check-equal? (length msgs) 1 "partial message persisted to loop-state")
      ;; Verify the exception carries the same messages
      (check-pred exn:fail:stream-error? caught)
      (define recovered-msgs (exn:fail:stream-error-partial-messages caught))
      (check-equal? (length recovered-msgs) 1 "exception carries partial message"))))

(run-tests stream-error-suite 'verbose)
