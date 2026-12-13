#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; BOUNDARY: integration

(require rackunit
         racket/string
         racket/generator
         json
         "../llm/stream.rkt"
         "../llm/openai-compatible.rkt"
         "../llm/model.rkt"
         "../agent/loop-stream.rkt")

;; v0.99.84: read-sse-chunks was removed from llm/stream.rkt.
;; Tests exercise the same code path through stream-sse-events + normalize-openai-chunk.
(define (read-sse-chunks port
                         #:initial-timeout [initial-secs 120]
                         #:stream-timeout [stream-secs 60]
                         #:thinking-timeout [thinking-secs stream-secs]
                         #:max-total-timeout [max-total-secs 600])
  (stream-sse-events port
                     (lambda (parsed) (list (normalize-openai-chunk parsed)))
                     #:initial-timeout initial-secs
                     #:stream-timeout stream-secs
                     #:thinking-timeout thinking-secs
                     #:max-total-timeout max-total-secs))

;; ============================================================
;; parse-sse-line tests
;; ============================================================

(check-equal? (parse-sse-line "") #f)
(check-equal? (parse-sse-line "  ") #f)
(check-equal? (parse-sse-line ": comment") #f)
(check-equal? (parse-sse-line "data: [DONE]") 'done)
(check-false (parse-sse-line "not a data line"))
(check-equal?
 (hash-ref
  (parse-sse-line "data: {\"id\":\"chatcmpl-1\",\"choices\":[{\"delta\":{\"content\":\"Hi\"}}]}")
  'id)
 "chatcmpl-1")

;; ============================================================
;; normalize-openai-chunk tests
;; ============================================================

(test-case "wire model is evidence even on an otherwise identical usage-only frame"
  (define frame (hasheq 'usage (hasheq 'prompt_tokens 9 'completion_tokens 2)))
  (define (reported m)
    (normalize-openai-chunk (hash-set frame 'model m)))
  (check-not-equal? (reported "glm-5.3-flash") (reported "another-model"))
  (check-not-equal? (reported "glm-5.3-flash") (normalize-openai-chunk frame)))

(test-case "reported vs requested model, with and without native response correlation"
  (define model "glm-5.3-flash")
  (define (proof raw)
    (stream-chunk-provenance (normalize-openai-chunk raw #:requested-model model)))
  (for ([value (list #f 'null 0 "" "  " model "GLM-5.3-FLASH" "other")]
        [status '("unavailable" "unavailable"
                                "unavailable"
                                "unavailable"
                                "unavailable"
                                "match"
                                "mismatch"
                                "mismatch")])
    (define p
      (proof (if value
                 (hasheq 'model value)
                 (hasheq))))
    (check-equal? (hash-ref p 'identity-disposition) status)
    (check-equal? (hash-ref p 'requested-model) model)
    (check-equal? (hash-ref p 'native-model) (and (not (equal? status "unavailable")) value)))
  (define p (proof (hasheq 'id "resp" 'request_id "request" 'model model)))
  (check-equal? (hash-ref p 'native-response-id) "resp")
  (check-equal? (hash-ref p 'native-request-id) "request")
  (check-equal? (hash-ref p 'adapter) "openai-compatible")
  (check-false (stream-chunk-provenance (stream-chunk #f #f #f #f #f #f))))

(test-case "strict SSE must not silently accept EOF or discard malformed data"
  (define invalid #"data: {\"model\":\"\377\"}\n\ndata: [DONE]\n\n")
  (check-exn #rx"malformed" (stream-sse-events (open-input-bytes invalid) list #:strict? #t))
  (check-equal? ((stream-sse-events (open-input-bytes invalid) list)) (hasheq 'model "ÿ"))
  (for ([wire '("" "data: bad\n\ndata: [DONE]\n\n"
                   "data: {\"model\":\"other\",\"mo\\u0064el\":\"expected\"}\n\n"
                   "data: {\"usage\":{\"completion_tokens\":98,\"completion_tokens\":2}}\n\n")])
    (define next (stream-sse-events (open-input-string wire) list #:strict? #t))
    (check-exn #rx"incomplete|malformed" next)))

(define chunk1
  (normalize-openai-chunk (hash 'id
                                "chatcmpl-1"
                                'choices
                                (list (hash 'delta (hash 'content "Hello") 'finish_reason 'null))
                                'usage
                                (hash))))
(check-pred stream-chunk? chunk1)
(check-equal? (stream-chunk-delta-text chunk1) "Hello")
(check-false (stream-chunk-delta-tool-call chunk1))

;; v0.28.19: reasoning_content → delta-thinking (singular)
(define reasoning-chunk
  (normalize-openai-chunk
   (hash
    'id
    "chatcmpl-r1"
    'choices
    (list (hash 'delta (hash 'reasoning_content "Let me think about this...") 'finish_reason 'null))
    'usage
    (hash))))
(check-pred stream-chunk? reasoning-chunk)
(check-false (stream-chunk-delta-text reasoning-chunk)) ;; no content during reasoning
(check-equal? (stream-chunk-delta-thinking reasoning-chunk) "Let me think about this...")

;; v0.28.19: reasoning_content → delta-thinking (batch)
(define reasoning-batch
  (normalize-openai-chunks
   (list (hash 'id
               "c1"
               'choices
               (list (hash 'delta (hash 'reasoning_content "Step 1") 'finish_reason 'null)))
         (hash 'id
               "c2"
               'choices
               (list (hash 'delta (hash 'content "The answer is 42") 'finish_reason 'null))))))
(check-equal? (length reasoning-batch) 2)
(check-equal? (stream-chunk-delta-thinking (car reasoning-batch)) "Step 1")
(check-false (stream-chunk-delta-text (car reasoning-batch)))
(check-equal? (stream-chunk-delta-text (cadr reasoning-batch)) "The answer is 42")
(check-false (stream-chunk-delta-thinking (cadr reasoning-batch)))

;; v0.28.20 T11: Co-located content + reasoning_content in single chunk (DeepSeek-R1 edge case)
(define co-located-chunk
  (normalize-openai-chunks
   (list (hash 'id
               "chatcmpl-coloc"
               'object
               "chat.completion.chunk"
               'choices
               (list (hash 'delta
                           (hash 'reasoning_content "thinking..." 'content "hello")
                           'finish_reason
                           'null))))))
(check-equal? (length co-located-chunk) 1)
(define coloc (car co-located-chunk))
(check-equal? (stream-chunk-delta-thinking coloc) "thinking...")
(check-equal? (stream-chunk-delta-text coloc) "hello")

(define chunk2
  (normalize-openai-chunk
   (hash
    'id
    "chatcmpl-2"
    'choices
    (list (hash 'delta
                (hash 'tool_calls
                      (list (hash 'index 0 'id "call_1" 'function (hash 'name "bash" 'arguments ""))))
                'finish_reason
                'null)))))
(check-pred stream-chunk? chunk2)
(check-false (stream-chunk-delta-text chunk2))
(check-true (hash? (stream-chunk-delta-tool-call chunk2)))

(define chunk3
  (normalize-openai-chunk (hash 'id
                                "chatcmpl-3"
                                'choices
                                (list (hash 'delta (hash) 'finish_reason "stop"))
                                'usage
                                (hash 'prompt_tokens 10 'completion_tokens 5 'total_tokens 15))))
(check-false (stream-chunk-delta-text chunk3))
(check-pred stream-chunk-done? chunk3)

;; ============================================================
;; read-sse-chunks generator tests
;; ============================================================

;; Basic: two content chunks then [DONE]
(define sse-input
  (string-append "data: {\"id\":\"c1\",\"choices\":[{\"delta\":{\"content\":\"He\"}}]}\n\n"
                 "data: {\"id\":\"c2\",\"choices\":[{\"delta\":{\"content\":\"llo\"}}]}\n\n"
                 "data: [DONE]\n\n"))
(define port (open-input-string sse-input))
(define gen (read-sse-chunks port))
(define c1 (gen))
(check-pred stream-chunk? c1)
(check-equal? (stream-chunk-delta-text c1) "He")
(define c2 (gen))
(check-pred stream-chunk? c2)
(check-equal? (stream-chunk-delta-text c2) "llo")
(define c3 (gen))
(check-false c3) ; #f = stream done

;; Mixed lines (comments, blanks)
(define sse-input2
  ": comment\n\ndata: {\"id\":\"c1\",\"choices\":[{\"delta\":{\"content\":\"A\"}}]}\n\n: another comment\n\ndata: [DONE]\n\n")
(define port2 (open-input-string sse-input2))
(define gen2 (read-sse-chunks port2))
(check-equal? (stream-chunk-delta-text (gen2)) "A")
(check-false (gen2))

;; Malformed line followed by valid data, then EOF
(define sse-input3
  "data: bad json\n\ndata: {\"id\":\"c1\",\"choices\":[{\"delta\":{\"content\":\"B\"}}]}\n\n")
(define port3 (open-input-string sse-input3))
(define gen3 (read-sse-chunks port3))
(check-equal? (stream-chunk-delta-text (gen3)) "B")
(check-false (gen3)) ; EOF → #f

;; ============================================================
;; accumulate-tool-call-deltas edge case tests
;; ============================================================

;; Helper: build a stream-chunk with a tool-call delta
(define (make-tc-chunk index id name arguments)
  (make-stream-chunk #f ; no delta-text
                     (hash 'index index 'id id 'function (hash 'name name 'arguments arguments))
                     #f ; no usage
                     #f)) ; not done

;; accumulate handles empty chunk list
(check-equal? (accumulate-tool-call-deltas '()) '())

;; accumulate handles single chunk
(let ([result (accumulate-tool-call-deltas (list (make-tc-chunk 0 "call_1" "bash" "ls")))])
  (check-equal? (length result) 1)
  (check-equal? (hash-ref (car result) 'id) "call_1")
  (check-equal? (hash-ref (car result) 'name) "bash")
  (check-equal? (hash-ref (car result) 'arguments) "ls"))

;; accumulate handles chunks with same index (overwrite)
;; Second chunk with same index provides new id/name — should overwrite
(let* ([ch1 (make-stream-chunk
             #f
             (hash 'index 0 'id "call_old" 'function (hash 'name "old_fn" 'arguments "arg1"))
             #f
             #f)]
       [ch2 (make-stream-chunk
             #f
             (hash 'index 0 'id "call_new" 'function (hash 'name "new_fn" 'arguments "arg2"))
             #f
             #f)]
       [result (accumulate-tool-call-deltas (list ch1 ch2))])
  (check-equal? (length result) 1)
  (check-equal? (hash-ref (car result) 'id) "call_new")
  (check-equal? (hash-ref (car result) 'name) "new_fn")
  ;; arguments are appended, not overwritten
  (check-equal? (hash-ref (car result) 'arguments) "arg1arg2"))

;; accumulate handles missing index field (default to 0)
(let* ([ch (make-stream-chunk #f
                              (hash 'id "call_no_idx" 'function (hash 'name "fn" 'arguments "x"))
                              #f
                              #f)]
       [result (accumulate-tool-call-deltas (list ch))])
  (check-equal? (length result) 1)
  (check-equal? (hash-ref (car result) 'id) "call_no_idx")
  (check-equal? (hash-ref (car result) 'name) "fn")
  (check-equal? (hash-ref (car result) 'arguments) "x"))

;; accumulate handles partial function name across chunks
;; First chunk carries id+name, subsequent chunks carry only argument fragments
(let* ([ch1 (make-stream-chunk
             #f
             (hash 'index 0 'id "call_partial" 'function (hash 'name "read_file" 'arguments "{\"pat"))
             #f
             #f)]
       [ch2 (make-stream-chunk #f (hash 'index 0 'function (hash 'arguments "h\": \"")) #f #f)]
       [ch3 (make-stream-chunk #f (hash 'index 0 'function (hash 'arguments "/tmp/x\"}")) #f #f)]
       [result (accumulate-tool-call-deltas (list ch1 ch2 ch3))])
  (check-equal? (length result) 1)
  (check-equal? (hash-ref (car result) 'id) "call_partial")
  (check-equal? (hash-ref (car result) 'name) "read_file")
  (check-equal? (hash-ref (car result) 'arguments) "{\"path\": \"/tmp/x\"}"))

;; accumulate handles interleaved tool calls (index 0 and 1)
(let* ([ch-a1 (make-stream-chunk
               #f
               (hash 'index 0 'id "call_a" 'function (hash 'name "bash" 'arguments "ls "))
               #f
               #f)]
       [ch-b1 (make-stream-chunk
               #f
               (hash 'index 1 'id "call_b" 'function (hash 'name "read" 'arguments "/et"))
               #f
               #f)]
       [ch-a2 (make-stream-chunk #f (hash 'index 0 'function (hash 'arguments "-la")) #f #f)]
       [ch-b2 (make-stream-chunk #f (hash 'index 1 'function (hash 'arguments "c/pa")) #f #f)]
       [ch-a3 (make-stream-chunk #f (hash 'index 0 'function (hash 'arguments "")) #f #f)]
       [ch-b3 (make-stream-chunk #f (hash 'index 1 'function (hash 'arguments "sswd")) #f #f)]
       [result (accumulate-tool-call-deltas (list ch-a1 ch-b1 ch-a2 ch-b2 ch-a3 ch-b3))])
  (check-equal? (length result) 2)
  ;; index 0 = bash
  (check-equal? (hash-ref (car result) 'id) "call_a")
  (check-equal? (hash-ref (car result) 'name) "bash")
  (check-equal? (hash-ref (car result) 'arguments) "ls -la")
  ;; index 1 = read
  (check-equal? (hash-ref (cadr result) 'id) "call_b")
  (check-equal? (hash-ref (cadr result) 'name) "read")
  (check-equal? (hash-ref (cadr result) 'arguments) "/etc/passwd"))

;; ============================================================
;; read-line/timeout tests
;; ============================================================

(test-case "read-line/timeout returns string from ready port"
  (define p (open-input-string "hello\nworld\n"))
  (check-equal? (read-line/timeout p #:timeout 1) "hello")
  (check-equal? (read-line/timeout p #:timeout 1) "world")
  (check-equal? (read-line/timeout p #:timeout 1) eof))

(test-case "read-line/timeout closes the input port on timeout"
  ;; A pipe with an open writer but no data blocks forever on read.
  (define-values (in out) (make-pipe))
  (define result (read-line/timeout in #:timeout 0.001))
  (check-false result)
  (check-true (port-closed? in))
  (check-exn exn:fail? (lambda () (read-line in)))
  (close-output-port out))

(test-case "read-response-body/timeout reads full body"
  (define data (make-bytes 100 65)) ; 100 bytes of 'A'
  (define p (open-input-bytes data))
  (define result (read-response-body/timeout p #:timeout 1))
  (check-equal? (bytes-length result) 100))

(test-case "read-response-body/timeout raises on timeout"
  ;; Create a port that never produces data
  (define p (open-input-string ""))
  ;; A pipe with no writer will block forever on read
  (define-values (in out) (make-pipe))
  ;; Don't write anything — read will timeout
  (check-exn exn:fail:network:timeout? (lambda () (read-response-body/timeout in #:timeout 0.001))))

(test-case "read-sse-chunks respects timeout"
  (define-values (in out) (make-pipe))
  ;; Write one chunk but then stop — the second read should timeout
  (write-bytes #"data: {\"id\":\"c1\",\"choices\":[{\"delta\":{\"content\":\"Hi\"}}]}\n\n" out)
  (define gen (read-sse-chunks in #:initial-timeout 0.001 #:stream-timeout 0.001))
  (define c1 (gen))
  (check-pred stream-chunk? c1)
  (check-equal? (stream-chunk-delta-text c1) "Hi")
  ;; Next read will timeout — should raise exn:fail:network:timeout
  (check-exn exn:fail:network:timeout? (lambda () (gen))))

(test-case "exn:fail:network:timeout is an exn:fail"
  (check-true (exn:fail? (exn:fail:network:timeout "test" (current-continuation-marks)))))

(test-case "http-read-timeout-default is a positive number"
  (check-true (and (number? http-read-timeout-default) (> http-read-timeout-default 0))))

(test-case "call-with-request-timeout cleans up before killing its worker (#454)"
  (define worker (box #f))
  (define worker-ready (make-semaphore 0))
  (define cleanup-saw-running-worker? (box #f))
  (check-exn exn:fail:network:timeout?
             (lambda ()
               (call-with-request-timeout
                (lambda ()
                  (set-box! worker (current-thread))
                  (semaphore-post worker-ready)
                  (sync never-evt))
                #:timeout 0.001
                #:cleanup (lambda ()
                            ;; Cleanup runs before kill-thread, so it can deterministically
                            ;; wait for the worker to publish its identity.
                            (check-not-false (sync/timeout 1 worker-ready))
                            (set-box! cleanup-saw-running-worker?
                                      (thread-running? (unbox worker)))))))
  (check-true (unbox cleanup-saw-running-worker?))
  (check-true (thread-dead? (unbox worker))))

(test-case "close-port-after-stream finalizes an abandoned generator"
  (define-values (wrapped-ref in)
    (let ()
      (define-values (in out) (make-pipe))
      (define source (generator () (yield 'chunk) (sync never-evt)))
      (define wrapped (close-port-after-stream source in))
      (check-equal? (wrapped) 'chunk)
      (check-false (port-closed? in) "yielding a chunk must not close the live response port")
      (close-output-port out)
      (values (make-weak-box wrapped) in)))
  (let loop ([attempt 0])
    (collect-garbage)
    (unless (or (port-closed? in) (= attempt 500))
      (sleep 0.01)
      (loop (add1 attempt))))
  ;; A will keeps its key available while the action runs; collect once more
  ;; after cleanup so the weak reference is cleared.
  (collect-garbage)
  (collect-garbage)
  (check-false (weak-box-value wrapped-ref) "the abandoned generator should be collectable")
  (check-true (port-closed? in) "collecting the abandoned generator must close its response port"))

(test-case "a failing custom stream finalizer does not disable later cleanup"
  (define faulty-cleanup-ran (make-semaphore 0))
  (define faulty-ref
    (let ()
      (define source (generator () (yield 'chunk) (sync never-evt)))
      (define wrapped
        (close-port-after-stream source
                                 (open-input-string "")
                                 #:cleanup (lambda ()
                                             (semaphore-post faulty-cleanup-ran)
                                             (error 'test-finalizer "expected cleanup failure"))))
      (check-equal? (wrapped) 'chunk)
      (make-weak-box wrapped)))
  (define faulty-ran?
    (let loop ([attempt 0])
      (collect-garbage)
      (or (sync/timeout 0.02 faulty-cleanup-ran) (and (< attempt 250) (loop (add1 attempt))))))
  (check-not-false faulty-ran? "the custom cleanup action should execute")
  (collect-garbage)
  (check-false (weak-box-value faulty-ref))

  ;; Register a second abandonment after the first action raised. Its ordinary
  ;; port cleanup proves the shared executor remained alive.
  (define-values (survivor-ref survivor-in)
    (let ()
      (define-values (in out) (make-pipe))
      (define source (generator () (yield 'chunk) (sync never-evt)))
      (define wrapped (close-port-after-stream source in))
      (check-equal? (wrapped) 'chunk)
      (close-output-port out)
      (values (make-weak-box wrapped) in)))
  (let loop ([attempt 0])
    (collect-garbage)
    (unless (or (port-closed? survivor-in) (= attempt 250))
      (sleep 0.02)
      (loop (add1 attempt))))
  (collect-garbage)
  (check-false (weak-box-value survivor-ref))
  (check-true (port-closed? survivor-in)
              "later finalizers must run after an earlier cleanup exception"))

(displayln "All stream incremental tests passed")

;; ============================================================
;; v0.11.2: Progressive SSE timeout tests
;; ============================================================

(test-case "v0.11.2: http-stream-timeout-default is less than http-read-timeout-default"
  (check-true (and (number? http-stream-timeout-default) (> http-stream-timeout-default 0))
              "stream timeout is a positive number")
  (check-true (> http-stream-timeout-default 0))
  (check-true (< http-stream-timeout-default http-read-timeout-default))
  ;; Specific values: initial=120s, stream=60s
  (check-equal? http-read-timeout-default 120)
  (check-equal? http-stream-timeout-default 60))

(test-case "v0.11.2: read-sse-chunks accepts #:initial-timeout and #:stream-timeout"
  ;; Create a pipe with data available immediately
  (define-values (in out) (make-pipe))
  (write-string
   "data: {\"id\":\"test\",\"choices\":[{\"delta\":{\"content\":\"Hi\"}}]}\n\ndata: [DONE]\n"
   out)
  (close-output-port out)
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 1))
  (define chunk (gen))
  (check-pred stream-chunk? chunk)
  (check-equal? (stream-chunk-delta-text chunk) "Hi")
  ;; Next call should return #f (done)
  (check-equal? (gen) #f))

(test-case "v0.11.2: progressive timeout - first read uses initial-timeout"
  ;; Test that initial timeout is used for first read
  ;; Use a fast initial timeout to prove it's respected
  (define-values (in out) (make-pipe))
  (define gen (read-sse-chunks in #:initial-timeout 0.05 #:stream-timeout 10))
  ;; Don't write anything — should timeout quickly (0.05s initial)
  (check-exn exn:fail:network:timeout? (lambda () (gen))))

(test-case "v0.11.2: progressive timeout - after first chunk uses stream-timeout"
  ;; After receiving first chunk, subsequent reads use shorter timeout
  (define-values (in out) (make-pipe))
  ;; Write first chunk immediately
  (write-string "data: {\"id\":\"test\",\"choices\":[{\"delta\":{\"content\":\"X\"}}]}\n" out)
  ;; Flush but don't close — next read will timeout with stream-timeout
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 0.05))
  (define chunk (gen))
  (check-pred stream-chunk? chunk)
  ;; Now no more data — should timeout quickly (0.05s stream)
  (check-exn exn:fail:network:timeout? (lambda () (gen)))
  (close-output-port out))

;; ============================================================
;; v0.45.9 AF4: empty-response detection tests
;; ============================================================

(test-case "AF4: accumulate-stream-chunks returns empty text for thinking-only chunks"
  (define thinking-chunk
    (make-stream-chunk #f #f #f #f #:delta-thinking "Let me think..." #:finish-reason 'stop))
  (define acc (accumulate-stream-chunks (list thinking-chunk)))
  (check-equal? (hash-ref acc 'text) "")
  (check-equal? (hash-ref acc 'tool-calls) '())
  (check-not-false (hash-ref acc 'thinking)))

(test-case "AF4: accumulate-stream-chunks returns text for mixed chunks"
  (define text-chunk (make-stream-chunk "Hello" #f #f #f #:finish-reason 'stop))
  (define acc (accumulate-stream-chunks (list text-chunk)))
  (check-equal? (hash-ref acc 'text) "Hello")
  (check-equal? (hash-ref acc 'tool-calls) '()))

;; ============================================================
;; v0.45.10 NF3/NF4/NF5: runtime.warning event tests
;; ============================================================

(require "../llm/provider.rkt"
         "../util/event/event.rkt"
         "../util/event/event-bus.rkt"
         "../agent/state.rkt")

(test-case "NF3: runtime.warning emitted for thinking-only response"
  (define bus (make-event-bus))
  (define warning-events (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-ev evt) "runtime.warning")
                  (set-box! warning-events (cons evt (unbox warning-events))))))
  (define st (make-loop-state "test-session" "test-turn"))
  ;; Create stream-data with thinking-only chunks (no text)
  (define thinking-chunk
    (make-stream-chunk #f
                       #f
                       #f
                       #f
                       #:delta-thinking "Let me think deeply about this..."
                       #:finish-reason 'stop))
  (define stream-data
    (hasheq 'text
            ""
            'tool-calls
            '()
            'thinking
            "Let me think deeply about this..."
            'all-chunks
            (list thinking-chunk)
            'cancelled?
            #f
            'stream-blocked?
            #f))
  (define prov
    (make-provider (lambda () "test-provider")
                   (lambda () (hash 'streaming #t 'token-counting #t))
                   (lambda (req) (hasheq))
                   (lambda (req) '())))
  ;; Call build-stream-result — should emit runtime.warning
  (define result
    (build-stream-result stream-data
                         '() ;; raw-messages
                         bus
                         "test-session"
                         "test-turn"
                         st
                         #f ;; tools
                         prov
                         #f)) ;; hook-dispatcher
  ;; Verify warning event was emitted
  (define warnings (unbox warning-events))
  (check-equal? (length warnings) 1)
  (define payload (event-payload (car warnings)))
  (check-equal? (hash-ref payload 'warning) "empty-assistant-response")
  (check-equal? (hash-ref payload 'turnId) "test-turn")
  (check-true (> (hash-ref payload 'thinkingLength) 0)))

(test-case "NF3: no warning when tool calls present with empty text"
  (define bus (make-event-bus))
  (define warning-events (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-ev evt) "runtime.warning")
                  (set-box! warning-events (cons evt (unbox warning-events))))))
  (define st (make-loop-state "test-session" "test-turn"))
  ;; Provide a chunk with a tool call — accumulate-stream-chunks should extract it
  (define tc-chunk
    (make-stream-chunk #f
                       (hasheq 'index 0 'id "tc-1" 'name "read" 'arguments "{}")
                       #f
                       #f
                       #:finish-reason 'tool-calls))
  (define stream-data
    (hasheq 'text
            ""
            'tool-calls
            '()
            'thinking
            ""
            'all-chunks
            (list tc-chunk)
            'cancelled?
            #f
            'stream-blocked?
            #f))
  (define prov
    (make-provider (lambda () "test-provider")
                   (lambda () (hash 'streaming #t 'token-counting #t))
                   (lambda (req) (hasheq))
                   (lambda (req) '())))
  (build-stream-result stream-data '() bus "test-session" "test-turn" st #f prov #f)
  (check-equal? (length (unbox warning-events)) 0))

(test-case "NF4: warning fires for whitespace-only response"
  (define bus (make-event-bus))
  (define warning-events (box '()))
  (subscribe! bus
              (lambda (evt)
                (when (equal? (event-ev evt) "runtime.warning")
                  (set-box! warning-events (cons evt (unbox warning-events))))))
  (define st (make-loop-state "test-session" "test-turn"))
  (define ws-chunk (make-stream-chunk "   \n  " #f #f #f #:finish-reason 'stop))
  (define stream-data
    (hasheq 'text
            "   \n  "
            'tool-calls
            '()
            'thinking
            ""
            'all-chunks
            (list ws-chunk)
            'cancelled?
            #f
            'stream-blocked?
            #f))
  (define prov
    (make-provider (lambda () "test-provider")
                   (lambda () (hash 'streaming #t 'token-counting #t))
                   (lambda (req) (hasheq))
                   (lambda (req) '())))
  (build-stream-result stream-data '() bus "test-session" "test-turn" st #f prov #f)
  ;; Whitespace-only should trigger the warning (string-trim makes it empty)
  (check-equal? (length (unbox warning-events)) 1)
  (check-equal? (hash-ref (event-payload (car (unbox warning-events))) 'warning)
                "empty-assistant-response"))

;; ============================================================
;; v0.45.11 W0: Wall-clock deadline + consecutive-empty tests
;; ============================================================

(test-case "v0.45.11: wall-clock deadline fires for slow stream"
  ;; Sleep between generator calls to let the deadline expire.
  (define lines (string-append "data: {\"choices\":[]}\n\n" "data: {\"choices\":[]}\n\n"))
  (define in (open-input-string lines))
  (define gen (read-sse-chunks in #:max-total-timeout 0.05))
  ;; First read succeeds
  (define first (gen))
  (check-not-false first)
  ;; Sleep past the 50ms deadline
  (sleep 0.1)
  ;; Now the deadline check should fire
  (check-exn exn:fail:network:timeout? (lambda () (gen))))
(test-case "v0.45.11: consecutive-empty abort after 100 empty lines"
  ;; Feed 101 empty lines (no data: prefix) -- should abort after 100
  (define empty-lines (make-string 404 #\newline)) ;; 101 newlines = 101 empty lines
  (define in (open-input-string empty-lines))
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 5 #:max-total-timeout 600))
  (check-exn exn:fail:network:timeout?
             (lambda ()
               (let loop ()
                 (define v (gen))
                 (when v
                   (loop))))))

(test-case "v0.45.11: normal stream with default max-total-timeout works"
  (define in (open-input-string "data: {\"choices\":[]}\ndata: [DONE]\n"))
  (define gen (read-sse-chunks in #:max-total-timeout 600))
  ;; Should yield a chunk then #f -- no timeout
  (define first (gen))
  (check-not-false first)
  (define second (gen))
  (check-false second))

(test-case "v0.45.12 L2: consecutive-empty resets on valid data chunk"
  ;; Interleave 80 empty lines with a valid chunk, then 80 more empty lines.
  ;; If reset works: 80 < 100, 80 < 100 → stream completes.
  ;; If reset broken: cumulative 160 > 100 → abort. This makes the test falsifiable.
  (define lines
    (string-append (apply string-append (make-list 80 "\n"))
                   "data: {\"choices\":[]}\n\n" ;; valid chunk (resets counter to 0)
                   (apply string-append (make-list 80 "\n"))
                   "data: [DONE]\n")) ;; stream end
  (define in (open-input-string lines))
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 5 #:max-total-timeout 600))
  ;; First valid chunk
  (define first (gen))
  (check-not-false first)
  ;; Should reach DONE without hitting 100-empty limit
  (define done (gen))
  (check-false done))

(test-case "v0.45.12 L2: consecutive-empty counter does NOT reset on comment lines"
  ;; Mix comments and empty lines — both count toward consecutive-empty
  (define lines
    (string-append (apply string-append (make-list 50 ": comment\n"))
                   (apply string-append (make-list 51 "\n")))) ;; 50 + 51 = 101 > 100
  (define in (open-input-string lines))
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 5 #:max-total-timeout 600))
  (check-exn exn:fail:network:timeout?
             (lambda ()
               (let loop ()
                 (define v (gen))
                 (when v
                   (loop))))))

;; ============================================================
;; v0.45.13 L2: Deadline checked at loop top (before each read)
;; ============================================================

(test-case "v0.45.13 L2: deadline check fires at loop top before next read"
  ;; Verify the deadline check fires at the TOP of each loop iteration,
  ;; not just after sleeping. Create a stream with two chunks and short deadline.
  (define lines "data: {\"choices\":[]}\n\ndata: {\"choices\":[]}\n\n")
  (define in (open-input-string lines))
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 5 #:max-total-timeout 0.05))
  ;; First call: generator body starts, stream-start = now, deadline = now+50ms.
  ;; First iteration: deadline NOT yet passed (just set). Read succeeds.
  (define first (gen))
  (check-not-false first)
  ;; Second call: loop re-enters, checks deadline at TOP. If 50ms has passed,
  ;; deadline fires BEFORE the second read-line/timeout.
  (sleep 0.1) ;; Sleep past the 50ms deadline (10x margin for slow CI)
  (check-exn exn:fail:network:timeout? (lambda () (gen))))

;; ============================================================
;; v0.99.65 W0: Thinking-aware timeout for reasoning models
;; ============================================================

(test-case "W0: thinking-only chunks do not trigger stream-timeout"
  ;; Simulate a reasoning model that emits only reasoning_content chunks
  ;; for a period exceeding the default stream-timeout (60s).
  ;; With thinking-timeout = initial-secs (or longer), the timeout should
  ;; not fire during the thinking phase.
  (define thinking-chunk
    ;; A chunk with reasoning_content but no content field
    (format "data: ~a\n\n"
            (jsexpr->string (hasheq 'id
                                    "r1"
                                    'object
                                    "chat.completion.chunk"
                                    'choices
                                    (list (hasheq 'index
                                                  0
                                                  'delta
                                                  (hasheq 'reasoning_content "Let me think...")
                                                  'finish_reason
                                                  'null))))))
  (define lines (apply string-append (make-list 5 thinking-chunk)))
  (define in (open-input-string lines))
  ;; Use short thinking-timeout = 10s, stream-timeout = 2s
  ;; With only thinking chunks, read should use thinking-timeout (10s)
  ;; and not time out w/ 2s timeout since 5 chunks arrive instantly.
  (define gen
    (read-sse-chunks in
                     #:initial-timeout 10
                     #:stream-timeout 2
                     #:thinking-timeout 10
                     #:max-total-timeout 60))
  (for ([_ (in-range 5)])
    (define chunk (gen))
    (check-not-false chunk "should yield chunks for thinking data")
    (check-false (stream-chunk-delta-text chunk) "thinking chunk has no content text"))
  (check-false (gen) "stream ends after all chunks"))

(test-case "live-session regression: thinking activity uses bounded inter-chunk timeout"
  (define-values (in out) (make-pipe))
  (display (format "data: ~a\n\n"
                   (jsexpr->string (hasheq 'choices
                                           (list (hasheq 'delta
                                                         (hasheq 'reasoning_content "thinking")
                                                         'finish_reason
                                                         'null)))))
           out)
  (flush-output out)
  ;; No #:thinking-timeout override: after the first activity, the bounded
  ;; stream inactivity timeout must apply rather than the full initial timeout.
  (define gen (read-sse-chunks in #:initial-timeout 5 #:stream-timeout 0.01 #:max-total-timeout 10))
  (check-pred stream-chunk? (gen))
  (check-exn #rx"HTTP read timeout \\(0.01 seconds\\)" (lambda () (gen)))
  (close-output-port out)
  (close-input-port in))

(test-case "W0: once content starts, tight stream-timeout applies"
  ;; After a content chunk arrives, subsequent reads should use stream-timeout (tight).
  ;; Create a content chunk followed by another that arrives within stream-timeout.
  (define content-chunk1
    (format
     "data: ~a\n\n"
     (jsexpr->string
      (hasheq 'id
              "c1"
              'object
              "chat.completion.chunk"
              'choices
              (list (hasheq 'index 0 'delta (hasheq 'content "Hello") 'finish_reason 'null))))))
  (define content-chunk2
    (format
     "data: ~a\n\n"
     (jsexpr->string
      (hasheq 'id
              "c2"
              'object
              "chat.completion.chunk"
              'choices
              (list (hasheq 'index 0 'delta (hasheq 'content "World") 'finish_reason 'null))))))
  ;; Send both chunks — tight stream-timeout applies but both chunks arrive instantly
  (define input (string-append content-chunk1 content-chunk2))
  (define in (open-input-string input))
  (define gen
    (read-sse-chunks in
                     #:initial-timeout 10
                     #:stream-timeout 1 ;; 1 second — tight
                     #:thinking-timeout 10
                     #:max-total-timeout 60))
  ;; Both chunks should succeed since input string delivers all data instantly
  (define first (gen))
  (check-not-false first "first chunk should be yielded")
  (define second (gen))
  (check-not-false second "second chunk should be yielded")
  (check-false (gen) "stream ends"))

(test-case "W0: thinking-chunk detection with reasoning_content field"
  ;; Ensure normalize-openai-chunk correctly detects reasoning_content
  ;; vs content in the delta
  (define thinking-only
    (normalize-openai-chunk
     (hasheq 'id
             "t1"
             'choices
             (list (hasheq 'delta (hasheq 'reasoning_content "thinking") 'finish_reason 'null)))))
  (check-pred stream-chunk? thinking-only)
  (check-false (stream-chunk-delta-text thinking-only)
               "thinking-only chunk should have no delta-text")

  (define with-content
    (normalize-openai-chunk
     (hasheq 'id "c1" 'choices (list (hasheq 'delta (hasheq 'content "Hi") 'finish_reason 'null)))))
  (check-pred stream-chunk? with-content)
  (check-equal? (stream-chunk-delta-text with-content) "Hi" "content chunk should have delta-text"))
