#lang racket

;; Differential correctness gate for the v1.03.08 long-session performance
;; follow-up. These expectations were captured from the unmodified baseline
;; and must remain byte-identical after ordering/partitioning/telemetry
;; optimizations.

(require rackunit
         racket/list
         racket/string
         (only-in "../runtime/context-assembly/turn-context.rkt"
                  assemble-context/pure
                  emit-context-assembly-events!)
         (only-in "../runtime/context-assembly/context-floor.rkt"
                  tiered-context
                  tiered-context-cache
                  tiered-context-cache-unpinned-prefix
                  unpinned-source-prefix
                  extend-tiered-context
                  build-tiered-context
                  tiered-context->message-list
                  tiered-context?)
         (only-in "../runtime/context-assembly/state-aware-helpers.rkt" extract-recent-text)
         (only-in "../runtime/working-set.rkt"
                  make-working-set
                  working-set-add!
                  working-set-resolve-messages)
         (only-in "../agent/loop-messages.rkt" build-raw-messages valid-api-message-sequence?)
         (only-in "../util/message/provider-transport.rkt" messages->provider-hashes)
         (only-in "../runtime/context/context-fit.rkt" truncate-messages-to-budget)
         (only-in "../runtime/context/context-policy.rkt"
                  fit-messages-pair-preserving
                  ensure-user-messages-pinned
                  fit-messages-with-importance-rescue)
         (only-in "../runtime/session/session-config.rkt" hash->session-config)
         (only-in "../util/message/message.rkt"
                  make-message
                  message-id
                  message-content
                  message->jsexpr)
         (only-in "../util/content/content-parts.rkt"
                  make-text-part
                  text-part?
                  text-part-text
                  make-tool-call-part
                  make-tool-result-part
                  content-part->jsexpr)
         (only-in "../util/event/event.rkt" event->jsexpr)
         (only-in "../util/event/event-bus.rkt" make-event-bus subscribe!))

(define cfg
  (hash->session-config (hash 'tier-b-count 20 'tier-c-count 4 'max-tokens 100000 'working-set #f)))

(define (msg id role kind parts [meta (hasheq)])
  (make-message id #f role kind parts 0 meta))

(define (txt id s [role 'user] [meta (hasheq)])
  (msg id role 'message (list (make-text-part s)) meta))

(define scenario-history
  (append
   (list (txt "u1" "first user turn")
         (txt "a1" "first assistant turn" 'assistant)
         (msg "tc1"
              'assistant
              'message
              (list (make-tool-call-part "call-1" "read" (hasheq 'path "NOTES.md"))))
         (msg "tr1" 'tool 'tool-result (list (make-tool-result-part "call-1" "notes content" #f)))
         (txt "pin1" "PLAN.md updated" 'assistant (hasheq 'gsd-pin #t)))
   (for/list ([i (in-range 30)])
     (txt (format "f~a" i) (format "filler ~a" i) (if (even? i) 'user 'assistant)))))

(define expected-assembled-ids
  '("u1" "a1"
         "tc1"
         "tr1"
         "pin1"
         "f0"
         "f1"
         "f2"
         "f3"
         "f4"
         "f5"
         "f6"
         "f7"
         "f8"
         "f9"
         "f10"
         "f11"
         "f12"
         "f13"
         "f14"
         "f15"
         "f16"
         "f17"
         "f18"
         "f19"
         "f20"
         "f21"
         "f22"
         "f23"
         "f24"
         "f25"
         "f26"
         "f27"
         "f28"
         "f29"))

(define (without-time h)
  (for/hash ([(k v) (in-hash h)]
             #:unless (eq? k 'time))
    (values k v)))

(define (clean-event e)
  (define h (event->jsexpr e))
  (hash-set h 'payload (without-time (hash-ref h 'payload))))

(define (collect-assembly-events history assembled tc)
  (define bus (make-event-bus))
  (define events '())
  (subscribe! bus (lambda (e) (set! events (cons e events))))
  (emit-context-assembly-events! bus "sess" 7 history assembled tc #f cfg)
  (reverse (map clean-event events)))

(module+ test
  (test-case "baseline assembly telemetry payloads are preserved"
    (define tc (build-tiered-context scenario-history #:tier-b-count 20 #:tier-c-count 4))
    (define assembled (tiered-context->message-list tc))
    (define events (collect-assembly-events scenario-history assembled tc))
    (check-equal? (map (lambda (e) (hash-ref e 'event)) events)
                  '("context.assembled" "context.assembly.detail"))
    (define assembled-payload (hash-ref (first events) 'payload))
    (check-equal? (hash-ref assembled-payload 'totalMessages) 35)
    (check-equal? (hash-ref assembled-payload 'assembledMessages) 35)
    (check-equal? (hash-ref assembled-payload 'tokenCount) 265)
    (define detail-payload (hash-ref (second events) 'payload))
    (check-equal? (hash-ref detail-payload 'totalMessages) 35)
    (check-equal? (hash-ref detail-payload 'tierACount) 17)
    (check-equal? (hash-ref detail-payload 'tierBCount) 14)
    (check-equal? (hash-ref detail-payload 'tierCCount) 4)
    (check-equal? (hash-ref detail-payload 'excludedCount) 0)
    (check-equal? (hash-ref detail-payload 'excludedIds) "")
    (check-equal? (hash-ref detail-payload 'gsdPinnedCount) 1)
    (check-equal? (hash-ref detail-payload 'summaryLength) 0)
    (check-equal? (hash-ref detail-payload 'cacheHitP) #f))

  (test-case "provider payload ordering and tool-call pairing are preserved"
    (define-values (messages _hook tc)
      (assemble-context/pure scenario-history cfg #:session (box 'diff)))
    (check-equal? (map message-id messages) expected-assembled-ids)
    (define call-part
      (for/first ([m (in-list messages)]
                  #:when (equal? (message-id m) "tc1"))
        (first (message-content m))))
    (define result-part
      (for/first ([m (in-list messages)]
                  #:when (equal? (message-id m) "tr1"))
        (first (message-content m))))
    (check-equal? (hash-ref (message->jsexpr (first messages)) 'kind) "message")
    (check-equal?
     (content-part->jsexpr call-part)
     (hasheq 'type "tool-call" 'id "call-1" 'name "read" 'arguments (hasheq 'path "NOTES.md")))
    (check-equal?
     (content-part->jsexpr result-part)
     (hasheq 'type "tool-result" 'toolCallId "call-1" 'content "notes content" 'isError #f))
    (check-equal? (message->jsexpr (first messages)) (message->jsexpr (txt "u1" "first user turn")))
    (check-true (tiered-context? tc)))

  (test-case "incremental assembly matches full build with pinned and tool messages"
    (define-values (first-messages _first-hook _first-tc)
      (assemble-context/pure scenario-history cfg #:session (box 'diff2)))
    (define tail
      (for/list ([i (in-range 10)])
        (txt (format "t~a" i) (format "tail ~a" i) 'assistant)))
    (define grown (append scenario-history tail))
    (define-values (cached-messages _cached-hook _cached-tc)
      (assemble-context/pure grown cfg #:session (box 'diff2)))
    (define-values (fresh-messages _fresh-hook _fresh-tc) (assemble-context/pure grown cfg))
    (check-equal? (map message-id cached-messages) (map message-id fresh-messages))
    (check-equal? (map message-id first-messages) expected-assembled-ids))

  (test-case "bounded recent-text extraction preserves newest-first order"
    (define ms
      (for/list ([i (in-range 20)])
        (txt (format "r~a" i) (format "text-~a" i) (if (even? i) 'user 'assistant))))
    (check-equal? (extract-recent-text ms 4) "text-19. text-18. text-17. text-16"))

  (test-case "working-set resolution preserves entry order with a bounded lookup"
    (define ws (make-working-set))
    (working-set-add! ws "a.rkt" "m2" 10)
    (working-set-add! ws "b.rkt" "m1" 10)
    (define ms
      (for/list ([id (in-list '("m1" "m3" "m2"))])
        (txt id id)))
    (check-equal? (map message-id (working-set-resolve-messages ws ms message-id)) '("m1" "m2")))

  (test-case "raw provider message tool-call cleanup is unchanged"
    (define ms
      (list (msg "a1"
                 'assistant
                 'message
                 (list (make-tool-call-part "c1" "read" (hasheq 'path "a"))
                       (make-tool-call-part "c2" "read" (hasheq 'path "b"))))
            (msg "t1" 'tool 'tool-result (list (make-tool-result-part "c1" "yes" #f)))))
    (check-equal? (build-raw-messages ms)
                  (list (hasheq 'role
                                "assistant"
                                'content
                                'null
                                'tool_calls
                                (list (hasheq 'id
                                              "c1"
                                              'type
                                              "function"
                                              'function
                                              (hasheq 'name "read" 'arguments (hasheq 'path "a")))))
                        (hasheq 'role "tool" 'content "yes" 'tool_call_id "c1"))))

  (test-case "provider hash conversion is stable across cache reuse"
    (define ms
      (list (txt "u1" "hi")
            (msg "a1"
                 'assistant
                 'message
                 (list (make-text-part "thinking")
                       (make-tool-call-part "c1" "read" (hasheq 'path "p")))
                 (hasheq 'thinking "reason"))
            (msg "t1" 'tool 'tool-result (list (make-tool-result-part "c1" "yes" #f)))))
    (define expected
      (list (hasheq 'role "user" 'content "hi")
            (hasheq 'role
                    "assistant"
                    'content
                    "thinking"
                    'reasoning_content
                    "reason"
                    'tool_calls
                    (list (hasheq 'id
                                  "c1"
                                  'type
                                  "function"
                                  'function
                                  (hasheq 'name "read" 'arguments (hasheq 'path "p")))))
            (hasheq 'role "tool" 'content "yes" 'tool_call_id "c1")))
    (check-equal? (messages->provider-hashes ms) expected)
    (check-equal? (messages->provider-hashes ms) expected))

  (test-case "provider message sequence validation is unchanged"
    (define (call id)
      (hasheq 'id id 'type "function" 'function (hasheq 'name "read" 'arguments (hasheq))))
    (define good
      (list (hasheq 'role "assistant" 'content "" 'tool_calls (list (call "a") (call "b")))
            (hasheq 'role "tool" 'tool_call_id "a" 'content "x")
            (hasheq 'role "tool" 'tool_call_id "b" 'content "y")))
    (define bad
      (list (hasheq 'role "assistant" 'content "" 'tool_calls (list (call "a")))
            (hasheq 'role "tool" 'tool_call_id "b" 'content "y")))
    (check-true (valid-api-message-sequence? good))
    (check-false (valid-api-message-sequence? bad)))

  (test-case "context budget fitting and pinning are unchanged"
    (define (plain id role)
      (msg id role 'message (list (make-text-part id))))
    (define ms
      (for/list ([i (in-range 12)])
        (plain (format "m~a" i) (if (even? i) 'user 'assistant))))
    (define ids (lambda (xs) (map message-id xs)))
    (check-equal? (ids (fit-messages-pair-preserving ms 30))
                  '("m11" "m10" "m9" "m8" "m7" "m6" "m5" "m4" "m3" "m2" "m1" "m0"))
    (check-equal? (ids (ensure-user-messages-pinned (take ms 6) ms))
                  '("m0" "m1" "m2" "m3" "m4" "m5" "m6" "m8" "m10"))
    (check-equal? (ids (fit-messages-with-importance-rescue ms 30))
                  '("m11" "m10" "m9" "m8" "m7" "m6" "m5" "m4" "m3" "m2" "m1" "m0")))

  (test-case "token-budget truncation preserves pinned users and kept ids"
    (define (plain id role)
      (msg id role 'message (list (make-text-part id))))
    (define ms
      (for/list ([i (in-range 24)])
        (plain (format "m~a" i) (if (= 0 (modulo i 5)) 'user 'assistant))))
    (check-equal? (map message-id (truncate-messages-to-budget ms 0))
                  '("m0" "m5" "m10" "m15" "m20"))))
