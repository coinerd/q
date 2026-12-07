#lang racket

;; @covers llm/token-budget.rkt
;; @speed fast
;; @suite default
;; @boundary unit
;; W2 — bounded token estimate reuse with exact results and invalidation.

(require rackunit
         "../llm/token-budget.rkt"
         "../util/content/content-parts.rkt"
         "../util/message/message.rkt"
         racket/async-channel)

(define (immutable-msg id role text)
  (make-message id
                #f
                role
                'message
                (list (make-text-part (string->immutable-string text)))
                0
                (hasheq)))

(define (reference-estimate messages)
  (for/sum ([msg (in-list messages)])
           (define overhead
             (estimate-message-overhead #:role (cond
                                                 [(message? msg) (message-role msg)]
                                                 [(hash? msg) (hash-ref msg 'role #f)]
                                                 [else #f])))
           (+ (estimate-text-tokens (cond
                                      [(message? msg)
                                       (string-append* (for/list ([p (in-list (message-content msg))]
                                                                  #:when (text-part? p))
                                                         (text-part-text p)))]
                                      [(hash? msg)
                                       (let ([c (hash-ref msg 'content "")])
                                         (cond
                                           [(string? c) c]
                                           [(list? c)
                                            (string-append* (for/list ([p (in-list c)]
                                                                       #:when (hash? p))
                                                              (hash-ref p 'text "")))]
                                           [else ""]))]
                                      [else ""]))
              (estimate-non-text-tokens msg)
              overhead)))

(define (join-checking-threads! threads)
  (define ch (make-async-channel))
  (define workers
    (for/list ([thunk (in-list threads)])
      (thread (lambda ()
                (with-handlers ([exn? (lambda (e) (async-channel-put ch e))])
                  (thunk)
                  (async-channel-put ch 'ok))))))
  (for ([_ (in-list workers)])
    (define result (sync ch))
    (when (exn? result)
      (raise result)))
  (for-each thread-wait workers))

(test-case "v10202-w2: cached estimates are exactly equal for message inputs"
  (clear-context-token-cache!)
  (define msgs
    (for/list ([i (in-range 16)])
      (immutable-msg (format "m~a" i)
                     (if (even? i) 'user 'assistant)
                     (format "deterministic content ~a with enough characters to estimate" i))))
  (check-equal? (estimate-context-tokens msgs) (reference-estimate msgs))
  (for ([_ (in-range 5)])
    (check-equal? (estimate-context-tokens msgs) (reference-estimate msgs))))

(test-case "v10202-w2: jsexpr hash inputs are never cached"
  (clear-context-token-cache!)
  (define mutable-hash (make-hash (list (cons 'role "user") (cons 'content (make-string 80 #\x)))))
  (define before (estimate-context-tokens (list mutable-hash)))
  (define entries-before (hash-ref (context-token-cache-stats) 'entries))
  (hash-set! mutable-hash 'content (make-string 40 #\y))
  (check-equal? (estimate-context-tokens (list mutable-hash))
                (reference-estimate (list mutable-hash)))
  (check-not-equal? (estimate-context-tokens (list mutable-hash)) before)
  (check-equal? (hash-ref (context-token-cache-stats) 'entries) entries-before))

(test-case "v10202-w2: in-place payload mutation is invalidated by explicit clear"
  (clear-context-token-cache!)
  (define text (make-string 80 #\x))
  (define msg (make-message "mutable" #f 'user 'message (list (make-text-part text)) 0 (hasheq)))
  (define before (estimate-context-tokens (list msg)))
  (for ([i (in-range 30)])
    (string-set! text i #\中))
  (clear-context-token-cache!)
  (check-equal? (hash-ref (context-token-cache-stats) 'entries) 0)
  (define after (estimate-context-tokens (list msg)))
  (check-equal? after (reference-estimate (list msg)))
  (check-not-equal? after before))

(test-case "v10202-w2: distinct immutable objects with equal text are recomputed correctly"
  (clear-context-token-cache!)
  (define a (immutable-msg "a" 'user "same immutable content"))
  (define b (immutable-msg "b" 'assistant "same immutable content"))
  (check-equal? (estimate-context-tokens (list a b)) (reference-estimate (list a b)))
  (check-equal? (estimate-context-tokens (list a)) (reference-estimate (list a))))

(test-case "v10202-w2: explicit clear resets cache state"
  (clear-context-token-cache!)
  (define msg (immutable-msg "clear" 'user "clear me"))
  (estimate-context-tokens (list msg))
  (check-true (> (hash-ref (context-token-cache-stats) 'entries) 0))
  (clear-context-token-cache!)
  (check-equal? (hash-ref (context-token-cache-stats) 'entries) 0)
  (check-equal? (estimate-context-tokens (list msg)) (reference-estimate (list msg))))

(test-case "v10202-w2: cache stays bounded across many distinct messages"
  (clear-context-token-cache!)
  (define limit (hash-ref (context-token-cache-stats) 'limit))
  (define clears-before (hash-ref (context-token-cache-stats) 'clears))
  (for ([i (in-range (+ limit 128))])
    (estimate-context-tokens
     (list (immutable-msg (format "bound-~a" i) 'user (format "unique content ~a" i)))))
  (check-true (<= (hash-ref (context-token-cache-stats) 'entries) limit))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'clears) clears-before) 0)))

(test-case "v10202-w2: concurrent estimates return identical totals"
  (clear-context-token-cache!)
  (define msgs
    (for/list ([i (in-range 64)])
      (immutable-msg (format "c~a" i) 'assistant (format "concurrent content ~a" i))))
  (define expected (estimate-context-tokens msgs))
  (define workers
    (for/list ([_ (in-range 8)])
      (lambda ()
        (for ([j (in-range 20)])
          (unless (= (estimate-context-tokens msgs) expected)
            (error 'concurrent "token mismatch"))))))
  (join-checking-threads! workers)
  (check-equal? (estimate-context-tokens msgs) expected))

(test-case "v10202-w2: tool parts with immutable strings are cached safely"
  (clear-context-token-cache!)
  (define msg
    (make-message "tools"
                  #f
                  'assistant
                  'message
                  (list (make-tool-call-part "call" "bash" (string->immutable-string "{}"))
                        (make-tool-result-part "call" (string->immutable-string "ok") #f))
                  0
                  (hasheq)))
  (check-equal? (estimate-context-tokens (list msg)) (reference-estimate (list msg)))
  (define hits-before (hash-ref (context-token-cache-stats) 'hits))
  (check-equal? (estimate-context-tokens (list msg)) (reference-estimate (list msg)))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'hits) hits-before) 0)))

(test-case "v10202-w2: append, reorder, and prefix changes invalidate a primed history"
  (clear-context-token-cache!)
  (define a (immutable-msg "a" 'user "first message"))
  (define b (immutable-msg "b" 'assistant (make-string 40 #\b)))
  (define c (immutable-msg "c" 'user "third message"))
  (define base (list a b))
  (estimate-context-tokens base)
  (define hits-before (hash-ref (context-token-cache-stats) 'hits))
  (check-equal? (estimate-context-tokens base) (reference-estimate base))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'hits) hits-before) 0))
  (define appended (append base (list c)))
  (define misses-before (hash-ref (context-token-cache-stats) 'misses))
  (check-equal? (estimate-context-tokens appended) (reference-estimate appended))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'misses) misses-before) 0))
  (define reorder-misses (hash-ref (context-token-cache-stats) 'misses))
  (check-equal? (estimate-context-tokens (list b a)) (reference-estimate (list b a)))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'misses) reorder-misses) 0))
  (define prefix-misses (hash-ref (context-token-cache-stats) 'misses))
  (check-equal? (estimate-context-tokens (list a)) (reference-estimate (list a)))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'misses) prefix-misses) 0)))

(test-case "v10202-w2: mixed message/hash histories remain uncached"
  (clear-context-token-cache!)
  (define m (immutable-msg "m" 'user "stable message"))
  (define h (make-hash (list (cons 'role "assistant") (cons 'content "mutable hash"))))
  (define history (list m h))
  (check-equal? (estimate-context-tokens history) (reference-estimate history))
  (hash-set! h 'content (string-append (make-string 40 #\x) "more"))
  (check-equal? (estimate-context-tokens history) (reference-estimate history)))

(test-case "v10202-w2: concurrent cold estimates remain exact"
  (clear-context-token-cache!)
  (define expected
    (for/list ([i (in-range 8)])
      (reference-estimate (list (immutable-msg (format "cold-~a" i) 'user "cold content")))))
  (define workers
    (for/list ([i (in-range 8)])
      (lambda ()
        (for ([j (in-range 20)])
          (define msgs (list (immutable-msg (format "cold-~a" i) 'user "cold content")))
          (unless (= (estimate-context-tokens msgs) (list-ref expected i))
            (error 'concurrent-cold "token mismatch"))))))
  (join-checking-threads! workers))

(test-case "v10203-w2: per-message memo keeps exact totals for mixed message/hash lists"
  (clear-context-token-cache!)
  (define m (immutable-msg "memo-mixed" 'user "stable message payload"))
  (define h (make-hash (list (cons 'role "assistant") (cons 'content (make-string 60 #\h)))))
  (define history (list m h))
  (define memo-hits-0 (hash-ref (context-token-cache-stats) 'memo-hits))
  (define memo-entries-0 (hash-ref (context-token-cache-stats) 'memo-entries))
  (check-equal? (estimate-context-tokens history) (reference-estimate history))
  ;; First call: the message is memoized (1 entry); the hash is not.
  (check-equal? (- (hash-ref (context-token-cache-stats) 'memo-entries) memo-entries-0) 1)
  (check-equal? (- (hash-ref (context-token-cache-stats) 'memo-hits) memo-hits-0) 0)
  ;; Second call: whole history is still uncached (mixed list), but the
  ;; message's memo entry serves it; the hash is re-estimated exactly.
  (check-equal? (estimate-context-tokens history) (reference-estimate history))
  (check-equal? (- (hash-ref (context-token-cache-stats) 'memo-hits) memo-hits-0) 1)
  (hash-set! h 'content (make-string 30 #\z))
  (check-equal? (estimate-context-tokens history) (reference-estimate history)))

(test-case "v10203-w2: memo serves an appended history prefix without re-estimating"
  (clear-context-token-cache!)
  (define base
    (for/list ([i (in-range 8)])
      (immutable-msg (format "prefix-~a" i) 'user (format "prefix payload ~a" i))))
  (define tail (immutable-msg "prefix-tail" 'assistant (make-string 48 #\t)))
  (define memo-misses-0 (hash-ref (context-token-cache-stats) 'memo-misses))
  (define memo-hits-0 (hash-ref (context-token-cache-stats) 'memo-hits))
  (check-equal? (estimate-context-tokens base) (reference-estimate base))
  ;; First call: every message is a memo miss.
  (check-equal? (- (hash-ref (context-token-cache-stats) 'memo-misses) memo-misses-0) 8)
  ;; Same history again: whole-history hit, memo untouched.
  (define hits-before (hash-ref (context-token-cache-stats) 'hits))
  (check-equal? (estimate-context-tokens base) (reference-estimate base))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'hits) hits-before) 0))
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-misses) (+ memo-misses-0 8))
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-hits) memo-hits-0)
  ;; Append: whole-history miss, but all 8 prefix messages are memo hits.
  (define appended (append base (list tail)))
  (define misses-before (hash-ref (context-token-cache-stats) 'misses))
  (check-equal? (estimate-context-tokens appended) (reference-estimate appended))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'misses) misses-before) 0))
  (check-equal? (- (hash-ref (context-token-cache-stats) 'memo-hits) memo-hits-0) 8)
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-misses) (+ memo-misses-0 9)))

(test-case "v10203-w2: explicit clear also empties the memo"
  (clear-context-token-cache!)
  (define msg (immutable-msg "memo-clear" 'user "memo clear me"))
  (estimate-context-tokens (list msg))
  (check-true (> (hash-ref (context-token-cache-stats) 'memo-entries) 0))
  (clear-context-token-cache!)
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-entries) 0)
  (define memo-misses-before (hash-ref (context-token-cache-stats) 'memo-misses))
  (check-equal? (estimate-context-tokens (list msg)) (reference-estimate (list msg)))
  ;; The next estimate re-misses the memo and re-memoizes the message.
  (check-true (> (- (hash-ref (context-token-cache-stats) 'memo-misses) memo-misses-before) 0))
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-entries) 1))

(test-case "v10203-w2: memo stays bounded across many distinct messages"
  (clear-context-token-cache!)
  (define memo-limit (hash-ref (context-token-cache-stats) 'memo-limit))
  (define memo-clears-before (hash-ref (context-token-cache-stats) 'memo-clears))
  (for ([i (in-range (+ memo-limit 64))])
    (estimate-context-tokens
     (list (immutable-msg (format "memo-bound-~a" i) 'user (format "unique memo ~a" i)))))
  (check-true (<= (hash-ref (context-token-cache-stats) 'memo-entries) memo-limit))
  (check-true (> (- (hash-ref (context-token-cache-stats) 'memo-clears) memo-clears-before) 0)))

(test-case "v10203-w2: hash-only histories never touch the memo"
  (clear-context-token-cache!)
  (define h1 (make-hash (list (cons 'role "user") (cons 'content (make-string 64 #\a)))))
  (define h2 (make-hash (list (cons 'role "assistant") (cons 'content (make-string 64 #\b)))))
  (define memo-entries-0 (hash-ref (context-token-cache-stats) 'memo-entries))
  (define memo-hits-0 (hash-ref (context-token-cache-stats) 'memo-hits))
  (define memo-misses-0 (hash-ref (context-token-cache-stats) 'memo-misses))
  (check-equal? (estimate-context-tokens (list h1 h2)) (reference-estimate (list h1 h2)))
  (check-equal? (estimate-context-tokens (list h1 h2)) (reference-estimate (list h1 h2)))
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-entries) memo-entries-0)
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-hits) memo-hits-0)
  (check-equal? (hash-ref (context-token-cache-stats) 'memo-misses) memo-misses-0))

(test-case "v10203-w2: concurrent estimates and clears keep totals exact"
  (clear-context-token-cache!)
  (define base
    (for/list ([i (in-range 16)])
      (immutable-msg (format "memo-c-~a" i) 'assistant (format "memo concurrent ~a" i))))
  (define extra (immutable-msg "memo-c-extra" 'user (make-string 40 #\m)))
  (define expected (estimate-context-tokens base))
  (define workers
    (list (lambda ()
            (for ([j (in-range 30)])
              (unless (= (estimate-context-tokens base) expected)
                (error 'memo-concurrent "base token mismatch"))))
          (lambda ()
            (for ([j (in-range 30)])
              (define grown (append base (list extra)))
              (unless (= (estimate-context-tokens grown)
                         (+ expected (reference-estimate (list extra))))
                (error 'memo-concurrent "grown token mismatch"))
              (when (zero? (remainder j 10))
                (clear-context-token-cache!))))))
  (join-checking-threads! workers)
  (check-equal? (estimate-context-tokens base) expected))
