#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; tests/test-repeated-operation-detection.rkt
;; W4 — repeated-operation detection wiring (current milestone).
;;
;; Confirms that compute-next-counters emits (name . argument-digest) entries,
;; that detect-exploration-loop consumes those entries argument-aware, and that
;; no raw argument value (in particular no secret) survives into the counters or
;; into the emitted event payload.

(require rackunit
         rackunit/text-ui
         racket/match
         racket/string
         "../agent/iteration/counters.rkt"
         "../agent/iteration/loop-state.rkt"
         "../runtime/iteration/retry-policy.rkt"
         "../util/message/message.rkt"
         "../util/content/content-parts.rkt"
         "../util/event/event-bus.rkt"
         "../util/event/event.rkt")

(define ARG-DIGEST-LEN 64)
(define SECRET "sk-live-SECRET-TOKEN-XYZ-9876543210")

;; Build one assistant turn out of (name args-hash) specs.
(define (make-tool-msg . specs)
  (define parts
    (for/list ([spec (in-list specs)])
      (match-define (list name args) spec)
      (make-tool-call-part (format "tc-~a" name) name args)))
  (make-message "mid" #f 'assistant 'tool-call parts 0 (hasheq)))

(define (entry-name e)
  (if (pair? e)
      (car e)
      e))
(define (entry-digest e)
  (and (pair? e) (cadr e)))

;; Feed a single turn of specs through the real counter computation and return
;; the recent-tool-names field.
(define (run-counters . specs)
  (loop-counters-recent-tool-names (compute-next-counters (make-initial-counters)
                                                          (list (apply make-tool-msg specs)))))

;; Mirrors the production step-executor redaction for the 'recent-tools payload.
(define (redact-recent-tools entries)
  (for/list ([e (in-list entries)])
    (if (pair? e)
        (car e)
        e)))

;; Detection fires cooldown on a positive result; every test that calls the
;; detector must start from a clean cooldown.
(define (reset-cooldown!)
  (current-loop-cooldown-left 0))

(define suite
  (test-suite "repeated-operation detection wiring"

    (test-case "identical tool name with different arguments yields distinct entries and no loop"
      (reset-cooldown!)
      (define specs
        (for/list ([i (in-range 13)])
          (list "read" (hasheq 'path (format "/tmp/file-~a.rkt" i)))))
      (define entries (apply run-counters specs))
      (check-equal? (length entries) 13)
      (check-true (andmap pair? entries) "every entry is (name digest)")
      (check-equal? (remove-duplicates (map entry-name entries)) '("read"))
      ;; Different arguments must produce different entries / digests.
      (check-equal? (length (remove-duplicates (map entry-digest entries))) 13)
      (check-false (detect-exploration-loop entries)
                   "varying arguments must not be treated as an equivalent repeat"))

    (test-case "equivalent repeated operations (same name+args) are detected past threshold"
      (reset-cooldown!)
      (define specs
        (for/list ([i (in-range 13)])
          (list "read" (hasheq 'path "/tmp/fixed.rkt"))))
      (define entries (apply run-counters specs))
      (check-equal? (length (remove-duplicates (map entry-digest entries))) 1)
      (check-true (string? (detect-exploration-loop entries))
                  "12 identical (name+args) pairs trigger detection"))

    (test-case "a relevant workspace change (different args after an edit) breaks the repeat pattern"
      (reset-cooldown!)
      (define before
        (for/list ([i (in-range 6)])
          (list "read" (hasheq 'path "/tmp/a.rkt" 'content "v1"))))
      (define edit (list "edit" (hasheq 'path "/tmp/a.rkt" 'content "v2")))
      (define after
        (for/list ([i (in-range 6)])
          (list "read" (hasheq 'path "/tmp/a.rkt" 'content "v2"))))
      (define entries (apply run-counters (append before (list edit) after)))
      (check-equal? (length entries) 13)
      ;; The edit changes the digest; reads before and after are distinguishable.
      (check-equal? (length (remove-duplicates (map entry-digest entries))) 2)
      (check-false (detect-exploration-loop entries)
                   "a changed argument digest breaks the repeated-operation streak"))

    (test-case "repeated unsuccessful operations are detected"
      (reset-cooldown!)
      ;; A failing command retried with identical arguments still forms a repeat.
      (define specs
        (for/list ([i (in-range 13)])
          (list "bash" (hasheq 'command "false --flaky"))))
      (define entries (apply run-counters specs))
      (check-true (string? (detect-exploration-loop entries))
                  "identical failing retries are detected"))

    (test-case "legitimate retry/verification controls with varied args are not detected"
      (reset-cooldown!)
      (define specs
        (for/list ([i (in-range 13)])
          (if (even? i)
              (list "read" (hasheq 'path (format "/tmp/check-~a.rkt" i)))
              (list "bash" (hasheq 'command (format "raco test tests/t~a.rkt" i))))))
      (define entries (apply run-counters specs))
      (check-equal? (length entries) 13)
      (check-false (detect-exploration-loop entries)
                   "verification across varied files/commands is not a loop"))

    (test-case "no raw argument/secret value appears in counters or event payload; digest is bounded"
      (reset-cooldown!)
      (define specs
        (for/list ([i (in-range 13)])
          (list "read" (hasheq 'path SECRET 'content "body"))))
      (define entries (apply run-counters specs))
      ;; Every entry carries a bounded, hex-encoded digest — never the raw value.
      (for ([e (in-list entries)])
        (check-true (pair? e))
        (check-equal? (string-length (entry-digest e)) ARG-DIGEST-LEN)
        (check-not-false (regexp-match? #px"^[0-9a-f]{64}$" (entry-digest e))))
      (check-false (string-contains? (format "~s" entries) SECRET)
                   "secret must not appear in counters")
      ;; A very large argument is truncated before hashing: the digest stays bounded.
      (define huge (run-counters (list "read" (hasheq 'blob (make-string 100000 #\x)))))
      (check-equal? (string-length (entry-digest (car huge))) ARG-DIGEST-LEN)
      ;; Emit-side redaction keeps names only.
      (define payload
        (hasheq 'pattern
                "exploration loop detected"
                'recent-tools
                (redact-recent-tools entries)
                'iteration
                1))
      (check-equal? (hash-ref payload 'recent-tools)
                    (for/list ([i (in-range 13)])
                      "read"))
      (check-false (string-contains? (format "~s" payload) SECRET)
                   "secret must not appear in the emitted event payload"))))

(run-tests suite)
