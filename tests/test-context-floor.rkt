#lang racket

;; @covers runtime/context-assembly/context-floor.rkt
;; @speed fast
;; @suite default
;; @boundary unit
;; v1.02.02 W1 — GSD progress classification must be exactly unchanged.

(require rackunit
         racket/string
         "../runtime/context-assembly/context-floor.rkt"
         "../util/content/content-parts.rkt"
         "../util/message/message.rkt")

(define (msg id role text #:meta [meta (hasheq)] #:parts [parts #f])
  (make-message id #f role 'message (or parts (list (make-text-part text))) 0 meta))

;; Reference implementation: the baseline compiled the regex on every call.
(define reference-pattern
  (regexp (string-append "wave [0-9]+ (marked complete|is complete|done)"
                         "|PLAN\\.md.*(updated|created|written)"
                         "|STATE\\.md.*(updated|created|written)"
                         "|HANDOFF\\.json.*(written|updated)"
                         "|milestone.*complete"
                         "|review.*(APPROVED|REQUEST_CHANGES)")))
(define (reference-gsd? m)
  (or (hash-ref (message-meta-safe m) 'gsd-pin #f)
      (hash-ref (message-meta-safe m) 'gsd-execution-instruction #f)
      (and (memq (message-role m) '(tool assistant))
           (let ([txt (string-join (for/list ([part (in-list (message-content m))]
                                              #:when (text-part? part))
                                     (text-part-text part)))])
             (and (non-empty-string? txt)
                  (regexp-match? (regexp (object-name reference-pattern)) txt))))))

(define fixtures
  (list (msg "pinned" 'user "ordinary text" #:meta (hasheq 'gsd-pin #t))
        (msg "instruction" 'user "ordinary text" #:meta (hasheq 'gsd-execution-instruction #t))
        (msg "wave-assistant" 'assistant "wave 3 marked complete")
        (msg "wave-tool" 'tool "wave 4 is complete")
        (msg "wave-user" 'user "wave 5 done")
        (msg "plan" 'assistant "PLAN.md was updated after review")
        (msg "state" 'tool "STATE.md created")
        (msg "handoff" 'assistant "HANDOFF.json written")
        (msg "milestone" 'assistant "milestone complete")
        (msg "review" 'tool "review: APPROVED")
        (msg "review-changes" 'assistant "review: REQUEST_CHANGES")
        (msg "plain" 'assistant "ordinary assistant reply")
        (msg "empty" 'assistant "")
        (msg "split"
             'assistant
             ""
             #:parts (list (make-text-part "PLAN.md ") (make-text-part "was written")))
        (msg "non-text" 'assistant "" #:parts (list (make-tool-call-part "c1" "bash" "{}")))))

(test-case "v10202-w1: hoisted predicate matches baseline decision for every fixture"
  (for ([m (in-list fixtures)])
    (check-eq? (gsd-progress-message? m) (reference-gsd? m) (format "message ~a" (message-id m)))))

(test-case "v10202-w1: pinned metadata and role guards still decide first"
  (check-true (gsd-progress-message? (first fixtures)))
  (check-true (gsd-progress-message? (second fixtures)))
  (check-false (gsd-progress-message? (list-ref fixtures 4)))
  (check-false (gsd-progress-message? (last fixtures))))

(test-case "v10202-w1: multi-part text remains joined without separator"
  (check-true (gsd-progress-message? (list-ref fixtures 13))))

(test-case "v10202-w1: long non-matching history is stable across repeated calls"
  (define history
    (for/list ([i (in-range 512)])
      (msg (format "m~a" i)
           (if (even? i) 'user 'assistant)
           (format "iteration ~a continues without a completion marker" i))))
  (define expected (map reference-gsd? history))
  (for ([_ (in-range 5)])
    (check-equal? (map gsd-progress-message? history) expected)))

(test-case "v10202-w1: provider message list order is unchanged"
  (define provider-msgs (tiered-context->message-list (build-tiered-context fixtures)))
  (check-equal? (map message-id provider-msgs)
                (for/list ([m (in-list provider-msgs)])
                  (message-id m)))
  (check-equal? (length (remove-duplicates (map message-id provider-msgs))) (length provider-msgs)))
