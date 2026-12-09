#lang racket/base

;; @speed fast
;; @suite fast
;; @boundary unit

;; W6 v0.99.35: Tests for state-aware-helpers.rkt
;; Pure functions extracted from state-aware-builder.rkt.
;; Tests cover: state coercion, text extraction, rollback trigger computation,
;; conclusion-first replacement, state guidance table.

(require rackunit
         rackunit/text-ui
         racket/string
         (only-in "../util/content/content-parts.rkt"
                  make-text-part
                  text-part
                  text-part?
                  text-part-text)
         (only-in "../util/message/message.rkt"
                  make-message
                  message?
                  message-id
                  message-role
                  message-content)
         (only-in "../runtime/context-assembly/task-conclusion.rkt"
                  task-conclusion
                  task-conclusion?
                  task-conclusion-text
                  task-conclusion-origin-message-ids
                  provenance-kind?)
         (only-in "../runtime/context-assembly/auto-distillation.rkt" generate-fallback-conclusions)
         (only-in "../util/fsm/fsm.rkt" fsm-state fsm-state?)
         "../runtime/context-assembly/state-aware-helpers.rkt"
         racket/list)

;; ============================================================
;; Helpers
;; ============================================================

(define (make-text-message role text)
  (make-message "msg-id" #f role 'text (list (make-text-part text)) (current-seconds) (hasheq)))

;; ============================================================
;; coerce-task-state tests
;; ============================================================

(define-test-suite coerce-task-state-tests
                   (test-case "coerces symbol to itself"
                     (check-equal? (coerce-task-state 'idle) 'idle)
                     (check-equal? (coerce-task-state 'exploring) 'exploring))
                   (test-case "coerces #f to #f"
                     (check-false (coerce-task-state #f)))
                   (test-case "coerces fsm-state to its name"
                     (check-equal? (coerce-task-state (fsm-state 'planning)) 'planning))
                   (test-case "coerces invalid input to #f"
                     (check-false (coerce-task-state 42))
                     (check-false (coerce-task-state "idle"))
                     (check-false (coerce-task-state '()))))

;; ============================================================
;; extract-recent-text tests
;; ============================================================

(define-test-suite
 extract-recent-text-tests
 (test-case "extracts text from assistant messages"
   (define msgs (list (make-text-message 'user "Hello") (make-text-message 'assistant "World")))
   (define result (extract-recent-text msgs 3))
   (check-true (string? result))
   (check-true (string-contains? result "Hello"))
   (check-true (string-contains? result "World")))
 (test-case "returns #f for empty message list"
   (check-false (extract-recent-text '() 3)))
 (test-case "returns #f for no assistant/user messages"
   (define msgs (list (make-text-message 'system "sys")))
   (check-false (extract-recent-text msgs 3)))
 (test-case "limits to N most recent messages"
   (define msgs
     (list (make-text-message 'user "first")
           (make-text-message 'assistant "second")
           (make-text-message 'user "third")
           (make-text-message 'assistant "fourth")))
   (define result (extract-recent-text msgs 2))
   ;; With n=2, we get the last 2: "fourth" and "third"
   (check-true (string-contains? result "fourth"))
   (check-true (string-contains? result "third")))
 (test-case "truncates to 200 characters"
   (define long-text (make-string 300 #\x))
   (define msgs (list (make-text-message 'assistant long-text)))
   (define result (extract-recent-text msgs 1))
   (check-true (string? result))
   (check-true (<= (string-length result) 200)))
 (test-case "handles N larger than message count"
   (define msgs (list (make-text-message 'assistant "only one")))
   (define result (extract-recent-text msgs 10))
   (check-true (string-contains? result "only one")))
 (test-case "v1.02.05 W1: only the trailing N role messages contribute text"
   (define msgs
     (list (make-text-message 'assistant "oldest")
           (make-text-message 'system "ignored")
           (make-text-message 'user "second-newest")
           (make-text-message 'assistant "newest")))
   (define result (extract-recent-text msgs 2))
   (check-true (string-contains? result "second-newest"))
   (check-true (string-contains? result "newest"))
   (check-false (string-contains? result "oldest")))
 (test-case "v1.02.05 W1: tail extraction is byte-identical to the original semantics"
   ;; Differential check against the pre-v1.02.05 implementation. The original
   ;; took the reversed (newest-first) tail, so order and the ". " separator
   ;; are part of the observable provider payload and must not drift.
   (define (reference-extract messages n)
     (define assistant-msgs
       (for/list ([m (in-list messages)]
                  #:when (and (message? m) (memq (message-role m) '(assistant user))))
         (define content-parts (message-content m))
         (for/fold ([acc ""])
                   ([part (in-list (if (list? content-parts)
                                       content-parts
                                       '()))])
           (if (text-part? part)
               (string-append acc (if (string=? acc "") "" " ") (text-part-text part))
               acc))))
     (define recent (take (reverse assistant-msgs) (min n (length assistant-msgs))))
     (define joined (string-join (filter (lambda (s) (> (string-length s) 0)) recent) ". "))
     (if (> (string-length joined) 0)
         (substring joined 0 (min (string-length joined) 200))
         #f))
   (define msgs
     (list (make-text-message 'assistant (make-string 250 #\x))
           (make-text-message 'system "ignored")
           (make-text-message 'user "")
           (make-text-message 'assistant "second-newest")
           (make-text-message 'user "newest")))
   (for ([n '(0 1 2 3 10)])
     (check-equal? (extract-recent-text msgs n)
                   (reference-extract msgs n)
                   (format "byte-exact tail extraction for n=~a" n))))
 (test-case "v1.02.05 W1: long histories do not scan messages outside the tail"
   ;; The earlier implementation materialised text for every assistant/user
   ;; message before taking the last N, making every incremental assembly
   ;; linear in total history length. 200k shared messages with 500-char text
   ;; are far above the work needed for a 3-message tail.
   (define old (make-text-message 'assistant (make-string 500 #\x)))
   (define tail (make-text-message 'assistant "tail"))
   (define msgs (append (make-list 200000 old) (list tail)))
   (define started (current-inexact-milliseconds))
   (define result (extract-recent-text msgs 1))
   (define elapsed (- (current-inexact-milliseconds) started))
   (check-equal? result "tail")
   (check-true (< elapsed 100.0)
               (format "extract-recent-text took ~a ms for a 3-message tail" elapsed))))

;; ============================================================
;; state-guidance-table tests
;; ============================================================

(define-test-suite state-guidance-table-tests
                   (test-case "has entry for idle"
                     (check-true (string? (hash-ref state-guidance-table 'idle #f))))
                   (test-case "has entry for exploration"
                     (check-true (string? (hash-ref state-guidance-table 'exploration #f))))
                   (test-case "has entry for planning"
                     (check-true (string? (hash-ref state-guidance-table 'planning #f))))
                   (test-case "has entry for implementation"
                     (check-true (string? (hash-ref state-guidance-table 'implementation #f))))
                   (test-case "has entry for verification"
                     (check-true (string? (hash-ref state-guidance-table 'verification #f))))
                   (test-case "has entry for debugging"
                     (check-true (string? (hash-ref state-guidance-table 'debugging #f))))
                   (test-case "returns #f for unknown state"
                     (check-false (hash-ref state-guidance-table 'nonexistent #f))))

;; ============================================================
;; check-rollback-triggers tests
;; ============================================================

(define-test-suite check-rollback-triggers-tests
                   (test-case "no triggers when healthy"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0.5
                                                #:repeat-tool-count 1))
                     (check-true (null? warnings)))
                   (test-case "excessive-savings when >50% messages cut"
                     (define warnings
                       (check-rollback-triggers #:before-messages 100
                                                #:after-messages 40
                                                #:conclusion-coverage 0.5
                                                #:repeat-tool-count 1))
                     (check-true (and (pair? warnings)
                                      (eq? (car (car warnings)) 'excessive-savings))))
                   (test-case "no excessive-savings when after-messages is 0"
                     (define warnings
                       (check-rollback-triggers #:before-messages 100
                                                #:after-messages 0
                                                #:conclusion-coverage 0.5
                                                #:repeat-tool-count 1))
                     (check-false (for/or ([w warnings])
                                    (eq? (car w) 'excessive-savings))))
                   (test-case "amnesia-risk when coverage < 0.20"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0.10
                                                #:repeat-tool-count 0))
                     (check-true (and (pair? warnings)
                                      (for/or ([w warnings])
                                        (eq? (car w) 'amnesia-risk)))))
                   (test-case "no amnesia-risk when coverage >= 0.20"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0.20
                                                #:repeat-tool-count 0))
                     (check-false (for/or ([w warnings])
                                    (eq? (car w) 'amnesia-risk))))
                   (test-case "task-amnesia when repeat-tool-count > 2"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0.5
                                                #:repeat-tool-count 3))
                     (check-true (and (pair? warnings)
                                      (for/or ([w warnings])
                                        (eq? (car w) 'task-amnesia-detected)))))
                   (test-case "stuck-detected when repeat >= 6 and coverage = 0"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0
                                                #:repeat-tool-count 6))
                     (check-true (and (pair? warnings)
                                      (for/or ([w warnings])
                                        (eq? (car w) 'stuck-detected)))))
                   (test-case "no stuck when repeat >= 6 but coverage > 0"
                     (define warnings
                       (check-rollback-triggers #:before-messages 10
                                                #:after-messages 10
                                                #:conclusion-coverage 0.1
                                                #:repeat-tool-count 6))
                     (check-false (for/or ([w warnings])
                                    (eq? (car w) 'stuck-detected))))
                   (test-case "multiple triggers fire simultaneously"
                     (define warnings
                       (check-rollback-triggers #:before-messages 100
                                                #:after-messages 10
                                                #:conclusion-coverage 0.0
                                                #:repeat-tool-count 6))
                     ;; Should have excessive-savings, amnesia-risk, task-amnesia, stuck-detected
                     (check-true (>= (length warnings) 3))))

;; ============================================================
;; check-rollback-triggers-with-actions tests
;; ============================================================

(define-test-suite triggers-with-actions-tests
                   (test-case "returns warnings and recommended-action"
                     (define-values (warnings action)
                       (check-rollback-triggers-with-actions #:before-messages 100
                                                             #:after-messages 10
                                                             #:conclusion-coverage 0.0
                                                             #:repeat-tool-count 6))
                     (check-true (pair? warnings)))
                   (test-case "no triggers yields empty warnings and #f action"
                     (define-values (warnings action)
                       (check-rollback-triggers-with-actions #:before-messages 10
                                                             #:after-messages 10
                                                             #:conclusion-coverage 0.5
                                                             #:repeat-tool-count 0))
                     (check-true (null? warnings))))

;; ============================================================
;; ws-entry->conclusion-or-self tests
;; ============================================================

(define-test-suite ws-entry->conclusion-or-self-tests
                   (test-case "returns conclusion when origin-message-ids matches"
                     (define ws-msg (make-text-message 'assistant "original content"))
                     (define msg-id-val (message-id ws-msg))
                     (define conclusion
                       (task-conclusion "concl-id"
                                        "This is the conclusion text"
                                        'fact
                                        'implementation
                                        (list msg-id-val)
                                        (current-seconds)
                                        '()
                                        '()))
                     (define result (ws-entry->conclusion-or-self ws-msg (list conclusion)))
                     ;; The result should be a replacement message (system role)
                     (check-equal? (message-role result) 'system)
                     (check-true (and (pair? (message-content result))
                                      (string-contains? (format "~a" (message-content result))
                                                        "Conclusion replaces context"))))
                   (test-case "returns original when no matching conclusion"
                     (define ws-msg (make-text-message 'assistant "original content"))
                     (define result (ws-entry->conclusion-or-self ws-msg '()))
                     (check-equal? (message-role result) 'assistant))
                   (test-case "returns original when conclusion does not match"
                     (define ws-msg (make-text-message 'assistant "original content"))
                     (define conclusion
                       (task-conclusion "concl-id"
                                        "Conclusion text"
                                        'fact
                                        'implementation
                                        (list "different-id")
                                        (current-seconds)
                                        '()
                                        '()))
                     (define result (ws-entry->conclusion-or-self ws-msg (list conclusion)))
                     (check-equal? (message-role result) 'assistant)))

;; ============================================================
;; R99a (BUG-0099): provenance-labeled working-set replacement
;; ============================================================

(define (message-text msg)
  (define parts (message-content msg))
  (if (and (pair? parts) (text-part? (car parts)))
      (text-part-text (car parts))
      ""))

(define-test-suite
 r99a-ws-provenance-replacement-tests
 (test-case "R99a: recognized fallback replacement is labeled provenance, not Conclusion"
   (define ws-msg (make-text-message 'assistant "long original file content"))
   (define fallback
     (task-conclusion "auto-m1"
                      "[Auto] Previously read file (origin: m1)"
                      'fact
                      'implementation
                      (list (message-id ws-msg))
                      (current-seconds)
                      '(auto-distilled)
                      '()))
   (define result (ws-entry->conclusion-or-self ws-msg (list fallback)))
   (check-equal? (message-role result) 'system)
   (define text (message-text result))
   (check-true (string-contains? text "[Source provenance replaces context]"))
   (check-true (string-contains? text "(unverified)"))
   (check-true (string-contains? text "[Auto] Previously read file (origin: m1)"))
   (check-false (string-contains? text "[Conclusion replaces context]")))
 (test-case "R99a: provenance-category replacement is labeled provenance"
   (define ws-msg (make-text-message 'assistant "long original file content"))
   (define prov
     (task-conclusion "p1"
                      "[Auto] provenance record"
                      'provenance
                      'implementation
                      (list (message-id ws-msg))
                      (current-seconds)
                      '(auto-distilled)
                      '()))
   (define result (ws-entry->conclusion-or-self ws-msg (list prov)))
   (define text (message-text result))
   (check-true (string-contains? text "[Source provenance replaces context]"))
   (check-false (string-contains? text "[Conclusion replaces context]")))
 (test-case "R99a: genuine insight sharing the origin wins over a fallback"
   (define ws-msg (make-text-message 'assistant "long original file content"))
   (define origin (list (message-id ws-msg)))
   (define fallback
     (task-conclusion "auto-m1"
                      "[Auto] fallback text"
                      'fact
                      'implementation
                      origin
                      (current-seconds)
                      '(auto-distilled)
                      '()))
   (define insight
     (task-conclusion "i1" "Curated insight" 'fact 'implementation origin (current-seconds) '() '()))
   ;; Either input order: the insight must win.
   (define r1 (ws-entry->conclusion-or-self ws-msg (list fallback insight)))
   (define r2 (ws-entry->conclusion-or-self ws-msg (list insight fallback)))
   (check-true (string-contains? (message-text r1) "[Conclusion replaces context] Curated insight"))
   (check-false (string-contains? (message-text r1) "provenance"))
   (check-true (string-contains? (message-text r2) "[Conclusion replaces context] Curated insight")))
 (test-case "R99b: activated writer's record replaces WS entry labeled provenance with the honest text"
   (define ws-msg (make-text-message 'assistant "long original file content"))
   (define record (car (generate-fallback-conclusions (list (message-id ws-msg)) 'implementation)))
   (check-true (provenance-kind? record))
   (check-false (string-contains? (task-conclusion-text record) "long original file content"))
   (define result (ws-entry->conclusion-or-self ws-msg (list record)))
   (define text (message-text result))
   (check-true (string-contains? text "[Source provenance replaces context]"))
   (check-true (string-contains? text "(unverified)"))
   (check-true (string-contains?
                text
                (format "Source message ~a retained as provenance; no distilled insight available."
                        (message-id ws-msg))))
   (check-false (string-contains? text "[Conclusion replaces context]"))
   (check-false (string-contains? text "long original file content")))
 (test-case "R99a: insight replacement text unchanged (existing behavior)"
   (define ws-msg (make-text-message 'assistant "long original file content"))
   (define insight
     (task-conclusion "i1"
                      "Curated insight"
                      'fact
                      'implementation
                      (list (message-id ws-msg))
                      (current-seconds)
                      '()
                      '()))
   (define result (ws-entry->conclusion-or-self ws-msg (list insight)))
   (check-equal? (message-text result) "[Conclusion replaces context] Curated insight")))

;; ============================================================
;; All tests
;; ============================================================

(define-test-suite all-state-aware-helpers-tests
                   coerce-task-state-tests
                   extract-recent-text-tests
                   state-guidance-table-tests
                   check-rollback-triggers-tests
                   triggers-with-actions-tests
                   ws-entry->conclusion-or-self-tests
                   r99a-ws-provenance-replacement-tests)

(module+ test
  (run-tests all-state-aware-helpers-tests))

(module+ main
  (run-tests all-state-aware-helpers-tests))
