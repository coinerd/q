#lang racket/base

;; runtime/context-assembly/state-aware-helpers.rkt
;; W6 v0.99.35: Pure helpers extracted from state-aware-builder.rkt
;;
;; These functions perform pure computation — no I/O, no parameter mutation,
;; no event emission, no logging. They can be tested without runtime setup.
;;
;; STABILITY: evolving

(require racket/list
         racket/string
         (only-in "../../util/content/content-parts.rkt" make-text-part text-part? text-part-text)
         (only-in "../../util/message/message.rkt"
                  message?
                  message-id
                  message-content
                  message-role
                  make-message)
         (only-in "task-conclusion.rkt"
                  task-conclusion?
                  task-conclusion-text
                  task-conclusion-origin-message-ids
                  ;; R99a: shared frozen recognizer + provenance classification
                  provenance-kind?)
         (only-in "../../util/fsm/fsm.rkt" fsm-state? fsm-state-name)
         (only-in "rollback-actions.rkt"
                  warnings->actions
                  select-highest-priority-action
                  detect-rollback-plan*
                  rollback-plan
                  rollback-plan?
                  rollback-plan-warnings
                  rollback-plan-recommended-action
                  rollback-state
                  rollback-state-warning-count
                  current-rollback-state))

(provide coerce-task-state
         extract-recent-text
         check-rollback-triggers
         check-rollback-triggers-with-actions
         detect-rollback-plan
         detect-rollback-plan/state
         ws-entry->conclusion-or-self
         state-guidance-table)

;; ============================================================
;; State coercion (pure)
;; ============================================================

;; Converts task-state (symbol, fsm-state struct, or #f) to a bare symbol or #f.
(define (coerce-task-state ts)
  (cond
    [(not ts) #f]
    [(symbol? ts) ts]
    [(fsm-state? ts) (fsm-state-name ts)]
    [else #f]))

;; ============================================================
;; Recent text extraction (pure)
;; ============================================================

;; Takes a list of messages and count N, returns concatenated text of the last N
;; assistant/user messages truncated to 200 chars. Returns #f if no text found.
(define (extract-recent-text messages n)
  (when (negative? n)
    (raise-argument-error 'extract-recent-text "exact-nonnegative-integer?" n))
  (if (zero? n)
      #f
      (let ()
        (define (recent-message-text m)
          (define content-parts (message-content m))
          (for/fold ([acc ""])
                    ([part (in-list (if (list? content-parts)
                                        content-parts
                                        '()))])
            (if (text-part? part)
                (string-append acc (if (string=? acc "") "" " ") (text-part-text part))
                acc)))
        ;; v1.02.05 W1: keep only the last N assistant/user message values
        ;; while scanning. The previous implementation materialised text for
        ;; every assistant/user message before taking the tail, which made
        ;; every incremental assembly pay for the whole history. The bounded
        ;; queue still walks the history (cheap role checks) but only
        ;; materialises text for the selected tail, preserving the original
        ;; newest-first join order.
        ;; acc is oldest-first; append the new message and drop the oldest
        ;; once the bounded window is full.
        (define selected-tail
          (for/fold ([acc '()]
                     [count 0]
                     #:result acc)
                    ([m (in-list messages)]
                     #:when (and (message? m) (memq (message-role m) '(assistant user))))
            (if (< count n)
                (values (append acc (list m)) (add1 count))
                (values (append (cdr acc) (list m)) count))))
        ;; The original implementation took the tail from (reverse messages),
        ;; so the joined text is newest-first. Reverse the oldest-first queue
        ;; here to preserve that exact provider-visible ordering.
        (define recent (map recent-message-text (reverse selected-tail)))
        (define joined (string-join (filter (lambda (s) (> (string-length s) 0)) recent) ". "))
        (if (> (string-length joined) 0)
            (substring joined 0 (min (string-length joined) 200))
            #f))))

;; ============================================================
;; State guidance table (pure constant)
;; ============================================================

;; State-specific guidance strings (action-oriented instructions)
(define state-guidance-table
  (hasheq 'idle
          "Awaiting instructions."
          'exploration
          (string-append "Focus on reading and understanding the codebase. "
                         "Record key findings with record_conclusion before moving on.")
          'planning
          (string-append "Break down the task into steps. "
                         "Save your plan as conclusions with record_conclusion.")
          'implementation
          (string-append "Focus on editing files. "
                         "Record key decisions with record_conclusion. "
                         "Prefer existing conclusions over re-reading files.")
          'verification
          (string-append "Run tests and verify correctness. "
                         "Record test results as conclusions with record_conclusion.")
          'debugging
          (string-append "Focus on error-related files. "
                         "Save error analysis as conclusions with record_conclusion.")))

;; ============================================================
;; Rollback trigger checks (pure)
;; ============================================================

;; Returns a list of warning tuples: (trigger-type message).
;; Triggers are observational — callers decide what to do.
(define (check-rollback-triggers #:before-messages before-messages
                                 #:after-messages after-messages
                                 #:conclusion-coverage conclusion-coverage
                                 #:repeat-tool-count repeat-tool-count)
  (define warnings
    (reverse
     (for/fold ([acc '()])
               ([trigger
                 (in-list
                  ;; Trigger 1: Excessive savings (>50% messages cut)
                  (list (and (and (> before-messages 0)
                                  (> after-messages 0)
                                  (< after-messages (* before-messages 0.50)))
                             (list 'excessive-savings
                                   (format "Context reduced by >50%: ~a → ~a messages"
                                           before-messages
                                           after-messages)))
                        ;; Trigger 2: Low conclusion coverage (amnesia risk)
                        (and (< conclusion-coverage 0.20)
                             (list 'amnesia-risk
                                   (format "Conclusion coverage too low: ~a" conclusion-coverage)))
                        ;; Trigger 3: Repeated tool calls (same file re-read > 2x)
                        (and (> repeat-tool-count 2)
                             (list 'task-amnesia-detected
                                   (format "Repeated tool calls detected: ~a re-reads"
                                           repeat-tool-count)))
                        ;; Trigger 4 — Stuck detection (>=6 tool calls, 0 conclusions)
                        (and (>= repeat-tool-count 6)
                             (= conclusion-coverage 0)
                             (list 'stuck-detected
                                   (format "stuck: ~a tool calls without recording conclusions"
                                           repeat-tool-count)))))])
       (if trigger
           (cons trigger acc)
           acc))))
  warnings)

;; Returns (values warnings recommended-action) where recommended-action
;; is the highest-priority rollback-action or #f.
(define (check-rollback-triggers-with-actions #:before-messages before-messages
                                              #:after-messages after-messages
                                              #:conclusion-coverage conclusion-coverage
                                              #:repeat-tool-count repeat-tool-count)
  (define warnings
    (check-rollback-triggers #:before-messages before-messages
                             #:after-messages after-messages
                             #:conclusion-coverage conclusion-coverage
                             #:repeat-tool-count repeat-tool-count))
  ;; Pass full (symbol . string) pairs to warnings->actions for symbol-based matching.
  (define actions (warnings->actions warnings))
  (define recommended (select-highest-priority-action actions))
  (values warnings recommended))

;; ============================================================
;; Pure rollback plan detection (Phase 3 extraction)
;; ============================================================

;; detect-rollback-plan: pure trigger evaluation that returns a rollback-plan
;; or #f if no triggers fire. Does NOT mutate any parameter.
;; The caller (execute-rollback-plan!) handles the counter side effects.
;;
;; NOTE: This reads the warning count from current-rollback-state.
;; Prefer detect-rollback-plan/state for genuinely pure usage.
(define (detect-rollback-plan #:before-messages before-messages
                              #:after-messages after-messages
                              #:conclusion-coverage conclusion-coverage
                              #:repeat-tool-count repeat-tool-count)
  (define warnings
    (check-rollback-triggers #:before-messages before-messages
                             #:after-messages after-messages
                             #:conclusion-coverage conclusion-coverage
                             #:repeat-tool-count repeat-tool-count))
  (if (null? warnings)
      #f
      (detect-rollback-plan* warnings (rollback-state-warning-count (current-rollback-state)))))

;; detect-rollback-plan/state: GENUINELY PURE detection.
;; Takes explicit rollback-state instead of reading from current-rollback-state.
;; All inputs are explicit arguments — no hidden parameter reads.
(define (detect-rollback-plan/state state
                                    #:before-messages before-messages
                                    #:after-messages after-messages
                                    #:conclusion-coverage conclusion-coverage
                                    #:repeat-tool-count repeat-count)
  (define warnings
    (check-rollback-triggers #:before-messages before-messages
                             #:after-messages after-messages
                             #:conclusion-coverage conclusion-coverage
                             #:repeat-tool-count repeat-count))
  (if (null? warnings)
      #f
      (detect-rollback-plan* warnings (rollback-state-warning-count state))))

;; ============================================================
;; Conclusion-first working-set replacement (pure)
;; ============================================================

;; If a conclusion references this message's ID via origin-message-ids,
;; returns a compact replacement message with conclusion text.
;; Otherwise returns the original message unchanged.
;;
;; R99a: provenance-kind conclusions (recognized legacy deterministic
;; fallbacks and future internal 'provenance records) are labeled UNVERIFIED
;; provenance — never "[Conclusion]". When multiple conclusions cover the
;; same origin, a genuine insight wins over a provenance-kind record;
;; ties keep deterministic input order.
(define (ws-entry->conclusion-or-self ws-msg conclusions)
  (define msg-id-val (message-id ws-msg))
  (define (origin-matches? c)
    (define oids (task-conclusion-origin-message-ids c))
    (and (pair? oids) (ormap (lambda (oid) (equal? msg-id-val oid)) oids)))
  (define matching-insight
    (for/first ([c (in-list conclusions)]
                #:when (and (task-conclusion? c) (origin-matches? c) (not (provenance-kind? c))))
      c))
  (define matching-provenance
    (for/first ([c (in-list conclusions)]
                #:when (and (task-conclusion? c) (origin-matches? c) (provenance-kind? c)))
      c))
  (cond
    [matching-insight
     (make-message (message-id ws-msg)
                   #f
                   'system
                   'system-instruction
                   (list (make-text-part (format "[Conclusion replaces context] ~a"
                                                 (task-conclusion-text matching-insight))))
                   (current-seconds)
                   (hasheq))]
    [matching-provenance
     (make-message
      (message-id ws-msg)
      #f
      'system
      'system-instruction
      (list (make-text-part (format "[Source provenance replaces context] (unverified) ~a"
                                    (task-conclusion-text matching-provenance))))
      (current-seconds)
      (hasheq))]
    [else ws-msg]))
