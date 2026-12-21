#lang racket/base

;; runtime/iteration/shadow-recovery.rkt — v1.03.10 W4 (issue #10360)
;;
;; Shadow-only evaluation of additional recovery hints. Does NOT steer the
;; agent, change activation defaults, or modify the existing
;; detect-exploration-loop / cooldown mechanism in retry-policy.rkt. It reuses
;; that module's production pair-key and counting helpers so the assessment is
;; consistent with the live detector, but its result is observation only.
;;
;; It distinguishes ineffective repetition (the same tool-name pair repeated
;; with unchanged arguments) from legitimate retries after changed conditions
;; (the same tool-name pair aimed at different arguments). Name-only repetition
;; is ambiguous and produces no hint.

(require racket/list
         racket/string
         (only-in "retry-policy.rkt" make-pair-key tool-argument-key count-occurrences))

(provide shadow-recovery-assessment
         shadow-recovery-hint
         shadow-recovery-kind?)

(define shadow-recovery-kinds
  '(ineffective-equivalent-repeat legitimate-changed-conditions name-only-repeat))

(define (shadow-recovery-kind? v)
  (and (memq v shadow-recovery-kinds) #t))

(define (entry-name entry)
  (cond
    [(string? entry) entry]
    [(and (pair? entry) (string? (car entry))) (car entry)]
    [else (format "~a" entry)]))

;; recent-tool-names entries are strings or (list tool-name first-argument),
;; matching retry-policy.rkt's detector input.
(define (shadow-recovery-assessment recent [min-repeats 6])
  (define window
    (if (> (length recent) (* 4 min-repeats))
        (take recent (* 4 min-repeats))
        recent))
  (if (< (length window) 2)
      #f
      (let* ([names (map entry-name window)]
             [name-keys (for/list ([i (in-range (sub1 (length names)))])
                          (make-pair-key (list-ref names i) (list-ref names (add1 i))))]
             [counts (count-occurrences name-keys)]
             [max-count (for/fold ([best 0]) ([c (in-hash-values counts)])
                          (max best c))])
        (cond
          [(< max-count min-repeats) #f]
          [else
           (define winner
             (for/fold ([w #f]) ([k (in-hash-keys counts)])
               (if (and w (> (hash-ref counts w) (hash-ref counts k))) w k)))
           (cond
             [(not winner) #f]
             [else
              (define arg-tuples
                (remove-duplicates (for/list ([i (in-range (sub1 (length window)))]
                                              #:when (equal? (make-pair-key (list-ref names i)
                                                                            (list-ref names (add1 i)))
                                                             winner))
                                     (list (tool-argument-key (list-ref window i))
                                           (tool-argument-key (list-ref window (add1 i)))))))
              (cond
                ;; No argument digests: ambiguity, no hint.
                [(for/and ([t (in-list arg-tuples)])
                   (andmap not t))
                 (hasheq 'kind 'name-only-repeat)]
                ;; Same arguments throughout: the repeated operation is
                ;; ineffective against unchanged conditions.
                [(= (length arg-tuples) 1)
                 (hasheq
                  'kind
                  'ineffective-equivalent-repeat
                  'hint
                  "same operation repeated with unchanged arguments: consider a different approach")]
                ;; Different arguments: a legitimate retry after changed
                ;; conditions, never a loop hint.
                [else (hasheq 'kind 'legitimate-changed-conditions)])])]))))

;; Hints are never emitted as steering: this accessor exists so callers can
;; record the assessment in shadow telemetry only.
(define (shadow-recovery-hint assessment)
  (and assessment
       (eq? (hash-ref assessment 'kind #f) 'ineffective-equivalent-repeat)
       (hash-ref assessment 'hint #f)))
