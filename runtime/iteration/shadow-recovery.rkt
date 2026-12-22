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
(define (shadow-recovery-assessment recent [min-repeats 6] [conditions #f])
  (define window
    (if (> (length recent) (* 4 min-repeats))
        (take recent (* 4 min-repeats))
        recent))
  ;; Optional condition signals are aligned with the window entries. When
  ;; relevant conditions changed, identical arguments are not proof of an
  ;; ineffective retry; the assessment stays legitimate with no hint.
  (define relevant-conditions
    (and (list? conditions)
         (>= (length conditions) (length window))
         (take conditions (length window))))
  (define conditions-changed?
    (and relevant-conditions (> (length (remove-duplicates relevant-conditions)) 1)))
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
           ;; Deterministic tie-break: highest count wins; exact ties go to
           ;; the lexicographically smallest pair key, never to hash order.
           (define (key<? a b)
             (string<? (format "~a" a) (format "~a" b)))
           (define winner
             (for/fold ([w #f]) ([k (in-hash-keys counts)])
               (cond
                 [(not w) k]
                 [else
                  (define w-count (hash-ref counts w))
                  (define k-count (hash-ref counts k))
                  (cond
                    [(> k-count w-count) k]
                    [(and (= k-count w-count) (key<? k w)) k]
                    [else w])])))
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
                ;; Changed conditions override argument equality: identical
                ;; arguments alone are not evidence of an ineffective retry.
                [conditions-changed? (hasheq 'kind 'legitimate-changed-conditions)]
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
