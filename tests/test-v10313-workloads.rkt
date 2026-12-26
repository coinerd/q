#lang racket

;; @covers benchmarks/eval/v10313-workloads.rkt
;; @covers benchmarks/eval/coding.rkt
;; @covers benchmarks/eval/behavioral-oracle.rkt
;; @speed fast
;; @suite default
;; @boundary unit

(require rackunit
         racket/file
         racket/path
         "../benchmarks/eval/v10313-workloads.rkt"
         (only-in "../benchmarks/eval/coding.rkt"
                  coding-task?
                  coding-task-id
                  lookup-coding-task
                  task-check-results))

(define (apply-turns! dir turns)
  (make-directory* dir)
  (for ([t (in-list turns)])
    (define p (build-path dir (car t)))
    (make-directory* (path-only p))
    (with-output-to-file p (lambda () (display (cadr t))) #:exists 'replace)))

(define (fresh-dir suffix)
  (define p
    (build-path (find-system-path 'temp-dir) (format "q-v10313-wl-~a-~a" suffix (random 1000000000))))
  (make-directory* p)
  p)

(define (verdicts id dir)
  (define task (lookup-coding-task id))
  (check-true (and (coding-task? task) (eq? (coding-task-id task) id)))
  (task-check-results task dir))

(test-case "all four workloads register with independent multi-subgoal oracles"
  (for ([id (in-list v10313-task-names)])
    (define dir (fresh-dir (symbol->string id)))
    (apply-turns! dir (v10313-seeded-turns id))
    (define seeded (verdicts id dir))
    (check-equal? (length seeded) (length (v10313-subgoal-labels id)))
    (check-true (for/or ([r (in-list seeded)])
                  (eq? (hash-ref r 'result) 'fail))))
  (check-equal? (length v10313-task-names) 4))

(test-case "valid alternatives pass all oracle subgoals"
  (for ([id (in-list v10313-task-names)])
    (for ([alt (in-list (v10313-valid-alternatives id))])
      (define dir (fresh-dir "valid"))
      (apply-turns! dir (cdr alt))
      (define results (verdicts id dir))
      (check-true (andmap (lambda (r) (eq? (hash-ref r 'result) 'pass)) results)
                  (format "~a / ~a" id (car alt))))))

(test-case "negative controls fail at least one subgoal without masking others"
  (for ([id (in-list v10313-task-names)])
    (for ([control (in-list (v10313-negative-controls id))])
      (define dir (fresh-dir "neg"))
      (apply-turns! dir (cdr control))
      (define results (verdicts id dir))
      (check-equal? (length results) (length (v10313-subgoal-labels id)))
      (check-true (for/or ([r (in-list results)])
                    (eq? (hash-ref r 'result) 'fail))
                  (format "~a / ~a" id (car control)))
      (check-true (for/or ([r (in-list results)])
                    (eq? (hash-ref r 'result) 'pass))
                  (format "independence ~a / ~a" id (car control))))))

(test-case "v1.03.11 oracle and task registry remain unchanged"
  (check-equal? (lookup-coding-task 'unknown-task) #f)
  (check-equal? (length (v10313-subgoal-labels 'unknown-task)) 0))
