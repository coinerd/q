#lang racket/base

;; benchmarks/eval/v10311-check.rkt — workload-specific trusted completion
;; check used by the v1.03.11 campaign driver. It is an executable wrapper
;; around the independent behavioral oracle: exit 0 only when every oracle
;; verdict for the declared workload passes against the current directory.

(require racket/cmdline
         "behavioral-oracle.rkt")

(provide main)

(define (main)
  (define task
    (command-line #:program "q-v10311-check" #:args (task-name) (string->symbol task-name)))
  (define results (behavioral-results task (current-directory)))
  (define ok?
    (and (pair? results)
         (for/and ([r (in-list results)])
           (eq? (hash-ref r 'result 'unavailable) 'pass))))
  (exit (if ok? 0 1)))

(module+ main
  (main))
