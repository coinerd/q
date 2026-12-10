#lang racket/base

;; benchmarks/eval/run.rkt — coding-eval CLI (v1.02.06 W0, issue #10205).
;;
;; Round-major paired interleaving: every round executes all selected tasks
;; back-to-back so rounds of the same task observe comparable host load.
;;
;; Usage:
;;   racket benchmarks/eval/run.rkt --all --rounds 2 --out results.json
;;   racket benchmarks/eval/run.rkt --tasks bug-fix,feature --rounds 1
;;   racket benchmarks/eval/run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": {...}}
;;
;; meta.gates records the prospective/unfrozen gate state with an empty
;; threshold set pinned to the v1.02.06 baseline commit; no numeric gate
;; ships in W0. The harness uses the scripted provider only: provider-wait
;; is the scripted boundary measure, not network latency, and there is no
;; default network use.

(require racket/cmdline
         racket/date
         racket/future
         racket/path
         racket/string
         json
         "coding.rkt")

;; Qualified baseline commit the prospective gates are pinned to: the
;; v1.02.06 release (the v1.02.07 characterization baseline; v1.02.05
;; b8ad4f313... remains the historical anchor).
(define eval-baseline-commit "f101c4afeda71387ff95f7b7033901e69a1e4c32")

;; ------------------------------------------------------------
;; Gate + environment metadata
;; ------------------------------------------------------------

;; Gates are prospective in W0: recorded state, no frozen thresholds.
(define (prospective-gates)
  (hasheq 'state
          "prospective"
          'frozen?
          #f
          'thresholds
          (hasheq)
          'baseline-commit
          eval-baseline-commit))

(define (git-head-safe dir)
  (with-handlers ([exn:fail? (lambda (_) "unknown")])
    (define git (find-executable-path "git"))
    (unless git
      (error 'git-head-safe "git not found"))
    (define-values (p stdout stdin stderr)
      (subprocess #f #f #f git "-C" (path->string dir) "rev-parse" "HEAD"))
    (define line (read-line stdout))
    (close-output-port stdin)
    (close-input-port stdout)
    (close-input-port stderr)
    (subprocess-wait p)
    (if (eof-object? line)
        "unknown"
        (string-trim line))))

(define (build-eval-meta repo-dir)
  (hasheq 'racket-version
          (version)
          'commit
          (git-head-safe repo-dir)
          'timestamp
          (date->string (current-date) #t)
          'processor-count
          (processor-count)
          'gates
          (prospective-gates)))

(provide eval-baseline-commit
         prospective-gates
         build-eval-meta)

;; ------------------------------------------------------------
;; Main
;; ------------------------------------------------------------

(module+ main
  (define repo-dir (path->directory-path (simple-form-path (current-directory))))
  (define tasks-arg #f)
  (define all? #f)
  (define rounds 2)
  (define out-file #f)
  (define list-mode? #f)

  (command-line
   #:program "q coding eval"
   #:once-each ["--all" "run every coding task" (set! all? #t)]
   ["--tasks" ts "comma-separated coding task names" (set! tasks-arg ts)]
   ["--rounds" r "rounds per task, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list coding task names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-coding-task-names)]
      [tasks-arg
       (for/list ([t (in-list (string-split tasks-arg ","))])
         (define sym (string->symbol (string-trim t)))
         (unless (member sym (all-coding-task-names))
           (raise-user-error 'coding-eval "unknown coding task: ~a" sym))
         sym)]
      [else (raise-user-error 'coding-eval "specify --all or --tasks")]))

  (cond
    [list-mode?
     (for ([name (in-list (all-coding-task-names))])
       (define task (lookup-coding-task name))
       (displayln (format "~a — ~a" name (coding-task-description task))))]
    [else
     (define names (resolve-names))
     (displayln
      (format "q coding eval: ~a tasks x ~a rounds (round-major interleaved)" (length names) rounds))
     (define raw '())
     (define by-task (make-hash))
     ;; Round-major paired interleaving: outer loop rounds, inner loop tasks.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define task (lookup-coding-task name))
         (define record (run-coding-task task round-idx))
         (set! raw (cons record raw))
         (hash-update! by-task name (lambda (old) (cons record old)) '())
         (displayln (format "  round ~a ~a: wall ~ams status ~a verified ~a"
                            (add1 round-idx)
                            name
                            (hash-ref record 'wall-ms)
                            (hash-ref record 'status)
                            (hash-ref record 'verified-completion?)))))
     (define aggregates
       (for/hash ([name (in-list names)])
         (values name (aggregate-coding-task (reverse (hash-ref by-task name))))))
     (displayln "\n=== Coding eval summary (aggregate over rounds) ===")
     (for ([name (in-list names)])
       (define a (hash-ref aggregates name))
       (displayln (format "~a: verified ~a/~a all-ok? ~a"
                          name
                          (hash-ref a 'verified-completions)
                          (hash-ref a 'rounds)
                          (hash-ref a 'all-ok?))))
     (displayln "")
     (when out-file
       (define doc
         (hasheq 'meta
                 (build-eval-meta repo-dir)
                 'rounds
                 rounds
                 'raw
                 (map coding-record->jsexpr (reverse raw))
                 'aggregate
                 (make-immutable-hash (hash-map aggregates
                                                (lambda (k v) (cons k (coding-record->jsexpr v)))))))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
