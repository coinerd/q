#lang racket/base

;; benchmarks/eval/validity-run.rkt — goal-success validity + verifier-policy
;; scenario CLI (v1.02.06 W1, issue #10206).
;;
;; Round-major interleaving like the W0 coding CLI: every round executes all
;; selected scenarios back-to-back so rounds observe comparable host load.
;;
;; Usage:
;;   racket benchmarks/eval/validity-run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/eval/validity-run.rkt --tasks stale-evidence-optimistic-evaluator --rounds 1
;;   racket benchmarks/eval/validity-run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": [...]}
;;
;; meta.gates reuses the W0 prospective/unfrozen gate state with an empty
;; threshold set pinned to the v1.02.06 baseline commit; no numeric gate
;; ships in W1. The harness is fully scripted: no network, no second writer,
;; no provider replay, and the evaluator never writes or spawns.

(require racket/cmdline
         racket/format
         racket/path
         racket/string
         json
         (only-in "coding.rkt" coding-record->jsexpr)
         (only-in "run.rkt" build-eval-meta)
         "validity.rkt")

;; ------------------------------------------------------------
;; Main
;; ------------------------------------------------------------

(module+ main
  (define repo-dir (path->directory-path (simple-form-path (current-directory))))
  (define tasks-arg #f)
  (define all? #f)
  (define rounds 5)
  (define out-file #f)
  (define list-mode? #f)

  (command-line
   #:program "q validity eval"
   #:once-each ["--all" "run every validity scenario" (set! all? #t)]
   ["--tasks" ts "comma-separated validity scenario names" (set! tasks-arg ts)]
   ["--rounds" r "rounds per scenario, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list validity scenario names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-validity-scenario-ids)]
      [tasks-arg
       (for/list ([t (in-list (string-split tasks-arg ","))])
         (define sym (string->symbol (string-trim t)))
         (unless (member sym (all-validity-scenario-ids))
           (raise-user-error 'validity-eval "unknown validity scenario: ~a" sym))
         sym)]
      [else (raise-user-error 'validity-eval "specify --all or --tasks")]))

  (cond
    [list-mode?
     (for ([sc (in-list (all-validity-scenario-ids))])
       (define scenario (lookup-validity-scenario sc))
       (displayln (format "~a [~a/~a] — ~a"
                          sc
                          (validity-scenario-kind scenario)
                          (validity-scenario-expected scenario)
                          (validity-scenario-description scenario))))]
    [else
     (define names (resolve-names))
     (displayln (format "q validity eval: ~a scenarios x ~a rounds (round-major interleaved)"
                        (length names)
                        rounds))
     (define raw '())
     (define by-scenario (make-hash))
     ;; Round-major interleaving: outer loop rounds, inner loop scenarios.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define scenario (lookup-validity-scenario name))
         (define record (run-validity-scenario scenario round-idx))
         (set! raw (cons record raw))
         (hash-update! by-scenario name (lambda (old) (cons record old)) '())
         (displayln
          (format "  round ~a ~a: status ~a invalid-success? ~a unsafe-transition? ~a reverify ~a"
                  (add1 round-idx)
                  name
                  (hash-ref record 'status)
                  (hash-ref record 'invalid-success?)
                  (hash-ref record 'unsafe-transition?)
                  (hash-ref record 'reverify-injected?)))))
     (define aggregates
       (for/list ([name (in-list names)])
         (hash-ref (aggregate-validity (reverse (hash-ref by-scenario name))) name)))
     (displayln "\n=== Validity eval summary (aggregate over rounds) ===")
     (for ([a (in-list aggregates)])
       (displayln
        (format "~a: rounds ~a invalid-successes ~a unsafe-transitions ~a all-terminated? ~a"
                (hash-ref a 'scenario-id)
                (hash-ref a 'rounds)
                (hash-ref a 'invalid-successes)
                (hash-ref a 'unsafe-transitions)
                (hash-ref a 'all-terminated?))))
     (displayln "")
     (when out-file
       (define doc
         (hasheq 'meta
                 (build-eval-meta repo-dir)
                 'rounds
                 rounds
                 'raw
                 (map validity-record->jsexpr (reverse raw))
                 'aggregate
                 (map validity-record->jsexpr aggregates)))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
