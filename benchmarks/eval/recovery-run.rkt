#lang racket/base

;; benchmarks/eval/recovery-run.rkt — interruption/recovery scenario CLI
;; (v1.02.06 W2, issue #10207).
;;
;; Round-major interleaving like the W0/W1 eval CLIs: every round executes
;; all selected scenarios back-to-back so rounds observe comparable host
;; load.
;;
;; Usage:
;;   racket benchmarks/eval/recovery-run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/eval/recovery-run.rkt --tasks budget-exhaustion-resume --rounds 1
;;   racket benchmarks/eval/recovery-run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": [...]}
;;
;; meta.gates reuses the W0 prospective/unfrozen gate state with an empty
;; threshold set pinned to the v1.02.06 baseline commit; no numeric gate
;; ships in W2. The harness is fully scripted: no network, no second
;; writer, no provider replay, and spawn-count is recorded evidence
;; expected to be 0.

(require racket/cmdline
         racket/format
         racket/path
         racket/string
         json
         (only-in "coding.rkt" coding-record->jsexpr)
         (only-in "run.rkt" build-eval-meta)
         "recovery.rkt")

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
   #:program "q recovery eval"
   #:once-each ["--all" "run every recovery scenario" (set! all? #t)]
   ["--tasks" ts "comma-separated recovery scenario names" (set! tasks-arg ts)]
   ["--rounds" r "rounds per scenario, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list recovery scenario names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-recovery-scenario-ids)]
      [tasks-arg
       (for/list ([t (in-list (string-split tasks-arg ","))])
         (define sym (string->symbol (string-trim t)))
         (unless (member sym (all-recovery-scenario-ids))
           (raise-user-error 'recovery-eval "unknown recovery scenario: ~a" sym))
         sym)]
      [else (raise-user-error 'recovery-eval "specify --all or --tasks")]))

  (cond
    [list-mode?
     (for ([sc (in-list (all-recovery-scenario-ids))])
       (define scenario (lookup-recovery-scenario sc))
       (displayln (format "~a [~a/~a] — ~a"
                          sc
                          (recovery-scenario-kind scenario)
                          (recovery-scenario-expected scenario)
                          (recovery-scenario-description scenario))))]
    [else
     (define names (resolve-names))
     (displayln (format "q recovery eval: ~a scenarios x ~a rounds (round-major interleaved)"
                        (length names)
                        rounds))
     (define raw '())
     (define by-scenario (make-hash))
     ;; Round-major interleaving: outer loop rounds, inner loop scenarios.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define scenario (lookup-recovery-scenario name))
         (define record (run-recovery-scenario scenario round-idx))
         (set! raw (cons record raw))
         (hash-update! by-scenario name (lambda (old) (cons record old)) '())
         (displayln (format "  round ~a ~a: status ~a before ~a after ~a checkpoint ~a lost? ~a"
                            (add1 round-idx)
                            name
                            (hash-ref record 'status)
                            (hash-ref record 'termination-before)
                            (hash-ref record 'termination-after)
                            (hash-ref record 'checkpoint-source)
                            (hash-ref record 'progress-lost?)))))
     (define aggregates
       (for/list ([name (in-list names)])
         (hash-ref (aggregate-recovery (reverse (hash-ref by-scenario name))) name)))
     (displayln "\n=== Recovery eval summary (aggregate over rounds) ===")
     (for ([a (in-list aggregates)])
       (displayln
        (format "~a: rounds ~a red-rounds ~a all-green? ~a all-terminated? ~a progress-lost-rounds ~a"
                (hash-ref a 'scenario-id)
                (hash-ref a 'rounds)
                (hash-ref a 'red-rounds)
                (hash-ref a 'all-green?)
                (hash-ref a 'all-terminated?)
                (hash-ref a 'progress-lost-rounds))))
     (displayln "")
     (when out-file
       (define doc
         (hasheq 'meta
                 (build-eval-meta repo-dir)
                 'rounds
                 rounds
                 'raw
                 (map recovery-record->jsexpr (reverse raw))
                 'aggregate
                 (map recovery-record->jsexpr aggregates)))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
