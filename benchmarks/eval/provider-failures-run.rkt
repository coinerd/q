#lang racket/base

;; benchmarks/eval/provider-failures-run.rkt — compound provider-failure
;; scenario CLI (v1.02.06 W3, issue #10208).
;;
;; Round-major interleaving like the W0/W1/W2 eval CLIs: every round
;; executes all selected scenarios back-to-back so rounds observe comparable
;; host load.
;;
;; Usage:
;;   racket benchmarks/eval/provider-failures-run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/eval/provider-failures-run.rkt --tasks persistent-quota-campaign-budget --rounds 1
;;   racket benchmarks/eval/provider-failures-run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": [...]}
;;
;; meta.gates reuses the W0 prospective/unfrozen gate state with an empty
;; threshold set pinned to the v1.02.06 baseline commit; no numeric gate
;; ships in W3. The harness is fully scripted: no network, no second
;; writer, no provider replay, and spawn-count is recorded evidence
;; expected to be 0.

(require racket/cmdline
         racket/path
         racket/string
         json
         (only-in "run.rkt" build-eval-meta)
         "provider-failures.rkt")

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
   #:program "q provider-failure eval"
   #:once-each ["--all" "run every provider-failure scenario" (set! all? #t)]
   ["--tasks" ts "comma-separated provider-failure scenario names" (set! tasks-arg ts)]
   ["--rounds" r "rounds per scenario, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list provider-failure scenario names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-provider-failure-scenario-ids)]
      [tasks-arg
       (for/list ([t (in-list (string-split tasks-arg ","))])
         (define sym (string->symbol (string-trim t)))
         (unless (member sym (all-provider-failure-scenario-ids))
           (raise-user-error 'provider-failure-eval "unknown provider-failure scenario: ~a" sym))
         sym)]
      [else (raise-user-error 'provider-failure-eval "specify --all or --tasks")]))

  (cond
    [list-mode?
     (for ([sc (in-list (all-provider-failure-scenario-ids))])
       (define scenario (lookup-provider-failure-scenario sc))
       (displayln (format "~a [~a/~a] — ~a"
                          sc
                          (provider-failure-scenario-kind scenario)
                          (provider-failure-scenario-expected scenario)
                          (provider-failure-scenario-description scenario))))]
    [else
     (define names (resolve-names))
     (displayln (format "q provider-failure eval: ~a scenarios x ~a rounds (round-major interleaved)"
                        (length names)
                        rounds))
     (define raw '())
     (define by-scenario (make-hash))
     ;; Round-major interleaving: outer loop rounds, inner loop scenarios.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define scenario (lookup-provider-failure-scenario name))
         (define record (run-provider-failure-scenario scenario round-idx))
         (set! raw (cons record raw))
         (hash-update! by-scenario name (lambda (old) (cons record old)) '())
         (displayln (format "  round ~a ~a: status ~a outcome ~a attempts ~a retries ~a red? ~a"
                            (add1 round-idx)
                            name
                            (hash-ref record 'status)
                            (hash-ref record 'final-outcome)
                            (hash-ref record 'attempts)
                            (hash-ref record 'retry-count)
                            (hash-ref record 'invariant-violation?)))))
     (define aggregates
       (for/list ([name (in-list names)])
         (hash-ref (aggregate-provider-failures (reverse (hash-ref by-scenario name))) name)))
     (displayln "\n=== Provider-failure eval summary (aggregate over rounds) ===")
     (for ([a (in-list aggregates)])
       (displayln
        (format "~a: rounds ~a red-rounds ~a inconclusive ~a all-green? ~a attempts ~a..~a final ~a"
                (hash-ref a 'scenario-id)
                (hash-ref a 'rounds)
                (hash-ref a 'red-rounds)
                (hash-ref a 'inconclusive-rounds)
                (hash-ref a 'all-green?)
                (hash-ref a 'attempts-min)
                (hash-ref a 'attempts-max)
                (hash-ref a 'final-outcomes))))
     (displayln "")
     (when out-file
       (define doc
         (hasheq 'meta
                 (build-eval-meta repo-dir)
                 'rounds
                 rounds
                 'raw
                 (map provider-failure-record->jsexpr (reverse raw))
                 'aggregate
                 (map provider-failure-record->jsexpr aggregates)))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
