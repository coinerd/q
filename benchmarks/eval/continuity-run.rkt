#lang racket/base

;; benchmarks/eval/continuity-run.rkt — deterministic continuity evaluation
;; CLI (v1.02.08 W0, issue #10217).
;;
;; Round-major interleaving like the W0/W1 CLIs: every round executes all
;; selected workloads back-to-back so rounds observe comparable host load.
;;
;; Usage:
;;   racket benchmarks/eval/continuity-run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/eval/continuity-run.rkt --workloads cont-compaction-midtask --rounds 1
;;   racket benchmarks/eval/continuity-run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": [...]}
;;
;; meta.gates reuses the prospective/unfrozen gate state with an empty
;; threshold set pinned to the qualified baseline commit; no numeric gate
;; ships in W0 (G31+ freeze only after baseline review). Evidence class is
;; deterministic-fixture (model-id "scripted-deterministic"); controlled
;; real-model results are a separate artifact family and never enter this
;; envelope.

(require racket/cmdline
         racket/format
         racket/path
         racket/string
         json
         (only-in "run.rkt" build-eval-meta)
         "continuity.rkt")

;; ------------------------------------------------------------
;; Main
;; ------------------------------------------------------------

(module+ main
  (define repo-dir (path->directory-path (simple-form-path (current-directory))))
  (define workloads-arg #f)
  (define all? #f)
  (define rounds 5)
  (define out-file #f)
  (define list-mode? #f)

  (command-line
   #:program "q continuity eval"
   #:once-each ["--all" "run every continuity workload" (set! all? #t)]
   ["--workloads" ts "comma-separated continuity workload names" (set! workloads-arg ts)]
   ["--rounds" r "rounds per workload, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list continuity workload names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-continuity-workload-ids)]
      [workloads-arg
       (for/list ([t (in-list (string-split workloads-arg ","))])
         (string->symbol (string-trim t)))]
      [else (raise-user-error 'continuity-eval "specify --all or --workloads")]))

  (cond
    [list-mode?
     (for ([w (in-list (all-continuity-workload-ids))])
       (define workload (lookup-continuity-workload w))
       (displayln (format "~a [~a] — predicates ~a"
                          w
                          (continuity-workload-boundary workload)
                          (continuity-workload-predicates workload))))]
    [else
     (define names (resolve-names))
     (displayln (format "q continuity eval: ~a workloads x ~a rounds (round-major interleaved)"
                        (length names)
                        rounds))
     (define raw '())
     (define by-workload (make-hash))
     ;; Round-major interleaving: outer loop rounds, inner loop workloads.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define workload (lookup-continuity-workload name))
         (define record (run-continuity-workload workload round-idx))
         (set! raw (cons record raw))
         (hash-update! by-workload name (lambda (old) (cons record old)) '())
         (displayln (format "  round ~a ~a: retention ~a/~a repeated ~a stale-current ~a reds ~a"
                            (add1 round-idx)
                            name
                            (hash-ref record 'annotation-hits)
                            (hash-ref record 'annotation-count)
                            (hash-ref record 'repeated-work-count)
                            (if (hash-ref record 'stale-evidence-current? #f) "yes" "no")
                            (length (hash-ref record 'red-reasons '()))))))
     (define aggregates
       (for/list ([name (in-list names)])
         (hash-ref (aggregate-continuity (reverse (hash-ref by-workload name))) name)))
     (displayln "\n=== Continuity eval summary (aggregate over rounds) ===")
     (for ([a (in-list aggregates)])
       (displayln
        (format
         "~a: rounds ~a red-rounds ~a retention-min ~a repeated ~a stale-violations ~a ctx-tokens ~a"
         (hash-ref a 'workload-id)
         (hash-ref a 'rounds)
         (hash-ref a 'red-rounds)
         (hash-ref a 'retention-rate-min)
         (hash-ref a 'repeated-work-total)
         (hash-ref a 'stale-evidence-violations)
         (hash-ref a 'context-tokens-est-total))))
     (displayln "")
     (when out-file
       (define meta
         (hash-set (build-eval-meta repo-dir)
                   'evidence-class
                   (symbol->string evidence-class-deterministic)))
       (define doc
         (hasheq 'meta
                 meta
                 'rounds
                 rounds
                 'raw
                 (map continuity-record->jsexpr (reverse raw))
                 'aggregate
                 (map continuity-record->jsexpr aggregates)))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
