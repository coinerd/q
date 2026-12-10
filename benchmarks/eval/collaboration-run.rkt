#lang racket/base

;; benchmarks/eval/collaboration-run.rkt — deterministic collaboration
;; evaluation CLI (v1.02.07 W0, issue #10211).
;;
;; Round-major interleaving like the W0/W1 CLIs: every round executes all
;; selected scenarios back-to-back so rounds observe comparable host load.
;;
;; Usage:
;;   racket benchmarks/eval/collaboration-run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/eval/collaboration-run.rkt --scenarios collab-pipeline,duplicate-research --rounds 1
;;   racket benchmarks/eval/collaboration-run.rkt --list
;;
;; JSON envelope: {"meta": ..., "rounds": N, "raw": [...], "aggregate": [...]}
;;
;; meta.gates reuses the prospective/unfrozen gate state with an empty
;; threshold set pinned to the qualified baseline commit; no numeric gate
;; ships in W0. Evidence class is deterministic-fixture
;; (model-id "scripted-deterministic"); controlled real-model results are a
;; separate artifact family and never enter this envelope.

(require racket/cmdline
         racket/format
         racket/path
         racket/string
         json
         (only-in "run.rkt" build-eval-meta)
         "collaboration.rkt")

;; ------------------------------------------------------------
;; Main
;; ------------------------------------------------------------

(module+ main
  (define repo-dir (path->directory-path (simple-form-path (current-directory))))
  (define scenarios-arg #f)
  (define all? #f)
  (define rounds 5)
  (define out-file #f)
  (define list-mode? #f)

  (command-line
   #:program "q collaboration eval"
   #:once-each ["--all" "run every collaboration scenario" (set! all? #t)]
   ["--scenarios" ts "comma-separated collaboration scenario names" (set! scenarios-arg ts)]
   ["--rounds" r "rounds per scenario, interleaved round-major" (set! rounds (string->number r))]
   ["--out" f "write JSON envelope to file" (set! out-file f)]
   ["--list" "list collaboration scenario names and exit" (set! list-mode? #t)])

  (define (resolve-names)
    (cond
      [all? (all-collab-scenario-ids)]
      [scenarios-arg
       (for/list ([t (in-list (string-split scenarios-arg ","))])
         (string->symbol (string-trim t)))]
      [else (raise-user-error 'collaboration-eval "specify --all or --scenarios")]))

  (cond
    [list-mode?
     (for ([sc (in-list (all-collab-scenario-ids))])
       (define scenario (lookup-collab-scenario sc))
       (displayln (format "~a [~a workers] — ~a"
                          sc
                          (length (collab-scenario-workers scenario))
                          (collab-scenario-description scenario))))]
    [else
     (define names (resolve-names))
     (displayln (format "q collaboration eval: ~a scenarios x ~a rounds (round-major interleaved)"
                        (length names)
                        rounds))
     (define raw '())
     (define by-scenario (make-hash))
     ;; Round-major interleaving: outer loop rounds, inner loop scenarios.
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define scenario (lookup-collab-scenario name))
         (define record (run-collab-scenario scenario round-idx))
         (set! raw (cons record raw))
         (hash-update! by-scenario name (lambda (old) (cons record old)) '())
         (displayln (format "  round ~a ~a: accepted ~a/~a duplicates ~a terminals ~a clean ~a"
                            (add1 round-idx)
                            name
                            (hash-ref record 'accepted-artifacts)
                            (hash-ref record 'delegated-tasks)
                            (hash-ref record 'duplicate-records)
                            (hash-ref record 'terminal-events)
                            (hash-ref record 'clean-retirements)))))
     (define aggregates
       (for/list ([name (in-list names)])
         (aggregate-collab-scenario (reverse (hash-ref by-scenario name)))))
     (displayln "\n=== Collaboration eval summary (aggregate over rounds) ===")
     (for ([a (in-list aggregates)])
       (displayln
        (format
         "~a: rounds ~a accepted ~a/~a duplicates ~a throughput ~a overhead ~a terminal ~a clean ~a"
         (hash-ref a 'scenario)
         (hash-ref a 'rounds)
         (hash-ref a 'accepted-artifacts)
         (hash-ref a 'delegated-tasks)
         (hash-ref a 'duplicate-records)
         (hash-ref a 'useful-throughput)
         (hash-ref a 'supervisor-overhead-share)
         (hash-ref a 'all-terminal?)
         (hash-ref a 'all-clean?))))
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
                 (map collab-record->jsexpr (reverse raw))
                 'aggregate
                 (map collab-record->jsexpr aggregates)))
       (with-output-to-file out-file (lambda () (write-json doc)) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
