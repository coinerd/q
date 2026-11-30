#lang racket/base

;; scripts/cl5/run-amended-series.rkt — execute the pre-registered four-task,
;; three-round paired fresh-context series in the exact disclosed order. This is
;; the only live entrypoint for the amended CL5 trial series.

(require json
         racket/cmdline
         racket/file
         racket/list
         racket/path
         racket/string
         "experiment-config.rkt"
         "trial-config-amendment.rkt"
         "trial-runner.rkt")

(define selected-tasks '(T1 T3 T5 T4))
(define rounds '(1 2 3))
(define arm-orders
  (hash 1 '(baseline intervention) 2 '(intervention baseline) 3 '(baseline intervention)))

;; Precomputed from sha256("cl5-trials-v1:<round>:<task>"), ascending digest.
(define round-orders (hash 1 '(T1 T3 T5 T4) 2 '(T1 T3 T5 T4) 3 '(T3 T5 T1 T4)))

(define (round-order round)
  (hash-ref round-orders round))

(define (schedule)
  (for*/list ([round (in-list rounds)]
              [task (in-list (round-order round))]
              [arm (in-list (hash-ref arm-orders round))])
    (hash 'round round 'task (symbol->string task) 'arm (symbol->string arm))))

(define (main)
  (define baseline-worktree #f)
  (define intervention-worktree #f)
  (define out-dir #f)
  (define session-root #f)
  (define timeout-ms 1800000)
  (command-line
   #:once-each [("--baseline-worktree") path "pinned baseline worktree" (set! baseline-worktree path)]
   [("--intervention-worktree") path "pinned intervention worktree" (set! intervention-worktree path)]
   [("--out-dir") path "series output directory outside both worktrees" (set! out-dir path)]
   [("--session-root") path "fresh session directory outside both worktrees" (set! session-root path)]
   #:args ()
   (unless (and baseline-worktree intervention-worktree out-dir session-root)
     (error 'run-amended-series "all four path arguments are required")))
  ;; Preflight both output roots before any model call.
  (define resolved-out (path->complete-path (simplify-path out-dir)))
  (define resolved-sessions (path->complete-path (simplify-path session-root)))
  (for ([wt (in-list (list baseline-worktree intervention-worktree))])
    (define root (path->complete-path (simplify-path wt)))
    (when (or (path-inside? resolved-out root) (path-inside? resolved-sessions root))
      (error 'run-amended-series (format "output path is inside a trial worktree: ~a" wt))))
  (define actual-version (pi-version #:pi "pi"))
  (unless (equal? actual-version "1.7.0")
    (raise-arguments-error 'run-amended-series
                           "pinned pi version mismatch"
                           "expected"
                           "1.7.0"
                           "observed"
                           actual-version))
  (define config (amended-config #:pi-version actual-version))
  (validate-experiment-config config)
  (define models (available-models (hash-ref config 'provider) #:pi "pi"))
  (assert-model-available models config)
  (define host (or (getenv "CL5_HOST") (getenv "HOSTNAME") "unknown"))
  (define order (schedule))
  (define worktrees (hash 'baseline baseline-worktree 'intervention intervention-worktree))
  (define series-paths
    (for/hash ([arm (in-list '(baseline intervention))])
      (values arm (series-path-for arm (hash-ref (arm-config config arm) 'revision) out-dir))))
  (for ([arm (in-list '(baseline intervention))])
    (when (file-exists? (hash-ref series-paths arm))
      (raise-arguments-error 'run-amended-series
                             "refusing to overwrite an existing series"
                             "arm"
                             (symbol->string arm)
                             "path"
                             (path->string (hash-ref series-paths arm)))))
  (define trials (make-hash '((baseline . ()) (intervention . ()))))
  (define metadata
    (hash
     'experiment
     "CL5-TRIALS-AMENDED-1"
     'config
     (->jsexpr config)
     'host
     host
     'host-class
     (format "~a-4cpu" (system-type 'os))
     'pi-version
     (hash-ref config 'pi-version)
     'selected-tasks
     (map symbol->string selected-tasks)
     'selection-rule
     "all three navigation tasks plus one implementation task in a distinct subsystem (T5); fixed before execution"
     'relevance-freeze-sha256
     "17f455c8ea3091db752ba5cc13a83d25bfb112724b9c1281ec4be57be8cc9522"
     'arms
     (->jsexpr (arm-revisions config))
     'schedule
     order
     'n
     3
     'timeout-ms
     timeout-ms
     'claim-boundary
     "partial four-task comparison only; cannot decide the original five-task rule B"))
  (let/ec stop-series
    (for ([entry (in-list order)])
      (define round (hash-ref entry 'round))
      (define task (string->symbol (hash-ref entry 'task)))
      (define arm (string->symbol (hash-ref entry 'arm)))
      (define worktree (hash-ref worktrees arm))
      (define label (format "r~a-~a-~a" round task arm))
      (define session-dir (build-path session-root label))
      (printf "CL5-TRIAL ~a start ~a\n" label (current-inexact-milliseconds))
      (flush-output)
      (define record
        (with-handlers ([exn:fail? (lambda (err)
                                     (printf "CL5-TRIAL ~a exception: ~a\n" label (exn-message err))
                                     (flush-output)
                                     (stop-series 'exception))])
          (run-trial task
                     worktree
                     #:config config
                     #:arm arm
                     #:session-dir session-dir
                     #:timeout-ms timeout-ms)))
      (define with-label (hash-set* record 'schedule-label label 'round round))
      (hash-set! trials arm (append (hash-ref trials arm) (list with-label)))
      (define arm-metadata (hash-set metadata 'arm (symbol->string arm)))
      (write-series! (hash-ref series-paths arm) arm-metadata (map ->jsexpr (hash-ref trials arm)))
      (printf "CL5-TRIAL ~a done verdict=~a\n"
              label
              (hash-ref (hash-ref with-label 'oracle) 'verdict))
      (flush-output)
      (when (eq? (hash-ref with-label 'trial-status) 'infrastructure-failure)
        (printf "CL5-TRIAL stopping after infrastructure failure\n")
        (flush-output)
        (stop-series 'infrastructure-failure)))))

(module+ main
  (main))
