#lang racket/base

;; runtime/session/session-recall-parallel.rkt — bounded native-parallel
;; decode for session recall (v1.02.01 W2-B, #10152).
;;
;; Produces results IDENTICAL to runtime/session/session-store.rkt's
;; load-session-log (same valid-line selection, same per-line decode, same
;; order, same corrupted-line warning), using native parallel threads for
;; the decode phase on long logs:
;;
;; - Availability: requires `futures-enabled?` (Racket CS with parallel
;;   support) and the 9.0+ pool API. Otherwise: sequential fallback.
;; - Small sessions: below PARALLEL-RECALL-MIN-ENTRIES entries the
;;   sequential path is used (pool setup/chunk overhead dominates there —
;;   measured crossover between 500 and 1000 entries in the research
;;   prototype, .planning/v10201-research/).
;; - Workers: bounded at min(processor-count, PARALLEL-RECALL-MAX-WORKERS).
;; - No nested pools: if a parallel recall is already in progress on this
;;   thread, the sequential path is used.
;; - Exceptions inside a worker chunk are captured and trigger a whole-log
;;   sequential decode, so the visible failure semantics match
;;   load-session-log exactly.
;; - Pools are created per operation under the caller's current custodian
;;   and closed on every exit path; custodian shutdown terminates the pool
;;   threads (verified in the research semantics probe).
;; - No parameters, no mutable caches, no event-bus/session-state/provider
;;   state cross the parallel boundary: workers receive immutable string
;;   chunks and return immutable message lists aggregated in submission
;;   order (deterministic regardless of completion order).

(require racket/contract
         racket/list
         racket/file
         racket/string
         racket/future
         json
         (only-in "../../util/error/error-helpers.rkt" with-safe-fallback)
         (only-in "../../util/message/message.rkt" message? jsexpr->message))

;; ── 9.0+ pool API, resolved dynamically so this module expands under
;; runtimes where the pool API is absent (the sequential path is used there)
(define make-parallel-thread-pool*
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (dynamic-require 'racket/base 'make-parallel-thread-pool)))
(define parallel-thread-pool-close*
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (dynamic-require 'racket/base 'parallel-thread-pool-close)))

;; Test/ops override: #f forces the sequential path even when parallelism
;; is available. Default #f (decide by availability).
(define current-parallel-recall-override (make-parameter #t))

(provide (contract-out [parallel-recall-available? (-> boolean?)]
                       [parallel-recall-in-flight? (-> boolean?)]
                       [recall-worker-count (-> exact-nonnegative-integer?)]
                       [PARALLEL-RECALL-MIN-ENTRIES exact-nonnegative-integer?]
                       [PARALLEL-RECALL-MAX-WORKERS exact-nonnegative-integer?]
                       [current-parallel-recall-override parameter?]
                       [load-session-log/parallel
                        (->* (path-string?) ((or/c string? #f)) (listof message?))]))

(define PARALLEL-RECALL-MIN-ENTRIES 512)
(define PARALLEL-RECALL-MAX-WORKERS 4)

;; Re-entrancy guard: no nested pools. #t while a parallel decode is
;; running on this thread.
(define in-parallel-recall? (box #f))

(define (parallel-recall-available?)
  (and (current-parallel-recall-override)
       (futures-enabled?)
       make-parallel-thread-pool*
       parallel-thread-pool-close*
       (not (unbox in-parallel-recall?))))

(define (parallel-recall-in-flight?)
  (unbox in-parallel-recall?))

(define (recall-worker-count)
  (min (processor-count) PARALLEL-RECALL-MAX-WORKERS))

;; ── Line reading (identical selection to jsonl-read-from-port) ────────

(define (read-raw-lines path)
  (call-with-input-file path
                        (lambda (in)
                          (for/list ([l (in-lines in)])
                            l))
                        #:mode 'text))

;; ── Parallel decode ────────────────────────────────────────────────────

(define (split-into lst n-chunks)
  (define n (length lst))
  (cond
    [(<= n-chunks 1) (list lst)]
    [(<= n 1) (list lst)]
    [else
     (define size (max 1 (inexact->exact (ceiling (/ n n-chunks)))))
     (let loop ([rest lst]
                [acc '()])
       (cond
         [(null? rest) (reverse acc)]
         [(<= (length rest) size) (reverse (cons rest acc))]
         [else
          (define-values (take* drop*) (split-at rest size))
          (loop drop* (cons take* acc))]))]))

;; A chunk that raises returns (list 'error message) instead of propagating:
;; uncaught pool-thread exceptions print to stderr and thread-wait invokes
;; its fail continuation, so capture-then-fallback is the only way to keep
;; visible failure semantics identical to the sequential path.
;; Chunks carry already-parsed jsexprs (single parse per line, v1.02.03 W1);
;; only the jsexpr->message conversion runs per chunk item.
(define (decode-chunk chunk)
  (with-handlers ([exn:fail? (lambda (e) (list 'error (exn-message e)))])
    (for/list ([jsexpr (in-list chunk)])
      (jsexpr->message jsexpr))))

(define (parallel-decode-lines valid-jsexprs)
  (define workers (recall-worker-count))
  (define chunks (split-into valid-jsexprs (* 4 workers)))
  (define pool (make-parallel-thread-pool* workers))
  (dynamic-wind (lambda () (set-box! in-parallel-recall? #t))
                (lambda ()
                  (define threads
                    (for/list ([ch (in-list chunks)])
                      (thread (lambda () (decode-chunk ch)) #:pool pool #:keep 'results)))
                  ;; deterministic in-order aggregation
                  (define results
                    (for/list ([th (in-list threads)])
                      (thread-wait th)))
                  (cond
                    [(for/and ([r (in-list results)])
                       (not (and (pair? r) (eq? (car r) 'error))))
                     (apply append results)]
                    [else
                     ;; any worker failure: fall back to the exact sequential
                     ;; decode so the caller sees load-session-log's exception
                     ;; behavior (jsexprs were parsed once already)
                     (for/list ([jsexpr (in-list valid-jsexprs)])
                       (jsexpr->message jsexpr))]))
                (lambda ()
                  (set-box! in-parallel-recall? #f)
                  (parallel-thread-pool-close* pool))))

;; ── Public entry point ────────────────────────────────────────────────

(define (load-session-log/parallel path [session-id #f])
  (define lines (read-raw-lines path))
  ;; v1.02.03 W1 (#10180): single-pass decode — each non-empty line is parsed
  ;; exactly once; a failed parse counts as one corrupted line. Result
  ;; selection, ordering, counts and warning are identical to the former
  ;; jsonl-line-valid? filter + read-json re-parse. NOTE: a valid JSON
  ;; `false` parses to #f, so the gensym sentinel (not #f) marks failures.
  (define invalid (gensym 'recall-invalid))
  (define-values (valid-jsexprs corrupted-count)
    (for/fold ([acc '()]
               [bad 0])
              ([line (in-list lines)])
      (cond
        [(<= (string-length (string-trim line)) 0) (values acc bad)]
        [else
         (define parsed (with-safe-fallback invalid (read-json (open-input-string line))))
         (if (eq? parsed invalid)
             (values acc (add1 bad))
             (values (cons parsed acc) bad))])))
  (define valid-jsexprs* (reverse valid-jsexprs))
  (when (> corrupted-count 0)
    (fprintf (current-error-port)
             "WARNING: Skipped ~a corrupted lines in ~a. Run 'q sessions repair' to fix.\n"
             corrupted-count
             (or session-id path)))
  (cond
    [(and (parallel-recall-available?) (>= (length valid-jsexprs*) PARALLEL-RECALL-MIN-ENTRIES))
     (parallel-decode-lines valid-jsexprs*)]
    [else
     (for/list ([jsexpr (in-list valid-jsexprs*)])
       (jsexpr->message jsexpr))]))
