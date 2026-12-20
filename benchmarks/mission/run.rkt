#lang racket/base

;; benchmarks/mission/run.rkt — end-to-end mission benchmark CLI.
;;
;; Runs representative workloads through the production q runtime with a
;; deterministic scripted provider, interleaving rounds for same-host
;; comparability, and records raw + aggregated metrics as JSON.
;;
;; Usage:
;;   racket benchmarks/mission/run.rkt --all --rounds 5 --out results.json
;;   racket benchmarks/mission/run.rkt --workloads turns-10,tools-par-8
;;   racket benchmarks/mission/run.rkt --list
;;   racket benchmarks/mission/run.rkt --compare base.json current.json

(require racket/cmdline
         racket/date
         racket/file
         racket/format
         racket/future
         racket/list
         racket/path
         racket/port
         racket/string
         racket/system
         json
         "missions.rkt"
         "runner.rkt")

;; ------------------------------------------------------------
;; Environment metadata
;; ------------------------------------------------------------

(define (git-head-safe dir)
  (with-handlers ([exn:fail? (lambda (_) "unknown")])
    (define git (find-executable-path "git"))
    (unless git
      (error 'git-head-safe "git not found"))
    (define-values (p in out err)
      (subprocess #f #f #f git "-C" (path->string dir) "rev-parse" "HEAD"))
    (define line (read-line in))
    (close-input-port in)
    (close-output-port out)
    (close-input-port err)
    (subprocess-wait p)
    (if (eof-object? line)
        "unknown"
        (string-trim line))))

(define (environment-meta repo-dir)
  (hasheq 'racket-version
          (version)
          'commit
          (git-head-safe repo-dir)
          'timestamp
          (date->string (current-date) #t)
          'processor-count
          (processor-count)))

;; ------------------------------------------------------------
;; Reporting
;; ------------------------------------------------------------

(define (ms v)
  (if (real? v)
      (~r v #:precision 1)
      "?"))

(define (pad s n)
  (if (>= (string-length s) n)
      s
      (string-append s (make-string (- n (string-length s)) #\space))))

(define (print-summary aggregates)
  (displayln "\n=== Mission benchmark summary (p50 of rounds) ===")
  (displayln (string-append (pad "workload" 20)
                            (pad "wall" 10)
                            (pad "q-local" 10)
                            (pad "q-no-prev" 12)
                            (pad "preview" 9)
                            (pad "prov-wait" 11)
                            (pad "tool-cov" 10)
                            (pad "gap" 8)
                            (pad "ok" 5)))
  (displayln (make-string 95 #\-))
  (for ([name (in-list (all-workload-names))]
        #:when (hash-has-key? aggregates name))
    (define a (hash-ref aggregates name))
    (displayln (string-append (pad (symbol->string name) 20)
                              (pad (format "~ams" (ms (hash-ref a 'wall-ms-p50))) 10)
                              (pad (format "~ams" (ms (hash-ref a 'q-local-overhead-ms-p50))) 10)
                              (pad (format "~ams" (ms (hash-ref a 'q-local-excl-preview-ms-p50))) 12)
                              (pad (format "~ams" (ms (hash-ref a 'provider-preview-ms-p50))) 9)
                              (pad (format "~ams" (ms (hash-ref a 'provider-wait-ms-p50))) 11)
                              (pad (format "~ams" (ms (hash-ref a 'tool-coverage-ms-p50))) 10)
                              (pad (format "~ams" (ms (hash-ref a 'turn-gap-p50))) 8)
                              (pad (if (hash-ref a 'all-ok?) "yes" "NO") 5))))
  (displayln ""))

;; --compare: ratio table of key metrics between two result files.
(define (print-compare base-file current-file)
  (define base (with-input-from-file base-file read-json))
  (define current (with-input-from-file current-file read-json))
  (define base-agg (hash-ref base 'aggregate))
  (define cur-agg (hash-ref current 'aggregate))
  (displayln (format "\n=== compare: ~a vs ~a ===" base-file current-file))
  (define keys
    '(wall-ms-p50 q-local-overhead-ms-p50
                  q-local-excl-preview-ms-p50
                  provider-preview-ms-p50
                  provider-wait-ms-p50
                  tool-coverage-ms-p50
                  turn-gap-p50
                  init-ms-p50
                  resume-ms-p50))
  (displayln
   (string-append (pad "workload" 20) (pad "metric" 28) (pad "base" 10) (pad "cur" 10) "ratio"))
  (for ([w (in-list (all-workload-names))]
        #:when (and (hash-has-key? cur-agg w) (hash-has-key? base-agg w)))
    (for ([k (in-list keys)])
      (define b (hash-ref (hash-ref base-agg w) k #f))
      (define c (hash-ref (hash-ref cur-agg w) k #f))
      (when (and (real? b) (real? c) (> b 0))
        (displayln (string-append (pad (symbol->string w) 20)
                                  (pad (symbol->string k) 28)
                                  (pad (format "~a" (ms b)) 10)
                                  (pad (format "~a" (ms c)) 10)
                                  (~r (/ c b) #:precision 3))))))
  (displayln ""))

;; ------------------------------------------------------------
;; Main
;; ------------------------------------------------------------

(module+ main
  (define repo-dir (path->directory-path (simple-form-path (current-directory))))
  (define workloads-arg #f)
  (define all? #f)
  (define rounds 5)
  (define out-file #f)
  (define keep-dirs? #f)
  (define list-mode? #f)
  (define compare-files '())

  (command-line
   #:program "q mission benchmarks"
   #:once-each ["--workloads" ws "comma-separated workload names" (set! workloads-arg ws)]
   ["--all" "run every workload" (set! all? #t)]
   ["--rounds" r "rounds per workload, interleaved" (set! rounds (string->number r))]
   ["--out" f "write JSON results to file" (set! out-file f)]
   ["--keep-dirs" "keep temp project/session dirs" (set! keep-dirs? #t)]
   ["--list" "list workload names and exit" (set! list-mode? #t)]
   #:multi [("--compare") b c "compare two result files" (set! compare-files (list b c))])

  (cond
    [list-mode?
     (for ([w (in-list (all-workload-names))])
       (define spec (lookup-workload w))
       (displayln (format "~a — ~a" w (mission-spec-description spec))))]
    [(= (length compare-files) 2) (print-compare (first compare-files) (second compare-files))]
    [else
     (define names
       (cond
         [all? (all-workload-names)]
         [workloads-arg
          (for/list ([w (in-list (string-split workloads-arg ","))])
            (define sym (string->symbol (string-trim w)))
            (unless (member sym (all-workload-names))
              (raise-user-error 'mission-bench "unknown workload: ~a" sym))
            sym)]
         [else (raise-user-error 'mission-bench "specify --all or --workloads")]))
     (displayln
      (format "q mission benchmark: ~a workloads x ~a rounds (interleaved)" (length names) rounds))
     (define raw '())
     (define by-workload (make-hash))
     (for ([round-idx (in-range rounds)])
       (for ([name (in-list names)])
         (define spec (lookup-workload name))
         (define metrics (run-mission spec round-idx #:keep-dirs? keep-dirs?))
         (set! raw (cons metrics raw))
         (hash-update! by-workload name (lambda (old) (cons metrics old)) '())
         (displayln (format "  round ~a ~a: wall ~ams q-local ~ams status ~a"
                            (add1 round-idx)
                            name
                            (ms (hash-ref metrics 'wall-ms))
                            (ms (hash-ref metrics 'q-local-overhead-ms))
                            (hash-ref metrics 'status)))))
     (define aggregates
       (for/hash ([name (in-list names)])
         (values name (aggregate-workload (reverse (hash-ref by-workload name))))))
     (print-summary aggregates)
     (when out-file
       (define doc
         (hasheq 'meta
                 (environment-meta repo-dir)
                 'rounds
                 rounds
                 'raw
                 (reverse raw)
                 'aggregate
                 aggregates))
       (define (json-safe v)
         (cond
           [(symbol? v) (symbol->string v)]
           [(real? v)
            (cond
              [(rational? v) (exact->inexact v)]
              [(or (equal? v +nan.0) (equal? v +inf.0) (equal? v -inf.0)) (format "~a" v)]
              [else v])]
           [(hash? v) (make-immutable-hash (hash-map v (lambda (k val) (cons k (json-safe val)))))]
           [(list? v) (map json-safe v)]
           [(pair? v) (cons (json-safe (car v)) (json-safe (cdr v)))]
           [else v]))
       (with-output-to-file out-file (lambda () (write-json (json-safe doc))) #:exists 'replace)
       (displayln (format "results written to ~a" out-file)))]))
