#lang racket/base
(require racket/list
         racket/file
         racket/random
         (only-in "../../extensions/gsd/evidence-repair-format.rkt" canonical-evidence-json)
         racket/path)
(provide make-economy)
;; Only serial, trusted fixture operations qualify. No raw fields or stable
;; fingerprints leave this closure. Unknown targets are never inspected.
(define products
  '("parse.rkt" "render.rkt"
                "src/app.rkt"
                "src/greet.rkt"
                "src/calc.rkt"
                "src/util.rkt"
                "config/settings.txt"
                "diagnosis.md"))
(define (make-economy dir)
  (define salt (crypto-random-bytes 32))
  (define groups (make-hash))
  (define lock (make-semaphore 1))
  (define rows '())
  (define starts 0)
  (define complete? #t)
  (define (revision path)
    (cond
      [(not path) #f]
      [else
       (define p (build-path dir path))
       (cond
         [(or (link-exists? p) (link-exists? (path-only p))) #f]
         [(not (file-exists? p)) 'absent]
         [else
          (define stat (file-or-directory-stat p #t))
          (and (= 1 (hash-ref stat 'hardlink-count))
               (= #o100000 (bitwise-and #o170000 (hash-ref stat 'mode)))
               (<= (file-size p) 65536)
               (call-with-input-file p sha256-bytes))])]))
  (define (observe name args)
    (call-with-semaphore
     lock
     (lambda ()
       (cond
         [(>= starts 64)
          (set! complete? #f)
          void]
         [else
          (set! starts (add1 starts))
          (define index starts)
          (define raw (hash-ref args 'path #f))
          (define path (and (member raw products) raw))
          (define before (revision path))
          (define key
            (sha256-bytes
             (bytes-append salt (string->bytes/utf-8 (canonical-evidence-json (list name args))))))
          (define group (hash-ref! groups key (lambda () index)))
          (lambda (failed?)
            (call-with-semaphore
             lock
             (lambda ()
               (define after (revision path))
               (define row
                 (hasheq 'index
                         index
                         'group
                         group
                         'failed
                         (and failed? #t)
                         'tool
                         (if (member name '("read" "edit" "write" "bash")) name "other")
                         'target
                         (cond
                           [(equal? path "src/app.rkt") "app"]
                           [(equal? path "src/greet.rkt") "greet"]
                           [path "product"]
                           [else "unknown"])
                         'change
                         (cond
                           [(not (and before after)) "unknown"]
                           [(equal? before after) "same"]
                           [else "changed"])))
               (set! rows (cons row rows)))))]))))
  (define (report checks retries)
    (define ordered (sort rows < #:key (lambda (r) (hash-ref r 'index))))
    (define labels '(bug-fix feature refactor diagnose parser renderer read-first))
    (define results
      (for/list ([c checks]
                 [_ 32])
        (define label (hash-ref c 'label))
        (define result (hash-ref c 'result))
        (unless (and (memq label labels) (memq result '(pass fail unavailable)))
          (error 'economy "bad check"))
        (hasheq 'label (symbol->string label) 'result (symbol->string result))))
    (define latest
      (for/fold ([h (hasheq)])
                ([c checks]
                 [_ 32])
        (hash-set h (hash-ref c 'label) (hash-ref c 'result))))
    (hasheq 'version
            2
            'complete
            (and complete?
                 (= starts (length rows))
                 (<= (length checks) 32)
                 (<= (length retries) 16)
                 (for/and ([r results])
                   (not (equal? (hash-ref r 'result) "unavailable"))))
            'operations
            ordered
            'repeated-operations
            (- starts (hash-count groups))
            'product-changes
            (count (lambda (r) (equal? (hash-ref r 'change) "changed")) rows)
            'independent-checks
            (length results)
            'checks
            results
            'verified-subgoals
            (count (lambda (x) (eq? x 'pass)) (hash-values latest))
            'retry-classes
            (for/list ([r retries]
                       [_ 16])
              (if (member r '("network" "timeout" "rate-limit" "circuit-breaker")) r "unknown"))))
  (values observe report))
