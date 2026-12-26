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
                "diagnosis.md"
                ;; v1.03.10 W3 (issue #10358): multi-file task products.
                "src/config.rkt"
                "src/caller-a.rkt"
                "src/caller-b.rkt"
                "src/notes.txt"
                "src/stats.rkt"
                "tests/test-stats.rkt"
                "src/text.rkt"
                "checks/smoke.rkt"
                "checks/verify-ports.rkt"))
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
    (define labels
      '(bug-fix feature
                refactor
                diagnose
                parser
                renderer
                read-first
                ;; v1.03.10 W3 (issue #10358): per-subgoal check labels of
                ;; the three multi-file tasks.
                interface-change-caller-a
                interface-change-caller-b
                interface-change-old-export-removed
                interface-change-config-dependency
                interface-change-unrelated-preserved
                test-fix-defect
                test-fix-preserved
                test-fix-test-file-preserved
                partial-recovery-slug
                partial-recovery-title-case
                partial-recovery-word-count
                r13-mf-caller-a
                r13-mf-caller-b
                r13-mf-config-varied
                r13-mf-old-export-removed
                r13-mf-notes-preserved
                r13-db-held-out-total-1
                r13-db-held-out-total-2
                r13-db-held-out-tax-1
                r13-db-held-out-tax-2
                r13-db-api-preserved
                r13-db-test-file-preserved
                r13-pr-clean-preserved
                r13-pr-split-words
                r13-pr-normalize
                r13-pr-marker-cleared
                r13-tf-east-fixed
                r13-tf-east-direct
                r13-tf-west-preserved
                r13-tf-notes-preserved))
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
    (hasheq
     'version
     2
     'complete
     (and complete?
          (= starts (length rows))
          (<= (length checks) 32)
          (<= (length retries) 16)
          (for/and ([r results])
            (not (equal? (hash-ref r 'result) "unavailable"))))
     ;; v1.03.11 W16: bounded, individually identifiable completeness reasons.
     ;; They are diagnostics only; no permission or reconciliation rule changes.
     'observer-saturated?
     (not complete?)
     'observer-attempts
     starts
     'observer-commits
     (length rows)
     'check-limit-exceeded?
     (> (length checks) 32)
     'retry-limit-exceeded?
     (> (length retries) 16)
     'oracle-unavailable?
     (for/or ([r results])
       (equal? (hash-ref r 'result) "unavailable"))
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
       (define reason
         (if (symbol? r)
             (symbol->string r)
             r))
       (if (member reason '("network" "timeout" "rate-limit" "circuit-breaker")) reason "unknown"))))
  (values observe report))
