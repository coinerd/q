#lang racket/base

;; scripts/cl5/analyze-amended-series.rkt — re-derive the pre-registered CL5
;; amended-series per-task statistics from committed series JSON. No hand-edited
;; numbers are accepted.

(require json
         racket/cmdline
         racket/file
         racket/list
         racket/string)

(define (->number value)
  (and (number? value) value))

(define (quantile values q)
  (cond
    [(null? values) #f]
    [else
     (define sorted (sort values <))
     (define rank (inexact->exact (ceiling (* q (length sorted)))))
     (list-ref sorted (max 0 (min (sub1 (length sorted)) (sub1 rank))))]))

(define (stats values)
  (hash 'n
        (length values)
        'samples
        values
        'median
        (quantile values 0.5)
        'p90
        (quantile values 0.9)
        'max
        (quantile values 1.0)))

(define (trial->record trial arm)
  (define metrics (hash-ref trial 'metrics (hash)))
  (define oracle (hash-ref trial 'oracle (hash)))
  (hash 'label
        (hash-ref trial 'schedule-label #f)
        'arm
        arm
        'round
        (hash-ref trial 'round #f)
        'task
        (hash-ref trial 'task #f)
        'trial-status
        (hash-ref trial 'trial-status #f)
        'verdict
        (hash-ref oracle 'verdict #f)
        'relevant-files-before-owner
        (->number (hash-ref metrics 'relevant-files-read-before-owner-location #f))
        'files-before-owner
        (->number (hash-ref metrics 'files-read-before-owner-location #f))
        'unrelated-files-before-owner
        (->number (hash-ref metrics 'unrelated-files-read-before-owner-location #f))
        'owner-location-ms
        (->number (hash-ref metrics 'owner-location-ms #f))
        'context-tokens-at-point
        (or (->number (hash-ref metrics 'context-tokens-at-first-in-scope-edit #f))
            (->number (hash-ref metrics 'context-tokens-at-answer #f)))
        'billed-tokens-at-point
        (or (->number (hash-ref metrics 'tokens-before-first-in-scope-edit #f))
            (->number (hash-ref metrics 'tokens-before-answer #f)))
        'tool-calls
        (->number (hash-ref metrics 'tool-call-count #f))
        'verification-ms
        (->number (hash-ref trial 'verification-ms #f))
        'elapsed-ms
        (->number (hash-ref metrics 'elapsed-ms #f))
        'unrelated-writes
        (hash-ref metrics 'unrelated-writes '())))

(define (values-for records arm task field)
  (for/list ([record (in-list records)]
             #:when (and (equal? (hash-ref record 'arm) arm)
                         (equal? (hash-ref record 'task) task)
                         (number? (hash-ref record field #f))))
    (hash-ref record field)))

(define (count-correct records arm task)
  (for/sum ([record (in-list records)] #:when (and (equal? (hash-ref record 'arm) arm)
                                                   (equal? (hash-ref record 'task) task)
                                                   (member (hash-ref record 'verdict)
                                                           (list 'pass "pass"))))
           1))

(define (task-summary records task)
  (define base-median
    (quantile (values-for records "baseline" task 'relevant-files-before-owner) 0.5))
  (define inter-median
    (quantile (values-for records "intervention" task 'relevant-files-before-owner) 0.5))
  (define improvement
    (and base-median inter-median (positive? base-median) (- 1.0 (/ inter-median base-median))))
  (hash 'task
        task
        'baseline-relevant-files
        (stats (values-for records "baseline" task 'relevant-files-before-owner))
        'intervention-relevant-files
        (stats (values-for records "intervention" task 'relevant-files-before-owner))
        'relevant-files-median-improvement
        improvement
        'baseline-correct
        (count-correct records "baseline" task)
        'intervention-correct
        (count-correct records "intervention" task)))

(define (main)
  (define baseline-file #f)
  (define intervention-file #f)
  (define out-file #f)
  (command-line #:once-each [("--baseline") path "baseline series JSON" (set! baseline-file path)]
                [("--intervention") path "intervention series JSON" (set! intervention-file path)]
                [("--out") path "analysis JSON output" (set! out-file path)]
                #:args ()
                (unless (and baseline-file intervention-file out-file)
                  (error 'analyze-amended-series
                         "--baseline, --intervention and --out are required")))
  (define baseline (call-with-input-file baseline-file read-json))
  (define intervention (call-with-input-file intervention-file read-json))
  (define records
    (append (map (lambda (trial) (trial->record trial "baseline")) (hash-ref baseline 'trials '()))
            (map (lambda (trial) (trial->record trial "intervention"))
                 (hash-ref intervention 'trials '()))))
  (define tasks (remove-duplicates (map (lambda (record) (hash-ref record 'task)) records)))
  (define result
    (hash
     'experiment
     "CL5-TRIALS-AMENDED-1"
     'claim-boundary
     "partial four-task comparison; no production, CI or #9976 closure decision"
     'metadata-identity
     (hash 'baseline (hash-remove baseline 'trials) 'intervention (hash-remove intervention 'trials))
     'records
     records
     'tasks
     (map (lambda (task) (task-summary records task)) (sort tasks string<?))))
  (call-with-output-file out-file
                         (lambda (out) (write-string (jsexpr->string result) out))
                         #:exists 'truncate/replace)
  (printf "wrote ~a with ~a trials\n" out-file (length records)))

(module+ main
  (main))
