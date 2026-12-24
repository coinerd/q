#lang racket/base

;; Generate a corrected, offline-only D2 evaluation from immutable r9 records.
;; Never edits, reruns or supplements the campaign evidence.

(require json
         racket/file
         racket/list
         "v10311-offline-evaluation.rkt")

(define args (vector->list (current-command-line-arguments)))
(when (not (= (length args) 3))
  (error 'v10311-offline-report
         "usage: racket v10311-offline-report.rkt MANIFEST.json CAMPAIGNS-DIR OUTPUT.json"))

(define manifest-path (first args))
(define campaigns-dir (second args))
(define output-path (third args))

(define manifest (call-with-input-file manifest-path read-json))
(define arms (schedule-arms manifest))

(define campaigns
  (for/hash ([entry (in-list arms)])
    (define key (hash-ref entry 'workspace-key))
    (define path (build-path campaigns-dir key "campaign.json"))
    (values key (call-with-input-file path read-json))))

(define pairs (paired-evaluation manifest campaigns))

(define payload
  (hasheq 'schema
          "v10311-offline-corrected-evaluation-v1"
          'analysis
          "W17"
          'manifest-path
          manifest-path
          'campaigns-dir
          campaigns-dir
          'immutable-evidence
          #t
          'live-calls
          0
          'pairs
          pairs))

(call-with-output-file output-path
                       #:exists 'truncate
                       (lambda (out)
                         (write-json payload out)
                         (newline out)))

(displayln (format "W17-CORRECTED-EVALUATION-WRITTEN ~a" output-path))
