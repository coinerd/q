#lang racket/base

;; Evaluation-only selector-origin decision step for the bounded CL5 pilot.
;; It invokes the integrated contract layer (contract-layer.rkt) against a pinned
;; source tree. It does not implement selection rules itself and changes no
;; production selector, CI policy, scheduler or admission record.

(require json
         racket/cmdline
         racket/file
         racket/format
         racket/list
         racket/string
         "../../util/sha256.rkt"
         "contract-layer.rkt")

(provide selection-digest
         compute-selection-record)

(define (sorted-unique xs)
  (sort (remove-duplicates xs) string<?))

(define (file-list-exists? root files)
  (and (list? files) (andmap (lambda (f) (file-exists? (build-path root f))) files)))

(define (case-record root workload revision case)
  (define id (hash-ref case 'id))
  (define changed (sorted-unique (hash-ref case 'changed_files)))
  (define comprehensive (sorted-unique (hash-ref workload 'comprehensive_files)))
  (define start (current-inexact-milliseconds))
  (define layer
    (evaluate-layer #:root root
                    #:changed changed
                    #:comprehensive comprehensive
                    #:evaluated-revision revision
                    #:evaluated-tree revision
                    #:contract-worktree root
                    #:contract-revision revision))
  (define elapsed-ms (inexact->exact (round (- (current-inexact-milliseconds) start))))
  (define instruction (layer-instruction layer))
  (define layer-selection (hash-ref layer 'selection #f))
  (define decided-selected
    (if (memq instruction '(run-required run-comprehensive))
        (hash-ref layer-selection 'tests 'unresolved)
        'unresolved))
  ;; Any unusable layer result fails closed to the frozen comprehensive surface.
  (define fallback?
    (or (eq? instruction 'unavailable) (not (file-list-exists? root decided-selected))))
  (define selected
    (if fallback?
        comprehensive
        (sorted-unique decided-selected)))
  (unless (file-list-exists? root selected)
    (error 'compute-selection-record
           "frozen comprehensive surface contains a missing test for case ~a"
           id))
  (define decision (hash-ref layer 'decision #f))
  (hasheq 'id
          id
          'source
          (hash-ref case 'source "")
          'landed_sha
          (hash-ref case 'landed_sha #f)
          'changed_files
          changed
          'state
          (symbol->string (hash-ref layer 'state))
          'status
          (symbol->string (hash-ref layer 'status))
          'instruction
          (symbol->string instruction)
          'fallback
          comprehensive-fallback?
          'verdict
          (and decision (symbol->string (hash-ref decision 'verdict 'unrecognized)))
          'escalations
          (if decision
              (for/list ([e (in-list (hash-ref decision 'escalations '()))])
                (hash 'code
                      (symbol->string (hash-ref e 'code 'unrecognized))
                      'module
                      (hash-ref e 'module #f)))
              '())
          'required
          (if (memq instruction '(run-required run-comprehensive))
              (sorted-unique (or (hash-ref layer 'required '()) '()))
              '())
          'selected_files
          selected
          'selection_overhead_ms
          elapsed-ms
          'problems
          (hash-ref layer 'problems '())))

(define comprehensive-fallback? #t)

(define (canonical-selection record)
  (for/list ([c (in-list (hash-ref record 'cases))])
    (list (hash-ref c 'id)
          (hash-ref c 'changed_files)
          (hash-ref c 'state)
          (hash-ref c 'status)
          (hash-ref c 'instruction)
          (hash-ref c 'fallback)
          (hash-ref c 'verdict)
          (sort (for/list ([e (in-list (hash-ref c 'escalations))])
                  (list (hash-ref e 'code) (or (hash-ref e 'module) "")))
                (lambda (a b) (string<? (car a) (car b))))
          (hash-ref c 'required)
          (hash-ref c 'selected_files))))

(define (selection-digest record)
  (sha256-hex (string->bytes/utf-8 (~s (canonical-selection record)))))

(define (compute-selection-record root workload revision)
  (define cases
    (for/list ([c (in-list (hash-ref workload 'cases))])
      (case-record root workload revision c)))
  (define record
    (hasheq 'schema
            "cl5-selector-origin-selection/1"
            'pinned_tree_sha
            revision
            'comprehensive_files
            (sorted-unique (hash-ref workload 'comprehensive_files))
            'cases
            cases))
  (hash-set record 'selection_digest (selection-digest record)))

(module+ main
  (define workload-path #f)
  (define root-path #f)
  (define revision #f)
  (define out-path #f)
  (command-line #:program "selector-origin-selection.rkt"
                #:once-each
                [("--workload") path "frozen selector-origin workload JSON" (set! workload-path path)]
                [("--root") path "pinned source tree root" (set! root-path path)]
                [("--revision") sha "pinned source tree SHA" (set! revision sha)]
                [("--out") path "selection record JSON" (set! out-path path)]
                #:args ()
                (unless (and workload-path root-path revision out-path)
                  (raise-user-error 'selector-origin-selection
                                    "--workload, --root, --revision and --out are required"))
                (define workload (call-with-input-file workload-path read-json))
                (define record (compute-selection-record (string->path root-path) workload revision))
                (call-with-output-file out-path
                                       (lambda (out)
                                         (write-json record out)
                                         (newline out))
                                       #:exists 'truncate)
                (printf "selection_digest=~a cases=~a\n"
                        (hash-ref record 'selection_digest)
                        (length (hash-ref record 'cases)))))
