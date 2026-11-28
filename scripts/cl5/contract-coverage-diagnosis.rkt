#lang racket/base

;; Read-only contract-coverage diagnosis for CL5.
;; Uses the integrated contract layer, the committed coverage manifest and the
;; committed quick-audit admission table. It makes no selection and changes no
;; contract, test, CI policy or scheduler state.

(require json
         racket/cmdline
         racket/file
         racket/list
         racket/port
         racket/string
         "contract-escalation.rkt"
         "selection-guard.rkt")

(provide diagnose-module
         diagnose-workload)

(define (sorted-unique xs)
  (sort (remove-duplicates xs) string<?))

(define (registry-entry registry module)
  (for/first ([e (in-list registry)]
              #:when (equal? (hash-ref e 'module) module))
    e))

(define (manifest-sources root)
  (define path (build-path root "tests" ".coverage-manifest.json"))
  (for/hash ([e (in-list (hash-ref (call-with-input-file path read-json) 'entries))])
    (values (hash-ref e 'test) (hash-ref e 'source "unknown"))))

(define (dynamic-markers root rel)
  (define path (build-path root rel))
  (if (not (file-exists? path))
      '()
      (for/list ([line (in-list (file->lines path))]
                 [i (in-naturals 1)]
                 #:when
                 (regexp-match?
                  #px"\\(dynamic-require|\\(make-base-namespace|\\(current-namespace|\\(namespace-anchor|\\(eval[ (]"
                  line))
        (hasheq 'path rel 'line i 'text (string-trim line)))))

(define (detector-info root projection sources test)
  (define owners (hash-ref projection 'owners '()))
  (define admission (hash-ref projection 'admission (hash)))
  (hasheq 'test
          test
          'manifest_source
          (hash-ref sources test "unattributed")
          'audited_owner
          (if (member test owners) #t #f)
          'admission
          (let ([state (hash-ref admission test 'not-owned)])
            (if (symbol? state)
                (symbol->string state)
                state))))

(define (diagnose-module root module #:registry [registry default-registry])
  (define inputs (repo-inputs root))
  (define projection (audit-projection root))
  (define sources (manifest-sources root))
  (define declared (hash-ref inputs 'declared (hash)))
  (define dependents (hash-ref inputs 'dependents (hash)))
  (define requires (hash-ref inputs 'requires (hash)))
  (define known-tests (hash-ref inputs 'known-tests (hash)))
  (define entry (registry-entry registry module))
  (define decision
    (contract-decision (list module)
                       registry
                       declared
                       dependents
                       requires
                       known-tests
                       #:manifest-status (hash-ref inputs 'manifest-status 'missing)
                       #:graph-failures (hash-ref inputs 'graph-failures '())))
  (define detectors (sorted-unique (hash-ref declared module '())))
  (define direct (sorted-unique (hash-ref dependents module '())))
  (hasheq 'module
          module
          'in_registry
          (if entry #t #f)
          'registry_kind
          (and entry (symbol->string (hash-ref entry 'kind 'unset)))
          'registry_contract_tests
          (if entry
              (sorted-unique (hash-ref entry 'tests '()))
              '())
          'registry_consumers
          (if entry
              (sorted-unique (hash-ref entry 'consumers '()))
              '())
          'declared_detectors
          (for/list ([t (in-list detectors)])
            (detector-info root projection sources t))
          'fan_in
          (length direct)
          'direct_dependents
          direct
          'decision_verdict
          (symbol->string (hash-ref decision 'verdict))
          'required
          (sorted-unique (hash-ref decision 'required '()))
          'escalations
          (for/list ([e (in-list (hash-ref decision 'escalations '()))])
            (hasheq 'code
                    (symbol->string (hash-ref e 'code))
                    'module
                    (hash-ref e 'module #f)
                    'detail
                    (hash-ref e 'detail "")
                    'tests
                    (hash-ref e 'tests '())))
          'dynamic_markers
          (append (dynamic-markers root module)
                  (append* (for/list ([d (in-list direct)])
                             (dynamic-markers root d))))))

(define (diagnose-workload root workload #:registry [registry default-registry])
  (for/list ([c (in-list (hash-ref workload 'cases))])
    (hasheq 'id
            (hash-ref c 'id)
            'source
            (hash-ref c 'source "")
            'landed_sha
            (hash-ref c 'landed_sha #f)
            'changed_files
            (sorted-unique (hash-ref c 'changed_files))
            'modules
            (for/list ([m (in-list (sorted-unique (hash-ref c 'changed_files)))])
              (diagnose-module root m #:registry registry)))))

(module+ main
  (define workload-path #f)
  (define root-path #f)
  (define revision #f)
  (define out-path #f)
  (command-line
   #:program "contract-coverage-diagnosis.rkt"
   #:once-each [("--workload") path "selector-origin workload JSON" (set! workload-path path)]
   [("--root") path "repository root to inspect" (set! root-path path)]
   [("--revision") sha "inspected revision" (set! revision sha)]
   [("--out") path "diagnosis JSON" (set! out-path path)]
   #:args ()
   (unless (and workload-path root-path revision out-path)
     (raise-user-error 'contract-coverage-diagnosis
                       "--workload, --root, --revision and --out are required"))
   (define root (string->path root-path))
   (define workload (call-with-input-file workload-path read-json))
   (define record
     (hasheq 'schema
             "cl5-contract-coverage-diagnosis/1"
             'revision
             revision
             'cases
             (diagnose-workload root workload)))
   (call-with-output-file out-path
                          (lambda (out)
                            (write-json record out)
                            (newline out))
                          #:exists 'truncate)
   (printf "diagnosed cases=~a revision=~a\n" (length (hash-ref record 'cases)) revision)))
