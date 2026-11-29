#lang racket/base

;; Evaluation-only shadow evidence for CL5 Contract Repair Pilot B1.
;; Reads the repository at --root and records the extracted detector, its pure
;; dependency closure, admission classification and the unchanged contract
;; bridge decision. It runs no tests and changes no policy, admission table,
;; selector, scheduler or workflow.

(require json
         racket/cmdline
         racket/file
         racket/format
         racket/list
         racket/string
         "../../util/sha256.rkt"
         "../testing/quick-audit.rkt"
         "contract-escalation.rkt")

(provide compute-shadow)

(define decision-module "extensions/gsd/delivery-retry-decision.rkt")
(define detector "tests/test-gsd-delivery-retry-decision.rkt")
(define integration "tests/test-gsd-auto-review-integration.rkt")
(define producer-consumer "extensions/gsd/review-checkpoint.rkt")
(define production-call-site "extensions/gsd/delivery-finalize.rkt")

(define negative-markers
  (list "mutated operator text"
        "each stale receipt identity"
        "missing, blank and malformed findings"
        "absent typed payload"
        "accessor corruption"))

(define (sorted-unique xs)
  (sort (remove-duplicates xs) string<?))

(define (list-digest xs)
  (sha256-hex (string->bytes/utf-8 (~s (sorted-unique xs)))))

(define (sym value)
  (if (symbol? value)
      (symbol->string value)
      value))

(define (jsonable value)
  (cond
    [(symbol? value) (symbol->string value)]
    [(hash? value)
     (for/hash ([(k v) (in-hash value)])
       (values k (jsonable v)))]
    [(list? value) (map jsonable value)]
    [else value]))

(define (escalation->json e)
  (hasheq 'code
          (sym (hash-ref e 'code))
          'module
          (jsonable (hash-ref e 'module #f))
          'detail
          (jsonable (hash-ref e 'detail ""))))

(define (source root rel)
  (file->string (build-path root rel)))

(define (has-marker? text marker)
  (regexp-match? (regexp (regexp-quote marker)) text))

(define (compute-shadow root revision)
  (define root* (simplify-path (path->complete-path root)))
  (define all-tests (hash-ref (repo-inputs root*) 'all-tests))
  (define closure (closure-of root* detector))
  (define scanned
    (for/list ([rel (in-list closure)])
      (define-values (hit? capability _line) (scan-file (build-path root* rel)))
      (hasheq 'file rel 'capability_hit (and hit? (format "~a" capability)))))
  (define hits (filter (lambda (h) (hash-ref h 'capability_hit)) scanned))
  (define state (owner-admission-state root* detector))
  (define decision-text (source root* decision-module))
  (define finalize-text (source root* production-call-site))
  (define checkpoint-text (source root* producer-consumer))
  (define test-text (source root* detector))
  (define integration-text (source root* integration))
  (define inputs (repo-inputs root*))
  (define contract-decision (evaluate-contract-changes root* (list decision-module)))
  (define registry-modules
    (for/list ([entry (in-list default-registry)])
      (hash-ref entry 'module)))
  (define pure-require-lines
    (for/list ([line (in-list (string-split decision-text "\n"))]
               #:when (regexp-match? #px"^\\s*\\(require" line))
      line))
  (hasheq
   'schema
   "cl5-contract-repair-b1-shadow/1"
   'evaluated_revision
   revision
   'decision_module
   decision-module
   'detector
   detector
   'retained_integration
   integration
   'detector_digest
   (sha256-hex (string->bytes/utf-8 (source root* detector)))
   'decision_digest
   (sha256-hex (string->bytes/utf-8 decision-text))
   'pure_closure
   (hasheq 'files
           closure
           'file_count
           (length closure)
           'file_digest
           (list-digest closure)
           'capability_scan
           scanned
           'capability_hits
           hits
           'require_lines
           pure-require-lines
           'no_forbidden_requires
           (and (null? hits)
                (= 1 (length pure-require-lines))
                (string-contains? (car pure-require-lines) "racket/string")))
   'production
   (hasheq 'decision_owner
           decision-module
           'decision_call_site
           producer-consumer
           'real_route_call_site
           production-call-site
           'uses_pure_decision
           (and (string-contains? checkpoint-text "(delivery-retry-decision kind data receipt)")
                (string-contains? finalize-text "resolve-review-checkpoint!")
                (string-contains? finalize-text "#:typed-source?"))
           'typed_source_guard
           (string-contains? finalize-text "#:typed-source?"))
   'negatives
   (for/list ([marker (in-list negative-markers)])
     (hasheq 'case
             marker
             'direct_test
             (has-marker? test-text marker)
             'integration_test
             (has-marker? integration-text marker)))
   'admission
   (hasheq 'owner
           detector
           'status
           (sym (admission-state-status state))
           'reason
           (admission-state-reason state)
           'classification
           "focused-unit"
           'detection_power
           "strong"
           'shadow_lane
           (sym (if (eq? (admission-state-status state) 'admitted) 'run-required 'run-comprehensive)))
   'contract
   (hasheq 'registry_modules
           registry-modules
           'new_module_registered?
           (member decision-module registry-modules)
           'verdict
           (sym (hash-ref contract-decision 'verdict))
           'escalations
           (map escalation->json (hash-ref contract-decision 'escalations))
           'comprehensive_count
           (length all-tests)
           'comprehensive_digest
           (list-digest all-tests))
   'authorization
   (hasheq 'admission_table_changed?
           #f
           'selector_changed?
           #f
           'required_ci_changed?
           #f
           'scheduler_changed?
           #f
           'detector_admitted?
           #f)))

(module+ main
  (define root-path #f)
  (define revision #f)
  (define out-path #f)
  (command-line
   #:program "contract-repair-b1-shadow.rkt"
   #:once-each [("--root") path "repository root" (set! root-path path)]
   [("--revision") sha "evaluated revision" (set! revision sha)]
   [("--out") path "shadow JSON" (set! out-path path)]
   #:args ()
   (unless (and root-path revision out-path)
     (raise-user-error 'shadow "--root, --revision and --out are required"))
   (define record (compute-shadow root-path revision))
   (call-with-output-file out-path (lambda (out) (write-json record out)) #:exists 'truncate/replace)
   (printf "shadow records=~a detector=~a admission=~a\n"
           (hash-ref record 'schema)
           detector
           (hash-ref (hash-ref record 'admission) 'status))))
