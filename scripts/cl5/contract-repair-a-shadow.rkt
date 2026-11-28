#lang racket/base

;; Evaluation-only shadow decision for CL5 Contract Repair Pilot A.
;; Reads the isolated contract declaration and writes a reproducible record.
;; It does not run tests, change selection policy, admission, CI or scheduling.

(require json
         racket/cmdline
         racket/file
         racket/format
         racket/list
         racket/match
         racket/runtime-path
         racket/string
         "../../util/sha256.rkt"
         "contract-escalation.rkt"
         "selection-guard.rkt")

(define-runtime-path this-file "contract-repair-a-shadow.rkt")
(define provider "extensions/gsd/delivery-outcome.rkt")

(provide compute-shadow)

(define shadow-cases
  (list (cons "provider" provider)
        (cons "consumer" "extensions/gsd/delivery-coordinator.rkt")
        (cons "hidden-coupling" "extensions/gsd/review-checkpoint.rkt")))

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
          (jsonable (hash-ref e 'detail ""))
          'tests
          (jsonable (hash-ref e 'tests '()))))

(define (guard->json g)
  (hasheq 'verdict
          (sym (hash-ref g 'verdict))
          'lane
          (sym (hash-ref g 'lane))
          'claims
          (sym (hash-ref g 'claims))
          'selected
          (hash-ref g 'selected)
          'escalations
          (map escalation->json (hash-ref g 'escalations))))

(define (case-record root inputs projection comprehensive name changed)
  (define decision (evaluate-contract-changes root (list changed)))
  (define bridge (contract-selection decision #:comprehensive comprehensive))
  (define required (hash-ref decision 'required))
  (define missing
    (for/list ([t (in-list required)]
               #:unless (file-exists? (build-path root t)))
      t))
  (define admission (hash-ref projection 'admission))
  (define owners (hash-ref projection 'owners))
  (define admitted
    (for/list ([t (in-list required)]
               #:when (and (member t owners) (eq? (hash-ref admission t 'missing) 'admitted)))
      t))
  (define unresolved
    (sort (remove-duplicates (append missing
                                     (filter (lambda (t) (not (member t admitted))) required)))
          string<?))
  (define bridge-escalated? (not (eq? (hash-ref bridge 'instruction) 'run-required)))
  (define shadow-instruction
    (if (or bridge-escalated? (pair? missing) (pair? unresolved)) 'run-comprehensive 'run-required))
  (define shadow-selected (if (eq? shadow-instruction 'run-comprehensive) comprehensive required))
  (define evidence
    (hasheq 'declared
            (hash-ref inputs 'declared)
            'owners
            owners
            'admission
            admission
            'dependents
            (hash-ref inputs 'dependents)
            'requires
            (hash-ref inputs 'requires)
            'manifest-status
            (hash-ref inputs 'manifest-status)
            'graph-parse-failures
            (hash-ref inputs 'graph-failures)
            'shipped-status
            'ok
            'shipped-error
            #f
            'shipped-escalations
            (hash-ref bridge 'escalations)
            'shipped-selected
            (hash-ref bridge 'tests)))
  (hasheq 'name
          name
          'changed
          changed
          'contract_verdict
          (sym (hash-ref decision 'verdict))
          'contract_escalations
          (map escalation->json (hash-ref decision 'escalations))
          'bridge_instruction
          (sym (hash-ref bridge 'instruction))
          'required
          required
          'required_count
          (length required)
          'required_digest
          (list-digest required)
          'missing_required
          missing
          'admitted_required
          admitted
          'unadmitted_required
          (sort (filter (lambda (t) (not (member t admitted))) required) string<?)
          'guard
          (guard->json (guard-decision (list changed) evidence))
          'shadow_instruction
          (sym shadow-instruction)
          'shadow_selected_count
          (length shadow-selected)
          'shadow_selected_digest
          (list-digest shadow-selected)))

(define (compute-shadow root revision)
  (define inputs (repo-inputs root))
  (define projection (audit-projection root))
  (define comprehensive (hash-ref inputs 'all-tests))
  (define record
    (hasheq 'schema
            "cl5-contract-repair-a-shadow/1"
            'evaluated_revision
            revision
            'provider
            provider
            'comprehensive_count
            (length comprehensive)
            'comprehensive_digest
            (list-digest comprehensive)
            'manifest_status
            (sym (hash-ref inputs 'manifest-status))
            'cases
            (for/list ([c (in-list shadow-cases)])
              (case-record root inputs projection comprehensive (car c) (cdr c)))))
  record)

(module+ main
  (define root-path #f)
  (define revision #f)
  (define out-path #f)
  (command-line
   #:program "contract-repair-a-shadow.rkt"
   #:once-each [("--root") path "repository root" (set! root-path path)]
   [("--revision") sha "evaluated revision" (set! revision sha)]
   [("--out") path "shadow JSON" (set! out-path path)]
   #:args ()
   (unless (and root-path revision out-path)
     (raise-user-error 'shadow "--root, --revision and --out are required"))
   (define record (compute-shadow root-path revision))
   (call-with-output-file out-path (lambda (out) (write-json record out)) #:exists 'truncate/replace)
   (printf "shadow records=~a cases=~a\n"
           (hash-ref record 'schema)
           (length (hash-ref record 'cases)))))
