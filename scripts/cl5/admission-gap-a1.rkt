#lang racket/base

;; Read-only Admission-Gap Assessment A1 for the 17 unadmitted tests required by
;; CL5 Contract Repair Pilot A. It combines repo-computed admission/suite facts
;; with manually reviewed obligation/detection classifications. It changes no
;; admission table, detector, selector, CI policy or repository source.

(require json
         racket/cmdline
         racket/file
         racket/format
         racket/list
         racket/path
         racket/runtime-path
         racket/string
         "../../util/sha256.rkt"
         "../testing/quick-audit.rkt"
         "selection-guard.rkt"
         "contract-escalation.rkt")

(provide compute-assessment)

(define-runtime-path this-file "admission-gap-a1.rkt")

(define shadow-record-rel "docs/reports/CL5-CONTRACT-REPAIR-A-SHADOW.json")
(define outcome-ids
  (list "delivery-outcome?"
        "delivery-outcome-kind"
        "delivery-outcome-message"
        "delivery-outcome-data"
        "delivery-stop-outcome"
        "review-rejected-message"))

(define outcome-rx
  (for/list ([id (in-list outcome-ids)])
    (cons id (pregexp (string-append "(^|[^a-zA-Z0-9_-])" (regexp-quote id) "([^a-zA-Z0-9_-]|$)")))))

;; Manually reviewed classifications. Evidence line numbers refer to the pinned
;; tree; admission and CI facts are recomputed below from the repo's own tools.
;; The full 17-entry table is kept as a list to make omissions visible in tests.
(define assessment-list
  (list (cons "tests/test-gsd-author-repair-go.rkt"
              (hasheq 'obligation
                      "Owned RED author repair with bounded review-infra retries"
                      'owner
                      "evidence-author-journal.rkt, delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-author-repair-go.rkt:35"
                        "tests/test-gsd-author-repair-go.rkt:336-470")))
        (cons "tests/test-gsd-author-session-reclaim.rkt"
              (hasheq 'obligation
                      "Lost author session reclaim and write-once receipt binding"
                      'owner
                      "evidence-author-journal.rkt, delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "effect-boundary-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-author-session-reclaim.rkt:152-200")))
        (cons "tests/test-gsd-auto-review-integration.rkt"
              (hasheq 'obligation
                      "Retry authorization reads typed payload identity, never the message"
                      'owner
                      "delivery-finalize.rkt consumer; delivery-outcome-data provider"
                      'detection
                      "strong"
                      'class
                      "focused-boundary-intent-effectful"
                      'candidate
                      "detector-extraction"
                      'evidence
                      '("tests/test-gsd-auto-review-integration.rkt:87-123"
                        "extensions/gsd/delivery-finalize.rkt:581-584")))
        (cons "tests/test-gsd-auto-review-loop-contract.rkt"
              (hasheq 'obligation
                      "Real Git reviewer dispatch, exit truth and prohibited publication refusal"
                      'owner
                      "review-dispatch.rkt, delivery-coordinator.rkt, verification-job.rkt"
                      'detection
                      "indirect"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-auto-review-loop-contract.rkt:372-558"
                        "tests/test-gsd-auto-review-loop-contract.rkt:564-587")))
        (cons "tests/test-gsd-auto-review-loop.rkt"
              (hasheq 'obligation
                      "End-to-end /go retry, real Verify chain and fresh r1 review"
                      'owner
                      "delivery-coordinator.rkt, review-dispatch.rkt, delivery-finalize.rkt"
                      'detection
                      "partial"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-auto-review-loop.rkt:371"
                        "tests/test-gsd-auto-review-loop.rkt:375"
                        "tests/test-gsd-auto-review-loop.rkt:436-471")))
        (cons "tests/test-gsd-auto-review-production-contract.rkt"
              (hasheq 'obligation
                      "Real Git execution, receipt binding and review-infra refusal"
                      'owner
                      "delivery-coordinator.rkt, review-dispatch.rkt"
                      'detection
                      "partial"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-auto-review-production-contract.rkt:339-352"
                        "tests/test-gsd-auto-review-production-contract.rkt:420-436")))
        (cons "tests/test-gsd-auto-review-production.rkt"
              (hasheq 'obligation
                      "Default production reviewer dispatch at exact head and replay"
                      'owner
                      "review-dispatch.rkt, delivery-coordinator.rkt"
                      'detection
                      "partial"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-auto-review-production.rkt:144-171")))
        (cons "tests/test-gsd-campaign-decision.rkt"
              (hasheq 'obligation
                      "Campaign decision matrix over durable record, lease and replay effects"
                      'owner
                      "campaign-decision.rkt, go-orchestrator.rkt, delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-campaign-decision.rkt:146-260"
                        "tests/test-gsd-campaign-decision-pure.rkt")))
        (cons "tests/test-gsd-delivery-coordinator.rkt"
              (hasheq 'obligation
                      "Journal-driven delivery stage machine and authenticated 'ok advance"
                      'owner
                      "delivery-coordinator.rkt consumer"
                      'detection
                      "partial"
                      'class
                      "effect-boundary-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-delivery-coordinator.rkt:243-347"
                        "tests/test-gsd-delivery-coordinator.rkt:104-241")))
        (cons "tests/test-gsd-delivery-finalize.rkt"
              (hasheq 'obligation
                      "Delivery provenance return value and failed-release diagnostics"
                      'owner
                      "delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "effect-boundary-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-delivery-finalize.rkt:69-127"
                        "tests/test-gsd-delivery-finalize.rkt:206-315")))
        (cons "tests/test-gsd-delivery-ladder-wiring.rkt"
              (hasheq 'obligation
                      "Native ladder wiring and typed non-shelling refusal"
                      'owner
                      "delivery-coordinator.rkt effect inputs"
                      'detection
                      "indirect"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-delivery-ladder-wiring.rkt:901-934")))
        (cons "tests/test-gsd-delivery-runtime.rkt"
              (hasheq 'obligation
                      "Campaign loop refuses fabricated delivery progress and maps typed stops"
                      'owner
                      "go-orchestrator.rkt, delivery-handoff.rkt"
                      'detection
                      "partial"
                      'class
                      "broad-integration"
                      'candidate
                      "detector-extraction"
                      'evidence
                      '("tests/test-gsd-delivery-runtime.rkt:236-296"
                        "tests/test-gsd-delivery-runtime.rkt:421-473")))
        (cons "tests/test-gsd-go-orchestrator.rkt"
              (hasheq 'obligation
                      "Wave/campaign orchestration, leases and freshness gates"
                      'owner
                      "go-orchestrator.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-go-orchestrator.rkt:330-360"
                        "tests/test-gsd-go-orchestrator.rkt:747-1038")))
        (cons "tests/test-gsd-lost-author-finish-contract.rkt"
              (hasheq 'obligation
                      "Required-PR lost-author finish with real Verify and proof identity"
                      'owner
                      "author-session-recovery.rkt, delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "effect-boundary-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-lost-author-finish-contract.rkt:72-106"
                        "tests/test-gsd-lost-author-finish-contract.rkt:139-186")))
        (cons "tests/test-gsd-lost-author-finish.rkt"
              (hasheq 'obligation
                      "Full lost-author finish, crash replay and concurrent finisher safety"
                      'owner
                      "author-session-recovery.rkt, delivery-finalize.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-lost-author-finish.rkt:69-106")))
        (cons "tests/test-gsd-proactive-red-cancellation.rkt"
              (hasheq 'obligation
                      "Owned RED cancellation reaps its child without touching ambient work"
                      'owner
                      "go-orchestrator.rkt, verification-job.rkt, red-checkpoint.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-proactive-red-cancellation.rkt:120"
                        "tests/test-gsd-proactive-red-cancellation.rkt:158-178")))
        (cons "tests/test-gsd-proactive-red-go.rkt"
              (hasheq 'obligation
                      "Owned RED policy ordering and at-most-once implementation launch"
                      'owner
                      "go-orchestrator.rkt, author-execution.rkt"
                      'detection
                      "none"
                      'class
                      "broad-integration"
                      'candidate
                      #f
                      'evidence
                      '("tests/test-gsd-proactive-red-go.rkt:96-119")))))

(define (sorted-unique xs)
  (sort (remove-duplicates xs) string<?))

(define (header-field path tag)
  (define rx (regexp (string-append "@" tag " +([^ \n]+)")))
  (for/first ([line (in-list (take (file->lines path) (min 20 (length (file->lines path)))))]
              #:when (regexp-match rx line))
    (cadr (regexp-match rx line))))

(define (shadow-unadmitted root)
  (define shadow (call-with-input-file (build-path root shadow-record-rel) read-json))
  (define provider-case
    (for/first ([c (in-list (hash-ref shadow 'cases))]
                #:when (equal? (hash-ref c 'name) "provider"))
      c))
  (sorted-unique (hash-ref provider-case 'unadmitted_required)))

(define (source-identifier-hits root)
  (for/list ([f (in-directory root)]
             #:when (and (regexp-match? #rx"[.]rkt$" (path->string f))
                         (let ([rel (path->string (find-relative-path (simplify-path root)
                                                                      (simplify-path f)))])
                           (not (or (string-prefix? rel "tests/")
                                    (string-prefix? rel "scripts/")
                                    (string-prefix? rel "docs/")
                                    (string-prefix? rel "artifacts/")
                                    (string-contains? rel "/compiled/"))))))
    (define rel (path->string (find-relative-path (simplify-path root) (simplify-path f))))
    (define indexed-lines
      (for/list ([line (in-list (file->lines f))]
                 [i (in-naturals 1)])
        (cons i line)))
    (define hits
      (for*/list ([entry (in-list indexed-lines)]
                  [id (in-list outcome-ids)]
                  #:when (let ([line (cdr entry)])
                           (and (or (string-contains? line "delivery-")
                                    (string-contains? line "review-rejected"))
                                (regexp-match? (cdr (assoc id outcome-rx)) line))))
        (hasheq 'id id 'line (car entry) 'text (string-trim (cdr entry)))))
    (and (pair? hits) (hasheq 'module rel 'hits hits))))

(define (assess-test root projection test)
  (define info (cdr (assoc test assessment-list)))
  (define owners (hash-ref projection 'owners '()))
  (define admission (hash-ref projection 'admission (hash)))
  (define-values (own-hit? own-capability own-count) (scan-file (build-path root test)))
  (define closure (closure-of root test))
  (define closure-hits
    (for/list ([m (in-list closure)]
               #:when (let-values ([(h? _c _n) (scan-file (build-path root m))])
                        h?))
      m))
  (define speed (or (header-field test "speed") "unspecified"))
  (define boundary (or (header-field test "boundary") "unspecified"))
  (define ci-lane (if (equal? speed "slow") "scheduled-full-regression-only" "required-pr-fast"))
  (define reason
    (cond
      [(not (member test owners)) "missing-owner"]
      [(not (eq? (hash-ref admission test 'missing) 'admitted)) "stale-or-review-required"]
      [else "admitted"]))
  (hasheq 'test
          test
          'obligation
          (hash-ref info 'obligation)
          'owner
          (hash-ref info 'owner)
          'ci_lane
          ci-lane
          'ci_evidence
          (list (format "~a: @speed ~a @boundary ~a" test speed boundary)
                "ci.yml:625 ./qt --lane fast"
                "full-plan.rkt:2207 required-offline-suites"
                "full-regression.yml:65 --suite all")
          'admission_reason
          reason
          'admission_evidence
          (hasheq 'owner_member
                  (and (member test owners) #t)
                  'admission_state
                  (symbol->string (hash-ref admission test 'missing))
                  'own_capability_hit
                  (and own-hit? (symbol->string own-capability))
                  'own_capability_hit_line
                  own-count
                  'closure_size
                  (length closure)
                  'closure_files_with_hits
                  (length closure-hits)
                  'record
                  "tests/.quick-admission.rktd")
          'detection_power
          (hash-ref info 'detection)
          'classification
          (hash-ref info 'class)
          'candidate
          (hash-ref info 'candidate)
          'evidence
          (hash-ref info 'evidence)))

(define candidates
  (list (hasheq 'test
                "tests/test-gsd-auto-review-integration.rkt"
                'repair
                "detector-extraction"
                'predicate
                (string-append "(delivery-retry-decision kind data receipt) -> 'advance only when "
                               "kind='review-rejected, data is a hash whose "
                               "head/branch/attempt-id/attempt-fence match receipt, postmerge is #f, "
                               "and normalize-review-findings on data.findings is non-empty; "
                               "otherwise 'blocked")
                'must_fail
                '("message text mutated but typed identity and findings valid => still advance"
                  "typed identity stale => blocked"
                  "missing or empty findings => blocked"
                  "data #f with message fallback => blocked"
                  "accessor returns message instead of typed hash => blocked")
                'purity
                "no journal, temp dir, subprocess, Git, parameter or clock in closure")
        (hasheq
         'test
         "tests/test-gsd-delivery-runtime.rkt"
         'repair
         "detector-extraction"
         'predicate
         (string-append "(coordinator-checkpoint-decision kind before after cancelled) -> "
                        "'cancelled when cancelled; 'advance only for 'ok or "
                        "'review-infra-retry when the durable journal advanced; "
                        "'blocked otherwise; blocked reason uses a generic readback text for "
                        "'delivered and honest-blocked-reason(delivery-outcome-message) for other "
                        "valid outcomes")
         'must_fail
         '("'ok with no durable journal advance => advance"
           "'review-infra-retry with no durable journal advance => advance"
           "kind accessor swapped with message changes a non-'delivered blocked reason"
           "'delivered surfaces the outcome message instead of generic readback reason"
           "constructor loses typed payload identity for review-rejected")
         'purity
         "no campaign loop effects; decision consumes already-observed before/after readbacks")))

(define semantic-consumer-classification
  (list (hasheq 'module
                "extensions/gsd/delivery-outcome.rkt"
                'status
                "provider"
                'basis
                "exports the outcome constructors, accessors and classifier")
        (hasheq 'module
                "extensions/gsd/delivery-coordinator.rkt"
                'status
                "confirmed-consumer"
                'basis
                "requires provider and calls delivery-stop-outcome at three effect boundaries")
        (hasheq 'module
                "extensions/gsd/delivery-finalize.rkt"
                'status
                "confirmed-consumer"
                'basis
                "reads delivery-outcome data/message/kind for retry authorization")
        (hasheq 'module
                "extensions/gsd/go-orchestrator.rkt"
                'status
                "import-only-declared-consumer"
                'basis
                "only-in import list at lines 88-90; no outcome call sites found")))

(define (compute-assessment root revision)
  (define root* (simplify-path (path->complete-path root)))
  (define projection (audit-projection root*))
  (define unadmitted (shadow-unadmitted root*))
  (unless (equal? (sort (map car assessment-list) string<?) unadmitted)
    (error 'compute-assessment "assessment list does not match shadow unadmitted set"))
  (hasheq
   'schema
   "cl5-admission-gap-a1/1"
   'revision
   revision
   'shadow_record_sha256
   (sha256-hex (string->bytes/utf-8 (file->string (build-path root* shadow-record-rel))))
   'declared_consumers
   (list "extensions/gsd/delivery-coordinator.rkt"
         "extensions/gsd/go-orchestrator.rkt"
         "extensions/gsd/delivery-finalize.rkt")
   'semantic_consumer_evidence
   (hasheq
    'provider_exports
    (list "extensions/gsd/delivery-outcome.rkt:22-28")
    'coordinator_reexport
    (list "extensions/gsd/delivery-coordinator.rkt:61-68"
          "extensions/gsd/delivery-coordinator.rkt:74-81"
          "extensions/gsd/delivery-coordinator.rkt:101-102")
    'identifier_scan
    (filter values (source-identifier-hits root*))
    'classification
    semantic-consumer-classification
    'limitation
    "identifier scan includes import lists; go-orchestrator is import-only and is not counted as a confirmed semantic consumer")
   'gap_reasons
   (list "missing-owner"
         "capability hits on each owner's executed path"
         "contract registry declares only the provider's admitted detector")
   'tests
   (for/list ([t (in-list unadmitted)])
     (assess-test root* projection t))
   'candidate_recommendations
   candidates
   'no_reduction
   "All 17 remain unadmitted in this assessment; comprehensive fallback stays required."))

(module+ main
  (define root #f)
  (define revision #f)
  (define out #f)
  (command-line #:program "admission-gap-a1.rkt"
                #:once-each [("--root") path "repository root" (set! root path)]
                [("--revision") sha "pinned revision" (set! revision sha)]
                [("--out") path "assessment JSON" (set! out path)]
                #:args ()
                (unless (and root revision out)
                  (raise-user-error 'admission-gap-a1 "--root, --revision and --out are required"))
                (define record (compute-assessment root revision))
                (call-with-output-file out
                                       (lambda (o)
                                         (write-json record o)
                                         (newline o))
                                       #:exists 'truncate/replace)
                (printf "admission-gap-a1 tests=~a candidates=~a\n"
                        (length (hash-ref record 'tests))
                        (length (hash-ref record 'candidate_recommendations)))))
