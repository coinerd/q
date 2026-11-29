#lang racket

;; CL5 Contract Repair A decision tests. These exercise the isolated contract
;; declaration and bridge only. No production selector, CI policy, scheduler or
;; admission record is changed by this file.

(require json
         rackunit
         racket/file
         racket/list
         racket/port
         racket/runtime-path
         racket/set
         racket/string
         racket/system
         "../scripts/cl5/contract-escalation.rkt"
         "../scripts/cl5/contract-repair-a-shadow.rkt"
         "../scripts/cl5/selection-guard.rkt")

(define-runtime-path repo-root "..")
(define provider "extensions/gsd/delivery-outcome.rkt")
(define coordinator "extensions/gsd/delivery-coordinator.rkt")
(define owner "tests/test-gsd-delivery-stop-decision.rkt")

;; The committed A-shadow record is pinned to an older revision. Re-derive it
;; from an archived tree at that revision, not from the current worktree; new
;; tests added after the record must not silently change its surface.
(define (shell-quote s)
  (string-append "'" (string-replace s "'" "'\\''") "'"))

(define (ensure-revision! revision)
  (define root (shell-quote (path->string repo-root)))
  (unless (system (format "git -C ~a cat-file -e ~a 2>/dev/null"
                          root
                          (shell-quote (string-append revision "^{commit}"))))
    ;; Shallow CI clones do not carry historical objects. Fetch the pinned
    ;; commit explicitly; never skip the reproducibility check.
    (unless (system
             (format "git -C ~a fetch --no-tags --depth 1 origin ~a" root (shell-quote revision)))
      (error 'ensure-revision! "could not fetch pinned revision ~a" revision))))

(define (call-with-pinned-tree revision f)
  (define tmp (make-temporary-file "cl5-a-shadow-pinned-~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (ensure-revision! revision)
                  (define command
                    (format "git -C ~a archive ~a | tar -x -C ~a"
                            (shell-quote (path->string repo-root))
                            (shell-quote revision)
                            (shell-quote (path->string tmp))))
                  (unless (system command)
                    (error 'call-with-pinned-tree "could not materialize revision ~a" revision))
                  (f tmp))
                (lambda () (delete-directory/files tmp))))

(define expected-required
  (sort (list "tests/test-gsd-author-repair-go.rkt"
              "tests/test-gsd-author-session-reclaim.rkt"
              "tests/test-gsd-auto-review-integration.rkt"
              "tests/test-gsd-auto-review-loop-contract.rkt"
              "tests/test-gsd-auto-review-loop.rkt"
              "tests/test-gsd-auto-review-production-contract.rkt"
              "tests/test-gsd-auto-review-production.rkt"
              "tests/test-gsd-campaign-decision.rkt"
              "tests/test-gsd-delivery-coordinator.rkt"
              "tests/test-gsd-delivery-finalize.rkt"
              "tests/test-gsd-delivery-ladder-wiring.rkt"
              "tests/test-gsd-delivery-runtime.rkt"
              owner
              "tests/test-gsd-go-orchestrator.rkt"
              "tests/test-gsd-lost-author-finish-contract.rkt"
              "tests/test-gsd-lost-author-finish.rkt"
              "tests/test-gsd-proactive-red-cancellation.rkt"
              "tests/test-gsd-proactive-red-go.rkt")
        string<?))

(define inputs (repo-inputs repo-root))
(define projection (audit-projection repo-root))
(define comprehensive (hash-ref inputs 'all-tests))

(test-case "registry declares the pure value boundary and its real consumers"
  (define entry
    (for/first ([e (in-list default-registry)]
                #:when (equal? (hash-ref e 'module) provider))
      e))
  (check-true (and entry #t))
  (check-equal? (hash-ref entry 'kind) 'protocol)
  (check-equal? (sort (hash-ref entry 'consumers) string<?)
                (sort (list coordinator
                            "extensions/gsd/go-orchestrator.rkt"
                            "extensions/gsd/delivery-finalize.rkt")
                      string<?))
  (check-equal? (hash-ref entry 'tests) (list owner)))

(test-case "provider change is covered with every declared consumer detector"
  (define decision (evaluate-contract-changes repo-root (list provider)))
  (check-equal? (hash-ref decision 'verdict) 'covered)
  (check-equal? (hash-ref decision 'escalations) '())
  (check-equal? (hash-ref decision 'required) expected-required)
  (define selected (contract-selection decision #:comprehensive comprehensive))
  (check-equal? (hash-ref selected 'instruction) 'run-required)
  (check-equal? (hash-ref selected 'tests) expected-required)
  (check-equal? (check-selection-instruction selected) '()))

(test-case "consumer and hidden-coupling changes remain outside the proven boundary"
  (for ([changed (in-list (list coordinator "extensions/gsd/review-checkpoint.rkt"))])
    (define decision (evaluate-contract-changes repo-root (list changed)))
    (check-eq? (hash-ref decision 'verdict) 'escalate changed)
    (define selected (contract-selection decision #:comprehensive comprehensive))
    (check-equal? (hash-ref selected 'instruction) 'run-comprehensive changed)
    (check-true (subset? (list->set (hash-ref decision 'required))
                         (list->set (hash-ref selected 'tests)))
                changed)))

(test-case "missing attribution, graph data or required files fail closed"
  (define base-args
    (list (list provider)
          default-registry
          (hash-ref inputs 'declared)
          (hash-ref inputs 'dependents)
          (hash-ref inputs 'requires)
          (hash-ref inputs 'known-tests)))
  (define manifest-bad (apply contract-decision base-args #:manifest-status 'missing))
  (check-eq? (hash-ref manifest-bad 'verdict) 'escalate)
  (define graph-bad (apply contract-decision base-args #:graph-failures (list provider)))
  (check-eq? (hash-ref graph-bad 'verdict) 'escalate)
  (define known-missing (hash-remove (hash-ref inputs 'known-tests) owner))
  (define required-bad
    (apply contract-decision
           (list (list provider)
                 default-registry
                 (hash-ref inputs 'declared)
                 (hash-ref inputs 'dependents)
                 (hash-ref inputs 'requires)
                 known-missing)))
  (check-eq? (hash-ref required-bad 'verdict) 'escalate)
  (for ([d (in-list (list manifest-bad graph-bad required-bad))])
    (define selected (contract-selection d #:comprehensive comprehensive))
    (check-equal? (hash-ref selected 'instruction) 'run-comprehensive)
    (check-equal? (check-selection-instruction selected) '()))
  (define unknown
    (contract-selection (hasheq 'verdict 'unrecognized 'required '() 'escalations '())
                        #:comprehensive comprehensive))
  (check-equal? (hash-ref unknown 'instruction) 'run-comprehensive)
  (define unusable
    (contract-selection (hasheq 'verdict 'covered 'required 'unresolved 'escalations '())
                        #:comprehensive comprehensive))
  (check-equal? (hash-ref unusable 'instruction) 'run-all)
  (check-equal? (hash-ref unusable 'tests) 'unresolved))

(test-case "guard confirms the provider's own admitted detector is selected"
  (define decision (evaluate-contract-changes repo-root (list provider)))
  (define selected (contract-selection decision #:comprehensive comprehensive))
  (define evidence
    (hasheq 'declared
            (hash-ref inputs 'declared)
            'owners
            (hash-ref projection 'owners)
            'admission
            (hash-ref projection 'admission)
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
            (hash-ref selected 'escalations)
            'shipped-selected
            (hash-ref selected 'tests)))
  (define guarded (guard-decision (list provider) evidence))
  (check-eq? (hash-ref guarded 'verdict) 'selected)
  (check-eq? (hash-ref guarded 'lane) 'quick)
  (check-true (and (member owner (hash-ref guarded 'selected)) #t))
  (check-equal? (hash-ref guarded 'claims) 'attribution-and-admission-only))

(test-case "shadow record is reproducible and preserves the comprehensive fallback"
  (define record (compute-shadow repo-root "pilot-revision"))
  (check-equal? (hash-ref record 'schema) "cl5-contract-repair-a-shadow/1")
  (check-equal? (map (lambda (c) (hash-ref c 'name)) (hash-ref record 'cases))
                '("provider" "consumer" "hidden-coupling"))
  (define by-name
    (for/hash ([c (in-list (hash-ref record 'cases))])
      (values (hash-ref c 'name) c)))
  (define provider-case (hash-ref by-name "provider"))
  (check-equal? (hash-ref provider-case 'contract_verdict) "covered")
  (check-equal? (hash-ref provider-case 'bridge_instruction) "run-required")
  (check-equal? (hash-ref provider-case 'required_count) 18)
  (check-equal? (hash-ref provider-case 'missing_required) '())
  (check-true (> (length (hash-ref provider-case 'unadmitted_required)) 0))
  (check-equal? (hash-ref provider-case 'shadow_instruction) "run-comprehensive")
  (for ([name (in-list '("consumer" "hidden-coupling"))])
    (define c (hash-ref by-name name))
    (check-equal? (hash-ref c 'contract_verdict) "escalate" name)
    (check-equal? (hash-ref c 'shadow_instruction) "run-comprehensive" name)))

(test-case "committed shadow result regenerates at the pinned revision"
  (define revision "019dd5b9fc36115103f98a708a785f5304de0620")
  (define record-path (build-path repo-root "docs" "reports" "CL5-CONTRACT-REPAIR-A-SHADOW.json"))
  (define report-path (build-path repo-root "docs" "reports" "CL5-CONTRACT-REPAIR-A-SHADOW.md"))
  (define record (call-with-input-file record-path read-json))
  (define report (file->string report-path))
  (define regenerated
    (call-with-pinned-tree revision
                           (lambda (pinned-root)
                             (call-with-output-string
                              (lambda (out)
                                (write-json (compute-shadow pinned-root revision) out))))))
  (check-equal? regenerated (file->string record-path))
  (check-equal? (hash-ref record 'evaluated_revision) revision)
  (define provider-case
    (for/first ([c (in-list (hash-ref record 'cases))]
                #:when (equal? (hash-ref c 'name) "provider"))
      c))
  (check-equal? (hash-ref provider-case 'shadow_instruction) "run-comprehensive")
  (check-equal? (hash-ref provider-case 'shadow_selected_count)
                (hash-ref record 'comprehensive_count))
  (check-true (regexp-match? #rx"shadow observation only" report))
  (check-true (regexp-match? #rx"No runner dispatch" report))
  (check-true (regexp-match? #rx"does \\*\\*not\\*\\* yet demonstrate safe cost" report)))
