#lang racket

;; CL5 Contract Repair Pilot B1 shadow-result fitness. The committed record is
;; pinned to the merged implementation revision and is re-derived from an
;; archived tree, not from this result branch's working tree.

(require json
         rackunit
         racket/file
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         "../scripts/cl5/contract-repair-b1-shadow.rkt")

(define-runtime-path repo-root "..")
(define revision "3e5deff4483faca68e689e220059c12cd335c274")
(define record-path (build-path repo-root "docs" "reports" "CL5-CONTRACT-REPAIR-B1-SHADOW.json"))
(define report-path (build-path repo-root "docs" "reports" "CL5-CONTRACT-REPAIR-B1-SHADOW.md"))

(define (shell-quote s)
  (string-append "'" (string-replace s "'" "'\\''") "'"))

(define (ensure-revision!)
  (define root (shell-quote (path->string repo-root)))
  (unless (system (format "git -C ~a cat-file -e ~a 2>/dev/null"
                          root
                          (shell-quote (string-append revision "^{commit}"))))
    (unless (system
             (format "git -C ~a fetch --no-tags --depth 1 origin ~a" root (shell-quote revision)))
      (error 'ensure-revision! "could not fetch pinned revision ~a" revision))))

(define (call-with-pinned-tree f)
  (define tmp (make-temporary-file "cl5-b1-shadow-pinned-~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  (ensure-revision!)
                  (define command
                    (format "git -C ~a archive ~a | tar -x -C ~a"
                            (shell-quote (path->string repo-root))
                            (shell-quote revision)
                            (shell-quote (path->string tmp))))
                  (unless (system command)
                    (error 'call-with-pinned-tree "could not materialize revision ~a" revision))
                  (f tmp))
                (lambda () (delete-directory/files tmp))))

(define committed-json (file->string record-path))
(define record (call-with-input-file record-path read-json))
(define report (file->string report-path))

(test-case "B1 shadow record regenerates byte-for-byte at the evaluated revision"
  (define regenerated
    (call-with-pinned-tree (lambda (pinned-root)
                             (call-with-output-string
                              (lambda (out)
                                (write-json (compute-shadow pinned-root revision) out))))))
  (check-equal? regenerated committed-json)
  (check-equal? (hash-ref record 'schema) "cl5-contract-repair-b1-shadow/1")
  (check-equal? (hash-ref record 'evaluated_revision) revision))

(test-case "B1 shadow records the real detector, closure and production call sites"
  (define closure (hash-ref record 'pure_closure))
  (check-equal? (hash-ref closure 'file_count) 3)
  (check-equal? (hash-ref closure 'capability_hits) '())
  (check-true (hash-ref closure 'no_forbidden_requires))
  (define production (hash-ref record 'production))
  (check-true (hash-ref production 'uses_pure_decision))
  (check-true (hash-ref production 'typed_source_guard)))

(test-case "B1 shadow covers every A1 negative in an executable owner"
  (for ([entry (in-list (hash-ref record 'negatives))])
    (check-true (or (hash-ref entry 'direct_test) (hash-ref entry 'integration_test))
                (hash-ref entry 'case))))

(test-case "B1 shadow keeps the detector unadmitted and comprehensive"
  (define admission (hash-ref record 'admission))
  (check-equal? (hash-ref admission 'status) "rejected")
  (check-equal? (hash-ref admission 'classification) "focused-unit")
  (check-equal? (hash-ref admission 'detection_power) "strong")
  (check-equal? (hash-ref admission 'shadow_lane) "run-comprehensive")
  (define authorization (hash-ref record 'authorization))
  (for ([key '(admission_table_changed? detector_admitted?
                                        required_ci_changed?
                                        scheduler_changed?
                                        selector_changed?)])
    (check-false (hash-ref authorization key) (format "~a" key))))

(test-case "B1 shadow does not register a new contract"
  (define contract (hash-ref record 'contract))
  (check-false (hash-ref contract 'new_module_registered?))
  (check-equal? (hash-ref contract 'verdict) "escalate"))

(test-case "B1 report states the non-authorization and exact-head CI history"
  (check-true (regexp-match? #rx"does \\*\\*not\\*\\* admit the detector" report))
  (check-true (regexp-match? #rx"Run `46265817683`" report))
  (check-true (regexp-match? #rx"not retries of a" report))
  (check-true (regexp-match? #rx"Shadow lane: `run-comprehensive`" report)))
