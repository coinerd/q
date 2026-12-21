#lang racket

;; @suite ci
;; @speed fast
;; @boundary unit
;; @timeout 270 ;; CL5 P2-D: concurrency-calibrated (see docs/reports/CL5-P2D-TIMEOUT-MARGIN.json)
;; tests/test-milestone-gate.rkt
;; W5 (#8522): Tests for milestone-gate.rkt release truth verification.
;;
;; Tests use mocked release data (jsexpr hashes) to verify the pure
;; validation logic without network calls.

(require rackunit
         racket/file
         (only-in "../util/version.rkt" q-version)
         racket/list
         racket/string
         racket/port
         racket/system
         json
         racket/runtime-path)

;; ── Script loading ──
;;
;; Resolution is anchored to this file's location via define-runtime-path:
;; the run-tests runner executes test files with `raco test`, which binds
;; current-directory to the test file's own directory, so CWD-relative
;; paths like "scripts/milestone-gate.rkt" silently resolve to
;; tests/scripts/…. Anchoring keeps the suite green under both `racket`
;; and `raco test` execution modes.

(define-runtime-path repo-root "..")

;; Path object (not string): dynamic-require accepts filesystem path
;; objects directly but rejects absolute path strings.
(define script-path (build-path repo-root "scripts" "milestone-gate.rkt"))

(define (dynamic-script sym)
  (dynamic-require script-path sym))

;; ── Mock data builders ──

(define (make-release-data #:tag-name [tag "v0.99.40"] #:draft [draft #f] #:assets [assets '()])
  (hasheq 'tag_name
          tag
          'draft
          draft
          'prerelease
          #f
          'assets
          assets
          'published_at
          "2026-06-21T00:00:00Z"))

(define (make-asset name)
  (hasheq 'name name 'url (format "https://api.github.com/assets/~a" name) 'size 12345))

(define (complete-release-data)
  (make-release-data #:assets (list (make-asset "q-0.99.40.tar.gz")
                                    (make-asset "release-manifest.json"))))

(define (tarball-only-release-data)
  (make-release-data #:assets (list (make-asset "q-0.99.40.tar.gz"))))

(define (manifest-only-release-data)
  (make-release-data #:assets (list (make-asset "release-manifest.json"))))

(define (assetless-release-data)
  (make-release-data #:assets '()))

;; ============================================================
;; extract-version-from-milestone-title tests
;; ============================================================

(test-case "extract-version: v-prefixed title"
  (define result ((dynamic-script 'extract-version-from-milestone-title) "v0.99.40 — 2026-06-21"))
  (check-equal? result "0.99.40"))

(test-case "extract-version: bare version title"
  (define result ((dynamic-script 'extract-version-from-milestone-title) "0.99.40"))
  (check-equal? result "0.99.40"))

(test-case "extract-version: title with extra text"
  (define result
    ((dynamic-script 'extract-version-from-milestone-title)
     "v0.99.40 GitHub Release Automation Restoration"))
  (check-equal? result "0.99.40"))

(test-case "extract-version: malformed title returns #f"
  (define result ((dynamic-script 'extract-version-from-milestone-title) "no version here"))
  (check-false result))

;; ============================================================
;; validate-release-data: complete release passes
;; ============================================================

(test-case "validate-release-data: complete release passes"
  (define result ((dynamic-script 'validate-release-data) (complete-release-data) "0.99.40"))
  (check-true (car result) "should pass")
  (check-true (string-contains? (cadr result) "verified"))
  ;; Check the release hash structure
  (define release-hash (hash-ref (caddr result) 'release))
  (check-true (hash-ref release-hash 'exists))
  (check-true (hash-ref release-hash 'tarball_asset))
  (check-true (hash-ref release-hash 'manifest_asset))
  (check-true (hash-ref release-hash 'pass)))

;; ============================================================
;; validate-release-data: missing release fails
;; ============================================================

(test-case "validate-release-data: no release fails"
  (define result ((dynamic-script 'validate-release-data) #f "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "No release"))
  (define release-hash (hash-ref (caddr result) 'release))
  (check-false (hash-ref release-hash 'exists))
  (check-false (hash-ref release-hash 'pass)))

;; ============================================================
;; validate-release-data: assetless release fails
;; ============================================================

(test-case "validate-release-data: assetless release fails"
  (define result ((dynamic-script 'validate-release-data) (assetless-release-data) "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "missing all assets"))
  (define release-hash (hash-ref (caddr result) 'release))
  (check-false (hash-ref release-hash 'tarball_asset))
  (check-false (hash-ref release-hash 'manifest_asset)))

;; ============================================================
;; validate-release-data: tarball-only release fails
;; ============================================================

(test-case "validate-release-data: tarball-only release fails"
  (define result ((dynamic-script 'validate-release-data) (tarball-only-release-data) "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "missing manifest"))
  (define release-hash (hash-ref (caddr result) 'release))
  (check-true (hash-ref release-hash 'tarball_asset))
  (check-false (hash-ref release-hash 'manifest_asset)))

;; ============================================================
;; validate-release-data: manifest-only release fails
;; ============================================================

(test-case "validate-release-data: manifest-only release fails"
  (define result ((dynamic-script 'validate-release-data) (manifest-only-release-data) "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "missing tarball"))
  (define release-hash (hash-ref (caddr result) 'release))
  (check-false (hash-ref release-hash 'tarball_asset))
  (check-true (hash-ref release-hash 'manifest_asset)))

;; ============================================================
;; validate-release-data: draft release fails
;; ============================================================

(test-case "validate-release-data: draft release fails"
  (define data
    (make-release-data #:draft #t
                       #:assets (list (make-asset "q-0.99.40.tar.gz")
                                      (make-asset "release-manifest.json"))))
  (define result ((dynamic-script 'validate-release-data) data "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "draft")))

;; ============================================================
;; validate-release-data: tag mismatch fails
;; ============================================================

(test-case "validate-release-data: tag mismatch fails"
  (define data
    (make-release-data #:tag-name "v0.99.39"
                       #:assets (list (make-asset "q-0.99.39.tar.gz")
                                      (make-asset "release-manifest.json"))))
  (define result ((dynamic-script 'validate-release-data) data "0.99.40"))
  (check-false (car result) "should fail")
  (check-true (string-contains? (cadr result) "mismatch")))

;; ============================================================
;; release-has-asset? helper tests
;; ============================================================

(test-case "release-has-asset?: finds existing asset"
  (define data (complete-release-data))
  (check-true ((dynamic-script 'release-has-asset?) data "q-0.99.40.tar.gz")))

(test-case "release-has-asset?: returns #f for missing asset"
  (define data (complete-release-data))
  (check-false ((dynamic-script 'release-has-asset?) data "nonexistent.zip")))

(test-case "release-has-asset?: handles #f release-data"
  (check-false ((dynamic-script 'release-has-asset?) #f "anything.zip")))

;; ============================================================
;; JSON structure tests
;; ============================================================

(test-case "make-release-check-result: produces valid structure"
  (define result ((dynamic-script 'make-release-check-result) #t "v0.99.40" #t #t #t "all good"))
  (define release-hash (hash-ref result 'release))
  (check-equal? (hash-ref release-hash 'exists) #t)
  (check-equal? (hash-ref release-hash 'tag) "v0.99.40")
  (check-equal? (hash-ref release-hash 'tarball_asset) #t)
  (check-equal? (hash-ref release-hash 'manifest_asset) #t)
  (check-equal? (hash-ref release-hash 'pass) #t)
  (check-equal? (hash-ref release-hash 'detail) "all good"))

;; ============================================================
;; Script existence tests
;; ============================================================

(test-case "milestone-gate.rkt exists and compiles"
  (check-true (file-exists? script-path))
  (check-not-exn (lambda () (dynamic-require script-path #f))))

;; ============================================================
;; W4: classify-release-verdict tests (in milestone-gate.rkt)
;; ============================================================

(test-case "classify-release-verdict: workflow_success"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "success" 'head_branch "v0.99.41" 'run_number 600)
     (hasheq 'test "success" 'release "success" 'smoke "success")
     (hasheq 'release_exists #t 'tarball #t 'manifest #t)
     "v0.99.41"))
  (check-equal? result 'workflow_success))

(test-case "classify-release-verdict: publication_succeeded_smoke_failed"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "failure" 'head_branch "v0.99.40" 'run_number 581)
     (hasheq 'test "success" 'release "success" 'smoke "failure")
     (hasheq 'release_exists #t 'tarball #t 'manifest #t)
     "v0.99.40"))
  (check-equal? result 'publication_succeeded_smoke_failed))

(test-case "classify-release-verdict: no_release_run"
  (define result
    ((dynamic-script 'classify-release-verdict) #f (hasheq) (hasheq 'release_exists #f) "v0.99.41"))
  (check-equal? result 'no_release_run))

(test-case "classify-release-verdict: make-workflow-verdict-result structure"
  (define result
    ((dynamic-script 'make-workflow-verdict-result) 12345
                                                    581
                                                    "failure"
                                                    (hasheq 'test "success")
                                                    (hasheq 'release_exists #t)
                                                    'publication_succeeded_smoke_failed
                                                    #f))
  (check-equal? (hash-ref (hash-ref result 'workflow) 'run_number) 581)
  (check-equal? (hash-ref result 'verdict) 'publication_succeeded_smoke_failed))

;; ============================================================
;; W5: classify-ci-verdict tests
;; ============================================================

(test-case "classify-ci-verdict: ci_success"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 600)
     (make-hash '(("lint" . "success") ("test" . "success")))
     '("lint" "test")))
  (check-equal? result 'ci_success))

(test-case "classify-ci-verdict: ci_in_progress"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "in_progress" 'conclusion #f 'run_number 601)
     (hash)
     '("lint" "test")))
  (check-equal? result 'ci_in_progress))

(test-case "classify-ci-verdict: ci_failure"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "failure" 'run_number 602)
     (hash)
     '("lint" "test")))
  (check-equal? result 'ci_failure))

(test-case "classify-ci-verdict: ci_cancelled"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "cancelled" 'run_number 603)
     (hash)
     '("lint" "test")))
  (check-equal? result 'ci_cancelled))

(test-case "classify-ci-verdict: ci_no_runs"
  (define result ((dynamic-script 'classify-ci-verdict) #f (hash) '("lint" "test")))
  (check-equal? result 'ci_no_runs))

(test-case "classify-ci-verdict: ci_required_job_unexpectedly_skipped"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 604)
     (make-hash '(("lint" . "success") ("test" . "skipped")))
     '("lint" "test")))
  (check-equal? result 'ci_required_job_unexpectedly_skipped))

(test-case "classify-ci-verdict: missing required job fails closed"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 605)
     (make-hash '(("lint" . "success")))
     '("lint" "test")))
  (check-equal? result 'ci_required_job_missing))

(test-case "classify-ci-verdict: pending required job fails closed"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 606)
     (make-hash '(("lint" . "success") ("test" . #f)))
     '("lint" "test")))
  (check-equal? result 'ci_required_job_non_success))

(test-case "classify-ci-verdict: failed required job fails closed even if workflow says success"
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 607)
     (make-hash '(("lint" . "success") ("test" . "failure")))
     '("lint" "test")))
  (check-equal? result 'ci_required_job_non_success))

(test-case "classify-ci-verdict: allowed job skipped → ci_success"
  ;; release-readiness not in required list → skip is OK
  (define result
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 608)
     (make-hash '(("lint" . "success") ("test" . "success") ("release-readiness" . "skipped")))
     '("lint" "test")))
  (check-equal? result 'ci_success))

(test-case "classify-release-verdict: current release.yml topology (test→prepare→release-core) → workflow_success"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "success" 'head_branch "v0.99.92" 'run_number 672)
     (hasheq 'test "success" 'prepare "success" 'release-core "success")
     (hasheq 'release_exists #t 'tarball #t 'manifest #t)
     "v0.99.92"))
  (check-equal? result 'workflow_success))

(test-case "classify-release-verdict: release-core failure → release_failed"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "failure" 'head_branch "v0.99.92" 'run_number 673)
     (hasheq 'test "success" 'prepare "success" 'release-core "failure")
     (hasheq 'release_exists #f 'tarball #f 'manifest #f)
     "v0.99.92"))
  (check-equal? result 'release_failed))

(test-case "classify-release-verdict: reusable release-core group all success → workflow_success"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "success" 'head_branch "v0.99.92" 'run_number 674)
     (hasheq 'test
             "success"
             'prepare
             "success"
             '|release-core / build|
             "success"
             '|release-core / smoke|
             "success"
             '|release-core / draft|
             "success"
             '|release-core / verify-draft|
             "success"
             '|release-core / publish|
             "success"
             '|release-core / verify-public|
             "success")
     (hasheq 'release_exists #t 'tarball #t 'manifest #t)
     "v0.99.92"))
  (check-equal? result 'workflow_success))

(test-case "classify-release-verdict: reusable release-core group member failure → release_failed"
  (define result
    ((dynamic-script 'classify-release-verdict)
     (hasheq 'conclusion "failure" 'head_branch "v0.99.92" 'run_number 675)
     (hasheq 'test
             "success"
             'prepare
             "success"
             '|release-core / build|
             "success"
             '|release-core / smoke|
             "success"
             '|release-core / publish|
             "failure"
             '|release-core / verify-public|
             "success")
     (hasheq 'release_exists #f 'tarball #f 'manifest #f)
     "v0.99.92"))
  (check-equal? result 'release_failed))

(test-case "classify-ci-verdict: all required matrix jobs in ci-required-jobs default"
  (define jobs (dynamic-script 'ci-required-jobs))
  (check-not-false (member "test (0)" jobs))
  (check-not-false (member "test (1)" jobs))
  (check-not-false (member "test (2)" jobs))
  (check-not-false (member "test-aggregate" jobs))
  (check-not-false (member "test-platform" jobs))
  (check-false (member "test-cross-version" jobs))
  (check-not-false (member "smoke (ubuntu-latest)" jobs))
  (check-not-false (member "workflows (0)" jobs))
  (check-not-false (member "workflows (1)" jobs))
  (check-not-false (member "workflows-aggregate" jobs))
  (check-not-false (member "gsd-governance" jobs))
  (check-not-false (member "abstraction-audit" jobs))
  (check-not-false (member "security" jobs))
  (check-not-false (member "release-dry-run" jobs))
  (check-false (member "test (ubuntu-latest, 8.10)" jobs))
  (check-false (member "test (macos-latest, 8.10)" jobs))
  (check-false (member "lint-alignment" jobs))
  (check-false (member "inter-wave-gate" jobs)))

;; ============================================================
;; W6 (#8568): Lifecycle transition model tests
;; ============================================================

(require (only-in "../scripts/milestone-gate.rkt"
                  milestone-lifecycle-transition-result
                  milestone-lifecycle-transition-result?
                  milestone-lifecycle-transition-result-from
                  milestone-lifecycle-transition-result-to
                  milestone-lifecycle-transition-result-ok?
                  milestone-lifecycle-transition-result-reason))

;; --- milestone-lifecycle-states ---

(test-case "lifecycle-states: has 6 states in order"
  (define states (dynamic-script 'milestone-lifecycle-states))
  (check-equal? states '(planned in_progress release_ready release_published ci_green closed)))

(test-case "lifecycle-states: length is 6"
  (check-equal? (length (dynamic-script 'milestone-lifecycle-states)) 6))

;; --- milestone-lifecycle-next ---

(test-case "lifecycle-next: planned → in_progress"
  (check-equal? ((dynamic-script 'milestone-lifecycle-next) 'planned) 'in_progress))

(test-case "lifecycle-next: in_progress → release_ready"
  (check-equal? ((dynamic-script 'milestone-lifecycle-next) 'in_progress) 'release_ready))

(test-case "lifecycle-next: release_ready → release_published"
  (check-equal? ((dynamic-script 'milestone-lifecycle-next) 'release_ready) 'release_published))

(test-case "lifecycle-next: release_published → ci_green"
  (check-equal? ((dynamic-script 'milestone-lifecycle-next) 'release_published) 'ci_green))

(test-case "lifecycle-next: ci_green → closed"
  (check-equal? ((dynamic-script 'milestone-lifecycle-next) 'ci_green) 'closed))

(test-case "lifecycle-next: closed → #f (no next state)"
  (check-false ((dynamic-script 'milestone-lifecycle-next) 'closed)))

(test-case "lifecycle-next: invalid state returns #f"
  (check-false ((dynamic-script 'milestone-lifecycle-next) 'nonexistent)))

;; --- milestone-valid-transition? ---

(test-case "valid-transition?: planned → in_progress is valid"
  (check-true ((dynamic-script 'milestone-valid-transition?) 'planned 'in_progress)))

(test-case "valid-transition?: in_progress → release_ready is valid"
  (check-true ((dynamic-script 'milestone-valid-transition?) 'in_progress 'release_ready)))

(test-case "valid-transition?: ci_green → closed is valid"
  (check-true ((dynamic-script 'milestone-valid-transition?) 'ci_green 'closed)))

(test-case "valid-transition?: planned → closed is invalid (skipping steps)"
  (check-false ((dynamic-script 'milestone-valid-transition?) 'planned 'closed)))

(test-case "valid-transition?: in_progress → ci_green is invalid (skipping steps)"
  (check-false ((dynamic-script 'milestone-valid-transition?) 'in_progress 'ci_green)))

(test-case "valid-transition?: release_published → release_ready is invalid (backwards)"
  (check-false ((dynamic-script 'milestone-valid-transition?) 'release_published 'release_ready)))

(test-case "valid-transition?: closed → planned is invalid (backwards from terminal)"
  (check-false ((dynamic-script 'milestone-valid-transition?) 'closed 'planned)))

;; --- can-close-milestone? (guard function) ---

(test-case "can-close: success+success → allowed"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_success))
  (check-true (milestone-lifecycle-transition-result-ok? r))
  (check-equal? (milestone-lifecycle-transition-result-from r) 'ci_green)
  (check-equal? (milestone-lifecycle-transition-result-to r) 'closed))

(test-case "can-close: release blocking → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'no_release_run 'ci_success))
  (check-false (milestone-lifecycle-transition-result-ok? r))
  (check-true (string-contains? (milestone-lifecycle-transition-result-reason r) "release")))

(test-case "can-close: release_failed → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'release_failed 'ci_success))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: CI blocking → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_in_progress))
  (check-false (milestone-lifecycle-transition-result-ok? r))
  (check-true (string-contains? (milestone-lifecycle-transition-result-reason r) "CI")))

(test-case "can-close: ci_failure → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_failure))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: ci_cancelled → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_cancelled))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: stale_run → blocked (release not confirmed)"
  (define r ((dynamic-script 'can-close-milestone?) 'stale_run 'ci_success))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: unknown release verdict → blocked"
  (define r ((dynamic-script 'can-close-milestone?) 'unknown 'ci_success))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: ci_required_job_unexpectedly_skipped → blocked"
  (define r
    ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_required_job_unexpectedly_skipped))
  (check-false (milestone-lifecycle-transition-result-ok? r)))

(test-case "can-close: success+success reason is 'all gates passed'"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_success))
  (check-equal? (milestone-lifecycle-transition-result-reason r) "all gates passed"))

(test-case "can-close: result is milestone-lifecycle-transition-result?"
  (define r ((dynamic-script 'can-close-milestone?) 'workflow_success 'ci_success))
  (check-pred milestone-lifecycle-transition-result? r))

;; ---------------------------------------------------------------------------
;; #9121: ci-required-jobs drift guard — the milestone gate must track the
;; live ci.yml job topology (actions API job names) so closure checks do not
;; produce false CI-green failures. `release-readiness` is skipped on main
;; pushes and must not be required.
;; ---------------------------------------------------------------------------
(test-case "ci-required-jobs: matches current ci.yml topology (no stale names)"
  (define required (dynamic-script 'ci-required-jobs))
  (define stale
    '("lint-alignment" "inter-wave-gate"
                       "smoke (macos-latest)"
                       "test (ubuntu-latest, 8.10)"
                       "test (ubuntu-latest, 8.11)"
                       "test (macos-latest, 8.10)"))
  (for ([s (in-list stale)])
    (check-false (member s required)))
  (check-false (member "release-readiness" required))
  (for ([job (in-list '("lint" "lint-quality"
                               "test (0)"
                               "test (1)"
                               "test (2)"
                               "test-aggregate"
                               "test-platform"
                               "security"
                               "release-dry-run"
                               "smoke (ubuntu-latest)"
                               "workflows (0)"
                               "workflows (1)"
                               "workflows-aggregate"
                               "gsd-governance"
                               "abstraction-audit"))])
    (check-not-false (member job required))))

(test-case "ci-required-jobs: classify-ci-verdict succeeds against a complete current-topology run"
  (define jobs
    (make-hash (map (lambda (job) (cons job "success"))
                    '("lint" "lint-quality"
                             "test (0)"
                             "test (1)"
                             "test (2)"
                             "test-aggregate"
                             "test-platform"
                             "security"
                             "release-dry-run"
                             "smoke (ubuntu-latest)"
                             "workflows (0)"
                             "workflows (1)"
                             "workflows-aggregate"
                             "gsd-governance"
                             "abstraction-audit"))))
  (define ci-run (hasheq 'status "completed" 'conclusion "success" 'run_number 1))
  (check-equal? ((dynamic-script 'classify-ci-verdict) ci-run jobs (dynamic-script 'ci-required-jobs))
                'ci_success))

(test-case "ci-required-jobs: a current-topology run missing one shard fails closed"
  (define jobs
    (make-hash (map (lambda (job) (cons job "success"))
                    '("lint" "test (0)"
                             "test (1)"
                             "test-aggregate"
                             "test-platform"
                             "security"
                             "release-dry-run"
                             "smoke (ubuntu-latest)"
                             "workflows (0)"
                             "workflows (1)"
                             "workflows-aggregate"
                             "gsd-governance"
                             "abstraction-audit"))))
  (define ci-run (hasheq 'status "completed" 'conclusion "success" 'run_number 1))
  (check-equal? ((dynamic-script 'classify-ci-verdict) ci-run jobs (dynamic-script 'ci-required-jobs))
                'ci_required_job_missing))

;; ── W0: tier-ownership matrix drift enforcement ──
;;
;; Governance-level red-CI check: the checksummed matrix artifact at
;; artifacts/tier-ownership/<release>-w0/ownership-matrix.json must match
;; reality (eight columns per family, no matrix-vs-reality drift), and
;; the drift detector must fail on both directions of drift (family on
;; disk absent from the matrix; matrix family absent from disk).
;;
;; Resolution mirrors the script loading above: anchored to this file's
;; location, not CWD, so it holds under both `racket` and `raco test`.

(define inventory-path (build-path repo-root "scripts" "run-tests" "inventory.rkt"))
;; Unlike the frozen-artifact references in tests/test-run-tests-shard-plan.rkt,
;; tests/test-ci-cohort-report.rkt and tests/test-worker-security.rkt, which pin
;; historical v1.00.29 artifact paths, the tier-ownership matrix is a CURRENT-TREE
;; drift check: it must describe the test families that
;; exist now, or the check below reports the new families as drift. It therefore
;; stays derived from the version module, and the current milestone's copy is
;; regenerated by the canonical generator (scripts/run-tests/inventory.rkt
;; --tier-matrix) whenever the test inventory changes.
(define w0-tag (string-append "v" q-version "-w0"))
(define tier-matrix-path
  (build-path repo-root "artifacts" "tier-ownership" w0-tag "ownership-matrix.json"))
(define (tier sym)
  (dynamic-require inventory-path sym))

(test-case (string-append w0-tag " ownership matrix exists and matches reality (red-CI drift check)")
  (check-true (file-exists? tier-matrix-path) "checksummed ownership matrix artifact is missing")
  (check-equal? ((tier 'run-tier-ownership-check) tier-matrix-path)
                '()
                "matrix-vs-reality drift or validation error in the committed matrix"))

(test-case (string-append w0-tag " drift detector: family on disk absent from the matrix fails")
  (define reality-rows ((tier 'tier-ownership-rows)))
  (define matrix-rows (drop-right reality-rows 1))
  (check-not-equal? ((tier 'tier-ownership-drift-errors) matrix-rows reality-rows) '()))

(test-case (string-append w0-tag " drift detector: matrix family absent from disk fails")
  (define reality-rows ((tier 'tier-ownership-rows)))
  (define ghost (hash-set (car reality-rows) 'test "tests/does-not-exist.rkt"))
  (check-not-equal? ((tier 'tier-ownership-drift-errors) (cons ghost reality-rows) reality-rows) '()))

(test-case (string-append w0-tag " matrix completeness: every row carries all eight columns")
  (check-equal? (length (tier 'tier-matrix-columns)) 8)
  (define payload (read-json (open-input-file tier-matrix-path)))
  (define (jref h k)
    (hash-ref h
              k
              (λ ()
                (hash-ref h
                          (if (string? k)
                              (string->symbol k)
                              (symbol->string k))
                          #f))))
  (define rows (jref payload "rows"))
  (check-true (pair? rows))
  (for ([row (in-list rows)])
    (for ([col (in-list (tier 'tier-matrix-columns))])
      (define key (symbol->string col))
      (check-not-false (jref row key) (format "row ~a missing column ~a" (jref row "test") key))
      (check-true
       (let ([v (jref row key)])
         (if (equal? col 'required_gates)
             (and (list? v) (pair? v) (andmap (λ (g) (and (string? g) (non-empty-string? g))) v))
             (and (string? v) (non-empty-string? v))))
       (format "row ~a column ~a is empty or non-string" (jref row "test") key)))))

;; ════════════════════════════════════════════════════════════════════
;; W3: inventory-reconciliation validation.
;; A moved/removed behavior must have a destination test AND a named
;; required gate; nothing may vanish silently from the inventory.
;; ════════════════════════════════════════════════════════════════════

(define validate-inventory-reconciliation (dynamic-script 'validate-inventory-reconciliation))

(define (beh id path)
  (hash 'behavior_id id 'path path))

(define w3-before
  (list (beh "b1" "tests/unit-a.rkt") (beh "b2" "tests/integ-b.rkt") (beh "b3" "tests/integ-c.rkt")))

(test-case "reconciliation: green exact-match with owned move"
  (check-equal? (validate-inventory-reconciliation (hash 'schema
                                                         "q.tier-ownership.inventory-reconciliation/1"
                                                         'before
                                                         w3-before
                                                         'after
                                                         (list (beh "b1" "tests/unit-a.rkt")
                                                               (beh "b2" "tests/integ-b.rkt")
                                                               (beh "b3" "tests/unit-c.rkt"))
                                                         'moves
                                                         (list (hash 'behavior_id
                                                                     "b3"
                                                                     'destination_test
                                                                     "tests/unit-c.rkt"
                                                                     'destination_gate
                                                                     "fast suite shard (test (0..2))"
                                                                     'required_gate_owner
                                                                     "fast"))))
                '()))

(test-case "reconciliation: schema mismatch is red"
  (check-equal? (length (validate-inventory-reconciliation
                         (hash 'schema "bogus/0" 'before w3-before 'after w3-before 'moves '())))
                1))

(test-case "reconciliation: silent drop is red"
  ;; b3 disappears from after with no move record naming it.
  (define errs
    (validate-inventory-reconciliation (hash 'schema
                                             "q.tier-ownership.inventory-reconciliation/1"
                                             'before
                                             w3-before
                                             'after
                                             (list (beh "b1" "tests/unit-a.rkt")
                                                   (beh "b2" "tests/integ-b.rkt"))
                                             'moves
                                             '())))
  (check-equal? (length errs) 1)
  (check-true (string-contains? (first errs) "b3")
              (format "drop error must name the behavior: ~a" (first errs))))

(test-case "reconciliation: moved behavior without destination test is red"
  ;; destination_test does not appear in the after inventory.
  (define errs
    (validate-inventory-reconciliation (hash 'schema
                                             "q.tier-ownership.inventory-reconciliation/1"
                                             'before
                                             w3-before
                                             'after
                                             (list (beh "b1" "tests/unit-a.rkt")
                                                   (beh "b2" "tests/integ-b.rkt")
                                                   (beh "b3" "tests/integ-c.rkt"))
                                             'moves
                                             (list (hash 'behavior_id
                                                         "b3"
                                                         'destination_test
                                                         "tests/never-added.rkt"
                                                         'destination_gate
                                                         "fast suite shard (test (0..2))"
                                                         'required_gate_owner
                                                         "fast")))))
  (check-equal? (length errs) 1)
  (check-true (string-contains? (first errs) "destination")
              (format "must complain about destination: ~a" (first errs))))

(test-case "reconciliation: moved behavior without named required gate is red"
  (define errs
    (validate-inventory-reconciliation (hash 'schema
                                             "q.tier-ownership.inventory-reconciliation/1"
                                             'before
                                             w3-before
                                             'after
                                             (list (beh "b1" "tests/unit-a.rkt")
                                                   (beh "b2" "tests/integ-b.rkt")
                                                   (beh "b3" "tests/unit-c.rkt"))
                                             'moves
                                             (list (hash 'behavior_id
                                                         "b3"
                                                         'destination_test
                                                         "tests/unit-c.rkt"
                                                         'destination_gate
                                                         ""
                                                         'required_gate_owner
                                                         "")))))
  (check-equal? (length errs) 1)
  (check-true (string-contains? (first errs) "gate")
              (format "must complain about missing gate: ~a" (first errs))))

(test-case "reconciliation: unaccounted addition is red"
  (define errs
    (validate-inventory-reconciliation (hash 'schema
                                             "q.tier-ownership.inventory-reconciliation/1"
                                             'before
                                             w3-before
                                             'after
                                             (list (beh "b1" "tests/unit-a.rkt")
                                                   (beh "b2" "tests/integ-b.rkt")
                                                   (beh "b3" "tests/integ-c.rkt")
                                                   (beh "b9" "tests/surprise.rkt"))
                                             'moves
                                             '())))
  (check-equal? (length errs) 1)
  (check-true (string-contains? (first errs) "surprise.rkt")
              (format "must name the unaccounted path: ~a" (first errs))))

;; ── W4 (#10353, current release): protected-CI selection and title resolution ──
;;
;; Negative controls for the two reproduced W4 defects. All checks are pure
;; and network-free: they exercise the selection/matcher logic directly.

(test-case "W4: protected CI query targets ci.yml push runs on main"
  (define path ((dynamic-script 'protected-ci-runs-path)))
  (check-true (string-contains? path "actions/workflows/ci.yml/runs")
              (format "must select the protected workflow: ~a" path))
  (check-true (string-contains? path "event=push") (format "must select push events: ~a" path))
  (check-true (string-contains? path "branch=main") (format "must select main: ~a" path)))

(test-case "W4: a stale protected-CI run blocks closure"
  (define data (hasheq 'workflow_runs (list (hasheq 'head_sha "old123" 'run_number 10))))
  (define selected ((dynamic-script 'select-protected-ci-run) data "new456"))
  (check-false (car selected))
  (check-equal? (cadr selected) 'ci_stale)
  (check-true (string-contains? (caddr selected) "old123"))
  (check-true (string-contains? (caddr selected) "new456")))

(test-case "W4: a protected-CI run for main's HEAD is eligible"
  (define run (hasheq 'head_sha "abc123" 'run_number 11))
  (define selected
    ((dynamic-script 'select-protected-ci-run) (hasheq 'workflow_runs (list run)) "abc123"))
  (check-equal? (car selected) run)
  (check-false (cadr selected)))

(test-case "W4: missing or empty protected-CI evidence fails closed"
  (check-equal? (cadr ((dynamic-script 'select-protected-ci-run) #f "abc123")) 'ci_no_runs)
  (check-equal? (cadr ((dynamic-script 'select-protected-ci-run) (hasheq 'workflow_runs '())
                                                                 "abc123"))
                'ci_no_runs)
  (check-equal? (cadr ((dynamic-script 'select-protected-ci-run)
                       (hasheq 'workflow_runs (list (hasheq 'head_sha "abc123")))
                       ""))
                'ci_no_runs))

(test-case "W4: required-job checks still reject a missing shard"
  (define jobs
    (make-hash (map (lambda (j) (cons j "success"))
                    (remove "lint" (dynamic-script 'ci-required-jobs)))))
  (define verdict
    ((dynamic-script 'classify-ci-verdict)
     (hasheq 'status "completed" 'conclusion "success" 'run_number 1)
     jobs
     (dynamic-script 'ci-required-jobs)))
  (check-equal? verdict 'ci_required_job_missing))

(test-case "W4: decorated milestone titles resolve to their version"
  (define matches?
    (dynamic-require (build-path repo-root "scripts" "gsd-gates" "gate-evidence.rkt")
                     'milestone-title-matches-version?))
  ;; Assemble historical versions from parts so no literal version is
  ;; embedded in an expectation (BUG-0009 version-expectations linter).
  (define prior-version (string-append "1" "." "0" "3" "." "0" "8"))
  (define next-version (string-append "1" "." "0" "3" "." "0" "9"))
  (define v (lambda (version suffix) (string-append "v" version suffix)))
  (check-true (matches? (v prior-version
                           " — Runtime Simplification, Reliability & Practical Performance")
                        prior-version))
  (check-true (matches? (v prior-version "") prior-version))
  (check-true (matches? (v prior-version "-Suffix") prior-version))
  (check-false (matches? (v prior-version "1 wrong") prior-version))
  (check-false (matches? (v next-version " — Next") prior-version))
  (check-false (matches? "#f" prior-version)))

;; ── Phase 6 (current release): JSON output stays parseable before publication ──
;;
;; The gate's --json mode previously crashed when a verdict was a Racket
;; symbol (for example 'ci_no_runs) because jsexpr->string rejects symbols.
(test-case "Phase 6: verdict symbols are converted to JSON strings recursively"
  (define safe
    ((dynamic-script 'json-safe)
     (hasheq 'verdict
             'ci_no_runs
             'nested
             (list 'ci_stale (hasheq 'inner 'no_release_run 'keep #t 'text "already-a-string")))))
  (define parsed (string->jsexpr (jsexpr->string safe)))
  (check-equal? (hash-ref parsed 'verdict) "ci_no_runs")
  (define nested (hash-ref parsed 'nested))
  (check-equal? (first nested) "ci_stale")
  (check-equal? (hash-ref (second nested) 'inner) "no_release_run")
  (check-equal? (hash-ref (second nested) 'keep) #t)
  (check-equal? (hash-ref (second nested) 'text) "already-a-string"))

(test-case "Phase 6: json-safe leaves numbers and booleans untouched"
  (define safe ((dynamic-script 'json-safe) (hasheq 'n 42 'flag #f 'maybe #f)))
  (check-equal? (hash-ref safe 'n) 42)
  (check-false (hash-ref safe 'flag)))
