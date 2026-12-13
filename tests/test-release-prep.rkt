#lang racket

;; @speed fast
;; @suite default
;; @boundary integration
;; @isolation process
;; @mutates fs

;; tests/test-release-prep.rkt — v10203 W3 (#10182) contract for
;; scripts/release-prep.rkt (--regenerate-derived / --verify-derived).
;;
;; All cases run against a SYNTHETIC temp tree (never the real repository):
;;   - idempotence: regenerating twice leaves a byte-identical tree;
;;   - determinism: the second run performs no writes;
;;   - stale detection: bumping the fixture's canonical version makes
;;     --verify-derived list every stale/missing derived artifact;
;;   - missing-source loud failure: deleting a wave record source makes
;;     --regenerate-derived exit non-zero listing the path, synthesizing
;;     nothing;
;;   - changelog sync: version references sync, non-version content
;;     (activation language, prose) stays byte-identical;
;;   - README hygiene: merge-conflict markers are removed and metrics are
;;     synced to the computed counts.
;;
;; Version literals are derived from util/version.rkt (BUG-0009): the fixture
;; is built from the canonical q-version, its "previous version" is derived
;; arithmetically, and the simulated next version is a literal precisely
;; because it is NOT the canonical version. The tier-ownership matrix and
;; quick-admission steps are exercised on the real tree by
;; tests/test-milestone-gate.rkt, tests/test-qt-dependency-review.rkt and
;; tests/test-cl5-b1-admitted-shadow.rkt; this fixture suite skips them (they
;; require the repository's own generator modules).

(require rackunit
         racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/string
         (only-in "../util/version.rkt" q-version))

(define-runtime-path repo-root "..")
(define-runtime-path release-prep "../scripts/release-prep.rkt")
(define-runtime-path sha256-module "../util/sha256.rkt")

(define sha256-hex (dynamic-require sha256-module 'sha256-hex))

;; The fixture's "current" version is the canonical one; its predecessor and
;; its simulated successor are derived arithmetically (patch component ± 1).
(define V1 q-version)
(define (patch-bumped-version s delta)
  (let* ([parts (map string->number (string-split s "."))]
         [patch (+ (list-ref parts 2) delta)])
    (string-join (append (map number->string (take parts 2)) (list (number->string patch))) ".")))
(define V0
  (let* ([parts (string-split q-version ".")]
         [patch (string->number (caddr parts))])
    (if (> patch 0)
        (patch-bumped-version q-version -1)
        (format "~a.~a.99" (car parts) (sub1 (string->number (cadr parts)))))))
;; The simulated next version after a bump — deliberately NOT the canonical.
(define V2 (patch-bumped-version q-version +1))

(define (wave-dir-rel base v w)
  (format "~a/v~a-~a" base v w))

;; Run release-prep in-process against a fixture root; returns (values code output).
(define (run-prep! root mode)
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out]
                   [current-error-port out])
      ((dynamic-require release-prep 'main-from-args) (list mode "--root" (path->string root)))))
  (values code (get-output-string out)))

(define (write-fixture! root rel content)
  (define abs (build-path root rel))
  (make-parent-directory* abs)
  (call-with-output-file abs (lambda (out) (display content out)) #:exists 'truncate))

(define (fixture-readme version)
  (string-append
   "# fixture\n\n"
   (format "[![Version](https://img.shields.io/badge/version-~a-blue.svg)](https://example.com)\n\n"
           version)
   (format "Install and verify with `q version ~a`.\n\n" version)
   "<!-- DO NOT EDIT: Status section is historical. Use sync-version.rkt for version bumps. -->\n\n"
   "## Test Suite\n\n"
   "| Metric | Value |\n|--------|-------|\n"
   "| Test files | 999 |\n"
   "| Source modules | 999 |\n"
   "| Source lines | 999 |\n"
   "| Test lines | 999 |\n"
   "| Test assertions | 999 |\n"
   "| Tests passing | 5835+ | `racket scripts/run-tests.rkt` results |\n\n"
   "├── tests/          Full test suite (999 files)\n"
   "The runtime ships 999 source modules.\n"))

(define (fixture-current-entry version synchronized-version)
  (string-append (format "## v~a — 2026-12-07\n\n" version)
                 "Released 2026-12-07.\n\n"
                 (format "> v~a: tracked as release milestone #908. Version surfaces and\n" version)
                 (format "> governance artifacts are synchronized to v~a.\n\n" synchronized-version)
                 "### Operational / Release\n\n"
                 "- Activation states in this release: production selective verification\n"
                 "  remains activated as the authoritative policy; D5 adoption and CL5\n"
                 "  research workflows remain not activated. No scheduler state was\n"
                 "  activated by this release.\n"))

;; Historical NEWEST-LAST fixture entry: its synchronization record names its
;; own version and must never be rewritten by the current entry's sync.
(define (fixture-prior-entry prior-version)
  (string-append (format "## v~a — 2026-11-07\n\n" prior-version)
                 "Released 2026-11-07.\n\n"
                 (format "> v~a: historical release. Governance artifacts are\n" prior-version)
                 (format "> synchronized to v~a.\n\n" prior-version)))

(define (fixture-changelog version synchronized-version)
  (string-append (fixture-current-entry version synchronized-version) (fixture-prior-entry V0)))

(define FROZEN-REGISTER "{\n \"schema\": \"wave-delivery-integrity-register/1\"\n}\n")
(define FROZEN-REPRO "{\n \"schema\": \"wave-delivery-integrity-reproduction/1\"\n}\n")
(define FROZEN-PLAN-REGISTER "frozen plan-failure-mode register (copy-forward)\n")

;; Build the synthetic tree. Registers start with deliberately stale
;; SHA256SUMS so the first regeneration has real derived work to do.
(define (make-fixture! #:changelog-synced-version [synced-version V1]
                       #:readme [readme (fixture-readme V1)])
  (define root (make-temporary-file "release-prep-fixture-~a" 'directory))
  (write-fixture! root "util/version.rkt" (format "(define q-version \"~a\")\n" V1))
  (write-fixture! root "info.rkt" (format "(define version \"~a\")\n" V1))
  (write-fixture! root "README.md" readme)
  (write-fixture! root "CHANGELOG.md" (fixture-changelog V1 synced-version))
  (write-fixture! root
                  "docs/note.md"
                  (format "Works with q ~a today.\nIntroduced v1.00.00 long ago.\n" V1))
  ;; deterministic .rkt inventory: 4 source modules (incl. version.rkt/info.rkt),
  ;; 1 test file, 7 source lines, 4 test lines, 2 assertions
  (write-fixture! root "src/mod-a.rkt" "#lang racket/base\n(define a 1)\n(define b 2)\n")
  (write-fixture! root "src/mod-b.rkt" "#lang racket/base\n(define c 3)\n")
  (write-fixture! root
                  "tests/test-a.rkt"
                  "#lang racket/base\n(require rackunit)\n(check-equal? 1 1)\n(check-equal? 2 2)\n")
  ;; current version's wave registers
  (define w0 (wave-dir-rel "artifacts/wave-delivery-integrity" V1 "w0"))
  (define w5 (wave-dir-rel "artifacts/wave-delivery-integrity" V1 "w5"))
  (define w6 (wave-dir-rel "artifacts/wave-delivery-integrity" V1 "w6"))
  (write-fixture! root (wave-file w0 "failure-register.json") FROZEN-REGISTER)
  (write-fixture! root (wave-file w0 "w4-reproduction.json") FROZEN-REPRO)
  (write-fixture!
   root
   (wave-file w0 "provenance.json")
   (format "{\n \"schema\": \"artifact-provenance-matrix/1\",\n \"version\": \"~a\"\n}\n" V1))
  (write-fixture! root (wave-file w0 "raw/plan-failure-mode-register.txt") FROZEN-PLAN-REGISTER)
  (write-fixture! root (string-append w0 "/SHA256SUMS") "stale\n")
  (write-fixture! root
                  (format "docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v~a.md" V1)
                  (format "# Wave-delivery integrity contract v~a\n" V1))
  (define gen-content
    "#!/usr/bin/env python3\n# fixture generator (release-prep never executes it)\n")
  (write-fixture! root (wave-file w5 "raw/matrix-gen.py") gen-content)
  (write-fixture! root
                  (wave-file w5 "provenance-matrix.json")
                  (string-append "{\n"
                                 (format " \"generator\": {\n  \"path\": \"~a/raw/matrix-gen.py\",\n"
                                         w5)
                                 (format "  \"sha256\": \"~a\"\n },\n"
                                         (sha256-hex (string->bytes/utf-8 gen-content)))
                                 " \"recorded-head\": \"0123456789abcdef0123456789abcdef01234567\",\n"
                                 " \"schema\": \"artifact-provenance-matrix/1\"\n"
                                 "}\n"))
  (write-fixture! root (string-append w5 "/SHA256SUMS") "stale\n")
  (write-fixture! root
                  (wave-file w6 "injection-matrix.json")
                  "{\n \"schema\": \"injection-matrix/1\"\n}\n")
  (write-fixture! root
                  (wave-file w6 "raw/injection-matrix-gen.py")
                  "#!/usr/bin/env python3\n# fixture generator\n")
  (write-fixture! root (string-append w6 "/SHA256SUMS") "stale\n")
  (write-fixture! root
                  (format "docs/reports/WAVE-INTEGRITY-REHEARSAL-v~a.md" V1)
                  (format "# Rehearsal v~a\n" V1))
  ;; previous version's register (frozen copy-forward source)
  (define pw0 (wave-dir-rel "artifacts/wave-delivery-integrity" V0 "w0"))
  (write-fixture! root (wave-file pw0 "failure-register.json") FROZEN-REGISTER)
  (write-fixture! root (wave-file pw0 "w4-reproduction.json") FROZEN-REPRO)
  (write-fixture! root (wave-file pw0 "raw/plan-failure-mode-register.txt") FROZEN-PLAN-REGISTER)
  (define (fxsha rel)
    (sha256-hex (file->bytes (build-path root rel))))
  (write-fixture! root
                  (string-append pw0 "/SHA256SUMS")
                  (string-append (fxsha (wave-file pw0 "failure-register.json"))
                                 "  "
                                 (wave-file pw0 "failure-register.json")
                                 "\n"
                                 (fxsha (wave-file pw0 "raw/plan-failure-mode-register.txt"))
                                 "  "
                                 (wave-file pw0 "raw/plan-failure-mode-register.txt")
                                 "\n"
                                 (fxsha (wave-file pw0 "w4-reproduction.json"))
                                 "  "
                                 (wave-file pw0 "w4-reproduction.json")
                                 "\n"))
  root)

(define (wave-file dir-rel name)
  (string-append dir-rel "/" name))

;; Snapshot every file under root as rel → sha256 for byte-identity checks.
(define (snapshot root)
  (sort (for/list ([f (in-directory root)]
                   #:when (file-exists? f))
          (cons (path->string (find-relative-path root f)) (sha256-hex (file->bytes f))))
        string<?
        #:key car))

;; ============================================================
;; idempotence + determinism + metrics/changelog sync
;; ============================================================

(define fixture (make-fixture!))
(define sums-rel
  (string-append (wave-dir-rel "artifacts/wave-delivery-integrity" V1 "w0") "/SHA256SUMS"))
(define provenance-rel
  (wave-file (wave-dir-rel "artifacts/wave-delivery-integrity" V1 "w0") "provenance.json"))
(define contract-doc (format "docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v~a.md" V1))

(test-case "regenerate fixes derived artifacts and verify passes"
  (define-values (code output) (run-prep! fixture "--regenerate-derived"))
  (check-equal? code 0 output)
  ;; metrics synced to the computed fixture counts
  (define readme (file->string (build-path fixture "README.md")))
  (check-true (string-contains? readme "| Test files | 1 |") output)
  (check-true (string-contains? readme "| Source modules | 4 |") output)
  (check-true (string-contains? readme "| Source lines | 7 |") output)
  (check-true (string-contains? readme "| Test lines | 4 |") output)
  (check-true (string-contains? readme "| Test assertions | 2 |") output)
  (check-true (string-contains? readme "Full test suite (1 files)") output)
  (check-true (string-contains? readme "4 source modules") output)
  ;; wave registers bound canonically
  (define sums (file->string (build-path fixture sums-rel)))
  (check-false (string-contains? sums "stale") output)
  (check-equal? (length (filter non-empty-string? (string-split sums "\n"))) 5)
  (check-true (string-contains? sums contract-doc)
              "the w0 register binds the version-named contract document")
  (define-values (vcode voutput) (run-prep! fixture "--verify-derived"))
  (check-equal? vcode 0 voutput))

(test-case "regeneration is idempotent: second run is byte-identical and writes nothing"
  (define before (snapshot fixture))
  (define-values (code output) (run-prep! fixture "--regenerate-derived"))
  (check-equal? code 0 output)
  (check-false (string-contains? output "release-prep: [write]")
               "the second regeneration must not write anything")
  (check-equal? (snapshot fixture) before "regenerate twice must leave a byte-identical tree"))

;; ============================================================
;; stale detection on a version bump
;; ============================================================

(test-case "bumped fixture: verify lists every stale/missing derived artifact"
  (write-fixture! fixture "util/version.rkt" (format "(define q-version \"~a\")\n" V2))
  (define-values (code output) (run-prep! fixture "--verify-derived"))
  (check-not-equal? code 0 output)
  (for ([needle (in-list (list "info.rkt"
                               "README.md"
                               "docs/note.md"
                               "CHANGELOG.md"
                               (wave-dir-rel "artifacts/wave-delivery-integrity" V2 "w0")
                               (wave-dir-rel "artifacts/wave-delivery-integrity" V2 "w5")
                               (wave-dir-rel "artifacts/wave-delivery-integrity" V2 "w6")
                               (format "WAVE-DELIVERY-INTEGRITY-CONTRACT-v~a.md" V2)
                               (format "WAVE-INTEGRITY-REHEARSAL-v~a.md" V2)))])
    (check-true (string-contains? output needle)
                (format "verify must list ~a after the bump:~n~a" needle output))))

(test-case "bumped fixture: regenerate refuses loudly and synthesizes nothing"
  (define-values (code output) (run-prep! fixture "--regenerate-derived"))
  (check-not-equal? code 0 output)
  (check-true (string-contains? output V2) output)
  (check-false
   (directory-exists? (build-path fixture (wave-dir-rel "artifacts/wave-delivery-integrity" V2 "w0")))
   "no register directory may be fabricated for missing wave records")
  ;; the derivable surfaces DID sync ahead of the loud failure
  (check-true (string-contains? (file->string (build-path fixture "info.rkt")) V2) output)
  (check-true (string-contains? (file->string (build-path fixture "docs/note.md")) V2) output))

;; ============================================================
;; missing-source loud failure
;; ============================================================

(define fixture2 (make-fixture!))
(define-values (_fx2-code _fx2-out) (run-prep! fixture2 "--regenerate-derived"))

(test-case "deleted wave record source fails loudly and is never synthesized"
  (delete-file (build-path fixture2 provenance-rel))
  (define-values (code output) (run-prep! fixture2 "--regenerate-derived"))
  (check-not-equal? code 0 output)
  (check-true (string-contains? output provenance-rel) output)
  (check-false (file-exists? (build-path fixture2 provenance-rel))
               "a missing wave record source must never be fabricated")
  ;; an incomplete register must not be re-bound either
  (check-true (string-contains? (file->string (build-path fixture2 sums-rel)) contract-doc)
              "the previously canonical SHA256SUMS is left untouched"))

;; ============================================================
;; changelog sync is surgical
;; ============================================================

(define fixture3 (make-fixture! #:changelog-synced-version V0))
(test-case "changelog sync updates only the current entry and never history"
  (define-values (code output) (run-prep! fixture3 "--regenerate-derived"))
  (check-equal? code 0 output)
  (define expected (string-append (fixture-current-entry V1 V1) (fixture-prior-entry V0)))
  (check-equal? (file->string (build-path fixture3 "CHANGELOG.md")) expected)
  ;; the current entry carries the new sync record; the historical entry's
  ;; own synchronization record is NOT rewritten
  (check-true (string-contains? (file->string (build-path fixture3 "CHANGELOG.md"))
                                (format "synchronized to v~a" V1))
              "the current entry is synchronized to the new version")
  (check-true (string-contains? (file->string (build-path fixture3 "CHANGELOG.md"))
                                (format "synchronized to v~a" V0))
              "the prior release entry keeps its historical sync version")
  (check-true (string-contains? expected "remain not activated")
              "the activation language is carried over byte-identically"))

;; ============================================================
;; README hygiene: conflict markers + metrics
;; ============================================================

(define conflicted-readme
  (string-append (fixture-readme V1)
                 "\n<<<<<<< HEAD\n- kept line A\n=======\n- kept line B\n>>>>>>> other\n"))
(define fixture4 (make-fixture! #:readme conflicted-readme))

(test-case "verify refuses merge-conflict markers in README"
  (define-values (code output) (run-prep! fixture4 "--verify-derived"))
  (check-not-equal? code 0 output)
  (check-true (string-contains? output "merge-conflict") output))

(test-case "regenerate removes merge-conflict marker lines"
  (define-values (code output) (run-prep! fixture4 "--regenerate-derived"))
  (check-equal? code 0 output)
  (define readme (file->string (build-path fixture4 "README.md")))
  (for ([needle (in-list '("<<<<<<<" ">>>>>>>" "======="))])
    (check-false (for/or ([l (in-list (string-split readme "\n" #:trim? #f))])
                   (string-prefix? l needle))
                 (format "marker ~a must be removed" needle)))
  (check-true (string-contains? readme "kept line A") "conflict sides are retained for review")
  (check-true (string-contains? readme "kept line B") "conflict sides are retained for review")
  (define-values (vcode voutput) (run-prep! fixture4 "--verify-derived"))
  (check-equal? vcode 0 voutput))

;; ============================================================
;; CLI surface: unknown args and mutual exclusion fail closed
;; ============================================================

(test-case "main-from-args rejects unknown arguments and flag combinations"
  (check-exn exn:fail? (lambda () ((dynamic-require release-prep 'main-from-args) (list "--bogus"))))
  (check-exn exn:fail?
             (lambda ()
               ((dynamic-require release-prep 'main-from-args)
                (list "--regenerate-derived" "--verify-derived" "--root" (path->string fixture2))))))

;; Hygiene: remove the synthetic trees (this suite must leave no residue).
(for ([root (in-list (list fixture fixture2 fixture3 fixture4))])
  (with-handlers ([exn:fail? void])
    (delete-directory/files root)))
