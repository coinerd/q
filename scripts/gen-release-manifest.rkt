#!/usr/bin/env racket
#lang racket/base

;; gen-release-manifest.rkt — Generate a structured release manifest (JSON).
;;
;; Usage:
;;   racket scripts/gen-release-manifest.rkt [TARBALL_PATH]
;;
;; If TARBALL_PATH is provided, includes file size and SHA-256 checksum.
;; Outputs JSON to stdout.

(require racket/file
         racket/port
         racket/string
         racket/system
         racket/path
         racket/match
         json
         openssl
         (only-in file/sha1 bytes->hex-string)
         (only-in "version-surface.rkt" read-canonical-version!))

;; Provide W4 parse/validate/render boundary + W5 pure-core/effect-shell
(provide (struct-out manifest)
         (struct-out manifest-asset)
         (struct-out manifest-trace)
         (struct-out manifest-validation)
         manifest-valid?
         manifest-validation-errors
         make-manifest
         manifest->jsexpr
         jsexpr->manifest
         validate-manifest
         parse-manifest-json
         manifest->json-string
         ;; W5 (#8567): pure-core/effect-shell I/O boundary
         (struct-out release-inputs)
         build-manifest
         commits-match?
         parse-q-version
         ;; F-15 (#8753): uploaded manifest verification
         verify-uploaded-manifest)

;; ---------------------------------------------------------------------------
;; W4 (#8566): Manifest domain model — parse/validate/render boundary
;; ---------------------------------------------------------------------------
;; Isolates the manifest data model from both JSON I/O and shell effects.
;; Pure functions: make-manifest, manifest->jsexpr, jsexpr->manifest,
;; validate-manifest, parse-manifest-json, manifest->json-string.

;; A single release asset (tarball).
(struct manifest-asset (name size sha256) #:transparent)

;; Traceability evidence linking tag to commit.
(struct manifest-trace
        (tag-name tag-commit-sha tag-object-sha manifest-commit-sha commit-matches-tag?)
  #:transparent)

;; The complete manifest domain object.
(struct manifest (version tag commit date assets compatibility-min-racket verification traceability)
  #:transparent)

;; Validation result: valid? + list of error strings (empty if valid).
(struct manifest-validation (valid? error-list) #:transparent)

(define (manifest-valid? mv)
  (and (manifest-validation? mv) (manifest-validation-valid? mv)))

(define (manifest-validation-errors mv)
  (if (manifest-validation? mv)
      (manifest-validation-error-list mv)
      '("not a manifest-validation")))

;; ---------------------------------------------------------------------------
;; Manifest constructor (pure — no I/O)
;; ---------------------------------------------------------------------------

(define (make-manifest #:version version
                       #:commit commit
                       #:date date
                       #:assets assets
                       #:compatibility-min-racket [min-racket "8.10"]
                       #:verification [verification "racket main.rkt --version"]
                       #:traceability [traceability #f])
  (define tag-name (format "v~a" version))
  (manifest version
            tag-name
            commit
            date
            assets
            min-racket
            verification
            (or traceability (manifest-trace tag-name "unknown" #f commit #f))))

;; ---------------------------------------------------------------------------
;; #10111: a bundle with no explicit trusted producer run carries an explicit
;; sentinel ("local" for a local/recovery build, "dry-run" for a dry run),
;; never an empty or inferred GITHUB_RUN_* value.
(define local-run-sentinel "local")
(define dry-run-sentinel "dry-run")

(define (explicit-run-field name)
  (define value (getenv name))
  (and value (non-empty-string? value) value))

(define (default-provenance m)
  (hasheq 'workflow_run_id
          local-run-sentinel
          'workflow_run_url
          local-run-sentinel
          'workflow_source_sha
          (manifest-commit m)
          'generator_tooling_sha
          (manifest-commit m)))

(define (manifest->jsexpr m #:provenance [provenance (default-provenance m)])
  (hasheq 'schema_version
          1
          'version
          (manifest-version m)
          'tag
          (manifest-tag m)
          'commit
          (manifest-commit m)
          'date
          (manifest-date m)
          'traceability
          (hasheq 'tag_name
                  (manifest-trace-tag-name (manifest-traceability m))
                  'tag_commit_sha
                  (manifest-trace-tag-commit-sha (manifest-traceability m))
                  'tag_object_sha
                  (manifest-trace-tag-object-sha (manifest-traceability m))
                  'manifest_commit_sha
                  (manifest-trace-manifest-commit-sha (manifest-traceability m))
                  'commit_matches_tag
                  (manifest-trace-commit-matches-tag? (manifest-traceability m)))
          'assets
          (for/list ([a (in-list (manifest-assets m))])
            (hasheq 'name
                    (manifest-asset-name a)
                    'size
                    (manifest-asset-size a)
                    'sha256
                    (manifest-asset-sha256 a)))
          'compatibility
          (hasheq 'min-racket (manifest-compatibility-min-racket m))
          'verification
          (manifest-verification m)
          'provenance
          provenance))

(define (manifest->json-string m #:provenance [provenance (default-provenance m)])
  (jsexpr->string (manifest->jsexpr m #:provenance provenance)))
;; Parsing: jsexpr → manifest (pure — no I/O)
;; ---------------------------------------------------------------------------

(define (jsexpr->manifest j)
  (define version (hash-ref j 'version #f))
  (define tag (hash-ref j 'tag #f))
  (define commit (hash-ref j 'commit #f))
  (define date (hash-ref j 'date #f))
  (define raw-assets (hash-ref j 'assets '()))
  (define compat (hash-ref j 'compatibility (hasheq)))
  (define verification (hash-ref j 'verification #f))
  (define traceability-j (hash-ref j 'traceability #f))
  (define assets
    (for/list ([a (in-list (if (list? raw-assets)
                               raw-assets
                               '()))])
      (manifest-asset (hash-ref a 'name "unknown") (hash-ref a 'size 0) (hash-ref a 'sha256 "n/a"))))
  (define traceability
    (if (hash? traceability-j)
        (manifest-trace (hash-ref traceability-j 'tag_name "")
                        (hash-ref traceability-j 'tag_commit_sha "unknown")
                        (hash-ref traceability-j 'tag_object_sha #f)
                        (hash-ref traceability-j 'manifest_commit_sha "unknown")
                        (hash-ref traceability-j 'commit_matches_tag #f))
        #f))
  (make-manifest #:version version
                 #:commit commit
                 #:date date
                 #:assets assets
                 #:compatibility-min-racket (hash-ref compat 'min-racket "8.10")
                 #:verification verification
                 #:traceability traceability))

;; Parse a JSON string directly into a manifest.
(define (parse-manifest-json json-string)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define j (string->jsexpr json-string))
    (and (hash? j) (jsexpr->manifest j))))

;; ---------------------------------------------------------------------------
;; Validation (pure — no I/O)
;; ---------------------------------------------------------------------------

(define semver-rx
  #px"^[0-9]+\\.[0-9]+\\.[0-9]+(-[A-Za-z0-9][A-Za-z0-9.-]*)?$") ;; X.Y.Z with optional pre-release suffix (e.g. 1.00.00-PRE1)
(define sha256-rx #px"^[0-9a-f]{64}$")
(define full-sha-rx #px"^[0-9a-f]{40}$")

(define (validate-manifest m)
  (define errors '())
  ;; Required fields
  (unless (and (string? (manifest-version m)) (regexp-match? semver-rx (manifest-version m)))
    (set! errors (cons (format "version must be semver X.Y.Z, got: ~a" (manifest-version m)) errors)))
  (unless (and (string? (manifest-tag m)) (string-prefix? (manifest-tag m) "v"))
    (set! errors (cons (format "tag must start with 'v', got: ~a" (manifest-tag m)) errors)))
  (unless (string? (manifest-commit m))
    (set! errors (cons "commit must be a string" errors)))
  ;; F-15 (#8772): Reject short/non-full commit SHA
  (when (and (string? (manifest-commit m)) (not (regexp-match? full-sha-rx (manifest-commit m))))
    (set! errors
          (cons (format "commit SHA must be full 40 hex chars, got: ~a (length ~a)"
                        (manifest-commit m)
                        (string-length (manifest-commit m)))
                errors)))
  (unless (string? (manifest-date m))
    (set! errors (cons "date must be a string" errors)))
  ;; A release manifest binds exactly one immutable asset.
  (unless (= (length (manifest-assets m)) 1)
    (set! errors
          (cons (format "assets must contain exactly one entry, got: ~a" (length (manifest-assets m)))
                errors)))
  (for ([a (in-list (manifest-assets m))]
        [i (in-naturals)])
    (unless (string? (manifest-asset-name a))
      (set! errors (cons (format "asset[~a]: name missing" i) errors)))
    (unless (and (integer? (manifest-asset-size a)) (> (manifest-asset-size a) 0))
      (set! errors (cons (format "asset[~a]: size must be a positive integer" i) errors)))
    (unless (and (string? (manifest-asset-sha256 a))
                 (regexp-match? sha256-rx (manifest-asset-sha256 a)))
      (set! errors
            (cons (format "asset[~a]: sha256 must be 64 lowercase hex chars, got: ~a"
                          i
                          (manifest-asset-sha256 a))
                  errors))))
  ;; Traceability: only flag mismatch when both SHAs are known and differ
  ;; DESIGN FACT (W9, v0.99.42 §45): Traceability validation only flags
  ;; commit/tag mismatch when BOTH SHAs are known and differ. An "unknown"
  ;; or #f SHA means the data isn't available yet (pre-release, local dev,
  ;; missing git tag). Failing validation on missing data would produce
  ;; false positives that obscure genuine mismatches.
  (define tr (manifest-traceability m))
  (when (manifest-trace? tr)
    (define tag-sha (manifest-trace-tag-commit-sha tr))
    (define commit-sha (manifest-trace-manifest-commit-sha tr))
    (unless (equal? (manifest-tag m) (format "v~a" (manifest-version m)))
      (set! errors (cons "tag must equal vVERSION" errors)))
    (unless (equal? (manifest-trace-tag-name tr) (manifest-tag m))
      (set! errors (cons "traceability tag_name must equal manifest tag" errors)))
    (unless (equal? commit-sha (manifest-commit m))
      (set! errors (cons "traceability manifest_commit_sha must equal manifest commit" errors)))
    (when (and (manifest-trace-commit-matches-tag? tr) (not (commits-match? commit-sha tag-sha)))
      (set! errors (cons "commit_matches_tag requires identical full SHAs" errors)))
    (unless (or (manifest-trace-commit-matches-tag? tr)
                (equal? tag-sha "unknown")
                (equal? commit-sha "unknown")
                (not tag-sha)
                (not commit-sha))
      (set! errors
            (cons (format "traceability: commit does not match tag (commit=~a, tag_sha=~a)"
                          commit-sha
                          tag-sha)
                  errors))))
  (manifest-validation (null? errors) (reverse errors)))

;; ---------------------------------------------------------------------------
;; F-15 (#8753): Uploaded manifest verification
;; ---------------------------------------------------------------------------
;; Verifies a downloaded release-manifest.json against expected values.
;; Pure — takes JSON string and expected fields, returns manifest-validation.
;; This is used by milestone traceability checks to verify the uploaded
;; manifest matches the tag/commit/version exactly.

(define (verify-uploaded-manifest json-string expected-version expected-tag expected-tarball-name)
  (define m (parse-manifest-json json-string))
  (define errors '())
  (cond
    [(not m) (manifest-validation #f (list "manifest is not valid JSON or missing required fields"))]
    [else
     (unless (equal? (manifest-version m) expected-version)
       (set! errors
             (cons (format "version mismatch: manifest=~a expected=~a"
                           (manifest-version m)
                           expected-version)
                   errors)))
     (unless (equal? (manifest-tag m) expected-tag)
       (set! errors
             (cons (format "tag mismatch: manifest=~a expected=~a" (manifest-tag m) expected-tag)
                   errors)))
     (unless (and (pair? (manifest-assets m))
                  (equal? (manifest-asset-name (car (manifest-assets m))) expected-tarball-name))
       (set! errors
             (cons (format "tarball name mismatch: expected ~a" expected-tarball-name) errors)))
     ;; F-15 (#8772): Reject short/non-full commit SHA (< 40 chars)
     (when (and (string? (manifest-commit m)) (not (regexp-match? full-sha-rx (manifest-commit m))))
       (set! errors
             (cons (format "commit SHA must be full 40 hex chars; got: ~a (length ~a)"
                           (manifest-commit m)
                           (string-length (manifest-commit m)))
                   errors)))
     ;; F-15 (#8772): Verify traceability fields use full SHAs
     (define t (manifest-traceability m))
     (when t
       (unless (regexp-match? full-sha-rx (manifest-trace-tag-commit-sha t))
         (set! errors
               (cons (format "tag_commit_sha must be full 40 hex chars; got: ~a"
                             (manifest-trace-tag-commit-sha t))
                     errors)))
       (unless (or (not (manifest-trace-tag-object-sha t))
                   (equal? (manifest-trace-tag-object-sha t) #f)
                   (regexp-match? full-sha-rx (manifest-trace-tag-object-sha t)))
         (set! errors
               (cons (format "tag_object_sha must be full 40 hex chars; got: ~a"
                             (manifest-trace-tag-object-sha t))
                     errors))))
     ;; Also run the standard manifest validation
     (define std-validation (validate-manifest m))
     (set! errors (append errors (manifest-validation-errors std-validation)))
     (manifest-validation (null? errors) (reverse errors))]))
;; ---------------------------------------------------------------------------
;; DESIGN FACT (W9, v0.99.42 §44): build-manifest is pure — no file reads,
;; no git, no network. All side-effecting data collection lives in
;; collect-release-inputs (the effect shell). This separation makes
;; build-manifest unit-testable without subprocess mocking.
;;
;; DO NOT add I/O (file->string, system, getenv, etc.) to build-manifest.
;; If new environment data is needed, add a field to release-inputs and
;; collect it in collect-release-inputs instead.

;; Separates manifest construction (pure) from data collection (effects).
;; The pure core takes a release-inputs struct and produces a manifest.
;; The effect shell collects raw data from files, git, and the environment.

;; Raw inputs gathered from the environment (no processing, just collection).
(struct release-inputs
        (version commit date tarball-name tarball-size tarball-sha256 tag-commit-sha tag-object-sha)
  #:transparent)

;; Pure: release evidence must use identical full commit SHAs.
(define (commits-match? commit tag-commit-sha)
  (and (string? commit)
       (string? tag-commit-sha)
       (regexp-match? full-sha-rx commit)
       (regexp-match? full-sha-rx tag-commit-sha)
       (string=? commit tag-commit-sha)))

;; Pure: build a manifest from raw release inputs.
;; No I/O — takes a release-inputs struct, produces a manifest struct.
(define (build-manifest ri)
  (define version (release-inputs-version ri))
  (define commit (release-inputs-commit ri))
  (define tag-name (format "v~a" version))
  (define tag-commit-sha (release-inputs-tag-commit-sha ri))
  (define commit* (or commit "unknown"))
  (define commit-matches? (commits-match? commit* tag-commit-sha))
  (make-manifest #:version version
                 #:commit commit*
                 #:date (release-inputs-date ri)
                 #:assets (list (manifest-asset (release-inputs-tarball-name ri)
                                                (release-inputs-tarball-size ri)
                                                (release-inputs-tarball-sha256 ri)))
                 #:traceability (manifest-trace tag-name
                                                tag-commit-sha
                                                (release-inputs-tag-object-sha ri)
                                                commit*
                                                commit-matches?)))

;; ---------------------------------------------------------------------------
;; Version parsing (pure — takes file content string)
;; ---------------------------------------------------------------------------

(define (parse-q-version content)
  ;; Pre-release suffix (e.g. 1.00.00-PRE1) is part of the version string.
  (define m
    (regexp-match
     #rx"\\(define q-version \"([0-9]+\\.[0-9]+\\.[0-9]+(?:-[A-Za-z0-9][A-Za-z0-9.-]*)?)\""
     content))
  (and m (cadr m)))

;; ---------------------------------------------------------------------------
;; SHA-256 of a file (uses sha256sum command)
;; ---------------------------------------------------------------------------

(define (file-sha256 path)
  (call-with-input-file path (lambda (in) (bytes->hex-string (sha256-bytes in))) #:mode 'binary))

;; ---------------------------------------------------------------------------
;; File size
;; ---------------------------------------------------------------------------

(define (file-size-bytes path)
  (file-size path))

;; ---------------------------------------------------------------------------
;; JSON output (manual — no dependency on json library)
;; ---------------------------------------------------------------------------

(define (git-tag-sha tag)
  "Get the SHA that the tag points to (short)."
  (define out
    (with-output-to-string (lambda () (system (format "git rev-list -n 1 ~a 2>/dev/null" tag)))))
  (define trimmed (string-trim out))
  (if (string=? trimmed "") "unknown" trimmed))

(define (git-tag-object-sha tag)
  "Get the annotated tag object SHA if the tag is annotated, #f if lightweight."
  (define out
    (with-output-to-string (lambda () (system (format "git rev-parse ~a 2>/dev/null" tag)))))
  (define trimmed (string-trim out))
  (if (or (string=? trimmed "") (regexp-match? #rx"unknown revision" trimmed)) #f trimmed))

(define (emit-manifest version commit date tarball-path)
  ;; Effect shell: collect raw inputs from filesystem and git
  (define ri (collect-release-inputs version commit date tarball-path))
  ;; Pure core: build manifest from inputs
  (define m (build-manifest ri))
  ;; Render: serialize and print
  (displayln (manifest->json-string m)))

;; ---------------------------------------------------------------------------
;; Effect shell: collect raw inputs from the environment
;; ---------------------------------------------------------------------------

(define (collect-release-inputs version commit date tarball-path)
  (define size
    (if tarball-path
        (file-size-bytes tarball-path)
        0))
  (define sha
    (if tarball-path
        (file-sha256 tarball-path)
        "n/a"))
  (define tarball-name
    (if tarball-path
        (path->string (file-name-from-path tarball-path))
        (format "q-~a.tar.gz" version)))
  (define tag-name (format "v~a" version))
  (define tag-commit-sha (git-tag-sha tag-name))
  (define tag-obj-sha (git-tag-object-sha tag-name))
  (release-inputs version commit date tarball-name size sha tag-commit-sha tag-obj-sha))

;; ---------------------------------------------------------------------------
;; Main
;; ---------------------------------------------------------------------------

(define cli-usage
  "Usage: gen-release-manifest.rkt [--dry-run TAG] | [--version V --tag TAG --commit SHA --tag-commit SHA --tag-object SHA] q-V.tar.gz
  --dry-run TAG: validate the release surface for TAG (annotated tag, full SHAs,
    tag version == canonical q-version) and print the manifest that would be
    generated, without a tarball and without publishing (S2, BUG-0007).")

(define (fail! message)
  (eprintf "gen-release-manifest: ~a\n~a\n" message cli-usage)
  (exit 2))

(define (full-sha? value)
  (and (string? value) (regexp-match? full-sha-rx value)))

(define (regular-nonempty-tarball! raw-path version)
  (define path (string->path raw-path))
  (define kind (file-or-directory-type path #f))
  (unless (eq? kind 'file)
    (fail! (if kind
               (format "tarball is not a regular file: ~a" raw-path)
               (format "tarball does not exist: ~a" raw-path))))
  (when (zero? (file-size path))
    (fail! (format "tarball is empty: ~a" raw-path)))
  (define expected (format "q-~a.tar.gz" version))
  (unless (string=? (path->string (file-name-from-path path)) expected)
    (fail! (format "tarball must be named exactly ~a" expected)))
  path)

(define (git-tag-type! tag)
  (define output (open-output-string))
  (define error-output (open-output-string))
  (define status
    (parameterize ([current-output-port output]
                   [current-error-port error-output])
      (system*/exit-code (find-executable-path "git") "cat-file" "-t" tag)))
  (define type (string-trim (get-output-string output)))
  ;; S1 (BUG-0007): state the violated invariant AND the remediation command.
  (unless (and (zero? status) (string=? type "tag"))
    (fail!
     (format
      "~a must name an annotated tag object, but git cat-file -t ~a => '~a'. Fix with: git tag -fa ~a -m \"~a\" && git push origin ~a --force"
      tag
      tag
      (if (non-empty-string? type) type "?")
      tag
      tag
      tag)))
  type)

(define (git-output! command description)
  (define out (string-trim (with-output-to-string (lambda () (system command)))))
  (unless (full-sha? out)
    (fail! (format "could not obtain full ~a SHA" description)))
  out)

(define (produce! version tag commit tag-commit tag-object raw-path)
  (unless (regexp-match? semver-rx version)
    (fail! "--version must be X.Y.Z"))
  (unless (string=? tag (format "v~a" version))
    (fail! (format "--tag must equal v~a" version)))
  (for ([value (in-list (list commit tag-commit tag-object))]
        [label (in-list '(commit tag-commit tag-object))])
    (unless (full-sha? value)
      (fail! (format "--~a must be a full 40-character SHA" label))))
  (unless (commits-match? commit tag-commit)
    (fail! "--commit and --tag-commit must match exactly"))
  (define path (regular-nonempty-tarball! raw-path version))
  (define date
    (or (getenv "Q_RELEASE_DATE")
        (string-trim (with-output-to-string (lambda () (system "date -u +%Y-%m-%d"))))))
  (define inputs
    (release-inputs version
                    commit
                    date
                    (path->string (file-name-from-path path))
                    (file-size-bytes path)
                    (file-sha256 path)
                    tag-commit
                    tag-object))
  (define workflow-source
    (or (getenv "Q_RELEASE_WORKFLOW_SOURCE_SHA")
        (getenv "GITHUB_WORKFLOW_SHA")
        (getenv "GITHUB_SHA")
        commit))
  (define trusted-run-id (explicit-run-field "Q_RELEASE_WORKFLOW_RUN_ID"))
  (define trusted-run-url (explicit-run-field "Q_RELEASE_WORKFLOW_RUN_URL"))
  (when (or (and trusted-run-id (not trusted-run-url)) (and trusted-run-url (not trusted-run-id)))
    (fail! (string-append "trusted producer run lineage requires both "
                          "Q_RELEASE_WORKFLOW_RUN_ID and Q_RELEASE_WORKFLOW_RUN_URL")))
  (define run-id (or trusted-run-id local-run-sentinel))
  (define run-url (or trusted-run-url local-run-sentinel))
  (define provenance
    (hasheq 'workflow_run_id
            run-id
            'workflow_run_url
            run-url
            'workflow_source_sha
            workflow-source
            'generator_tooling_sha
            (or (getenv "Q_RELEASE_TOOLING_SHA") workflow-source)))
  (displayln (manifest->json-string (build-manifest inputs) #:provenance provenance)))

;; S2 (BUG-0007): dry-run mode — validate inputs and print the manifest that
;; WOULD be generated for TAG, without requiring a tarball and without
;; publishing anything. Used by scripts/release-preflight.rkt; safe to run at
;; any time. Asset size/checksums are placeholders until a real tarball exists.
(define (dry-run! tag)
  (unless (string-prefix? tag "v")
    (fail! (format "--dry-run TAG must start with 'v', got: ~a" tag)))
  (define version (substring tag 1))
  (unless (regexp-match? semver-rx version)
    (fail! (format "--dry-run: tag must encode X.Y.Z, got: ~a" version)))
  (define canonical (read-canonical-version!))
  (unless (string=? version canonical)
    (fail! (format
            "--dry-run: tag version ~a does not match canonical q-version ~a (util/version.rkt)"
            version
            canonical)))
  (git-tag-type! tag)
  (define tag-commit (git-output! (format "git rev-list -n 1 ~a 2>/dev/null" tag) "tag commit"))
  (define tag-object (git-output! (format "git rev-parse ~a 2>/dev/null" tag) "tag object"))
  (define head (git-output! "git rev-parse HEAD 2>/dev/null" "HEAD"))
  ;; In CI (tag push) HEAD IS the tagged commit; locally HEAD may have moved on.
  ;; The dry-run manifest describes the tagged commit either way, and says so.
  (unless (commits-match? head tag-commit)
    (eprintf
     "note: HEAD (~a) is not the tagged commit (~a); dry-run manifest describes the tagged commit\n"
     (substring head 0 12)
     (substring tag-commit 0 12)))
  (define date
    (or (getenv "Q_RELEASE_DATE")
        (string-trim (with-output-to-string (lambda () (system "date -u +%Y-%m-%d"))))))
  (define inputs
    (release-inputs version
                    tag-commit
                    date
                    (format "q-~a.tar.gz" version)
                    0 ; placeholder — no tarball in dry-run
                    "n/a" ; placeholder — no checksum in dry-run
                    tag-commit
                    tag-object))
  (displayln (manifest->json-string (build-manifest inputs)
                                    #:provenance (hasheq 'workflow_run_id
                                                         dry-run-sentinel
                                                         'workflow_run_url
                                                         dry-run-sentinel
                                                         'workflow_source_sha
                                                         head
                                                         'generator_tooling_sha
                                                         (or (getenv "Q_RELEASE_TOOLING_SHA") head))))
  (eprintf
   "DRY-RUN OK: ~a validated (annotated tag; version ~a == canonical; manifest renderable). Asset size/sha256 are placeholders.\n"
   tag
   version))

(define (main)
  (match (vector->list (current-command-line-arguments))
    [(list "--dry-run" tag) (dry-run! tag)]
    [(list "--version"
           version
           "--tag"
           tag
           "--commit"
           commit
           "--tag-commit"
           tag-commit
           "--tag-object"
           tag-object
           path)
     (produce! version tag commit tag-commit tag-object path)]
    [(list path)
     (define version (read-canonical-version!))
     (regular-nonempty-tarball! path version)
     (define tag (format "v~a" version))
     (git-tag-type! tag)
     (produce! version
               tag
               (git-output! "git rev-parse HEAD 2>/dev/null" "HEAD")
               (git-output! (format "git rev-list -n 1 ~a 2>/dev/null" tag) "tag commit")
               (git-output! (format "git rev-parse ~a 2>/dev/null" tag) "tag object")
               path)]
    [_ (fail! "invalid arguments")]))

(module+ main
  (main))
