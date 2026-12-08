#!/usr/bin/env racket
#lang racket/base

;; scripts/release-prep.rkt — one-operation regeneration + verification of the
;; version-derived release artifacts (v1.02.03 W3, GitHub #10182).
;;
;; Background: the v1.02.02 release needed FOUR repair commits because
;; version-derived artifacts drifted after the version bump: the CL5-B1
;; tier-ownership matrix path/digest, the quick-admission hashes bound by
;; tests/test-qt-dependency-review.rkt and tests/test-cl5-b1-admitted-shadow.rkt,
;; the missing artifacts/wave-delivery-integrity/v1.02.02-w{0,5,6}/ registers,
;; the changelog activation language, and the release entry. This module turns
;; that repair cycle into one idempotent operation:
;;
;;   racket scripts/release-prep.rkt --regenerate-derived [--root DIR]
;;   racket scripts/release-prep.rkt --verify-derived   [--root DIR]
;;
;; --regenerate-derived rewrites ONLY derived, structural/version content:
;;   - version surfaces (info.rkt, README badge/install snippet), reusing the
;;     pure sync functions from scripts/sync-version.rkt;
;;   - docs/*.md version references (same skip lists as sync-version --all);
;;   - README metrics (table/prose/markers) via scripts/metrics-helpers.rkt,
;;     plus removal of README merge-conflict markers (known failure mode);
;;   - the current version's tier-ownership matrix + SHA256SUMS via the
;;     canonical generator (scripts/run-tests/inventory.rkt --tier-matrix),
;;     plus the CL5-B1 workflow's tier-matrix path pin;
;;   - the quick-admission record (scripts/testing/quick-audit.rkt
;;     refresh-record!) and its two hash pins (CL5-B1 test + workflow);
;;   - canonical SHA256SUMS for
;;     artifacts/wave-delivery-integrity/v<q-version>-w{0,5,6}
;;     (the v1.02.02 production convention: repo-root-relative, sorted,
;;     two-space separator, trailing newline; w0 additionally binds
;;     docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v<q-version>.md and w6
;;     binds docs/reports/WAVE-INTEGRITY-REHEARSAL-v<q-version>.md).
;;
;; It NEVER authors evidence. Wave provenance content (plan bindings,
;; verdicts, recorded heads), the release-entry prose and its activation
;; decisions, and the per-wave raw evidence files must already exist in the
;; tree. Every missing source is reported and the operation exits non-zero
;; listing the path — nothing is synthesized. The W5 provenance matrix itself
;; keeps its own committed generator (raw/matrix-gen.py, byte-identity pinned
;; by tests/test-artifact-provenance.rkt); release preparation binds and
;; verifies it but does not re-run it.
;;
;; --verify-derived is read-only: presence + version match + determinism.
;; Every derived artifact is recomputed from the current tree and compared
;; byte-for-byte; stale or missing files are listed and the exit is non-zero.
;;
;; Determinism contract: sorted keys/paths, NO timestamps, offline, no gate
;; bypasses. Regenerating twice must leave a byte-identical tree.

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/string
         racket/system
         json
         "version-surface.rkt"
         "sync-version.rkt"
         "metrics-helpers.rkt"
         "../util/sha256.rkt")

(provide main-from-args
         prep-default-root
         prep-regenerate
         prep-verify)

;; ---------------------------------------------------------------------------
;; Paths and version
;; ---------------------------------------------------------------------------

(define prep-script-dir
  (let-values ([(base _name _dir?) (split-path (resolved-module-path-name
                                                (variable-reference->resolved-module-path
                                                 (#%variable-reference))))])
    base))

;; Default operating root: the repository that ships this script.
(define (prep-default-root)
  (simplify-path (build-path prep-script-dir 'up)))

(struct prep-issue (kind path detail) #:transparent)

(define (rel-of root abs)
  (path->string (find-relative-path root abs)))

(define (read-file-or-false abs)
  (and (file-exists? abs) (file->string abs)))

(define (write-atomic! abs content)
  (make-parent-directory* abs)
  (call-with-output-file abs (lambda (out) (display content out)) #:exists 'truncate))

(define (sha256-file-hex abs)
  (sha256-hex (file->bytes abs)))

;; ---------------------------------------------------------------------------
;; Metrics counting (same semantics as scripts/metrics.rkt)
;; ---------------------------------------------------------------------------

(define (base-keep? s)
  (and (string-suffix? s ".rkt")
       (not (string-contains? s "/compiled/"))
       (not (string-contains? s ".zo"))
       (not (string-contains? s "/__pycache__/"))
       (not (string-contains? s "/.git/"))))

(define (under-tests? s)
  (or (string-prefix? s "tests/") (string-contains? s "/tests/")))

;; git-tracked enumeration first (identical to metrics.rkt), filesystem walk
;; as the deterministic fallback for non-git trees (fixtures).
(define (counted-rkt-rels root)
  (or (git-tracked-rkt-rels root)
      (sort (for/list ([f (in-directory root)]
                       #:when (let ([rel (path->string (find-relative-path root f))])
                                (and (base-keep? rel) (not (string-prefix? rel ".git/")))))
              (path->string (find-relative-path root f)))
            string<?)))

(define (git-tracked-rkt-rels root)
  (define git (find-executable-path "git"))
  (and git
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (define out (open-output-string))
         (define ok?
           (parameterize ([current-output-port out]
                          [current-error-port out]
                          [current-directory root])
             (zero? (system*/exit-code git "ls-files" "--cached" "*.rkt"))))
         (and ok?
              (let ([ls (filter non-empty-string? (string-split (get-output-string out) "\n"))])
                (and (pair? ls) ls))))))

(define (compute-metrics root)
  (define rels (counted-rkt-rels root))
  (define test-rels (filter under-tests? rels))
  (define src-rels (filter (lambda (s) (not (under-tests? s))) rels))
  (define (line-count rs)
    (for/sum ([r rs])
             (with-handlers ([exn:fail? (lambda (_) 0)])
               (length (file->lines (build-path root r))))))
  (define (assertion-count rs)
    (for/sum ([r rs])
             (with-handlers ([exn:fail? (lambda (_) 0)])
               (for/sum ([l (file->lines (build-path root r))])
                        (if (regexp-match? #rx"[(]check-" l) 1 0)))))
  (define n-test (length test-rels))
  (define n-src (length src-rels))
  (define l-test (line-count test-rels))
  (define l-src (line-count src-rels))
  (define n-assert (assertion-count test-rels))
  (values (hash "test-files"
                (number->string n-test)
                "source-modules"
                (number->string n-src)
                "source-lines"
                (number->string l-src)
                "test-lines"
                (number->string l-test)
                "test-assertions"
                (number->string n-assert))
          (list (cons "Source modules" (number->string n-src))
                (cons "Test files" (number->string n-test))
                (cons "Source lines" (number->string l-src))
                (cons "Test lines" (number->string l-test))
                (cons "Test assertions" (number->string n-assert)))))

;; ---------------------------------------------------------------------------
;; README hygiene
;; ---------------------------------------------------------------------------

(define (conflict-marker-line? line)
  (regexp-match? #rx"^(<<<<<<<|=======|>>>>>>>)" line))

;; ---------------------------------------------------------------------------
;; docs/*.md version-reference sweep (same policy as sync-version --all)
;; ---------------------------------------------------------------------------

(define (skip-rel? f rel)
  (or (string-prefix? rel ".git/") (string-prefix? rel "compiled/") (skip-md-path? f)))

(define (md-sweep root)
  (for/list ([f (in-directory root)]
             #:when (let ([ext (filename-extension f)])
                      (and ext (equal? (bytes->string/utf-8 ext) "md"))))
    f))

;; ---------------------------------------------------------------------------
;; Canonical SHA256SUMS (wave-delivery-integrity / tier-ownership convention)
;; ---------------------------------------------------------------------------

(define (dir-file-rels root dir-abs)
  (for/list ([f (in-directory dir-abs)]
             #:when (file-exists? f))
    (path->string (find-relative-path root f))))

(define (canonical-sums-text root dir-abs externals)
  (define in-dir
    (filter (lambda (r) (not (equal? (path->string (file-name-from-path r)) "SHA256SUMS")))
            (dir-file-rels root dir-abs)))
  (define all (sort (append in-dir externals) string<?))
  (string-append (string-join (for/list ([r all])
                                (string-append (sha256-file-hex (build-path root r)) "  " r))
                              "\n")
                 "\n"))

;; ---------------------------------------------------------------------------
;; Changelog release entry
;; ---------------------------------------------------------------------------

(define (entry-heading-rx V)
  (regexp (string-append "^## v" (regexp-quote V) " — ")))

(define (entry-heading-indexes lines V)
  (define rx (entry-heading-rx V))
  (for/list ([l (in-list lines)]
             [i (in-naturals)]
             #:when (regexp-match? rx l))
    i))

(define (next-heading-index lines from)
  (for/first ([l (in-list (drop lines from))]
              [i (in-naturals from)]
              #:when (regexp-match? #rx"^## " l))
    i))

(define REQUIRED-ENTRY-LANGUAGE
  (list (cons #px"Released [0-9]{4}-[0-9]{2}-[0-9]{2}\\." "a 'Released YYYY-MM-DD.' line")
        (cons #px"(?i:milestone) #[0-9]+" "a milestone reference")
        (cons #rx"(?i:activated)" "activation language")
        (cons #rx"(?i:not activated)" "an explicit not-activated statement")))

;; ---------------------------------------------------------------------------
;; Quick-admission pins
;; ---------------------------------------------------------------------------

(define cl5-test-rel "tests/test-cl5-b1-admitted-shadow.rkt")
(define cl5-workflow-rel ".github/workflows/cl5-b1-admitted-shadow.yml")

;; ---------------------------------------------------------------------------
;; Wave-delivery-integrity registers
;; ---------------------------------------------------------------------------

(define wave-frozen-files
  '("failure-register.json" "w4-reproduction.json" "raw/plan-failure-mode-register.txt"))

(define (wave-required-files w)
  (cond
    [(equal? w "w0") (append wave-frozen-files '("provenance.json"))]
    [(equal? w "w5") '("provenance-matrix.json" "raw/matrix-gen.py")]
    [(equal? w "w6") '("injection-matrix.json" "raw/injection-matrix-gen.py")]
    [else '()]))

(define (wave-external-docs V w)
  (cond
    [(equal? w "w0") (list (format "docs/reports/WAVE-DELIVERY-INTEGRITY-CONTRACT-v~a.md" V))]
    [(equal? w "w6") (list (format "docs/reports/WAVE-INTEGRITY-REHEARSAL-v~a.md" V))]
    [else '()]))

;; The frozen campaign register content is copy-forward: every released
;; version's w0 carries byte-identical frozen files (verified across
;; v1.01.04..v1.02.02). A difference is drift, not evolution.
(define (check-frozen-register-equality! root fail prev-dir-abs dir-rel)
  (for ([f (in-list wave-frozen-files)])
    (define cur (build-path root dir-rel f))
    (define prev (build-path prev-dir-abs f))
    (when (and (file-exists? cur)
               (file-exists? prev)
               (not (equal? (file->bytes cur) (file->bytes prev))))
      (fail "stale"
            (string-append dir-rel "/" f)
            (format "frozen register content differs from the previous version's register")))))

;; Every file name bound by the previous version's register must still be
;; present under the current register (deletions are drift).
(define (check-prev-name-superset! root fail prev-dir-abs dir-rel)
  (define prev-sums (build-path prev-dir-abs "SHA256SUMS"))
  (when (file-exists? prev-sums)
    (define prev-names
      (for/list ([l (in-list (string-split (file->string prev-sums) "\n"))]
                 #:when (non-empty-string? (string-trim l)))
        (define parts (regexp-split #rx"  " (string-trim l)))
        (and (= (length parts) 2)
             (let ([p (cadr parts)])
               (and (string-prefix? p (path->string (file-name-from-path prev-dir-abs))) p)))))
    (define prev-rel-names
      (filter values
              (for/list ([p prev-names])
                (and p (find-relative-path prev-dir-abs (string->path p))))))
    (for ([n (in-list prev-rel-names)])
      (unless (file-exists? (build-path root dir-rel n))
        (fail "stale"
              (string-append dir-rel "/" (path->string n))
              "bound in the previous version's register but missing here")))))

(define (previous-wave-version root V)
  (define base (build-path root "artifacts" "wave-delivery-integrity"))
  (cond
    [(not (directory-exists? base)) #f]
    [else
     (define versions
       (for/list ([d (in-list (directory-list base))]
                  #:when (directory-exists? (build-path base d)))
         (define m (regexp-match #rx"^v([0-9]+\\.[0-9]+\\.[0-9]+)-w0$" (path->string d)))
         (and m (cadr m))))
     (define prior
       (sort (filter (lambda (x) (and x (version<? x V))) (filter values versions)) version<?))
     (and (pair? prior) (last prior))]))

;; ---------------------------------------------------------------------------
;; The one operation
;; ---------------------------------------------------------------------------

;; mode is 'verify (read-only) or 'regenerate (writes derived artifacts).
;; Returns (values issues action-labels).
(define (run-prep root mode)
  (define write? (eq? mode 'regenerate))
  (define issues '())
  (define actions '())
  (define (fail kind path detail)
    (set! issues (cons (prep-issue kind path detail) issues)))
  (define (act! label)
    (set! actions (cons label actions)))

  (printf "release-prep: root ~a~n" root)
  (printf "release-prep: mode ~a~n" mode)

  ;; -- canonical version ----------------------------------------------------
  (define version-abs (build-path root "util" "version.rkt"))
  (define V
    (and (file-exists? version-abs) (parse-q-version-from-content (file->string version-abs))))
  (cond
    [(not V)
     (fail "error" "util/version.rkt" "cannot parse q-version from util/version.rkt")
     (values (reverse issues) (reverse actions))]
    [else
     (printf "release-prep: canonical version ~a (from util/version.rkt)~n" V)

     ;; -- version surfaces: info.rkt + README badge/snippet ------------------
     (define info-abs (build-path root "info.rkt"))
     (cond
       [(not (file-exists? info-abs)) (fail "missing" "info.rkt" "info.rkt missing")]
       [else
        (define content (file->string info-abs))
        (define iv (parse-info-version-from-content content))
        (cond
          [(not iv) (fail "error" "info.rkt" "cannot parse (define version ...)")]
          [(equal? iv V) (void)]
          [else
           (if write?
               (begin
                 (write-atomic! info-abs (sync-info-rkt content V))
                 (act! (format "[write] info.rkt: version synced to ~a" V)))
               (fail "stale" "info.rkt" (format "version ~a, canonical ~a" iv V)))])])

     (define readme-abs (build-path root "README.md"))
     (cond
       [(not (file-exists? readme-abs)) (fail "missing" "README.md" "README.md missing")]
       [else
        (define c0 (file->string readme-abs))
        (define labels '())
        (define c1 (sync-readme c0 V))
        (unless (equal? c1 c0)
          (set! labels (cons "version badge/install snippet drift" labels)))
        ;; merge-conflict markers (known failure mode) — remove the marker
        ;; lines; resolving the two sides' prose stays a human decision.
        (define marker-lines
          (for/list ([l (in-list (string-split c1 "\n" #:trim? #f))]
                     #:when (conflict-marker-line? l))
            l))
        (define c2
          (string-join (filter (lambda (l) (not (conflict-marker-line? l)))
                               (string-split c1 "\n" #:trim? #f))
                       "\n"))
        (unless (equal? c2 c1)
          (set! labels
                (cons (format "~a merge-conflict marker line(s)" (length marker-lines)) labels)))
        ;; metrics (same computation as scripts/metrics.rkt --sync-all)
        (define-values (metrics-map computed) (compute-metrics root))
        (define c3 (compute-all-sync c2 metrics-map computed))
        (unless (equal? c3 c2)
          (set! labels (cons "README metrics (table/prose/markers) drift" labels)))
        (unless (equal? c3 c0)
          (if write?
              (begin
                (write-atomic! readme-abs c3)
                (for ([l (in-list (reverse labels))])
                  (act! (format "[write] README.md: ~a fixed" l))))
              (for ([l (in-list (reverse labels))])
                (fail "stale" "README.md" l))))])

     ;; -- docs/*.md version-reference sweep -----------------------------------
     (define docs-dir (build-path root "docs"))
     (when (directory-exists? docs-dir)
       (for ([f (in-list (md-sweep root))])
         (define rel (rel-of root f))
         (unless (skip-rel? f rel)
           (define result (sync-md-content (file->string f) V (file-name-from-path f)))
           (define new-content (car result))
           (define n (cdr result))
           (when (> n 0)
             (if write?
                 (begin
                   (write-atomic! f new-content)
                   (act! (format "[write] ~a: ~a version ref(s) synced" rel n)))
                 (fail "stale" rel (format "~a version ref(s) drift" n)))))))

     ;; -- changelog release entry ---------------------------------------------
     (define cl-abs (build-path root "CHANGELOG.md"))
     (cond
       [(not (file-exists? cl-abs)) (fail "missing" "CHANGELOG.md" "CHANGELOG.md missing")]
       [else
        (define cl-lines (string-split (file->string cl-abs) "\n" #:trim? #f))
        (define idxs (entry-heading-indexes cl-lines V))
        (cond
          [(null? idxs)
           (fail "missing"
                 "CHANGELOG.md"
                 (format "no release entry for v~a (expected '## v~a — <date>')" V V))]
          [(> (length idxs) 1)
           (fail "stale" "CHANGELOG.md" (format "duplicate release entries for v~a" V))]
          [else
           (define start (car idxs))
           (define end (or (next-heading-index cl-lines (add1 start)) (length cl-lines)))
           (define block (string-join (take (drop cl-lines (add1 start)) (- end (add1 start))) "\n"))
           (for ([req (in-list REQUIRED-ENTRY-LANGUAGE)])
             (unless (regexp-match? (car req) block)
               (fail "stale" "CHANGELOG.md" (format "entry for v~a lacks ~a" V (cdr req)))))
           ;; version-reference sync inside the entry only; activation
           ;; language and every other sentence are never rewritten.
           (define sync-rx #rx"synchronized to v[0-9]+\\.[0-9]+\\.[0-9]+")
           ;; Bound the rewrite to the CURRENT entry block [start, end):
           ;; historical entries keep their own synchronization records.
           (define entry-lines (take (drop cl-lines start) (- end start)))
           (define stale-refs
             (for/list ([l (in-list entry-lines)]
                        [i (in-naturals start)]
                        #:when
                        (let ([m (regexp-match sync-rx l)])
                          (and m (not (equal? (car m) (string-append "synchronized to v" V))))))
               i))
           (when (pair? stale-refs)
             (if write?
                 (let* ([head (take cl-lines start)]
                        [tail (drop cl-lines end)]
                        [body (map (lambda (l)
                                     (regexp-replace sync-rx l (string-append "synchronized to v" V)))
                                   entry-lines)]
                        [new-text (string-join (append head body tail) "\n")])
                   (write-atomic! cl-abs new-text)
                   (act! (format "[write] CHANGELOG.md: entry version references synced to v~a" V)))
                 (fail "stale"
                       "CHANGELOG.md"
                       (format "entry cites 'synchronized to v<X>' with X ≠ ~a" V))))])])

     ;; -- tier-ownership matrix ------------------------------------------------
     (define inventory-rel "scripts/run-tests/inventory.rkt")
     (define tier-dir-rel (format "artifacts/tier-ownership/v~a-w0" V))
     (define matrix-rel (string-append tier-dir-rel "/ownership-matrix.json"))
     (define sums-rel (string-append tier-dir-rel "/SHA256SUMS"))
     (when (file-exists? (build-path root inventory-rel))
       (define inventory-abs (build-path root inventory-rel))
       (cond
         [write?
          (define before
            (and (file-exists? (build-path root matrix-rel))
                 (file->bytes (build-path root matrix-rel))))
          (define out (open-output-string))
          (define code
            (parameterize ([current-output-port out]
                           [current-error-port out]
                           [current-directory root])
              (system*/exit-code (find-executable-path "racket")
                                 (path->string inventory-abs)
                                 "--ownership-map"
                                 "--tier-matrix"
                                 matrix-rel)))
          (cond
            [(zero? code)
             ;; the generator rewrites unconditionally; report real changes only
             (define after (file->bytes (build-path root matrix-rel)))
             (unless (equal? before after)
               (act! (format "[write] ~a regenerated (inventory.rkt --tier-matrix)" matrix-rel)))]
            [else
             (fail "error"
                   matrix-rel
                   (format "tier-ownership generation failed (exit ~a): ~a"
                           code
                           (string-trim (get-output-string out))))])]
         [else
          (unless (file-exists? (build-path root matrix-rel))
            (fail "missing" matrix-rel "tier-ownership matrix missing for the current version"))])
       (when (file-exists? (build-path root matrix-rel))
         ;; drift check: matrix must describe the current tree (red-CI check)
         (define out2 (open-output-string))
         (define code2
           (parameterize ([current-output-port out2]
                          [current-error-port out2]
                          [current-directory root])
             (system*/exit-code (find-executable-path "racket")
                                (path->string inventory-abs)
                                "--ownership-map"
                                "--check"
                                matrix-rel)))
         (unless (zero? code2)
           (fail "stale"
                 matrix-rel
                 (format "matrix-vs-reality drift (inventory --check): ~a"
                         (string-trim (get-output-string out2)))))
         ;; canonical SHA256SUMS over the tier dir
         (define sums-text (canonical-sums-text root (build-path root tier-dir-rel) '()))
         (define sums-path (build-path root sums-rel))
         (unless (equal? (read-file-or-false sums-path) sums-text)
           (if write?
               (begin
                 (write-atomic! sums-path sums-text)
                 (act! (format "[write] ~a regenerated" sums-rel)))
               (fail "stale" sums-rel "SHA256SUMS is not the canonical regeneration"))))
       ;; CL5-B1 workflow path pin
       (define wf-abs (build-path root cl5-workflow-rel))
       (when (file-exists? wf-abs)
         (define wf-content (file->string wf-abs))
         (define wf-new
           (regexp-replace
            #rx"artifacts/tier-ownership/v[0-9]+\\.[0-9]+\\.[0-9]+-w0/ownership-matrix.json"
            wf-content
            matrix-rel))
         (unless (equal? wf-new wf-content)
           (if write?
               (begin
                 (write-atomic! wf-abs wf-new)
                 (act! (format "[write] ~a: tier-matrix path pin synced" cl5-workflow-rel)))
               (fail "stale"
                     cl5-workflow-rel
                     "tier-matrix path pin does not name the current version")))))

     ;; -- quick-admission record + pins ----------------------------------------
     (define qa-rel "scripts/testing/quick-audit.rkt")
     (define record-rel "tests/.quick-admission.rktd")
     (when (file-exists? (build-path root qa-rel))
       (define record-abs (build-path root "tests" ".quick-admission.rktd"))
       (cond
         [write?
          (define before (and (file-exists? record-abs) (file->bytes record-abs)))
          (with-handlers ([exn:fail? (lambda (e) (fail "error" record-rel (exn-message e)))])
            ((dynamic-require (build-path root qa-rel) 'refresh-record!) root)
            (unless (equal? before (file->bytes record-abs))
              (act! (format "[write] ~a refreshed (quick-audit refresh-record!)" record-rel))))]
         [else
          (unless (file-exists? record-abs)
            (fail "missing" record-rel "quick-admission record missing"))])
       (when (file-exists? record-abs)
         (define owners ((dynamic-require (build-path root qa-rel) 'admitted-owners)))
         (for ([o (in-list owners)])
           (define st ((dynamic-require (build-path root qa-rel) 'owner-admission-state) root o))
           (unless (eq? ((dynamic-require (build-path root qa-rel) 'admission-state-status) st)
                        'admitted)
             (fail "stale"
                   record-rel
                   (format "owner ~a: ~a"
                           o
                           ((dynamic-require (build-path root qa-rel) 'admission-state-reason) st)))))
         (define rec-hex (sha256-file-hex record-abs))
         (define test-abs (build-path root cl5-test-rel))
         (when (file-exists? test-abs)
           (define t0 (file->string test-abs))
           (define t1
             (regexp-replace #px"\\(define admission-sha256 \"[0-9a-f]{64}\"\\)"
                             t0
                             (string-append "(define admission-sha256 \"" rec-hex "\")")))
           (unless (equal? t1 t0)
             (if write?
                 (begin
                   (write-atomic! test-abs t1)
                   (act! (format "[write] ~a: admission-sha256 pin synced" cl5-test-rel)))
                 (fail "stale" cl5-test-rel "admission-sha256 pin does not match the record"))))
         (define wf2-abs (build-path root cl5-workflow-rel))
         (when (file-exists? wf2-abs)
           (define w0 (file->string wf2-abs))
           (define w1
             (regexp-replace #px"echo '[0-9a-f]{64}  tests/\\.quick-admission\\.rktd'"
                             w0
                             (string-append "echo '" rec-hex "  tests/.quick-admission.rktd'")))
           (unless (equal? w1 w0)
             (if write?
                 (begin
                   (write-atomic! wf2-abs w1)
                   (act! (format "[write] ~a: quick-admission hash pin synced" cl5-workflow-rel)))
                 (fail "stale"
                       cl5-workflow-rel
                       "quick-admission hash pin does not match the record"))))))

     ;; -- wave-delivery-integrity registers -------------------------------------
     (define prev-version (previous-wave-version root V))
     (for ([w (in-list '("w0" "w5" "w6"))])
       (define dir-rel (format "artifacts/wave-delivery-integrity/v~a-~a" V w))
       (define dir-abs (build-path root dir-rel))
       (define externals (wave-external-docs V w))
       (for ([e (in-list externals)])
         (unless (file-exists? (build-path root e))
           (fail "missing" e "wave-integrity binding document missing for the current version")))
       (cond
         [(not (directory-exists? dir-abs))
          (fail
           "missing"
           dir-rel
           (format
            "wave-delivery-integrity register directory missing (expected files: ~a; bound docs: ~a)"
            (string-join (wave-required-files w) ", ")
            (string-join externals ", ")))]
         [else
          (define complete?
            (and (andmap (lambda (r) (file-exists? (build-path root dir-rel r)))
                         (wave-required-files w))
                 (andmap (lambda (e) (file-exists? (build-path root e))) externals)))
          (for ([r (in-list (wave-required-files w))])
            (unless (file-exists? (build-path root dir-rel r))
              (fail "missing"
                    (string-append dir-rel "/" r)
                    "required register file missing (wave record source; never synthesized)")))
          ;; w0: provenance version match + frozen copy-forward equality
          (when (equal? w "w0")
            (define prov-rel (string-append dir-rel "/provenance.json"))
            (define prov-abs (build-path root prov-rel))
            (when (file-exists? prov-abs)
              (with-handlers ([exn:fail? (lambda (e) (fail "error" prov-rel (exn-message e)))])
                (define j (with-input-from-file prov-abs read-json))
                (define pv (and (hash? j) (hash-ref j 'version (hash-ref j "version" #f))))
                (unless (equal? pv V)
                  (fail "stale" prov-rel (format "provenance version ~a, canonical ~a" pv V)))))
            (when prev-version
              (check-frozen-register-equality!
               root
               fail
               (build-path root "artifacts" "wave-delivery-integrity" (format "v~a-w0" prev-version))
               dir-rel)
              (check-prev-name-superset!
               root
               fail
               (build-path root "artifacts" "wave-delivery-integrity" (format "v~a-w0" prev-version))
               dir-rel)))
          ;; w5: the matrix records its own generator's digest
          (when (equal? w "w5")
            (define matrix-abs (build-path root dir-rel "provenance-matrix.json"))
            (define gen-abs (build-path root dir-rel "raw" "matrix-gen.py"))
            (when (and (file-exists? matrix-abs) (file-exists? gen-abs))
              (with-handlers ([exn:fail? (lambda (e)
                                           (fail "error"
                                                 (string-append dir-rel "/provenance-matrix.json")
                                                 (exn-message e)))])
                (define j (with-input-from-file matrix-abs read-json))
                (define recorded
                  (and (hash? j)
                       (let ([gen (hash-ref j 'generator (hash-ref j "generator" #f))])
                         (and (hash? gen) (hash-ref gen 'sha256 (hash-ref gen "sha256" #f))))))
                (when (string? recorded)
                  (unless (equal? recorded (sha256-file-hex gen-abs))
                    (fail "stale"
                          (string-append dir-rel "/provenance-matrix.json")
                          "recorded generator digest does not match raw/matrix-gen.py"))))))
          ;; canonical SHA256SUMS (never rewritten over an incomplete register)
          (when complete?
            (define sums-text (canonical-sums-text root dir-abs externals))
            (define sums-path (build-path root dir-rel "SHA256SUMS"))
            (unless (equal? (read-file-or-false sums-path) sums-text)
              (if write?
                  (begin
                    (write-atomic! sums-path sums-text)
                    (act! (format "[write] ~a/SHA256SUMS regenerated" dir-rel)))
                  (fail "stale"
                        (string-append dir-rel "/SHA256SUMS")
                        "SHA256SUMS is not the canonical regeneration"))))]))

     ;; -- report ----------------------------------------------------------------
     (values (reverse issues) (reverse actions))]))

;; ---------------------------------------------------------------------------
;; Entry points
;; ---------------------------------------------------------------------------

(define (print-report issues)
  (cond
    [(null? issues)
     (displayln "release-prep: OK — all version-derived artifacts present and current")
     0]
    [else
     (printf "release-prep: FAILED — ~a issue(s):~n" (length issues))
     (for ([i (in-list (sort issues
                             (lambda (a b)
                               (let ([pa (prep-issue-path a)]
                                     [pb (prep-issue-path b)])
                                 (if (string=? pa pb)
                                     (string<? (prep-issue-detail a) (prep-issue-detail b))
                                     (string<? pa pb))))))])
       (printf "release-prep: [~a] ~a: ~a~n"
               (prep-issue-kind i)
               (prep-issue-path i)
               (prep-issue-detail i)))
     1]))

(define (prep-verify [root (prep-default-root)])
  (define-values (issues _actions) (run-prep root 'verify))
  (print-report issues))

(define (prep-regenerate [root (prep-default-root)])
  (define-values (_issues actions) (run-prep root 'regenerate))
  (for ([a (in-list actions)])
    (printf "release-prep: ~a~n" a))
  ;; the regeneration is only done when the verification pass agrees
  (define-values (issues _) (run-prep root 'verify))
  (print-report issues))

(define (usage)
  (displayln "usage: racket scripts/release-prep.rkt --verify-derived [--root DIR]")
  (displayln "       racket scripts/release-prep.rkt --regenerate-derived [--root DIR]"))

;; Returns the process exit code. Accepts exactly the two mode flags plus an
;; optional --root (this is the delegation surface used by sync-version.rkt).
(define (main-from-args argv)
  (define mode #f)
  (define root #f)
  (let loop ([rest argv])
    (cond
      [(null? rest) (void)]
      [(string=? (car rest) "--regenerate-derived")
       (when mode
         (error 'release-prep "mutually exclusive mode flags"))
       (set! mode 'regenerate)
       (loop (cdr rest))]
      [(string=? (car rest) "--verify-derived")
       (when mode
         (error 'release-prep "mutually exclusive mode flags"))
       (set! mode 'verify)
       (loop (cdr rest))]
      [(string=? (car rest) "--root")
       (unless (pair? (cdr rest))
         (error 'release-prep "--root requires a directory"))
       (set! root (simplify-path (path->complete-path (cadr rest))))
       (loop (cddr rest))]
      [else (error 'release-prep "unknown argument: ~a" (car rest))]))
  (unless mode
    (usage)
    (exit 2))
  (define target (or root (prep-default-root)))
  (if (eq? mode 'verify)
      (prep-verify target)
      (prep-regenerate target)))

(module+ main
  (exit (main-from-args (vector->list (current-command-line-arguments)))))
