#lang racket

;; Tests for scripts/cl5/w3-mutants.rkt (CL5 W3.3 synthetic mutant candidates).
;;
;; Pure/unit tests run everywhere. The two live-repository tests (byte-for-byte
;; regeneration and per-candidate patch application against the pinned base
;; blobs) need `git cat-file -e 12c21a1c^{commit}`; in a shallow checkout they
;; print a skip note instead of failing, the same pattern as
;; tests/test-cl5-contract-layer.rkt.

(require json
         rackunit
         racket/file
         racket/list
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         "../scripts/cl5/w3-mutants.rkt"
         "../util/sha256.rkt")

(define-runtime-path artifact-runtime "../docs/reports/CL5-W3-MUTANTS-CANDIDATES-12c21a1c.json")
(define artifact (path->string artifact-runtime))
(define artifact-present? (file-exists? artifact))
(check-equal? (file-name-from-path artifact) (file-name-from-path (default-artifact-path)))

(define base-available?
  (and (find-executable-path "git")
       (let ([git (find-executable-path "git")])
         (define-values (proc _out _in _err)
           (subprocess #f
                       #f
                       #f
                       git
                       "-C"
                       (path->string (current-directory))
                       "cat-file"
                       "-e"
                       (string-append base-revision "^{commit}")))
         (subprocess-wait proc)
         (zero? (subprocess-status proc)))))

(define (skip! what)
  (eprintf "SKIP: ~a (needs git history at ~a)\n" what base-short))

(define (sha256-text text)
  (sha256-hex (string->bytes/utf-8 text)))

(define (delimiter-count text chars)
  (for/fold ([n 0]) ([c (in-string text)])
    (if (memv c chars)
        (add1 n)
        n)))

(define (coverage-text entries)
  (with-output-to-string (lambda () (write-json (hasheq 'entries entries)))))

(define (base-info)
  (hash 'revision
        base-revision
        'short
        base-short
        'tree
        "test-tree"
        'baseline-run
        "0"
        'baseline-record
        "test"))

(define synthetic-coverage
  (coverage-text
   (list (hasheq 'test "tests/test-a.rkt" 'covers '("agent/a.rkt") 'source "metadata")
         (hasheq 'test "tests/test-b.rkt" 'covers '("agent/b.rkt") 'source "metadata"))))

(define synthetic-a
  (string-append "#lang racket/base\n"
                 "(define (guarded a b)\n"
                 "  (and (> a b) (not #f)))\n"
                 ";; (error 'commented \"never mutated\")\n"
                 "(define label \"covered\")\n"
                 "(define status 'required)\n"))
(define synthetic-b
  (string-append "#lang racket/base\n"
                 "(define (boom x)\n"
                 "  (error 'boom \"x\" x))\n"
                 "(define (check x)\n"
                 "  (unless x (raise-argument-error 'check \"x\" x)))\n"))

(define (synthetic-source [extra (hash)])
  (define texts
    (for/fold ([acc (hash "agent/a.rkt" synthetic-a "agent/b.rkt" synthetic-b)])
              ([(path text) (in-hash extra)])
      (hash-set acc path text)))
  (hash-source texts synthetic-coverage (base-info)))

;; ---- forbidden paths ---------------------------------------------------------------

(test-case "forbidden paths cover tests, CI, workflow and manifest carriers"
  (for ([path (in-list '("tests/test-cl5-w3-mutants.rkt" "tests/.coverage-manifest.json"
                                                         "tests/.quick-admission.rktd"
                                                         ".github/workflows/ci.yml"
                                                         "ci/registry.json"
                                                         "docs/reports/x.md"
                                                         "artifacts/mutation-pilot/run-1/findings.md"
                                                         "scripts/cl5/w3-mutants.rkt"
                                                         "scripts/metrics.rkt"
                                                         "scripts/run-tests.rkt"))])
    (check-true (forbidden-path? path) path))
  (for ([path (in-list '("agent/loop.rkt" "scripts/testing/full-plan.rkt"
                                          "extensions/gsd/workflow-status.rkt"
                                          "util/version.rkt"))])
    (check-false (forbidden-path? path) path)))

(test-case "a test file in the universe is excluded and never mutated"
  (define src (synthetic-source (hash "tests/test-sneaky.rkt" synthetic-a)))
  (define manifest (generate-manifest src))
  (check-eq? (hash-ref (hash-ref manifest "exclusions") "forbidden-path" 0) 1)
  (for ([candidate (in-list (hash-ref manifest "candidates"))])
    (for ([module (in-list (hash-ref candidate "modules"))])
      (check-false (forbidden-path? module) module))))

;; ---- operator semantics on a small module -----------------------------------------

(test-case "comments are never mutation sites"
  (define-values (sites _rejected) (scan-source "agent/a.rkt" synthetic-a))
  (for ([site (in-list sites)])
    (check-false (regexp-match? #rx"never mutated" (site-old-line site)))))

(test-case "each synthetic class rewrites a well-formed token"
  (define-values (sites _rejected) (scan-source "agent/a.rkt" synthetic-a))
  (define by-class
    (for/fold ([acc (hash)]) ([site (in-list sites)])
      (hash-update acc (site-class site) (lambda (v) (cons site v)) '())))
  (for ([class (in-list (list "guard-inversion" "boundary-shift" "vocabulary-keyword-change"))])
    (check-true (>= (length (hash-ref by-class class '())) 1) class))
  (define (rewrites class)
    (for/list ([site (in-list (hash-ref by-class class '()))])
      (list (site-op site) (site-old site) (site-new site))))
  (check-true (and (member (list "guard-and-or" "and" "or") (rewrites "guard-inversion")) #t))
  (check-true (and (member (list "boundary-comparison" ">" ">=") (rewrites "boundary-shift")) #t))
  (check-true (and (member (list "vocabulary-quoted" "required" "selected")
                           (rewrites "vocabulary-keyword-change"))
                   #t))
  (check-true (and (member (list "vocabulary-string" "covered" "escalate")
                           (rewrites "vocabulary-keyword-change"))
                   #t))
  ;; the raise site on agent/b.rkt becomes a return
  (define-values (b-sites _b-rejected) (scan-source "agent/b.rkt" synthetic-b))
  (check-true (and (member (list "error-raise-to-return" "(error" "(values")
                           (for/list ([site (in-list b-sites)])
                             (list (site-op site) (site-old site) (site-new site))))
                   #t)))

(test-case "every rewrite is paren-neutral"
  (for ([path (in-list (list "agent/a.rkt" "agent/b.rkt"))]
        [text (in-list (list synthetic-a synthetic-b))])
    (define-values (sites _rejected) (scan-source path text))
    (for ([site (in-list sites)])
      (for ([char (in-list (list #\( #\) #\[ #\]))])
        (check-eq? (delimiter-count (site-old site) (list char))
                   (delimiter-count (site-new site) (list char))
                   (format "~a on ~a" (site-old site) char))))))

(test-case "the site cap is per (module, operator), not per line"
  ;; Five matching lines for ONE operator in ONE module: the module-wide budget is
  ;; 3 sites, so two matches are rejected as site-cap. A per-line budget would
  ;; instead take all five (each line has a single match).
  (define body
    (for/list ([index (in-range 5)])
      (format "(define (f~a a b) (and a b))" index)))
  (define text (string-append (string-join (cons "#lang racket/base" body) "\n") "\n"))
  (define-values (sites rejected) (scan-source "agent/cap.rkt" text))
  (check-equal? (length sites) site-cap)
  (check-equal? (length sites) 3)
  (check-equal? (hash-ref rejected "site-cap" 0) 2)
  (check-equal? (map site-line sites) '(2 3 4))
  (for ([site (in-list sites)])
    (check-equal? (site-op site) "guard-and-or")
    (check-equal? (site-path site) "agent/cap.rkt")))

(test-case "the manifest records the pre-registered vocabulary substitution table"
  (define manifest (generate-manifest (synthetic-source)))
  (define selection (hash-ref manifest "selection"))
  (define table (hash-ref selection "vocabulary-substitutions"))
  (define (row->pair row)
    (cons (hash-ref row "from") (hash-ref row "to")))
  (check-equal? (map row->pair table) vocabulary-substitutions)
  (check-equal? (hash-ref selection "vocabulary-tokens") vocabulary-tokens)
  ;; every substitution stays inside the closed vocabulary and changes the token
  (for ([row (in-list table)])
    (define from (hash-ref row "from"))
    (define to (hash-ref row "to"))
    (check-true (and (member from vocabulary-tokens) #t) from)
    (check-true (and (member to vocabulary-tokens) #t) to)
    (check-false (equal? from to) from))
  ;; every closed token has exactly one recorded substitution
  (check-equal? (sort (map (lambda (row) (hash-ref row "from")) table) string<?)
                (sort (remove-duplicates vocabulary-tokens) string<?))
  (when artifact-present?
    (define frozen (string-keyed (read-json (open-input-string (file->string artifact)))))
    (define frozen-table (hash-ref (hash-ref frozen "selection") "vocabulary-substitutions"))
    (check-equal? (map row->pair frozen-table) vocabulary-substitutions)))

;; ---- deterministic generation -----------------------------------------------------

(test-case "synthetic generation is byte-identical across runs"
  (define src (synthetic-source))
  (check-equal? (manifest-bytes (generate-manifest src)) (manifest-bytes (generate-manifest src))))

(test-case "a small pool reports a shortfall rather than fabricating candidates"
  (define manifest (generate-manifest (synthetic-source)))
  (define population (hash-ref manifest "population"))
  (check-equal? (hash-ref population "feasibility") "shortfall")
  (check-true (string? (hash-ref population "obstruction")))
  ;; every produced candidate is real and valid; none are invented to fill a quota
  (for ([candidate (in-list (hash-ref manifest "candidates"))])
    (check-true (hash-ref (hash-ref candidate "validation") "applies-exactly-once"))
    (check-equal? (hash-ref candidate "patch-sha256") (sha256-text (hash-ref candidate "patch")))))

(test-case "an outcome cannot influence the candidate set: no outcome inputs declared"
  (define manifest (generate-manifest (synthetic-source)))
  (define selection (hash-ref manifest "selection"))
  (check-eq? (hash-ref selection "outcome-inputs") 'null)
  (check-true (hash-ref selection "no-outcome-driven-selection")))

(test-case "the manifest is canonical JSON whose freeze hash round-trips"
  (define src (synthetic-source))
  (define manifest (generate-manifest src))
  (define text (bytes->string/utf-8 (manifest-bytes manifest)))
  (define parsed (string-keyed (read-json (open-input-string (string-trim text)))))
  (check-equal? (hash-ref (hash-ref parsed "freeze") "sha256") (freeze-sha256 parsed))
  ;; a single changed byte changes the freeze hash
  (check-not-equal? (freeze-sha256 (hash-set parsed "schema" "tampered")) (freeze-sha256 parsed)))

(test-case "strata follow the frozen cone classification"
  (define manifest (generate-manifest (synthetic-source)))
  (for ([candidate (in-list (hash-ref manifest "candidates"))])
    (define stratum (hash-ref candidate "stratum"))
    (define hunks (hash-ref candidate "hunks"))
    (define cones (remove-duplicates (hash-ref candidate "cone-keys")))
    (cond
      [(equal? stratum "S1")
       (check-equal? (length hunks) 1)
       (check-equal? (length cones) 1)]
      [(equal? stratum "S2")
       (check-true (> (length hunks) 1))
       (check-equal? (length cones) 1)]
      [else
       (check-equal? stratum "S3")
       (check-true (> (length cones) 1))])))

;; ---- frozen artifact ---------------------------------------------------------------

(test-case "the generated artifact exists and carries the pinned schema"
  (check-true artifact-present?)
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (check-equal? (hash-ref manifest "schema") schema)
    (check-equal? (hash-ref (hash-ref manifest "base") "revision") base-revision)
    (for ([key (in-list '("protocol" "operators"
                                     "classes"
                                     "strata"
                                     "mixed-hunk-rule"
                                     "selection"
                                     "population"
                                     "validation"
                                     "freeze-stages"
                                     "candidates"
                                     "exclusions"
                                     "freeze"))])
      (check-true (hash-has-key? manifest key) key))))

(test-case "the frozen artifact meets the pre-registered population minimums"
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (define candidates (hash-ref manifest "candidates"))
    (define strata (hash-ref (hash-ref manifest "strata") "candidates"))
    (define population (hash-ref manifest "population"))
    (check-equal? (hash-ref population "feasibility") "met")
    (check-true (>= (length candidates) (cdr (assoc 'total minima))))
    (check-true (>= (length candidates) (cdr (assoc 'total targets))))
    (for ([stratum (in-list '("S1" "S2" "S3"))])
      (check-true (>= (hash-ref strata stratum 0) (cdr (assoc 'stratum minima))) stratum)
      (check-true (>= (hash-ref strata stratum 0) (cdr (assoc 'stratum targets))) stratum))
    ;; every synthetic class has at least the protocol minimum 12 and the 2x target 24
    ;; (pure-class candidates: a mixed candidate is counted only in the mixed bucket)
    (define class-counts
      (for/fold ([acc (hash)]) ([candidate (in-list candidates)])
        (hash-update acc (hash-ref candidate "class") add1 0)))
    (for ([class (in-list classes)])
      (check-true (>= (hash-ref class-counts class 0) (cdr (assoc 'class minima))) class)
      (check-true (>= (hash-ref class-counts class 0) (cdr (assoc 'class targets))) class))
    ;; the mixed bucket exists and is separately labelled
    (check-true (> (length (filter (lambda (c) (equal? (hash-ref c "class") mixed-class)) candidates))
                   0))
    ;; exact freeze counts (a change here must be a deliberate, disclosed re-freeze)
    (check-equal? (length candidates) 120)
    (check-equal? (hash-ref strata "S1") 40)
    (check-equal? (hash-ref strata "S2") 40)
    (check-equal? (hash-ref strata "S3") 40)
    (for ([class (in-list classes)])
      (check-equal? (hash-ref class-counts class) 26 class))
    (check-equal? (length (filter (lambda (c) (equal? (hash-ref c "class") mixed-class)) candidates))
                  16)
    (check-equal? (length (for*/list ([c (in-list candidates)]
                                      [h (in-list (hash-ref c "hunks"))])
                            h))
                  200)))

(test-case "no candidate touches a forbidden path and all orders/ids are unique"
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (define candidates (hash-ref manifest "candidates"))
    (check-equal? (map (lambda (c) (hash-ref c "order")) candidates) (range (length candidates)))
    (check-equal? (length (remove-duplicates (map (lambda (c) (hash-ref c "id")) candidates)))
                  (length candidates))
    (check-equal? (length (remove-duplicates (map (lambda (c) (hash-ref c "patch-sha256"))
                                                  candidates)))
                  (length candidates))
    (for ([candidate (in-list candidates)])
      (for ([module (in-list (hash-ref candidate "modules"))])
        (check-false (forbidden-path? module) module)
        (check-true (and (for/or ([prefix (in-list universe-prefixes)])
                           (string-prefix? module prefix))
                         #t)
                    module))
      (check-equal? (hash-ref candidate "patch-sha256") (sha256-text (hash-ref candidate "patch"))))))

(test-case "the committed freeze hash matches its own canonical content"
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (check-equal? (hash-ref (hash-ref manifest "freeze") "sha256") (freeze-sha256 manifest))))

(test-case "regeneration is byte-for-byte identical to the committed artifact"
  (cond
    [(not artifact-present?) (skip! "artifact not generated")]
    [(not base-available?) (skip! "byte-for-byte regeneration")]
    [else
     (define src (git-source (path->string (current-directory)) #:revision base-revision))
     (define regenerated (manifest-bytes (generate-manifest src)))
     (check-equal? regenerated (file->bytes artifact))]))

(test-case "every frozen patch applies exactly once and reverses to its base blob"
  (cond
    [(not artifact-present?) (skip! "artifact not generated")]
    [(not base-available?) (skip! "patch application against pinned blobs")]
    [else
     (define src (git-source (path->string (current-directory)) #:revision base-revision))
     (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
     (define texts (source-text src))
     (for ([candidate (in-list (hash-ref manifest "candidates"))])
       (define patch (hash-ref candidate "patch"))
       (define paths (hash-ref candidate "modules"))
       (define base-texts
         (for/hash ([path (in-list paths)])
           (values path (hash-ref texts path))))
       ;; the mutated module re-reads, and differs only where declared
       (define mutated (apply-candidate-patch patch base-texts))
       (for ([path (in-list paths)])
         (check-eq? (read-datums (hash-ref base-texts path))
                    (read-datums (hash-ref mutated path))
                    (hash-ref candidate "id")))
       ;; exactly once: a second application on the mutated text must fail
       (check-exn exn:fail?
                  (lambda () (apply-candidate-patch patch mutated))
                  (hash-ref candidate "id"))
       ;; reversible: the reverse patch restores the base bytes
       (define restored (restore-candidate-patch patch mutated))
       (for ([path (in-list paths)])
         (check-equal? (hash-ref restored path)
                       (hash-ref base-texts path)
                       (hash-ref candidate "id"))))]))

(test-case "the frozen artifact pins the generator's operator usage"
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (define uses (hash-ref (hash-ref manifest "population") "operator-uses"))
    ;; every operator of the pre-registered table is accounted for; a carrier that
    ;; contributes no hunk is recorded as 0 rather than omitted
    (for ([op (in-list operator-table)])
      (check-true (hash-has-key? uses (hash-ref op "id")) (hash-ref op "id")))
    (check-equal? (for/fold ([n 0]) ([(id count) (in-hash uses)])
                    (+ n count))
                  200)))

(test-case "the two-stage freeze is declared and stage 2 has not been executed"
  (when artifact-present?
    (define manifest (string-keyed (read-json (open-input-string (file->string artifact)))))
    (define stages (hash-ref manifest "freeze-stages"))
    (check-equal? (map (lambda (s) (hash-ref s "stage")) stages) '("candidates" "qualified"))
    (check-equal? (hash-ref (second stages) "status") "not-executed")
    (check-true (string? (hash-ref (second stages) "covers")))))
