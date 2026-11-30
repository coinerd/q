#lang racket/base

;; w3-mutants.rkt — CL5 W3.3: deterministic synthetic mutant CANDIDATE generator.
;;
;; Pre-registered by docs/reports/CL5-W3-MUTANT-REVISION-DESIGN.md. This module
;; produces the stage-1 freeze: the candidate manifest, generated BEFORE any
;; evaluation exists. It is a pure function of pinned git blobs (base revision,
;; coverage manifest) plus the operator table below, so it cannot select on an
;; outcome: there is no outcome to read.
;;
;; It executes nothing: no test, no comprehensive run, no selector, no CI. It
;; only reads blobs and writes one JSON artifact.
;;
;; Two freezes (protocol):
;;   stage 1 (this module)  candidate manifest, frozen before ANY evaluation
;;   stage 2 (not here)     qualified population, frozen before selector trials
;;
;; The artifact is named after the pinned base revision
;; (docs/reports/CL5-W3-MUTANTS-CANDIDATES-<short-base>.json), the same
;; convention as CL5-W3-CORPUS-<revision>.json, so regeneration has a stable
;; name. The freeze hash inside the manifest is the self-excluding digest of the
;; canonical JSON (util/json/canonical-json.rkt: sorted keys, restricted model).
;;
;; Strata reuse the frozen W3 cone definition (scripts/cl5/w3-corpus.rkt
;; `cone-key`, owner-detector arm) so mutant strata and historical-corpus strata
;; come from ONE classification authority rather than a second invention.

(require json
         racket/bytes
         racket/cmdline
         racket/file
         racket/list
         racket/match
         racket/path
         racket/port
         racket/string
         racket/system
         racket/vector
         "../../util/json/canonical-json.rkt"
         "../../util/sha256.rkt"
         "w3-corpus.rkt")

(provide (struct-out site)
         scan-all
         coverage-owner-map
         compose-candidates
         explain-candidates
         schema
         base-revision
         base-short
         design-doc
         artifact-directory
         default-artifact-path
         artifact-prefix
         universe-prefixes
         forbidden-path?
         vocabulary-tokens
         vocabulary-substitutions
         operator-table
         classes
         mixed-class
         pure-quotas
         mixed-quotas
         minima
         targets
         site-cap
         module-cap
         context-lines
         (struct-out source)
         git-source
         hash-source
         scan-source
         compose-candidates
         generate-manifest
         finalize-manifest
         freeze-sha256
         string-keyed
         manifest-bytes
         default-artifact-path
         parse-patch
         apply-candidate-patch
         restore-candidate-patch
         read-datums)

;; ---- pinned facts -----------------------------------------------------------------

(define schema "cl5-w3-mutants-candidates/1")

;; F2-proven complete green baseline: run 45382044120 (18/18 jobs, union 1394
;; files, all checks green). The mutant corpus must be constructed on a base
;; whose comprehensive surface is KNOWN green, otherwise "comprehensive fails on
;; the mutant" cannot be attributed to the mutation.
(define base-revision "12c21a1c86ea7b90f4369cfbc2d2525893087de0")
(define base-short "12c21a1c")
(define design-doc "docs/reports/CL5-W3-MUTANT-REVISION-DESIGN.md")
(define frozen-protocol "docs/reports/CL5-W3-DESIGN.md")
(define coverage-manifest-path "tests/.coverage-manifest.json")
(define baseline-run "45382044120")
(define baseline-record "docs/reports/CL5-W3-BASELINE-12c21a1c.json")

(define artifact-directory "docs/reports")
(define artifact-prefix "CL5-W3-MUTANTS-CANDIDATES")

;; Production universe: source trees only. `scripts/cl5/` is deliberately absent —
;; the measurement machinery is never a mutation target, so a mutant can never
;; rewrite the experiment that grades it.
(define universe-prefixes
  '("agent/" "llm/"
             "runtime/"
             "tools/"
             "util/"
             "interfaces/"
             "extensions/"
             "cli/"
             "sandbox/"
             "wiring/"
             "ui-core/"
             "tui/"
             "skills/"
             "scripts/testing/"))

(define (forbidden-path? path)
  (or (regexp-match? #rx"^tests/" path)
      (regexp-match? #rx"^\\.github/" path)
      (regexp-match? #rx"^ci/" path)
      (regexp-match? #rx"^docs/" path)
      (regexp-match? #rx"^artifacts/" path)
      (regexp-match? #rx"^benchmarks/" path)
      (regexp-match? #rx"^sidecars/" path)
      (regexp-match? #rx"\\.(yml|yaml|json|rktd|toml|lock)$" path)
      ;; coverage/admission manifests are data carriers, not source: their
      ;; basenames are pinned regardless of location
      (regexp-match? #rx"(coverage-manifest|quick-admission)" path)
      (regexp-match? #rx"^scripts/cl5/" path)
      (regexp-match? #rx"^scripts/metrics" path)
      (regexp-match? #rx"^scripts/run-tests\\.rkt$" path)))

;; ---- operators (pre-registered table) ---------------------------------------------

(define classes
  '("guard-inversion" "boundary-shift" "error-path-removal" "vocabulary-keyword-change"))
(define mixed-class "mixed")

;; Closed decision/selection vocabulary of the CL5 contract layer. A vocabulary
;; mutant substitutes one member for another member of the SAME closed list, so
;; the mutant stays lexically well formed (same symbol/string category) while
;; carrying the wrong contract word — the D5 failure mode.
(define vocabulary-tokens
  '("run-required" "run-comprehensive"
                   "run-all"
                   "covered"
                   "escalate"
                   "unresolved"
                   "required"
                   "selected"
                   "comprehensive"
                   "unavailable"
                   "detected"))

(define vocabulary-substitutions
  '(("run-required" . "run-comprehensive") ("run-comprehensive" . "run-required")
                                           ("run-all" . "run-required")
                                           ("covered" . "escalate")
                                           ("escalate" . "covered")
                                           ("unresolved" . "covered")
                                           ("required" . "selected")
                                           ("selected" . "required")
                                           ("comprehensive" . "required")
                                           ("unavailable" . "detected")
                                           ("detected" . "unavailable")))

;; Quotas: 2x the protocol minima (60 total, 20/stratum, 12/class).
(define pure-quotas '(("S1" . 10) ("S2" . 8) ("S3" . 8)))
(define mixed-quotas '(("S2" . 8) ("S3" . 8)))
(define minima
  '((total . 60) (stratum . 20)
                 (class .
                   12)))
(define targets
  '((total . 120) (stratum . 40)
                  (class .
                    24)))

(define site-cap 3) ; sites taken per (module, operator)
(define module-cap 5) ; candidates a single module may host
(define context-lines 3) ; unified-diff context
(define merge-gap 7) ; changed lines closer than this share one hunk block

(define operator-table
  (list
   (hash
    "id"
    "guard-and-or"
    "class"
    "guard-inversion"
    "rewrite"
    "and <-> or on a recognized code carrier (boolean connective token; usually, but not provably, a guard test)"
    "rationale"
    (string-append "A conjunction becomes a disjunction (or the reverse): "
                   "the condition it feeds is loosened or tightened without touching the paren "
                   "structure, so the mutant still reads and compiles.")
    "paren-neutral"
    #t)
   (hash
    "id"
    "guard-literal"
    "class"
    "guard-inversion"
    "rewrite"
    "#t <-> #f on a recognized code carrier (boolean literal/type position; usually, but not provably, a guard test)"
    "rationale"
    (string-append "A boolean literal is inverted: where the literal is a guard or a "
                   "default the decision it feeds flips, elsewhere the value is simply the "
                   "wrong constant.")
    "paren-neutral"
    #t)
   (hash "id"
         "boundary-comparison"
         "class"
         "boundary-shift"
         "rewrite"
         "(< <= > >=) shift by one strictness step"
         "rationale"
         (string-append "A comparison moves across its own boundary (<-> <=, > <-> >=), which "
                        "changes behaviour exactly at the boundary value.")
         "paren-neutral"
         #t)
   (hash "id"
         "error-raise-to-return"
         "class"
         "error-path-removal"
         "rewrite"
         "(error ...) / (raise ...) -> (values ...)"
         "rationale"
         (string-append "The raise site returns instead of failing: the error path is removed "
                        "while every argument and the paren structure are preserved.")
         "paren-neutral"
         #t)
   (hash "id"
         "vocabulary-quoted"
         "class"
         "vocabulary-keyword-change"
         "rewrite"
         "one quoted contract keyword replaced by another member of the closed vocabulary"
         "rationale"
         (string-append "Contract/selection vocabulary carried as a quoted symbol is changed to "
                        "a wrong but well-formed member of the same closed vocabulary.")
         "paren-neutral"
         #t)
   (hash
    "id"
    "vocabulary-string"
    "class"
    "vocabulary-keyword-change"
    "rewrite"
    "one string-literal contract keyword replaced by another member of the closed vocabulary"
    "rationale"
    "The same vocabulary change on a string carrier (escalation code, verdict label, schema keyword)."
    "paren-neutral"
    #t)))

;; ---- text utilities ---------------------------------------------------------------

(define (sha256-text text)
  (sha256-hex (string->bytes/utf-8 text)))

(define (split-text-lines text)
  (define length* (string-length text))
  (define final-newline?
    (and (positive? length*) (char=? (string-ref text (sub1 length*)) #\newline)))
  (define raw (string-split text "\n" #:trim? #f))
  (define lines
    (if (and final-newline? (pair? raw) (string=? (last raw) ""))
        (drop-right raw 1)
        raw))
  (values lines final-newline?))

(define (join-lines lines final-newline?)
  (define body (string-join lines "\n"))
  (if final-newline?
      (string-append body "\n")
      body))

(define (strip-language-line text)
  ;; `read` cannot handle `#lang` outside a module context; the directive carries
  ;; no structural information, so it is dropped before the structural read.
  (define lines (string-split text "\n" #:trim? #f))
  (cond
    [(and (pair? lines) (regexp-match? #px"^#lang " (car lines))) (string-join (cdr lines) "\n")]
    [else text]))

(define (read-datums text)
  ;; Structural validation: every datum reads and the reader reaches EOF.
  ;; Raises on a reader error, which is exactly what a malformed patch produces.
  (define in (open-input-string (strip-language-line text)))
  (let loop ([count 0])
    (define datum (read in))
    (if (eof-object? datum)
        count
        (loop (add1 count)))))

(define (group-by-string key items)
  ;; `items` must be sorted by `key`; returns ((key . items) ...) in order with
  ;; each group's items in their original order.
  (let loop ([items items]
             [current-key #f]
             [current '()]
             [acc '()])
    (cond
      [(null? items)
       (reverse (if current-key
                    (cons (cons current-key (reverse current)) acc)
                    acc))]
      [else
       (define k (key (car items)))
       (cond
         [(and current-key (equal? k current-key))
          (loop (cdr items) current-key (cons (car items) current) acc)]
         [else
          (loop (cdr items)
                k
                (list (car items))
                (if current-key
                    (cons (cons current-key (reverse current)) acc)
                    acc))])])))

(define (alist->table pairs)
  (for/fold ([acc (hash)]) ([pair (in-list pairs)])
    (hash-set acc (car pair) (cdr pair))))

(define (unique-sorted strings)
  (sort (remove-duplicates strings) string<?))

;; ---- lexer: which characters are code, string content, comment ---------------------
;;
;; kinds: 0 code, 1 string/bar content, 2 comment, 3 string delimiter.
;; A site is only ever taken on characters whose kind matches the operator's
;; carrier, so a mutation can never land inside a comment (which would be an
;; equivalent mutant) or inside a string that the operator does not target.
;; `#;` datum comments are treated as line comments (conservative: fewer sites,
;; never a wrong one). Files containing a here-string are excluded upstream.

(define (text-kind-vector text)
  (define length* (string-length text))
  (define kinds (make-vector length* 0))
  (define mode 'code)
  (define depth 0)
  (define escaped? #f)
  (let loop ([i 0])
    (when (< i length*)
      (define ch (string-ref text i))
      (define next (and (< (add1 i) length*) (string-ref text (add1 i))))
      (cond
        [(eq? mode 'code)
         (cond
           [(char=? ch #\;)
            (vector-set! kinds i 2)
            (set! mode 'comment)
            (loop (add1 i))]
           [(and (char=? ch #\#) next (char=? next #\|))
            (vector-set! kinds i 2)
            (vector-set! kinds (add1 i) 2)
            (set! depth 1)
            (set! mode 'block)
            (loop (+ i 2))]
           [(and (char=? ch #\#) next (char=? next #\;))
            (vector-set! kinds i 2)
            (vector-set! kinds (add1 i) 2)
            (set! mode 'comment)
            (loop (+ i 2))]
           [(and (char=? ch #\#) next (char=? next #\\))
            ;; character literal: the escaped character is code even if it is a
            ;; delimiter (#\; must not start a comment, #\( must not unbalance).
            (vector-set! kinds i 0)
            (vector-set! kinds (add1 i) 0)
            (loop (+ i 2))]
           [(char=? ch #\|)
            (vector-set! kinds i 1)
            (set! mode 'bar)
            (set! escaped? #f)
            (loop (add1 i))]
           [(char=? ch #\")
            (vector-set! kinds i 3)
            (set! mode 'string)
            (set! escaped? #f)
            (loop (add1 i))]
           [else
            (vector-set! kinds i 0)
            (loop (add1 i))])]
        [(eq? mode 'comment)
         (vector-set! kinds i 2)
         (when (char=? ch #\newline)
           (set! mode 'code))
         (loop (add1 i))]
        [(eq? mode 'string)
         (cond
           [escaped?
            (vector-set! kinds i 1)
            (set! escaped? #f)
            (loop (add1 i))]
           [(char=? ch #\\)
            (vector-set! kinds i 1)
            (set! escaped? #t)
            (loop (add1 i))]
           [(char=? ch #\")
            (vector-set! kinds i 3)
            (set! mode 'code)
            (loop (add1 i))]
           [(char=? ch #\newline)
            (vector-set! kinds i 2)
            (set! mode 'code)
            (loop (add1 i))]
           [else
            (vector-set! kinds i 1)
            (loop (add1 i))])]
        [(eq? mode 'bar)
         (cond
           [escaped?
            (vector-set! kinds i 1)
            (set! escaped? #f)
            (loop (add1 i))]
           [(char=? ch #\\)
            (vector-set! kinds i 1)
            (set! escaped? #t)
            (loop (add1 i))]
           [(char=? ch #\|)
            (vector-set! kinds i 1)
            (set! mode 'code)
            (loop (add1 i))]
           [else
            (vector-set! kinds i 1)
            (loop (add1 i))])]
        [else ;; block comment
         (cond
           [(and (char=? ch #\#) next (char=? next #\|))
            (vector-set! kinds i 2)
            (vector-set! kinds (add1 i) 2)
            (set! depth (add1 depth))
            (loop (+ i 2))]
           [(and (char=? ch #\|) next (char=? next #\#))
            (vector-set! kinds i 2)
            (vector-set! kinds (add1 i) 2)
            (set! depth (sub1 depth))
            (when (zero? depth)
              (set! mode 'code))
            (loop (+ i 2))]
           [else
            (vector-set! kinds i 2)
            (loop (add1 i))])])))
  kinds)

(define (line-masks text)
  (define kinds (text-kind-vector text))
  (define-values (lines _final?) (split-text-lines text))
  (let loop ([lines lines]
             [offset 0]
             [acc '()])
    (cond
      [(null? lines) (reverse acc)]
      [else
       (define line (car lines))
       (loop (cdr lines)
             (+ offset (string-length line) 1)
             (cons (vector-copy kinds offset (+ offset (string-length line))) acc))])))

(define (code-span? mask start end)
  (and (>= start 0)
       (<= end (vector-length mask))
       (<= start end)
       (for/and ([i (in-range start end)])
         (zero? (vector-ref mask i)))))

(define (string-span? mask start end)
  (and (>= start 0)
       (<= end (vector-length mask))
       (<= start end)
       (for/and ([i (in-range start end)])
         (= 1 (vector-ref mask i)))))

(define (delimiter-at? mask i)
  (and (>= i 0) (< i (vector-length mask)) (= 3 (vector-ref mask i))))

;; ---- operator scans ---------------------------------------------------------------
;;
;; Every scan returns (list start end replacement) triples. Replacements are
;; paren-neutral by construction (the paren count of the replaced text equals the
;; paren count of the replacement), which the manifest records and `read`
;; validation re-checks.

(define and-or-rx #px"(^|[\\s(])(and|or)(?=[\\s)])")
(define literal-rx #px"(^|[\\s(])(#[tf])(?=[\\s)])")
(define comparison-rx #px"(^|[\\s(])(<=|<|>=|>)(?=[\\s)])")
(define raise-rx #px"(^|[\\s(])(\\((?:error|raise))(?=[\\s)])")
(define quoted-vocabulary-rx
  (pregexp (format "(^|[\\s('])(~a)(?![\\w-])" (string-join vocabulary-tokens "|"))))
(define string-literal-rx #px"\"([^\"\\\\]*)\"")

(define binding-header-rx
  #px"\\((define|define/contract|define-values|lambda|case-lambda)\\s+\\(?\\s*$")

(define (match-groups rx line)
  ;; list of (full-span group-spans ...) per match, offsets in `line`.
  (define length* (string-length line))
  (let loop ([pos 0]
             [acc '()])
    (cond
      [(>= pos length*) (reverse acc)]
      [else
       (define m (regexp-match-positions rx line pos))
       (cond
         [(not m) (reverse acc)]
         [else
          (define full (car m))
          (define next
            (if (= (car full) (cdr full))
                (add1 (cdr full))
                (max (cdr full) (add1 (car full)))))
          (loop (min next length*) (cons m acc))])])))

(define (scan-and-or line mask)
  (for/list ([m (in-list (match-groups and-or-rx line))]
             #:when (let ([g (last m)]) (code-span? mask (car g) (cdr g))))
    (define g (last m))
    (define token (substring line (car g) (cdr g)))
    (list (car g) (cdr g) (if (string=? token "and") "or" "and"))))

(define (scan-literal line mask)
  (for/list ([m (in-list (match-groups literal-rx line))]
             #:when (let ([g (last m)]) (code-span? mask (car g) (cdr g))))
    (define g (last m))
    (define token (substring line (car g) (cdr g)))
    (list (car g) (cdr g) (if (string=? token "#t") "#f" "#t"))))

(define (scan-comparison line mask)
  (for/list ([m (in-list (match-groups comparison-rx line))]
             #:when (let ([g (last m)]) (code-span? mask (car g) (cdr g))))
    (define g (last m))
    (define token (substring line (car g) (cdr g)))
    (define replacement
      (cond
        [(string=? token "<=") "<"]
        [(string=? token "<") "<="]
        [(string=? token ">=") ">"]
        [else ">="]))
    (list (car g) (cdr g) replacement)))

(define (scan-raise line mask)
  (for/list ([m (in-list (match-groups raise-rx line))]
             #:when (let ([g (last m)])
                      (and (code-span? mask (car g) (cdr g))
                           (not (regexp-match? binding-header-rx (substring line 0 (car g)))))))
    (define g (last m))
    (list (car g) (cdr g) "(values")))

(define (scan-vocabulary-quoted line mask)
  (for/list ([m (in-list (match-groups quoted-vocabulary-rx line))]
             #:when (let ([g (last m)])
                      (and (code-span? mask (car g) (cdr g))
                           (positive? (car g))
                           (char=? (string-ref line (sub1 (car g))) #\')
                           (code-span? mask (sub1 (car g)) (car g)))))
    (define g (last m))
    (define token (substring line (car g) (cdr g)))
    (list (car g) (cdr g) (cdr (assoc token vocabulary-substitutions)))))

(define (scan-vocabulary-string line mask)
  (for/list ([m (in-list (match-groups string-literal-rx line))]
             #:when (let ([full (car m)]
                          [content (last m)])
                      (and (delimiter-at? mask (car full))
                           (delimiter-at? mask (sub1 (cdr full)))
                           (string-span? mask (car content) (cdr content))
                           (member (substring line (car content) (cdr content)) vocabulary-tokens))))
    (define content (last m))
    (define token (substring line (car content) (cdr content)))
    (list (car content) (cdr content) (cdr (assoc token vocabulary-substitutions)))))

;; Fixed order = dedupe precedence for two operators hitting the same span.
(define operators
  (list (list "guard-and-or" "guard-inversion" scan-and-or)
        (list "guard-literal" "guard-inversion" scan-literal)
        (list "boundary-comparison" "boundary-shift" scan-comparison)
        (list "error-raise-to-return" "error-path-removal" scan-raise)
        (list "vocabulary-quoted" "vocabulary-keyword-change" scan-vocabulary-quoted)
        (list "vocabulary-string" "vocabulary-keyword-change" scan-vocabulary-string)))

;; ---- sites ------------------------------------------------------------------------

(struct site (path line column op class old new old-line new-line) #:transparent)

(define (site<? a b)
  (or (string<? (site-path a) (site-path b))
      (and (string=? (site-path a) (site-path b))
           (or (< (site-line a) (site-line b))
               (and (= (site-line a) (site-line b))
                    (or (< (site-column a) (site-column b))
                        (and (= (site-column a) (site-column b))
                             (string<? (site-op a) (site-op b)))))))))

(define (overlaps? used start end)
  (for/or ([span (in-list used)])
    (and (< start (cdr span)) (< (car span) end))))

(define (scan-source path text)
  ;; -> (values sites rejected-hash)
  (define-values (lines final?) (split-text-lines text))
  (define masks (line-masks text))
  (define rejected (make-hash))
  (define (reject! reason)
    (hash-update! rejected reason add1 0))
  (define sites '())
  ;; One cap budget per (module, operator): the hash lives OUTSIDE the line loop so
  ;; `site-cap` bounds the operator's sites for the whole module, not per line.
  (define per-operator (make-hash))
  (for ([line (in-list lines)]
        [mask (in-list masks)]
        [index (in-naturals 1)])
    (define used '()) ; spans already rewritten on this line
    (for ([op (in-list operators)])
      (define op-id (car op))
      (define class (cadr op))
      (define scan (caddr op))
      (for ([triple (in-list (scan line mask))])
        (match-define (list start end replacement) triple)
        (cond
          [(overlaps? used start end) (reject! "overlapping-site")]
          [(>= (hash-ref per-operator op-id 0) site-cap) (reject! "site-cap")]
          [else
           (set! used (cons (cons start end) used))
           (hash-update! per-operator op-id add1 0)
           (set!
            sites
            (cons (site path
                        index
                        start
                        op-id
                        class
                        (substring line start end)
                        replacement
                        line
                        (string-append (substring line 0 start) replacement (substring line end)))
                  sites))]))))
  (values (sort sites site<?) rejected))

;; ---- strata (single classification authority) -------------------------------------

(define (coverage-owner-map coverage-text)
  ;; module -> (listof test paths), from the pinned coverage manifest blob.
  ;; Delegated to the frozen W3 cone definition: a module with a declared owner
  ;; detector belongs to that owner's cone, otherwise it is its own cone.
  (define manifest
    (with-handlers ([exn:fail? (lambda (e) (error 'coverage-manifest "~a" (exn-message e)))])
      (read-json (open-input-string coverage-text))))
  (define entries (hash-ref manifest 'entries '()))
  (for/fold ([acc (hash)]) ([entry (in-list entries)])
    (define test (hash-ref entry 'test ""))
    (for/fold ([acc* acc]) ([module (in-list (hash-ref entry 'covers '()))])
      (hash-update acc* module (lambda (tests) (cons test tests)) '()))))

(define (cone-of owner-map module)
  (cone-key module owner-map))

(define (classify-stratum hunks owner-map)
  (define cones
    (unique-sorted (for/list ([h (in-list hunks)])
                     (cone-of owner-map (site-path h)))))
  (cond
    [(> (length cones) 1) "S3"]
    [(= (length hunks) 1) "S1"]
    [else "S2"]))

;; ---- candidate composition -------------------------------------------------------

(define (class-sites sites class)
  (sort (filter (lambda (s) (string=? (site-class s) class)) sites) site<?))

(define (module-paths sites)
  (unique-sorted (for/list ([s (in-list sites)])
                   (site-path s))))

(define (sites-at sites path)
  (for/list ([s (in-list sites)]
             #:when (string=? (site-path s) path))
    s))

(define (take-up items n)
  (if (> (length items) n)
      (take items n)
      items))

(define operator-order
  (for/list ([op (in-list operators)])
    (car op)))

(define (order-sites-by-operator sites)
  ;; Prefer operator diversity inside a module: a class that has two carriers
  ;; (guard-and-or / guard-literal, vocabulary-quoted / vocabulary-string) then
  ;; contributes both instead of only the carrier that happens to come first.
  (sort sites
        (lambda (a b)
          (define ia (or (index-of operator-order (site-op a)) 0))
          (define ib (or (index-of operator-order (site-op b)) 0))
          (or (< ia ib) (and (= ia ib) (site<? a b))))))

(define (disjoint-pairs items)
  (let loop ([items items]
             [acc '()])
    (cond
      [(or (null? items) (null? (cdr items))) (reverse acc)]
      [else (loop (cddr items) (cons (list (car items) (cadr items)) acc))])))

(define (consecutive-pairs items)
  (let loop ([items items]
             [acc '()])
    (cond
      [(or (null? items) (null? (cdr items))) (reverse acc)]
      [else (loop (cdr items) (cons (list (car items) (cadr items)) acc))])))

(define (owner-groups sites owner-map)
  ;; (list (cons cone-key (listof path))) in cone-key order.
  (define by-cone
    (for/fold ([acc (hash)]) ([path (in-list (module-paths sites))])
      (hash-update acc (cone-of owner-map path) (lambda (paths) (cons path paths)) '())))
  (for/list ([key (in-list (sort (hash-keys by-cone) string<?))])
    (cons key (sort (hash-ref by-cone key) string<?))))

(define (s1-stream sites)
  (for*/list ([path (in-list (module-paths sites))]
              [site (in-list (take-up (order-sites-by-operator (sites-at sites path)) 2))])
    (list site)))

(define (s2-stream sites owner-map)
  (append (for*/list ([path (in-list (module-paths sites))]
                      [pair (in-list (disjoint-pairs
                                      (take-up (order-sites-by-operator (sites-at sites path)) 4)))])
            pair)
          (for*/list ([group (in-list (owner-groups sites owner-map))]
                      #:when (>= (length (cdr group)) 2)
                      [pair (in-list (disjoint-pairs (take-up (cdr group) 4)))])
            (list (car (sites-at sites (car pair))) (car (sites-at sites (cadr pair)))))))

(define (next-different-cone paths path owner-map index)
  (let loop ([i (add1 index)])
    (cond
      [(>= i (length paths)) #f]
      [(string=? (cone-of owner-map (list-ref paths i)) (cone-of owner-map path)) (loop (add1 i))]
      [else (list-ref paths i)])))

(define (s3-stream sites owner-map)
  (define paths (module-paths sites))
  (for/list ([path (in-list paths)]
             [index (in-naturals)]
             #:when (next-different-cone paths path owner-map index))
    (list (car (sites-at sites path))
          (car (sites-at sites (next-different-cone paths path owner-map index))))))

(define mixed-pairs
  '(("guard-inversion" "boundary-shift") ("boundary-shift" "error-path-removal")
                                         ("error-path-removal" "vocabulary-keyword-change")
                                         ("guard-inversion" "error-path-removal")
                                         ("boundary-shift" "vocabulary-keyword-change")
                                         ("guard-inversion" "vocabulary-keyword-change")))

(define (first-different-cone paths path owner-map)
  (for/first ([p (in-list paths)]
              #:when (not (string=? (cone-of owner-map p) (cone-of owner-map path))))
    p))

(define (mixed-s2-stream sites owner-map)
  (for*/list ([pair (in-list mixed-pairs)]
              [path (in-list (module-paths sites))]
              #:when (let ([a (sites-at (class-sites sites (car pair)) path)]
                           [b (sites-at (class-sites sites (cadr pair)) path)])
                       (and (pair? a) (pair? b))))
    (list (car (sites-at (class-sites sites (car pair)) path))
          (car (sites-at (class-sites sites (cadr pair)) path)))))

(define (different-cone-modules paths path owner-map)
  (for/list ([p (in-list paths)]
             #:when (not (string=? (cone-of owner-map p) (cone-of owner-map path))))
    p))

(define (mixed-s3-stream sites owner-map)
  ;; One mixed candidate per module per partner rank. The class pair rotates with
  ;; the module index (so a site-rich module cannot dominate the cell) and two
  ;; partner ranks are offered, so a saturated partner module cannot exhaust it.
  (define all-paths (module-paths sites))
  (define (pair-for index)
    (list-ref mixed-pairs (modulo index (length mixed-pairs))))
  (define (partners-for pair path)
    (different-cone-modules (module-paths (class-sites sites (cadr pair))) path owner-map))
  (append (for/list ([path (in-list all-paths)]
                     [index (in-naturals)]
                     #:when (let* ([pair (pair-for index)]
                                   [partners (partners-for pair path)])
                              (and (pair? (sites-at (class-sites sites (car pair)) path))
                                   (pair? partners))))
            (define pair (pair-for index))
            (list (car (sites-at (class-sites sites (car pair)) path))
                  (car (sites-at (class-sites sites (cadr pair)) (car (partners-for pair path))))))
          (for/list ([path (in-list all-paths)]
                     [index (in-naturals)]
                     #:when (let* ([pair (pair-for index)]
                                   [partners (partners-for pair path)])
                              (and (pair? (sites-at (class-sites sites (car pair)) path))
                                   (>= (length partners) 2))))
            (define pair (pair-for index))
            (list (car (sites-at (class-sites sites (car pair)) path))
                  (car (sites-at (class-sites sites (cadr pair)) (cadr (partners-for pair path))))))))

;; ---- patches ----------------------------------------------------------------------
;;
;; A candidate is a list of site hunks. Hunk lines are grouped per file; two
;; changed lines closer than `merge-gap` share one @@ block so that context never
;; overlaps. Hunk records carry the base-side and mutated-side start line, which
;; makes the patch reversible without re-deriving offsets.

(struct hunk (path old-start new-start old-lines new-lines) #:transparent)

(define (build-hunks by-path texts)
  ;; by-path : path -> (listof site) sorted; texts : path -> base text
  (for/list ([path (in-list (sort (hash-keys by-path) string<?))])
    (define sites (sort (hash-ref by-path path) site<?))
    (define-values (lines final?) (split-text-lines (hash-ref texts path)))
    (define line-numbers (unique-sorted-integers (map site-line sites)))
    (define groups (group-line-numbers line-numbers))
    (for/list ([group (in-list groups)])
      (define first-line (car group))
      (define last-line (last group))
      (define start (max 1 (- first-line context-lines)))
      (define end (min (length lines) (+ last-line context-lines)))
      (define old-lines '())
      (define new-lines '())
      (for ([line-no (in-range start (add1 end))])
        (define idx (sub1 line-no))
        (define line (list-ref lines idx))
        (define replacements
          (for/list ([s (in-list sites)]
                     #:when (= (site-line s) line-no))
            s))
        (if (null? replacements)
            (begin
              (set! old-lines (cons line old-lines))
              (set! new-lines (cons line new-lines)))
            (begin
              (set! old-lines (cons line old-lines))
              (set! new-lines (cons (rewrite-line line replacements) new-lines)))))
      (hunk path start start (reverse old-lines) (reverse new-lines)))))

(define (unique-sorted-integers numbers)
  (sort (remove-duplicates numbers) <))

(define (group-line-numbers numbers)
  (cond
    [(null? numbers) '()]
    [else
     (let loop ([rest (cdr numbers)]
                [current (list (car numbers))]
                [acc '()])
       (cond
         [(null? rest) (reverse (cons (reverse current) acc))]
         [(<= (- (car rest) (car current)) merge-gap) (loop (cdr rest) (cons (car rest) current) acc)]
         [else (loop (cdr rest) (list (car rest)) (cons (reverse current) acc))]))]))

(define (rewrite-line line replacements)
  ;; Apply the (non-overlapping) replacements of one line from right to left.
  (define ordered (sort replacements (lambda (a b) (> (site-column a) (site-column b)))))
  (for/fold ([acc line]) ([s (in-list ordered)])
    (define start (site-column s))
    (define end (+ start (string-length (site-old s))))
    (string-append (substring acc 0 start) (site-new s) (substring acc end))))

(define (render-patch hunks)
  (define by-path (group-by-string hunk-path hunks))
  (define body
    (for/list ([group (in-list by-path)])
      (define path (car group))
      (define hs (cdr group))
      (string-join (append (list (format "diff --git a/~a b/~a" path path)
                                 (format "--- a/~a" path)
                                 (format "+++ b/~a" path))
                           (for/list ([h (in-list hs)])
                             (define old-count (length (hunk-old-lines h)))
                             (define new-count (length (hunk-new-lines h)))
                             (string-join (append (list (format "@@ -~a,~a +~a,~a @@"
                                                                (hunk-old-start h)
                                                                old-count
                                                                (hunk-new-start h)
                                                                new-count))
                                                  (patch-body (hunk-old-lines h) (hunk-new-lines h)))
                                          "\n")))
                   "\n")))
  ;; a unified diff is a text file: it always ends with a newline
  (string-append (string-join body "\n") "\n"))

(define (patch-body old-lines new-lines)
  ;; The hunk body is produced by emitting removed/added runs. Context lines are
  ;; those equal in both sequences at the same index; because every change in
  ;; this generator replaces one line with one line, the alignment is positional.
  (define counts (min (length old-lines) (length new-lines)))
  (define body '())
  (for ([index (in-range counts)])
    (define old (list-ref old-lines index))
    (define new (list-ref new-lines index))
    (if (string=? old new)
        (set! body (cons (string-append " " old) body))
        (set! body (cons (string-append "+" new) (cons (string-append "-" old) body)))))
  ;; Tail lines (only reached when counts differ; not produced by this generator,
  ;; but the applier stays total).
  (for ([old (in-list (drop old-lines counts))])
    (set! body (cons (string-append "-" old) body)))
  (for ([new (in-list (drop new-lines counts))])
    (set! body (cons (string-append "+" new) body)))
  (reverse body))

(define (parse-patch patch)
  ;; -> (list (cons path (listof hunk))) ; hunk fields use the base/new starts
  (define lines (string-split patch "\n" #:trim? #f))
  (define files '())
  (define path #f)
  (define hunks '())
  (define old-start #f)
  (define new-start #f)
  (define old-acc '())
  (define new-acc '())
  (define in-hunk? #f)
  (define (flush-hunk!)
    (when in-hunk?
      (set! hunks (cons (hunk path old-start new-start (reverse old-acc) (reverse new-acc)) hunks))
      (set! in-hunk? #f)
      (set! old-acc '())
      (set! new-acc '())))
  (define (flush-file!)
    (flush-hunk!)
    (when path
      (set! files (cons (cons path (reverse hunks)) files)))
    (set! path #f)
    (set! hunks '()))
  (for ([line (in-list lines)])
    (cond
      [(regexp-match? #rx"^diff --git " line) (flush-file!)]
      [(regexp-match #rx"^--- a/(.*)$" line)
       =>
       (lambda (m) (set! path (cadr m)))]
      [(regexp-match #px"^@@ -(\\d+)(?:,\\d+)? \\+(\\d+)(?:,\\d+)? @@" line)
       =>
       (lambda (m)
         (flush-hunk!)
         (set! old-start (string->number (cadr m)))
         (set! new-start (string->number (caddr m)))
         (set! in-hunk? #t))]
      [(regexp-match? #rx"^\\\\ No newline" line) (void)]
      [(and in-hunk? (string-prefix? line " "))
       (set! old-acc (cons (substring line 1) old-acc))
       (set! new-acc (cons (substring line 1) new-acc))]
      [(and in-hunk? (string-prefix? line "-")) (set! old-acc (cons (substring line 1) old-acc))]
      [(and in-hunk? (string-prefix? line "+")) (set! new-acc (cons (substring line 1) new-acc))]
      [else (void)]))
  (flush-file!)
  (reverse files))

(define (apply-hunk-list lines hunks)
  (let loop ([pos 0]
             [out '()]
             [hunks hunks])
    (cond
      [(null? hunks) (append (reverse out) (drop lines pos))]
      [else
       (define h (car hunks))
       (define from (sub1 (hunk-old-start h)))
       (when (< from pos)
         (error 'apply-patch "hunks are out of order or overlap at line ~a" (hunk-old-start h)))
       (define old (hunk-old-lines h))
       (define new (hunk-new-lines h))
       (define segment (take (drop lines from) (length old)))
       (unless (equal? segment old)
         (error 'apply-patch "patch does not apply at line ~a (context mismatch)" (hunk-old-start h)))
       (define unchanged (take (drop lines pos) (- from pos)))
       (loop (+ from (length old))
             (append (reverse new) (append (reverse unchanged) out))
             (cdr hunks))])))

(define (rewrite-texts patch base-texts #:reverse? [reverse? #f])
  (for/fold ([acc (hash)]) ([entry (in-list (parse-patch patch))])
    (define path (car entry))
    (define hunks (cdr entry))
    (define text
      (hash-ref base-texts path (lambda () (error 'apply-patch "no base text for ~a" path))))
    (define-values (lines final?) (split-text-lines text))
    (define oriented
      (if reverse?
          (for/list ([h (in-list hunks)])
            (hunk path (hunk-new-start h) (hunk-old-start h) (hunk-new-lines h) (hunk-old-lines h)))
          hunks))
    (hash-set acc path (join-lines (apply-hunk-list lines oriented) final?))))

(define (apply-candidate-patch patch base-texts)
  (rewrite-texts patch base-texts))

(define (restore-candidate-patch patch mutated-texts)
  (rewrite-texts patch mutated-texts #:reverse? #t))

;; ---- candidate records ------------------------------------------------------------

(struct candidate
        (class classes
          stratum
          hunks
          modules
          cone-keys
          patch
          patch-sha)
  #:transparent)

(define (build-candidate sites owner-map texts)
  ;; -> candidate, or (cons 'rejected reason) when the patch/read validation fails.
  (define sorted (sort sites site<?))
  (define by-path (group-by-string site-path sorted))
  (define paths
    (for/list ([group (in-list by-path)])
      (car group)))
  ;; Unified diffs of a file with no trailing newline need the "\ No newline"
  ;; marker on both sides; rather than emit a diff whose application could differ
  ;; between the in-memory applier and git, a candidate whose hunk context touches
  ;; such a final line is excluded and counted.
  (define no-final-newline?
    (for/or ([path (in-list paths)])
      (define-values (lines final?) (split-text-lines (hash-ref texts path)))
      (and (not final?)
           (for/or ([site (in-list sorted)]
                    #:when (string=? (site-path site) path))
             (or (= (site-line site) (length lines))
                 (>= (+ (site-line site) context-lines) (length lines)))))))
  (cond
    [no-final-newline?
     (cons 'rejected "no-final-newline: hunk context reaches a final line without a newline")]
    [else (build-candidate* sorted by-path paths owner-map texts)]))

(define (build-candidate* sorted by-path paths owner-map texts)
  (define patch
    (with-handlers ([exn:fail? (lambda (e)
                                 (cons 'rejected (string-append "patch-build: " (exn-message e))))])
      (render-patch (append* (build-hunks (for/hash ([group (in-list by-path)])
                                            (values (car group) (cdr group)))
                                          texts)))))
  (cond
    [(pair? patch) patch]
    [else
     (define base-texts
       (for/hash ([path (in-list paths)])
         (values path (hash-ref texts path))))
     (define mutated
       (with-handlers
           ([exn:fail? (lambda (e) (cons 'rejected (string-append "patch-apply: " (exn-message e))))])
         (define result (apply-candidate-patch patch base-texts))
         ;; structural validation: the mutated module re-reads to the same datum
         ;; count as its pinned base blob.
         (for ([path (in-list paths)])
           (define base-count
             (with-handlers ([exn:fail? (lambda (e) (error 'build-candidate "base does not read"))])
               (read-datums (hash-ref base-texts path))))
           (define mutated-count
             (with-handlers ([exn:fail? (lambda (e) (error 'build-candidate "mutant does not read"))])
               (read-datums (hash-ref result path))))
           (unless (= base-count mutated-count)
             (error 'build-candidate "datum count changed for ~a" path)))
         result))
     (if (pair? mutated)
         mutated
         (let* ([class (if (for/and ([s (in-list sorted)])
                             (string=? (site-class s) (site-class (car sorted))))
                           (site-class (car sorted))
                           mixed-class)]
                [class-list (unique-sorted (for/list ([s (in-list sorted)])
                                             (site-class s)))]
                [stratum (classify-stratum sorted owner-map)])
           (candidate class
                      class-list
                      stratum
                      sorted
                      (unique-sorted (for/list ([s (in-list sorted)])
                                       (site-path s)))
                      (unique-sorted (for/list ([s (in-list sorted)])
                                       (cone-of owner-map (site-path s))))
                      patch
                      (sha256-text patch))))]))

;; ---- selection (quota-filling, no outcome consulted) ------------------------------

(define (bucket-preserving key items)
  ;; Group by key, preserving the first-appearance order of keys and the original
  ;; order inside each bucket.
  (define order '())
  (define table (make-hash))
  (for ([item (in-list items)])
    (define k (key item))
    (unless (hash-ref table k #f)
      (set! order (cons k order)))
    (hash-update! table k (lambda (bucket) (append bucket (list item))) '()))
  (for/list ([k (in-list (reverse order))])
    (hash-ref table k)))

(define (round-robin buckets)
  (let loop ([buckets buckets]
             [acc '()])
    (define active (filter pair? buckets))
    (cond
      [(null? active) (reverse acc)]
      [else (loop (map cdr active) (append (reverse (map car active)) acc))])))

(define (spread-stream stream)
  ;; Round-robin over the first module of each candidate, so the first `quota`
  ;; picks touch as many distinct modules as the stream allows. Selection stays a
  ;; pure function of the deterministic stream order.
  (round-robin (bucket-preserving (lambda (sites) (site-path (car (sort sites site<?)))) stream)))

(define (select-cell stream quota usage)
  ;; Greedy, in stream order, subject to the per-module cap. When the capped pass
  ;; cannot fill the cell, the cap is relaxed (recorded) rather than the quota
  ;; abandoned: a shortfall is only reported when the stream itself runs out.
  (define (modules-of sites)
    (unique-sorted (for/list ([s (in-list sites)])
                     (site-path s))))
  (define (capped-pass)
    (let loop ([rest (spread-stream stream)]
               [chosen '()]
               [skipped '()])
      (cond
        [(= (length chosen) quota) (values (reverse chosen) (reverse skipped))]
        [(null? rest) (values (reverse chosen) (reverse skipped))]
        [else
         (define candidate-sites (car rest))
         (define mods (modules-of candidate-sites))
         (if (for/and ([m (in-list mods)])
               (< (hash-ref usage m 0) module-cap))
             (begin
               (for ([m (in-list mods)])
                 (hash-update! usage m add1 0))
               (loop (cdr rest) (cons candidate-sites chosen) skipped))
             (loop (cdr rest) chosen (cons candidate-sites skipped)))])))
  (define-values (chosen skipped) (capped-pass))
  (cond
    [(= (length chosen) quota) (values chosen '())]
    [else
     ;; relax the cap on the previously skipped candidates, in stream order
     (let loop ([rest skipped]
                [chosen* chosen]
                [relaxed '()])
       (cond
         [(= (length chosen*) quota) (values (reverse chosen*) relaxed)]
         [(null? rest) (values (reverse chosen*) relaxed)]
         [else
          (define candidate-sites (car rest))
          (for ([m (in-list (modules-of candidate-sites))])
            (hash-update! usage m add1 0))
          (loop (cdr rest) (cons candidate-sites chosen*) (cons candidate-sites relaxed))]))]))

(define (compose-candidates sites owner-map texts)
  ;; -> (values candidates cell-shortfalls exclusions)
  (define exclusions (make-hash))
  (define (reject! reason)
    (hash-update! exclusions reason add1 0))
  (define usage (make-hash))
  (define seen-patches (make-hash))
  (define chosen '())
  (define shortfalls '())
  (define diagnostics '())
  (define relaxations (make-hash))
  (define (accept! cells)
    ;; cells : list of (cons (list stratum class) (listof site))
    (for ([cell (in-list cells)])
      (match-define (cons key site-list) cell)
      (define built (build-candidate site-list owner-map texts))
      (cond
        [(and (pair? built) (eq? (car built) 'rejected))
         (define reason
           (let ([r (cdr built)])
             (cond
               [(regexp-match? #rx"^no-final-newline" r) "no-final-newline"]
               [(regexp-match? #rx"^patch-apply" r) "patch-apply-failure"]
               [(regexp-match? #rx"^patch-build" r) "patch-build-failure"]
               [else "read-validation-failure"])))
         (reject! reason)
         (when (< (length diagnostics) 5)
           (set! diagnostics
                 (cons (format "~a: ~a: ~a" reason (map site-path site-list) (cdr built))
                       diagnostics)))]
        [(hash-ref seen-patches (candidate-patch-sha built) #f) (reject! "duplicate-patch")]
        [else
         (hash-set! seen-patches (candidate-patch-sha built) #t)
         (set! chosen (cons built chosen))])))
  (for ([class (in-list classes)])
    (define class-sites* (class-sites sites class))
    (define streams
      (list (cons (cons "S1" class) (s1-stream class-sites*))
            (cons (cons "S2" class) (s2-stream class-sites* owner-map))
            (cons (cons "S3" class) (s3-stream class-sites* owner-map))))
    (for ([stream-cell (in-list streams)])
      (define key (car stream-cell))
      (define stratum (car key))
      (define quota (cdr (assoc stratum pure-quotas)))
      (define-values (chosen-sites relaxed) (select-cell (cdr stream-cell) quota usage))
      (unless (= (length chosen-sites) quota)
        (set! shortfalls
              (cons (format "~a/~a: ~a of ~a" class stratum (length chosen-sites) quota) shortfalls)))
      (when (pair? relaxed)
        (for ([_ (in-list relaxed)])
          (reject! "module-cap-relaxed-candidate"))
        (hash-update! relaxations (car key) (lambda (v) (+ v (length relaxed))) 0))
      (accept! (for/list ([s (in-list chosen-sites)])
                 (cons key s)))))
  (for ([stream-cell (in-list (list (cons (cons "S2" mixed-class) (mixed-s2-stream sites owner-map))
                                    (cons (cons "S3" mixed-class)
                                          (mixed-s3-stream sites owner-map))))])
    (define key (car stream-cell))
    (define stratum (car key))
    (define quota (cdr (assoc stratum mixed-quotas)))
    (define-values (chosen-sites relaxed) (select-cell (cdr stream-cell) quota usage))
    (unless (= (length chosen-sites) quota)
      (set! shortfalls
            (cons (format "mixed/~a: ~a of ~a" stratum (length chosen-sites) quota) shortfalls)))
    (when (pair? relaxed)
      (for ([_ (in-list relaxed)])
        (reject! "module-cap-relaxed-candidate"))
      (hash-update! relaxations key (lambda (v) (+ v (length relaxed))) 0))
    (accept! (for/list ([s (in-list chosen-sites)])
               (cons key s))))
  (values (sort chosen candidate<?)
          (reverse shortfalls)
          (for/hash ([(k v) (in-hash exclusions)])
            (values k v))
          (reverse diagnostics)
          (for/hash ([(k v) (in-hash relaxations)])
            (values k v))))

(define (candidate-sort-key c)
  (format "~a|~a|~a|~a|~a"
          (candidate-stratum c)
          (candidate-class c)
          (string-join (candidate-modules c) ",")
          (string-join (for/list ([s (in-list (candidate-hunks c))])
                         (format "~a:~a:~a" (site-path s) (site-line s) (site-column s)))
                       ";")
          (candidate-patch-sha c)))

(define (candidate<? a b)
  (string<? (candidate-sort-key a) (candidate-sort-key b)))

;; ---- manifest ---------------------------------------------------------------------

(struct source (paths text coverage-text base) #:transparent)

(define (hash-source path->text coverage-text base)
  (define paths (sort (hash-keys path->text) string<?))
  (source paths path->text coverage-text base))

(define (repo-string repo)
  (if (path? repo)
      (path->string repo)
      repo))

(define (git-bytes repo . args)
  (define git (or (find-executable-path "git") (error 'git "git executable not found")))
  (define-values (proc stdout stdin stderr)
    (apply subprocess #f #f #f git "-C" (repo-string repo) args))
  (define out (port->bytes stdout))
  (define err (port->bytes stderr))
  (subprocess-wait proc)
  (unless (zero? (subprocess-status proc))
    (error 'git "git ~a failed: ~a" args (string-trim (bytes->string/utf-8 err))))
  out)

(define (git-text repo . args)
  (bytes->string/utf-8 (apply git-bytes repo args)))

(define (bytes-newline-index bs from)
  (let loop ([i from])
    (cond
      [(>= i (bytes-length bs)) (error 'git-blobs "truncated cat-file output")]
      [(= (bytes-ref bs i) 10) i]
      [else (loop (add1 i))])))

(define (git-blobs repo rev paths)
  ;; One `git cat-file --batch` process: pinned blob content, no worktree reads.
  (define git (or (find-executable-path "git") (error 'git "git executable not found")))
  (define-values (proc out in err)
    (apply subprocess #f #f #f git "-C" (repo-string repo) (list "cat-file" "--batch")))
  (define writer
    (thread (lambda ()
              (for ([path (in-list paths)])
                (write-bytes (string->bytes/utf-8 (format "~a:~a\n" rev path)) in))
              (close-output-port in))))
  (define all (port->bytes out))
  (thread-wait writer)
  (close-input-port out)
  (subprocess-wait proc)
  (unless (zero? (subprocess-status proc))
    (error 'git-blobs "git cat-file --batch failed"))
  (define length* (bytes-length all))
  (let loop ([pos 0]
             [remaining paths]
             [acc (hash)])
    (cond
      [(null? remaining) acc]
      [else
       (define newline (bytes-newline-index all pos))
       (define header (bytes->string/utf-8 (subbytes all pos newline)))
       (define parts (string-split header " "))
       (unless (= (length parts) 3)
         (error 'git-blobs "unexpected cat-file header: ~a" header))
       (define size (string->number (caddr parts)))
       (define start (add1 newline))
       (define content (subbytes all start (+ start size)))
       (loop (+ start size 1)
             (cdr remaining)
             (hash-set acc (car remaining) (bytes->string/utf-8 content)))])))

(define (git-source repo #:revision [revision base-revision])
  ;; `git ls-tree` prints paths relative to the invocation directory; pin the
  ;; invocation to the repository toplevel so the manifest paths are always
  ;; repository-relative, whichever directory the caller is in.
  (define root (string-trim (git-text repo "rev-parse" "--show-toplevel")))
  (define listing
    (string-split (string-trim (git-text root "ls-tree" "-r" "--name-only" revision)) "\n"))
  (define universe
    (for/list ([path (in-list listing)]
               #:when (and (string-suffix? path ".rkt")
                           (for/or ([prefix (in-list universe-prefixes)])
                             (string-prefix? path prefix))))
      path))
  (define texts (git-blobs root revision universe))
  (define coverage-text
    (git-text root "cat-file" "blob" (format "~a:~a" revision coverage-manifest-path)))
  (define tree (string-trim (git-text root "rev-parse" (format "~a^{tree}" revision))))
  (hash-source texts
               coverage-text
               (hash 'revision
                     revision
                     'short
                     (substring revision 0 8)
                     'tree
                     tree
                     'baseline-run
                     baseline-run
                     'baseline-record
                     baseline-record)))

(define (default-artifact-path)
  (build-path artifact-directory (format "~a-~a.json" artifact-prefix base-short)))

(define (scan-all src)
  ;; -> (values sites exclusions files-scanned files-with-sites)
  (define exclusions (make-hash))
  (define (reject! reason n)
    (hash-update! exclusions reason (lambda (v) (+ v n)) 0))
  (define sites '())
  (define with-sites 0)
  (for ([path (in-list (source-paths src))])
    (define text (hash-ref (source-text src) path))
    (cond
      [(forbidden-path? path) (reject! "forbidden-path" 1)]
      [(string-contains? text "#<<") (reject! "here-string" 1)]
      [(with-handlers ([exn:fail? (lambda (e) #t)])
         (define count (read-datums text))
         (unless (and (exact-integer? count) (positive? count))
           (error 'scan "no datum"))
         #f)
       (reject! "base-read-failure" 1)]
      [else
       (define-values (file-sites rejected) (scan-source path text))
       (for ([(reason n) (in-hash rejected)])
         (reject! reason n))
       (when (pair? file-sites)
         (set! with-sites (add1 with-sites)))
       (set! sites (append sites file-sites))]))
  (values sites
          (for/hash ([(k v) (in-hash exclusions)])
            (values k v))
          with-sites))

(define (explain-candidates src)
  (define owner-map (coverage-owner-map (source-coverage-text src)))
  (define-values (sites _exclusions _with-sites) (scan-all src))
  (define-values (_candidates _shortfalls _compose-exclusions diagnostics _relaxations)
    (compose-candidates sites owner-map (source-text src)))
  diagnostics)

(define (generate-manifest src)
  (define owner-map (coverage-owner-map (source-coverage-text src)))
  (define-values (sites scan-exclusions files-with-sites) (scan-all src))
  (define-values (candidates shortfalls compose-exclusions _diagnostics relaxations)
    (compose-candidates sites owner-map (source-text src)))
  (define exclusions
    (for/fold ([acc scan-exclusions]) ([(reason n) (in-hash compose-exclusions)])
      (hash-update acc reason (lambda (v) (+ v n)) 0)))
  (define by-stratum
    (for/fold ([acc (hash "S1" 0 "S2" 0 "S3" 0)]) ([c (in-list candidates)])
      (hash-update acc (candidate-stratum c) add1)))
  (define by-class
    (for/fold ([acc (hash)]) ([c (in-list candidates)])
      (hash-update acc (candidate-class c) add1 0)))
  (define pure-by-class
    (for/fold ([acc (hash)]) ([c (in-list candidates)])
      (for/fold ([acc* acc]) ([cls (in-list (candidate-classes c))])
        (hash-update acc* cls add1 0))))
  (define base (source-base src))
  (define feasibility
    (and (null? shortfalls)
         (>= (length candidates) (cdr (assoc 'total targets)))
         (for/and ([s (in-list '("S1" "S2" "S3"))])
           (>= (hash-ref by-stratum s 0) (cdr (assoc 'stratum targets))))
         (for/and ([cls (in-list classes)])
           (>= (hash-ref pure-by-class cls 0) (cdr (assoc 'class targets))))))
  (define obstruction
    (cond
      [(null? shortfalls) 'null]
      [else (string-append "quota shortfall: " (string-join shortfalls "; "))]))
  (define manifest
    (hash
     "schema"
     schema
     "generator"
     (hash "path" "scripts/cl5/w3-mutants.rkt" "version" 1)
     "protocol"
     (hash "design" design-doc "frozen" frozen-protocol)
     "base"
     (hash "revision"
           (hash-ref base 'revision)
           "short"
           (hash-ref base 'short)
           "tree"
           (hash-ref base 'tree)
           "green-baseline"
           (hash "run" (hash-ref base 'baseline-run) "record" (hash-ref base 'baseline-record)))
     "inputs"
     (hash "coverage-manifest"
           (hash "path" coverage-manifest-path "sha256" (sha256-text (source-coverage-text src))))
     "universe"
     (hash "prefixes"
           (for/list ([p (in-list universe-prefixes)])
             p)
           "files"
           (length (source-paths src))
           "files-with-sites"
           files-with-sites
           "modules-hosting-candidates"
           (length (unique-sorted (for*/list ([c (in-list candidates)]
                                              [m (in-list (candidate-modules c))])
                                    m)))
           "max-candidates-per-module"
           (let ([counts (for/fold ([acc (hash)]) ([c (in-list candidates)])
                           (for/fold ([acc* acc]) ([m (in-list (candidate-modules c))])
                             (hash-update acc* m add1 0)))])
             (for/fold ([best 0]) ([(m n) (in-hash counts)])
               (max best n))))
     "operators"
     (for/list ([op (in-list operator-table)])
       op)
     "classes"
     (for/fold ([acc (hash)]) ([cls (in-list classes)])
       (hash-set acc
                 cls
                 (hash "target"
                       (cdr (assoc 'class targets))
                       "minimum"
                       (cdr (assoc 'class minima))
                       "candidates"
                       (hash-ref by-class cls 0)
                       "hunk-class-uses"
                       (hash-ref pure-by-class cls 0))))
     "strata"
     (hash
      "classification-authority"
      (string-append "scripts/cl5/w3-corpus.rkt cone-key (owner-detector arm): a module "
                     "belongs to its declared owner detector's cone, otherwise it is its own "
                     "cone; the coverage manifest is pinned by blob sha256 above")
      "definitions"
      (hash
       "S1"
       "one hunk in one module (one cone)"
       "S2"
       "more than one hunk within exactly one cone (one module, or modules sharing one owner detector)"
       "S3"
       "hunks spanning two or more cones")
      "target"
      (cdr (assoc 'stratum targets))
      "minimum"
      (cdr (assoc 'stratum minima))
      "candidates"
      (for/fold ([acc (hash)]) ([(k v) (in-hash by-stratum)])
        (hash-set acc k v)))
     "mixed-hunk-rule"
     (string-append
      "A candidate is one atomic patch. A mixed candidate combines two hunks from different "
      "synthetic classes; the hunks must live in different files, or in different lines of one "
      "file, and they are grouped into one @@ block when closer than 7 lines. The mixed candidate "
      "is graded as a single unit (comprehensive fails or passes for the whole patch), its class "
      "is recorded as \"mixed\" and its component classes are listed. Mixed candidates only fill "
      "S2 and S3: a single-hunk candidate cannot mix classes.")
     "selection"
     (hash
      "strategy"
      (string-append
       "deterministic stream order: modules sorted lexicographically; S1/S2 sites ordered "
       "by operator (fixed operator-table order, which is also the dedupe precedence), then "
       "line, then column; S3/mixed take the first qualifying site per module and class in "
       "line, column, operator order; per-cell greedy fill to quota under a per-module cap of 5, "
       "relaxing the cap only when the quota cannot otherwise be met (counted); duplicate "
       "patches dropped (counted).")
      "vocabulary-tokens"
      (for/list ([token (in-list vocabulary-tokens)])
        token)
      "vocabulary-substitutions"
      (for/list ([pair (in-list vocabulary-substitutions)])
        (hash "from" (car pair) "to" (cdr pair)))
      "pure-quotas"
      (alist->table pure-quotas)
      "mixed-quotas"
      (alist->table mixed-quotas)
      "site-cap-per-module-operator"
      site-cap
      "module-cap"
      module-cap
      "outcome-inputs"
      'null
      "no-outcome-driven-selection"
      #t)
     "population"
     (hash "total"
           (length candidates)
           "target-total"
           (cdr (assoc 'total targets))
           "minimum-total"
           (cdr (assoc 'total minima))
           "cells"
           (for*/list ([stratum (in-list '("S1" "S2" "S3"))]
                       [cls (in-list (append classes (list mixed-class)))])
             (hash "stratum"
                   stratum
                   "class"
                   cls
                   "count"
                   (length (filter (lambda (c)
                                     (and (string=? (candidate-stratum c) stratum)
                                          (string=? (candidate-class c) cls)))
                                   candidates))
                   "module-cap-relaxed"
                   (hash-ref relaxations (cons stratum cls) 0)))
           "operator-uses"
           (for/fold ([acc (hash)]) ([op (in-list operator-order)])
             (hash-set acc
                       op
                       (length (for*/list ([c (in-list candidates)]
                                           [h (in-list (candidate-hunks c))]
                                           #:when (string=? (site-op h) op))
                                 h))))
           "feasibility"
           (if feasibility "met" "shortfall")
           "obstruction"
           obstruction)
     "validation"
     (hash
      "read"
      "every mutated module re-reads to the same datum count as its base blob (racket/base reader, #lang line stripped)"
      "paren-neutral"
      "every operator rewrite preserves the paren count of the replaced text by construction"
      "patch"
      "unified diff; applies exactly once and reverses to byte-identical base (in-generator applier)"
      "compile"
      (hash
       "coverage"
       "proportionate"
       "gate"
       (string-append "generation gate is read+patch validation; compile validation is a documented "
                      "sample (one candidate per class/stratum cell) executed against a scratch tree "
                      "extracted from the pinned base with `raco make`, never inside this repository")
       "required-before-qualification"
       #t))
     "freeze-stages"
     (list
      (hash "stage"
            "candidates"
            "status"
            "frozen (this manifest)"
            "hash-field"
            "freeze.sha256"
            "covers"
            "canonical JSON of this manifest with freeze.sha256 replaced by the empty string"
            "condition"
            "frozen before any evaluation exists; no trial may run on a different candidate set")
      (hash
       "stage"
       "qualified"
       "status"
       "not-executed"
       "schema"
       "cl5-w3-mutants-qualified/1"
       "covers"
       "the candidates whose comprehensive run fails on a base-pinned scratch tree, with the candidate freeze hash recorded"
       "condition"
       "frozen before any selector evaluation; comprehensive-inadequate candidates excluded and counted"))
     "candidates"
     (for/list ([c (in-list candidates)]
                [index (in-naturals)])
       (candidate->json c index))
     "exclusions"
     (for/hash ([(reason n) (in-hash exclusions)])
       (values reason n))
     "freeze"
     (hash "stage"
           "candidates"
           "canonicalization"
           "util/json/canonical-json.rkt (sorted keys, restricted JSON model)"
           "sha256"
           "")))
  (finalize-manifest manifest))

(define (candidate->json c index)
  (hash "id"
        (format "~a-~a-~a" (candidate-stratum c) (candidate-class c) (number->string (add1 index)))
        "order"
        index
        "class"
        (candidate-class c)
        "classes"
        (candidate-classes c)
        "stratum"
        (candidate-stratum c)
        "modules"
        (candidate-modules c)
        "cone-keys"
        (candidate-cone-keys c)
        "hunks"
        (for/list ([s (in-list (candidate-hunks c))])
          (hash "path"
                (site-path s)
                "line"
                (site-line s)
                "column"
                (site-column s)
                "operator"
                (site-op s)
                "old"
                (site-old s)
                "new"
                (site-new s)))
        "patch"
        (candidate-patch c)
        "patch-sha256"
        (candidate-patch-sha c)
        "apply"
        "git apply -p1 --whitespace=nowarn <patch>"
        "restore"
        "git apply -R -p1 --whitespace=nowarn <patch>"
        "validation"
        (hash "read" "ok" "paren-neutral" #t "applies-exactly-once" #t "restores-byte-identical" #t)))

;; ---- freeze -----------------------------------------------------------------------

(define (finalize-manifest manifest)
  (hash-set manifest
            "freeze"
            (hash-set (hash-ref manifest "freeze") "sha256" (freeze-sha256 manifest))))

(define (freeze-sha256 manifest)
  (canonical-json-sha256
   (hash-set manifest "freeze" (hash-set (hash-ref manifest "freeze") "sha256" ""))))

(define (string-keyed value)
  ;; Racket's jsexpr uses symbol keys; the canonical serializer (and this
  ;; manifest) use strings. Convert after `read-json` to reuse `freeze-sha256`.
  (cond
    [(hash? value)
     (for/hash ([(k v) (in-hash value)])
       (values (if (symbol? k)
                   (symbol->string k)
                   k)
               (string-keyed v)))]
    [(list? value) (map string-keyed value)]
    [else value]))

(define (manifest-bytes manifest)
  (bytes-append (canonical-json-bytes (finalize-manifest manifest)) (string->bytes/utf-8 "\n")))

;; ---- CLI ---------------------------------------------------------------------------

(module+ main
  (define repo (make-parameter #f))
  (define revision (make-parameter base-revision))
  (define out (make-parameter #f))
  (define verify-git-apply? (make-parameter #f))
  (define verify-compile (make-parameter #f))
  (define print-summary? (make-parameter #f))
  (command-line
   #:program "w3-mutants"
   #:once-each [("-r" "--revision") v "Pinned base revision" (revision v)]
   [("--repo") v "Repository (default: git toplevel of cwd)" (repo v)]
   [("-o" "--out") v "Artifact path" (out v)]
   [("--verify-git-apply")
    "Verify every patch with git apply (check/apply/reverse)"
    (verify-git-apply? #t)]
   [("--verify-compile")
    v
    "Compile-validation sample size (0 = none, 'all' = every candidate)"
    (verify-compile v)]
   [("--summary") "Print the summary only (no artifact write)" (print-summary? #t)]
   #:args ()
   (define repo*
     (or (repo) (string-trim (git-text (current-directory) "rev-parse" "--show-toplevel"))))
   (define src (git-source repo* #:revision (revision)))
   (define manifest (generate-manifest src))
   (define population (hash-ref manifest "population"))
   (define freeze-sha (hash-ref (hash-ref manifest "freeze") "sha256"))
   (printf "base ~a  candidates ~a  feasibility ~a\n"
           (hash-ref (hash-ref manifest "base") "short")
           (hash-ref population "total")
           (hash-ref population "feasibility"))
   (printf "freeze sha256 ~a\n" freeze-sha)
   (for ([cell (in-list (hash-ref population "cells"))])
     (printf "  ~a/~a: ~a\n"
             (hash-ref cell "stratum")
             (hash-ref cell "class")
             (hash-ref cell "count")))
   (printf "exclusions ~a\n" (hash-ref manifest "exclusions"))
   (cond
     [(print-summary?) (void)]
     [else
      (define path (or (out) (path->string (default-artifact-path))))
      (call-with-output-file path
                             (lambda (output) (write-bytes (manifest-bytes manifest) output))
                             #:exists 'replace)
      (printf "wrote ~a\n" path)])
   (when (verify-git-apply?)
     (define failures (verify-all-git-apply manifest (source-text src)))
     (printf "git-apply verification: ~a failure(s)\n" failures)
     (unless (zero? failures)
       (exit 1)))
   (when (verify-compile)
     (define failures
       (verify-compile-sample manifest (source-text src) repo* (revision) (verify-compile)))
     (printf "compile verification: ~a failure(s)\n" failures)
     (unless (zero? failures)
       (exit 1)))))

;; ---- verification helpers (CLI only) ----------------------------------------------

(define (verify-all-git-apply manifest texts)
  (define git (or (find-executable-path "git") (error 'git "git not found")))
  (for/fold ([failures 0]) ([candidate (in-list (hash-ref manifest "candidates"))])
    (define patch (hash-ref candidate "patch"))
    (define paths (hash-ref candidate "modules"))
    (define dir (make-temporary-file "w3mutant~a" 'directory))
    (with-handlers ([exn:fail? (lambda (e)
                                 (eprintf "FAIL ~a: ~a\n" (hash-ref candidate "id") (exn-message e))
                                 (delete-directory/files dir)
                                 (add1 failures))])
      (for ([path (in-list paths)])
        (define target (build-path dir path))
        (make-parent-directory* target)
        (call-with-output-file target
                               (lambda (o) (write-string (hash-ref texts path) o))
                               #:exists 'replace))
      (define patch-file (build-path dir "candidate.patch"))
      (call-with-output-file patch-file (lambda (o) (write-string patch o)) #:exists 'replace)
      (define (run! . args)
        (parameterize ([current-directory dir])
          (define-values (proc out in err) (apply subprocess #f #f #f git args))
          (define err-text (port->string err))
          (define out-text (port->string out))
          (subprocess-wait proc)
          (unless (zero? (subprocess-status proc))
            (error 'git-apply
                   "git ~a failed: ~a ~a"
                   args
                   (string-trim err-text)
                   (string-trim out-text)))))
      (run! "apply" "--check" "-p1" "candidate.patch")
      (run! "apply" "-p1" "candidate.patch")
      (define applied
        (for/and ([path (in-list paths)])
          (define mutated
            (apply-candidate-patch patch
                                   (for/hash ([p (in-list paths)])
                                     (values p (hash-ref texts p)))))
          (string=? (file->string (build-path dir path)) (hash-ref mutated path))))
      (unless applied
        (error 'git-apply "git apply result differs from the in-memory result"))
      (run! "apply" "-R" "-p1" "candidate.patch")
      (for ([path (in-list paths)])
        (unless (string=? (file->string (build-path dir path)) (hash-ref texts path))
          (error 'git-apply "reverse apply did not restore ~a" path)))
      (delete-directory/files dir)
      failures)))

(define (verify-compile-sample manifest texts repo revision spec)
  ;; Compile-validation sample. A scratch tree is extracted from the pinned base
  ;; (git archive: the repository and the worktree are only read), the dependency
  ;; cache is warmed on the unmutated sample modules, then each mutant is
  ;; compiled with `raco make` and the base file restored. Nothing is written
  ;; inside the repository.
  (define raco (or (find-executable-path "raco") (error 'compile "raco not found")))
  (define git (or (find-executable-path "git") (error 'compile "git not found")))
  (define tar (or (find-executable-path "tar") (error 'compile "tar not found")))
  (define sample
    (cond
      [(equal? spec "all") (hash-ref manifest "candidates")]
      [else
       (define limit (or (string->number spec) 0))
       (define cells (make-hash))
       (for ([c (in-list (hash-ref manifest "candidates"))])
         (define key (format "~a/~a" (hash-ref c "stratum") (hash-ref c "class")))
         (unless (hash-ref cells key #f)
           (hash-set! cells key c)))
       (define first-per-cell
         (sort (hash-values cells) (lambda (a b) (< (hash-ref a "order") (hash-ref b "order")))))
       (if (<= limit 0)
           '()
           (take first-per-cell (min limit (length first-per-cell))))]))
  (define scratch (make-temporary-file "w3mutant-base~a" 'directory))
  (define compile-failures 0)
  (dynamic-wind
   void
   (lambda ()
     (define archive-bytes
       (let-values ([(proc out in err) (subprocess #f #f #f git "-C" repo "archive" revision)])
         (define bytes* (port->bytes out))
         (subprocess-wait proc)
         (unless (zero? (subprocess-status proc))
           (error 'compile "git archive failed"))
         bytes*))
     (define-values (tar-proc tar-out tar-in tar-err)
       (subprocess #f #f #f tar "-x" "-C" (path->string scratch)))
     ;; drain stderr in a thread so a large extraction cannot deadlock the pipe
     (define err-text
       (let ([box (box "")])
         (define drain (thread (lambda () (set-box! box (port->string tar-err)))))
         (write-bytes archive-bytes tar-in)
         (close-output-port tar-in)
         (subprocess-wait tar-proc)
         (thread-wait drain)
         (unbox box)))
     (unless (zero? (subprocess-status tar-proc))
       (error 'compile "tar failed: ~a" (string-trim err-text)))
     (define warm-paths
       (unique-sorted (for*/list ([c (in-list sample)]
                                  [p (in-list (hash-ref c "modules"))])
                        p)))
     (when (pair? warm-paths)
       (parameterize ([current-directory scratch])
         (define-values (proc out in err) (apply subprocess #f #f #f raco "make" "-j" "4" warm-paths))
         (define err-text (port->string err))
         (port->string out)
         (subprocess-wait proc)
         (unless (zero? (subprocess-status proc))
           (error 'compile "warm-up compile failed: ~a" (string-trim err-text)))))
     (for ([c (in-list sample)])
       (define paths (hash-ref c "modules"))
       (define mutated
         (apply-candidate-patch (hash-ref c "patch")
                                (for/hash ([p (in-list paths)])
                                  (values p (hash-ref texts p)))))
       (for ([p (in-list paths)])
         (call-with-output-file (build-path scratch p)
                                (lambda (o) (write-string (hash-ref mutated p) o))
                                #:exists 'replace))
       (define status
         (parameterize ([current-directory scratch])
           (define-values (proc out in err) (apply subprocess #f #f #f raco "make" "-j" "4" paths))
           (define err-text (port->string err))
           (port->string out)
           (subprocess-wait proc)
           (printf "compile ~a: ~a\n"
                   (hash-ref c "id")
                   (if (zero? (subprocess-status proc)) "ok" "FAILED"))
           (unless (zero? (subprocess-status proc))
             (eprintf "  ~a\n" (string-trim err-text)))
           (subprocess-status proc)))
       (for ([p (in-list paths)])
         (call-with-output-file (build-path scratch p)
                                (lambda (o) (write-string (hash-ref texts p) o))
                                #:exists 'replace))
       (unless (zero? status)
         (set! compile-failures (add1 compile-failures)))))
   (lambda ()
     (when (directory-exists? scratch)
       (delete-directory/files scratch))))
  compile-failures)
