#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit

;; tests/test-core-tool-guidance-coverage.rkt — W1 (issue #10357)
;;
;; Deterministic coverage of the native-vs-shell guidance embedded in the
;; core tool SPEC DESCRIPTIONS (tools/registry-table/core-tools.rkt).
;;
;; Three planes, all pure text checks — no schema, permission, allowlist,
;; approval or execution behavior is exercised or altered:
;;
;;  1. Positive coverage: for every mapped shell family (symbol/text
;;     discovery, file discovery, directory navigation, read-only git,
;;     file reading) the corresponding native tool description explicitly
;;     names the shell equivalents and directs the model to the native tool.
;;  2. Negative controls: shell families with NO native equivalent (wc,
;;     curl, ssh, python3, make) must not be named by any description;
;;     no description may introduce a new tool name or a permission claim.
;;  3. Differential frozen shape: normalizing ONLY the description field,
;;     everything else in the tool specs (names, order, schemas, prompt
;;     guidelines, mutation category = required-capability) is byte-identical
;;     (via canonical serialization + SHA-1) to the frozen baseline records.
;;     The intentionally changed description strings are pinned verbatim in
;;     the COVERAGE MANIFEST below — that is the explicit, auditable prompt
;;     delta. Provider request JSON is NOT byte-identical to baseline: the
;;     `description` fields of grep/find/ls intentionally changed.

(require rackunit
         racket/string
         file/sha1
         "../tools/registry-table/spec.rkt"
         "../tools/registry-table/core-tools.rkt")

(define (spec-named name)
  (findf (lambda (s) (string=? (tool-spec-name s) name)) core-tool-specs))

(define (description-of name)
  (tool-spec-description (spec-named name)))

;; ---------------------------------------------------------------------------
;; 1. Positive coverage map: shell family -> native tool -> shell equivalents
;; ---------------------------------------------------------------------------

(define coverage-map
  (list (list 'symbol-text-discovery "grep" '("grep" "grep -r" "rg" "symbol") "instead of shell")
        (list 'file-discovery "find" '("find" "find | grep") "instead of")
        (list 'directory-navigation "ls" '("ls" "ls -a" "ls -l" "ls -R" "tree") "instead of")
        (list 'git-read-only
              "git-inspect"
              '("git status" "git log" "git diff" "git show" "git rev-parse")
              "instead of")
        (list 'file-reading "read" '("cat" "head" "tail" "sed -n") "instead of")))

(test-case "positive coverage: each mapped shell family is named and directed to its native tool"
  (for ([entry (in-list coverage-map)])
    (define family (first entry))
    (define tool-name (second entry))
    (define shell-names (third entry))
    (define directive (fourth entry))
    (define spec (spec-named tool-name))
    (check-not-false spec (format "native tool ~a exists for family ~a" tool-name family))
    (define desc (tool-spec-description spec))
    (for ([shell-name (in-list shell-names)])
      (check-true (string-contains? desc shell-name)
                  (format "~a description names shell equivalent ~a" tool-name shell-name)))
    (check-true
     (string-contains? desc directive)
     (format "~a description directs the model to the native tool (family ~a)" tool-name family))))

(test-case "directory-navigation cross-directs recursive trees to find"
  (check-true (string-contains? (description-of "ls") "find tool")
              "ls description sends recursive-tree needs to the find tool"))

;; ---------------------------------------------------------------------------
;; 2. Negative controls
;; ---------------------------------------------------------------------------

;; Shell families with NO native equivalent: no description may name them
;; (a false recommendation would send the model to a nonexistent alternative).
(define no-native-equivalent-shell-names '("wc" "curl" "ssh" "python3" "make"))

(test-case "negative control: shell families without a native equivalent gain no false recommendation"
  (for ([spec (in-list core-tool-specs)])
    (define desc (tool-spec-description spec))
    (for ([word (in-list no-native-equivalent-shell-names)])
      (define needle (pregexp (string-append "\\b" word "\\b")))
      (check-false (regexp-match? needle desc)
                   (format "~a description must not name native-less shell family ~a"
                           (tool-spec-name spec)
                           word)))))

;; Every backtick-quoted token in any description must be a known shell
;; command/flag from this frozen allowlist — never a (new) tool name.
(define frozen-backtick-allowlist
  '("cat" "head"
          "tail"
          "sed -n"
          "> file"
          "cat > file"
          "tee"
          "sed -i"
          "perl -pi"
          "grep"
          "grep -r"
          "rg"
          "find"
          "find | grep"
          "ls"
          "ls -a"
          "ls -l"
          "ls -R"
          "tree"
          "git status"
          "git log"
          "git diff"
          "git show"
          "git rev-parse"))

(test-case "no description introduces a new tool name (backtick tokens stay shell-only)"
  (for ([spec (in-list core-tool-specs)])
    (define desc (tool-spec-description spec))
    (for ([m (in-list (regexp-match* #rx"`([^`]+)`" desc #:match-select cadr))])
      (check-not-false
       (member m frozen-backtick-allowlist)
       (format "backtick token ~a in ~a description is a known shell name, not a tool name"
               m
               (tool-spec-name spec))))))

;; NOTE: shell names `grep`/`find`/`ls` coincide with native tool names; the
;; allowlist above (frozen, shell-only) is what blocks introducing a NEW name.

(test-case "the X tool references resolve to existing native tools only"
  (define native-names (map tool-spec-name core-tool-specs))
  (for ([spec (in-list core-tool-specs)])
    (define desc (tool-spec-description spec))
    (for ([m (in-list (regexp-match* #rx"the ([A-Za-z-]+) tool" desc #:match-select cadr))])
      (check-not-false
       (member m native-names)
       (format "the ~a tool reference in ~a description resolves to a real native tool"
               m
               (tool-spec-name spec))))))

;; Words that would constitute a permission/approval claim. None appear in
;; any baseline description, so any occurrence is an introduced claim.
(define permission-claim-words
  '("permission" "authorize" "auto-approve" "without approval" "grant" "sandbox"))

(test-case "no description introduces a permission claim"
  (for ([spec (in-list core-tool-specs)])
    (define desc (string-downcase (tool-spec-description spec)))
    (for ([word (in-list permission-claim-words)])
      (check-false (string-contains? desc word)
                   (format "~a description must not contain permission-claim word ~a"
                           (tool-spec-name spec)
                           word)))))

;; ---------------------------------------------------------------------------
;; 3. COVERAGE MANIFEST — every intentionally changed guidance string.
;;
;; These three description fields are the ENTIRE intentional prompt delta of
;; W1. Any further description change must extend this manifest explicitly.
;; ---------------------------------------------------------------------------

(define changed-grep-description
  (string-append
   "Search file contents for a symbol or text pattern — use this instead of shell `grep`/`grep -r`/`rg` "
   "for symbol and text discovery. "
   "Accepts a regex pattern and a file or directory path, with glob filtering, case-insensitive matching, "
   "result caps and context lines; recursive directory search is built in."))

(define changed-find-description
  (string-append
   "Find files and directories by name or type — use this instead of the shell `find` command "
   "(including `find | grep` pipelines: pass the name glob directly instead of filtering with grep). "
   "R97 output contract: every content result string is an ABSOLUTE filesystem path "
   "(was root-relative display), directly passable as read's path argument; "
   "details carry path-base 'absolute, absolute search-root, scanned, and a 'denied list of structured records "
   "(symlink targets outside the search root, dangling links, safe-mode-denied paths). Directory symlinks are never recursed into."))

(define changed-ls-description
  (string-append
   "List directory contents — use this instead of shell `ls` (including `ls -a` and `ls -l`). "
   "For recursive trees (`ls -R`, `tree`) use the find tool with a max-depth bound instead. "
   "Supports hidden files (all?), long format with size/type, and sorting by name/size/date."))

(define coverage-manifest
  (list (list "grep" changed-grep-description)
        (list "find" changed-find-description)
        (list "ls" changed-ls-description)))

(test-case "coverage manifest: intentionally changed description strings are pinned verbatim"
  (for ([entry (in-list coverage-manifest)])
    (check-equal? (description-of (first entry))
                  (second entry)
                  (format "~a description matches the frozen manifest string" (first entry)))))

;; ---------------------------------------------------------------------------
;; 4. Differential frozen shape: everything EXCEPT the description field is
;;    byte-identical to the baseline shape (names, order, schemas, prompt
;;    guidelines, mutation category = required-capability).
;;
;; Canonicalization sorts hash keys recursively, so the SHA-1 digest of the
;; canonical schema is order-insensitive for equal?-equal content and flags
;; any real schema byte drift. Digests frozen from baseline 77a5e580.
;; ---------------------------------------------------------------------------

(define (canonicalize v)
  (cond
    [(hash? v)
     (map (lambda (k) (cons k (canonicalize (hash-ref v k))))
          (sort (hash-keys v) (lambda (a b) (string<? (symbol->string a) (symbol->string b)))))]
    [(list? v) (map canonicalize v)]
    [else v]))

(define (schema-digest spec)
  (sha1 (string->bytes/utf-8 (format "~s" (canonicalize (tool-spec-schema spec))))))

(define read-guidelines
  (string-append
   "When making parallel read calls, include the 'path' parameter in EVERY call. "
   "Never pass a bare line number without a path. "
   "Prefer read over `cat`/`head`/`tail` for file inspection; use offset/limit for the wanted page."))

(define write-guidelines
  (string-append
   "Use write to create or fully replace files instead of shell redirection or heredocs; "
   "for small targeted changes prefer edit, which requires an exact old-text from a prior read."))

(define edit-guidelines
  (string-append
   "IMPORTANT: old-text must match the file content exactly. Copy it verbatim from a prior "
   "read tool result. If edit fails, re-read the file first. "
   "Keep old-text short — ideally under 2000 chars (~80 lines). "
   "If you need to replace a whole nested form, pass max-old-text-len explicitly (up to 2000) "
   "and replace the entire form in one edit; do not split a nested form into partial edits. "
   "Set fuzzy? to boolean true only for whitespace drift; ambiguous fuzzy matches are rejected. "
   "Use edit rather than `sed -i` for targeted changes; prefer write to create or fully replace a file."))

(define grep-guidelines
  "Use grep for content search instead of shell `grep -r`/`rg`; for locating files by name use find, not `find | grep`.")

(define find-guidelines
  "Use find for locating files by name/type instead of shell `find`; results are absolute paths directly usable as read/grep/edit paths.")

(define ls-guidelines
  "Use ls to inspect directories instead of shell `ls`; for recursive trees use find.")

(define git-inspect-guidelines
  (string-append
   "Use git-inspect for read-only git questions instead of shell `git`; flags are restricted "
   "to a small allowlist and mutating git verbs are rejected."))

;; Frozen non-description shape: (name mutation-category prompt-guidelines schema-sha1).
;; Order of records pins the tool order. Digests frozen from baseline 77a5e580.
(define frozen-non-description-shape
  (list
   (list "read" 'read-only read-guidelines "7cbbaad04cf212596bc276ba602e36ebbee3b517")
   (list "write" 'file-write write-guidelines "2e9f2df0bbec9145fdb7965f28f846ff39d0d719")
   (list "edit" 'file-write edit-guidelines "9b7a7a0c74bd9c4a79226085a72abb642d07c161")
   (list "bash" 'shell-exec #f "fe8e58d457899e8029c5ccefebe62110c81f2fb3")
   (list "grep" 'read-only grep-guidelines "c8798dfb88bc362cb28e0f241339446ea9b5f208")
   (list "find" 'read-only find-guidelines "97966578c6b7436aca3f7fd5138094846212fbe3")
   (list "ls" 'read-only ls-guidelines "f9533134ba097af878c937ee9f7307c1c45b5545")
   (list "date" 'read-only #f "f360546d3b53cad726a305b6f07787b30bc4357c")
   (list "git-inspect" 'read-only git-inspect-guidelines "27a660a9cf30d4eec90e2bf49f41a92e531ec6f6")))

(define (normalized-record spec)
  ;; The description field is deliberately EXCLUDED (normalized out): it is
  ;; the sole intentional prompt delta, pinned separately in the manifest.
  (list (tool-spec-name spec)
        (tool-spec-required-capability spec)
        (tool-spec-prompt-guidelines spec)
        (schema-digest spec)))

(test-case "differential: non-description shape is byte-identical to the frozen baseline"
  (check-equal? (map normalized-record core-tool-specs)
                frozen-non-description-shape
                "names/order/schemas/guidelines/mutation-category match the frozen baseline shape"))

(test-case "tool order is pinned"
  (check-equal? (map tool-spec-name core-tool-specs)
                '("read" "write" "edit" "bash" "grep" "find" "ls" "date" "git-inspect")))
