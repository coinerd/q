#lang racket/base

;; tools/builtins/bash-safety.rkt — shared shell safety predicates (SEC-1, v0.99.76 W1)
;;
;; Single source of truth for destructive / high-risk command detection.
;; Imported by:
;;   - tools/builtins/bash.rkt   (main tool-bash path)
;;   - sandbox/worker-tools.rkt  (worker execute-bash / execute-git)
;;
;; Pure detection helpers: no mutating side effects, no tool registry, no
;; sandbox-config coupling. The one filesystem access is READ-ONLY symlink
;; resolution of an authorized scratch target (see sanctioned-scratch-target?);
;; the one parameter is the per-execution armed scratch root. Safe for
;; cross-layer import (worker isolation preserved). See
;; STATE-v0.99.76-SECURITY-CRITICAL.md D1: import, do not duplicate. Adding a
;; pattern here hardens BOTH the main tool and the worker (defense in depth,
;; no relocation).
;;
;; BUG-0054 (v1.00.24 W3): classify behavior, not syntax shapes.
;; Command substitution, backticks, bounded loops, `pgrep`/`ps`/`tail`,
;; `&&`/`||`/`break` are NEUTRAL control syntax: read-only progress polling
;; (e.g. `N=$(grep -c ready log)`; `for i in ...; do ps ...; sleep 2; done`)
;; must pass. Destructive classification derives from mutation EVIDENCE
;; anywhere in the command tree — top level or nested inside a
;; substitution/loop body: destructive regex patterns, mutation verbs
;; (rm/mv/dd/mkfs/truncate/...), sed -i, blanket chmod/chown, file
;; redirection (other than /dev/null), or heredoc writes. Rejections carry a
;; named reason via `destructive-reason`.
;;
;; v1.00.24 W3 (bash safety bypass repairs):
;;   - Anchored destructive checks run on trimmed, whitespace-collapsed,
;;     grouping/wrapper-stripped segments: `echo x;  git push --force`,
;;     `;\tshutdown`, `(rm -rf /)`, `{ git push --force; }`, `! rm -rf /`,
;;     and `sudo rm -rf /` cannot dodge the `^`-anchored patterns.
;;   - `tee` with a file operand (`producer | tee file &`, `tee -a f`) is a
;;     named write reason 'tee-file-write. Process substitutions
;;     (`tee >(cmd)`) are pipes, not files, but their bodies are
;;     evidence-scanned like $().
;;   - Segments detached with a single `&` keep running after the tool result
;;     is produced: detached WRITES are rejected with the underlying write
;;     evidence; detached gate/verification launches are rejected with
;;     'background-gate-launch (an unowned gate verdict is worthless and easy
;;     to fake). Read-only background forms (ps/pgrep/tail/sleep, bounded
;;     read-only loops, `python3 -m http.server`) stay allowed — ampersand is
;;     NOT blanket-banned, and foreground gate runs are unaffected.

(require racket/string
         (only-in "../shell-risk.rkt"
                  tokenize-shell-command
                  classify-shell-risks
                  shell-risk-finding-type
                  shell-risk-finding-severity
                  shell-risk-finding-message)
         ;; The ONE containment helper the structured tools use. scratch.rkt is
         ;; dependency-free (racket only), so the worker can share it without
         ;; pulling the tool registry or runtime layer.
         (only-in "../scratch.rkt" scratch-path-within?))

(provide destructive-patterns
         destructive-command?
         destructive-reason
         destructive-diagnostic
         destructive-diagnostic-message
         native-tool-recommendation
         sanctioned-scratch-root
         current-sanctioned-scratch-root
         scratch-redirection-guidance
         high-risk-patterns
         high-risk-command?
         structured-destructive-command?
         structured-critical-command?
         process-kill-refusal?
         process-kill-diagnostic)

;; ── Destructive command patterns (SEC-03, #449) ──
;; Each pattern uses anchors (^|[&;|\n]) or word boundaries to avoid
;; false positives on benign strings like `echo "shutdown notice"`.
;; Patterns are matched case-insensitively against the full command.
;;
;; BUG-0054: the two pure-syntax bypass patterns (#rx"\\$\\(" and the paired
;; backtick pattern) were removed from this list — command substitution is
;; neutral syntax; nested mutation is caught by evidence scanning below.
;; `^eval`/`^exec` remain listed: they are behavior, not shape.
(define destructive-patterns
  ;; Recursive / forceful deletion — anchored at command start
  (list #rx"^rm[ ]+.*-[a-zA-Z]*r.*-[a-zA-Z]*f" ;; rm with -r and -f flags
        #rx"^rm[ ]+-rf[ ]+" ;; rm -rf shorthand
        #rx"^rm[ ]+-fr[ ]+" ;; rm -fr shorthand
        #rx"^rm[ ]+-r[ ]+-f[ ]+" ;; rm -r -f
        #rx"^rmdir[ ]+" ;; rmdir
        ;; Also match after pipe/semicolon/&& operators
        #rx"[|;&][ ]*rm[ ]+-rf[ ]+" ;; piped rm -rf
        ;; Disk/filesystem destruction
        #rx"^mkfs[.]" ;; mkfs.*
        #rx"^dd[ ]+if=" ;; dd if=
        #rx"^dd[ ]+.*of=/dev/" ;; dd of=/dev/
        #rx">[ ]*/dev/sd" ;; device file write
        ;; System commands — anchored at command start
        #rx"^shutdown([ ]|$)" ;; shutdown
        #rx"^reboot([ ]|$)" ;; reboot
        #rx"^format[ ]+[A-Za-z]:" ;; Windows format
        #rx"^del[ ]+/" ;; Windows del
        ;; Permission destruction
        #rx"^chmod[ ]+-r[ ]+777[ ]+/" ;; recursive 777 on root
        #rx"^chmod[ ]+000[ ]+/" ;; lock out root
        ;; Pipe-to-shell (must be at pipe boundary)
        #rx"[|][ ]*sh[ ]*$" ;; | sh
        #rx"[|][ ]*bash[ ]*$" ;; | bash
        ;; Critical system file overwrite
        #rx">[ ]*/etc/passwd" ;; passwd overwrite
        #rx">[ ]*/etc/shadow" ;; shadow overwrite
        ;; Git destructive (SEC-1, v0.99.76 W1): force push, destructive clean,
        ;; hard reset. These were previously only blocked in the main tool's
        ;; warn-mode notice; the worker blocks them outright.
        #rx"^git[ ]+push[ ]+.*--force" ;; force push
        #rx"^git[ ]+clean[ ]+.*-[a-zA-Z]*f" ;; git clean with -f
        #rx"^git[ ]+reset[ ]+--hard" ;; hard reset (data loss)
        ;; Root directory operations
        #rx"^mv[ ]+/[ ]+" ;; mv /
        ;; Download-to-shell combos (SEC-A)
        #rx"curl[ ]+.*[|][ ]*sh[ ]*$" ;; curl ... | sh
        #rx"wget[ ]+.*[|][ ]*sh[ ]*$" ;; wget ... | sh
        #rx"eval[ ]+\"[$][(]curl" ;; eval "$(curl ...)"
        #rx"source[ ]+/tmp/" ;; source from temp
        ;; SEC-01 (v0.22.0): Bypass-vector patterns — encoding tricks,
        ;; substitution, and indirection that evade simple pattern matching.
        #rx"[|].*base64" ;; base64 decode pipe bypass
        #rx"[|].*xxd" ;; xxd hex decode pipe bypass
        #rx"^eval[ ]+" ;; eval indirection
        #rx"^exec[ ]+" ;; exec replacement
        ))

(define (pattern-matches-destructive? command)
  (define lower (string-downcase command))
  (for/or ([pattern (in-list destructive-patterns)])
    (regexp-match? pattern lower)))

;; ── BUG-0054: mutation-evidence scanning ─────────────────────────────
;; Conservative denylist of verbs whose presence as a segment command is
;; mutation evidence inside substitution/loop bodies. Read-only tools
;; (grep/wc/ps/pgrep/sleep/tail/cat/echo/ls) never match.
(define mutating-body-verbs '(rm rmdir mv dd mkfs truncate mkfile shutdown reboot))

;; ── v1.00.24 W3: segment normalization helpers ──────────

;; Collapse whitespace runs (space/tab/CR/newline) to single spaces.
;; Anchored destructive patterns use `[ ]`; collapsing denies bypasses like
;; `echo x;\tshutdown` or CR-padded segments. (#px \s: this Racket build's
;; #rx engine does not honor POSIX [[:space:]] classes — verified empirically.)
(define (whitespace-flat text)
  (regexp-replace* #px"\\s+" text " "))

;; Drop shell grouping / negation from segment edges: `(`, `{`, `!` and
;; whitespace. Interior text — including `$(`, backticks, `>(` — is kept
;; intact so the substitution scanners below still see it.
(define (strip-leading-grouping text)
  (regexp-replace* #px"^[({\\s!]+" text ""))

;; Quote characters from token edges.
(define (strip-quote-chars tok)
  ;; Backticks are executable substitution syntax, not inert quote edges;
  ;; preserving them lets command-position checks reject dynamic verbs.
  (regexp-replace* #px"^[\"']+|[\"']+$" tok ""))

;; Verbs that wrap a command without changing what the wrapped command does.
;; Anchored/verb checks look through them so `sudo rm -rf /`,
;; `nohup shutdown -h`, or `timeout 10 mkfs.ext4 ...` cannot dodge detection.
;; Known limitation: flag VALUES are not consumed (e.g. `sudo -u alice rm`);
;; such forms stay undetected rather than risk false positives.
(define command-wrapper-verbs
  '("sudo" "time"
           "env"
           "nohup"
           "setsid"
           "nice"
           "stdbuf"
           "timeout"
           "command"
           "builtin"
           "sh"
           "bash"
           "dash"
           "zsh"))

;; Flags (and for `timeout`, a duration token) that belong to a wrapper verb.
(define (skip-wrapper-args toks wrapper)
  (let skip ([ts toks])
    (cond
      [(null? ts) ts]
      [(and (> (string-length (car ts)) 1) (char=? (string-ref (car ts) 0) #\-)) (skip (cdr ts))]
      [(and (equal? wrapper "timeout") (regexp-match? #px"^[0-9]+(?:\\.[0-9]+)?[smhd]?$" (car ts)))
       (skip (cdr ts))]
      [else ts])))

;; The real command behind a segment: leading grouping chars, `VAR=...`
;; assignments, wrapper verbs, and their flags are stripped. Every iteration
;; consumes at least one token, so arbitrary wrapper depth cannot bypass the
;; classifier and pathological input cannot spin. Tokens are quote-stripped.
(define (command-core text)
  (let loop ([toks (map strip-quote-chars
                        (string-split (strip-leading-grouping (whitespace-flat text))))])
    (cond
      [(null? toks) ""]
      [(member (car toks) command-wrapper-verbs) (loop (skip-wrapper-args (cdr toks) (car toks)))]
      [(and (> (string-length (car toks)) 1) (char=? (string-ref (car toks) 0) #\-))
       (loop (cdr toks))]
      [(regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*=" (car toks)) (loop (cdr toks))]
      [else (string-join toks " ")])))

(define (first-word-of text)
  ;; Command verb after grouping/wrapper stripping; #f when nothing remains.
  (define toks (string-split (command-core text)))
  (and (not (null? toks)) (string-downcase (car toks))))

;; sed with in-place editing mutates a file; streaming sed does not. GNU/BSD
;; backup suffixes (`-i.bak`, `--in-place=.bak`) and short-option clusters
;; still perform an in-place write. Stop option scanning at `--` so an operand
;; such as `-input.txt` is not mistaken for an option.
(define (sed-in-place? segment)
  (and (equal? (first-word-of segment) "sed")
       (let loop ([tokens (cdr (string-split (command-core segment)))])
         (cond
           [(null? tokens) #f]
           [(equal? (car tokens) "--") #f]
           [(regexp-match? #px"^--in-place(?:=.*)?$" (car tokens)) #t]
           [(and (regexp-match? #px"^-[^-]+" (car tokens))
                 (string-contains? (substring (car tokens) 1) "i"))
            #t]
           [else (loop (cdr tokens))]))))

;; chmod/chown count as body mutation only for blanket/recursive modes.
;; Matched case-insensitively so `-R` (uppercase) is not a blind spot.
(define (permission-mutation? segment)
  (define verb (first-word-of segment))
  (and (or (equal? verb "chmod") (equal? verb "chown"))
       ;; Non-recursive chmod 777 on an ordinary path remains high-risk
       ;; warning territory (SEC-1); only lockout/recursive forms are
       ;; destructive evidence here.
       (regexp-match? #px"000|(^|\\s)-r" (string-downcase segment))))

;; BUG-0061: bash may capture disposable output only below one explicit
;; temporary root. Other filesystem redirections remain mutation evidence.
;; The root is the ONE scratch root of the executing session
;; (tools/scratch.rkt): `current-sanctioned-scratch-root` is armed per
;; execution from the session's trusted allocation.
;;
;; W2: there is NO process-wide default any more. The former fixed base
;; directory (`<temp>/q-agent-scratch`) sanctioned every session's scratch at
;; once, which defeated per-session isolation and let an unarmed caller write
;; anywhere below the container. `sanctioned-scratch-root` is now #f: without a
;; session allocation -- or an explicitly adopted one -- no redirection target
;; is sanctioned at all (fail closed).
(define sanctioned-scratch-root #f)

(define current-sanctioned-scratch-root (make-parameter #f))

(define (scratch-redirection-guidance)
  (define root (current-sanctioned-scratch-root))
  (if (and root (path? root))
      (format (string-append
               "Safer alternative: use the structured write/edit tools for file changes, or redirect "
               "disposable output below this session's scratch root ~a; repository paths, the "
               "scratch base itself, sibling sessions and arbitrary /tmp paths stay blocked")
              (path->string root))
      (string-append
       "Safer alternative: use the structured write/edit tools for file changes. This session has "
       "no trusted scratch root, so no redirection target is sanctioned; repository paths, the "
       "scratch base itself, sibling sessions and arbitrary /tmp paths stay blocked")))

;; ── W3 (v1.02.09): advisory native-tool recommendations ────────────────
;; Pure, side-effect-free mapping from an unambiguous operation family to a
;; fixed advisory string. This NEVER changes a refusal decision, NEVER
;; executes a transformed command and NEVER falls back to another plane:
;; callers only ever *append* the returned string to a diagnostic that has
;; already refused the command. Unmapped families (notably destructive
;; removal: rm/rmdir/clean/reset) return the empty string so the block stays
;; a block and no removal tool is ever recommended. These markers are
;; intentionally distinct from (and complementary to) the scratch guidance
;; above; they do not repeat it.
(define native-redirection-recommendation
  (string-append
   "Native alternative: use the write or edit tool to persist output captured from the tool result; "
   "disposable output may be redirected only below the session scratch root."))

(define native-read-recommendation
  "Native alternative: use the read (with offset/limit), grep, find or ls tool instead of this shell command.")

(define native-git-recommendation
  "Native alternative: use the git-inspect tool for read-only git status/log/diff/show/rev-parse with structured results.")

(define (native-redirection-diagnostic? diagnostic)
  (cond
    [(eq? diagnostic 'redirection) #t]
    [(string? diagnostic) (regexp-match? #rx"redirection" diagnostic)]
    [else #f]))

;; Pure lexical check (no filesystem access, no parameter reads): a real
;; output redirection target. Complements the diagnostic reason because a
;; `> /etc/passwd` redirect is often reported as 'destructive-pattern-in-body
;; rather than 'redirection. /dev/null and fd dups are not file writes.
(define (native-redirection-in-command? command)
  (for/or ([target (in-list (redirection-targets command))])
    (and (not (string=? target "/dev/null")) (not (string-prefix? target "&")))))

(define (native-tool-recommendation diagnostic command)
  (define leading (first-word-of command))
  (cond
    ;; Destructive removal stays blocked with NO tool recommendation.
    [(and leading (member leading '("rm" "rmdir" "clean" "reset"))) ""]
    ;; Redirection / destructive-redirection outranks the leading token so
    ;; e.g. `cat > file` still gets the write/edit + scratch-root advisory.
    [(or (native-redirection-diagnostic? diagnostic) (native-redirection-in-command? command))
     native-redirection-recommendation]
    [(and leading (member leading '("cat" "head" "tail" "grep" "find" "ls" "wc")))
     native-read-recommendation]
    [(equal? leading "git") native-git-recommendation]
    [else ""]))

(define (redirection-targets text)
  (define without-process-substitution (regexp-replace* #rx">\\([^)]*\\)" text ""))
  (for/list ([m (in-list
                 (regexp-match* #px">+\\s*(\\S+)" without-process-substitution #:match-select cadr))])
    (strip-quote-chars (string-trim m))))

;; W2: containment is a FILESYSTEM question, not a string question. The model
;; can create a symlink inside its own root (`ln -s /etc root/escape`), and
;; bash resolves it when the redirect is opened, so a lexical prefix check
;; would sanction a write far outside the allocation. `scratch-path-within?`
;; resolves the longest existing prefix of BOTH sides and compares canonical
;; spellings: a link below the root (or at the target itself) is outside,
;; while a spelling that reaches the same root through a symlinked temp
;; ancestor (/var vs /private/var, or a `pwd` alias) still matches.
(define (sanctioned-scratch-target? target)
  (and (not (string=? target ""))
       (absolute-path? (string->path target))
       (let ([armed (current-sanctioned-scratch-root)])
         ;; No session root armed -> nothing is sanctioned (never the base).
         (and armed (scratch-path-within? (string->path target) armed)))))

;; Redirection into a real file (anything other than /dev/null, an fd dup,
;; process substitution, or the sanctioned scratch root) is mutation evidence.
;; Process substitution is a pipe endpoint, not a filesystem target; its body
;; is scanned separately.
(define (forbidden-redirection-target text)
  (for/or ([target (in-list (redirection-targets text))])
    (and (not (or (equal? target "/dev/null")
                  (string-prefix? target "&")
                  (string=? target "")
                  (sanctioned-scratch-target? target)))
         target)))

(define (redirects-to-file? text)
  (and (forbidden-redirection-target text) #t))

;; Heredocs write files (or feed mutation streams); treat as evidence.
(define (heredoc-write? text)
  (regexp-match? #rx"<<-?[ ]*[\"']?[A-Za-z_]" text))

;; Inner text of every `$( ... )` span; allows one level of nested parens
;; (arithmetic `$(())`) but stops before pathological nesting.
(define (substitution-bodies text)
  (for/list ([m (in-list (regexp-match* #rx"\\$\\(([^()]*(?:\\([^()]*\\)[^()]*)*)\\)"
                                        text
                                        #:match-select cadr))])
    m))

;; Backtick spans (non-nested by definition).
(define (backtick-bodies text)
  (for/list ([m (in-list (regexp-match* #rx"`([^`]*)`" text #:match-select cadr))])
    m))

;; Process substitution bodies `>( ... )` — e.g. a tee target that runs a
;; command (v1.00.24 W3). Scanned like $() so nested mutation evidence
;; (`tee >(rm -rf /tmp)`) is caught while benign bodies stay clean.
(define (process-substitution-bodies text)
  (for/list ([m (in-list (regexp-match* #rx">\\(([^()]*(?:\\([^()]*\\)[^()]*)*)\\)"
                                        text
                                        #:match-select cadr))])
    m))

;; Bounded for/while/until loop bodies (`do ... done`), non-greedy.
(define (loop-bodies text)
  (for/list ([m (in-list (regexp-match* #px"(?s:do[ ](.*?)done)" text #:match-select cadr))])
    m))

;; ── v1.00.24 W3: tee with a file operand ──────────────
;; `tee` (and `tee -a`) writes every non-option operand, so
;; `producer | tee file &` persists data after the tool call returns. A
;; file operand is mutation evidence ('tee-file-write). Process
;; substitutions (`tee >(grep x)`) and the bare stdin form (`tee -`) are
;; not file writes; their command bodies are still scanned by the
;; nested-evidence scanner.
(define (tee-file-write? segment)
  (define toks (map string-downcase (string-split (command-core (whitespace-flat segment)))))
  (and (not (null? toks))
       (equal? (car toks) "tee")
       (let loop ([rest (cdr toks)]
                  [end-of-options? #f])
         (cond
           [(null? rest) #f]
           [(and (not end-of-options?) (equal? (car rest) "--")) (loop (cdr rest) #t)]
           ;; bare `-` operand: stdin, not a file
           [(and (not end-of-options?) (equal? (car rest) "-")) (loop (cdr rest) end-of-options?)]
           [(and (not end-of-options?)
                 (> (string-length (car rest)) 1)
                 (char=? (string-ref (car rest) 0) #\-))
            (loop (cdr rest) end-of-options?)]
           ;; process substitution: a pipe, not a file operand
           [(string-prefix? (car rest) ">(") (loop (cdr rest) end-of-options?)]
           [else #t]))))

;; ── v1.00.24 W3: segment splitting that keeps operators ──
;; (list segment following-operator) pairs in order. The operator that
;; TERMINATES a segment is kept: "" (end of text), "&&", "||", ";", "|",
;; "&", or a newline. A segment terminated by a single `&` is detached.
;; A single `&` is an operator only when it is not part of fd redirection
;; (`2>&1`) or the `&>` redirection spelling. Treating the ampersand in an fd
;; duplication as detachment falsely blocked ordinary foreground gates.
(define shell-operator-regex #px"&&|\\|\\||[;|\n]|(?<!>)&(?![&>])")

(define (annotated-segments text)
  (let loop ([from 0]
             [acc '()])
    (define m (regexp-match-positions shell-operator-regex text from))
    (if (not m)
        (reverse (cons (list (substring text from) "") acc))
        (let* ([span (car m)]
               [op (substring text (car span) (cdr span))])
          (loop (cdr span) (cons (list (substring text from (car span)) op) acc))))))

;; Mutation evidence for ONE segment (no operator context). Anchored
;; destructive checks run on the trimmed/whitespace-collapsed text and on
;; the wrapper/grouping-stripped core, so leading spaces, tabs, `(`
;; subshells, `{ ... }` groups, `!` negation or sudo-style wrappers cannot
;; dodge them (v1.00.24 W3).
(define (core-segment-reason seg)
  (define flat (whitespace-flat seg))
  (define trimmed (string-trim flat))
  (and (> (string-length trimmed) 0)
       (let ([core (command-core trimmed)])
         (or (and (pattern-matches-destructive? trimmed) 'destructive-pattern-in-body)
             (and (> (string-length core) 0)
                  (pattern-matches-destructive? core)
                  'destructive-pattern-in-body)
             (and (equal? (first-word-of trimmed) "sed") (sed-in-place? trimmed) 'sed-in-place)
             (and (permission-mutation? trimmed) 'permission-mutation)
             (and (redirects-to-file? trimmed) 'redirection)
             (and (heredoc-write? trimmed) 'heredoc-write)
             (and (tee-file-write? trimmed) 'tee-file-write)
             (let ([verb (first-word-of trimmed)])
               (and verb (memq (string->symbol verb) mutating-body-verbs) 'mutating-verb))))))

;; ── v1.00.24 W3: detached (`&`) launches ─────────────
;; A segment terminated by a single `&` keeps running after the tool call
;; returns: nobody owns it and its result/evidence is never observed.
;; Detached WRITES are rejected with the underlying write evidence;
;; detached gate/verification launches get 'background-gate-launch.
;; Read-only status forms (ps/pgrep/tail/sleep, bounded read-only loops,
;; `python3 -m http.server`) stay allowed; foreground gate runs are
;; unaffected.
(define launch-wrapper-verbs '("nohup" "setsid" "bash" "sh" "dash" "zsh" "env" "time" "nice"))

;; Path/dir components named like a gate: gate.sh, milestone-gate.rkt,
;; run-gate.py, gsd-gates/, run-tests.rkt. Boundary-anchored so
;; `delegate`, `gateway`, `investigate` do not match.
(define (gate-like-name? tok)
  (define clean (strip-quote-chars tok))
  (and (> (string-length clean) 0)
       (for/or ([component (in-list (string-split clean "/"))])
         (define stem (regexp-replace #px"\\.[A-Za-z0-9]+$" component ""))
         (and (> (string-length stem) 0)
              (regexp-match? #px"(^|[-_.])gates?([-_.]|[0-9]|$)|runs?[-_]tests" stem)))))

;; Targets/subcommands that make a runner a verification run
;; (`make check`, `npm test`, `raco test`, `cargo test`, `pytest`, ...).
(define gate-runner-target-regex #px"^(check|test|verify|gates?|ci|coverage)([-_.].*)?$")

(define (gate-runner-form? toks)
  (define head (car toks))
  (define rest (cdr toks))
  (define (target-ish? tok)
    (and (not (string-prefix? tok "-")) (regexp-match? gate-runner-target-regex tok)))
  (cond
    [(equal? head "raco") (and (not (null? rest)) (equal? (car rest) "test"))]
    [(member head '("cargo" "go" "dotnet"))
     (and (not (null? rest)) (member (car rest) '("test" "verify")))]
    [(member head '("make" "rake" "gradle" "mvn" "mill" "bazel"))
     (for/or ([tok (in-list rest)])
       (target-ish? tok))]
    [(member head '("npm" "pnpm" "yarn" "bun" "deno"))
     (for/or ([tok (in-list rest)])
       (target-ish? tok))]
    [(member head '("pytest" "py.test" "tox" "nox" "unittest")) #t]
    [(member head '("python" "python3"))
     (let scan ([ts rest])
       (cond
         [(null? ts) #f]
         [(member (car ts) '("pytest" "py.test" "unittest")) #t]
         [(and (equal? (car ts) "-m")
               (not (null? (cdr ts)))
               (member (cadr ts) '("pytest" "unittest")))
          #t]
         [else (scan (cdr ts))]))]
    [else #f]))

;; Read-only commands whose gate-named ARGUMENTS are files being inspected,
;; not gate launches: `grep error gate.log &` or `tail -f gate.log &`
;; stay allowed.
(define read-only-file-verbs
  '("grep" "cat"
           "tail"
           "head"
           "ls"
           "wc"
           "rg"
           "awk"
           "find"
           "stat"
           "file"
           "less"
           "more"
           "diff"
           "du"
           "strings"))

(define (gate-like-command? seg)
  (let loop ([text (whitespace-flat (command-core seg))]
             [depth 3])
    (define toks
      (for/list ([tok (in-list (string-split text))]
                 #:when (> (string-length (strip-quote-chars tok)) 0))
        (strip-quote-chars tok)))
    (and (not (null? toks))
         (> depth 0)
         (not (member (car toks) read-only-file-verbs))
         (or (for/or ([tok (in-list toks)])
               (gate-like-name? tok))
             (gate-runner-form? toks)
             (and (member (car toks) launch-wrapper-verbs)
                  (loop (string-join (cdr toks) " ") (sub1 depth)))))))

;; Classification of one detached segment: the underlying write evidence
;; when the segment mutates, 'background-gate-launch when it starts
;; unowned gate/verification work, #f when it may run detached.
(define (background-segment-reason seg)
  (define trimmed (string-trim seg))
  (and (> (string-length trimmed) 0)
       (or (core-segment-reason trimmed) (and (gate-like-command? trimmed) 'background-gate-launch))))

;; Mutation evidence anywhere in `text`'s segments, plus detached-segment
;; classification (v1.00.24 W3): a segment terminated by a single `&` runs
;; after the tool result is produced.
(define dynamic-command-position-rx #px"^(?:\\$\\(|`)")

(define (dynamic-command-position-reason text)
  (for/or ([seg+op (in-list (annotated-segments text))])
    (define core (command-core (whitespace-flat (string-trim (car seg+op)))))
    (and (regexp-match? dynamic-command-position-rx core) 'dynamic-command-name)))

(define (segment-mutation-reason text)
  (for/or ([seg+op (in-list (annotated-segments text))])
    (or (core-segment-reason (car seg+op))
        (and (equal? (cadr seg+op) "&") (background-segment-reason (car seg+op))))))

;; Recursively scan nested bodies (bounded depth 6) for mutation evidence.
(define (nested-mutation-reason text [depth 6])
  (and (> depth 0)
       (or (segment-mutation-reason text)
           (for/or ([body (in-list (append (substitution-bodies text)
                                           (backtick-bodies text)
                                           (process-substitution-bodies text)
                                           (loop-bodies text)))])
             (nested-mutation-reason body (sub1 depth))))))

;; Named rejection reason (BUG-0054 action 5): 'none when clean; otherwise a
;; pattern string or evidence symbol naming the actual destructive token.
;; (v1.00.24 W3) The pattern phase matches a trimmed, whitespace-collapsed,
;; wrapper-stripped view so leading spaces/tabs/grouping cannot dodge the
;; `^`-anchored patterns.
(define (destructive-reason command)
  (define lower (string-downcase (command-core (whitespace-flat (string-trim command)))))
  (define pattern-hit
    (for/or ([pattern (in-list destructive-patterns)])
      (and (regexp-match? pattern lower) pattern)))
  (cond
    [pattern-hit (format "~a" pattern-hit)]
    [(dynamic-command-position-reason command)
     =>
     values]
    [(nested-mutation-reason command)
     =>
     values]
    [else 'none]))

;; Actionable counterpart to destructive-reason. The stable reason remains
;; compatible with existing policy code, while execution surfaces can explain
;; the exact segment and redirect target that caused a rejection.
(define (destructive-diagnostic command)
  (define reason (destructive-reason command))
  (and (not (eq? reason 'none))
       (let* ([trigger (or (for/or ([seg+op (in-list (annotated-segments command))])
                             (define segment (string-trim (car seg+op)))
                             (define segment-reason
                               (or (core-segment-reason segment)
                                   (and (equal? (cadr seg+op) "&")
                                        (background-segment-reason segment))))
                             (and segment-reason (cons segment segment-reason)))
                           (cons (string-trim command) reason))]
              [segment (car trigger)]
              [segment-reason (cdr trigger)]
              [target (and (eq? segment-reason 'redirection) (forbidden-redirection-target segment))])
         (hasheq 'reason segment-reason 'segment segment 'target target))))

(define (destructive-diagnostic-message command [include-recommendation? #t])
  (define diagnostic (destructive-diagnostic command))
  (define base
    (if diagnostic
        (format "reason=~a~a; segment=~a"
                (hash-ref diagnostic 'reason)
                (let ([target (hash-ref diagnostic 'target #f)])
                  (if target
                      (format "; target=~a" target)
                      ""))
                (hash-ref diagnostic 'segment))
        "reason=none"))
  ;; W3: advisory only — append a pure recommendation string to the existing
  ;; diagnostic; the refusal decision is untouched. Callers that compose the
  ;; recommendation themselves (main bash.rkt) pass #f to avoid duplication.
  (define recommendation
    (native-tool-recommendation (and diagnostic (hash-ref diagnostic 'reason)) command))
  (if (and diagnostic include-recommendation? (not (string=? recommendation "")))
      (string-append base "\n" recommendation)
      base))

;; Check if a command is destructive: top-level pattern list OR mutation
;; evidence anywhere in nested substitution/loop bodies. Neutral control
;; syntax alone (substitution, loops, pgrep/ps/sleep/tail, &&/||) is clean.
(define (destructive-command? command)
  (not (eq? (destructive-reason command) 'none)))

;; ── High-risk patterns (RA-1b, v0.24.7) ──
;; Subset of destructive-patterns that are especially dangerous.
;; When in warn-only mode, these get a stronger notice in tool output.
(define high-risk-patterns
  (list #rx"^rm[ ]+-rf[ ]+" ;; rm -rf
        #rx"^rm[ ]+-fr[ ]+" ;; rm -fr
        #rx"^rm[ ]+.*-[a-zA-Z]*r.*-[a-zA-Z]*f" ;; rm with -r and -f
        #rx"^mkfs[.]" ;; mkfs.*
        #rx"^dd[ ]+.*of=/dev/" ;; dd of=/dev/
        #rx"^format[ ]+[A-Za-z]:" ;; Windows format
        #rx">[ ]*/etc/passwd" ;; passwd overwrite
        #rx">[ ]*/etc/shadow")) ;; shadow overwrite

;; Check if a command matches any high-risk pattern.
(define (high-risk-command? command)
  (define lower (string-downcase command))
  (for/or ([pattern (in-list high-risk-patterns)])
    (regexp-match? pattern lower)))

;; Structured classifier source-of-truth helper for user-visible warnings.
;; BUG-0054: command-substitution findings are telemetry here, not blocks.
(define (structured-destructive-command? command)
  (define findings (classify-shell-risks (tokenize-shell-command command)))
  (for/or ([f (in-list findings)])
    (member (shell-risk-finding-type f)
            '(destructive high-risk windows-destructive network-pipe eval exec))))

;; SEC-1 (v0.99.76 W1): fail-closed structured check — any CRITICAL-severity
;; finding blocks execution. Used by the worker (which has no interactive
;; approval channel) to catch obfuscated commands the regex blocklist misses.
;; BUG-0054: a bare command-substitution finding is no longer critical by
;; itself; the regex/evidence scanners above decide whether the nested body
;; actually mutates.
(define (structured-critical-command? command)
  (define findings (classify-shell-risks (tokenize-shell-command command)))
  (for/or ([f (in-list findings)])
    (and (eq? (shell-risk-finding-severity f) 'critical)
         (not (eq? (shell-risk-finding-type f) 'command-substitution)))))

;; BUG-0066 (v1.00.29 W1): process-kill guard. Killing by name or by an
;; unpinned pattern is the one command class that can kill the agent host
;; itself (the v1.00.28 W0 crash: `kill $(pgrep -x racket)` matched q's own
;; Racket VM). Refuse every high/critical process-kill finding; the safe
;; alternative is killing a recorded PID (pidfile, or the PID captured at
;; spawn time), never a pattern matched at kill time.
(define (process-kill-findings command)
  (for/list ([f (in-list (classify-shell-risks (tokenize-shell-command command)))]
             #:when (eq? (shell-risk-finding-type f) 'process-kill))
    f))

(define (process-kill-refusal? command)
  (for/or ([f (in-list (process-kill-findings command))])
    (memq (shell-risk-finding-severity f) '(high critical))))

(define (process-kill-diagnostic command)
  (define findings (process-kill-findings command))
  (define worst
    (for/fold ([acc "high"]) ([f (in-list findings)])
      (if (eq? (shell-risk-finding-severity f) 'critical) "critical" acc)))
  (define reason
    (cond
      [(for/or ([f (in-list findings)])
         (regexp-match? #rx"self-match" (shell-risk-finding-message f)))
       "matches the running agent's own process (self-match)"]
      [else "kills by name or unpinned pattern rather than a recorded PID"]))
  (define recommendation (native-tool-recommendation 'process-kill command))
  (string-append
   (format
    "Refused: destructive process command (~a risk) — ~a.\n\
            Kill by a recorded PID instead: save the PID at spawn time \
            (e.g. `echo $! > pidfile`), then `kill \"$(cat pidfile)\"`.\n\
            Command: ~a"
    worst
    reason
    command)
   (if (string=? recommendation "")
       ""
       (string-append "\n" recommendation))))
