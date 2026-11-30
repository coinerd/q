#lang racket/base

;; @speed slow
;; @suite workflows
;; @timeout 600

;; tests/test-compiled-root-workflow.rkt — this campaign's W1
;;
;; Workflow/action ↔ script invocation contract for the compiled-root
;; producer (register F1).
;;
;; The v1.00.30 W4 lane declared
;;   racket scripts/ci/compiled-root.rkt build --out … --checkout … --trusted-label …
;; while the CLI accepted no `--out` at all: it died with
;; `compiled-root: unknown switch: --out` (exit 1), the producer job failed
;; and the lane could never activate — yet `tests/test-compiled-root-workflow`
;; style substring assertions stayed green because they only looked for the
;; *string* of the invocation.
;;
;; This test closes that hole by EXTRACTING the declaration from the action
;; file and EXECUTING it verbatim against a scratch checkout. Nothing here
;; restates the flags by hand, so the declaration and the execution cannot
;; drift apart: change the action line and the executed command changes with
;; it. It also asserts the two failure shapes a substring check cannot see —
;; an unknown switch and a missing argument — so the red-first evidence that
;; the pre-fix CLI produced is retained as an executable expectation.

(require racket/file
         racket/format
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../scripts/ci/invocation-contract.rkt"
         "../ci/prepared-environment/compiled-root.rkt"
         "../ci/prepared-environment/compiled-root-manifest.rkt"
         (submod "../ci/prepared-environment/compiled-root.rkt" test-helpers))

;; Nested git commands must not inherit the caller's git plumbing. A git hook
;; (this repository's pre-commit hook, for instance) exports GIT_DIR/GIT_INDEX_FILE,
;; and `git -C <scratch fixture> init` then acts on the HOOK's repository: the
;; fixture's `git init` re-initialised the canonical checkout as bare once
;; (artifacts/wave-delivery-integrity/<campaign>-w1/raw/hook-env-incident.txt), which
;; is why tests/test-compiled-root.rkt carries the same guard. It is applied to the
;; whole test rather than to the fixture alone because the producer shells out to
;; git as well (checkout cleanliness) and would inherit the same environment.
(define (git-plumbing-free-env)
  (define src (current-environment-variables))
  (define dst (make-environment-variables))
  (for ([name (in-list (environment-variables-names src))])
    (environment-variables-set! dst name (environment-variables-ref src name)))
  (for ([name (in-list '(#"GIT_DIR" #"GIT_INDEX_FILE"
                                    #"GIT_WORK_TREE"
                                    #"GIT_OBJECT_DIRECTORY"
                                    #"GIT_COMMON_DIR"
                                    #"GIT_PREFIX"
                                    #"GIT_ALTERNATE_OBJECT_DIRECTORIES"))])
    (environment-variables-set! dst name #f))
  dst)

(current-environment-variables (git-plumbing-free-env))

(define-runtime-path action-yml "../.github/actions/prepare-racket-environment/action.yml")
;; Repo root derived from this file's own location rather than from the
;; process cwd: `raco test` does not guarantee the cwd is the repo root, and
;; a contract test that silently checked the wrong directory would be worse
;; than no test.
(define repo-root (simplify-path (build-path (path-only action-yml) ".." ".." "..")))
(define producer-cli (build-path repo-root "scripts" "ci" "compiled-root.rkt"))

(define (run-producer #:cwd [cwd repo-root] . args)
  ;; Capture stdout+stderr together: an unknown switch is reported on
  ;; stderr and must be visible in the assertion, not swallowed.
  (define out (open-output-string))
  (define code
    (parameterize ([current-output-port out]
                   [current-error-port out]
                   [current-directory cwd])
      (apply system*/exit-code (find-executable-path "racket") (path->string producer-cli) args)))
  (values code (get-output-string out)))

;; ------------------------------------------------------------------ fixture

(define tmp-base (make-temporary-file "qcw-contract~a" 'directory))

(define (make-checkout! name)
  (define dir (build-path tmp-base name))
  (define module-dir (build-path dir "marker"))
  (make-directory* module-dir)
  (define (write-module! fname body)
    (call-with-output-file (build-path module-dir fname)
                           #:exists 'replace
                           (lambda (o) (display body o))))
  ;; Two modules, one requiring the other, so "derive the module list from
  ;; the checkout" is exercised rather than trivially satisfied.
  (write-module! "second.rkt" "#lang racket/base\n(provide second-value)\n(define second-value 41)\n")
  (write-module! "compiled-root-marker.rkt"
                 (string-append "#lang racket/base\n"
                                "(require \"second.rkt\")\n"
                                "(provide marker-result)\n"
                                "(define marker-result (add1 second-value))\n"))
  ;; A deliberately NON-module .rkt input, exactly like this repository's test
  ;; fixtures do not compile it: `raco make` dies with "expected a `module`
  ;; declaration", which killed the first real whole-checkout run of this mode
  ;; (tests/metadata-discovery/fixture/tests/alpha-test.rkt). The producer must
  ;; recognise it, skip it, and say so.
  (call-with-output-file (build-path dir "marker" "not-a-module.rkt")
                         #:exists 'replace
                         (lambda (o) (display "(module+ test (void))\n" o)))
  (define (git . args)
    (unless (zero?
             (apply system*/exit-code (find-executable-path "git") "-C" (path->string dir) args))
      (error 'fixture "git ~a failed" args)))
  (git "init" "-q")
  (git "config" "user.email" "ci@example.invalid")
  (git "config" "user.name" "CI Fixture")
  (git "add" ".")
  (git "commit" "-q" "-m" "fixture")
  dir)

(module+ test
  ;; ------------------------------------------------- the declared invocation

  (define declaration
    (for/first ([i (in-list (extract-declared-invocations action-yml))]
                #:when (equal? (hash-ref i 'target) "scripts/ci/compiled-root.rkt"))
      i))

  (test-case "the action declares exactly one compiled-root producer invocation"
    (check-true (hash? declaration))
    (check-equal? (length (for/list ([i (in-list (extract-declared-invocations action-yml))]
                                     #:when (equal? (hash-ref i 'target)
                                                    "scripts/ci/compiled-root.rkt"))
                            i))
                  1)
    (check-equal? (hash-ref declaration 'tool) "racket")
    (check-equal? (hash-ref declaration 'kind) "script"))

  (test-case "the declared flags are the CLI's own option set (this is what F1 broke)"
    ;; Red-first retention: before this wave the CLI's option set had no
    ;; `--out`, so this assertion is exactly the one F1 failed. It is a
    ;; statement about the SCRIPT, not about the action file.
    (define-values (switches declared?) (script-option-set producer-cli))
    (check-true declared?)
    (check-true (and (member "--out" switches) #t))
    (check-true (and (member "--checkout" switches) #t))
    (check-true (and (member "--trusted-label" switches) #t))
    (for ([f (in-list (hash-ref declaration 'flags))])
      (check-true (and (member f switches) #t) (format "declared flag ~a is not a CLI option" f))))

  (test-case "the invocation contract resolves the producer declaration"
    ;; Resolve against the repo root explicitly: the process cwd under
    ;; `raco test` is not guaranteed to be the repo root, and resolving
    ;; against the wrong directory reports `missing-target` for a declaration
    ;; that is actually fine.
    (define result (check-invocation declaration repo-root))
    (check-equal? (hash-ref result 'status) "ok")
    ;; The declaration must be verified against the target's own option set
    ;; (the strong tier), not merely against flag-looking literals: the weak
    ;; tier is what let F1's `--out` through unnoticed.
    (check-equal? (hash-ref result 'tier) "option-set"))

  ;; ---------------------------------------------- executing the declaration

  (define checkout (make-checkout! "producer-checkout"))
  (define stage (build-path tmp-base "stage"))
  (define published (build-path stage "q-compiled" "trusted-root"))

  (define (substitute token)
    ;; Only the two variables the declaration carries are bound here: the
    ;; command itself stays exactly as declared.
    (cond
      [(string=? token "$PWD") (path->string checkout)]
      [(string-prefix? token "$stage")
       (string-append (path->string stage) (substring token (string-length "$stage")))]
      [else token]))

  (test-case "the exact declared producer invocation executes and publishes a trusted root"
    ;; argv[0] is the declared target. The CLI this test runs IS that
    ;; script, so executing the tail honours the declaration exactly: the
    ;; flags below come from the action file, not from this test.
    (define argv (map substitute (hash-ref declaration 'argv)))
    (check-equal? (first argv) "scripts/ci/compiled-root.rkt")
    (define-values (code transcript) (apply run-producer (drop argv 1)))
    (check-equal? code 0 transcript)
    (check-true (file-exists? (build-path published "manifest.rktd"))
                (format "no published manifest at ~a" published))
    (define m (load-compiled-root-manifest published))
    (check-equal? (hash-ref m 'schema) manifest-schema)
    (check-equal? (hash-ref (hash-ref m 'producer) 'label) "q-trusted-producer")
    (check-true (hash-ref (hash-ref m 'producer) 'trusted))
    ;; The whole checkout was derived, not a hand-written module list.
    (check-equal? (length (hash-ref m 'sources)) 2)
    ;; The non-module fixture is recognised as a non-compilation input and left
    ;; out instead of failing the lane (real-tree defect found by this wave's
    ;; first whole-checkout run; regression-guarded here).
    (check-true (regexp-match? #px"non-module .rkt input\\(s\\) skipped" transcript) transcript)
    (for ([entry (in-list (hash-ref m 'sources))])
      (check-false (string-contains? (hash-ref entry 'path) "not-a-module.rkt")
                   "a non-module fixture must not be published as a compiled module"))
    ;; `#px`, not `#rx`: Racket's byte regexps silently ignore counted
    ;; repetitions, so `#rx"^[0-9a-f]{64}$"` matches nothing and this
    ;; assertion would have passed vacuously (it did, in the first run).
    (check-true (regexp-match? #px"^[0-9a-f]{64}$" (hash-ref (hash-ref m 'payload) 'digest))
                (format "payload digest: ~s" (hash-ref (hash-ref m 'payload) 'digest))))

  (test-case "the published root is read-only (immutability preserved)"
    (check-true (directory-exists? published))
    (for ([f (in-list (directory-list published))])
      (check-false (member 'write (file-or-directory-permissions (build-path published f))))
      (void)))

  (test-case "the staging tree is not left behind in the published artifact"
    ;; Publication is an atomic rename of a staging directory created next
    ;; to the root; a failed build must not leave it in the artifact.
    (define leftovers
      (for/list ([f (in-list (directory-list (build-path stage "q-compiled")))]
                 #:when (regexp-match? #rx"^compiled-root-stage" (path->string f)))
        f))
    (check-equal? leftovers '()))

  (test-case "the wave's own tooling contains no silently-inert matchers"
    ;; Both footguns below were found in this wave's own first draft, and
    ;; both failed *silently*: `file->list` raises on a `#lang` line (the
    ;; handler swallowed it, so the extractor honestly reported "no
    ;; declarations" while the strong verification tier verified nothing),
    ;; and `#rx` byte regexps ignore counted repetitions (so
    ;; `#rx"^[0-9a-f]{64}$"` never matches, making the digest assertion
    ;; vacuous). A contract tool that quietly checks nothing is worse than no
    ;; tool, so both shapes are forbidden mechanically rather than by memory.
    (for ([rel (in-list '("scripts/ci/invocation-contract.rkt" "scripts/ci/compiled-root.rkt"))])
      (define text (file->string (build-path repo-root rel)))
      (check-false (regexp-match? #px"#rx\"[^\"]*\\{[0-9]" text)
                   (format "~a: counted repetition inside a byte regexp (#rx)" rel))
      (check-false (regexp-match? #px"[( ]file->list[ )]" text)
                   (format "~a: reads forms with file->list (raises on #lang)" rel))))

  ;; ---------------------------------------------------- fail-closed shapes

  (test-case "an unknown switch fails (the pre-fix F1 shape, retained)"
    ;; `--outdir` is not a CLI option: this is the same failure class the
    ;; pre-fix CLI produced for `--out`, and the reason the substring
    ;; assertion could not see it.
    (define-values (code transcript)
      (run-producer "build"
                    "--outdir"
                    (path->string published)
                    "--checkout"
                    (path->string checkout)
                    "--trusted-label"
                    "q-trusted-producer"))
    (check-not-equal? code 0)
    (check-true (regexp-match? #rx"unknown switch" transcript) transcript))

  (test-case "a missing required argument fails"
    (define-values (code transcript)
      (run-producer "build" "--out" (path->string (build-path tmp-base "nowhere"))))
    (check-not-equal? code 0)
    (check-true (regexp-match? #rx"missing required option --checkout" transcript) transcript))

  (test-case "conflicting modes fail closed rather than guessing"
    (define-values (code transcript)
      (run-producer "build"
                    "--out"
                    (path->string (build-path tmp-base "conflict"))
                    "--checkout"
                    (path->string checkout)
                    "--module"
                    "marker/second.rkt"))
    (check-not-equal? code 0)
    (check-true (regexp-match? #rx"cannot be combined with --out" transcript) transcript))

  (test-case "the per-module contract still works unchanged"
    ;; The whole-checkout mode must not replace the documented per-module
    ;; build: existing callers keep working.
    (define single-stage (build-path tmp-base "per-module-stage"))
    (define single-final (build-path tmp-base "per-module-root"))
    (define-values (code transcript)
      (run-producer "build"
                    "--checkout"
                    (path->string checkout)
                    "--module"
                    "marker/second.rkt"
                    "--final-dir"
                    (path->string single-final)
                    "--staging-dir"
                    (path->string single-stage)
                    "--label"
                    "per-module-producer"))
    (check-equal? code 0 transcript)
    (define m (load-compiled-root-manifest single-final))
    (check-equal? (hash-ref (hash-ref m 'producer) 'label) "per-module-producer")))

;; ---------------------------------------------------------------------------
;; Execute the actual CI resolve block with a previously valid flags file.
(module+ test
  (test-case "failed CI resolution does not pass stale flags to launch"
    (define workflow (file->string (build-path repo-root ".github" "workflows" "ci.yml")))
    (define match-block
      (regexp-match
       #px"(?s:      - name: Resolve the verified compiled root \\(W4 activation\\)\n(.*?)      - name:)"
       workflow))
    (check-not-false match-block)
    (define step (cadr match-block))
    (check-true (string-contains? step "continue-on-error: true"))
    (check-true (string-contains? step "shell: bash"))
    ;; W1a round 2 (smoke-7, run 41985193945): the resolve invocation must
    ;; bind the job-local install map under RUNNER_TEMP, and must NOT
    ;; pre-create it (build-install-map! materializes the directory itself).
    (check-true
     (string-contains? step "--install-map-dir \"$RUNNER_TEMP/compiled-root-install-map\"")
     "the resolve invocation must activate the job-local install map (two verified map roots)")
    (check-false (string-contains? step "mkdir -p \"$RUNNER_TEMP/compiled-root-install-map\"")
                 "resolve self-creates the install map (no redundant workflow mkdir)")
    (define run-match (regexp-match #px"(?s:        run: \\|\n(.*))" step))
    (check-not-false run-match)
    (define script (string-replace (cadr run-match) "${{ matrix.shard }}" "0"))
    (check-false (string-contains? script "${{"))
    (define runner (make-temporary-file "ci-dataflow~a" 'directory))
    (define flags (build-path runner "compiled-root-map" "shard-0.rktd"))
    (make-directory* (path-only flags))
    (define cli (build-path repo-root "ci" "prepared-environment" "compiled-root.rkt"))
    (define racket-bin (find-executable-path "racket"))
    (define bash (find-executable-path "bash"))
    (check-not-false bash)
    (define output (build-path runner "github-output"))
    (define log (build-path runner "log"))
    (define env (git-plumbing-free-env))
    (environment-variables-set! env #"RUNNER_TEMP" (path->bytes runner))
    (environment-variables-set! env #"GITHUB_OUTPUT" (path->bytes output))
    (environment-variables-set! env #"VERIFIED_ROOT" (path->bytes (build-path runner "missing-root")))
    (environment-variables-set! env #"Q_CI_COMPILED_ROOT" #"auto")
    (call-with-output-file output void #:exists 'truncate)
    (make-file-or-directory-link (build-path repo-root "ci") (build-path checkout "ci"))
    (define (run cwd exe . args)
      (call-with-output-file log
                             #:exists 'append
                             (lambda (out)
                               (parameterize ([current-directory cwd]
                                              [current-environment-variables env]
                                              [current-output-port out]
                                              [current-error-port out])
                                 (apply system*/exit-code exe args)))))
    ;; Seed using the same extracted CI resolve block, not a parallel CLI spelling.
    (environment-variables-set! env #"VERIFIED_ROOT" (path->bytes published))
    (check-equal? (run checkout bash "--noprofile" "--norc" "-e" "-o" "pipefail" "-c" script)
                  0
                  (file->string log))
    (check-equal? (car (file->value flags)) 'compiled-root-flags)
    ;; W1a round 2: the payload the shard launcher consumes must carry BOTH
    ;; verified maps in the -e bootstrap the child actually executes —
    ;; checkout map FIRST, then the job-local install map. (Local index
    ;; helper: the module-level string-index-of is defined later in this
    ;; file's body and is not yet initialized inside this early test-case.)
    (define (boot-index needle)
      (let loop ([i 0])
        (cond
          [(> (+ i (string-length needle)) (string-length boot-text)) -1]
          [(equal? (substring boot-text i (+ i (string-length needle))) needle) i]
          [else (loop (add1 i))])))
    (define boot-text (cadr (list-ref (file->value flags) 4)))
    (define boot-map-at (boot-index (path->string (build-path runner "compiled-root-map"))))
    (define boot-install-at
      (boot-index (path->string (build-path runner "compiled-root-install-map"))))
    (check-true (>= boot-map-at 0) "child flags must carry the checkout map")
    (check-true (>= boot-install-at 0) "child flags must carry the job-local install map")
    (check-true (< boot-map-at boot-install-at) "map-first order must hold in the child flags")
    (define stale-bytes (file->bytes flags))
    (call-with-output-file output void #:exists 'truncate)
    (environment-variables-set! env #"VERIFIED_ROOT" (path->bytes (build-path runner "missing-root")))
    (define code (run checkout bash "--noprofile" "--norc" "-e" "-o" "pipefail" "-c" script))
    (check-not-equal? code 0 (file->string log))
    (define outputs (file->string output))
    (check-false (regexp-match? #px"(?m:^flags-file=)" outputs))
    ;; Pin the entire gate condition and command in the same step. The small
    ;; scheduler below models Actions' default success() behavior; it does not
    ;; evaluate GitHub expressions or run an Actions runner.
    (define gate-match
      (regexp-match
       #px"(?m:^      - name: Compile gate \\(one bounded eager compile\\)\n        if: ([^\n]+)\n        run: ([^\n]+)\n)"
       workflow))
    (check-not-false gate-match)
    (check-equal?
     (cadr gate-match)
     "steps.setup.outputs.prepared-env-result != 'success' || steps.compiled-root.outcome == 'failure' || env.COMPILED_ROOT != 'auto'")
    (define gate-command (caddr gate-match))
    (check-equal? gate-command "raco make main.rkt")
    (define shard-match
      (regexp-match #px"(?s:      - name: Run test shard [^\n]*\n(.*?)        run: \\|\n)" workflow))
    (check-not-false shard-match)
    (check-false (regexp-match? #px"(?m:^        if:)" (cadr shard-match))
                 "shard relies on the default success() condition")
    ;; In the pinned condition, failure makes the middle disjunct true even
    ;; with a successful setup and auto mode. Exercise the extracted command
    ;; against current source, first broken and then compilable.
    (define resolve-outcome (if (zero? code) "success" "failure"))
    (define gate-selected? (equal? resolve-outcome "failure"))
    (check-true gate-selected?)
    (define main (build-path checkout "main.rkt"))
    (define (write-main text)
      (call-with-output-file main #:exists 'truncate (lambda (out) (display text out))))
    (write-main "#lang racket/base\n(this-is-not-bound)\n")
    (define failed-gate-code
      (if gate-selected?
          (run checkout bash "--noprofile" "--norc" "-e" "-c" gate-command)
          0))
    (check-not-equal? failed-gate-code 0 (file->string log))
    (define blocked-marker (build-path runner "blocked-launch"))
    (when (zero? failed-gate-code)
      (run checkout
           racket-bin
           (path->string cli)
           "launch"
           "--flags-file"
           ""
           "--telemetry-file"
           (path->string (build-path runner "blocked.rktd"))
           "--"
           (path->string racket-bin)
           "-e"
           (format "(call-with-output-file ~s void)" (path->string blocked-marker))))
    (check-false (file-exists? blocked-marker) "modeled default success() blocks launch")
    (write-main "#lang racket/base\n(provide answer)\n(define answer 42)\n")
    (define gate-code (run checkout bash "--noprofile" "--norc" "-e" "-c" gate-command))
    (check-equal? gate-code 0 (file->string log))
    (check-true (file-exists? (build-path checkout "compiled" "main_rkt.zo")))
    (check-true
     (string-contains? workflow "COMPILED_ROOT_FLAGS: ${{ steps.compiled-root.outputs.flags-file }}"))
    (check-true (string-contains? workflow "--flags-file \"$COMPILED_ROOT_FLAGS\""))
    ;; Actions supplies an empty value for the absent output. Exercise that
    ;; exact value with the real launcher, not the stale on-disk path.
    (define supplied
      (or (and (regexp-match #px"(?m:^flags-file=(.*)$)" outputs)
               (cadr (regexp-match #px"(?m:^flags-file=(.*)$)" outputs)))
          ""))
    (check-equal? supplied "")
    ;; Recreate the valid stale file even if resolve deleted it, modeling an
    ;; unlink failure; output gating must not depend on file absence.
    (call-with-output-file flags #:exists 'truncate (lambda (out) (write-bytes stale-bytes out)))
    (define tel (build-path runner "launch.rktd"))
    (define marker (build-path runner "child-ran"))
    (define child-expr
      (format
       (string-append
        "(begin (call-with-output-file ~s (lambda (o) (write (list "
        "(map (lambda (p) (if (path? p) (path->string p) p)) "
        "(current-compiled-file-roots)) (getenv \"Q_COMPILED_ROOT_FLAGS_FILE\")) o))) (exit 23))")
       (path->string marker)))
    (check-equal? (if (zero? gate-code)
                      (run checkout
                           racket-bin
                           (path->string cli)
                           "launch"
                           "--flags-file"
                           supplied
                           "--telemetry-file"
                           (path->string tel)
                           "--"
                           (path->string racket-bin)
                           "-e"
                           child-expr)
                      gate-code)
                  23
                  (file->string log))
    (define child-state (file->value marker))
    (check-false (member (list-ref (file->value flags) 2) (car child-state)))
    (check-false (cadr child-state))
    (define telemetry (file->value tel))
    (check-equal? (cdr (assq 'mode (cdr telemetry))) "no-flags-current-source")
    (check-equal? (cdr (assq 'exit-code (cdr telemetry))) 23)
    (check-equal? (cdr (assq 'root-hits (cdr telemetry))) 0)
    (check-equal? (file->bytes flags) stale-bytes)))

;; ---------------------------------------------------------------------------
;; v1.00.30 W4 guarded compiled-root activation (issue #9690), repaired by
;; the current campaign's W7.
;;
;; The blocked W4 wave carried these proofs and they are preserved verbatim
;; (path-adapated to the invocation the W1 contract pinned: the whole-checkout
;; root is published inside the already-contracted q-compiled/ prefix):
;; override precedence, fail-closed resolution, TOCTOU/current-load hygiene,
;; source byte counts, link/collection identity, and the lane's workflow-text
;; contract.

(define ci-yml (build-path repo-root ".github" "workflows" "ci.yml"))
(define prepare-action-yml action-yml)
(define restore-action-yml
  (build-path repo-root ".github" "actions" "restore-racket-environment" "action.yml"))
(define setup-racket-yml (build-path repo-root ".github" "actions" "setup-racket" "action.yml"))

(define (file-string path)
  (file->string path))

(define (string-index-of haystack needle)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length needle)) (string-length haystack)) -1]
      [(equal? (substring haystack i (+ i (string-length needle))) needle) i]
      [else (loop (add1 i))])))

;; ----------------------------------------------------- switch precedence

;; The activation switch is evaluated exactly as the ci.yml env expression
;; evaluates it: the global emergency switch RACKET_PREPARED_ARTIFACT=off
;; wins unconditionally; the dedicated lane switch RACKET_COMPILED_ROOT must
;; be explicitly 'on'; the producer must have succeeded in the same run; and
;; workflow_dispatch (version override) keeps the lane off. Windows/macOS/
;; cross-version lanes never opt in because the lane lives only on the ubuntu
;; fast shards.
(for ([row (in-list (list ; global off wins over every other combination
                     (list "off" "on" "success" "push" 'off)
                     (list "off" "on" "success" "workflow_dispatch" 'off)
                     (list "off" "off" "success" "push" 'off)
                     (list "off" "" "failure" "push" 'off)
                     ; lane switch off/absent keeps the lane off
                     (list "on" "off" "success" "push" 'off)
                     (list "on" "" "success" "push" 'off)
                     ; producer must have succeeded in THIS run
                     (list "on" "on" "failure" "push" 'off)
                     (list "on" "on" "skipped" "push" 'off)
                     (list "on" "on" "unknown" "push" 'off)
                     ; workflow_dispatch version override keeps it off
                     (list "on" "on" "success" "workflow_dispatch" 'off)
                     ; the one activation combination
                     (list "on" "on" "success" "push" 'auto)))]
      #:when #t)
  (define-values (global lane producer event expected) (apply values row))
  (check-equal?
   (compiled-root-activation-mode #:global-prepared-artifact global
                                  #:lane-switch lane
                                  #:producer-result producer
                                  #:event-name event)
   expected
   (format "precedence: global=~a lane=~a producer=~a event=~a" global lane producer event)))

;; ------------------------------------------------- TOCTOU guard keying

;; W3 review deferral: current-load may deliver an unresolved path while the
;; guard keyed only the symlink-resolved form (symlinked checkouts, macOS
;; /tmp). Both forms must be present in the key set.
(define (keys-of p)
  (compiled-root-load-keys p))

(check-equal? (length (keys-of "/some/checkout/main.rkt")) 2)
(check-true (boolean? (and (member "/some/checkout/main.rkt" (keys-of "/some/checkout/main.rkt")) #t))
            "unresolved form present")
(check-true (boolean? (and (member "/some/checkout/./nested/../main.rkt"
                                   (keys-of "/some/checkout/./nested/../main.rkt"))
                           #t))
            "unresolved simplified form present")

;; --------------------------------------------------- source byte-count

;; W3 review deferral: sources[].bytes was shape-validated only; the resolver
;; must compare the CONSUMER's on-disk byte count at resolve time (identity is
;; proven by digests; the byte count is the on-disk-vs-published coherence
;; belt).
(define tmp-parent (make-temporary-file "cr-bytes~a" 'directory))
(define tmp-src (build-path tmp-parent "mod.rkt"))
(displayln "(module mod racket/base)" (open-output-file tmp-src #:exists 'replace))
(check-true (consumer-source-bytes-match? tmp-src (hash 'bytes (file-size tmp-src))))
(check-false (consumer-source-bytes-match? tmp-src (hash 'bytes (add1 (file-size tmp-src)))))
(check-true (consumer-source-bytes-match? tmp-src (hash))
            "entries without a bytes field stay digest-governed")

;; ----------------------------------------------- link/collection identity

;; The cached addon store is not automatically trusted for changed q sources:
;; the consumer must verify the q package link points at THIS checkout before
;; the restored store is consulted.
(define ci-checkout-path (string-append "/home" "/ci" "/checkout"))
(check-true (package-link-points-at-checkout? (format "Package: q [installed]\n  source: ~a\n"
                                                      ci-checkout-path)
                                              ci-checkout-path))
(check-false (package-link-points-at-checkout?
              "Package: q [installed]\n  source: /some/other/checkout\n"
              ci-checkout-path))
(check-false (package-link-points-at-checkout? "" ci-checkout-path)
             "missing package entry is a mismatch, never a silent pass")
(define x-repo-path (string-append "/x" "/q-repo"))
(check-true (package-link-points-at-checkout? (format "Package: q\n  source: ~a\n" x-repo-path)
                                              (string-append x-repo-path "/"))
            "trailing-slash checkout normalizes")

;; ------------------------------------------- fail-closed fallback path

;; An unresolvable root (reason != #t) must select exactly ONE eager fallback
;; compile of the CURRENT source and must NOT install a current-load wrapper
;; (producer-era code never executes; no guard is active because no root is
;; active). The fallback compiles a tiny module in a disposable checkout.
(define fallback-checkout (make-temporary-file "cr-fallback~a" 'directory))
(define fallback-mod (build-path fallback-checkout "tiny.rkt"))
(with-output-to-file fallback-mod
                     (lambda () (displayln "#lang racket/base (provide answer) (define answer 42)")))
(define unresolved-root (compiled-root #f #f #f fallback-checkout "fixture-missing-manifest"))
(check-false (eq? (compiled-root-reason unresolved-root) #t))
(define load-before (current-load))
(with-compiled-root unresolved-root fallback-checkout (list "tiny.rkt") (lambda () (void)))
(check-eq? (current-load) load-before "no current-load wrapper survives a failed resolution")
(check-equal? (compiled-root-telemetry-mechanism (telemetry-snapshot)) "eager-fallback(raco-make)")
(check-equal? (compiled-root-telemetry-fallbacks (telemetry-snapshot))
              1
              "exactly ONE eager fallback compile")

;; ------------------------ current-load restoration, success path

;; W3 review deferral (W4): with-compiled-root installs the TOCTOU wrapper for
;; a RESOLVED root. The wrapper must be active during the thunk
;; (dynamic-extent hygiene) but must NOT survive the call — otherwise every
;; later load on this thread pays guard overhead.
(define ok-manifest (hasheq 'sources '()))
(define ok-root-dir (make-temporary-file "cr-ok-root~a" 'directory))
(define ok-map-dir (make-temporary-file "cr-ok-map~a" 'directory))
(define ok-checkout (make-temporary-file "cr-ok-co~a" 'directory))
(define ok-root (compiled-root ok-manifest ok-root-dir ok-map-dir ok-checkout #t))
(check-eq? (compiled-root-reason ok-root) #t)
(define load-before-ok (current-load))
(define wrapper-during-thunk? #f)
(with-compiled-root ok-root
                    ok-checkout
                    '()
                    (lambda ()
                      (set! wrapper-during-thunk? (not (eq? (current-load) load-before-ok)))))
(check-true wrapper-during-thunk? "TOCTOU guard is active during the thunk")
(check-eq? (current-load) load-before-ok "current-load is restored after with-compiled-root returns")

;; ----------------------------------------------- workflow text contracts

;; Lane exclusivity: only ci.yml may reference the compiled-root switch.
(define workflows-dir (build-path repo-root ".github" "workflows"))
(define workflow-files
  (for/list ([p (in-list (directory-list workflows-dir))]
             #:when (string-suffix? (path->string p) ".yml"))
    (build-path workflows-dir p)))
(for ([wf (in-list workflow-files)]
      #:unless (equal? wf ci-yml))
  (check-false (string-contains? (file->string wf) "RACKET_COMPILED_ROOT")
               (format "~a must not reference the compiled-root pilot switch" wf))
  (check-false (string-contains? (file->string wf) "compiled-root-fast")
               (format "~a must not consume the compiled-root artifact" wf)))

;; ci.yml: the lane expression encodes the full precedence in order (global
;; off wins BEFORE the lane switch is even consulted).
(define ci-text (file->string ci-yml))
(check-true (string-contains? ci-text "COMPILED_ROOT:")
            "test shards carry the compiled-root lane switch")
(check-true (< (string-index-of ci-text "vars.RACKET_PREPARED_ARTIFACT != 'off'")
               (string-index-of ci-text "vars.RACKET_COMPILED_ROOT == 'on'"))
            "global rollback switch is evaluated before the lane switch")
(check-true (string-contains? ci-text "vars.RACKET_COMPILED_ROOT == 'on'")
            "the dedicated lane switch must be explicitly on")
(check-true (string-contains? ci-text "needs.fast-env.result == 'success'")
            "a same-run successful producer is required (SAME-RUN SAME-HEAD)")
(check-true (string-contains? ci-text "--trusted-label q-trusted-producer")
            "consumers accept only the trusted producer namespace")
(check-true (string-contains? ci-text "steps.setup.outputs.prepared-env-root")
            "the verified root directory comes from the guarded restore")
(check-true (string-contains? ci-text "$RUNNER_TEMP/compiled-root-map")
            "the per-consumer mapping lives outside the checkout")
(check-true (string-contains? ci-text "--flags-file")
            "the shard launches through the verified resolution flags")
(check-true (string-contains? ci-text "steps.compiled-root.outcome")
            "activation failure selects the one eager compile gate, never lazy amplification")

;; Producer: the SAME prepared artifact carries the compiled root inside the
;; already-contracted q-compiled/ prefix (this campaign's W1 invocation contract).
(define prepare-text (file->string prepare-action-yml))
(check-true (string-contains? prepare-text "'q-compiled/'")
            "the trusted root joins the q-compiled/ allowlist")
(check-true (string-contains? prepare-text "q-compiled/trusted-root")
            "the producer publishes inside the contracted q-compiled/ prefix")
(check-true (string-contains? prepare-text "scripts/ci/compiled-root.rkt build")
            "the producer builds through the reviewed CLI")
(check-true (string-contains? prepare-text "q-trusted-producer")
            "the producer label is the trusted namespace")

;; Consumer restore: the verified root directory is exposed read-only; nothing
;; is materialized back INTO the checkout.
(define restore-text (file->string restore-action-yml))
(check-true (string-contains? restore-text "compiled-root-dir")
            "restore exports the verified compiled-root directory")
(check-false (string-contains? restore-text "cp -a \"$ROOT/compiled-root")
             "the compiled root is never copied into the checkout (read-only mount)")

;; setup-racket: purge invariant + fixture exclusions preserved, and the
;; verified root path is forwarded to the job.
(define setup-text (file->string setup-racket-yml))
(check-true (string-contains? setup-text "prepared-env-root")
            "setup-racket forwards the verified root directory")
(check-true (string-contains? setup-text "./tests/metadata-discovery/fixture/*")
            "the BUG-0065 purge keeps its frozen fixture exclusions")
;; This campaign's W7: the resolution step consumes the restore action's output through
;; a hyphen-free shell variable; the step OUTPUT keeps the hyphenated name the
;; job-level resolution step reads.
(check-true
 (string-contains? setup-text
                   "PREPARED_ENV_ROOT: ${{ steps.prepared-env.outputs.compiled-root-dir }}")
 "the resolution step is bound to the restore action's compiled-root-dir output")
(check-true (string-contains? setup-text "prepared-env-root:")
            "setup-racket still exposes the verified root as a step output")

;; ---------------------------------------------------------------------------
;; This campaign's W7: the CLI `run` contract that the setup-racket pre-resolution step
;; declares. Independent review round 2 (finding 5) required committed coverage
;; for BOTH shapes: resolution-only (no --module) and module-bearing launch.

(module+ test
  (test-case "compiled-root run resolves and maps without a module (declared setup-racket step)"
    (define co (make-checkout! "run-no-module"))
    (define root (build-path tmp-base "run-no-module-root"))
    (define map (build-path tmp-base "run-no-module-map"))
    (define-values (bcode bout)
      (run-producer "build"
                    "--checkout"
                    (path->string co)
                    "--module"
                    "marker/compiled-root-marker.rkt"
                    "--final-dir"
                    (path->string root)
                    "--label"
                    "q-trusted-producer"))
    (check-equal? bcode 0 bout)
    (define-values (code transcript)
      (run-producer "run"
                    "--checkout"
                    (path->string co)
                    "--final-dir"
                    (path->string root)
                    "--map-dir"
                    (path->string map)
                    "--trusted-label"
                    "q-trusted-producer"))
    (check-equal? code 0 transcript)
    (check-true (regexp-match? #rx"verified root hit" transcript) transcript)
    (check-true (regexp-match? #rx"no --module to launch" transcript) transcript))

  (test-case "compiled-root run still launches a module through the verified root"
    (define co (make-checkout! "run-with-module"))
    (define root (build-path tmp-base "run-with-module-root"))
    (define map (build-path tmp-base "run-with-module-map"))
    (define-values (bcode bout)
      (run-producer "build"
                    "--checkout"
                    (path->string co)
                    "--module"
                    "marker/compiled-root-marker.rkt"
                    "--final-dir"
                    (path->string root)
                    "--label"
                    "q-trusted-producer"))
    (check-equal? bcode 0 bout)
    (define-values (code transcript)
      (run-producer "run"
                    "--checkout"
                    (path->string co)
                    "--final-dir"
                    (path->string root)
                    "--map-dir"
                    (path->string map)
                    "--trusted-label"
                    "q-trusted-producer"
                    "--module"
                    "marker/compiled-root-marker.rkt"))
    (check-equal? code 0 transcript)
    (check-true (regexp-match? #rx"verified root hit" transcript) transcript)))

;; ---------------------------------------------------------------------------
;; This campaign's W7 (round-3 review): the lane's shell/env plumbing must match the
;; mode vocabulary both CLIs implement.

;; Shell variable names may not contain hyphens: the setup-racket step consumes
;; a hyphen-free name (the hyphenated spelling parsed as `$prepared` under
;; `set -u`), and no step references the hyphenated form as a variable.
(check-true (string-contains? setup-text "PREPARED_ENV_ROOT:"))
(check-false (string-contains? setup-text "${prepared-env-root:"))
(check-false (string-contains? setup-text "$prepared-env-root"))

;; The lane expression publishes 'auto' and both CLIs must accept it: a
;; rejected 'auto' would fail the activated path closed.
(check-true (string-contains? ci-text "'auto'"))
(check-true (string-contains? (file->string (build-path repo-root "scripts" "ci" "compiled-root.rkt"))
                              "(auto verify resolve)"))
(check-true (string-contains?
             (file->string (build-path repo-root "ci" "prepared-environment" "compiled-root.rkt"))
             "(auto verify resolve)"))

;; The launcher only consults the resolved flags when the lane switch is
;; exported into its step environment.
(check-true (string-contains? ci-text "Q_CI_COMPILED_ROOT: ${{ env.COMPILED_ROOT }}"))

;; The verified root is never materialized into the checkout by the restore
;; loop, whatever the compiled-root mode is.
(check-true (string-contains? restore-text "trusted-root/*) continue"))

;; ---------------------------------------------------------------------------
;; This campaign's W7 (round-4 review): the W4 telemetry the frozen wave doc requires
;; (producer cost / restore cost / usable-root hit / bounded eager-fallback /
;; compiled-code source) must actually be emitted, and must not lie.

;; The record's compiled-code outcome must be computed from a variable
;; (`$code_outcome`), never a hard-coded eager-full-path literal in the
;; reporter invocation (the value is false on a verified root hit and after a
;; successful restore). (The literal may still appear in explanatory comments.)
(check-true (string-contains? ci-text "--compiled-code-outcome \"$code_outcome\""))

;; The root axis and the code axis are classified from what the job ran.
(check-true (string-contains? ci-text "root_outcome=\"verified-root-hit\""))
(check-true (string-contains? ci-text "root_outcome=\"eager-fallback\""))
(check-true (string-contains? ci-text "root_outcome=\"global-off\""))
(check-true (string-contains? ci-text "code_outcome=\"mounted-verified-root\""))
(check-true (string-contains? ci-text "code_outcome=\"bounded-eager-gate\""))
(check-true (string-contains? ci-text "code_outcome=\"eager-full-path\""))

;; Producer cost and the bounded fallback cost reach the record, and an
;; unobserved cost is omitted rather than invented.
(check-true (string-contains? ci-text "needs.fast-env.outputs.compiled-root-producer-seconds"))
(check-true (string-contains? ci-text "--compiled-root-producer-seconds"))
(check-true (string-contains? ci-text "--compiled-root-fallback-seconds"))

;; The one bounded eager compile runs for the off lane too (never lazy), and
;; its measured duration is the fallback cost.
(check-true
 (string-contains? ci-text "steps.compiled-root.outcome == 'failure' || env.COMPILED_ROOT != 'auto'"))
(check-true (string-contains? ci-text "steps.eager-gate.outputs.seconds"))

;; The launcher writes its usable-root telemetry, and the map is uploaded only
;; after the shard run so that telemetry is actually captured.
(check-true (string-contains? ci-text "--telemetry-file \"$RUNNER_TEMP/compiled-root-map/"))
;; `string-contains?` answers #t/#f here, so compare positions with a helper.
(define (index-of haystack needle)
  (let loop ([at 0])
    (cond
      [(> (+ at (string-length needle)) (string-length haystack)) #f]
      [(string=? (substring haystack at (+ at (string-length needle))) needle) at]
      [else (loop (add1 at))])))
(define upload-at (index-of ci-text "Upload compiled-root resolution telemetry"))
(define launch-at (index-of ci-text "compiled-root.rkt launch"))
(check-true (and upload-at launch-at (> upload-at launch-at))
            "the compiled-root telemetry upload happens after the shard launch")

;; Dataflow, not just presence: the record MUST be emitted after the gate that
;; produces the fallback duration it reads. A step output read before its
;; producer step has run is always empty, which would silently drop the
;; bounded-fallback cost from every record (and the upload must follow the
;; emission so it captures the file).
(define gate-at (index-of ci-text "Compile gate (one bounded eager compile)"))
(define record-at (index-of ci-text "Emit prepared-environment restore record"))
(define record-upload-at (index-of ci-text "Upload prepared-environment restore records"))
(check-true (and gate-at record-at (> record-at gate-at))
            "the restore record is emitted after the eager gate whose duration it reads")
(check-true (and record-at record-upload-at (> record-upload-at record-at))
            "the restore record is uploaded after it is emitted")

;; The resolution step that creates the map directory is SKIPPED when the lane
;; is off, so the shard step must create it before launching: the launcher
;; opens the telemetry file for writing and fails closed on a missing
;; directory (this campaign's W7 repair, found by the PR's own CI on the off lane).
;; The mkdir is anchored INSIDE the shard step's run block: the resolution
;; step has an earlier, identically-worded mkdir that is skipped on the off
;; lane, so a whole-file search would pass even with the fix removed.
(define (index-of-from haystack needle from)
  (let loop ([at from])
    (cond
      [(> (+ at (string-length needle)) (string-length haystack)) #f]
      [(string=? (substring haystack at (+ at (string-length needle))) needle) at]
      [else (loop (add1 at))])))
(define shard-step-at (index-of ci-text "Run test shard"))
(define launch-arg-at
  (index-of-from ci-text "ci/prepared-environment/compiled-root.rkt launch" (or shard-step-at 0)))
(define map-mkdir-at
  (index-of-from ci-text "mkdir -p \"$RUNNER_TEMP/compiled-root-map\"" (or shard-step-at 0)))
(check-true (and shard-step-at launch-arg-at map-mkdir-at (< map-mkdir-at launch-arg-at))
            "the shard step creates the compiled-root map dir before the launcher runs")

;; The producer job publishes the producer cost the shard record consumes.
(check-true
 (string-contains?
  ci-text
  "compiled-root-producer-seconds: ${{ steps.prepare.outputs.compiled-root-producer-seconds }}"))

(module+ test
  (test-case "Q_CI_COMPILED_ROOT=auto resolves instead of failing closed"
    (define co (make-checkout! "mode-auto"))
    (define root (build-path tmp-base "mode-auto-root"))
    (define map (build-path tmp-base "mode-auto-map"))
    (define-values (bcode bout)
      (run-producer "build"
                    "--checkout"
                    (path->string co)
                    "--module"
                    "marker/compiled-root-marker.rkt"
                    "--final-dir"
                    (path->string root)
                    "--label"
                    "q-trusted-producer"))
    (check-equal? bcode 0 bout)
    (define base-env (current-environment-variables))
    (define child-env (make-environment-variables))
    (for ([n (in-list (environment-variables-names base-env))])
      (environment-variables-set! child-env n (environment-variables-ref base-env n)))
    (environment-variables-set! child-env #"Q_CI_COMPILED_ROOT" #"auto")
    (define-values (code transcript)
      (parameterize ([current-environment-variables child-env])
        (run-producer "run"
                      "--checkout"
                      (path->string co)
                      "--final-dir"
                      (path->string root)
                      "--map-dir"
                      (path->string map)
                      "--trusted-label"
                      "q-trusted-producer")))
    (check-equal? code 0 transcript)
    (check-false (regexp-match? #rx"illegal Q_CI_COMPILED_ROOT" transcript) transcript)
    (check-true (regexp-match? #rx"verified root hit" transcript) transcript)))

;; ---------------------------------------------------------------------------
;; milestone-#898 W2 — trusted CI-recovery benchmark wiring (isolated experiment)
;;
;; The A/B/C harness reuses the ACTUAL required CI path by calling ci.yml as
;; a reusable workflow from .github/workflows/ci-recovery-benchmark.yml
;; (docs/reports/CI-RECOVERY-EVIDENCE.md §8). These pins EXTEND (never
;; weaken) the contracts above:
;;   - the compiled-root lane exclusivity is narrowed by exactly ONE new
;;     file, and that exception cannot enable the ordinary PR lane;
;;   - every trial term in ci.yml is identity-bound and inert for ordinary
;;     push/PR/dispatch events, and the ordinary precedence expressions are
;;     kept verbatim;
;;   - the wrapper gates the reusable call on the actual event/ref/SHA
;;     identity BEFORE any called code runs;
;;   - the per-trial evidence artifact carries envelope + verdict + verbatim
;;     Actions metadata for the report owner, with the required critical
;;     path derived by the adapter (never summed, never a max job duration).

(define benchmark-yml (build-path repo-root ".github" "workflows" "ci-recovery-benchmark.yml"))
(define benchmark-text (file->string benchmark-yml))
(test-case "cancellation context precedes called code and uses all attempt job pages"
  (check-true (string-contains? benchmark-text "name: ci-recovery-context-"))
  (check-true (< (index-of benchmark-text "path: trial-context.json")
                 (index-of benchmark-text "  ci-under-test:")))
  (check-false (string-contains? benchmark-text "!cancelled()"))
  (check-true (string-contains?
               benchmark-text
               "repos/$REPO/actions/runs/$RUN_ID/attempts/$RUN_ATTEMPT/jobs?per_page=100"))
  (check-true (string-contains? benchmark-text "--paginate --slurp")))
(test-case "trial identity recipe is shared by producer and installed shard consumers"
  ;; Final plan §5 (rev 3): the required test-aggregate LEFT the trial path
  ;; (needs fast-env and the aggregate restore candidate were removed in the
  ;; same change), so the recipe appears once for the producer recipe and
  ;; once for the shard consumer — no third aggregate copy.
  (check-equal? (length (regexp-match* #rx"trial-addon-relative-r2" ci-text)) 2)
  (check-equal? (length (regexp-match* #rx"--addon-store" ci-text)) 1))

;; ---------------------------------------- compiled-root exclusivity: narrowed

;; The existing loop above already sweeps every non-ci.yml workflow,
;; including this new one. The narrowing is explicit here: exactly one new
;; file enters the graph and it may reference the experiment only through
;; the treatment input — never the repository variable switch and never the
;; compiled-root artifact.
(check-true (file-exists? benchmark-yml) "the trusted benchmark wrapper exists")
(check-false (string-contains? benchmark-text "RACKET_COMPILED_ROOT")
             "the wrapper never touches the compiled-root switch")
(check-false (string-contains? benchmark-text "compiled-root-fast")
             "the wrapper never consumes the compiled-root artifact")

;; The exception cannot enable the ordinary PR lane: in ci.yml the
;; treatment-C activation appears ONLY inside identity-bound trial terms.
;; Every occurrence of the treatment-C input check must sit next to the
;; trial-id / source-sha / protected-ref bindings, so a run without the
;; gated wrapper's inputs — in particular every push and pull_request —
;; keeps COMPILED_ROOT evaluated exactly by the ordinary expression.
(define trial-c-occurrences
  (let loop ([text ci-text]
             [base 0]
             [acc '()])
    (if (string-contains? text "inputs.trial-treatment == 'C'")
        (let* ([at (index-of text "inputs.trial-treatment == 'C'")]
               [window (substring text (max 0 (- at 260)) (min (string-length text) (+ at 260)))])
          (loop (substring text (+ at 1)) (+ base at 1) (cons window acc)))
        (reverse acc))))
(check-true (>= (length trial-c-occurrences) 2)
            "the C term drives both the shard lane and the producer input")
(for ([window (in-list trial-c-occurrences)])
  (check-true (string-contains? window "inputs.trial-id != ''")
              "the C activation requires a non-empty trial id")
  (check-true (string-contains? window "inputs.trial-attempt != ''")
              "the C activation requires a positive attempt")
  (check-true (string-contains? window "inputs.source-sha == github.sha")
              "the C activation binds the requested SHA to the checked-out tree")
  (check-true (string-contains? window "github.ref == 'refs/heads/main'")
              "the C activation requires the protected main ref"))

;; ------------------------------------- the ordinary lane: extended, not weakened

;; The ordinary precedence expressions survive VERBATIM as the first
;; disjunct of their extended expressions (the global rollback switch still
;; wins before the lane switch, and a dispatch version-override still pins
;; the full path).
(check-true
 (string-contains?
  ci-text
  "(vars.RACKET_PREPARED_ARTIFACT != 'off' && github.event_name != 'workflow_dispatch' && needs.fast-env.result == 'success')")
 "the ordinary PREPARED_ENV expression is kept verbatim")
(check-true
 (string-contains?
  ci-text
  (string-append "(vars.RACKET_PREPARED_ARTIFACT != 'off' && vars.RACKET_COMPILED_ROOT == 'on' && "
                 "github.event_name != 'workflow_dispatch' && needs.fast-env.result == 'success')"))
 "the ordinary COMPILED_ROOT precedence is kept verbatim")

;; Ordinary events carry empty trial inputs, so the trial terms are inert:
;; the fast-env trial branch requires a treatment of exactly A/B/C.
(check-true
 (string-contains?
  ci-text
  "(inputs.trial-treatment == 'A' || inputs.trial-treatment == 'B' || inputs.trial-treatment == 'C')")
 "the trial producer branch enumerates the treatments")
(check-true
 (string-contains?
  ci-text
  "github.event_name != 'workflow_dispatch' && vars.RACKET_PREPARED_ARTIFACT != 'off' && inputs.trial-treatment == ''")
 "the ordinary fast-env branch is gated on the absence of a trial")

;; The eager-compilation containment contract still holds: every PREPARED_ENV
;; expression resolves a prepared-environment call site (count equality) —
;; the trusted-trial aggregate restore is a separate, trial-only input, so
;; both counts are unchanged by this wave.
(define prepared-env-expression-count
  (length (regexp-match* #rx"PREPARED_ENV: \\$\\{\\{ (.*?) \\}\\}" ci-text)))
(define env-prepared-call-sites
  (length (regexp-match* #rx"prepared-environment: \\$\\{\\{ env.PREPARED_ENV \\}\\}" ci-text)))
(check-equal? prepared-env-expression-count
              env-prepared-call-sites
              "every env.PREPARED_ENV call site still resolves from a PREPARED_ENV expression")

;; ---------------------------------------- the reusable-call wrapper gate

;; Gate BEFORE any called code: the call job needs the gate and is skipped
;; whenever the gate fails.
(check-true (string-contains? benchmark-text "needs: experiment-gate")
            "the reusable call is downstream of the wrapper gate")
(check-true (string-contains? benchmark-text "if: needs.experiment-gate.result == 'success'")
            "the call runs only on a green gate")
(check-true (string-contains?
             benchmark-text
             "if: ${{ github.event_name == 'workflow_dispatch' && github.ref == 'refs/heads/main' }}")
            "the gate checks the ACTUAL event and the ACTUAL protected ref")
;; The tested tree is pinned: requested SHA == dispatch SHA == checked-out
;; HEAD — and EVERY input/context value reaches the gate script through env
;; indirection (no ${{ inputs.* }} shell interpolation, no injection
;; surface), with the ACTUAL ref additionally required to be marked
;; protected (github.ref_protected).
(check-true (string-contains? benchmark-text "SOURCE_SHA_INPUT: ${{ inputs.source-sha }}")
            "the requested source SHA is passed by env indirection")
(check-true (string-contains? benchmark-text "DISPATCH_SHA: ${{ github.sha }}")
            "the dispatch SHA is passed by env indirection")
(check-true (string-contains? benchmark-text "test \"$SOURCE_SHA_INPUT\" = \"$DISPATCH_SHA\"")
            "the requested source SHA must equal the dispatch SHA")
(check-true (string-contains? benchmark-text "test \"$HEAD_SHA\" = \"$DISPATCH_SHA\"")
            "the requested source SHA must equal the checked-out HEAD")
(check-true (string-contains? benchmark-text "git rev-parse HEAD")
            "the gate binds the checked-out HEAD")
(check-true (string-contains? benchmark-text "test \"$REF\" = \"refs/heads/main\"")
            "the gate pins the protected main ref")
(check-true (string-contains? benchmark-text "REF_PROTECTED: ${{ github.ref_protected }}")
            "the gate reads the actual protection status")
(check-true (string-contains? benchmark-text "test \"$REF_PROTECTED\" = \"true\"")
            "the gate requires the ref to ACTUALLY be protected, not merely named main")
(check-true (string-contains? benchmark-text "test \"$EVENT_NAME\" = \"workflow_dispatch\"")
            "the gate re-checks the actual event inside the script")
;; Fail-closed injection hardening: every ${{ inputs.* }} occurrence in the
;; wrapper sits on a YAML mapping value line (env: indirection, with: call
;; input, artifact name) or a comment — never on a shell line inside a run
;; block. A run block's shell text (test "...", echo "...", case arms)
;; would not start with a YAML key or comment marker.
(for ([ln (in-list (string-split benchmark-text "\n"))]
      #:when (string-contains? ln "${{ inputs."))
  (check-true (or (regexp-match? #px"^\\s*#" ln)
                  (regexp-match? #px"^\\s*(- )?[A-Za-z_][A-Za-z0-9_-]*:" ln))
              (format "every inputs interpolation is a YAML mapping value or comment, never shell: ~a"
                      (string-trim ln))))
;; Treatment and attempt are validated fail-closed.
(check-true (string-contains? benchmark-text "A|B|C) ;;")
            "the gate accepts exactly the three treatments")
(check-true (string-contains? benchmark-text "trial-attempt must be a positive integer")
            "the gate refuses a non-positive attempt")
;; The workflow revision and the tested tree are recorded as DISTINCT fields.
(check-true (string-contains? benchmark-text "workflow-revision-sha=$WORKFLOW_SHA")
            "the workflow revision is recorded separately from the tested tree")
(check-true (string-contains? benchmark-text "WORKFLOW_SHA: ${{ github.workflow_sha }}")
            "the workflow revision comes from the run context")
(check-true (string-contains? benchmark-text "source-sha=$DISPATCH_SHA")
            "the tested tree is recorded")

;; The call reuses the ACTUAL CI execution path with the trial inputs.
(check-true (string-contains? benchmark-text "uses: ./.github/workflows/ci.yml")
            "the harness calls the real ci.yml instead of forking a pipeline")
(for ([input (in-list '("trial-treatment:" "trial-id:" "trial-attempt:" "source-sha:"))])
  (check-true (string-contains? benchmark-text input) (format "the call forwards ~a" input)))

;; Caller permissions match what the called jobs need (read-only).
(check-true (string-contains? benchmark-text "contents: read")
            "the wrapper and its jobs run with read-only content access")
(check-true (string-contains? benchmark-text "actions: read")
            "the collect job reads Actions metadata read-only")

;; ---------------------------------------- the per-trial evidence artifact

;; Collection runs even for failed/cancelled attempts (all attempts are
;; retained), downloads targeted small artifacts, and uploads ONE artifact
;; per attempt for the report owner.
(check-true (string-contains? benchmark-text "if: ${{ always() }}")
            "collection retains failed and cancelled attempts")
(for ([needle (in-list '("prepared-env-records-${{ github.run_id }}-*"
                         "compiled-root-map-${{ github.run_id }}-*"
                         "prepared-env-producer-manifests-${{ github.run_id }}"
                         "prepared-aggregate-restore-${{ github.run_id }}"))])
  (check-true (string-contains? benchmark-text needle)
              (format "the collect job downloads ~a" needle)))
(check-true (string-contains? benchmark-text "scripts/ci/ci-recovery-trial.rkt collect")
            "collection runs the adapter")
(check-true (string-contains? benchmark-text "--required-policy scripts/required-pr-checks.policy")
            "the required critical path is computed against the required-check policy")
(check-true (string-contains? benchmark-text "--aggregate-attestation evidence/aggregate")
            "the aggregate's actual restore attestation reaches the adapter")
(check-true (string-contains? benchmark-text "--test-inventory-digest \"$TEST_INVENTORY_DIGEST\"")
            "the actions config binds the ACTUAL test inventory digest of the pinned checkout")
(check-true (string-contains? benchmark-text "git ls-files tests | LC_ALL=C sort | sha256sum")
            "the inventory digest is computed over the real checkout, never invented")
(check-true (string-contains? benchmark-text "--shard-plan \"$SHARD_PLAN\"")
            "the actions config binds the actual matrix shard plan")
(check-true (string-contains? benchmark-text "--trial-assess")
            "the verdict is minted by the W1 assessor, never by the wrapper")
(check-true
 (string-contains? benchmark-text "if: always()")
 "the assess step runs even after a fail-closed collection, keeping the refused verdict on disk")
(check-true
 (string-contains? benchmark-text
                   "ci-recovery-trial-${{ inputs.trial-id }}-attempt-${{ inputs.trial-attempt }}")
 "one evidence artifact per trial attempt")

;; ------------------------- milestone-#898 W2 repair: report interop + identity

;; The collected evidence must be DIRECTLY consumable by the report CLI
;; (docs/reports/CI-RECOVERY-EXPERIMENT.md §4): the adapter writes the
;; one-line JSONL twins next to the single-document forms.
(for ([needle (in-list '("envelope.json" "envelope.jsonl" "actions.json" "actions.jsonl"))])
  (check-true (string-contains? benchmark-text needle)
              (format "the trial artifact carries ~a for the report owner" needle)))
;; The wrapper never RUNS the report: the report owner's CLI is invoked
;; offline by the coordinator over the collected JSONL, so any report-script
;; mention in the wrapper lives only in comment lines.
(for ([ln (in-list (string-split benchmark-text "\n"))]
      #:when (string-contains? ln "ci-recovery-benchmark-report.rkt"))
  (check-true (regexp-match? #rx"^\\s*#" (string-trim ln))
              (format "the report CLI may only be documented in comments, never run: ~a"
                      (string-trim ln))))

;; ci.yml: the trial terms in the REUSABLE execution path additionally
;; require the ACTUAL ref to be protected — not just named main — so a
;; caller passing arbitrary inputs cannot activate a trial from an
;; unprotected ref.
(define ci-w2-text (file->string ci-yml))
(check-true
 (>= (length (regexp-match* #rx"github\\.ref_protected" ci-w2-text)) 2)
 "fast-env and the PREPARED_ENV/COMPILED_ROOT shard trial terms require a protected ref; the aggregate's copy left with §5")
(check-true (string-contains? ci-w2-text "--addon-store")
            "each shard captures its OWN measured identity side file")
(check-true (string-contains? ci-w2-text "shard-${{ matrix.shard }}.identity.json")
            "the measured identity is captured per shard into the uploaded map artifact")
;; Final plan §5 (rev 3): the aggregate is a minimal terminal verifier. The
;; trial measurement path LEFT the required job — no aggregate restore
;; attestation exists in ci.yml any more; the shard-side trial terms above
;; are the surviving experiment surface.
(check-false (string-contains? ci-w2-text "Attest the actual aggregate restore outcome")
             "the aggregate no longer attests a prepared restore (§5 removed the trial path)")
(check-false (string-contains? ci-w2-text "prepared-aggregate-restore-${{ github.run_id }}")
             "no aggregate attestation artifact travels from the required aggregate")
(check-false (string-contains? ci-w2-text "ci-recovery-trial.rkt attest-aggregate")
             "the aggregate runs only the result-truth verifiers, not the trial adapter")
(check-false (string-contains? ci-w2-text "steps.agg-setup")
             "the aggregate does not consume prepared-environment setup outputs")

(module+ test
  (test-case "the wrapper declares no trigger except workflow_dispatch"
    ;; A reusable or PR-triggered wrapper would let ungated callers reach
    ;; the experiment inputs; the wrapper is dispatch-only by construction.
    (check-true (string-contains? benchmark-text "workflow_dispatch:"))
    (check-false (string-contains? benchmark-text "push:"))
    (check-false (string-contains? benchmark-text "pull_request:"))
    (check-false (string-contains? benchmark-text "workflow_call:"))))
