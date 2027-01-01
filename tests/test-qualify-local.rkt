#lang racket
;; tests/test-qualify-local.rkt — W1 wrapper canaries (current milestone).
;; @suite ci
;; @speed fast
;; @boundary integration
;;
;; The wrapper is a bash script, so these tests drive it as a subprocess with
;; fake racket/raco executables, a temp git repo and a detached worktree. They
;; are offline, fast, and never run a real gate suite: the qualify cases fail
;; at the namespace capability gate before any mutation.

(module+ test
  (require rackunit
           racket/file
           racket/port
           racket/string
           racket/system)

  (define repo-root
    (let loop ([d (simplify-path (current-directory))])
      (cond
        [(file-exists? (build-path d "scripts" "ci" "qualify-local.sh")) d]
        [(equal? d (simplify-path (build-path d 'up)))
         (error 'test-qualify-local "repo root not found from ~a" d)]
        [else (loop (simplify-path (build-path d 'up)))])))

  (define wrapper (build-path repo-root "scripts" "ci" "qualify-local.sh"))
  (define git-bin (find-executable-path "git"))
  (define env-bin (find-executable-path "env"))
  (define shell-bin (find-executable-path "bash"))

  ;; Run the wrapper; optionally prepend a PATH entry (used to inject a
  ;; failing fake sudo for the no-namespace negative control).
  (define (run-script #:path-prefix [prefix #f] . args)
    (define out (open-output-string))
    (define err (open-output-string))
    (define argv
      (if prefix
          (list* env-bin
                 (string-append "PATH=" prefix ":" (or (getenv "PATH") "/usr/bin:/bin"))
                 shell-bin
                 wrapper
                 (map ~a args))
          (list* shell-bin wrapper (map ~a args))))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (apply system*/exit-code argv)))
    (values code (get-output-string out) (get-output-string err)))

  (define (git* dir . args)
    (apply system* git-bin "-C" dir (map ~a args)))

  (define (git-output dir . args)
    (with-output-to-string (lambda () (apply git* dir args))))

  (define (write-executable path text)
    (with-output-to-file path #:exists 'replace (lambda () (display text)))
    (file-or-directory-permissions path #o755)
    path)

  ;; Fake racket/raco: print a configured version via `racket -v`.
  (define (make-fake-root root version)
    (define bin (build-path root "bin"))
    (make-directory* bin)
    (for ([name '("racket" "raco")])
      (write-executable
       (build-path bin name)
       (string-append "#!/usr/bin/env bash\n" "echo 'Welcome to Racket v" version " [cs].'\n")))
    root)

  ;; Fake host racket (8.10 identity recorded by preflight).
  (define (make-fake-host tmp)
    (define bin (build-path tmp "host-bin"))
    (make-directory* bin)
    (write-executable (build-path bin "racket")
                      (string-append "#!/usr/bin/env bash\n"
                                     "echo 'Welcome to Racket v8.10 [cs].'\n")))

  ;; A real temp git repo plus a fresh detached worktree at its HEAD.
  (define (make-repo tmp)
    (define repo (build-path tmp "repo"))
    (make-directory* repo)
    (check-true (git* repo "init" "-q"))
    (check-true (git* repo "config" "user.email" "test@example.invalid"))
    (check-true (git* repo "config" "user.name" "Fixture"))
    (with-output-to-file (build-path repo "README")
                         #:exists 'replace
                         (lambda () (displayln "qualification fixture")))
    (check-true (git* repo "add" "README"))
    (check-true (git* repo "commit" "-q" "-m" "fixture"))
    (define sha (string-trim (git-output repo "rev-parse" "HEAD")))
    (define wt (build-path tmp "worktree"))
    (check-true (git* repo "worktree" "add" "-q" "--detach" (path->string wt) sha))
    (values repo sha wt))

  (define (make-fixture version)
    (define tmp (make-temporary-directory "q-qualify-~a"))
    (define fake (make-fake-root (build-path tmp "rkt93") version))
    (define host (make-fake-host tmp))
    (define-values (repo sha wt) (make-repo tmp))
    (values tmp fake host wt sha))

  (define (base-args fake host wt sha)
    (list "--commit"
          sha
          "--worktree"
          (path->string wt)
          "--racket-root"
          (path->string fake)
          "--host-racket"
          (path->string host)))

  (define (assert-record-sorted out)
    (define lines (string-split out "\n"))
    (define keys
      (for/list ([line (in-list lines)]
                 #:when (regexp-match? #px"^[a-z]" line))
        (car (string-split line "="))))
    (check-equal? keys (sort keys string<?)))

  ;; -----------------------------------------------------------------------
  ;; The wrapper must be syntactically valid bash (also runnable as `bash -n`).
  ;; -----------------------------------------------------------------------
  (test-case "wrapper passes bash -n"
    (define out (open-output-string))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port out])
        (system*/exit-code shell-bin "-n" (path->string wrapper))))
    (check-equal? code 0 (get-output-string out)))

  ;; -----------------------------------------------------------------------
  ;; (a) 9.3 identity accepted; 8.10 refused for the release path.
  ;; -----------------------------------------------------------------------
  (test-case "9.3 preflight accepted with deterministic sorted record"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (define-values (code out err) (apply run-script "preflight" (base-args fake host wt sha)))
    (check-equal? code 0 (string-append out err))
    (check-regexp-match #px"(?m:^chosen_racket_version=9\\.3$)" out)
    (check-regexp-match #px"(?m:^host_racket_version=8\\.10$)" out)
    (check-regexp-match #px"(?m:^worktree_detached=true$)" out)
    (check-regexp-match #px"(?m:^status=pass$)" out)
    (assert-record-sorted out)
    ;; second run is byte-identical: deterministic output.
    (define-values (code2 out2 _) (apply run-script "preflight" (base-args fake host wt sha)))
    (check-equal? code2 0)
    (check-equal? out2 out))

  (test-case "8.10 is refused for the release qualify path"
    (define-values (tmp fake host wt sha) (make-fixture "8.10"))
    (define-values (code out err)
      (apply run-script
             "qualify"
             (append (base-args fake host wt sha) (list "--racket-version" "8.10"))))
    (check-not-equal? code 0)
    (check-regexp-match #px"requires --racket-version 9\\.3" err)
    (check-regexp-match #px"8\\.10 lane is preflight-only" err))

  ;; -----------------------------------------------------------------------
  ;; (b) explicit 8.10 lane is accepted by preflight when requested.
  ;; -----------------------------------------------------------------------
  (test-case "explicit 8.10 preflight lane accepted"
    (define-values (tmp fake host wt sha) (make-fixture "8.10"))
    (define base (base-args fake host wt sha))
    (define-values (code out err)
      (apply run-script "preflight" (append base (list "--racket-version" "8.10"))))
    (check-equal? code 0 (string-append out err))
    (check-regexp-match #px"(?m:^expected_version=8\\.10$)" out)
    (check-regexp-match #px"(?m:^chosen_racket_version=8\\.10$)" out)
    (check-regexp-match #px"(?m:^status=pass$)" out))

  ;; -----------------------------------------------------------------------
  ;; (c) wrong HEAD, dirty tree and attached HEAD are refused actionably.
  ;; -----------------------------------------------------------------------
  (test-case "wrong commit is refused with actionable message"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (define wrong (string-append "0" (make-string 39 #\0)))
    (define base (base-args fake host wt sha))
    (define args (list* "--commit" wrong (cddr base)))
    (define-values (code out err) (apply run-script "preflight" args))
    (check-not-equal? code 0)
    (check-regexp-match #px"!=" err)
    (check-regexp-match #px"exact reviewed SHA" err)
    (check-regexp-match #px"(?m:^commit_match=false$)" out))

  (test-case "dirty worktree is refused with actionable message"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (with-output-to-file (build-path wt "README") #:exists 'append (lambda () (displayln "dirty")))
    (define-values (code out err) (apply run-script "preflight" (base-args fake host wt sha)))
    (check-not-equal? code 0)
    (check-regexp-match #px"worktree is dirty" err)
    (check-regexp-match #px"commit or stash" err)
    (check-regexp-match #px"(?m:^worktree_clean=false$)" out))

  (test-case "attached HEAD is refused"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (check-true (git* wt "checkout" "-q" "-b" "not-detached"))
    (define-values (code out err) (apply run-script "preflight" (base-args fake host wt sha)))
    (check-not-equal? code 0)
    (check-regexp-match #px"attached to a branch" err)
    (check-regexp-match #px"(?m:^worktree_detached=false$)" out))

  ;; -----------------------------------------------------------------------
  ;; (d) shard parameterization is refused (negative control knob).
  ;; -----------------------------------------------------------------------
  (test-case "shard parameterization fails closed"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (define-values (code out err)
      (apply run-script "preflight" (append (base-args fake host wt sha) (list "--allow-shard"))))
    (check-not-equal? code 0)
    (check-regexp-match #px"shard parameterization refused" err)
    (check-regexp-match #px"UNSHARDED" err)
    (check-regexp-match #px"(?m:^shard_parameterization=refused$)" out))

  ;; -----------------------------------------------------------------------
  ;; (e) missing or incompatible Racket is refused.
  ;; -----------------------------------------------------------------------
  (test-case "missing racket is refused"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    (define empty (build-path tmp "empty-root"))
    (make-directory* empty)
    (define-values (code out err) (apply run-script "preflight" (base-args empty host wt sha)))
    (check-not-equal? code 0)
    (check-regexp-match #px"missing or not executable" err)
    (check-regexp-match #px"(?m:^chosen_racket_present=false$)" out))

  (test-case "incompatible racket version is refused"
    (define-values (tmp fake host wt sha) (make-fixture "8.10"))
    (define-values (code out err) (apply run-script "preflight" (base-args fake host wt sha)))
    (check-not-equal? code 0)
    (check-regexp-match #px"expected 9\\.3" err)
    (check-regexp-match #px"(?m:^chosen_racket_version=8\\.10$)" out))

  ;; -----------------------------------------------------------------------
  ;; (f) full qualify with no namespace/sudo fails loudly and mutates nothing.
  ;; -----------------------------------------------------------------------
  (test-case "qualify without namespace fails loudly and makes no mutation"
    (define-values (tmp fake host wt sha) (make-fixture "9.3"))
    ;; Inject a failing sudo so the capability gate is deterministic offline.
    (define bin (build-path tmp "no-sudo"))
    (make-directory* bin)
    (write-executable (build-path bin "sudo") "#!/usr/bin/env bash\nexit 1\n")
    (define status-before (git-output wt "status" "--porcelain"))
    (define tags-before (git-output wt "tag"))
    (define files-before (map ~a (sort (directory-list wt) path<?)))
    (define-values (code out err)
      (apply run-script #:path-prefix (path->string bin) "qualify" (base-args fake host wt sha)))
    (check-not-equal? code 0)
    (check-regexp-match #px"namespace prerequisites unavailable|sudo -n is unavailable" err)
    (check-regexp-match #px"refuses to fall back to host 8\\.10" err)
    (check-false (regexp-match? #px"record-gate-evidence" out))
    ;; No mutation of the worktree, tags or files.
    (check-equal? (git-output wt "status" "--porcelain") status-before)
    (check-equal? (git-output wt "tag") tags-before)
    (check-equal? (map ~a (sort (directory-list wt) path<?)) files-before))

  ;; -----------------------------------------------------------------------
  ;; (g) run_as_user passes a CLEAN environment to the gate context.
  ;;
  ;; W0 reproduction (current milestone): setpriv does not clear the caller's
  ;; environment, so the inner namespace pass's Q_QUALIFY_IN_NAMESPACE /
  ;; Q_QUALIFY_STATE leaked into every gate process. The two namespace
  ;; canaries running inside a namespace lane then re-entered namespace
  ;; logic and failed with "mount: must be superuser". The gate context
  ;; must start from an empty environment.
  ;; -----------------------------------------------------------------------
  (test-case "run_as_user environment carries no namespace variables"
    (define tmp (make-temporary-directory "q-qualify-leak-~a"))
    (define iso-home (make-temporary-directory "q-qualify-home-~a"))
    (define iso-addon (make-temporary-directory "q-qualify-addon-~a"))
    ;; The gate context runs unprivileged in production; this host's test
    ;; user cannot --clear-groups, so the probe injects a fake setpriv that
    ;; skips privilege dropping and execs the remainder. The real
    ;; run_as_user environment construction is still exercised verbatim.
    (define fakebin (build-path tmp "fakebin"))
    (make-directory* fakebin)
    ;; Fake setpriv: skip privilege dropping (the test user cannot
    ;; --clear-groups) and exec the remainder verbatim.
    (define setpriv-script
      (string-append "#!/usr/bin/env bash\n"
                     "while [ \"$#\" -gt 0 ]; do "
                     "case \"$1\" in --reuid=*|--regid=*|--clear-groups) shift;; "
                     "--reuid|--regid) shift 2;; *) break;; esac; done\n"
                     "exec \"$@\"\n"))
    (write-executable (build-path fakebin "setpriv") setpriv-script)
    (define out (open-output-string))
    (define err (open-output-string))
    (define probe
      (string-append "Q_QUALIFY_IN_NAMESPACE=1 "
                     "Q_QUALIFY_STATE="
                     (path->string tmp)
                     " "
                     "QUALIFY_SOURCE_ONLY=1 "
                     "bash -c '"
                     "export PATH="
                     (path->string fakebin)
                     ":$PATH QUALIFY_UID=$(id -u) QUALIFY_GID=$(id -g) "
                     "QUALIFY_ISO_HOME="
                     (path->string iso-home)
                     " "
                     "QUALIFY_ISO_ADDON="
                     (path->string iso-addon)
                     "; "
                     "source "
                     (path->string wrapper)
                     " && run_as_user \"env | grep '^Q_QUALIFY_' | wc -l\"'"))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (system*/exit-code shell-bin "-c" probe)))
    (define leaked (string-trim (get-output-string out)))
    (check-equal? code 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? leaked "0" (format "gate context inherited namespace variables: ~a" leaked))
    (delete-directory/files tmp #:must-exist? #f)
    (delete-directory/files iso-home #:must-exist? #f)
    (delete-directory/files iso-addon #:must-exist? #f))

  ;; -----------------------------------------------------------------------
  (test-case "qualification requires command success and an unambiguous 7/7 preflight"
    (define pass "PREFLIGHT: PASS (7 pass, 0 fail, 0 skip)")
    (define fail "PREFLIGHT: FAIL (6 pass, 1 fail, 0 skip)")
    (define (probe text status)
      (define out (open-output-string))
      (define code
        (parameterize ([current-output-port out]
                       [current-error-port (open-output-string)])
          (system*/exit-code
           shell-bin
           "-c"
           (string-append "QUALIFY_SOURCE_ONLY=1; source \"$1\"; "
                          "run_as_user() { echo \"$reply\"; return \"$fixture_status\"; }; "
                          "reply=$2; fixture_status=$3; run_release_preflight fixture; finish")
           "probe"
           wrapper
           text
           (~a status))))
      (check-equal? (zero? code) (string-contains? (get-output-string out) "release_preflight=pass"))
      (zero? code))
    (check-true (probe (string-append "heading\n" pass "\n[PASS] readiness") 0))
    (for ([text (list fail
                      ""
                      "PREFLIGHT: INCOMPLETE (6 pass, 0 fail, 1 skip)"
                      (string-append fail "\n" pass)
                      (string-append pass "\n" pass))])
      (check-false (probe text 0) text))
    (check-false (probe pass 1)))

  ;; (h) The workflows gate uses the unsharded suite spelling.
  ;;
  ;; The `workflows` lane is defined two-shard; --record-gate-evidence is
  ;; refused for sharded runs (a shard is partial and must never emit
  ;; full-suite PASS evidence). `full --suite workflows` runs the same
  ;; suite unsharded — the v1.03.01 canonical evidence spelling.
  ;; -----------------------------------------------------------------------
  (test-case "workflows gate args are the unsharded suite spelling"
    (define out (open-output-string))
    (define err (open-output-string))
    (define probe
      (string-append "QUALIFY_SOURCE_ONLY=1 "
                     "bash -c 'source "
                     (path->string wrapper)
                     " && gate_args_for_suite workflows'"))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (system*/exit-code shell-bin "-c" probe)))
    (define args (string-trim (get-output-string out)))
    (check-equal? code 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? args "full --suite workflows")
    (check-false (string-contains? args "--lane workflows")))

  ;; -----------------------------------------------------------------------
  ;; (i) run_as_user pins a UTF-8 gate locale (current milestone W1, #10288).
  ;;
  ;; In the C locale Racket's path->string replaces non-ASCII path bytes
  ;; with '?', which failed tests/test-find.rkt R97 under the wrapper's
  ;; env -i gate context while the identical code passed in CI and in the
  ;; established namespace procedure (caller locale en_US.UTF-8). Adding
  ;; LANG=C.UTF-8 alone turned the test green live, so the gate context
  ;; must pin a deterministic UTF-8 locale.
  ;; -----------------------------------------------------------------------
  (test-case "run_as_user pins LANG/LC_ALL to C.UTF-8"
    (define tmp (make-temporary-directory "q-qualify-locale-~a"))
    (define fakebin (build-path tmp "fakebin"))
    (make-directory* fakebin)
    (define setpriv-script
      (string-append "#!/usr/bin/env bash\n"
                     "while [ \"$#\" -gt 0 ]; do "
                     "case \"$1\" in --reuid=*|--regid=*|--clear-groups) shift;; "
                     "--reuid|--regid) shift 2;; *) break;; esac; done\n"
                     "exec \"$@\"\n"))
    (write-executable (build-path fakebin "setpriv") setpriv-script)
    (define out (open-output-string))
    (define err (open-output-string))
    (define probe
      (string-append "QUALIFY_SOURCE_ONLY=1 "
                     "bash -c 'export PATH="
                     (path->string fakebin)
                     ":$PATH QUALIFY_UID=$(id -u) QUALIFY_GID=$(id -g) "
                     "QUALIFY_ISO_HOME="
                     (path->string tmp)
                     "/home QUALIFY_ISO_ADDON="
                     (path->string tmp)
                     "/addon; "
                     "source "
                     (path->string wrapper)
                     " && run_as_user env'"))
    (define code
      (parameterize ([current-output-port out]
                     [current-error-port err])
        (system*/exit-code shell-bin "-c" probe)))
    (define gate-env (get-output-string out))
    (check-equal? code 0 (format "probe failed: ~a" (get-output-string err)))
    (check-true (string-contains? gate-env "LANG=C.UTF-8\n")
                (format "gate LANG not pinned to C.UTF-8: ~a" gate-env))
    (check-true (string-contains? gate-env "LC_ALL=C.UTF-8\n")
                (format "gate LC_ALL not pinned to C.UTF-8: ~a" gate-env))
    (delete-directory/files tmp #:must-exist? #f))

  ;; -----------------------------------------------------------------------
  ;; (j) Gate user resolution refuses root (current milestone W1, #10288).
  ;;
  ;; A sudo-wrapped launcher makes SUDO_UID=0; the previous release's
  ;; rehearsal then ran every gate as root (git dubious-ownership,
  ;; cross-user /tmp fail-logs). resolve_gate_user prefers the outer
  ;; pass's recorded Q_QUALIFY_CALLER_UID/GID and must fail closed on
  ;; uid 0.
  ;; -----------------------------------------------------------------------
  (test-case "resolve_gate_user refuses root and prefers caller ids"
    (define err (open-output-string))
    (define (probe inner)
      (define out (open-output-string))
      (define code
        (parameterize ([current-output-port out]
                       [current-error-port err])
          (system*/exit-code shell-bin "-c" inner)))
      (values code (string-trim (get-output-string out))))
    (define wrapper-q (path->string wrapper))
    (define-values (rc-root root-line)
      (probe (string-append "QUALIFY_SOURCE_ONLY=1 bash -c 'source "
                            wrapper-q
                            " && Q_QUALIFY_CALLER_UID=0 Q_QUALIFY_CALLER_GID=0"
                            " SUDO_UID= SUDO_GID= && if resolve_gate_user; then echo rc=0;"
                            " else echo rc=1; fi'")))
    (check-equal? rc-root 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? root-line "rc=1" "root execution must be refused")
    (define-values (rc-caller caller-line)
      (probe (string-append "QUALIFY_SOURCE_ONLY=1 bash -c 'source "
                            wrapper-q
                            " && Q_QUALIFY_CALLER_UID=4242 Q_QUALIFY_CALLER_GID=4242"
                            " SUDO_UID=0 SUDO_GID=0 && if resolve_gate_user; then"
                            " echo rc=0 uid=$QUALIFY_UID gid=$QUALIFY_GID;"
                            " else echo rc=1; fi'")))
    (check-equal? rc-caller 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? caller-line "rc=0 uid=4242 gid=4242" "caller ids must win over SUDO_UID=0"))

  ;; -----------------------------------------------------------------------
  ;; (k) Dependency-store staging asserts the add-on layout (current
  ;; milestone W1, #10288).
  ;;
  ;; The wrapper's contents-copy placed the store at the PLTADDONDIR root
  ;; where Racket 9.3 cannot see it, and the install silently degraded to
  ;; the network (retained rehearsal evidence). stage_dependency_store
  ;; accepts either source layout, stages under ADDON/VERSION/, and fails
  ;; closed when the staged VERSION/pkgs is missing.
  ;; -----------------------------------------------------------------------
  (test-case "stage_dependency_store stages under the version segment and fails closed"
    (define tmp (make-temporary-directory "q-qualify-store-~a"))
    (define (touch p)
      (call-with-output-file p void #:exists 'truncate))
    (define (mkdirs p)
      (make-directory* p)
      p)
    (mkdirs (build-path tmp "root-store" "9.3" "pkgs"))
    (touch (build-path tmp "root-store" "9.3" "pkgs" "marker-a.rktd"))
    (define root-store (build-path tmp "root-store"))
    (mkdirs (build-path tmp "flat-store" "pkgs"))
    (touch (build-path tmp "flat-store" "pkgs" "marker-b.rktd"))
    (define flat-store (build-path tmp "flat-store"))
    (define empty-store (mkdirs (build-path tmp "empty-store" "share")))
    (define addon (build-path tmp "addon"))
    (define err (open-output-string))
    (define (stage source)
      (define out (open-output-string))
      (define probe
        (string-append "QUALIFY_SOURCE_ONLY=1 bash -c 'source "
                       (path->string wrapper)
                       " && set +e; stage_dependency_store "
                       (path->string source)
                       " "
                       (path->string addon)
                       " 9.3; echo rc=$?'"))
      (define code
        (parameterize ([current-output-port out]
                       [current-error-port err])
          (system*/exit-code shell-bin "-c" probe)))
      (values code (string-trim (get-output-string out))))
    (define-values (rc-a line-a) (stage root-store))
    (check-equal? rc-a 0 (format "root-layout staging failed: ~a" (get-output-string err)))
    (check-equal? line-a "rc=0")
    (check-true (file-exists? (build-path addon "9.3" "pkgs" "marker-a.rktd")))
    (define-values (rc-b line-b) (stage flat-store))
    (check-equal? rc-b 0 (format "flat-layout staging failed: ~a" (get-output-string err)))
    (check-equal? line-b "rc=0")
    (check-true (file-exists? (build-path addon "9.3" "pkgs" "marker-b.rktd")))
    (define-values (rc-c line-c) (stage empty-store))
    (check-equal? rc-c 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? line-c "rc=3" "missing staged pkgs must fail closed")
    (define-values (rc-d line-d) (stage (build-path tmp "does-not-exist")))
    (check-equal? rc-d 0 (format "probe failed: ~a" (get-output-string err)))
    (check-equal? line-d "rc=2" "missing source must fail closed")
    (delete-directory/files tmp #:must-exist? #f)))
