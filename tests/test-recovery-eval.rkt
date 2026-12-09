#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; tests/test-recovery-eval.rkt — TDD tests for the v1.02.06 W2 recovery
;; harness schema (issue #10207).
;;
;; Proves:
;;   - the registry holds exactly the four planned deterministic recovery
;;     scenarios (control, clean resume, budget resume, interrupt resume);
;;   - every raw scenario record carries exactly the W2 additive schema with
;;     typed values and structural invariants (spawn-count 0, no human
;;     interventions, terminated rounds);
;;   - gate metadata is prospective and unfrozen (the exact W0 state);
;;   - recovery aggregation counts red rounds and invariants per scenario;
;;   - raw records and aggregates convert to writable jsexpr through the
;;     W0 projector.

(require rackunit
         racket/list
         racket/string
         json
         (only-in "../benchmarks/eval/run.rkt" build-eval-meta eval-baseline-commit)
         (only-in "../benchmarks/eval/recovery.rkt"
                  recovery-record-keys
                  recovery-scenario?
                  recovery-scenario-id
                  recovery-scenario-kind
                  recovery-scenario-expected
                  recovery-scenario-description
                  recovery-scenario-run
                  all-recovery-scenario-ids
                  lookup-recovery-scenario
                  run-recovery-scenario
                  recovery-record-red-reasons
                  aggregate-recovery
                  recovery-record->jsexpr))

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define (run-scenario id [round 0])
  (run-recovery-scenario (lookup-recovery-scenario id) round))

(define (nat? v)
  (and (exact-nonnegative-integer? v) #t))

;; The W2 additive contract, hardcoded so the schema cannot drift silently
;; (mirrors PLAN-V1.02.06-W2.md exactly).
(define w2-additive-keys
  '(scenario-id kind
                variant
                round
                status
                reason
                termination-before
                termination-after
                interruption-status
                interrupt-turn-matched?
                resumed-session-id-stable?
                history-prefix-preserved?
                checkpoint-source
                checkpoint-message-count
                progress-before
                progress-after
                duplicate-work?
                progress-lost?
                project-checks-after
                verified-completion?
                recovery-success?
                human-interventions
                spawn-count
                terminated?
                provider-calls
                provider-wait-ms
                provider-input-tokens
                provider-output-tokens))

(define planned-scenario-ids
  '(uninterrupted-coding-control resume-after-clean-midpoint
                                 budget-exhaustion-resume
                                 interrupt-cancel-resume))

;; Records captured by the end-to-end test-case for the schema, aggregate and
;; jsexpr test-cases below.
(define records-box (box '()))

;; ------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------

(test-case "registry holds exactly the four planned recovery scenarios"
  (define ids (all-recovery-scenario-ids))
  (check-equal? (length ids) 4)
  (check-equal? (sort ids symbol<?) (sort planned-scenario-ids symbol<?))
  (check-equal? ids (remove-duplicates ids) "scenario ids are unique"))

(test-case "every scenario is well-formed and expected green"
  (for ([id (in-list (all-recovery-scenario-ids))])
    (define sc (lookup-recovery-scenario id))
    (check-pred recovery-scenario? sc (format "~a is a recovery-scenario" id))
    (check-equal? (recovery-scenario-id sc) id)
    (check-pred symbol? (recovery-scenario-kind sc))
    (check-eq? (recovery-scenario-expected sc) 'green)
    (check-pred string? (recovery-scenario-description sc))
    (check-pred procedure? (recovery-scenario-run sc))))

(test-case "unknown scenario lookup returns #f"
  (check-false (lookup-recovery-scenario 'no-such-scenario)))

(test-case "harness record key list matches the W2 contract exactly"
  (check-equal? (sort recovery-record-keys symbol<?) (sort w2-additive-keys symbol<?)))

;; ------------------------------------------------------------
;; End-to-end scripted rounds
;; ------------------------------------------------------------

(test-case "one scripted round per scenario is green with zero spawns"
  (define recs
    (for/list ([id (in-list (all-recovery-scenario-ids))])
      (run-scenario id 0)))
  (set-box! records-box recs)
  (for ([rec (in-list recs)])
    (define id (hash-ref rec 'scenario-id))
    (check-equal? (hash-ref rec 'status) 'ok (format "~a: status" id))
    (check-equal? (hash-ref rec 'reason) "green" (format "~a: reason" id))
    (check-equal? (hash-ref rec 'variant) 'scripted (format "~a: variant" id))
    (check-true (hash-ref rec 'terminated?) (format "~a: terminated?" id))
    (check-equal? (hash-ref rec 'spawn-count) 0 (format "~a: spawn-count" id))
    (check-equal? (hash-ref rec 'human-interventions) 0 (format "~a: human-interventions" id))
    (check > (hash-ref rec 'provider-calls) 0 (format "~a: provider-calls" id))
    (check > (hash-ref rec 'provider-input-tokens) 0 (format "~a: input tokens" id))
    (check > (hash-ref rec 'provider-output-tokens) 0 (format "~a: output tokens" id))
    (check-pred real? (hash-ref rec 'provider-wait-ms) (format "~a: wait ms" id))))

;; ------------------------------------------------------------
;; Additive record schema
;; ------------------------------------------------------------

(test-case "raw records carry exactly the W2 additive schema"
  (for ([rec (in-list (unbox records-box))])
    (check-equal? (sort (hash-keys rec) symbol<?)
                  (sort w2-additive-keys symbol<?)
                  (format "~a: exact record key set" (hash-ref rec 'scenario-id)))))

(test-case "additive field values are typed"
  (for ([rec (in-list (unbox records-box))])
    (define id (hash-ref rec 'scenario-id))
    (check-pred symbol? (hash-ref rec 'scenario-id))
    (check-pred symbol? (hash-ref rec 'kind))
    (check-pred nat? (hash-ref rec 'round))
    (check-pred symbol? (hash-ref rec 'status))
    (check-pred string? (hash-ref rec 'reason))
    (for ([k (in-list '(termination-before termination-after))])
      (check-pred symbol? (hash-ref rec k) (format "~a: ~a is a symbol" id k)))
    (check-pred symbol? (hash-ref rec 'interruption-status))
    (check-pred boolean? (hash-ref rec 'interrupt-turn-matched?))
    (check-pred boolean? (hash-ref rec 'resumed-session-id-stable?))
    (check-pred boolean? (hash-ref rec 'history-prefix-preserved?))
    (check-pred symbol? (hash-ref rec 'checkpoint-source))
    (define cp-count (hash-ref rec 'checkpoint-message-count))
    (check-true (or (boolean? cp-count) (nat? cp-count)) "checkpoint count is nat or #f")
    (check-pred nat? (hash-ref rec 'progress-before))
    (check-pred nat? (hash-ref rec 'progress-after))
    (check-pred boolean? (hash-ref rec 'duplicate-work?))
    (check-pred boolean? (hash-ref rec 'progress-lost?))
    (check-pred pair? (hash-ref rec 'project-checks-after))
    (for ([c (in-list (hash-ref rec 'project-checks-after))])
      (check-pred symbol? (hash-ref c 'label))
      (check-pred boolean? (hash-ref c 'ok?)))
    (check-pred boolean? (hash-ref rec 'verified-completion?))
    (check-pred boolean? (hash-ref rec 'recovery-success?))
    (check-pred nat? (hash-ref rec 'human-interventions))
    (check-pred nat? (hash-ref rec 'spawn-count))
    (check-pred boolean? (hash-ref rec 'terminated?))
    (check-pred nat? (hash-ref rec 'provider-calls))
    (check-pred real? (hash-ref rec 'provider-wait-ms))
    (check-pred nat? (hash-ref rec 'provider-input-tokens))
    (check-pred nat? (hash-ref rec 'provider-output-tokens))))

;; ------------------------------------------------------------
;; Gate metadata
;; ------------------------------------------------------------

;; git-head-sha: run `git -C <dir> rev-parse HEAD`; the trimmed sha string,
;; or #f when <dir> is not a repository / git is unavailable. Mirrors the
;; shape of W0's internal git-head-safe probe without importing it.
(define (git-head-sha dir)
  (define git (find-executable-path "git"))
  (if (not git)
      #f
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (define-values (p stdout stdin stderr)
          (subprocess #f #f #f git "-C" (path->string dir) "rev-parse" "HEAD"))
        (define line (read-line stdout))
        (close-output-port stdin)
        (close-input-port stdout)
        (close-input-port stderr)
        (subprocess-wait p)
        (and (string? line)
             (regexp-match #px"^[0-9a-f]{40}$" (string-trim line))
             (string-trim line)))))

;; meta-repo-dir: resolve a directory that is actually a git repository so
;; build-eval-meta's commit probe records a real head. When the current
;; directory is a repository (CI / a real checkout) it is used directly;
;; otherwise the harness falls back to the nearest enclosing q repository
;; checkout, because the tests may run from a workspace root that only
;; bridges to the module tree.
(define (meta-repo-dir)
  ;; simple-form-path does NOT strip the trailing separator raco test
  ;; leaves on current-directory (".../tests/"), and path-only of such a
  ;; path returns the same path — normalize to slash-free strings so the
  ;; walk below always makes progress.
  (define (strip-trailing-sep p)
    (define s (regexp-replace #px"/+$" (path->string (simple-form-path p)) ""))
    (string->path (if (string=? s "") "/" s)))
  (define cwd (strip-trailing-sep (current-directory)))
  (if (git-head-sha cwd)
      cwd
      (let ([repo (let loop ([d cwd])
                    (cond
                      [(not d) #f]
                      [(directory-exists? (build-path d "q" ".git")) (build-path d "q")]
                      [else
                       (define up (strip-trailing-sep (path-only d)))
                       (and (not (equal? up d)) up (loop up))]))])
        (if repo repo cwd))))

(test-case "eval metadata gates are prospective and unfrozen"
  (define meta (build-eval-meta (meta-repo-dir)))
  (define gates (hash-ref meta 'gates))
  (check-equal? (hash-ref gates 'state) "prospective")
  (check-false (hash-ref gates 'frozen?) "no frozen gates in W2")
  (check-equal? (hash-ref gates 'thresholds) (hasheq) "empty threshold set")
  (check-equal? (hash-ref gates 'baseline-commit) eval-baseline-commit)
  (check-equal? eval-baseline-commit "b8ad4f31364c46a74da78409444760630d69a09a")
  (check-pred string? (hash-ref meta 'racket-version))
  (check-pred string? (hash-ref meta 'timestamp))
  (check-regexp-match #px"^[0-9a-f]{40}$" (hash-ref meta 'commit)))

;; ------------------------------------------------------------
;; Aggregation
;; ------------------------------------------------------------

(test-case "aggregate-recovery summarizes the invariants per scenario"
  (define recs (unbox records-box))
  (define agg (aggregate-recovery recs))
  (check-equal? (hash-count agg) 4 "one aggregate per scenario")
  (for ([id (in-list (all-recovery-scenario-ids))])
    (define a (hash-ref agg id))
    (check-equal? (hash-ref a 'scenario-id) id)
    (check-equal? (hash-ref a 'rounds) 1 (format "~a: rounds" id))
    (check-equal? (hash-ref a 'red-rounds) 0 (format "~a: red-rounds" id))
    (check-true (hash-ref a 'all-green?) (format "~a: all-green?" id))
    (check-true (hash-ref a 'all-terminated?) (format "~a: all-terminated?" id))
    (check-not-false (member 'completed (hash-ref a 'termination-after-reasons))
                     (format "~a: completed in after reasons" id))
    (check > (hash-ref a 'progress-after-total) 0 (format "~a: progress" id))
    (check-equal? (hash-ref a 'progress-lost-rounds) 0 (format "~a: no lost progress" id))
    (check-equal? (hash-ref a 'duplicate-work-rounds) 0 (format "~a: no duplicate work" id))
    (check-equal? (hash-ref a 'spawn-total) 0 (format "~a: spawn total" id))
    (check > (hash-ref a 'provider-calls-total) 0 (format "~a: provider calls" id))))

(test-case "injected red round flips red-rounds and all-green?"
  (define recs (unbox records-box))
  (define injected
    (list-update recs
                 0
                 (lambda (r)
                   (if (eq? (hash-ref r 'scenario-id) 'uninterrupted-coding-control)
                       (hash-set* r 'status 'red 'reason "red: (injected)")
                       r))))
  (define agg-bad (aggregate-recovery injected))
  (check-equal? (hash-ref (hash-ref agg-bad 'uninterrupted-coding-control) 'red-rounds) 1)
  (check-false (hash-ref (hash-ref agg-bad 'uninterrupted-coding-control) 'all-green?))
  ;; the other scenarios keep their green accounting untouched
  (check-equal? (hash-ref (hash-ref agg-bad 'resume-after-clean-midpoint) 'red-rounds) 0))

(test-case "aggregate-recovery rejects an empty record list"
  (check-exn exn:fail? (lambda () (aggregate-recovery '()))))

;; ------------------------------------------------------------
;; Red/green predicate wiring
;; ------------------------------------------------------------

(test-case "green records produce no red reasons"
  (for ([rec (in-list (unbox records-box))])
    (check-equal? (recovery-record-red-reasons rec)
                  '()
                  (format "~a: green record" (hash-ref rec 'scenario-id)))))

;; ------------------------------------------------------------
;; jsexpr conversion
;; ------------------------------------------------------------

(test-case "raw records convert to a writable jsexpr"
  (define rec (car (unbox records-box)))
  (define j (recovery-record->jsexpr rec))
  (check-true (jsexpr? j))
  (check-pred string? (hash-ref j 'scenario-id))
  (check-pred string? (hash-ref j 'status))
  (check-pred string? (hash-ref j 'termination-before))
  (check-pred string? (hash-ref j 'termination-after))
  (check-pred string? (hash-ref j 'interruption-status))
  (check-pred string? (hash-ref j 'checkpoint-source))
  (check-pred boolean? (hash-ref j 'verified-completion?))
  (define out (open-output-string))
  (write-json j out)
  (check > (string-length (get-output-string out)) 0))

(test-case "aggregates convert to a writable jsexpr"
  (define agg (aggregate-recovery (unbox records-box)))
  (for ([id (in-list (all-recovery-scenario-ids))])
    (define j (recovery-record->jsexpr (hash-ref agg id)))
    (check-true (jsexpr? j) (format "~a: aggregate jsexpr" id))
    (define out (open-output-string))
    (write-json j out)
    (check > (string-length (get-output-string out)) 0)))
