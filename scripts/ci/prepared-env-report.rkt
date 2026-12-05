#lang racket/base

;; @speed fast
;; @suite testing
;; @isolation offline
;; @boundary scripts/ci

;; W5 (v1.00.25): prepared-environment restore evidence tooling.
;;
;; Modes (see tests/test-prepared-env-report.rkt for the contract):
;;
;;   --emit-restore-record   one machine-readable restore outcome per test
;;                           shard (ci.yml wiring). Reads the telemetry the
;;                           setup action already publishes
;;                           (Q_PREPARED_ENV_STATE / _RESTORE_MS /
;;                           _FALLBACK_MS) without changing install/relink
;;                           semantics or the loud-fallback behavior.
;;                           W4 (issue #9690) adds the compiled-root pilot
;;                           split: --compiled-root-outcome (usable-root
;;                           hit vs bounded eager fallback vs global off),
;;                           --compiled-root-producer-seconds and
;;                           --compiled-root-fallback-seconds.
;;   --aggregate DIR         fold shard records into the committed report.
;;   --manifest F --check    the durable machine-checked gate; optionally
;;                           --write-checksums to (re)bind SHA256SUMS.
;;
;; W6 (v1.00.29): the prepared-environment IDENTITY MANIFEST (spec §6 W4):
;;
;;   --identity-emit         write one immutable identity manifest (OS
;;                           image, arch, Racket version + executable
;;                           digest, lock/resolved set, precompile recipe
;;                           revision, policy knobs, artifact digest) and
;;                           derive the artifact identity from it
;;   --identity-compare      expected vs observed; ANY mismatch = loud,
;;                           counted cold fallback (never silent)
;;   --identity-fallback-record  the counted fallback record
;;   --consumers-check       fail-closed consumers.json validation
;;   --savings-check         fail-closed setup-savings.json validation
;;   --rollback-drill        evaluate one consumer's §11.6 rollback
;;
;; W1 (v1.00.32): strict trial assessment (docs/reports/CI-RECOVERY-EVIDENCE.md):
;;
;;   --trial-assess          assess ONE trial evidence envelope
;;                           (ci-recovery-trial-evidence@1) against the strict
;;                           all-shard treatment rules: producer-bound expected
;;                           context, exact run/head/shard binding, actual
;;                           launcher telemetry for root-on, honest global-off
;;                           for root-off. Exports assess-trial-envelope (pure)
;;                           for the benchmark report owner to require.
;;
;; Honesty rules enforced here: outcomes are exactly
;; verified | rebuilt | fallback | unknown; every non-verified outcome
;; names its fallback cause ("unknown" itself is only allowed as the
;; honest attribution gap recorded from telemetry, never invented);
;; missing numeric data is the string "unknown", never a fabricated zero;
;; the report is bound to a SHA256SUMS file; and fresh measurements are
;; labeled as such — historical v1.00.11/v1.00.16 numbers are referenced
;; as history, never substituted.

(require json
         (file "../../util/sha256.rkt")
         racket/file
         racket/list
         racket/path
         racket/port
         racket/string
         racket/format)

;; ---------------------------------------------------------------------------
;; Deterministic JSON output
;;
;; racket/json's write-json does not accept association lists, and hash
;; iteration order is unspecified, so we emit ordered JSON objects from
;; assoc lists ourselves. Tagged (obj ...) / (arr ...) values make empty
;; collections unambiguous. Byte-identical regeneration is what makes the
;; SHA256SUMS binding meaningful.
;; ---------------------------------------------------------------------------

(define (json-obj . kvs)
  (cons 'obj kvs))
(define (json-arr . xs)
  (cons 'arr xs))

(define (json-key<? a b)
  (string<? (format "~a" a) (format "~a" b)))

(define (json-string-escape s)
  (string-append "\""
                 (for/fold ([acc ""]) ([c (in-string s)])
                   (string-append acc
                                  (case c
                                    [(#\") "\\\""]
                                    [(#\\) "\\\\"]
                                    [(#\newline) "\\n"]
                                    [(#\return) "\\r"]
                                    [(#\tab) "\\t"]
                                    [else (string c)])))
                 "\""))

(define (hex-digit n)
  (string-ref "0123456789abcdef" n))

(define (hex-encode bs)
  (list->string (append* (for/list ([b (in-bytes bs)])
                           (list (hex-digit (arithmetic-shift b -4))
                                 (hex-digit (bitwise-and b 15)))))))

(define (json-value->string v)
  (cond
    [(string? v) (json-string-escape v)]
    [(real? v) (number->string v)]
    [(boolean? v) (if v "true" "false")]
    [(and (pair? v) (eq? (car v) 'obj))
     (string-append "{"
                    (string-join (for/list ([kv (in-list (cdr v))])
                                   (string-append (json-string-escape (if (symbol? (car kv))
                                                                          (symbol->string (car kv))
                                                                          (format "~a" (car kv))))
                                                  ":"
                                                  (json-value->string (cdr kv))))
                                 ",")
                    "}")]
    [(and (pair? v) (eq? (car v) 'arr))
     (string-append "[" (string-join (map json-value->string (cdr v)) ",") "]")]
    ;; Plain JSON arrays (refusal reasons, retained shard records) are
    ;; serialized deterministically element by element.
    [(list? v) (string-append "[" (string-join (map json-value->string v) ",") "]")]
    ;; Plain JSON objects parsed back with read-json (trial envelopes,
    ;; verdict raw echo) are serialized deterministically in sorted key
    ;; order so identical envelopes produce byte-identical output.
    [(hash? v)
     (string-append "{"
                    (string-join (for/list ([k (in-list (sort (hash-keys v) json-key<?))])
                                   (string-append (json-string-escape (format "~a" k))
                                                  ":"
                                                  (json-value->string (hash-ref v k))))
                                 ",")
                    "}")]
    [(null? v) "[]"]
    [else (json-string-escape (format "~a" v))]))

(define (write-json-file path v)
  (with-output-to-file path
                       (lambda ()
                         (display (json-value->string v))
                         (display "\n"))
                       #:exists 'replace))

;; ---------------------------------------------------------------------------
;; Shared normalization
;; ---------------------------------------------------------------------------

(define (classify-outcome state producer-result prepared-env-mode)
  ;; W6 review finding: an identity-mismatch cold fallback re-runs the full
  ;; path but the restore step's outcome is still "success", so the raw state
  ;; alone would classify it as `verified` — silently inflating the
  ;; verified-restore rate. The setup action publishes its identity verdict;
  ;; a mismatch is classified as `rebuilt` with a NAMED cause, never verified.
  (define identity-result (getenv "Q_PREPARED_ENV_IDENTITY_RESULT"))
  (cond
    [(equal? state "restored")
     (if (equal? identity-result "mismatch")
         (values "rebuilt" "identity-mismatch")
         (values "verified" #f))]
    [(equal? state "rebuilt") (values "rebuilt" "restore-mismatch-or-failure")]
    [(or (equal? state "unavailable") (equal? prepared-env-mode "off"))
     (cond
       [(equal? producer-result "skipped") (values "fallback" "producer-skipped")]
       [(equal? producer-result "failure") (values "fallback" "producer-failed")]
       [else (values "unknown" #f)])]
    [else (values "unknown" #f)]))

(define (duration-or-unknown v)
  (if (and (real? v) (positive? v)) v "unknown"))

;; Counts may legitimately be zero (zero stale .zo files purged is a real
;; observation); only non-numbers become "unknown".
(define (count-or-unknown v)
  (if (and (real? v) (not (negative? v))) v "unknown"))

(define (number-arg args flag)
  (define raw (assoc-value args flag))
  (and (string? raw) (let ([n (string->number raw)]) (and (real? n) (positive? n) n))))

;; Argument variant of count-or-unknown: zero is a real observation
;; (zero stale .zo files purged), only negatives/garbage are rejected.
(define (count-arg args flag)
  (define raw (assoc-value args flag))
  (and (string? raw) (let ([n (string->number raw)]) (and (real? n) (not (negative? n)) n))))

(define (env-positive-number name)
  (define raw (getenv name))
  (and raw (let ([n (string->number raw)]) (and (real? n) (positive? n) n))))

(define (hash-ref-unknown h key)
  (hash-ref h key "unknown"))

;; Records are tagged (obj kv ...) association lists; unwrap before assq.
(define (alist-ref alist key)
  (define kvs
    (if (and (pair? alist) (eq? (car alist) 'obj))
        (cdr alist)
        alist))
  (cond
    [(assq key kvs)
     =>
     cdr]
    [else "unknown"]))

;; ---------------------------------------------------------------------------
;; Argument plumbing
;; ---------------------------------------------------------------------------

(define (assoc-value args flag)
  (let loop ([xs args])
    (cond
      [(null? xs) #f]
      [(equal? (car xs) flag)
       (if (pair? (cdr xs))
           (cadr xs)
           #t)]
      [else (loop (cdr xs))])))

(define (has-flag? args flag)
  (if (member flag args) #t #f))

(define (usage-fail message)
  (fprintf
   (current-error-port)
   "prepared-env-report: ~a
usage:
  prepared-env-report.rkt --emit-restore-record --out F --run-id N --head-sha S --shard N --created-at-utc T \
  [--wall-clock-seconds V] [--fast-env-producer-result R] [--prepared-artifact-name A] [--installer-sha256 H]
  [--compiled-root-outcome O] [--compiled-root-producer-seconds S] [--compiled-root-fallback-seconds S]
  prepared-env-report.rkt --aggregate DIR --out F [--filter-prefix P] [--campaign C]
  prepared-env-report.rkt --manifest F --check [--write-checksums]
  prepared-env-report.rkt --identity-emit --out F --os OS --os-image IMG --arch A --racket-version V \
  --racket-executable-digest D --lock-digest L --resolved-set-digest R --precompile-recipe-revision P \
  --policy-fingerprint PF --artifact-digest AD [--artifact-name-base B]
  prepared-env-report.rkt --identity-compare --expected F --observed F [--out VERDICT] [--consumer NAME]
  prepared-env-report.rkt --identity-fallback-record --out F --consumer NAME --reason REASON \
  [--identity-manifest F] [--created-at-utc T]
  prepared-env-report.rkt --consumers-check PATH
  prepared-env-report.rkt --savings-check PATH
  prepared-env-report.rkt --rollback-drill --consumers F --consumer NAME [--vars K=V,K=V] \
  [--event push|workflow_dispatch] [--producer-result success|skipped|failure]
  prepared-env-report.rkt --trial-assess --envelope F [--out VERDICT] [--expected-identity F] \
  [--producer-manifest F]
  prepared-env-report.rkt --containment-check PATH
"
   message)
  2)

;; ---------------------------------------------------------------------------
;; Mode: --emit-restore-record
;; ---------------------------------------------------------------------------

(define (do-emit args)
  (define out (assoc-value args "--out"))
  (unless (string? out)
    (exit (usage-fail "--emit-restore-record requires --out")))
  (define state (or (getenv "Q_PREPARED_ENV_STATE") "unknown"))
  (define restore-ms (or (env-positive-number "Q_PREPARED_ENV_RESTORE_MS") "unknown"))
  (define fallback-ms (or (env-positive-number "Q_PREPARED_ENV_FALLBACK_MS") "unknown"))
  (define producer-result (or (assoc-value args "--fast-env-producer-result") "unknown"))
  (define prepared-env-mode
    (or (getenv "PREPARED_ENV") (assoc-value args "--prepared-env-mode") "unknown"))
  (define wall-clock (or (number-arg args "--wall-clock-seconds") "unknown"))
  (define run-id-raw (or (assoc-value args "--run-id") "unknown"))
  (define shard-raw (or (assoc-value args "--shard") "unknown"))
  (define artifact-name (or (assoc-value args "--prepared-artifact-name") "unknown"))
  (define installer-sha (or (assoc-value args "--installer-sha256") "unknown"))
  (define cache-key
    (if (and (not (equal? artifact-name "unknown")) (not (equal? installer-sha "unknown")))
        (string-append artifact-name ":" installer-sha)
        "unknown"))
  (define-values (outcome fallback-cause) (classify-outcome state producer-result prepared-env-mode))
  (define record-source (or (assoc-value args "--record-source") "ci-emitted"))
  ;; W2 eager-compilation containment: the RUNTIME/STORE restore outcome
  ;; (fields above) is separate from the USABLE COMPILED-CODE outcome. A
  ;; successful restore restores the store but NOT usable eager compiled
  ;; code (the BUG-0065 purge removes workspace bytecode; the fast suite
  ;; lazily compiles from this checkout), while the full path eagerly
  ;; compiles current sources at the one controlled setup boundary.
  ;; Every field below is verbatim observed telemetry: "unknown" when the
  ;; caller could not observe it, never a fabricated number.
  (define compiled-code-outcome (or (assoc-value args "--compiled-code-outcome") "unknown"))
  (define eager-setup (or (number-arg args "--eager-setup-seconds") "unknown"))
  (define cache-state (or (assoc-value args "--cache-state") "unknown"))
  (define purge-zo (or (count-or-unknown (count-arg args "--purge-zo-count")) "unknown"))
  ;; W4 (issue #9690) guarded compiled-root activation telemetry: the
  ;; usable compiled ROOT outcome is a third axis, separate from the
  ;; store restore outcome and from eager compiled code. It splits the
  ;; pilot's cost surface so aggregation can attribute latency honestly:
  ;;   verified-root-hit   — this run's source-identical root resolved
  ;;                         and was mounted for this shard
  ;;   eager-fallback      — resolution failed and the ONE bounded eager
  ;;                         compile ran at the setup/gate boundary
  ;;   global-off          — the Q_CI_COMPILED_ROOT=off override won;
  ;;                         the root was never touched
  ;;   unavailable         — the producer lane never published a root
  ;; The producer cost (build+publish in the producer lane) and the
  ;; bounded fallback compile cost are separate fields; both stay
  ;; "unknown" unless actually observed, never a fabricated zero.
  (define root-outcome (or (assoc-value args "--compiled-root-outcome") "unknown"))
  (unless (member root-outcome
                  (list "verified-root-hit" "eager-fallback" "global-off" "unavailable" "unknown"))
    (exit
     (usage-fail
      (format
       "--compiled-root-outcome must be one of verified-root-hit|eager-fallback|global-off|unavailable|unknown (got ~s)"
       root-outcome))))
  (define root-producer-seconds (or (number-arg args "--compiled-root-producer-seconds") "unknown"))
  (define root-fallback-seconds (or (number-arg args "--compiled-root-fallback-seconds") "unknown"))
  (for ([pair (in-list (list (cons "--compiled-root-producer-seconds" root-producer-seconds)
                             (cons "--compiled-root-fallback-seconds" root-fallback-seconds)))])
    (unless (or (equal? (cdr pair) "unknown") (and (real? (cdr pair)) (positive? (cdr pair))))
      (exit (usage-fail (format "~a must be a positive number (seconds) when given, not ~s"
                                (car pair)
                                (cdr pair))))))
  (define record
    (json-obj (cons 'schema "prepared-env-restore-record")
              (cons 'run-id (or (string->number run-id-raw) run-id-raw))
              (cons 'head-sha (or (assoc-value args "--head-sha") "unknown"))
              (cons 'created-at-utc (or (assoc-value args "--created-at-utc") "unknown"))
              (cons 'shard (or (string->number shard-raw) shard-raw))
              (cons 'prepared-env-mode prepared-env-mode)
              (cons 'fast-env-producer-result producer-result)
              (cons 'raw-state state)
              (cons 'outcome outcome)
              (if fallback-cause
                  (cons 'fallback-cause fallback-cause)
                  (cons 'record-source record-source))
              (cons 'restore-ms restore-ms)
              (cons 'fallback-ms fallback-ms)
              (cons 'wall-clock-seconds wall-clock)
              (cons 'compiled-code-outcome compiled-code-outcome)
              (cons 'eager-setup-seconds eager-setup)
              (cons 'cache-state cache-state)
              (cons 'purge-zo-count purge-zo)
              ;; W4 pilot: separate usable-root hit, producer cost and
              ;; bounded eager-fallback compile cost from the restore
              ;; fields above (honesty: "unknown" when unobserved).
              (cons 'compiled-root-outcome root-outcome)
              (cons 'compiled-root-producer-seconds root-producer-seconds)
              (cons 'compiled-root-fallback-seconds root-fallback-seconds)
              (cons 'cache-key cache-key)
              (cons 'sha-context (or (assoc-value args "--head-sha") "unknown"))))
  (write-json-file out record)
  (printf "prepared-env-report: restore record written to ~a (outcome: ~a)\n" out outcome)
  0)

;; ---------------------------------------------------------------------------
;; Mode: --aggregate
;; ---------------------------------------------------------------------------

(define (record-sort-key rec)
  (list (let ([n (alist-ref rec 'run-id)]) (if (real? n) n 0))
        (let ([n (alist-ref rec 'shard)]) (if (real? n) n 0))))

(define (key<? a b)
  (cond
    [(null? a) #f]
    [(null? b) #t]
    [(< (car a) (car b)) #t]
    [(> (car a) (car b)) #f]
    [else (key<? (cdr a) (cdr b))]))

(define (normalize-input-record h)
  (define-values (outcome fallback-cause)
    ;; Emitted records carry the raw CI state under `raw-state`; hand-fed
    ;; fixtures may use `state`. Both are the same observed telemetry.
    (classify-outcome (let ([st (hash-ref h 'state #f)])
                        (if st
                            st
                            (hash-ref-unknown h 'raw-state)))
                      (hash-ref-unknown h 'fast-env-producer-result)
                      (hash-ref-unknown h 'prepared-env-mode)))
  (json-obj (cons 'run-id (hash-ref-unknown h 'run-id))
            (cons 'head-sha (hash-ref-unknown h 'head-sha))
            (cons 'shard (hash-ref-unknown h 'shard))
            (cons 'created-at-utc (hash-ref-unknown h 'created-at-utc))
            (cons 'prepared-env-mode (hash-ref-unknown h 'prepared-env-mode))
            (cons 'outcome outcome)
            (if fallback-cause
                (cons 'fallback-cause fallback-cause)
                (cons 'record-source (hash-ref-unknown h 'record-source)))
            (cons 'restore-ms (duration-or-unknown (hash-ref-unknown h 'restore-ms)))
            (cons 'fallback-ms (duration-or-unknown (hash-ref-unknown h 'fallback-ms)))
            (cons 'wall-clock-seconds (duration-or-unknown (hash-ref-unknown h 'wall-clock-seconds)))
            ;; W2 eager-compilation containment: carry the separate
            ;; usable-compiled-code outcome and its measurements through
            ;; aggregation so aggregate windows keep the full picture
            ;; (unknown stays unknown — never zero-filled).
            (cons 'compiled-code-outcome (hash-ref-unknown h 'compiled-code-outcome))
            (cons 'eager-setup-seconds
                  (let ([v (hash-ref h 'eager-setup-seconds #f)])
                    (if v
                        (duration-or-unknown v)
                        "unknown")))
            (cons 'cache-state (hash-ref-unknown h 'cache-state))
            (cons 'purge-zo-count
                  (let ([v (hash-ref h 'purge-zo-count #f)])
                    (if v
                        (count-or-unknown v)
                        "unknown")))
            ;; W4 pilot: carry the compiled-root fields through
            ;; aggregation so the report keeps the root-hit/fallback
            ;; picture (unknown stays unknown — never zero-filled).
            (cons 'compiled-root-outcome (hash-ref-unknown h 'compiled-root-outcome))
            (cons 'compiled-root-producer-seconds
                  (let ([v (hash-ref h 'compiled-root-producer-seconds #f)])
                    (if v
                        (duration-or-unknown v)
                        "unknown")))
            (cons 'compiled-root-fallback-seconds
                  (let ([v (hash-ref h 'compiled-root-fallback-seconds #f)])
                    (if v
                        (duration-or-unknown v)
                        "unknown")))
            (cons 'cache-key
                  ;; Emitted records already carry the composed cache key; only
                  ;; recompose when the input carries the raw components instead.
                  (let ([k (hash-ref h 'cache-key #f)])
                    (if k
                        k
                        (string-append (hash-ref-unknown h 'prepared-artifact-name)
                                       ":"
                                       (hash-ref-unknown h 'installer-sha256)))))
            (cons 'sha-context (hash-ref-unknown h 'head-sha))
            ;; The raw CI state is provenance: carry it through so aggregates stay
            ;; traceable to the exact telemetry the workflow emitted.
            (cons 'raw-state
                  (let ([rs (hash-ref h 'raw-state #f)])
                    (if rs
                        rs
                        (hash-ref-unknown h 'state))))))

(define (outcome-count records outcome)
  (for/sum ([rec (in-list records)]) (if (equal? (alist-ref rec 'outcome) outcome) 1 0)))

(define (fallback-cause-alist records)
  (define causes
    (remove-duplicates (for/list ([rec (in-list records)]
                                  #:when (member (alist-ref rec 'outcome)
                                                 (list "rebuilt" "fallback")))
                         (alist-ref rec 'fallback-cause))))
  (for/list ([cause (in-list (sort causes string<?))])
    (cons cause
          (for/sum ([rec (in-list records)])
                   (if (equal? (alist-ref rec 'fallback-cause) cause) 1 0)))))

(define (gate-verdict v r f)
  (define denom (+ v r f))
  (cond
    [(zero? denom) "insufficient-data"]
    [(>= (* 100.0 (/ v denom)) 95.0) "pass"]
    [else "fallback-causes-named"]))

(define (do-aggregate args)
  (define dir (assoc-value args "--aggregate"))
  (define out (assoc-value args "--out"))
  (unless (and (string? dir) (string? out))
    (exit (usage-fail "--aggregate requires --aggregate DIR and --out F")))
  (define prefix (or (assoc-value args "--filter-prefix") ""))
  (define campaign (or (assoc-value args "--campaign") "v1.00.25"))
  ;; Optional honest provenance override for the window basis: when the
  ;; committed window is reconstructed from real run logs (jobs API step
  ;; wall-clocks) instead of wiring-emitted records, the report must say
  ;; exactly that instead of claiming the wiring emitted it.
  ;; `--basis` is free prose that may contain spaces: consume every token up
  ;; to the next `--flag`, not just the immediately following one.
  (define basis-override
    (let ([tail (member "--basis" args)])
      (let gather ([xs (if tail
                           (cdr tail)
                           '())]
                   [acc '()])
        (cond
          [(null? xs)
           (if (null? acc)
               #f
               (string-join (reverse acc) " "))]
          [(string-prefix? (car xs) "--")
           (if (null? acc)
               #f
               (string-join (reverse acc) " "))]
          [else (gather (cdr xs) (cons (car xs) acc))]))))
  (define files
    (for/list ([p (in-list (directory-list dir))]
               #:when (and (file-exists? (build-path dir p))
                           (string-prefix? (path->string p) prefix)
                           (string-suffix? (path->string p) ".json")))
      (build-path dir p)))
  (define raw-records
    (for/list ([f (in-list files)])
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (with-input-from-file f read-json))))
  (define records
    (sort (for/list ([h (in-list raw-records)]
                     #:when (hash? h))
            (normalize-input-record h))
          key<?
          #:key record-sort-key))
  (define verified (outcome-count records "verified"))
  (define rebuilt (outcome-count records "rebuilt"))
  (define fallback (outcome-count records "fallback"))
  (define unknown (outcome-count records "unknown"))
  (define denom (+ verified rebuilt fallback))
  (define rate
    (if (zero? denom)
        "unknown"
        (* 1.0 (/ verified denom))))
  (define timestamps
    (for/list ([rec (in-list records)]
               #:when (string? (alist-ref rec 'created-at-utc))
               #:unless (equal? (alist-ref rec 'created-at-utc) "unknown"))
      (alist-ref rec 'created-at-utc)))
  ;; ISO-8601 UTC stamps sort lexicographically; min/max via string order.
  (define window-start
    (if (null? timestamps)
        "unknown"
        (car (sort timestamps string<?))))
  (define window-end
    (if (null? timestamps)
        "unknown"
        (car (reverse (sort timestamps string<?)))))
  ;; Fresh setup+execution measurements, grouped per run. The critical
  ;; path is the slowest shard; its wall clock is the execution component
  ;; and its restore_ms is the setup component. Values the telemetry does
  ;; not carry stay "unknown" — never zero, never historical numbers.
  (define runs
    (remove-duplicates (for/list ([rec (in-list records)])
                         (alist-ref rec 'run-id))))
  (define samples
    (for/list ([rid (in-list (sort runs (lambda (a b) (< (if (real? a) a 0) (if (real? b) b 0)))))])
      (define run-recs
        (for/list ([rec (in-list records)]
                   #:when (equal? (alist-ref rec 'run-id) rid))
          rec))
      (define wall-recs
        (for/list ([rec (in-list run-recs)]
                   #:when (real? (alist-ref rec 'wall-clock-seconds)))
          rec))
      (define critical
        (if (null? wall-recs)
            #f
            (argmax (lambda (rec) (alist-ref rec 'wall-clock-seconds)) wall-recs)))
      (define wall
        (if critical
            (alist-ref critical 'wall-clock-seconds)
            "unknown"))
      (define restore-ms
        (if critical
            (alist-ref critical 'restore-ms)
            "unknown"))
      (define setup-plus-exec
        (if (and critical (real? wall) (real? restore-ms))
            (* 1.0 (+ wall (/ restore-ms 1000)))
            "unknown"))
      ;; W4 pilot: the FULL critical path includes the pilot's producer
      ;; publication cost and the shard's bounded eager-fallback compile
      ;; when the root missed. Each component stays "unknown" when the
      ;; telemetry did not observe it; the sum is only computed when every
      ;; component is known (never partially zero-filled).
      (define producer-s
        (if critical
            (alist-ref critical 'compiled-root-producer-seconds)
            "unknown"))
      (define fallback-s
        (if critical
            (alist-ref critical 'compiled-root-fallback-seconds)
            "unknown"))
      (define full-critical-path
        (if (and (real? setup-plus-exec) (real? producer-s) (real? fallback-s))
            (* 1.0 (+ setup-plus-exec producer-s fallback-s))
            "unknown"))
      (json-obj (cons 'run-id rid)
                (cons 'head-sha
                      (if critical
                          (alist-ref critical 'head-sha)
                          "unknown"))
                (cons 'slowest-shard-execution-seconds wall)
                (cons 'critical-path-restore-ms restore-ms)
                (cons 'setup-plus-execution-seconds setup-plus-exec)
                (cons 'compiled-root-outcome
                      (if critical
                          (alist-ref critical 'compiled-root-outcome)
                          "unknown"))
                (cons 'compiled-root-producer-seconds producer-s)
                (cons 'compiled-root-fallback-seconds fallback-s)
                (cons 'full-critical-path-seconds full-critical-path))))
  (define report
    (json-obj
     (cons 'schema-version 1)
     (cons 'kind "prepared-env-restore-report")
     (cons 'campaign campaign)
     (cons 'report-id (string-append campaign "-prepared-env"))
     (cons
      'window
      (json-obj
       (cons 'start-utc window-start)
       (cons 'end-utc window-end)
       (cons 'record-count (length records))
       (cons
        'basis
        (or
         basis-override
         "machine-readable prepared-env-restore records emitted by the W5 ci.yml wiring from \
         real CI runs on the activated defaults (test-results-fast-* artifacts)"))))
     (cons 'restores (apply json-arr records))
     (cons 'observation
           (json-obj (cons 'counts
                           (json-obj (cons 'verified verified)
                                     (cons 'rebuilt rebuilt)
                                     (cons 'fallback fallback)
                                     (cons 'unknown unknown)))
                     (cons 'rate-denominator denom)
                     (cons 'verified-restore-rate rate)
                     (cons 'gate
                           (json-obj (cons 'threshold-percent 95)
                                     (cons 'verdict (gate-verdict verified rebuilt fallback))
                                     (cons 'fallback-causes
                                           (apply json-obj (fallback-cause-alist records)))))))
     (cons
      'fresh-measurements
      (json-obj
       (cons 'label "fresh measurements")
       (cons
        'historical-note
        "The v1.00.11 baseline 488.0 s and the v1.00.16 setup+execution 627.0 s are recorded history; \
        this report contains only fresh measurements taken on the current tree with the same commands and profiles. \
        Historical numbers are referenced as history and are never presented as current values.")
       (cons
        'recipe
        "Per run: critical path = slowest test-results-fast shard wall_clock_seconds \
        (suite fast, 3 shards x 4 workers, FAST_SHARD_COUNT=3); setup component = that shard's prepared_environment restore_ms; \
        both are reported and their sum as setup-plus-execution-seconds. Missing telemetry stays unknown.")
       (cons 'samples (apply json-arr samples))))))
  (write-json-file out report)
  ;; Bind the aggregate report to a SHA256SUMS file so the durable
  ;; artifact round-trips through --check (checksum-bound reporting).
  (define out-dir (path-only out))
  (when out-dir
    (with-output-to-file
     (build-path out-dir "SHA256SUMS")
     (lambda ()
       (display
        (string-append (sha256-hex-of-file out) "  " (path->string (file-name-from-path out)) "\n")))
     #:exists 'replace))
  (printf "prepared-env-report: aggregated ~a restore records into ~a (verified: ~a/~a)\n"
          (length records)
          out
          verified
          denom)
  0)

;; ---------------------------------------------------------------------------
;; Mode: --manifest F --check [--write-checksums]
;; ---------------------------------------------------------------------------

(define (positive-real-or-unknown? v)
  (or (and (real? v) (positive? v)) (equal? v "unknown")))

(define (non-empty-string? v)
  (and (string? v) (positive? (string-length v))))

(define (sha256-hex-of-file path)
  (hex-encode (sha256 (file->bytes path))))

(define (do-check args)
  (define manifest (assoc-value args "--manifest"))
  (unless (string? manifest)
    (exit (usage-fail "--check requires --manifest F")))
  (define write-checksums? (has-flag? args "--write-checksums"))
  (define violations '())
  (define (violate fmt . vs)
    (set! violations (cons (apply format fmt vs) violations)))
  (define report
    (with-handlers ([exn:fail? (lambda (e)
                                 (violate "manifest is not parseable JSON: ~a" (exn-message e))
                                 #f)])
      (with-input-from-file manifest read-json)))
  (when (hash? report)
    (unless (equal? (hash-ref report 'schema-version #f) 1)
      (violate "schema-version must be 1"))
    (unless (equal? (hash-ref report 'kind #f) "prepared-env-restore-report")
      (violate "kind must be prepared-env-restore-report"))
    (define restores (hash-ref report 'restores #f))
    (unless (list? restores)
      (violate "restores must be a list"))
    (when (list? restores)
      (for ([r (in-list restores)]
            [i (in-naturals)])
        (unless (hash? r)
          (violate "restore ~a: not an object" i))
        (when (hash? r)
          (define outcome (hash-ref r 'outcome #f))
          (unless (member outcome (list "verified" "rebuilt" "fallback" "unknown"))
            (violate "restore ~a: outcome ~s is outside verified|rebuilt|fallback|unknown" i outcome))
          (define cause (hash-ref r 'fallback-cause #f))
          (cond
            [(equal? outcome "verified")
             (when cause
               (violate "restore ~a: verified records must not carry a fallback cause" i))]
            [(member outcome (list "rebuilt" "fallback"))
             (unless (non-empty-string? cause)
               (violate "restore ~a: outcome ~a must name its fallback cause" i outcome))]
            [else (void)])
          (for ([field (in-list (list 'restore-ms 'fallback-ms 'wall-clock-seconds))])
            (define v (hash-ref r field #f))
            (unless (positive-real-or-unknown? v)
              (violate
               "restore ~a: ~a must be a positive number or the string \"unknown\", never zero or null (got ~s)"
               i
               field
               v)))
          (unless (non-empty-string? (hash-ref r 'sha-context #f))
            (violate "restore ~a: sha-context must be a non-empty string" i))
          (unless (non-empty-string? (hash-ref r 'cache-key #f))
            (violate "restore ~a: cache-key must be a non-empty string" i))
          ;; W4 pilot fields: validated when present so legacy committed
          ;; reports round-trip, while any record that DOES carry the
          ;; compiled-root telemetry stays honest (enum outcome; costs
          ;; positive-or-unknown, never a fabricated zero or null).
          (define root-outcome (hash-ref r 'compiled-root-outcome #f))
          (when root-outcome
            (unless (member
                     root-outcome
                     (list "verified-root-hit" "eager-fallback" "global-off" "unavailable" "unknown"))
              (violate
               "restore ~a: compiled-root-outcome ~s is outside verified-root-hit|eager-fallback|global-off|unavailable|unknown"
               i
               root-outcome)))
          (for ([field (in-list (list 'compiled-root-producer-seconds
                                      'compiled-root-fallback-seconds))])
            (define v (hash-ref r field #f))
            (when v
              (unless (positive-real-or-unknown? v)
                (violate
                 "restore ~a: ~a must be a positive number or the string \"unknown\", never zero or null (got ~s)"
                 i
                 field
                 v)))))))
    (define recs
      (if (list? restores)
          restores
          '()))
    (define verified
      (for/sum ([r (in-list recs)] #:when (and (hash? r)
                                               (equal? (hash-ref r 'outcome #f) "verified")))
               1))
    (define rebuilt
      (for/sum ([r (in-list recs)] #:when (and (hash? r) (equal? (hash-ref r 'outcome #f) "rebuilt")))
               1))
    (define fallback
      (for/sum ([r (in-list recs)] #:when (and (hash? r)
                                               (equal? (hash-ref r 'outcome #f) "fallback")))
               1))
    (define unknown
      (for/sum ([r (in-list recs)] #:when (and (hash? r) (equal? (hash-ref r 'outcome #f) "unknown")))
               1))
    (define denom (+ verified rebuilt fallback))
    (define obs (hash-ref report 'observation #f))
    (if (hash? obs)
        (let ()
          (define counts (hash-ref obs 'counts #f))
          (unless (hash? counts)
            (violate "observation.counts must be an object"))
          (when (hash? counts)
            (for ([outcome (in-list (list 'verified 'rebuilt 'fallback 'unknown))]
                  [tally (in-list (list verified rebuilt fallback unknown))])
              (unless (equal? (hash-ref counts outcome -1) tally)
                (violate "observation.counts.~a says ~s but the records say ~a"
                         outcome
                         (hash-ref counts outcome -1)
                         tally))))
          (unless (equal? (hash-ref obs 'rate-denominator #f) denom)
            (violate "rate-denominator says ~s but the records imply ~a"
                     (hash-ref obs 'rate-denominator #f)
                     denom))
          (define stated-rate (hash-ref obs 'verified-restore-rate #f))
          (cond
            [(zero? denom)
             (unless (equal? stated-rate "unknown")
               (violate
                "verified-restore-rate must be \"unknown\" when there is no rate denominator (got ~s)"
                stated-rate))]
            [(not (real? stated-rate))
             (violate "verified-restore-rate must be a number (got ~s)" stated-rate)]
            [(> (abs (- stated-rate (* 1.0 (/ verified denom)))) 1e-9)
             (violate "verified-restore-rate ~s is inconsistent with ~a/~a"
                      stated-rate
                      verified
                      denom)])
          (define gate (hash-ref obs 'gate #f))
          (if (hash? gate)
              (let ()
                (unless (equal? (hash-ref gate 'threshold-percent #f) 95)
                  (violate "gate.threshold-percent must be 95"))
                (define expected-verdict (gate-verdict verified rebuilt fallback))
                (unless (equal? (hash-ref gate 'verdict #f) expected-verdict)
                  (violate "gate.verdict says ~s but the arithmetic says ~s"
                           (hash-ref gate 'verdict #f)
                           expected-verdict))
                (define expected-causes
                  (for/fold ([acc (hash)])
                            ([r (in-list recs)]
                             #:when (and (hash? r)
                                         (member (hash-ref r 'outcome #f)
                                                 (list "rebuilt" "fallback"))))
                    (hash-update acc (string->symbol (hash-ref r 'fallback-cause "unknown")) add1 0)))
                (define stated-causes (hash-ref gate 'fallback-causes #f))
                (unless (hash? stated-causes)
                  (violate "gate.fallback-causes must be an object"))
                (when (hash? stated-causes)
                  (for ([k (in-list (hash-keys stated-causes))])
                    (unless (equal? (hash-ref stated-causes k -1) (hash-ref expected-causes k 0))
                      (violate "gate.fallback-causes[~s] disagrees with the records" k)))
                  (for ([k (in-list (hash-keys expected-causes))])
                    (unless (hash-has-key? stated-causes k)
                      (violate "gate.fallback-causes is missing named cause ~s" k)))))
              (violate "observation.gate must be an object"))
          (define fresh (hash-ref report 'fresh-measurements #f))
          (unless (and (hash? fresh)
                       (equal? (hash-ref fresh 'label #f) "fresh measurements")
                       (list? (hash-ref fresh 'samples #f))
                       (non-empty-string? (hash-ref fresh 'historical-note #f)))
            (violate
             "fresh-measurements must label samples as fresh measurements with a historical note")))
        (violate "observation must be an object")))
  ;; SHA256SUMS binding: write first when requested, then validate.
  (define sums-path (build-path (path-only manifest) "SHA256SUMS"))
  (when write-checksums?
    (with-output-to-file sums-path
                         (lambda ()
                           (display (string-append (sha256-hex-of-file manifest)
                                                   "  "
                                                   (path->string (file-name-from-path manifest))
                                                   "\n")))
                         #:exists 'replace))
  (unless (file-exists? sums-path)
    (violate "SHA256SUMS is missing next to the manifest; bind it with --write-checksums"))
  (when (file-exists? sums-path)
    (define actual (sha256-hex-of-file manifest))
    (define found
      (for/first ([line (in-list (file->lines sums-path))]
                  #:when (string? line)
                  [parts (in-value (string-split line))]
                  #:when (and (>= (length parts) 2)
                              (equal? (second parts) (path->string (file-name-from-path manifest)))))
        (first parts)))
    (unless (and (string? found) (equal? found actual))
      (violate "SHA256SUMS does not match the manifest bytes (expected ~a)" actual)))
  (cond
    [(null? violations)
     (printf "prepared-env-report: PASS ~a\n" manifest)
     0]
    [else
     (fprintf (current-error-port) "prepared-env-report: FAILED ~a\n" manifest)
     (for ([v (in-list (reverse violations))])
       (fprintf (current-error-port) "  - ~a\n" v))
     1]))

;; ---------------------------------------------------------------------------
;; W6 modes: the prepared-environment IDENTITY MANIFEST (spec §6 W4 work
;; item 1: immutable identity = OS image, architecture, Racket version +
;; executable digest, package lock/resolved set, precompile recipe
;; revision, relevant policy, artifact digest).
;;
;;   --identity-emit          write one identity manifest (save side and
;;                            expected-side derivation share this mode)
;;   --identity-compare       compare expected vs observed; ANY mismatch is
;;                            a loud, counted cold fallback (never silent)
;;   --identity-fallback-record  emit the counted fallback record
;;   --consumers-check        fail-closed validation of consumers.json
;;   --savings-check          fail-closed validation of setup-savings.json
;;   --rollback-drill         evaluate one consumer's one-command rollback
;;
;; Honesty rules: digest fields must be well-formed 64-hex SHA-256 values —
;; a missing or malformed digest is a hard usage failure, never an invented
;; value; distinct identity dimensions always derive distinct artifact
;; identities, so a distinct environment can never cross-reuse an artifact
;; by name; and the compare fails closed on missing fields.
;; ---------------------------------------------------------------------------

(define identity-dimensions
  (list "os"
        "os-image"
        "arch"
        "racket-version"
        "installer-sha256"
        "racket-executable-digest"
        "lock-digest"
        "resolved-set-digest"
        "precompile-recipe-revision"
        "policy-fingerprint"))

(define identity-digest-dimensions
  (list "installer-sha256"
        "racket-executable-digest"
        "lock-digest"
        "resolved-set-digest"
        "artifact-digest"))

(define (hex-digest? v)
  (and (string? v) (regexp-match? #px"^[0-9a-f]{64}$" v)))

(define (sha256-hex-of-string s)
  (hex-encode (sha256 (string->bytes/utf-8 s))))

;; Canonical identity string: the ten dimensions in their fixed order as
;; k=v lines. The artifact identity is derived from this form, so ANY
;; dimension difference (including one) yields a different artifact
;; identity — distinct environments cannot share an artifact identity.
(define (identity-canonical fields)
  (string-join (for/list ([dim (in-list identity-dimensions)])
                 (format "~a=~a" dim (hash-ref fields (string->symbol dim))))
               "\n"))

(define (identity-artifact-name base fields)
  (format "~a-~a" base (substring (sha256-hex-of-string (identity-canonical fields)) 0 16)))

(define (identity-manifest-json artifact-name-base fields)
  (json-obj (cons 'schema "prepared-env-identity@2")
            (cons 'artifact-name-base artifact-name-base)
            (cons 'artifact-identity (identity-artifact-name artifact-name-base fields))
            (cons 'fields
                  (apply json-obj
                         (for/list ([dim (in-list (append identity-dimensions
                                                          (list "artifact-digest")))])
                           (cons (string->symbol dim) (hash-ref fields (string->symbol dim))))))))

(define (do-identity-emit args)
  (define out (assoc-value args "--out"))
  (unless (string? out)
    (exit (usage-fail "--identity-emit requires --out F")))
  (define artifact-base (or (assoc-value args "--artifact-name-base") "prepared-env"))
  (define fields (make-hash))
  (for ([dim (in-list identity-dimensions)])
    (define flag (string-append "--" dim))
    (define raw (assoc-value args flag))
    (unless (string? raw)
      (exit (usage-fail (string-append "--identity-emit requires " flag))))
    (hash-set! fields (string->symbol dim) raw))
  ;; The artifact digest is a manifest dimension but not part of the
  ;; environment profile: two environments are distinct iff one of the ten
  ;; profile dimensions differs. The digest must still be well-formed when
  ;; provided — fail closed instead of inventing one.
  (define artifact-digest (assoc-value args "--artifact-digest"))
  (unless (and (string? artifact-digest) (hex-digest? artifact-digest))
    (exit (usage-fail "--identity-emit requires a well-formed 64-hex --artifact-digest")))
  (for ([dim (in-list identity-digest-dimensions)])
    (unless (or (equal? dim "artifact-digest") (hex-digest? (hash-ref fields (string->symbol dim))))
      (exit (usage-fail (format "--identity-emit: ~a must be a well-formed 64-hex digest" dim)))))
  (for ([dim (in-list
              (list "os" "arch" "racket-version" "precompile-recipe-revision" "policy-fingerprint"))])
    (unless (positive? (string-length (hash-ref fields (string->symbol dim))))
      (exit (usage-fail (format "--identity-emit: ~a must be a non-empty string" dim)))))
  (hash-set! fields 'artifact-digest artifact-digest)
  (write-json-file out (identity-manifest-json artifact-base fields))
  (printf "prepared-env-report: identity manifest written to ~a (artifact identity: ~a)\n"
          out
          (identity-artifact-name artifact-base fields))
  0)

(define (read-identity-manifest! path)
  (define doc
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (exit (die-usage
                              (format "--identity-compare: cannot read identity manifest ~a: ~a"
                                      path
                                      (exn-message e)))))])
      (with-input-from-file path read-json)))
  (unless (and (hash? doc)
               (equal? (hash-ref doc 'schema #f) "prepared-env-identity@2")
               (hash? (hash-ref doc 'fields #f)))
    (exit (die-usage (format "--identity-compare: ~a is not a prepared-env-identity@2 manifest"
                             path))))
  (define fields (hash-ref doc 'fields))
  (for ([dim (in-list identity-dimensions)])
    (unless (hash-has-key? fields (string->symbol dim))
      ;; Fail closed: a manifest that does not fully describe the identity
      ;; is never silently accepted.
      (exit (die-usage (format "--identity-compare: manifest ~a is missing dimension ~a" path dim)))))
  fields)

(define (die-usage message)
  (fprintf (current-error-port) "prepared-env-report: ~a\n" message)
  2)

(define (do-identity-compare args)
  (define expected-path (assoc-value args "--expected"))
  (define observed-path (assoc-value args "--observed"))
  (define out (assoc-value args "--out"))
  (define consumer (or (assoc-value args "--consumer") "unknown"))
  (unless (and (string? expected-path) (string? observed-path))
    (exit (usage-fail "--identity-compare requires --expected F and --observed F")))
  (define expected (read-identity-manifest! expected-path))
  (define observed (read-identity-manifest! observed-path))
  (define mismatches
    (for/list ([dim (in-list identity-dimensions)]
               #:when (not (equal? (hash-ref expected (string->symbol dim))
                                   (hash-ref observed (string->symbol dim)))))
      (json-obj (cons 'field dim)
                (cons 'expected (hash-ref expected (string->symbol dim)))
                (cons 'observed (hash-ref observed (string->symbol dim))))))
  (define artifact-name-expected (identity-artifact-name "prepared-env" expected))
  (define artifact-name-observed (identity-artifact-name "prepared-env" observed))
  (define mismatched?
    (or (pair? mismatches) (not (equal? artifact-name-expected artifact-name-observed))))
  (define warning
    (format
     "::warning::prepared-environment identity mismatch for ~a: ~a; falling back to the full cold setup path (counted, never silent)"
     consumer
     (if (null? mismatches)
         (format "artifact identity ~a != ~a" artifact-name-expected artifact-name-observed)
         (string-join (for/list ([m (in-list mismatches)])
                        (format "~a: expected ~s, observed ~s"
                                (cdr (assoc 'field (cdr m)))
                                (cdr (assoc 'expected (cdr m)))
                                (cdr (assoc 'observed (cdr m)))))
                      "; "))))
  (define verdict
    (json-obj (cons 'schema "prepared-env-identity-verdict@1")
              (cons 'consumer consumer)
              (cons 'expected-artifact-identity artifact-name-expected)
              (cons 'observed-artifact-identity artifact-name-observed)
              (cons 'verdict (if mismatched? "mismatch" "verified"))
              (cons 'mismatch-count (length mismatches))
              (cons 'mismatches (apply json-arr mismatches))
              (cons 'fallback
                    (json-obj (cons 'required mismatched?)
                              (cons 'kind "cold-full-path")
                              (cons 'loud #t)
                              (cons 'counted #t)
                              (cons 'warning warning)
                              (cons 'stamp "prepared-env-identity-fallback-stamp.json")))))
  (when out
    (write-json-file out verdict))
  (when mismatched?
    (displayln warning))
  (printf "prepared-env-report: identity compare for ~a: ~a (~a mismatching dimension(s))\n"
          consumer
          (if mismatched? "MISMATCH" "verified")
          (length mismatches))
  (if mismatched? 1 0))

(define (do-identity-fallback-record args)
  (define out (assoc-value args "--out"))
  (unless (string? out)
    (exit (usage-fail "--identity-fallback-record requires --out F")))
  (define consumer (or (assoc-value args "--consumer") "unknown"))
  (define reason (assoc-value args "--reason"))
  (unless (and (string? reason) (positive? (string-length reason)))
    (exit (usage-fail
           "--identity-fallback-record requires a non-empty --reason (never an unnamed fallback)")))
  (define manifest (assoc-value args "--identity-manifest"))
  (define observed-identity
    (if manifest
        (let ([fields (read-identity-manifest! manifest)])
          (identity-artifact-name "prepared-env" fields))
        "unknown"))
  (write-json-file out
                   (json-obj (cons 'schema "prepared-env-fallback-record@1")
                             (cons 'consumer consumer)
                             (cons 'fallback #t)
                             (cons 'counted #t)
                             (cons 'loud #t)
                             (cons 'reason reason)
                             (cons 'observed-artifact-identity observed-identity)
                             (cons 'created-at-utc
                                   (or (assoc-value args "--created-at-utc") "unknown"))))
  (printf "prepared-env-report: counted fallback record written to ~a (consumer ~a, reason ~a)\n"
          out
          consumer
          reason)
  0)

;; ---------------------------------------------------------------------------
;; W6 modes: consumer matrix + savings honesty checks + rollback drill
;; ---------------------------------------------------------------------------

(define (consumers-violations doc)
  (define violations '())
  (define (violate fmt . vs)
    (set! violations (cons (apply format fmt vs) violations)))
  (cond
    [(not (hash? doc))
     (violate "consumers document is not a JSON object")
     violations]
    [else
     (unless (equal? (hash-ref doc 'schema #f) "prepared-env-consumers@2")
       (violate "schema must be prepared-env-consumers@2"))
     (unless (non-empty-string? (hash-ref doc 'wave #f))
       (violate "wave must be a non-empty string"))
     (define dims (hash-ref doc 'identity-dimensions #f))
     (unless (equal? dims identity-dimensions)
       (violate "identity-dimensions must be exactly the ten canonical dimensions in order"))
     (define producer (hash-ref doc 'producer #f))
     (unless (and (hash? producer)
                  (hash? (hash-ref producer 'env-profile #f))
                  (non-empty-string? (hash-ref producer 'artifact-name #f)))
       (violate "producer must carry an env-profile object and a non-empty artifact-name"))
     (define producer-profile
       (if (and producer (hash? producer))
           (hash-ref producer 'env-profile (hash))
           (hash)))
     (define consumers (hash-ref doc 'consumers #f))
     (unless (and (list? consumers) (pair? consumers))
       (violate "consumers must be a non-empty list"))
     (define seen (hash))
     (when (list? consumers)
       (for ([c (in-list consumers)]
             [i (in-naturals)])
         (cond
           [(not (hash? c)) (violate "consumer ~a: not an object" i)]
           [else
            (define name (hash-ref c 'consumer #f))
            (unless (non-empty-string? name)
              (violate "consumer ~a: missing consumer name" i))
            (when (and (string? name) (hash-has-key? seen name))
              (violate "consumer ~a: duplicate consumer entry" name))
            (when (string? name)
              (set! seen (hash-set seen name #t)))
            (unless (non-empty-string? (hash-ref c 'workflow #f))
              (violate "consumer ~a: missing workflow" name))
            (define profile (hash-ref c 'env-profile #f))
            (unless (and (hash? profile)
                         (for/and ([k (in-list (list 'os 'arch 'racket-version 'policy))])
                           (non-empty-string? (hash-ref profile k #f))))
              (violate "consumer ~a: env-profile must carry non-empty os/arch/racket-version/policy"
                       name))
            (define activation (hash-ref c 'activation #f))
            (unless (member activation (list "activated" "deferred"))
              (violate "consumer ~a: activation must be activated or deferred" name))
            (unless (non-empty-string? (hash-ref c 'reason #f))
              (violate "consumer ~a: every activation decision names its reason" name))
            (define rollback (hash-ref c 'rollback #f))
            (unless (and (string? rollback)
                         (positive? (string-length rollback))
                         (not (string-contains? rollback "\n")))
              (violate "consumer ~a: rollback must be a one-command (single-line) string" name))
            ;; The core no-cross-reuse invariant: only a PROVABLY identical
            ;; env-profile may be activated, and a distinct profile must
            ;; carry its own artifact identity (never the producer's).
            (when (equal? activation "activated")
              (unless (and (hash? profile) (equal? profile producer-profile))
                (violate
                 "consumer ~a: activated with an env-profile distinct from the producer — distinct"
                 "Racket/platform/policy environments must stay deferred or separate"
                 name))
              (unless (equal? (hash-ref c 'artifact-identity #f)
                              (hash-ref producer 'artifact-identity #f))
                (violate
                 "consumer ~a: activated consumer must reference the producer artifact identity"
                 name)))
            (when (and (hash? profile)
                       (not (equal? profile producer-profile))
                       (equal? (hash-ref c 'artifact-identity #f)
                               (hash-ref producer 'artifact-identity #f)))
              (violate
               "consumer ~a: distinct env-profile shares the producer artifact identity — cross-environment reuse is prohibited"
               name))]))
       (define counts (hash-ref doc 'counts #f))
       (unless (and (hash? counts)
                    (equal? (hash-ref counts 'activated #f)
                            (for/sum ([c
                                       (in-list (if (list? consumers)
                                                    consumers
                                                    (list)))]
                                      #:when (equal? (hash-ref c 'activation #f) "activated"))
                                     1))
                    (equal? (hash-ref counts 'deferred #f)
                            (for/sum ([c
                                       (in-list (if (list? consumers)
                                                    consumers
                                                    (list)))]
                                      #:when (equal? (hash-ref c 'activation #f) "deferred"))
                                     1)))
         (violate "counts must state the exact activated/deferred tallies")))
     (reverse violations)]))

(define (do-consumers-check args)
  (define path (assoc-value args "--consumers-check"))
  (unless (string? path)
    (exit (usage-fail "--consumers-check requires a consumers.json path")))
  (define doc
    (with-handlers ([exn:fail? (lambda (e)
                                 (fprintf (current-error-port)
                                          "prepared-env-report: FAILED ~a (not parseable JSON: ~a)\n"
                                          path
                                          (exn-message e))
                                 (exit 1))])
      (with-input-from-file path read-json)))
  (define violations (consumers-violations doc))
  (cond
    [(null? violations)
     (printf "prepared-env-report: PASS consumers matrix ~a\n" path)
     0]
    [else
     (fprintf (current-error-port) "prepared-env-report: FAILED consumers matrix ~a\n" path)
     (for ([v (in-list violations)])
       (fprintf (current-error-port) "  - ~a\n" v))
     1]))

(define (savings-violations doc)
  (define violations '())
  (define (violate fmt . vs)
    (set! violations (cons (apply format fmt vs) violations)))
  (cond
    [(not (hash? doc))
     (violate "savings document is not a JSON object")
     violations]
    [else
     (unless (equal? (hash-ref doc 'schema #f) "prepared-env-setup-savings@1")
       (violate "schema must be prepared-env-setup-savings@1"))
     (unless (non-empty-string? (hash-ref doc 'baseline-source #f))
       (violate "baseline-source must name the retained baseline"))
     (define rows (hash-ref doc 'consumers #f))
     (unless (and (list? rows) (pair? rows))
       (violate "consumers must be a non-empty list of per-consumer rows"))
     (when (list? rows)
       (for ([row (in-list rows)]
             [i (in-naturals)])
         (cond
           [(not (hash? row)) (violate "savings row ~a: not an object" i)]
           [else
            (define name (hash-ref row 'consumer #f))
            (unless (non-empty-string? name)
              (violate "savings row ~a: missing consumer" i))
            (define measurement (hash-ref row 'measurement #f))
            (unless (member measurement (list "measured" "projected-from-w0-baseline"))
              (violate
               "savings row ~a: measurement must be measured or projected-from-w0-baseline (never a fabricated number)"
               name))
            (cond
              [(equal? measurement "measured")
               (unless (non-empty-string? (hash-ref row 'evidence #f))
                 (violate "savings row ~a: measured rows must cite their retained evidence" name))
               (unless (real? (hash-ref row 'saved-runner-minutes #f))
                 (violate "savings row ~a: measured rows must carry a numeric saved-runner-minutes"
                          name))]
              [else
               (unless (non-empty-string? (hash-ref row 'formula #f))
                 (violate "savings row ~a: projected rows must state their formula" name))
               (define saved (hash-ref row 'saved-runner-minutes #f))
               (unless (or (real? saved) (equal? saved "unknown"))
                 (violate "savings row ~a: projected saved-runner-minutes must be numeric or unknown"
                          name))])
            (define baseline (hash-ref row 'w0-baseline-setup-seconds #f))
            (unless (or (real? baseline) (equal? baseline "unknown"))
              (violate "savings row ~a: w0-baseline-setup-seconds must be numeric or unknown"
                       name))]))
       ;; Every activated consumer needs a row; a row for a non-activated
       ;; consumer is drift.
       (define consumers-path (hash-ref doc 'consumers-source #f))
       (when (and (string? consumers-path) (file-exists? consumers-path))
         (define cdoc
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (with-input-from-file consumers-path read-json)))
         (when (hash? cdoc)
           (define activated
             (for/list ([c (in-list (hash-ref cdoc 'consumers (list)))]
                        #:when (equal? (hash-ref c 'activation #f) "activated"))
               (hash-ref c 'consumer)))
           (define row-names
             (for/list ([r (in-list (if (list? rows)
                                        rows
                                        (list)))]
                        #:when (string? (hash-ref r 'consumer #f)))
               (hash-ref r 'consumer)))
           (for ([a (in-list activated)]
                 #:unless (member a row-names))
             (violate "activated consumer ~a has no savings row" a))
           (for ([r (in-list row-names)]
                 #:unless (member r activated))
             (violate "savings row ~a does not correspond to an activated consumer" r)))))
     (reverse violations)]))

(define (do-savings-check args)
  (define path (assoc-value args "--savings-check"))
  (unless (string? path)
    (exit (usage-fail "--savings-check requires a setup-savings.json path")))
  (define doc
    (with-handlers ([exn:fail? (lambda (e)
                                 (fprintf (current-error-port)
                                          "prepared-env-report: FAILED ~a (not parseable JSON: ~a)\n"
                                          path
                                          (exn-message e))
                                 (exit 1))])
      (with-input-from-file path read-json)))
  (define violations (savings-violations doc))
  (cond
    [(null? violations)
     (printf "prepared-env-report: PASS setup-savings ~a\n" path)
     0]
    [else
     (fprintf (current-error-port) "prepared-env-report: FAILED setup-savings ~a\n" path)
     (for ([v (in-list violations)])
       (fprintf (current-error-port) "  - ~a\n" v))
     1]))

;; Evaluate one consumer's prepared-path decision exactly as the ci.yml
;; PREPARED_ENV expression evaluates it. This is the exercisable form of
;; the §11.6 one-command rollback: setting the consumer's repository
;; variable to off must pin that consumer to the legacy full path while
;; the artifact producer stays available for everyone else.
(define (do-rollback-drill args)
  (define consumers-path (assoc-value args "--consumers"))
  (define name (assoc-value args "--consumer"))
  (unless (and (string? consumers-path) (string? name))
    (exit (usage-fail "--rollback-drill requires --consumers F and --consumer NAME")))
  (define doc
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (with-input-from-file consumers-path read-json)))
  (unless (hash? doc)
    (exit (die-usage (format "--rollback-drill: cannot read consumers matrix ~a" consumers-path))))
  (define row
    (for/first ([c (in-list (hash-ref doc 'consumers (list)))]
                #:when (equal? (hash-ref c 'consumer #f) name))
      c))
  (unless (hash? row)
    (exit (die-usage (format "--rollback-drill: consumer ~a is not in the matrix" name))))
  (define rollback-var (hash-ref row 'rollback-variable #f))
  (unless (non-empty-string? rollback-var)
    (exit (die-usage (format "--rollback-drill: consumer ~a has no rollback-variable" name))))
  (define (var v)
    (define raw (assoc-value args "--vars"))
    (define pairs
      (if (string? raw)
          (for/list ([kv (in-list (string-split raw ","))]
                     #:when (string-contains? kv "="))
            (apply cons (string-split kv "=")))
          '()))
    (cdr (or (assoc v pairs) (cons v ""))))
  (define event (or (assoc-value args "--event") "push"))
  (define producer-result (or (assoc-value args "--producer-result") "success"))
  (define prepared?
    (and (not (equal? (var "RACKET_PREPARED_ARTIFACT") "off"))
         (not (equal? (var rollback-var) "off"))
         (not (equal? event "workflow_dispatch"))
         (equal? producer-result "success")))
  (define decision
    (json-obj (cons 'schema "prepared-env-rollback-drill@1")
              (cons 'consumer name)
              (cons 'rollback-variable rollback-var)
              (cons 'rollback-command (format "gh variable set ~a --body off" rollback-var))
              (cons 'event event)
              (cons 'producer-result producer-result)
              (cons 'prepared-path-in-play (if prepared? #t #f))
              (cons 'effective-setup-path
                    (if prepared? "verified prepared-env restore" "legacy full cold setup"))))
  (displayln (json-value->string decision))
  0)

;; ---------------------------------------------------------------------------
;; Mode: --containment-check
;; ---------------------------------------------------------------------------

;; Fail-closed honesty gate over the committed W2 containment document
;; (artifacts/ci-recovery/<version>-w2/containment.json). It pins the
;; global rollback switch, exactly one eager setup boundary per job, the
;; runtime/store restore vs usable-compiled-code separation, the audited
;; opting consumers, and the containment-not-recovery honesty markers.
(define (containment-violations doc)
  (define violations '())
  (define (violate fmt . vs)
    (set! violations (cons (apply format fmt vs) violations)))
  (cond
    [(not (hash? doc))
     (violate "containment document is not a JSON object")
     violations]
    [else
     (unless (equal? (hash-ref doc 'schema #f) "prepared-env-containment@1")
       (violate "schema must be prepared-env-containment@1"))
     ;; The rollback switch must be the exact global switch, and setting
     ;; it to off must select the eager full path.
     (unless (equal? (hash-ref doc 'rollback-switch #f) "RACKET_PREPARED_ARTIFACT")
       (violate "rollback-switch must be RACKET_PREPARED_ARTIFACT (the global switch)"))
     (unless (equal? (hash-ref doc 'rollback-value #f) "off")
       (violate "rollback-value must be off"))
     (unless (eq? (hash-ref doc 'switch-selects-full-path #f) #t)
       (violate "switch-selects-full-path must be true (the switch must select the full path)"))
     ;; Exactly one eager setup boundary per job; never a per-file
     ;; compile fallback.
     (unless (equal? (hash-ref doc 'eager-boundary-count #f) 1)
       (violate "eager-boundary-count must be exactly 1 (one eager setup boundary per job)"))
     (unless (non-empty-string? (hash-ref doc 'eager-boundary #f))
       (violate "eager-boundary must name the controlled setup command"))
     (unless (eq? (hash-ref doc 'per-file-compile-fallback #f) #f)
       (violate "per-file-compile-fallback must be false (per-file compile fallbacks are forbidden)"))
     ;; The BUG-0065 purge invariant must be stated: stale workspace
     ;; bytecode cannot survive on any path.
     (unless (non-empty-string? (hash-ref doc 'purge-invariant #f))
       (violate "purge-invariant must state the BUG-0065 purge guarantee"))
     ;; Runtime/store restore outcome vs usable compiled-code outcome.
     (unless (eq? (hash-ref doc 'compiled-code-outcome-separation #f) #t)
       (violate
        "compiled-code-outcome-separation must be true (a successful restore does NOT restore usable eager compiled code)"))
     ;; Containment is NEVER advertised as recovery.
     (unless (eq? (hash-ref doc 'containment-not-recovery #f) #t)
       (violate
        "containment-not-recovery must be true (R1 PASS is containment only, never a recovery claim)"))
     (unless (non-empty-string? (hash-ref doc 'residual-gap #f))
       (violate "residual-gap must state the residual gap honestly"))
     (unless (non-empty-string? (hash-ref doc 'evidence #f))
       (violate "evidence must cite the retained containment report"))
     ;; Every opting consumer must be audited against the switch.
     (define consumers (hash-ref doc 'consumers #f))
     (unless (and (list? consumers) (pair? consumers))
       (violate "consumers must be a non-empty list (all opting consumers audited)"))
     (when (list? consumers)
       (for ([c (in-list consumers)])
         (cond
           [(not (hash? c)) (violate "consumer audit row is not an object")]
           [else
            (define name (hash-ref c 'consumer #f))
            (unless (non-empty-string? name)
              (violate "consumer audit row is missing its consumer name"))
            (unless (eq? (hash-ref c 'honors-global-switch #f) #t)
              (violate "consumer ~a must honor the global rollback switch" name))])))
     (reverse violations)]))

(define (do-containment-check args)
  (define path (assoc-value args "--containment-check"))
  (unless (string? path)
    (exit (usage-fail "--containment-check requires a containment.json path")))
  (define doc
    (with-handlers ([exn:fail? (lambda (e)
                                 (fprintf (current-error-port)
                                          "prepared-env-report: FAILED ~a (not parseable JSON: ~a)\n"
                                          path
                                          (exn-message e))
                                 (exit 1))])
      (with-input-from-file path read-json)))
  (define violations (containment-violations doc))
  (cond
    [(null? violations)
     (printf "prepared-env-report: PASS containment ~a\n" path)
     0]
    [else
     (fprintf (current-error-port) "prepared-env-report: FAILED containment ~a\n" path)
     (for ([v (in-list violations)])
       (fprintf (current-error-port) "  - ~a\n" v))
     1]))

;; ---------------------------------------------------------------------------
;; W1 (v1.00.32): strict trial assessment — one JSON envelope binding ONE
;; trial attempt (ci-recovery-trial-evidence@1).
;;
;; The envelope carries the CALLER-provided producer-bound expected context
;; (expected shard inventory, the ten prepared-environment identity
;; dimensions + artifact digest, and the producer compiled-root manifest
;; digest) plus, per expected shard, the emitted
;; prepared-env-restore-record and the ACTUAL launcher telemetry captured
;; by ci/prepared-environment/compiled-root.rkt (mode / root-hits /
;; fallbacks / ...). The exact schema, CLI and refusal-reason catalogue for
;; the workflow and report owners is documented in
;; docs/reports/CI-RECOVERY-EVIDENCE.md.
;;
;; Honesty rules enforced here:
;;   - The expected context is caller/producer-bound and is never read back
;;     from the shards; a shard that self-attests expected identity/manifest
;;     data is refused. Trusting the caller is what makes the comparison
;;     meaningful: it is the one side the shards cannot forge, and
;;     --producer-manifest binds the expected digest to actual file bytes
;;     (a verified byte-level binding, not a merely claimed hash).
;;   - Every record must carry the workflow adapter's strict binding
;;     metadata — attempt / trial-id / treatment equal to the trial block
;;     and an observed identity (ten canonical dimensions + artifact
;;     digest) equal to the expected identity field by field. The emitter
;;     itself never fabricates these keys; --emit-restore-record stays
;;     byte-compatible.
;;   - Treatment C (root-on) is ready only when EVERY expected shard is
;;     present exactly once with launcher mode "verified-root-hit",
;;     root-hits > 0, fallbacks = 0, launcher exit-code = 0 (the actual
;;     launcher CLI always emits it; a failed launcher never certifies,
;;     even in hit mode) and a launcher producer-manifest digest equal to
;;     the expected digest. Resolution-only success (no launcher
;;     telemetry, or no observed root loads) never certifies activation.
;;   - Outcomes in a strict record are exactly verified | rebuilt |
;;     fallback: the literal "unknown" refuses and so does ANY other value
;;     outside the enum (raw CI vocabulary must never certify).
;;   - Treatments A/B (root-off) classify honestly as ready-root-off when
;;     every shard's launcher mode is "global-off" — a distinct, legitimate
;;     classification, not a failed root-on trial.
;;   - Duplicate/missing/unexpected shards, mixed run/head/shard,
;;     attempt/trial-id/treatment or identity records, unknown/invalid
;;     outcomes and malformed identities are refusals with named reasons.
;;   - assess-trial-envelope is PURE: no I/O, no environment reads, and
;;     deterministic for identical input.
;; ---------------------------------------------------------------------------

(define trial-evidence-schema "ci-recovery-trial-evidence@1")
(define trial-assessment-schema "ci-recovery-trial-assessment@1")
(define trial-treatments (list "A" "B" "C"))
(define root-on-treatment "C")
(define launcher-modes
  (list "verified-root-hit" "global-off" "no-flags-current-source" "unmapped-child"))

(provide trial-evidence-schema
         trial-assessment-schema
         trial-treatments
         launcher-modes
         assess-trial-envelope)

(define (trial-head-sha? v)
  (and (string? v) (regexp-match? #px"^[0-9a-f]{40}$" v)))

(define (trial-envelope-refusal-reasons env)
  ;; Pure structural + semantic validation; returns the deduplicated,
  ;; sorted list of named refusal reasons (empty = internally consistent).
  (cond
    [(not (hash? env)) (list "envelope-schema-invalid")]
    [else
     (sort (remove-duplicates (append (if (equal? (hash-ref env 'schema #f) trial-evidence-schema)
                                          '()
                                          (list "envelope-schema-invalid"))
                                      (trial-block-reasons (hash-ref env 'trial #f))
                                      (trial-expected-block-reasons (hash-ref env 'expected #f))
                                      (trial-shards-reasons (hash-ref env 'shards #f)
                                                            (hash-ref env 'trial #f)
                                                            (hash-ref env 'expected #f))))
           string<?)]))

(define (trial-block-reasons trial)
  ;; Trial identity block: one attempt, one treatment, exact source binding.
  (cond
    [(not (hash? trial)) (list "missing-trial-block")]
    [else
     (append (if (non-empty-string? (hash-ref trial 'trial-id #f))
                 '()
                 (list "trial-id-invalid"))
             (if (exact-positive-integer? (hash-ref trial 'attempt #f))
                 '()
                 (list "attempt-invalid"))
             (if (member (hash-ref trial 'treatment #f) trial-treatments)
                 '()
                 (list "treatment-invalid"))
             (if (real? (hash-ref trial 'run-id #f))
                 '()
                 (list "trial-run-id-invalid"))
             (if (trial-head-sha? (hash-ref trial 'head-sha #f))
                 '()
                 (list "trial-head-sha-malformed"))
             (if (non-empty-string? (hash-ref trial 'created-at-utc #f))
                 '()
                 (list "trial-created-at-invalid")))]))

(define (trial-expected-block-reasons expected)
  ;; Expected context: caller/producer-bound, never shard-derived.
  (cond
    [(not (hash? expected)) (list "expected-block-invalid")]
    [else
     (define inventory (hash-ref expected 'shard-inventory #f))
     (append (if (and (list? inventory)
                      (pair? inventory)
                      (andmap exact-integer? inventory)
                      (not (check-duplicates inventory)))
                 '()
                 (list "expected-shard-inventory-invalid"))
             (if (hex-digest? (hash-ref expected 'producer-manifest-digest #f))
                 '()
                 (list "expected-producer-manifest-digest-malformed"))
             (trial-expected-identity-reasons (hash-ref expected 'identity #f)))]))

(define (trial-expected-identity-reasons ident)
  (cond
    [(not (hash? ident)) (list "expected-identity-missing")]
    [else
     (for/list ([dim (in-list identity-dimensions)]
                #:unless (let ([v (hash-ref ident (string->symbol dim) #f)])
                           (if (member dim identity-digest-dimensions)
                               (hex-digest? v)
                               (non-empty-string? v))))
       (format "expected-identity-invalid-~a" dim))]))

(define (trial-observed-identity-valid? ident)
  ;; The observed record identity mirrors a prepared-env-identity@2 field
  ;; set: the ten canonical dimensions PLUS the artifact digest, all
  ;; present and well-formed. A malformed observed identity fails closed
  ;; instead of comparing garbage against the expected identity.
  (and (hash? ident)
       (for/and ([dim (in-list identity-dimensions)])
         (define v (hash-ref ident (string->symbol dim) #f))
         (if (member dim identity-digest-dimensions)
             (hex-digest? v)
             (non-empty-string? v)))
       (hex-digest? (hash-ref ident 'artifact-digest #f))))

(define (trial-shards-reasons shards trial expected)
  (define treatment
    (if (hash? trial)
        (hash-ref trial 'treatment #f)
        #f))
  (define run-id
    (if (hash? trial)
        (hash-ref trial 'run-id #f)
        #f))
  (define head-sha
    (if (hash? trial)
        (hash-ref trial 'head-sha #f)
        #f))
  (define inventory
    (if (hash? expected)
        (hash-ref expected 'shard-inventory #f)
        #f))
  (define expected-digest
    (if (hash? expected)
        (hash-ref expected 'producer-manifest-digest #f)
        #f))
  (define expected-identity
    (if (hash? expected)
        (hash-ref expected 'identity #f)
        #f))
  (cond
    [(not (list? shards)) (list "shards-invalid")]
    [(null? shards) (list "shards-empty")]
    [else
     (define seen (make-hash))
     (append (append* (for/list ([entry (in-list shards)])
                        (trial-shard-entry-reasons entry
                                                   trial
                                                   treatment
                                                   run-id
                                                   head-sha
                                                   inventory
                                                   expected-digest
                                                   expected-identity
                                                   seen)))
             (for/list ([sid (in-list (if (and (list? inventory)
                                               (pair? inventory)
                                               (andmap exact-integer? inventory)
                                               (not (check-duplicates inventory)))
                                          inventory
                                          (list)))]
                        #:unless (hash-has-key? seen sid))
               "missing-shard-record"))]))

(define (trial-shard-entry-reasons entry
                                   trial
                                   treatment
                                   run-id
                                   head-sha
                                   inventory
                                   expected-digest
                                   expected-identity
                                   seen)
  (cond
    [(not (hash? entry)) (list "shard-entry-invalid")]
    [else
     (define sid (hash-ref entry 'shard #f))
     (define sid-ok? (exact-integer? sid))
     (define duplicate? (and sid-ok? (hash-has-key? seen sid)))
     (when sid-ok?
       (hash-set! seen sid #t))
     (append
      (if sid-ok?
          '()
          (list "shard-entry-invalid"))
      (if duplicate?
          (list "duplicate-shard-record")
          '())
      (if (and (pair? inventory)
               (andmap exact-integer? inventory)
               (not (check-duplicates inventory))
               sid-ok?
               (not (member sid inventory)))
          (list "unexpected-shard-record")
          '())
      (trial-record-reasons (hash-ref entry 'record #f) trial run-id head-sha sid expected-identity)
      (trial-launcher-reasons (hash-ref entry 'launcher #f) treatment expected-digest))]))

(define (trial-record-reasons record trial run-id head-sha sid expected-identity)
  (cond
    [(not (hash? record)) (list "shard-entry-invalid")]
    [else
     (define trial-attempt
       (if (hash? trial)
           (hash-ref trial 'attempt #f)
           #f))
     (define trial-trial-id
       (if (hash? trial)
           (hash-ref trial 'trial-id #f)
           #f))
     (define trial-treatment
       (if (hash? trial)
           (hash-ref trial 'treatment #f)
           #f))
     (define outcome (hash-ref record 'outcome #f))
     (define observed-identity (hash-ref record 'identity #f))
     (append (if (and (hash? trial) (real? run-id) (trial-head-sha? head-sha))
                 (append (if (equal? (hash-ref record 'run-id #f) run-id)
                             '()
                             (list "record-run-id-mismatch"))
                         (if (equal? (hash-ref record 'head-sha #f) head-sha)
                             '()
                             (list "record-head-sha-mismatch")))
                 '())
             (if (equal? (hash-ref record 'shard #f) sid)
                 '()
                 (list "record-shard-mismatch"))
             ;; Strict attempt/trial/treatment binding: the record must carry the
             ;; adapter-attached attempt/trial-id/treatment and each must equal
             ;; the trial block. When the trial field itself is malformed, its own
             ;; refusal reason is the single named cause (checks suppressed).
             (if (and (hash? trial) (exact-positive-integer? trial-attempt))
                 (if (equal? (hash-ref record 'attempt #f) trial-attempt)
                     '()
                     (list "record-attempt-mismatch"))
                 '())
             (if (and (hash? trial) (non-empty-string? trial-trial-id))
                 (if (equal? (hash-ref record 'trial-id #f) trial-trial-id)
                     '()
                     (list "record-trial-id-mismatch"))
                 '())
             (if (and (hash? trial) (member trial-treatment trial-treatments))
                 (if (equal? (hash-ref record 'treatment #f) trial-treatment)
                     '()
                     (list "record-treatment-mismatch"))
                 '())
             ;; Outcomes are exactly verified | rebuilt | fallback: the literal
             ;; "unknown" refuses (an honest attribution gap never certifies) and
             ;; so does ANY other value outside the enum — raw CI vocabulary like
             ;; "restored" or "success" must never certify an attempt.
             (cond
               [(equal? outcome "unknown") (list "record-outcome-unknown")]
               [(member outcome (list "verified" "rebuilt" "fallback")) '()]
               [else (list "record-outcome-invalid")])
             ;; Observed identity binding: the record must carry the shard's
             ;; ACTUAL observed identity (ten canonical dimensions + artifact
             ;; digest) and it must equal the caller/producer-bound expected
             ;; identity field by field. When the expected identity itself is
             ;; malformed, its own reasons are the named cause (checks suppressed).
             (if (and (hash? expected-identity)
                      (null? (trial-expected-identity-reasons expected-identity)))
                 (cond
                   [(not (trial-observed-identity-valid? observed-identity))
                    (if (hash? observed-identity)
                        (list "record-identity-malformed")
                        (list "record-identity-missing"))]
                   [else
                    (for/list ([dim (in-list (append identity-dimensions (list "artifact-digest")))]
                               #:unless (equal? (hash-ref expected-identity (string->symbol dim) #f)
                                                (hash-ref observed-identity (string->symbol dim) #f)))
                      (format "record-identity-mismatch-~a" dim))])
                 '())
             (if (or (hash-has-key? record 'expected-identity)
                     (hash-has-key? record 'expected-manifest-digest))
                 (list "self-attested-expected-context-in-record")
                 '()))]))

(define (trial-launcher-reasons launcher treatment expected-digest)
  (cond
    [(not (hash? launcher)) (list "missing-launcher-telemetry")]
    [else
     (define launcher-digest (hash-ref launcher 'producer-manifest-digest #f))
     (define mode (hash-ref launcher 'mode #f))
     (define hits (hash-ref launcher 'root-hits #f))
     (define fallbacks (hash-ref launcher 'fallbacks #f))
     (define launcher-exit-code (hash-ref launcher 'exit-code #f))
     (define treatment-valid? (member treatment trial-treatments))
     (define mode-valid? (member mode launcher-modes))
     (define hits-valid? (exact-nonnegative-integer? hits))
     (define fallbacks-valid? (exact-nonnegative-integer? fallbacks))
     ;; Treatment semantics: C demands OBSERVED root use (resolution alone
     ;; never certifies activation); A/B demand honest global-off (root
     ;; activity is contamination there).
     (append (if (or (hash-has-key? launcher 'expected-identity)
                     (hash-has-key? launcher 'expected-manifest-digest))
                 (list "self-attested-expected-context-in-launcher")
                 '())
             (if (hex-digest? launcher-digest)
                 '()
                 (list "launcher-manifest-digest-malformed"))
             (if (and (hex-digest? launcher-digest)
                      (hex-digest? expected-digest)
                      (not (equal? launcher-digest expected-digest)))
                 (list "launcher-manifest-digest-mismatch")
                 '())
             (if mode-valid?
                 '()
                 (list "launcher-mode-invalid"))
             (if hits-valid?
                 '()
                 (list "launcher-root-hits-invalid"))
             (if fallbacks-valid?
                 '()
                 (list "launcher-fallbacks-invalid"))
             ;; The launcher process itself must have succeeded: the actual
             ;; launcher CLI ALWAYS emits exit-code, so telemetry without it
             ;; is malformed (fail closed), and a FAILED launcher (nonzero
             ;; exit-code) never certifies a trial — not even in
             ;; verified-root-hit mode.
             (if (exact-integer? launcher-exit-code)
                 '()
                 (list "launcher-exit-code-invalid"))
             (if (and (exact-integer? launcher-exit-code) (not (zero? launcher-exit-code)))
                 (list "launcher-exit-code-nonzero")
                 '())
             (cond
               [(not (and treatment-valid? mode-valid? hits-valid? fallbacks-valid?)) '()]
               [(equal? treatment root-on-treatment)
                ;; A non-hit launcher mode IS the root cause; the hit/fallback
                ;; counters only add information when the mode was a root hit.
                (cond
                  [(not (equal? mode "verified-root-hit")) (list (format "launcher-mode-~a" mode))]
                  [else
                   (append (if (zero? hits)
                               (list "zero-root-hits")
                               '())
                           (if (positive? fallbacks)
                               (list "launcher-fallbacks-nonzero")
                               '()))])]
               [else
                (if (equal? mode "global-off")
                    '()
                    (list "launcher-mode-not-global-off"))]))]))

(define (assess-trial-envelope env)
  ;; Pure, deterministic strict assessment of one trial evidence envelope.
  ;; Returns an immutable hash:
  ;;   schema — "ci-recovery-trial-assessment@1"
  ;;   ready? — boolean; #t only when no refusal reason applies
  ;;   classification — "ready-root-on" | "ready-root-off" | "refused"
  ;;   treatment, reasons (sorted), shards-assessed, expected-shard-count
  ;;   raw — the retained input data (trial/expected/shards echo)
  (define reasons (trial-envelope-refusal-reasons env))
  (define trial
    (if (hash? env)
        (hash-ref env 'trial #f)
        #f))
  (define expected
    (if (hash? env)
        (hash-ref env 'expected #f)
        #f))
  (define shards
    (if (hash? env)
        (hash-ref env 'shards #f)
        #f))
  (define treatment
    (if (hash? trial)
        (hash-ref trial 'treatment #f)
        #f))
  (define inventory
    (if (hash? expected)
        (hash-ref expected 'shard-inventory #f)
        #f))
  (define classification
    (cond
      [(pair? reasons) "refused"]
      [(equal? treatment root-on-treatment) "ready-root-on"]
      [else "ready-root-off"]))
  (hasheq 'schema
          trial-assessment-schema
          'ready?
          (null? reasons)
          'classification
          classification
          'treatment
          treatment
          'reasons
          reasons
          'shards-assessed
          (if (list? shards)
              (for/sum ([entry (in-list shards)]
                        #:when (and (hash? entry) (exact-integer? (hash-ref entry 'shard #f))))
                       1)
              0)
          'expected-shard-count
          (if (and (list? inventory) (andmap exact-integer? inventory))
              (length inventory)
              0)
          'raw
          (hasheq 'trial
                  (if (hash? trial)
                      trial
                      (hasheq))
                  'expected
                  (if (hash? expected)
                      expected
                      (hasheq))
                  'shards
                  (if (list? shards)
                      shards
                      (list)))))

;; ---------------------------------------------------------------------------
;; Mode: --trial-assess
;; ---------------------------------------------------------------------------

(define (do-trial-assess args)
  (define envelope-path (assoc-value args "--envelope"))
  (unless (string? envelope-path)
    (exit (usage-fail "--trial-assess requires --envelope F")))
  (define env
    (with-handlers ([exn:fail?
                     (lambda (e)
                       (exit (die-usage (format "--trial-assess: cannot read trial envelope ~a: ~a"
                                                envelope-path
                                                (exn-message e)))))])
      (with-input-from-file envelope-path read-json)))
  ;; Optional: caller-supplied producer-bound expected identity via the SAME
  ;; identity-manifest artifact --identity-emit produces (the existing
  ;; validator runs, so a structurally invalid manifest fails closed here).
  (define expected-identity-path (assoc-value args "--expected-identity"))
  (when (and expected-identity-path (hash? env))
    (define fields (read-identity-manifest! expected-identity-path))
    (define expected (hash-ref env 'expected #f))
    (define inline
      (if (hash? expected)
          (hash-ref expected 'identity #f)
          #f))
    (cond
      [(not inline)
       (set! env
             (hash-set env
                       'expected
                       (if (hash? expected)
                           (hash-set expected 'identity fields)
                           (hasheq 'identity fields))))]
      [(not (equal? inline fields))
       (exit
        (die-usage
         "--trial-assess: --expected-identity conflicts with the envelope's inline expected identity"))]))
  ;; Optional: bind the expected producer manifest digest to the bytes of the
  ;; REAL manifest.rktd artifact (the file's SHA-256 must equal the digest).
  (define producer-manifest-path (assoc-value args "--producer-manifest"))
  (define manifest-digest-mismatch?
    (and
     producer-manifest-path
     (hash? env)
     (hash? (hash-ref env 'expected #f))
     (let ([expected-digest (hash-ref (hash-ref env 'expected (hash)) 'producer-manifest-digest #f)])
       (if (hex-digest? expected-digest)
           (with-handlers ([exn:fail?
                            (lambda (_)
                              (exit (die-usage
                                     (format "--trial-assess: cannot read producer manifest ~a"
                                             producer-manifest-path))))])
             (not (equal? (sha256-hex-of-file producer-manifest-path) expected-digest)))
           ;; a malformed expected digest is refused by the assessor itself
           #f))))
  (define base (assess-trial-envelope env))
  (define assessment
    (if manifest-digest-mismatch?
        (hash-set (hash-set (hash-set base 'ready? #f) 'classification "refused")
                  'reasons
                  (sort (cons "producer-manifest-digest-mismatch-with-file"
                              (hash-ref base 'reasons (list)))
                        string<?))
        base))
  (define out (assoc-value args "--out"))
  (when (string? out)
    (write-json-file out assessment))
  (define raw-trial (hash-ref (hash-ref assessment 'raw (hasheq)) 'trial (hasheq)))
  (printf "prepared-env-report: trial ~a treatment ~a: classification ~a (~a refusal reason(s))\n"
          (hash-ref raw-trial 'trial-id "?")
          (hash-ref raw-trial 'treatment "?")
          (hash-ref assessment 'classification)
          (length (hash-ref assessment 'reasons (list))))
  (if (hash-ref assessment 'ready? #f) 0 1))

;; ---------------------------------------------------------------------------
;; Entry point
;; ---------------------------------------------------------------------------

(define (dispatch args)
  (cond
    [(null? args) (usage-fail "no mode given")]
    [(has-flag? args "--emit-restore-record") (do-emit args)]
    [(has-flag? args "--aggregate") (do-aggregate args)]
    [(has-flag? args "--check") (do-check args)]
    [(has-flag? args "--identity-emit") (do-identity-emit args)]
    [(has-flag? args "--identity-compare") (do-identity-compare args)]
    [(has-flag? args "--identity-fallback-record") (do-identity-fallback-record args)]
    [(has-flag? args "--consumers-check") (do-consumers-check args)]
    [(has-flag? args "--savings-check") (do-savings-check args)]
    [(has-flag? args "--rollback-drill") (do-rollback-drill args)]
    [(has-flag? args "--containment-check") (do-containment-check args)]
    [(has-flag? args "--trial-assess") (do-trial-assess args)]
    [else (usage-fail "unknown arguments")]))

(module+ main
  (exit (dispatch (vector->list (current-command-line-arguments)))))
