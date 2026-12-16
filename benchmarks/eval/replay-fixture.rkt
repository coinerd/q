#lang racket/base

;; benchmarks/eval/replay-fixture.rkt — v1.03.05 W1 (#10296)
;;
;; Bounded, redacted, deterministic replay fixtures for historical session
;; DECISION sequences. This module extends the existing mission/evaluation
;; harness family with a new input format + a new disjoint evidence class;
;; it is not a competing framework and it drives no provider.
;;
;; BINDING CONSTRAINTS (issue #10296 / owner authorization)
;;   - Historical commands are NEVER executed: a replay envelope carries
;;     decision records only, and every downstream consumer must stub tool
;;     execution.
;;   - Raw session data is NEVER emitted: every emitted string passes the
;;     redactor; `assert-envelope-clean!` re-scans the finished envelope and
;;     fails closed if any raw secret/home-path/long-hex pattern survives.
;;   - Held-out sessions stay excluded unless a run explicitly passes
;;     #:exclude-held-out? #f — and that switch exists ONLY for the final
;;     read-only evaluation authorized after acceptance freeze (owner
;;     decision, v1.03.05 mission).
;;   - Evidence class: everything produced here is stamped
;;     `replay-fixture`. Replay against mechanisms that changed since capture
;;     is NOT byte-deterministic w.r.t. history; results must never be merged
;;     into `deterministic-fixture` aggregates.
;;
;; Redaction note: the pattern battery mirrors scripts/analyze-sessions.rkt's
;; redact/clip-redact (home/tmp paths, credential assignments, 32+ hex, PEM,
;; whitespace collapse) so extractor output is consistent with the W0
;; aggregates already published. The battery is single-shot per pattern; the
;; fail-closed `assert-envelope-clean!` post-pass is the LOAD-BEARING
;; guarantee — multi-occurrence raw strings that survive a single pass abort
;; extraction rather than ever reaching disk (review note, PR #10302).

(require json
         racket/file
         racket/list
         racket/string
         (only-in "../../util/json/jsonl.rkt" jsonl-read-all-valid))

(provide evidence-class-replay
         replay-fixture-version
         fnv1a-32
         held-out-session-id?
         redact-string
         clip-redact-string
         forbidden-raw-patterns
         assert-envelope-clean!
         entry->kind
         entries->replay-decisions
         replay-decision?
         replay-decision-turn-index
         replay-decision-tool-calls
         replay-decision-outcome
         replay-envelope?
         make-replay-envelope
         replay-envelope-session-ref
         replay-envelope-meta
         replay-envelope-records
         replay-envelope->jsexpr
         envelope-clean?/jsexpr
         write-replay-envelope!
         read-replay-envelope)

(define evidence-class-replay 'replay-fixture)
(define replay-fixture-version 1)

;; Deterministic 32-bit FNV-1a — identical algorithm to
;; scripts/analyze-sessions.rkt so exclusion decisions reproduce exactly.
(define (fnv1a-32 str)
  (for/fold ([h 2166136261]) ([b (in-bytes (string->bytes/utf-8 str))])
    (bitwise-and (* (bitwise-xor h b) 16777619) #xffffffff)))

;; Same split rule as the analyzer: fraction 0.2 of session IDs are the
;; held-out partition. Development runs exclude them.
(define (held-out-session-id? id [fraction 2/10])
  (< (/ (modulo (fnv1a-32 id) 10000) 10000.0) fraction))

;; ------------------------------------------------------------
;; Redaction — pattern battery mirrors analyze-sessions.rkt
;; ------------------------------------------------------------

(define (redact-string str)
  (define s0
    (if (string? str)
        str
        (format "~a" str)))
  (define s1 (regexp-replace #px"/home/user/[A-Za-z0-9_.\\-/]+" s0 "<HOME>"))
  (define s2 (regexp-replace #px"/tmp/rkt93[A-Za-z0-9_.\\-/]*" s1 "<TMPRKT>"))
  (define s3 (regexp-replace #px"/private/tmp/[A-Za-z0-9_.\\-/]+" s2 "<TMP>"))
  (define s4
    (regexp-replace
     #px"(?i:(gh[_-]?pat|token|password|passwd|secret|api[_-]?key|authorization)\\s*[:=]\\s*\\S+)"
     s3
     "\\1=<REDACTED>"))
  (define s5 (regexp-replace #px"[A-Fa-f0-9]{32,}" s4 "<HEX>"))
  (define s6 (regexp-replace #px"-----BEGIN[A-Z ]*-----" s5 "<PEM>"))
  (string-trim (regexp-replace #px"\\s+" s6 " ")))

(define (clip-redact-string str [n 160])
  (define r (redact-string str))
  (if (> (string-length r) n)
      (string-append (substring r 0 n) "…")
      r))

;; Patterns that must NEVER survive into an emitted envelope. Used by the
;; fail-closed post-pass; the negative-control test seeds raw versions of
;; every class and asserts both redaction and the post-pass.
(define forbidden-raw-patterns
  (list
   (cons 'home-path #px"/home/[A-Za-z0-9_.-]+/")
   (cons
    'credential-assign
    #px"(?i:(gh[_-]?pat|token|password|passwd|secret|api[_-]?key|authorization)\\s*[:=]\\s*\\S+)")
   (cons 'long-hex #px"[A-Fa-f0-9]{32,}")
   (cons 'pem #px"-----BEGIN[A-Z ]*-----")))

;; Deep-scan a jsexpr value (the exact structure that will be written) for
;; forbidden raw patterns. Returns the list of violations; empty = clean.
(define (envelope-clean?/jsexpr v [acc '()])
  (cond
    [(string? v)
     (for/fold ([viol acc]) ([pat forbidden-raw-patterns])
       (if (regexp-match? (cdr pat) v)
           (cons (car pat) viol)
           viol))]
    [(hash? v)
     (for/fold ([viol acc]) ([(k v) (in-hash v)])
       (envelope-clean?/jsexpr v (envelope-clean?/jsexpr k viol)))]
    [(list? v)
     (for/fold ([viol acc]) ([x (in-list v)])
       (envelope-clean?/jsexpr x viol))]
    [else acc]))

;; Fail-closed: raises when the emitted envelope would carry raw data.
(define (assert-envelope-clean! env-jsexpr)
  (define viol (envelope-clean?/jsexpr env-jsexpr))
  (unless (null? viol)
    (error 'replay-fixture
           "fail-closed: raw data survived redaction in replay envelope: ~a"
           (remove-duplicates viol))))

;; ------------------------------------------------------------
;; Decision extraction
;; ------------------------------------------------------------

;; A session log entry is a decoded jsexpr hash. Tool calls live in
;; 'message entries as content blocks of type "tool-call"; outcomes in
;; 'tool-result entries' meta.isError.
;; Real session JSONL stores tool-call arguments as a JSON-ENCODED STRING,
;; not an object. Parse fail-safe; unparseable arguments yield an empty
;; template (bounded by construction).
(define (parse-arguments a)
  (cond
    [(hash? a) a]
    [(string? a)
     (with-handlers ([exn:fail? (lambda (_) (hasheq))])
       (define v (read-json (open-input-string a)))
       (if (hash? v)
           v
           (hasheq)))]
    [else (hasheq)]))

(define (entry->kind e)
  ;; Real session JSONL carries string kinds ("message", "tool-result");
  ;; synthetic fixtures use symbols. Normalize to a symbol.
  (define k (and (hash? e) (hash-ref e 'kind #f)))
  (cond
    [(string? k) (string->symbol k)]
    [else (and k k)]))

(define (tool-call-blocks e)
  (define c (hash-ref e 'content '()))
  (for/list ([b (in-list (if (list? c)
                             c
                             '()))]
             #:when (and (hash? b) (equal? (hash-ref b 'type #f) "tool-call")))
    b))

;; Reduce a tool-call argument jsexpr to a bounded, redacted template:
;; every string value is redacted; path-shaped and long values are replaced
;; by shape placeholders; hashes are keyed on the argument NAME only.
;; For the bash "command" value the FIRST whitespace-delimited token survives
;; (bounded, alnum-only) as family-classification input — the analyzer's
;; bounded-family method — without emitting any raw command text.
;; jsexpr-safe symbol key: redacted strings are collapsed; anything outside
;; alnum/underscore/hyphen is folded to an underscore so write-json accepts it.
(define (key->jsymbol s)
  (string->symbol (regexp-replace* #rx"[^A-Za-z0-9_-]" s "_")))

(define (argument-template args)
  (define (template-value v [first-token? #f])
    (cond
      [(string? v)
       (define r (redact-string v))
       (cond
         [(and first-token? (regexp-match? #px"^[A-Za-z0-9_-]{1,24}" r))
          (car (regexp-match* #px"^[A-Za-z0-9_-]{1,24}" r))]
         [(regexp-match? #rx"^[A-Za-z0-9_./-]+$" r) (if (> (string-length r) 48) "<long-value>" r)]
         [else "<text>"])]
      [(number? v) v]
      [(boolean? v) v]
      [(hash? v)
       (for/hash ([(k val) (in-hash v)])
         (values (key->jsymbol (format "~a" k)) (template-value val)))]
      [(list? v) (map template-value v)]
      [else "<other>"]))
  (if (hash? args)
      (for/hash ([(k raw-val) (in-hash args)])
        (define key (redact-string (format "~a" k)))
        (values (key->jsymbol key)
                (template-value raw-val (and (string? raw-val) (equal? key "command")))))
      (hasheq)))

(struct replay-decision (turn-index tool-calls outcome) #:transparent)
;; tool-calls : (listof (hash 'name string? 'args-template hash?))
;;              (name is a redacted STRING, JSON-safe — review fix, PR #10302)
;; outcome    : 'ok | 'error | 'unknown (classification of the observed
;;              next tool-result for this turn — observational, bounded enum)

(define (entries->replay-decisions entries)
  (define message-entries
    (for/list ([e (in-list entries)]
               #:when (equal? (entry->kind e) 'message))
      e))
  (define result-entries
    (for/list ([e (in-list entries)]
               #:when (equal? (entry->kind e) 'tool-result))
      e))
  ;; outcomes by REDACTED toolCallId — same redaction the call side applies,
  ;; so lookups match even for hex-shaped ids (review fix, PR #10302).
  (define outcomes
    (for/hash ([r (in-list result-entries)])
      (values (redact-string (format "~a" (hash-ref (hash-ref r 'meta (hasheq)) 'toolCallId #f)))
              (if (eq? #t (hash-ref (hash-ref r 'meta (hasheq)) 'isError #f)) 'error 'ok))))
  (for/list ([e (in-list message-entries)]
             [idx (in-naturals)]
             #:unless (null? (tool-call-blocks e)))
    (define calls
      (for/list ([b (in-list (tool-call-blocks e))])
        (hasheq 'name
                (redact-string (format "~a" (hash-ref b 'name 'unknown)))
                'args-template
                (argument-template (parse-arguments (hash-ref b 'arguments (hasheq))))
                'call-id
                (redact-string (format "~a" (hash-ref b 'id ""))))))
    (define turn-outcome
      (for/fold ([acc 'unknown]) ([c (in-list calls)])
        (define o (hash-ref outcomes (hash-ref c 'call-id #f) acc))
        (if (eq? acc 'error) 'error o)))
    (replay-decision idx
                     (for/list ([c (in-list calls)])
                       (hash-remove c 'call-id))
                     turn-outcome)))

;; ------------------------------------------------------------
;; Envelope schema
;; ------------------------------------------------------------

(struct replay-envelope (meta records) #:transparent)

(define (make-replay-envelope #:session-ref session-ref
                              #:source-session? [source-session? #t]
                              #:held-out-excluded? [held-out-excluded? #t]
                              #:decision-count decision-count
                              #:records records
                              #:commit [commit "unknown"]
                              #:gates
                              [gates (hasheq 'state "prospective" 'frozen? #f 'thresholds (hasheq))])
  ;; JSON-legal values only (strings/booleans/numbers) so write-json is safe.
  (replay-envelope (hasheq 'evidence-class
                           (symbol->string evidence-class-replay)
                           'replay-fixture-version
                           replay-fixture-version
                           'session-ref
                           session-ref
                           'source-session?
                           source-session?
                           'held-out-excluded?
                           held-out-excluded?
                           'decision-count
                           decision-count
                           'commit
                           commit
                           'gates
                           gates)
                   records))

(define (replay-envelope-session-ref env)
  (hash-ref (replay-envelope-meta env) 'session-ref))

(define (decision->jsexpr d)
  (hasheq 'turn-index
          (replay-decision-turn-index d)
          'decision
          (hasheq 'type
                  "tool-calls"
                  'tool-calls
                  (replay-decision-tool-calls d)
                  'observed-outcome
                  (symbol->string (replay-decision-outcome d)))))

(define (replay-envelope->jsexpr env)
  (hasheq 'meta
          (replay-envelope-meta env)
          'records
          (map decision->jsexpr (replay-envelope-records env))))

;; Write path: envelope -> jsexpr -> fail-closed clean scan -> file.
(define (write-replay-envelope! path env)
  (define j (replay-envelope->jsexpr env))
  (assert-envelope-clean! j)
  (make-parent-directory* path)
  (call-with-output-file path #:exists 'replace (lambda (port) (write-json j port))))

(define (read-replay-envelope path)
  (define j (read-json (open-input-file path)))
  (unless (and (hash? j) (hash-has-key? j 'meta) (hash-has-key? j 'records))
    (error 'replay-fixture "malformed replay envelope: ~a" path))
  (define meta (hash-ref j 'meta))
  (unless (equal? (hash-ref meta 'evidence-class #f) (symbol->string evidence-class-replay))
    (error 'replay-fixture "envelope is not evidence-class ~a: ~a" evidence-class-replay path))
  j)
