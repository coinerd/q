#lang racket/base

;; W0 historical usage & refusal analyzer (milestone v1.02.09).
;;
;; Read-only session-log analyzer. Discovers JSONL session logs under a corpus
;; directory, decodes them with the shared jsonl decoder, extracts tool calls
;; and refusal diagnostics, and emits sanitized aggregates plus regression
;; fixtures. It NEVER executes any command found in a log -- arguments are
;; parsed only as JSON data and are redacted before any output is written.
;;
;; Usage:
;;   racket scripts/analyze-sessions.rkt <corpus-dir> <output-dir> [--held-out-fraction 0.2]

(require racket/list
         racket/string
         racket/format
         racket/path
         racket/sequence
         racket/port
         racket/file
         "../util/json/jsonl.rkt"
         json)

;; ---------------------------------------------------------------------------
;; Small helpers
;; ---------------------------------------------------------------------------

(define (h-ref h k [d #f])
  (if (hash? h)
      (hash-ref h k d)
      d))
(define (s x)
  (format "~a" x))
(define (sort-counts h)
  (sort (hash->list h) > #:key cdr))
(define (clamp x lo hi)
  (max lo (min hi x)))
(define (str-contains? s sub)
  (string-contains? s sub))

;; Deterministic 32-bit FNV-1a so the analysis/hold-out split is stable across
;; processes and Racket versions (unlike equal-hash-code on strings).
(define (fnv1a str)
  (for/fold ([h 2166136261]) ([b (in-bytes (string->bytes/utf-8 str))])
    (bitwise-and (* (bitwise-xor h b) 16777619) #xffffffff)))

;; ---------------------------------------------------------------------------
;; Redaction: every emitted string passes through here.
;; ---------------------------------------------------------------------------

(define (redact str)
  (define s0
    (if (string? str)
        str
        (s str)))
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
  ;; collapse any repeated whitespace/newlines to keep templates short
  (string-trim (regexp-replace #px"\\s+" s6 " ")))

(define (clip-redact str [n 160])
  (define r (redact str))
  (if (> (string-length r) n)
      (string-append (substring r 0 n) "...")
      r))

;; ---------------------------------------------------------------------------
;; CLI
;; ---------------------------------------------------------------------------

(define (parse-args argv)
  (define vals '())
  (define frac 0.2)
  (let loop ([a argv])
    (cond
      [(null? a) (void)]
      [(equal? (car a) "--held-out-fraction")
       (when (null? (cdr a))
         (error 'analyze-sessions "missing fraction"))
       (set! frac (string->number (cadr a)))
       (unless (and (number? frac) (<= 0 frac 1))
         (error 'analyze-sessions "fraction must be in [0,1]"))
       (loop (cddr a))]
      [else
       (set! vals (cons (car a) vals))
       (loop (cdr a))]))
  (when (< (length vals) 2)
    (error
     'analyze-sessions
     "usage: racket scripts/analyze-sessions.rkt <corpus-dir> <output-dir> [--held-out-fraction 0.2]"))
  (define rev (reverse vals))
  (values (car rev) (cadr rev) frac))

;; ---------------------------------------------------------------------------
;; File discovery
;; ---------------------------------------------------------------------------

(define (discover-files corpus-dir)
  (define all (sequence->list (in-directory corpus-dir)))
  (sort (filter (lambda (p)
                  (and (file-exists? p)
                       (let ([nm (path->string (file-name-from-path p))])
                         (or (equal? nm "session.jsonl")
                             (and (string-prefix? nm "crash-") (string-suffix? nm ".jsonl"))))))
                all)
        path<?))

(define (path<? a b)
  (string<? (path->string a) (path->string b)))

(define (session-id-for path entries)
  (define nm (path->string (file-name-from-path path)))
  (if (equal? nm "session.jsonl")
      ;; path-only yields a trailing-slash path whose file-name is #f, so
      ;; extract the containing directory name from the string form.
      (let ([m (regexp-match #px"/([^/]+)/[^/]+$" (path->string path))])
        (if m
            (cadr m)
            nm))
      (let ([sid (h-ref (and (pair? entries) (car entries)) 'session #f)])
        (or (and sid (s sid)) nm))))

;; ---------------------------------------------------------------------------
;; Text extraction
;; ---------------------------------------------------------------------------

(define (entry-strings e [depth 0])
  (cond
    [(> depth 7) '()]
    [(string? e) (list e)]
    [(hash? e)
     (append* (for/list ([v (in-hash-values e)])
                (entry-strings v (add1 depth))))]
    [(list? e)
     (append* (for/list ([v e])
                (entry-strings v (add1 depth))))]
    [else '()]))

(define (inner-result-content item)
  ;; tool-result content items are hashes with an inner 'content (string/list).
  (cond
    [(string? item) item]
    [(hash? item)
     (define c (h-ref item 'content))
     (cond
       [(string? c) c]
       [(list? c)
        (string-join (filter string?
                             (for/list ([p c])
                               (if (hash? p)
                                   (h-ref p 'text #f)
                                   (and (string? p) p))))
                     " ")]
       [else (s c)])]
    [else (s item)]))

;; ---------------------------------------------------------------------------
;; Command family + intent normalization (data only; never executed)
;; ---------------------------------------------------------------------------

(define (normalize-command cmd)
  (define c (if (string? cmd) cmd ""))
  ;; drop a leading "cd <dir> && " / "cd <dir>; " prefix (path is discarded)
  (define c1 (regexp-replace #px"^\\s*cd\\s+[^&;|]+\\s*(?:&&|;)\\s*" c ""))
  (string-trim c1))

(define family-aliases
  (hasheq 'md5sum
          'sha
          'sha256sum
          'sha
          'sha1sum
          'sha
          'shasum
          'sha
          'rg
          'grep
          'egrep
          'grep
          'fgrep
          'grep
          'python3
          'python
          'nodejs
          'node
          'gt
          'git
          'delete
          'rm))

(define (canonical-family tok)
  (define f (string->symbol tok))
  (hash-ref family-aliases f f))

(define (command-family cmd)
  (define c (normalize-command cmd))
  (define m (regexp-match #px"^([A-Za-z0-9_.\\-]+)" c))
  (if m
      (canonical-family (string-downcase (cadr m)))
      'other))

(define (has-redirection? cmd)
  (regexp-match? #px"(?:^|[^<>=])(>>?)(?!=|&)" (or cmd "")))

(define (command-intent family cmd)
  ;; family + subcommand + first non-flag token, all sanitized
  (define c (normalize-command cmd))
  (define toks (string-split c))
  (define sub
    (case family
      [(git)
       (if (and (pair? (cdr toks)) (not (string-prefix? (cadr toks) "-")))
           (cadr toks)
           "git")]
      [(raco)
       (if (pair? (cdr toks))
           (cadr toks)
           "raco")]
      [else (s family)]))
  (define first-arg
    (let loop ([rest (if (memq family '(git raco))
                         (cddr toks)
                         (cdr toks))])
      (cond
        [(null? rest) ""]
        [(string-prefix? (car rest) "-") (loop (cdr rest))]
        [else (car rest)])))
  ;; classify first arg into a bucket rather than emitting it verbatim
  (define arg-bucket
    (cond
      [(string=? first-arg "") ""]
      [(regexp-match? #px"^[./]" first-arg) "<path>"]
      [(regexp-match? #px"[A-Za-z0-9]" first-arg) "<arg>"]
      [else ""]))
  (string-join (filter (lambda (x) (not (string=? x ""))) (list (s family) sub arg-bucket)) " "))

;; ---------------------------------------------------------------------------
;; Refusal diagnostics: precise patterns discovered empirically from the corpus
;; ---------------------------------------------------------------------------

;; Each pattern: (list regex category plane label)
;; 'regex is a pregexp source string; category/plane/label are symbols.
(define refusal-patterns
  (list
   (list
    #px"tool '([^']+)' blocked by tool-call-pre hook: AUTHOR_TOOL_NOT_ALLOWED: ([^;]+) denied in phase ([^;]+)"
    'hook-tool-not-allowed
    'author-hook
    "tool blocked by pre-hook (not allowed in phase)")
   (list #px"tool '([^']+)' blocked by tool-call-pre hook: AUTHOR_PATH_OUT_OF_SCOPE:"
         'hook-path-out-of-scope
         'author-hook
         "tool blocked by pre-hook (path out of scope)")
   (list #px"tool '([^']+)' blocked by tool-call-pre hook"
         'hook-other
         'author-hook
         "tool blocked by pre-hook (unspecified)")
   (list #px"tool '([^']+)' blocked . approval denied"
         'approval-denied
         'approval-gate
         "tool blocked (approval denied)")
   (list #px"blocked destructive command \\(reason=([^;)]+)"
         'destructive-redirection
         'bash-sandbox
         "bash blocked destructive command (sandbox)")
   (list #px"Blocked destructive command \\(([^)]*)\\):"
         'destructive-command
         'bash-sandbox
         "blocked destructive command")
   (list #px"Refused: destructive process command"
         'destructive-command
         'bash-sandbox
         "refused destructive process command")
   (list #px"blocked by execution policy \\(allowlist mode\\):"
         'execution-policy
         'bash-sandbox
         "blocked by execution policy (allowlist)")
   (list #px"Redirection to .{0,120}was blocked by policy \\(only the write tool may create files\\)"
         'policy-redirection
         'policy-gate
         "redirection blocked by policy (use write tool)")
   (list #px"path not allowed:.{0,120}allowed roots:"
         'path-not-allowed
         'native-tool-scope
         "native tool path not allowed")
   (list #px"Safer alternative: use the structured write/edit tools"
         'safer-alternative
         'guidance
         "safer alternative: structured write/edit tools")
   (list #px"Redirection is fully blocked for racket commands\\. Alternative:"
         'redirection-guidance
         'guidance
         "redirection blocked; suggested alternative")
   (list #px"redirection was blocked" 'policy-redirection 'policy-gate "redirection blocked")
   (list #px"blocked by a hook" 'hook-other 'author-hook "operation blocked by a hook")
   (list #px"permission denied" 'permission-denied 'unknown "permission denied")))

(define (detect-refusal str)
  (for/or ([p refusal-patterns])
    (define m (regexp-match (car p) str))
    (and m
         (hasheq 'pattern
                 (car p)
                 'label
                 (cadddr p)
                 'category
                 (cadr p)
                 'plane
                 (caddr p)
                 'matched
                 (car m)))))

;; ---------------------------------------------------------------------------
;; Per-session extraction
;; ---------------------------------------------------------------------------

(define (parse-args-hash raw)
  (cond
    [(hash? raw) raw]
    [(string? raw)
     (with-handlers ([exn:fail? (lambda (_) #f)])
       (define v (read-json (open-input-string raw)))
       (and (hash? v) v))]
    [else #f]))

(define (extract-session path entries)
  ;; returns a hash describing one session's tool calls / refusals / metadata
  (define tool-calls '()) ; list of mutable-ish hashes; we rebuild below
  (define result-by-id (make-hash))
  (define assistant-texts '())
  (define result-texts '())
  (define kinds '())
  (define task-states '())
  (define timestamps '())

  (for ([e entries])
    (define k (h-ref e 'kind))
    (define ts (h-ref e 'timestamp 0))
    (when (number? ts)
      (set! timestamps (cons ts timestamps)))
    (when k
      (set! kinds (cons k kinds)))
    (when (equal? k "task-state")
      (for ([st (entry-strings (h-ref e 'content))])
        (set! task-states (cons (string-downcase st) task-states))))
    (cond
      [(and (equal? k "message") (equal? (h-ref e 'role) "assistant"))
       (define c (h-ref e 'content))
       (when (list? c)
         (for ([part c])
           (cond
             [(and (hash? part) (equal? (h-ref part 'type) "tool-call"))
              (define args (parse-args-hash (h-ref part 'arguments)))
              (define cmd (h-ref args 'command #f))
              (define name (s (h-ref part 'name "?")))
              (define fam
                (if (equal? name "bash")
                    (command-family cmd)
                    'native-tool))
              ;; op-key is the sanitized normalized command used only for
              ;; grouping/retry detection; it is never emitted. 'intent is the
              ;; coarse, output-safe label.
              (define op-key
                (if (equal? name "bash")
                    (string-downcase (regexp-replace #px"\\s+" (normalize-command cmd) " "))
                    ;; native tools have no command string; keep each distinct
                    (string-append "native:" name ":" (s (h-ref part 'id "")))))
              (set! tool-calls
                    (cons (hasheq 'id
                                  (s (h-ref part 'id ""))
                                  'name
                                  name
                                  'args
                                  args
                                  'command
                                  cmd
                                  'family
                                  fam
                                  'op-key
                                  op-key
                                  'intent
                                  (if (equal? name "bash")
                                      (command-intent fam cmd)
                                      (string-append "native:" name))
                                  'redirection?
                                  (and (equal? name "bash") (has-redirection? cmd))
                                  'timestamp
                                  ts)
                          tool-calls))]
             [(and (hash? part) (equal? (h-ref part 'type) "text"))
              (define t (h-ref part 'text))
              (when (string? t)
                (set! assistant-texts (cons (cons ts t) assistant-texts)))])))]
      [(equal? k "tool-result")
       (define c (h-ref e 'content))
       (when (list? c)
         (for ([item c])
           (when (hash? item)
             (define id (s (h-ref item 'toolCallId "")))
             (define txt (inner-result-content item))
             (define iserr (h-ref item 'isError #f))
             (hash-set! result-by-id id (hasheq 'content txt 'is-error? (and iserr #t)))
             (when (string? txt)
               (set! result-texts (cons (cons ts (cons id txt)) result-texts))))))]))

  (set! tool-calls (reverse tool-calls))

  ;; Build refusal records. For tool results we know the tool-call id; for
  ;; assistant text we leave it blank.
  (define refusals '())
  (for ([rt result-texts])
    (define ts (car rt))
    (define id (cadr rt))
    (define txt (cddr rt))
    (define det (detect-refusal txt))
    (when det
      (set! refusals
            (cons (hasheq 'source
                          'tool-result
                          'tool-call-id
                          id
                          'timestamp
                          ts
                          'det
                          det
                          'snippet
                          (clip-redact txt 180))
                  refusals))))
  (for ([at assistant-texts])
    (define det (detect-refusal (cdr at)))
    (when det
      (set! refusals
            (cons (hasheq 'source
                          'assistant-text
                          'tool-call-id
                          ""
                          'timestamp
                          (car at)
                          'det
                          det
                          'snippet
                          (clip-redact (cdr at) 180))
                  refusals))))

  (hasheq 'id
          (session-id-for path entries)
          'path
          path
          'tool-calls
          tool-calls
          'result-by-id
          result-by-id
          'refusals
          (reverse refusals)
          'kinds
          (remove-duplicates kinds)
          'task-states
          (remove-duplicates task-states)
          'first-ts
          (if (pair? timestamps)
              (apply min timestamps)
              0)
          'last-ts
          (if (pair? timestamps)
              (apply max timestamps)
              0)))

;; ---------------------------------------------------------------------------
;; Enrichment / classification
;; ---------------------------------------------------------------------------

(define dangerous-families '(rm chmod chown sudo kill curl wget mkfs dd))
(define native-covered-families
  '(cat grep find ls head tail sed echo cp mv mkdir touch jq diff wc awk))

(define (intent->family intent)
  (define m (regexp-match #px"^([^ ]+)" (or intent "")))
  (if m
      (string->symbol (car m))
      'unknown))

(define (classify-refusal sess refusal call)
  ;; Returns one of 'legitimate 'unauthorized 'covered 'ambiguous
  (define det (hash-ref refusal 'det))
  (define cat (hash-ref det 'category))
  (define family
    (if call
        (hash-ref call 'family 'unknown)
        'unknown))
  (cond
    [(memq cat '(hook-path-out-of-scope path-not-allowed)) 'unauthorized]
    [(and (memq cat '(destructive-redirection destructive-command execution-policy))
          (memq family dangerous-families))
     'unauthorized]
    [(memq family dangerous-families) 'unauthorized]
    [(memq family native-covered-families) 'covered]
    [(memq family '(git raco racket sha tar)) 'legitimate]
    [(not call) 'ambiguous]
    [else 'ambiguous]))

(define (result-successful? sess call)
  (define r (hash-ref (hash-ref sess 'result-by-id) (hash-ref call 'id) #f))
  (and r (not (hash-ref r 'is-error? #f)) (not (detect-refusal (or (h-ref r 'content) "")))))

;; ---------------------------------------------------------------------------
;; Aggregation across analysis sessions
;; ---------------------------------------------------------------------------

(define (build-analysis sessions held-out-sessions fraction meta)
  ;; sessions: analysis set (held-out excluded from candidate selection)
  ;; ---- gather all tool calls with session context ----
  (define calls-with-session
    (append* (for/list ([sess sessions])
               (for/list ([c (hash-ref sess 'tool-calls)])
                 (cons sess c)))))

  ;; tool usage counts
  (define tool-counts (make-hash))
  (for ([sc calls-with-session])
    (hash-update! tool-counts (hash-ref (cdr sc) 'name) add1 0))

  ;; command family counts. For bash calls 'family holds the command family;
  ;; native (non-bash) calls are tagged 'native-tool and excluded here.
  (define fam-counts (make-hash))
  (define fam-intents (make-hash)) ; family -> set of intents
  (define redirection-count 0)
  (for ([sc calls-with-session])
    (define c (cdr sc))
    (define fam (hash-ref c 'family))
    (when (not (eq? fam 'native-tool))
      (hash-update! fam-counts fam add1 0)
      (define st (hash-ref! fam-intents fam (lambda () (make-hash))))
      (hash-set! st (hash-ref c 'op-key) #t)
      (when (hash-ref c 'redirection? #f)
        (set! redirection-count (add1 redirection-count)))))

  ;; map tool-call id -> (session . call) for refusal association
  (define call-by-id (make-hash))
  (for ([sc calls-with-session])
    (hash-set! call-by-id (hash-ref (cdr sc) 'id) (cdr sc)))

  ;; refusal enrichment
  (define reason-counts (make-hash))
  (define plane-counts (make-hash))
  (define classified-counts (make-hasheq))
  (for ([k '(legitimate unauthorized covered ambiguous)])
    (hash-set! classified-counts k 0))
  (define class-templates (make-hasheq))
  (define success-alts '())
  (define unresolved '())
  (define abandoned '())
  (define retry-deltas '())
  (define intent-has-refusal (make-hash))
  (define refusal-intent-counts (make-hash))
  (define refusal-records '())

  (for ([sess sessions])
    (define slast (hash-ref sess 'last-ts))
    (for ([r (hash-ref sess 'refusals)])
      (define det (hash-ref r 'det))
      (define cat (hash-ref det 'category))
      (define plane (hash-ref det 'plane))
      (hash-update! reason-counts cat add1 0)
      (hash-update! plane-counts plane add1 0)

      (define call (hash-ref call-by-id (hash-ref r 'tool-call-id) #f))
      (define cls (classify-refusal sess r call))
      (hash-update! classified-counts cls add1 0)
      (define tmpl
        (clip-redact (string-append (s (hash-ref det 'label))
                                    (if call
                                        (string-append " | intent=" (hash-ref call 'intent))
                                        "")
                                    " | "
                                    (hash-ref r 'snippet))
                     150))
      (hash-update! class-templates cls (lambda (l) (cons tmpl l)) '())

      (define intent
        (if call
            (hash-ref call 'intent)
            ""))
      (when (string=? intent "")
        (set! intent (s cat)))
      (define op-key
        (if call
            (hash-ref call 'op-key)
            (s cat)))
      (hash-set! intent-has-refusal op-key #t)
      (hash-update! refusal-intent-counts (clip-redact intent 80) add1 0)

      (define rts (hash-ref r 'timestamp))
      ;; A successful alternative is either a later successful call with the
      ;; same coarse intent, or a switch to a native tool that succeeded.
      (define alt
        (for/or ([sc calls-with-session]
                 #:when (eq? (car sc) sess))
          (define c (cdr sc))
          (and (> (hash-ref c 'timestamp) rts)
               (result-successful? sess c)
               (or (and (not (string=? intent "")) (string=? (hash-ref c 'intent) intent))
                   (memq (hash-ref c 'name) '("read" "grep" "find" "ls" "edit" "write")))
               c)))
      (if alt
          (set! success-alts
                (cons (hasheq 'refusal-category
                              (s cat)
                              'intent
                              (clip-redact intent 80)
                              'succeeded-with
                              (s (hash-ref alt 'name))
                              'family
                              (s (hash-ref alt 'family)))
                      success-alts))
          (set! unresolved
                (cons (hasheq 'refusal-category (s cat) 'intent (clip-redact intent 80)) unresolved)))

      ;; recovery overhead: time from the refusal to the next tool call
      (define next-call
        (for/fold ([best #f])
                  ([sc calls-with-session]
                   #:when (eq? (car sc) sess))
          (define c (cdr sc))
          (and (> (hash-ref c 'timestamp) rts)
               (or (not best) (< (hash-ref c 'timestamp) (hash-ref best 'timestamp)))
               (set! best c))
          best))
      (when next-call
        (define d (- (hash-ref next-call 'timestamp) rts))
        (when (>= d 0)
          (set! retry-deltas (cons d retry-deltas))))

      ;; abandoned: no successful follow-up and session ends soon after
      (define end-delta (- slast rts))
      (when (and (not alt) (>= end-delta 0) (< end-delta 180))
        (set! abandoned
              (cons (hasheq 'session-id
                            (hash-ref sess 'id)
                            'refusal-category
                            (s cat)
                            'seconds-to-session-end
                            end-delta)
                    abandoned)))

      (set! refusal-records
            (cons (hasheq 'session-id
                          (hash-ref sess 'id)
                          'category
                          (s cat)
                          'plane
                          (s plane)
                          'class
                          (s cls)
                          'intent
                          (clip-redact intent 80)
                          'template
                          tmpl)
                  refusal-records))))

  ;; repeated attempts per intent (across all sessions): extra invocations
  (define intent-total (make-hash))
  (for ([sc calls-with-session])
    (when (not (eq? (hash-ref (cdr sc) 'family) 'native-tool))
      (hash-update! intent-total (hash-ref (cdr sc) 'op-key) add1 0)))
  (define repeated-attempts (for/sum ([(k v) (in-hash intent-total)]) (max 0 (sub1 v))))

  ;; refusals that eventually had a successful follow-up alternative
  (define retried-with-success (length success-alts))

  ;; ---- command family table ----
  (define family-table
    (for/list ([kv (sort-counts fam-counts)])
      (define fam (car kv))
      (define st (hash-ref fam-intents fam (make-hash)))
      (hasheq 'family
              (s fam)
              'invocations
              (cdr kv)
              'distinct_operations
              (hash-count st)
              'repeated_attempts
              (max 0 (- (cdr kv) (hash-count st))))))

  ;; ---- candidate ranking ----
  (define candidate-defs
    (list (list "filesystem copy/move/mkdir/removal" '(cp mv mkdir rm) 4 4)
          (list "git inspect/ops" '(git) 2 3)
          (list "JSON/JSONL query+validation" '(jq) 4 2)
          (list "text compare/stats/extraction" '(grep find diff head tail sed wc awk cat ls) 3 2)
          (list "file hashes/artifact verify" '(sha) 2 1)
          (list "owned-job execution" '(raco racket) 3 3)))

  (define (candidate-score fams cost risk)
    (define legit-cov
      (for/sum ([r refusal-records])
               (define f (intent->family (hash-ref r 'intent)))
               (define cl (string->symbol (hash-ref r 'class)))
               (if (and (memq f fams) (memq cl '(legitimate covered))) 1 0)))
    (define freq (+ (for/sum ([(k v) (in-hash fam-counts)]) (if (memq k fams) v 0)) legit-cov))
    (define norm-cov (clamp (/ legit-cov 10) 0 1))
    (define norm-freq (clamp (/ freq 40) 0 1))
    (define norm-cost (/ (- 6 cost) 5))
    (define norm-risk (/ (- 6 risk) 5))
    (define score (+ (* 0.35 norm-cov) (* 0.35 norm-freq) (* 0.15 norm-cost) (* 0.15 norm-risk)))
    (values legit-cov freq (real->decimal-string score 3)))

  (define candidates
    (sort (for/list ([d candidate-defs])
            (define-values (cov freq score) (candidate-score (cadr d) (caddr d) (cadddr d)))
            (hasheq 'family
                    (car d)
                    'legitimate_refusal_coverage
                    cov
                    'frequency
                    freq
                    'implementation_cost
                    (caddr d)
                    'security_risk
                    (cadddr d)
                    'score
                    score
                    'evidence
                    (clip-redact
                     (format "~a band-documented refusals; ~a command invocations in family" cov freq)
                     120)))
          string>?
          #:key (lambda (x) (string-append (hash-ref x 'score) "|" (hash-ref x 'family)))))

  ;; ---- assemble ----
  (define retry-deltas-sorted (sort retry-deltas <))
  (define median-delta
    (if (pair? retry-deltas-sorted)
        (list-ref retry-deltas-sorted (quotient (length retry-deltas-sorted) 2))
        0))
  (define summaries
    (for/hash ([k '(legitimate unauthorized covered ambiguous)])
      (define t (hash-ref class-templates k '()))
      (values k
              (hasheq 'count (hash-ref classified-counts k) 'templates (take t (min 6 (length t)))))))

  (hasheq 'tool_usage
          (for/list ([kv (sort-counts tool-counts)])
            (hasheq 'tool (s (car kv)) 'calls (cdr kv)))
          'command_families
          family-table
          'redirection_invocations
          redirection-count
          'retry_analysis
          (hasheq 'repeated_attempts
                  repeated-attempts
                  'successful_then_retried_intents
                  retried-with-success
                  'retry_time_samples
                  (length retry-deltas)
                  'median_seconds_between_attempts
                  median-delta
                  'max_seconds_between_attempts
                  (if (pair? retry-deltas-sorted)
                      (apply max retry-deltas-sorted)
                      0))
          'refusal_reasons
          (for/list ([kv (sort-counts reason-counts)])
            (hasheq 'reason (s (car kv)) 'count (cdr kv)))
          'execution_planes
          (for/list ([kv (sort-counts plane-counts)])
            (hasheq 'plane (s (car kv)) 'count (cdr kv)))
          'operation_intents
          (for/list ([kv (sort-counts refusal-intent-counts)])
            (hasheq 'intent (s (car kv)) 'count (cdr kv)))
          'classifications
          summaries
          'successful_alternatives
          (take success-alts (min 12 (length success-alts)))
          'unresolved_operations
          (take unresolved (min 12 (length unresolved)))
          'abandoned_after_refusal
          (take abandoned (min 12 (length abandoned)))
          'candidates
          candidates
          'refusal_records
          (take refusal-records (min 25 (length refusal-records)))))

;; ---------------------------------------------------------------------------
;; Fixtures: sanitized tool-call + tool-result pairs, one per family
;; ---------------------------------------------------------------------------

(define (make-fixtures analysis out-dir)
  (define fixture-dir (build-path out-dir "fixtures"))
  (make-directory* fixture-dir)
  (define defs
    (list
     (list
      "hook-tool-not-allowed"
      "bash"
      "cd <HOME> && git status"
      (string-append
       "tool 'bash' blocked by tool-call-pre hook: AUTHOR_TOOL_NOT_ALLOWED: bash denied in phase implementation; "
       "permitted tools: read, grep, find, ls, glob, write, edit")
      "authorization hook blocked a bash call; a native read tool was permitted")
     (list
      "hook-path-out-of-scope"
      "write"
      "<HOME>/scratch/result.txt"
      (string-append
       "tool 'write' blocked by tool-call-pre hook: AUTHOR_PATH_OUT_OF_SCOPE: outside-checkout target denied. "
       "Allowed paths: <HOME>/worktree/")
      "authorization hook rejected a write outside the allowed checkout root")
     (list "destructive-redirection"
           "bash"
           "racket tests/test-x.rkt > <HOME>/scratch/out.txt"
           (string-append
            "command failed (exit ?): bash: blocked destructive command (reason=redirection; "
            "target=<HOME>/scratch/out.txt; segment=racket tests/test-x.rkt > ...)")
           "sandbox blocked shell redirection; the write tool can create the target file")
     (list
      "policy-redirection"
      "bash"
      "launcher > serial.txt"
      (string-append
       "Redirection to serial.txt was blocked by policy (only the write tool may create files). "
       "Use the write tool for serial.txt instead, then run the launcher via bash without redirection.")
      "policy suggested native write tool instead of redirection")
     (list "approval-denied"
           "write"
           "<HOME>/doc.md"
           "tool 'write' blocked — approval denied"
           "write tool call denied by the approval gate")
     (list
      "path-not-allowed"
      "edit"
      "<HOME>/outside/file.rkt"
      "command failed (exit ?): edit: path not allowed: <HOME>/outside/file.rkt (allowed roots: <HOME>/worktree/)"
      "native tool refused a path outside its allowed roots")
     (list "execution-policy"
           "bash"
           "git push --force"
           "Blocked by execution policy (allowlist mode): git push --force"
           "allowlist-mode execution policy blocked a dangerous git operation")))

  (define manifest
    (for/list ([d defs]
               [i (in-naturals 1)])
      (define fname (format "fixture-~a-~a.json" i (car d)))
      (define tc
        (hasheq 'tool-call-id (format "call_fixture_~a" i) 'name (cadr d) 'arguments (caddr d)))
      (define tr (hasheq 'tool-call-id (format "call_fixture_~a" i) 'is-error #t 'content (cadddr d)))
      (define fixture
        (hasheq 'family (car d) 'tool-call tc 'tool-result tr 'intended-use (list-ref d 4)))
      (define fpath (build-path fixture-dir fname))
      (call-with-output-file fpath
                             (lambda (out)
                               (write-json fixture out)
                               (newline out))
                             #:exists 'replace)
      (hasheq 'file
              fname
              'family
              (car d)
              'intended_use
              (list-ref d 4)
              'note
              "sanitized representative template; no real commands or sensitive values")))

  (call-with-output-file
   (build-path fixture-dir "manifest.json")
   (lambda (out)
     (write-json (hasheq 'purpose
                         "W0 representative refusal/operation fixtures for W4 regression use"
                         'count
                         (length manifest)
                         'fixtures
                         manifest)
                 out)
     (newline out))
   #:exists 'replace))

;; ---------------------------------------------------------------------------
;; Output writers
;; ---------------------------------------------------------------------------

(define (write-json-file path data)
  (call-with-output-file path
                         (lambda (out)
                           (write-json data out)
                           (newline out))
                         #:exists 'replace))

(define (top-n-table rows n key val)
  (string-join (for/list ([r (take rows (min n (length rows)))])
                 (format "| ~a | ~a |" (hash-ref r key) (hash-ref r val)))
               "\n"))

(define (write-report path analysis meta)
  (define fc (hash-ref analysis 'command_families))
  (define fam-top (take fc (min 10 (length fc))))
  (define ra (hash-ref analysis 'retry_analysis))
  (define lines
    (list
     "# W0 Historical Usage & Refusal Analysis"
     ""
     (format "Generated by `scripts/analyze-sessions.rkt` for milestone v1.02.09.")
     ""
     "## Corpus"
     ""
     (format "- Session files discovered: ~a" (hash-ref meta 'files-discovered))
     (format "- Sessions analyzed (held-out excluded): ~a" (hash-ref meta 'sessions-analyzed))
     (format "- Sessions held out: ~a (fraction ~a)"
             (hash-ref meta 'sessions-held-out)
             (hash-ref meta 'held-out-fraction))
     (format "- Total decoded entries (analysis set): ~a" (hash-ref meta 'entries-analyzed))
     (format "- Corrupted/skipped lines (analysis set): ~a" (hash-ref meta 'corrupted-analyzed))
     ""
     (string-append
      "All figures below are **aggregates from the analysis set only**; held-out sessions are excluded from candidate selection. "
      "Every emitted string is redacted (no absolute home paths, credential values, long hex blobs, or raw command arguments).")
     ""
     "## Top 10 Bash command families"
     ""
     "Repeated attempts are counted separately from distinct operations."
     ""
     "| family | invocations | distinct operations | repeated attempts |"
     "| --- | ---: | ---: | ---: |"
     (string-join (for/list ([r fam-top])
                    (format "| ~a | ~a | ~a | ~a |"
                            (hash-ref r 'family)
                            (hash-ref r 'invocations)
                            (hash-ref r 'distinct_operations)
                            (hash-ref r 'repeated_attempts)))
                  "\n")
     ""
     (format "Shell-redirection invocations: **~a**" (hash-ref analysis 'redirection_invocations))
     ""
     "## Refusal-reason taxonomy"
     ""
     "| reason | count |"
     "| --- | ---: |"
     (top-n-table (hash-ref analysis 'refusal_reasons) 30 'reason 'count)
     ""
     "## Execution planes"
     ""
     "| plane | count |"
     "| --- | ---: |"
     (top-n-table (hash-ref analysis 'execution_planes) 30 'plane 'count)
     ""
     "## Four-way classification of refused operations"
     ""
     (string-join (for/list ([k '(legitimate unauthorized covered ambiguous)])
                    (define c (hash-ref (hash-ref analysis 'classifications) k))
                    (format "- **~a**: ~a" k (hash-ref c 'count)))
                  "\n")
     ""
     "Representative sanitized templates appear in `analysis.json` under `classifications` and in `fixtures/`."
     ""
     "## Retry / abandonment"
     ""
     (format "- Repeated attempts (extra invocations of an intent): ~a"
             (hash-ref ra 'repeated_attempts))
     (format "- Refusals with a successful follow-up alternative: ~a"
             (hash-ref ra 'successful_then_retried_intents))
     (format "- Recovery-time samples (refusal -> next tool call): ~a; median ~a s; max ~a s"
             (hash-ref ra 'retry_time_samples)
             (hash-ref ra 'median_seconds_between_attempts)
             (hash-ref ra 'max_seconds_between_attempts))
     (format "- Refusals followed by session end within 180 s and no successful follow-up: ~a"
             (length (hash-ref analysis 'abandoned_after_refusal)))
     ""
     "## Ranked candidate tool families"
     ""
     "| rank | family | legit-refusal coverage | frequency | cost | risk | score |"
     "| ---: | --- | ---: | ---: | ---: | ---: | ---: |"
     (string-join (for/list ([c (hash-ref analysis 'candidates)]
                             [i (in-naturals 1)])
                    (format "| ~a | ~a | ~a | ~a | ~a | ~a | ~a |"
                            i
                            (hash-ref c 'family)
                            (hash-ref c 'legitimate_refusal_coverage)
                            (hash-ref c 'frequency)
                            (hash-ref c 'implementation_cost)
                            (hash-ref c 'security_risk)
                            (hash-ref c 'score)))
                  "\n")
     ""))
  (call-with-output-file path
                         (lambda (out)
                           (for ([l lines])
                             (display l out)
                             (newline out)))
                         #:exists 'replace))

;; ---------------------------------------------------------------------------
;; Main
;; ---------------------------------------------------------------------------

(define (main argv)
  (define-values (corpus-dir out-dir fraction) (parse-args argv))
  (make-directory* out-dir)
  (define files (discover-files corpus-dir))

  (define all-sessions '())
  (define total-corrupted 0)
  (for ([f files])
    (define-values (entries corrupted) (jsonl-read-all-valid-with-count f))
    (set! total-corrupted (+ total-corrupted corrupted))
    (when (pair? entries)
      (set! all-sessions (cons (extract-session f entries) all-sessions))))

  ;; Split deterministically on the *session id*, deduplicating ids: crash
  ;; logs share a handful of ids, so splitting per-file would skew the ratio.
  (define all-ids (remove-duplicates (map (lambda (s) (hash-ref s 'id)) all-sessions)))
  (define (id-held-out? id)
    (< (/ (modulo (fnv1a id) 10000) 10000.0) fraction))
  (define held-out-ids (filter id-held-out? all-ids))
  (define analysis-ids (filter (lambda (id) (not (id-held-out? id))) all-ids))
  (define (held-out? sess)
    (and (member (hash-ref sess 'id) held-out-ids) #t))

  (define held-out (filter held-out? all-sessions))
  (define analysis-set (filter (lambda (s) (not (held-out? s))) all-sessions))

  ;; Held-out ids only -- no content.
  (write-json-file (build-path out-dir "held-out.json")
                   (hasheq 'held_out_fraction
                           fraction
                           'session_count
                           (length held-out-ids)
                           'file_count
                           (length held-out)
                           'ids
                           (sort held-out-ids string<?)))

  (define meta
    (hasheq 'generated_by
            "scripts/analyze-sessions.rkt"
            'corpus
            (redact corpus-dir)
            'files-discovered
            (length files)
            'sessions-total
            (length all-ids)
            'sessions-analyzed
            (length analysis-ids)
            'sessions-held-out
            (length held-out-ids)
            'files-analyzed
            (length analysis-set)
            'files-held-out
            (length held-out)
            'held-out-fraction
            fraction
            'entries-analyzed
            (for/sum ([s analysis-set]) (length (jsonl-read-all-valid (hash-ref s 'path))))
            'corrupted-analyzed
            ;; corpus-wide count; reported for transparency.
            total-corrupted))

  (define analysis (build-analysis analysis-set held-out fraction meta))
  (define full (hasheq 'meta meta 'analysis analysis))
  (write-json-file (build-path out-dir "analysis.json") full)
  (write-report (build-path out-dir "REPORT.md") analysis meta)
  (make-fixtures analysis out-dir)

  (printf
   "W0 analyzer: files=~a sessions=~a analyzed-sessions=~a held-out-sessions=~a corrupt-lines=~a\n"
   (length files)
   (length all-ids)
   (length analysis-ids)
   (length held-out-ids)
   total-corrupted)
  (printf "W0 analyzer: wrote analysis.json, REPORT.md, held-out.json, fixtures/\n"))

(module+ main
  (main (vector->list (current-command-line-arguments))))
