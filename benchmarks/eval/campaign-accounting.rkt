#lang racket/base
;; One private, pre-provisioned authority per OFFLINE pair. Not an approval
;; mechanism. No implicit initialization, recovery by resetting, or live adapter.
(require "campaign-sites.rkt"
         racket/list
         racket/string
         json
         (only-in "../../llm/provider.rkt" provider-stream)
         (only-in "../../llm/openai-compatible.rkt" make-openai-compatible-provider)
         (only-in "../../llm/model.rkt" model-request? model-request-settings)
         racket/sandbox
         (only-in "../../llm/provider-errors.rkt"
                  provider-error?
                  provider-error-category
                  provider-error-status-code
                  provider-error-context)
         (only-in "../../llm/rate-limit-diagnostics.rkt" RATE-LIMIT-DIAGNOSTIC-KEYS)
         (only-in "../../llm/stream.rkt"
                  exn:fail:network:timeout:stream?
                  exn:fail:network:peer-closed?)
         (only-in "campaign-timing.rkt"
                  start-local-phase
                  attempt-model-time
                  exn:fail:q-timeout?
                  exn:fail:q-timeout
                  q-timeout-clock
                  q-timeout-phase
                  q-timeout-measured-ms
                  q-timeout-ceiling-ms
                  TIMEOUT-CLOCKS
                  TIMEOUT-PHASES
                  timeout-candidate
                  timeout-candidate?
                  timeout-candidate-clock
                  timeout-candidate-measured-ms
                  timeout-candidate-ceiling-ms
                  timeout-candidate-remaining-ms
                  governing-timeout
                  campaign-timeout-diagnostic
                  raise-campaign-timeout!
                  current-campaign-execution-phase
                  current-campaign-timeout-clock)
         (only-in "real-provider.rkt"
                  exn:fail:controlled-run
                  enforce-ceiling!
                  compute-cost-usd
                  current-monetary-accounting?
                  current-typed-timeout?)
         (only-in "coding.rkt" current-coding-price-table)
         (only-in "../../extensions/gsd/supplemental-evidence-authority.rkt"
                  current-supplemental-authority-root
                  call-with-supplemental-authority-lock)
         (only-in "../../extensions/gsd/evidence-repair-format.rkt" canonical-evidence-json)
         (only-in "../../extensions/gsd/supplemental-evidence-store.rkt"
                  root!
                  freeze
                  bytes-for
                  read-sealed
                  seal
                  atomic-write!
                  present?)
         (only-in "../../llm/model.rkt"
                  stream-chunk-provenance
                  stream-chunk-usage
                  stream-chunk-done?
                  stream-chunk-finish-reason
                  stream-chunk-delta-text
                  stream-chunk-delta-thinking
                  stream-chunk-delta-tool-call
                  stream-chunk-tool-call-deltas)
         (only-in "../../llm/openai-compatible.rkt"
                  exn:fail:q-local-protocol
                  exn:fail:q-local-protocol?
                  exn:fail:q-local-protocol-diagnostic-class
                  exn:fail:q-local-protocol-origin))
(provide initialize-campaign!
         limit-value
         admission-bound
         campaign-state
         call-with-campaign-arm
         campaign-totals
         campaign-admission-rejections
         usage-pair
         current-live-authorization
         current-campaign-limits
         current-campaign-settlement-hook
         attempt-model-time
         current-campaign-monotonic-ms
         current-campaign-wall-ms
         current-campaign-timeout-hook
         current-campaign-permit-hook
         current-campaign-admission-log
         transport-diagnostic-class
         transport-diagnostic-origin
         transport-failure-stage
         provider-rate-limit-metadata
         exn:fail:q-timeout?
         q-timeout-clock
         q-timeout-phase
         q-timeout-measured-ms
         q-timeout-ceiling-ms
         current-campaign-execution-phase
         current-campaign-timeout-clock
         campaign-timeout-diagnostic)

;; Bounded, allowlisted 429 metadata from a structured provider-error context.
;; Raw messages, header lines, body text and credentials are never exported.
(define (provider-rate-limit-metadata e)
  (if (and (provider-error? e) (eq? (provider-error-category e) 'rate-limit))
      (let* ([ctx (provider-error-context e)]
             [ctx (if (hash? ctx)
                      ctx
                      (hasheq))]
             [fields (for/fold ([h (hasheq)])
                               ([k (in-list RATE-LIMIT-DIAGNOSTIC-KEYS)]
                                #:when (hash-has-key? ctx k))
                       (define v (hash-ref ctx k))
                       (if (or (exact-nonnegative-integer? v)
                               (and (string? v)
                                    (<= (string-length v) 32)
                                    (regexp-match? #px"^[A-Za-z0-9_.-]+$" v)))
                           (hash-set h k v)
                           h))])
        (define context-status (hash-ref ctx 'metadata-status #f))
        (define allowlisted-status?
          (member context-status '("complete" "partial" "missing" "malformed")))
        (cond
          [(zero? (hash-count fields)) (hasheq 'metadata-status "missing")]
          [allowlisted-status? (hash-set fields 'metadata-status context-status)]
          [else
           (hash-set fields
                     'metadata-status
                     (if (and (hash-has-key? fields 'provider-error-code)
                              (hash-has-key? fields 'retry-after-ms))
                         "complete"
                         "partial"))]))
      (hasheq 'metadata-status "missing")))

;; v1.03.07 controlled live driver. A live endpoint is reachable only when
;; this parameter holds a validated, manifest-derived authorization. It is
;; never set by ordinary q execution, by tests that use loopback, or by a
;; caller that merely supplies an endpoint string.
(define current-live-authorization
  (make-parameter #f
                  (lambda (v)
                    (unless (or (not v)
                                (and (hash? v)
                                     (string? (hash-ref v 'endpoint #f))
                                     (string? (hash-ref v 'model #f))
                                     (string? (hash-ref v 'api-key #f))
                                     (hash? (hash-ref v 'thinking-field #f))
                                     (string? (hash-ref v 'reasoning-effort-field #f))
                                     (string? (hash-ref v 'manifest-sha256 #f))))
                      (error 'campaign "invalid live authorization"))
                    v)))

;; Limits are manifest-derived when the live driver binds them. The defaults
;; are the legacy limits, so offline and historical callers keep their
;; existing stricter bounds without importing the live manifest.
(define default-campaign-limits
  (hasheq 'input-tokens
          110000
          'output-tokens
          4000
          'provider-quota
          12
          'retries
          1
          'spend-usd
          1.26
          'per-send-output-tokens
          1024
          'arm-time-ms
          600000
          'campaign-time-ms
          1200000
          'per-run-tokens
          #f
          'per-run-requests
          #f
          'total-tokens
          #f
          'total-requests
          #f
          'cumulative-model-time-ms
          #f
          'total-elapsed-ms
          #f
          'prior-tokens
          0
          'prior-requests
          0
          'prior-model-time-ms
          0
          'elapsed-start-ms
          #f))
;; W15: the conservative admission bound is a pure function of the
;; manifest-derived limits and the ledger's encumbered usage. It is shared by
;; permit! and by the full 15-position offline rehearsal so the tested
;; arithmetic is exactly the arithmetic that guards a physical send.
;; No token estimate participates: serialized bytes remain the authority.
(define (admission-bound limits used-in used-out wire? bound cap)
  (if (not wire?)
      (values bound cap)
      (let* ([out (min cap
                       (- (limit-value limits 'output-tokens 4000) used-out)
                       (limit-value limits 'per-send-output-tokens 1024))]
             [legacy-in (- (limit-value limits 'input-tokens 110000) used-in)]
             [per-run (limit-value limits 'per-run-tokens)]
             [total (limit-value limits 'total-tokens)]
             [by-run (if per-run
                         (- per-run (+ used-in used-out out))
                         legacy-in)]
             [by-total (if total
                           (- total (+ (limit-value limits 'prior-tokens 0) used-in used-out out))
                           legacy-in)])
        (values (min legacy-in (or by-run legacy-in) (or by-total legacy-in)) out))))

(define (limit-value limits key [default #f])
  (define v (hash-ref limits key default))
  (if (eq? v #f) default v))
(define current-campaign-limits
  (make-parameter default-campaign-limits
                  (lambda (v)
                    (unless (hash? v)
                      (error 'campaign "invalid campaign limits"))
                    v)))
(define attempt-wall-ms attempt-model-time)

;; v1/absent timing_version preserves the historical exception types and
;; messages; timing_version 2 (current-typed-timeout? #t) emits typed diagnostics.
(define (raise-clock-exhaustion! clock phase measured ceiling)
  (if (current-typed-timeout?)
      (raise-campaign-timeout! clock
                               phase
                               (inexact->exact (floor (max 0 measured)))
                               (inexact->exact (floor (max 0 ceiling))))
      (cond
        [(and (equal? clock "cumulative-model") (> measured ceiling))
         (enforce-ceiling! 'cumulative-model-time-ms measured ceiling)]
        [(and (equal? clock "campaign-elapsed") (> measured ceiling))
         (enforce-ceiling! 'total-elapsed-ms measured ceiling)]
        [else (error 'campaign "time budget exhausted")])))

;; Test seam for interrupted settlement: invoked inside the failure handler
;; before the forced durable record. Production never binds it.
(define current-campaign-settlement-hook (make-parameter #f))
;; Deterministic clock seams and a read-only timeout observation hook. Tests
;; use the clocks to control deadlines; production leaves all three defaults.
(define current-campaign-monotonic-ms (make-parameter current-inexact-monotonic-milliseconds))
;; Test seam: observes the exact q-side request id committed by permit! before
;; the adapter sends. Production leaves it #f; loopback rehearsals echo it.
(define current-campaign-permit-hook (make-parameter #f))

;; W14: an optional observer for locally rejected requests. Each rejection is
;; a redacted, bounded event; it is never an attempt row and never a physical
;; send. Enforcement remains byte-based and unchanged: this only makes the
;; rejection visible so reconciliation can distinguish it from a transport
;; failure and from a completed stream.
(define current-campaign-admission-log
  (make-parameter #f
                  (lambda (v)
                    (unless (or (not v) (box? v))
                      (error 'campaign "invalid admission log"))
                    v)))
(define current-campaign-wall-ms (make-parameter current-inexact-milliseconds))
(define current-campaign-timeout-hook (make-parameter #f))

(define model "glm-5.3-flash")
(define prices (hash model (cons 10 40)))
(define plan "offline-v2:B,T:110000/4000/12/1/1260000/600000:10/40")
;; A bounded, redacted failure-stage token. Only fixed allowlisted tokens are
;; derived from structured provider data or known internal exception messages;
;; provider text, URLs, ids and frames are never copied into the durable row.
;; v1.03.11 W13: bounded, redacted diagnostic classification. Every value is
;; drawn from a fixed allowlist; raw exception messages never enter durable
;; records. Genuine provider transport is separated from local parsing,
;; normalization, validation, status, timeout and accounting failures.
(define (transport-diagnostic-class e)
  (cond
    [(exn:fail:q-timeout? e) "local-timeout"]
    [(exn:fail:q-local-protocol? e)
     (case (exn:fail:q-local-protocol-diagnostic-class e)
       [(parse) "local-parse"]
       [(normalization) "local-normalization"]
       [(validation request-id) "local-validation"]
       [(status) "local-status"]
       [(timeout) "local-timeout"]
       [(accounting) "local-accounting"]
       [(budget-exhaustion) "budget-exhaustion"]
       [else "local-internal"])]
    [(provider-error? e)
     (case (provider-error-category e)
       [(network) "genuine-transport"]
       [(timeout) "provider-timeout"]
       [(auth rate-limit server server-error bad-request context-overflow) "provider-response"]
       [else "provider-other"])]
    [(or (exn:fail:network:timeout:stream? e) (exn:fail:network:peer-closed? e) (exn:fail:network? e))
     "genuine-transport"]
    [(exn:fail? e)
     (define m (exn-message e))
     (cond
       [(regexp-match?
         #px"(?i:invalid stream evidence|ambiguous stream|unexpected tool batch|tool-batch-|malformed request id|ambiguous request id|unexpected outbound|unbounded request|contract violation|jsexpr|parse)"
         m)
        "local-validation"]
       [(regexp-match? #px"(?i:timeout|time budget|stalled)" m) "local-timeout"]
       [(regexp-match? #px"(?i:settlement|usage|account|reconcil|ceiling|unaccounted)" m)
        "local-accounting"]
       [else "unclassified"])]
    [else "unclassified"]))

(define (transport-diagnostic-origin e)
  (cond
    [(exn:fail:q-local-protocol? e) (symbol->string (exn:fail:q-local-protocol-origin e))]
    [(provider-error? e) "provider-error"]
    [(exn:fail:network? e) "racket-network"]
    [else "campaign-local"]))

(define (transport-failure-stage e)
  ;; Tokens deliberately avoid failure-outcome's reserved substrings
  ;; (ceiling/deadline/overflow/unbounded) so an infrastructure failure is
  ;; never reclassified as budget exhaustion by its stage annotation.
  (define (http-stage status)
    (cond
      [(memv status '(401 403)) "http-auth"]
      [(= status 429) "http-rate-limit"]
      [(= status 413) "http-context-too-large"]
      [(= status 400) "http-bad-request"]
      [(and (exact-integer? status) (<= 500 status 599)) "http-server"]
      [else "http-other"]))
  (define (category-stage category)
    (case category
      [(auth) "provider-auth"]
      [(rate-limit) "provider-rate-limit"]
      [(server server-error) "provider-server"]
      [(timeout) "provider-timeout"]
      [(network) "provider-network"]
      [(bad-request) "provider-bad-request"]
      [(context-overflow) "provider-context-too-large"]
      [else "provider-other"]))
  (define (status-rejection? m)
    (and m (string-contains? m "unexpected status")))
  (cond
    [(exn:fail:q-timeout? e)
     (case (q-timeout-clock e)
       [("per-run-model") "model-time-exhausted"]
       [("cumulative-model") "cumulative-model-time-exhausted"]
       [("campaign-elapsed") "campaign-elapsed-exhausted"]
       [else "execution-deadline-exhausted"])]
    [(exn:fail:q-local-protocol? e)
     (case (exn:fail:q-local-protocol-diagnostic-class e)
       [(parse) "local-parse"]
       [(normalization) "local-normalization"]
       [(validation request-id) "local-validation"]
       [(status) "local-status"]
       [(timeout) "local-timeout"]
       [(accounting) "local-accounting"]
       [(budget-exhaustion) "budget-exhaustion"]
       [else "local-internal"])]
    [(exn:fail:network:timeout:stream? e) "network-timeout"]
    [(exn:fail:network:peer-closed? e) "network-peer-closed"]
    [(exn:fail:network? e) "network-io"]
    [(provider-error? e)
     (define status (provider-error-status-code e))
     (define m (and (exn:fail? e) (exn-message e)))
     (cond
       [status (http-stage status)]
       [(status-rejection? m) "http-status-rejected"]
       [else (category-stage (provider-error-category e))])]
    [else
     (define m (exn-message e))
     (cond
       [(status-rejection? m) "http-status-rejected"]
       [(string-contains? m "incomplete stream") "stream-incomplete"]
       [(string-contains? m "ambiguous stream") "stream-ambiguous"]
       [(string-contains? m "unaccounted reasoning") "stream-unaccounted-reasoning"]
       [(string-contains? m "unexpected tool batch") "stream-unexpected-tool-batch"]
       [(string-contains? m "tool-batch-malformed") "stream-tool-batch-malformed"]
       [(string-contains? m "tool-batch-conflict") "stream-tool-batch-conflict"]
       [(string-contains? m "tool-batch-incomplete") "stream-tool-batch-incomplete"]
       [(string-contains? m "tool-batch-unbounded") "stream-tool-batch-unbounded"]
       [(string-contains? m "unsupported usage metadata") "usage-metadata"]
       [(string-contains? m "uncertain usage details") "usage-details"]
       [(string-contains? m "missing usage") "usage-missing"]
       [(string-contains? m "inconsistent usage") "usage-contradictory"]
       [(string-contains? m "uncertain usage") "usage-uncertain"]
       [(string-contains? m "stale ticket") "settlement-stale"]
       [(string-contains? m "settlement target ambiguous") "settlement-ambiguous"]
       [(string-contains? m "settlement target missing") "settlement-missing"]
       [(string-contains? m "settlement target already settled") "settlement-settled"]
       [(string-contains? m "time budget") "time-expired"]
       [else "unclassified"])]))
(define (now)
  (inexact->exact (floor ((current-campaign-wall-ms)))))
(define (locked root f)
  (parameterize ([current-supplemental-authority-root root])
    (define path (build-path (root!) "campaign.json"))
    (call-with-supplemental-authority-lock (lambda () (f path)))))
(define (initialize-campaign! root)
  (locked root
          (lambda (path)
            (when (present? path)
              (error 'campaign "already provisioned"))
            (atomic-write! path
                           (seal (hasheq 'plan
                                         plan
                                         'phase
                                         "ready"
                                         'attempts
                                         '()
                                         'start
                                         #f
                                         'quota-only?
                                         (not (current-monetary-accounting?))))))))
(define (load! path)
  (define state (read-sealed path))
  (unless (equal? (hash-ref state 'plan) plan)
    (error 'campaign "wrong plan"))
  state)
(define (campaign-state root)
  (locked root load!))
(define (campaign-admission-rejections state)
  (hash-ref state 'admission-rejections '()))
(define (transition! root change)
  (locked root
          (lambda (path)
            (define state (seal (change (load! path))))
            (atomic-write! path state)
            state)))
(define (campaign-totals state [arm #f])
  (define rows
    (filter (lambda (r) (or (not arm) (equal? arm (hash-ref r 'arm)))) (hash-ref state 'attempts)))
  (define (sum selector)
    (for/sum ([r (in-list rows)]) (selector (or (hash-ref r 'actual) (hash-ref r 'reserved)))))
  (define in (sum car))
  (define out (sum cadr))
  (define (observed pick)
    (for/sum ([r rows] #:when (hash-ref r 'actual)) (pick (hash-ref r 'actual))))
  (define measured-in (observed car))
  (define measured-out (observed cadr))
  (define (settled-failure? r)
    (and (not (hash-ref r 'actual #f)) (hash-ref r 'identity-disposition #f)))
  ;; input/output-tokens are encumbered authority, NOT a measured observation.
  ;; Keep the legacy aliases while exposing the four distinct accounting
  ;; quantities required for conservative reconciliation.
  (hasheq 'observed-input
          measured-in
          'observed-output
          measured-out
          'measured-input
          measured-in
          'measured-output
          measured-out
          'encumbered-input
          in
          'encumbered-output
          out
          'unresolved-input
          (- in measured-in)
          'unresolved-output
          (- out measured-out)
          'input-tokens
          in
          'output-tokens
          out
          'provider-quota
          (length rows)
          'physical-requests
          (length rows)
          'completed-streams
          (count (lambda (r) (hash-ref r 'actual #f)) rows)
          'settled-failures
          (count settled-failure? rows)
          'unsettled
          (count (lambda (r)
                   (and (not (hash-ref r 'actual #f)) (not (hash-ref r 'identity-disposition #f))))
                 rows)
          'retries
          (count (lambda (r) (equal? "retry" (hash-ref r 'purpose))) rows)
          'unresolved
          (count (lambda (r) (not (hash-ref r 'actual))) rows)
          'spend-usd
          (and (current-monetary-accounting?)
               (not (hash-ref state 'quota-only? #f))
               (parameterize ([current-coding-price-table prices])
                 (compute-cost-usd model in out)))))
(define (check! state arm)
  (define limits (current-campaign-limits))
  (for ([scope (in-list (list arm #f))]
        [n '(1 2)])
    (define totals (campaign-totals state scope))
    (for ([key '(input-tokens output-tokens provider-quota retries)]
          [limit (list (limit-value limits 'input-tokens 110000)
                       (limit-value limits 'output-tokens 4000)
                       (limit-value limits 'provider-quota 12)
                       (limit-value limits 'retries 1))])
      (enforce-ceiling! key (hash-ref totals key) (* n limit)))
    (when (and (current-monetary-accounting?) (not (hash-ref state 'quota-only? #f)))
      (enforce-ceiling! 'spend-usd
                        (hash-ref totals 'spend-usd 0)
                        (* n (limit-value limits 'spend-usd 1.26))))
    (when (eq? scope arm)
      (when (limit-value limits 'per-run-tokens)
        (enforce-ceiling! 'per-run-tokens
                          (+ (hash-ref totals 'input-tokens) (hash-ref totals 'output-tokens))
                          (limit-value limits 'per-run-tokens)))
      (when (limit-value limits 'per-run-requests)
        (enforce-ceiling! 'per-run-requests
                          (hash-ref totals 'provider-quota)
                          (limit-value limits 'per-run-requests)))))
  (define totals (campaign-totals state))
  (when (limit-value limits 'total-tokens)
    (enforce-ceiling! 'total-tokens
                      (+ (limit-value limits 'prior-tokens 0)
                         (hash-ref totals 'input-tokens)
                         (hash-ref totals 'output-tokens))
                      (limit-value limits 'total-tokens)))
  (when (limit-value limits 'total-requests)
    (enforce-ceiling! 'total-requests
                      (+ (limit-value limits 'prior-requests 0) (hash-ref totals 'provider-quota))
                      (limit-value limits 'total-requests)))
  (when (limit-value limits 'cumulative-model-time-ms)
    (enforce-ceiling! 'cumulative-model-time-ms
                      (+ (limit-value limits 'prior-model-time-ms 0)
                         (attempt-wall-ms (hash-ref state 'attempts '())))
                      (limit-value limits 'cumulative-model-time-ms)))
  (when (and (limit-value limits 'total-elapsed-ms) (limit-value limits 'elapsed-start-ms))
    (enforce-ceiling! 'total-elapsed-ms
                      (- ((current-campaign-monotonic-ms)) (limit-value limits 'elapsed-start-ms))
                      (limit-value limits 'total-elapsed-ms))))
(define (usage-pair usage)
  (define (field keys)
    (define vs
      (remove-duplicates (for/list ([k (in-list keys)]
                                    #:when (hash-has-key? usage k))
                           (hash-ref usage k))))
    (unless (and (= 1 (length vs)) (exact-nonnegative-integer? (car vs)))
      (error 'campaign "uncertain usage"))
    (car vs))
  (unless (and (hash? usage)
               (for/and ([k (in-hash-keys usage)])
                 (memq k
                       '(prompt_tokens input_tokens
                                       inputTokens
                                       completion_tokens
                                       output_tokens
                                       outputTokens
                                       total_tokens
                                       prompt_tokens_details
                                       completion_tokens_details
                                       estimated?)))
               (not (hash-ref usage 'estimated? #f)))
    (error 'campaign "missing usage"))
  (define pair
    (list (field '(prompt_tokens input_tokens inputTokens))
          (field '(completion_tokens output_tokens outputTokens))))
  (when (and (hash-has-key? usage 'total_tokens)
             (not (equal? (hash-ref usage 'total_tokens) (apply + pair))))
    (error 'campaign "inconsistent usage"))
  ;; Documented Z.ai detail fields are inclusive subsets, never extra
  ;; charges. Absent fields are optional; a present field is always validated.
  ;; Explicit false/null/malformed values are never mistaken for absence.
  (define (detail key allowed-keys name cap)
    (if (not (hash-has-key? usage key))
        #f
        (let ([d (hash-ref usage key)])
          (unless (and (hash? d)
                       (for/and ([k (in-hash-keys d)])
                         (memq k allowed-keys)))
            (error 'campaign "unsupported usage metadata"))
          (unless (hash-has-key? d name)
            (error 'campaign "uncertain usage details"))
          (define n (hash-ref d name))
          (unless (and (exact-nonnegative-integer? n) (<= n cap))
            (error 'campaign "uncertain usage details"))
          n)))
  (define cached (detail 'prompt_tokens_details '(cached_tokens) 'cached_tokens (car pair)))
  (define reasoning
    (detail 'completion_tokens_details '(reasoning_tokens) 'reasoning_tokens (cadr pair)))
  (when (or cached reasoning)
    (unless (hash-has-key? usage 'total_tokens)
      (error 'campaign "uncertain usage"))
    (unless (= (hash-ref usage 'total_tokens) (apply + pair))
      (error 'campaign "inconsistent usage")))
  pair)

;; Strict, bounded stream consumer. One physical adapter invocation, including
;; lazy reads, stays under the same reservation and deadline. Correlate sparse
;; wire assertions in memory; no native ids enter the journal.
;;
;; Fragmentation is legitimate: a provider may emit one output token per frame.
;; The frame bound is therefore derived from the authorized per-send output cap
;; (one payload frame per token) plus four fixed control frames: initial
;; identity, finish reason, terminal usage, and end-of-stream sentinel. Payload
;; characters are bounded by the existing 10 MiB response-body limit in
;; llm/stream.rkt, so a chatty peer cannot grow memory without bound.
(define stream-fixed-frames 4)
(define max-stream-payload-chars (* 10 1024 1024))
(define max-tool-call-index 256)
(define max-tool-call-arguments-chars (* 1024 1024))

(define (stream-chunk-payload-chars c)
  (+ (string-length (or (stream-chunk-delta-text c) ""))
     (string-length (or (stream-chunk-delta-thinking c) ""))))

;; Validate and assemble indexed tool-call deltas across frames. Multiple
;; calls per frame, fragmented arguments and interleaved indices are
;; legitimate; conflicting identity, malformed deltas, incomplete calls and
;; unbounded batches are rejected before any tool execution occurs.
(define (consume-tool-deltas! deltas groups finished?)
  (define seen-indices (make-hasheqv))
  (for ([delta (in-list deltas)])
    (when finished?
      (error 'campaign "ambiguous stream: post-finish-delta"))
    (define idx (hash-ref delta 'index #f))
    (define fn (hash-ref delta 'function #f))
    (define id (hash-ref delta 'id #f))
    (unless (and (exact-nonnegative-integer? idx)
                 (< idx max-tool-call-index)
                 (equal? (hash-ref delta 'type "function") "function")
                 (string? id)
                 (hash? fn)
                 (or (hash-has-key? fn 'name) (hash-has-key? fn 'arguments))
                 (string? (hash-ref fn 'name ""))
                 (string? (hash-ref fn 'arguments "")))
      (error 'campaign "ambiguous stream: tool-batch-malformed"))
    (when (hash-ref seen-indices idx #f)
      (error 'campaign "ambiguous stream: tool-batch-conflict"))
    (hash-set! seen-indices idx #t)
    (when (non-empty-string? id)
      (for ([(other-idx g) (in-hash groups)]
            #:unless (equal? other-idx idx))
        (when (string=? id (hash-ref g 'id ""))
          (error 'campaign "ambiguous stream: tool-batch-conflict"))))
    (when (> (hash-count groups) max-tool-call-index)
      (error 'campaign "ambiguous stream: tool-batch-unbounded"))
    (define name (hash-ref fn 'name ""))
    (define args (hash-ref fn 'arguments ""))
    (define (unbounded? acc)
      (> (+ (string-length acc) (string-length args)) max-tool-call-arguments-chars))
    (cond
      [(hash-has-key? groups idx)
       (define g (hash-ref groups idx))
       (when (and (non-empty-string? id)
                  (non-empty-string? (hash-ref g 'id))
                  (not (string=? id (hash-ref g 'id))))
         (error 'campaign "ambiguous stream: tool-batch-conflict"))
       (when (and (non-empty-string? name)
                  (non-empty-string? (hash-ref g 'name))
                  (not (string=? name (hash-ref g 'name))))
         (error 'campaign "ambiguous stream: tool-batch-conflict"))
       (when (unbounded? (hash-ref g 'arguments))
         (error 'campaign "ambiguous stream: tool-batch-unbounded"))
       (hash-set! g
                  'id
                  (if (non-empty-string? id)
                      id
                      (hash-ref g 'id)))
       (hash-set! g
                  'name
                  (if (non-empty-string? name)
                      name
                      (hash-ref g 'name)))
       (hash-set! g 'arguments (string-append (hash-ref g 'arguments) args))]
      [else
       (unless (non-empty-string? id)
         (error 'campaign "ambiguous stream: tool-batch-incomplete"))
       (when (unbounded? "")
         (error 'campaign "ambiguous stream: tool-batch-unbounded"))
       (hash-set! groups
                  idx
                  (make-hasheq (list (cons 'id id) (cons 'name name) (cons 'arguments args))))])))

(define (validate-tool-batch! groups)
  (unless (zero? (hash-count groups))
    (for ([(idx g) (in-hash groups)])
      (unless (and (non-empty-string? (hash-ref g 'id)) (non-empty-string? (hash-ref g 'name)))
        (error 'campaign "ambiguous stream: tool-batch-incomplete"))
      (define parsed
        (with-handlers ([exn:fail? (lambda (_) #f)])
          (string->jsexpr (hash-ref g 'arguments))))
      (unless (hash? parsed)
        (error 'campaign "ambiguous stream: tool-batch-malformed")))))

(define (consume-stream next endpoint cap reject! [outbound-id #f])
  (define ids (make-hasheq))
  (when outbound-id
    (hash-set! ids 'q-request-id outbound-id))
  (define matched? #f)
  (define tool-groups (make-hasheqv))
  ;; Fixed, redacted diagnostic tokens. Every one keeps the shared
  ;; "ambiguous stream" prefix so transport classification stays stable, but
  ;; each predicate is independently identifiable in a failure record.
  (define (ambiguous! token)
    (error 'campaign (format "ambiguous stream: ~a" token)))
  (let loop ([chunks '()]
             [finished? #f]
             [usage #f]
             [frames 0]
             [payload-chars 0])
    (define c (next))
    (cond
      [(not c)
       (unless (and matched? (or (not outbound-id) (hash-ref ids 'native-response-id #f)))
         (reject! "unavailable"))
       (unless (and finished? usage)
         (error 'campaign "incomplete stream"))
       (validate-tool-batch! tool-groups)
       (when (for/or ([chunk chunks])
               (positive? (string-length (or (stream-chunk-delta-thinking chunk) ""))))
         (define details (hash-ref usage 'completion_tokens_details #f))
         (unless (and (hash? details)
                      (exact-positive-integer? (hash-ref details 'reasoning_tokens #f)))
           (error 'campaign "unaccounted reasoning")))
       (values (reverse chunks) usage)]
      [else
       (define p (stream-chunk-provenance c))
       (unless (and p
                    (hash-ref p 'strict? #f)
                    (hash-ref p 'q-request-id #f)
                    (equal? (hash-ref p 'endpoint #f) endpoint)
                    (equal? (hash-ref p 'adapter #f) "openai-compatible")
                    (equal? (hash-ref p 'requested-model #f) model)
                    (equal? (hash-ref p 'max-tokens #f) cap))
         (reject! "unavailable"))
       (for ([key '(q-request-id native-request-id native-response-id)])
         (define id (hash-ref p key #f))
         (when id
           (unless (equal? (hash-ref! ids key id) id)
             (reject! "conflict"))))
       (when (hash-ref p 'native-model #f)
         (unless (and (equal? (hash-ref p 'native-model) model)
                      (equal? (hash-ref p 'identity-disposition) "match"))
           (reject! "mismatch"))
         (set! matched? #t))
       (define deltas (stream-chunk-tool-call-deltas c))
       (consume-tool-deltas! deltas tool-groups finished?)
       (define final? (stream-chunk-done? c))
       (define u (stream-chunk-usage c))
       (define next-frames (add1 frames))
       (define next-chars (+ payload-chars (stream-chunk-payload-chars c)))
       (cond
         [(> next-frames (+ stream-fixed-frames cap)) (ambiguous! "frame-count")]
         [(> next-chars max-stream-payload-chars) (ambiguous! "payload-size")]
         [usage (ambiguous! "duplicate-usage")]
         [(and final? (not (member (stream-chunk-finish-reason c) '("stop" "tool_calls"))))
          (ambiguous! "finish-reason")]
         [(and u (not (or final? finished?))) (ambiguous! "early-usage")]
         [(and finished?
               (or (not u)
                   final?
                   (stream-chunk-delta-text c)
                   (stream-chunk-delta-thinking c)
                   (pair? deltas)))
          (ambiguous! "post-finish-delta")]
         [else (void)])
       (loop (cons c chunks) (or finished? final?) u next-frames next-chars)])))

;; Commit the arm prefix in the very same sealed transition as settlement.
;; These are observed quantities, not budget authority or a terminal verdict.
;; Keep earlier snapshots immutable even after the sibling starts.
(define (settled-state s rows arm)
  (define next (hash-set s 'attempts rows))
  (cond
    [(not (hash-ref s 'quota-only? #f)) next]
    [else
     (define totals (campaign-totals next arm))
     (define own (filter (lambda (r) (equal? arm (hash-ref r 'arm))) rows))
     (hash-set next
               'attempts
               (for/list ([r (in-list rows)])
                 (if (and (equal? arm (hash-ref r 'arm))
                          (hash-ref r 'end-ms #f)
                          (not (hash-has-key? r 'settlement-checkpoint)))
                     (hash-set r
                               'settlement-checkpoint
                               (hasheq 'status
                                       (if (hash-ref r 'actual #f) "measured" "failed")
                                       'arm-requests
                                       (length own)
                                       'observed-input
                                       (hash-ref totals 'observed-input)
                                       'observed-output
                                       (hash-ref totals 'observed-output)
                                       'model-ms
                                       (attempt-model-time own)))
                     r)))]))

;; Claim once, before setup. A killed or interrupted owner strands its arm;
;; a pending physical request holds the entire bound. Never hold a lock over I/O.
(define terminal-codes
  '(accounting identity
               infrastructure
               infra-failure
               budget-exhaustion
               adapter-reconciliation
               assembly-coverage
               ceiling-provider-quota-exceeded
               ceiling-input-tokens-exceeded
               ceiling-output-tokens-exceeded
               ceiling-wall-ms-exceeded
               ceiling-retries-exceeded
               ceiling-spend-usd-exceeded
               identity-model-mismatch
               identity-provider-mismatch
               identity-reasoning-config-mismatch
               identity-override-detected
               authorization-required))

;; Normalize only the explicitly typed field. Freeze at its actual depth inside
;; the journal; arbitrary symbols, mutable hashes and lossy JSON projections
;; are not an encoding policy. The size field counts its own decimal digits.
(define (terminal-record raw)
  (define (invalid)
    (raise (exn:fail:controlled-run "invalid terminal record"
                                    (current-continuation-marks)
                                    'terminal-invalid
                                    (hasheq))))
  (define record
    (with-handlers ([exn:fail? (lambda (_) (invalid))])
      (define code (hash-ref raw 'infra-failure-code #f))
      (define normalized
        (cond
          [(not code) raw]
          [else
           (define known
             (for/first ([k terminal-codes]
                         #:when (or (eq? k code) (equal? code (symbol->string k))))
               k))
           (unless (and known (eq? #t (hash-ref raw 'infra-failure? #f)))
             (invalid))
           (hash-set raw 'infra-failure-code (symbol->string known))]))
      (freeze normalized 1)))
  (let measure ([candidate record])
    (define size
      (with-handlers ([exn:fail? (lambda (_) (invalid))])
        (bytes-length (string->bytes/utf-8 (canonical-evidence-json candidate)))))
    (cond
      [(and (hash-has-key? candidate 'evidence-bytes)
            (not (equal? size (hash-ref candidate 'evidence-bytes))))
       (measure (hash-set candidate 'evidence-bytes size))]
      [(> size 131072)
       (raise (exn:fail:controlled-run "terminal evidence exceeds limit"
                                       (current-continuation-marks)
                                       'evidence-size
                                       (hasheq 'bytes size 'limit 131072)))]
      [else candidate])))

(define (call-with-campaign-arm root arm proc #:expected-phase [expected #f])
  (unless (memq arm '(B T))
    (error 'campaign "unknown arm"))
  (define name (symbol->string arm))
  (define wanted (or expected (if (eq? arm 'B) "ready" "B-done")))
  (define start ((current-campaign-monotonic-ms)))
  (define claimed
    (transition! root
                 (lambda (s)
                   (unless (equal? (hash-ref s 'phase) wanted)
                     (error 'campaign "out of sequence"))
                   (define t (now))
                   (when (and (hash-ref s 'start) (< t (hash-ref s 'end)))
                     (error 'campaign "clock rollback"))
                   (hash-set* s 'phase name 'start (or (hash-ref s 'start) t) 'arm-start t))))
  ;; Manifest-derived deadlines are authoritative; the legacy defaults apply
  ;; only to callers that do not supply explicit budgets.
  ;; v1: arm-time-ms is per_run_model_time_ms and conflates the clocks.
  ;; v2: arm-time-ms is the separate 300000 ms execution deadline, while
  ;; per-run-model-time-ms bounds actual cumulative provider-attempt time.
  ;; Execution deadlines and provider-attempt model budgets are kept in
  ;; separate candidate lists so the outer arm NEVER inherits model time.
  (define (deadline-candidates #:in-flight-ms [in-flight 0])
    (define limits (current-campaign-limits))
    (define t (now))
    (define mono ((current-campaign-monotonic-ms)))
    (define state (campaign-state root))
    (define attempts (hash-ref state 'attempts '()))
    (define arm-attempts (filter (lambda (r) (equal? name (hash-ref r 'arm #f))) attempts))
    (define elapsed (- t (hash-ref claimed 'arm-start)))
    (define arm-ms (limit-value limits 'arm-time-ms 600000))
    (define campaign-ms (limit-value limits 'campaign-time-ms 1200000))
    (define elapsed-ceiling (limit-value limits 'total-elapsed-ms))
    (define elapsed-used
      (and (limit-value limits 'elapsed-start-ms) (- mono (limit-value limits 'elapsed-start-ms))))
    (define campaign-used (- t (hash-ref claimed 'start)))
    (define exec-measured (max 0 elapsed (- mono start)))
    (define campaign-measured (max 0 (or elapsed-used 0) campaign-used))
    (define campaign-ceiling
      (if (and elapsed-ceiling elapsed-used)
          (min campaign-ms elapsed-ceiling)
          campaign-ms))
    (define execution-candidates
      (list (timeout-candidate "per-arm-execution" exec-measured arm-ms)
            (timeout-candidate "campaign-elapsed" campaign-measured campaign-ceiling)))
    ;; Model budgets: actual cumulative provider-attempt duration (including
    ;; failed attempts), never wall time spent outside provider calls.
    (define per-run-limit (limit-value limits 'per-run-model-time-ms #f))
    (define per-run-used (+ (attempt-model-time arm-attempts) in-flight))
    (define model-ceiling (limit-value limits 'cumulative-model-time-ms))
    (define model-used
      (+ (limit-value limits 'prior-model-time-ms 0) (attempt-model-time attempts) in-flight))
    (define model-candidates
      (append (if per-run-limit
                  (list (timeout-candidate "per-run-model" per-run-used per-run-limit))
                  '())
              (if model-ceiling
                  (list (timeout-candidate "cumulative-model" model-used model-ceiling))
                  '())))
    (values execution-candidates model-candidates))
  (define (check-candidates! cs)
    (cond
      [(not (pair? cs)) (values #f +inf.0)]
      [else
       (define g (governing-timeout cs))
       (define remaining-ms (timeout-candidate-remaining-ms g))
       (when (<= remaining-ms 0)
         (raise-clock-exhaustion! (timeout-candidate-clock g)
                                  (current-campaign-execution-phase)
                                  (timeout-candidate-measured-ms g)
                                  (timeout-candidate-ceiling-ms g)))
       (values g remaining-ms)]))
  (define (execution-remaining)
    (define-values (execution _model) (deadline-candidates))
    (define-values (_g ms) (check-candidates! execution))
    (/ ms 1000))
  (define (model-remaining)
    (define-values (_execution model) (deadline-candidates))
    (define-values (_g ms) (check-candidates! model))
    (/ ms 1000))
  (define (remaining)
    (define seconds (min (execution-remaining) (model-remaining)))
    (define hook (current-campaign-timeout-hook))
    (when (procedure? hook)
      (hook seconds))
    seconds)
  (define (idle! state)
    (unless (and (equal? (hash-ref state 'phase) name)
                 (zero? (hash-ref (campaign-totals state) 'unresolved)))
      (error 'campaign "inactive or pending"))
    (remaining))
  ;; A time limit interrupts its worker, not necessarily every nested
  ;; transport worker or open socket. Own the resources outside that limit.
  ;; The caller supplies the exact clock-domain candidate for typed diagnostics.
  (define (bounded seconds thunk #:timeout-candidate [candidate-thunk #f])
    (define owner (make-custodian))
    (dynamic-wind
     void
     (lambda ()
       (parameterize ([current-custodian owner])
         (with-handlers ([exn:fail:q-timeout? (lambda (e) (raise e))]
                         [(lambda (e)
                            ;; Only an actually exhausted budget candidate
                            ;; produces a typed timeout diagnostic. Other
                            ;; errors (including provider/network timeouts)
                            ;; propagate unchanged for honest classification.
                            (and (exn:fail? e)
                                 (if (current-typed-timeout?)
                                     (and (procedure? candidate-thunk)
                                          (let ([c (candidate-thunk)])
                                            (and c (<= (timeout-candidate-remaining-ms c) 0))))
                                     (regexp-match? #px"(?i:out of time|time limit)"
                                                    (exn-message e)))))
                          (lambda (e)
                            (if (current-typed-timeout?)
                                (let ([c (candidate-thunk)])
                                  (raise-campaign-timeout! (timeout-candidate-clock c)
                                                           (current-campaign-execution-phase)
                                                           (timeout-candidate-measured-ms c)
                                                           (timeout-candidate-ceiling-ms c)))
                                (raise e)))])
           (call-with-limits seconds #f thunk))))
     (lambda () (custodian-shutdown-all owner))))
  (define (note-settlement-failure! e)
    (define slot (current-settlement-failure))
    (when slot
      (box-cas! slot #f e)))
  (define (dispatch purpose bound cap source #:stream-endpoint [target #f])
    (at-campaign-site 'pre-dispatch (lambda () (dispatch* purpose bound cap source target))))
  (define (dispatch* purpose bound cap source target)
    (define wire? (model-request? source))
    (define endpoint (and target (string->immutable-string target)))
    ;; A live peer is reachable only with a validated manifest-derived
    ;; authorization whose endpoint and model match this dispatch exactly.
    (define live (and wire? (current-live-authorization)))
    (define loopback?
      (and endpoint
           (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]{1,5}/api/coding/paas/v4$" endpoint)))
    (define live?
      (and live
           endpoint
           (equal? endpoint (hash-ref live 'endpoint))
           (equal? model (hash-ref live 'model))))
    ;; Loopback simulation is a test-only seam: it uses the validated live
    ;; authorization shape but never a real credential or remote endpoint.
    (define simulation? (and live? (eq? (hash-ref live 'simulation? #f) #t)))
    ;; Only a deterministic loopback peer or a validated live peer may take
    ;; the owned adapter path.
    ;; Hold ALL remaining input, never a component estimate. This is not a
    ;; tokenizer guarantee: a remote account needs a proven bound before use.
    ;; Manifest-derived ceilings clamp the reservation before every send.
    (define limits (current-campaign-limits))
    (define preview (and wire? (campaign-state root)))
    (define totals (and preview (campaign-totals preview name)))
    ;; prior-tokens covers earlier pairs. Include the sibling's encumbered
    ;; authority only in the cumulative preview, never in per-arm usage or
    ;; check!, which already counts the whole pair at reservation time.
    (define preview-limits
      (if preview
          (let ([other (campaign-totals preview (if (eq? arm 'B) "T" "B"))])
            (hash-set limits
                      'prior-tokens
                      (+ (limit-value limits 'prior-tokens 0)
                         (hash-ref other 'encumbered-input)
                         (hash-ref other 'encumbered-output))))
          limits))
    (define-values (in out)
      (admission-bound preview-limits
                       (if totals
                           (hash-ref totals 'encumbered-input)
                           0)
                       (if totals
                           (hash-ref totals 'encumbered-output)
                           0)
                       wire?
                       bound
                       cap))
    (when (and wire? (not (and (positive? in) (positive? out))))
      (error 'campaign "ceiling reached before send"))
    (unless (and (exact-nonnegative-integer? in)
                 (exact-nonnegative-integer? out)
                 (<= out (limit-value limits 'per-send-output-tokens 1024))
                 (if wire?
                     (and (eq? bound 'remaining)
                          (memq purpose '(task retry))
                          (positive? in)
                          (positive? out)
                          (or (and loopback? (not live))
                              (and live? (not loopback?))
                              (and simulation? loopback?))
                          (for/and ([(k v) (in-hash (model-request-settings source))])
                            (case k
                              [(model) (equal? v model)]
                              [(max-tokens) (equal? v out)]
                              [(thinking) (and live? (equal? v (hash-ref live 'thinking-field)))]
                              [(reasoning-effort)
                               (and live? (equal? v (hash-ref live 'reasoning-effort-field)))]
                              [else #f])))
                     (and (memq purpose '(task smoke retry verification child recovery))
                          (or (not endpoint)
                              (and (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]+/v1$" endpoint)
                                   (positive? in)
                                   (positive? out))))))
      (error 'campaign "unbounded request"))
    (define ticket #f)
    (define attempt #f)
    (define settled? (box #f))
    (define (offset-ms)
      (inexact->exact (floor (- ((current-campaign-monotonic-ms)) start))))
    (define outbound-id #f)
    ;; Redacted observation of the exact outbound body validated by permit!.
    ;; This is not a claim about the remote provider's internal effective
    ;; settings; it is the serialized request identity we can actually prove.
    (define serialized-settings #f)
    (define (reserve! [size #f])
      (when ticket
        (error 'campaign "duplicate send"))
      (set!
       ticket
       (transition!
        root
        (lambda (s)
          (idle! s)
          (define row
            (hasheq 'arm name 'purpose (symbol->string purpose) 'reserved (list in out) 'actual #f))
          ;; A concurrent settlement invalidates the preview, even if a
          ;; previous request used zero tokens. No duplicate ordinals.
          (when (and size (not (equal? totals (campaign-totals s name))))
            (error 'campaign "stale preview"))
          ;; The logical ordinal is computed from the committed state, never
          ;; from a stale preview. It is the immutable settlement identity.
          (define logical (add1 (hash-ref (campaign-totals s name) 'provider-quota)))
          (define base-row (hash-set* row 'logical logical 'start-ms (offset-ms)))
          (set!
           attempt
           (if size
               (hash-set*
                base-row
                'wire-bytes
                size
                'worker
                0
                'serialized
                serialized-settings
                'outbound
                (cond
                  [(not live?) "openai-compatible:loopback-coding-v4:glm-5.3-flash:stream:default"]
                  [simulation? "openai-compatible:loopback-simulation:glm-5.3-flash:stream:low"]
                  [else "openai-compatible:zai-coding-plan:glm-5.3-flash:stream:low"]))
               base-row))
          (define next (hash-update s 'attempts (lambda (rows) (append rows (list attempt)))))
          (check! next name)
          next)))
      (remaining)
      (void))
    ;; The strict adapter calls permit! only after constructing the immutable
    ;; body. Include adapter setup, not admission or response latency.
    (define end-assembly void)
    (define (permit! url bs id)
      (end-assembly)
      (set! end-assembly void)
      (dynamic-wind void (lambda () (admit! url bs id)) (start-local-phase 'admission)))
    (define (admit! url bs id)
      (define body (bytes->jsexpr bs))
      (define size (bytes-length bs))
      ;; A size rejection is local admission exhaustion, not a provider
      ;; failure. Record it before raising so callers can reconcile it.
      ;; Durable redacted rejection row: preserves the exact exhausted bound,
      ;; serialized body size, arm, purpose and monotonic offset without any
      ;; raw request body, arguments, messages or credentials. Distinct from
      ;; attempt rows so physical-request counts are never inflated.
      (when (> size in)
        ;; Check whether the cumulative ceiling alone
        ;; would reject this body, including ties with a per-arm ceiling.
        (define total (limit-value preview-limits 'total-tokens))
        (define cumulative?
          (and total
               totals
               (> (+ size
                     out
                     (limit-value preview-limits 'prior-tokens 0)
                     (hash-ref totals 'encumbered-input)
                     (hash-ref totals 'encumbered-output))
                  total)))
        (transition! root
                     (lambda (s)
                       (hash-update s
                                    'admission-rejections
                                    (lambda (rs)
                                      (append rs
                                              (list (hasheq 'arm
                                                            name
                                                            'purpose
                                                            (symbol->string purpose)
                                                            'reason
                                                            "admission-bound"
                                                            'governing-bound
                                                            (if cumulative? "cumulative" "per-run")
                                                            'wire-bytes
                                                            size
                                                            'bound
                                                            in
                                                            'offset-ms
                                                            (offset-ms)))))
                                    '())))
        (when (box? (current-campaign-admission-log))
          (define log (current-campaign-admission-log))
          (set-box! log
                    (append (unbox log)
                            (list (hasheq 'reason "admission-bound" 'wire-bytes size 'bound in))))))
      (unless (and (equal? url (string-append endpoint "/chat/completions"))
                   (<= size in)
                   (for/and ([k (in-hash-keys body)])
                     (if live?
                         (memq k
                               '(model messages
                                       tools
                                       max_tokens
                                       stream
                                       stream_options
                                       thinking
                                       reasoning_effort))
                         (memq k '(model messages tools max_tokens stream stream_options))))
                   (equal? (hash-ref body 'model) model)
                   (equal? (hash-ref body 'max_tokens) out)
                   (eq? (hash-ref body 'stream) #t)
                   (equal? (hash-ref body 'stream_options) (hasheq 'include_usage #t))
                   (if live?
                       (and (equal? (hash-ref body 'thinking #f) (hash-ref live 'thinking-field))
                            (equal? (hash-ref body 'reasoning_effort #f)
                                    (hash-ref live 'reasoning-effort-field)))
                       #t))
        (if (> size in)
            (raise (exn:fail:q-local-protocol
                    (format "campaign admission bound: ~a serialized bytes exceed ~a remaining tokens"
                            size
                            in)
                    (current-continuation-marks)
                    'budget-exhaustion
                    'campaign-admission))
            (error 'campaign "unexpected outbound request")))
      ;; The sibling may assemble a smaller body that fits the residual.
      ;; A cumulative rejection is terminal even then. Preserve independent
      ;; size evidence above, but never issue another permit or reservation.
      (when (for/or ([r (in-list (campaign-admission-rejections preview))])
              (equal? (hash-ref r 'governing-bound #f) "cumulative"))
        (raise (exn:fail:q-local-protocol "cumulative admission exhausted"
                                          (current-continuation-marks)
                                          'budget-exhaustion
                                          'campaign-local)))
      (set! outbound-id id)
      (define permit-hook (current-campaign-permit-hook))
      (when (procedure? permit-hook)
        (permit-hook id))
      (set! serialized-settings
            (if live?
                (hasheq 'model
                        (hash-ref body 'model)
                        'thinking
                        (hash-ref body 'thinking)
                        'reasoning-effort
                        (hash-ref body 'reasoning_effort)
                        'max-tokens
                        (hash-ref body 'max_tokens))
                (hasheq 'model (hash-ref body 'model) 'max-tokens (hash-ref body 'max_tokens))))
      (reserve! (bytes-length bs)))
    (define (thunk)
      (if wire?
          (dynamic-wind (lambda () (set! end-assembly (start-local-phase 'request-assembly)))
                        invoke-source
                        (lambda () (end-assembly)))
          (source)))
    (define (invoke-source)
      (provider-stream (make-openai-compatible-provider (hasheq 'api-key
                                                                (if live?
                                                                    (hash-ref live 'api-key)
                                                                    "loopback")
                                                                'base-url
                                                                endpoint
                                                                'model
                                                                model
                                                                'max-tokens
                                                                out)
                                                        #:strict-stream? #t
                                                        #:before-stream-send permit!)
                       source))
    (define (record! phase
                     actual
                     disposition
                     reasoning
                     [stage #f]
                     #:force? [force? #f]
                     #:diagnostic-class [diagnostic-class #f]
                     #:provider-metadata [provider-metadata #f]
                     #:timeout-diagnostic [timeout-diagnostic (hasheq)])
      (transition!
       root
       (lambda (s)
         (unless (or force? (equal? ticket s))
           (error 'campaign "stale ticket"))
         (unless attempt
           (error 'campaign "settlement target missing"))
         (define target-arm (hash-ref attempt 'arm))
         (define target-logical (hash-ref attempt 'logical #f))
         (unless (exact-positive-integer? target-logical)
           (error 'campaign "settlement target missing"))
         (define rows (hash-ref s 'attempts))
         (define candidates
           (for/list ([r (in-list rows)]
                      [i (in-naturals)]
                      #:when (and (equal? (hash-ref r 'arm #f) target-arm)
                                  (equal? (hash-ref r 'logical #f) target-logical)))
             (cons i r)))
         (when (null? candidates)
           (error 'campaign "settlement target missing"))
         (when (> (length candidates) 1)
           (error 'campaign "settlement target ambiguous"))
         (define index (car (car candidates)))
         (define base (cdr (car candidates)))
         ;; Never overwrite usage, identity or end-ms evidence that
         ;; an earlier settlement already established.
         (when (or (hash-ref base 'actual #f)
                   (hash-ref base 'identity-disposition #f)
                   (hash-ref base 'end-ms #f))
           (error 'campaign "settlement target already settled"))
         ;; Every settled attempt records its duration, including failed and
         ;; non-wire attempts, so model-time accounting is always conclusive.
         (define row (hash-set* base 'actual actual 'end-ms (offset-ms)))
         (define identified
           (if disposition
               (hash-set row 'identity-disposition disposition)
               row))
         (define staged
           (if stage
               (hash-set* identified 'failure-stage stage 'diagnostic-class diagnostic-class)
               identified))
         (define with-metadata
           (if provider-metadata
               (for/fold ([h staged])
                         ([k (in-list RATE-LIMIT-DIAGNOSTIC-KEYS)]
                          #:when (hash-has-key? provider-metadata k))
                 (hash-set h k (hash-ref provider-metadata k)))
               staged))
         (define with-timeout
           (for/fold ([h with-metadata]) ([(k v) (in-hash timeout-diagnostic)])
             (hash-set h k v)))
         (define final
           (if reasoning
               (hash-set with-timeout 'reasoning-tokens reasoning)
               with-timeout))
         (settled-state (hash-set s 'phase phase)
                        (append (take rows index) (list final) (drop rows (add1 index)))
                        name)))
      (set-box! settled? #t))
    (define (reject! status)
      (record! "invalid" #f status #f (string-append "identity-" status))
      (error 'campaign "invalid stream identity"))
    ;; Every failure after a reservation is settled. The original failure is
    ;; re-raised; a bounded redacted stage token records why settlement ran.
    (define (settle-failure! e disposition stage)
      (define settled-cleanly? #t)
      (define reported-stage stage)
      (when (and ticket (not (unbox settled?)))
        (define hook (current-campaign-settlement-hook))
        (with-handlers ([exn:fail? (lambda (se)
                                     (set! settled-cleanly? #f)
                                     (set! reported-stage (transport-failure-stage se)))])
          (when (procedure? hook)
            (hook (lambda (change) (transition! root change))))
          (record! "invalid"
                   #f
                   disposition
                   #f
                   stage
                   #:force? #t
                   #:diagnostic-class (transport-diagnostic-class e)
                   #:provider-metadata (provider-rate-limit-metadata e)
                   #:timeout-diagnostic (campaign-timeout-diagnostic e))))
      (unless settled-cleanly?
        (note-settlement-failure! e))
      (raise (if (or settled-cleanly? (not (current-monetary-accounting?)))
                 e
                 (exn:fail (format "~a [settlement-unavailable: ~a]" (exn-message e) reported-stage)
                           (exn-continuation-marks e)))))
    (define (settle-transport-failure! e)
      (settle-failure! e "infrastructure-failure" (transport-failure-stage e)))
    (define (settle-accounting-failure! e)
      (settle-failure! e "accounting-failure" (transport-failure-stage e)))
    (define-values (response usage)
      (with-handlers ([exn:fail? settle-transport-failure!])
        ;; Even a non-wire reservation can fail a ceiling check after the
        ;; row exists. Keep that inside the settlement boundary too.
        (unless wire?
          (reserve!))
        (define limits-now (current-campaign-limits))
        (define exec-sec (/ (limit-value limits-now 'arm-time-ms 600000) 1000.0))
        ;; A provider attempt is model time: its wall bound may be governed by
        ;; any of the model budgets or execution deadlines, and the governing
        ;; clock is selected from the actual candidate deadlines. The in-flight
        ;; attempt duration counts against model time before it is settled.
        ;; Preserve full fractional-second precision: never round remaining time
        ;; upward and never impose a one-second minimum.
        (define attempt-start-mono ((current-campaign-monotonic-ms)))
        (define (attempt-candidates)
          (define in-flight (max 0 (- ((current-campaign-monotonic-ms)) attempt-start-mono)))
          (define-values (execution model) (deadline-candidates #:in-flight-ms in-flight))
          (append model execution))
        (define governing (governing-timeout (attempt-candidates)))
        (define remaining-ms (timeout-candidate-remaining-ms governing))
        (when (<= remaining-ms 0)
          (raise-clock-exhaustion! (timeout-candidate-clock governing)
                                   (current-campaign-execution-phase)
                                   (timeout-candidate-measured-ms governing)
                                   (timeout-candidate-ceiling-ms governing)))
        (define bound-sec (min exec-sec (/ remaining-ms 1000.0)))
        (parameterize ([current-campaign-execution-phase "provider-attempt"]
                       [current-campaign-timeout-clock (timeout-candidate-clock governing)])
          (bounded bound-sec
                   (lambda ()
                     (at-campaign-site 'provider-attempt
                                       (if endpoint
                                           (lambda ()
                                             (define next (thunk))
                                             (unless ticket
                                               (error 'campaign "missing send permit"))
                                             (consume-stream next endpoint out reject! outbound-id))
                                           thunk)))
                   #:timeout-candidate (lambda () (governing-timeout (attempt-candidates)))))))
    (define result
      (parameterize ([current-campaign-execution-phase "provider-attempt"])
        (with-handlers ([exn:fail? settle-accounting-failure!])
          (at-campaign-site 'settlement
                            (lambda ()
                              (define actual (usage-pair usage))
                              (define overflow? (or (> (car actual) in) (> (cadr actual) out)))
                              (define details (hash-ref usage 'completion_tokens_details #f))
                              (record! (if overflow? "overrun" name)
                                       actual
                                       (and endpoint "match")
                                       (and details (hash-ref details 'reasoning_tokens)))
                              (when overflow?
                                (error 'campaign "producer violated bound"))))
          (at-campaign-site 'post-settlement remaining)
          response)))
    result)
  ;; A timeout interruption must never silently lose accounting evidence.
  ;; Force-settle any unsettled attempt row with typed redacted timeout fields.
  (define (settle-interrupted-evidence! e)
    (define hook (current-campaign-settlement-hook))
    (when (procedure? hook)
      (call-with-values (lambda () (hook (lambda (change) (transition! root change))))
                        (lambda _ (void))))
    (call-with-values
     (lambda ()
       (transition!
        root
        (lambda (s)
          (define rows (hash-ref s 'attempts '()))
          (define diag (campaign-timeout-diagnostic e))
          (define settled
            (map (lambda (r)
                   (if (or (hash-ref r 'actual #f)
                           (and (hash-ref r 'identity-disposition #f) (hash-ref r 'end-ms #f)))
                       r
                       (for/fold ([acc (hash-set*
                                        r
                                        'identity-disposition
                                        "infrastructure-failure"
                                        'end-ms
                                        (inexact->exact (floor (- ((current-campaign-monotonic-ms))
                                                                  start)))
                                        'failure-stage
                                        (transport-failure-stage e)
                                        'diagnostic-class
                                        "local-timeout")])
                                 ([(k v) (in-hash diag)])
                         (hash-set acc k v))))
                 rows))
          (settled-state s settled name))))
     (lambda _ (void))))
  (define result
    (with-handlers ([exn:fail:q-timeout?
                     (lambda (e)
                       (with-handlers ([exn:fail? (lambda (_) (note-settlement-failure! e))])
                         (settle-interrupted-evidence! e))
                       (raise e))])
      (parameterize ([current-campaign-execution-phase "local-tools"])
        (bounded (execution-remaining)
                 (lambda () (proc dispatch))
                 #:timeout-candidate (lambda ()
                                       (define-values (execution _model) (deadline-candidates))
                                       (governing-timeout execution))))))
  (parameterize ([current-campaign-execution-phase "evidence-collection"])
    (remaining))
  (at-campaign-site
   'terminal-persistence
   (lambda ()
     (at-campaign-site
      'terminal-lock
      (lambda ()
        (locked
         root
         (lambda (path)
           (define s (at-campaign-site 'terminal-read (lambda () (load! path))))
           (at-campaign-site 'terminal-idle (lambda () (idle! s)))
           (at-campaign-site 'terminal-quota
                             (lambda ()
                               (unless (positive? (hash-ref (campaign-totals s name) 'provider-quota))
                                 (error 'campaign "empty arm"))))
           (define record
             (and (hash? result)
                  (at-campaign-site 'terminal-encode (lambda () (terminal-record result)))))
           (define sealed
             (at-campaign-site
              'terminal-seal
              (lambda ()
                (define next
                  (if record
                      (hash-set s arm record)
                      s))
                (define state (seal (hash-set* next 'phase (string-append name "-done") 'end (now))))
                (bytes-for state)
                state)))
           (at-campaign-site
            'terminal-write
            (lambda ()
              (atomic-write! path
                             sealed
                             #:stage (lambda (op thunk)
                                       (case op
                                         [(write) (thunk)]
                                         [(fsync) (at-campaign-site 'terminal-fsync thunk)]
                                         [(rename) (at-campaign-site 'terminal-rename thunk)]
                                         [(directory-sync)
                                          (at-campaign-site 'terminal-directory-sync thunk)])))))
           (at-campaign-site 'terminal-reload
                             (lambda ()
                               (define durable (load! path))
                               (unless (equal? sealed durable)
                                 (error 'campaign "terminal reload mismatch"))
                               (if record
                                   (hash-ref durable arm)
                                   result))))))))))
