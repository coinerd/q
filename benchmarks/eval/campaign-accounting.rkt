#lang racket/base
;; One private, pre-provisioned authority per OFFLINE pair. Not an approval
;; mechanism. No implicit initialization, recovery by resetting, or live adapter.
(require racket/list
         racket/string
         json
         (only-in "../../llm/provider.rkt" provider-stream)
         (only-in "../../llm/openai-compatible.rkt" make-openai-compatible-provider)
         (only-in "../../llm/model.rkt" model-request? model-request-settings)
         racket/sandbox
         (only-in "../../llm/provider-errors.rkt"
                  provider-error?
                  provider-error-category
                  provider-error-status-code)
         (only-in "../../llm/stream.rkt"
                  exn:fail:network:timeout:stream?
                  exn:fail:network:peer-closed?)
         (only-in "real-provider.rkt" enforce-ceiling! compute-cost-usd)
         (only-in "coding.rkt" current-coding-price-table)
         (only-in "../../extensions/gsd/supplemental-evidence-authority.rkt"
                  current-supplemental-authority-root
                  call-with-supplemental-authority-lock)
         (only-in "../../extensions/gsd/supplemental-evidence-store.rkt"
                  root!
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
                  stream-chunk-delta-tool-call))
(provide initialize-campaign!
         campaign-state
         call-with-campaign-arm
         campaign-totals
         usage-pair
         current-live-authorization)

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

(define model "glm-5.3-flash")
(define prices (hash model (cons 10 40)))
(define plan "offline-v2:B,T:110000/4000/12/1/1260000/600000:10/40")
;; A bounded, redacted failure-stage token. Only fixed allowlisted tokens are
;; derived from structured provider data or known internal exception messages;
;; provider text, URLs, ids and frames are never copied into the durable row.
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
      [(and (integer? status) (>= status 500)) "http-server"]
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
    [(provider-error? e)
     (define status (provider-error-status-code e))
     (define m (and (exn:fail? e) (exn-message e)))
     (cond
       [status (http-stage status)]
       [(status-rejection? m) "http-status-rejected"]
       [else (category-stage (provider-error-category e))])]
    [(exn:fail:network:timeout:stream? e) "network-timeout"]
    [(exn:fail:network:peer-closed? e) "network-peer-closed"]
    [else
     (define m (exn-message e))
     (cond
       [(status-rejection? m) "http-status-rejected"]
       [(string-contains? m "incomplete stream") "stream-incomplete"]
       [(string-contains? m "ambiguous stream") "stream-ambiguous"]
       [(string-contains? m "unaccounted reasoning") "stream-unaccounted-reasoning"]
       [(string-contains? m "unexpected tool batch") "stream-unexpected-tool-batch"]
       [(string-contains? m "time budget") "time-expired"]
       [else "unclassified"])]))
(define (now)
  (inexact->exact (floor (current-inexact-milliseconds))))
(define (locked root f)
  (parameterize ([current-supplemental-authority-root root])
    (define path (build-path (root!) "campaign.json"))
    (call-with-supplemental-authority-lock (lambda () (f path)))))
(define (initialize-campaign! root)
  (locked root
          (lambda (path)
            (when (present? path)
              (error 'campaign "already provisioned"))
            (atomic-write! path (seal (hasheq 'plan plan 'phase "ready" 'attempts '() 'start #f))))))
(define (load! path)
  (define state (read-sealed path))
  (unless (equal? (hash-ref state 'plan) plan)
    (error 'campaign "wrong plan"))
  state)
(define (campaign-state root)
  (locked root load!))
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
  ;; input/output-tokens are encumbered authority, NOT a billing observation.
  (hasheq 'observed-input
          (observed car)
          'observed-output
          (observed cadr)
          'unresolved-input
          (- in (observed car))
          'unresolved-output
          (- out (observed cadr))
          'input-tokens
          in
          'output-tokens
          out
          'provider-quota
          (length rows)
          'retries
          (count (lambda (r) (equal? "retry" (hash-ref r 'purpose))) rows)
          'unresolved
          (count (lambda (r) (not (hash-ref r 'actual))) rows)
          'spend-usd
          (parameterize ([current-coding-price-table prices])
            (compute-cost-usd model in out))))
(define (check! state arm)
  (for ([scope (in-list (list arm #f))]
        [n '(1 2)])
    (define totals (campaign-totals state scope))
    (for ([key '(input-tokens output-tokens provider-quota retries spend-usd)]
          [limit '(110000 4000 12 1 1.26)])
      (enforce-ceiling! key (hash-ref totals key) (* n limit)))))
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
  ;; In this fixture schema reasoning is an included subset, never an
  ;; extra charge. Require an independently consistent inclusive total.
  (when (hash-has-key? usage 'completion_tokens_details)
    (define details (hash-ref usage 'completion_tokens_details))
    (define n (and (hash? details) (hash-ref details 'reasoning_tokens #f)))
    (unless (and (hash-has-key? usage 'total_tokens)
                 (exact-nonnegative-integer? n)
                 (= (hash-count details) 1)
                 (<= n (cadr pair)))
      (error 'campaign "uncertain reasoning usage")))
  pair)

;; Strict, bounded loopback fixture only. One physical adapter invocation,
;; including lazy reads, under the same reservation and deadline. Correlate
;; sparse wire assertions in memory; no native ids enter the journal.
(define (consume-stream next endpoint cap reject! [outbound-id #f])
  (define ids (make-hasheq))
  (when outbound-id
    (hash-set! ids 'q-request-id outbound-id))
  (define matched? #f)
  (let loop ([chunks '()]
             [finished? #f]
             [usage #f])
    (define c (next))
    (cond
      [(not c)
       (unless (and matched? (or (not outbound-id) (hash-ref ids 'native-response-id #f)))
         (reject! "unavailable"))
       (unless (and finished? usage)
         (error 'campaign "incomplete stream"))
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
       ;; R is serial: at most one logical tool per response (possibly
       ;; fragmented), hence at most 12 operations under the 64-op cap.
       (define delta (stream-chunk-delta-tool-call c))
       (when (and outbound-id delta (not (equal? (hash-ref delta 'index #f) 0)))
         (error 'campaign "unexpected tool batch"))
       (define final? (stream-chunk-done? c))
       (define u (stream-chunk-usage c))
       (when (or usage
                 (>= (length chunks) 64)
                 (and final? (not (member (stream-chunk-finish-reason c) '("stop" "tool_calls"))))
                 (and u (not (or final? finished?)))
                 (and finished?
                      (or (not u)
                          final?
                          (stream-chunk-delta-text c)
                          (stream-chunk-delta-thinking c)
                          (stream-chunk-delta-tool-call c))))
         (error 'campaign "ambiguous stream"))
       (loop (cons c chunks) (or finished? final?) u)])))

;; Claim once, before setup. A killed or interrupted owner strands its arm;
;; a pending physical request holds the entire bound. Never hold a lock over I/O.
(define (call-with-campaign-arm root arm proc #:expected-phase [expected #f])
  (unless (memq arm '(B T))
    (error 'campaign "unknown arm"))
  (define name (symbol->string arm))
  (define wanted (or expected (if (eq? arm 'B) "ready" "B-done")))
  (define start (current-inexact-monotonic-milliseconds))
  (define claimed
    (transition! root
                 (lambda (s)
                   (unless (equal? (hash-ref s 'phase) wanted)
                     (error 'campaign "out of sequence"))
                   (define t (now))
                   (when (and (hash-ref s 'start) (< t (hash-ref s 'end)))
                     (error 'campaign "clock rollback"))
                   (hash-set* s 'phase name 'start (or (hash-ref s 'start) t) 'arm-start t))))
  (define (remaining)
    (define t (now))
    (define elapsed (- t (hash-ref claimed 'arm-start)))
    (define ms
      (min (- 600000 elapsed)
           (- 600000 (- (current-inexact-monotonic-milliseconds) start))
           (- 1200000 (- t (hash-ref claimed 'start)))))
    (unless (and (>= elapsed 0) (> ms 0))
      (error 'campaign "deadline"))
    (/ ms 1000))
  (define (idle! state)
    (unless (and (equal? (hash-ref state 'phase) name)
                 (zero? (hash-ref (campaign-totals state) 'unresolved)))
      (error 'campaign "inactive or pending"))
    (remaining))
  ;; A time limit interrupts its worker, not necessarily every nested
  ;; transport worker or open socket. Own the resources outside that limit.
  (define (bounded seconds thunk)
    (define owner (make-custodian))
    (dynamic-wind void
                  (lambda ()
                    (parameterize ([current-custodian owner])
                      (call-with-limits seconds #f thunk)))
                  (lambda () (custodian-shutdown-all owner))))
  (define (dispatch purpose bound cap source #:stream-endpoint [target #f])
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
    (define totals (and wire? (campaign-totals (campaign-state root) name)))
    (define in
      (if wire?
          (- 110000 (hash-ref totals 'input-tokens))
          bound))
    (define out
      (if wire?
          (min cap (- 4000 (hash-ref totals 'output-tokens)))
          cap))
    (unless (and (exact-nonnegative-integer? in)
                 (exact-nonnegative-integer? out)
                 (<= out 1024)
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
    (define settled? (box #f))
    (define (offset-ms)
      (inexact->exact (floor (- (current-inexact-monotonic-milliseconds) start))))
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
          (define attempt
            (if size
                (hash-set*
                 row
                 'wire-bytes
                 size
                 'logical
                 (add1 (hash-ref totals 'provider-quota))
                 'worker
                 0
                 'start-ms
                 (offset-ms)
                 'serialized
                 serialized-settings
                 'outbound
                 (cond
                   [(not live?) "openai-compatible:loopback-coding-v4:glm-5.3-flash:stream:default"]
                   [simulation? "openai-compatible:loopback-simulation:glm-5.3-flash:stream:low"]
                   [else "openai-compatible:zai-coding-plan:glm-5.3-flash:stream:low"]))
                row))
          (define next (hash-update s 'attempts (lambda (rows) (append rows (list attempt)))))
          (check! next name)
          next)))
      (remaining)
      (void))
    (define (permit! url bs id)
      (define body (bytes->jsexpr bs))
      (unless (and (equal? url (string-append endpoint "/chat/completions"))
                   (<= (bytes-length bs) in)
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
        (error 'campaign "unexpected outbound request"))
      (set! outbound-id id)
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
    (unless wire?
      (reserve!))
    (define (thunk)
      (if wire?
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
                           source)
          (source)))
    (define (record! phase actual disposition reasoning [stage #f])
      (transition! root
                   (lambda (s)
                     (unless (equal? ticket s)
                       (error 'campaign "stale ticket"))
                     (define rows (hash-ref s 'attempts))
                     (define row
                       (if wire?
                           (hash-set* (last rows) 'actual actual 'end-ms (offset-ms))
                           (hash-set (last rows) 'actual actual)))
                     (define identified
                       (if disposition
                           (hash-set row 'identity-disposition disposition)
                           row))
                     (define staged
                       (if stage
                           (hash-set identified 'failure-stage stage)
                           identified))
                     (define final
                       (if reasoning
                           (hash-set staged 'reasoning-tokens reasoning)
                           staged))
                     (hash-set* s 'attempts (append (drop-right rows 1) (list final)) 'phase phase)))
      (set-box! settled? #t))
    (define (reject! status)
      (record! "invalid" #f status #f (string-append "identity-" status))
      (error 'campaign "invalid stream identity"))
    ;; A transport failure after reservation must settle the durable row with
    ;; an explicit disposition. Otherwise the session loop converts it into a
    ;; generic error and the harness later reports only missing resumption
    ;; evidence, hiding the real fault and stranding the reservation.
    (define (settle-transport-failure! e)
      (when (and ticket (not (unbox settled?)))
        (with-handlers ([exn:fail? void])
          (record! "invalid" #f "infrastructure-failure" #f (transport-failure-stage e))))
      (raise e))
    (define-values (response usage)
      (with-handlers ([exn:fail? settle-transport-failure!])
        (bounded (min 60 (remaining))
                 (if endpoint
                     (lambda ()
                       (define next (thunk))
                       (unless ticket
                         (error 'campaign "missing send permit"))
                       (consume-stream next endpoint out reject! outbound-id))
                     thunk))))
    (define actual (usage-pair usage))
    (define overflow? (or (> (car actual) in) (> (cadr actual) out)))
    (define details (hash-ref usage 'completion_tokens_details #f))
    (record! (if overflow? "overrun" name)
             actual
             (and endpoint "match")
             (and details (hash-ref details 'reasoning_tokens)))
    (when overflow?
      (error 'campaign "producer violated bound"))
    (remaining)
    response)
  (define result (bounded (remaining) (lambda () (proc dispatch))))
  (transition! root
               (lambda (s)
                 (idle! s)
                 (unless (positive? (hash-ref (campaign-totals s name) 'provider-quota))
                   (error 'campaign "empty arm"))
                 ;; Only the v2 driver returns a redacted JSON record. Persist it
                 ;; in the same commit as the terminal state, before final export.
                 (define next
                   (if (hash? result)
                       (hash-set s arm result)
                       s))
                 (hash-set* next 'phase (string-append name "-done") 'end (now))))
  result)
