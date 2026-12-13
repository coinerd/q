#lang racket/base
;; One private, pre-provisioned authority per OFFLINE pair. Not an approval
;; mechanism. No implicit initialization, recovery by resetting, or live adapter.
(require racket/list
         racket/sandbox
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
         campaign-totals)

(define model "glm-5.3-flash")
(define prices (hash model (cons 10 40)))
(define plan "offline-v2:B,T:110000/4000/12/1/1260000/600000:10/40")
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
(define (consume-stream next endpoint cap reject!)
  (define ids (make-hasheq))
  (define matched? #f)
  (let loop ([chunks '()]
             [finished? #f]
             [usage #f])
    (define c (next))
    (cond
      [(not c)
       (unless matched?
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
(define (call-with-campaign-arm root arm proc)
  (unless (memq arm '(B T))
    (error 'campaign "unknown arm"))
  (define name (symbol->string arm))
  (define start (current-inexact-monotonic-milliseconds))
  (define claimed
    (transition! root
                 (lambda (s)
                   (unless (equal? (hash-ref s 'phase) (if (eq? arm 'B) "ready" "B-done"))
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
  (define (dispatch purpose in out thunk #:stream-endpoint [endpoint #f])
    (unless (and (or (not endpoint)
                     (and (string? endpoint)
                          (regexp-match? #px"^http://127[.]0[.]0[.]1:[0-9]+/v1$" endpoint)
                          (exact-positive-integer? in)
                          (exact-positive-integer? out)))
                 (memq purpose '(task smoke retry verification child recovery))
                 (exact-nonnegative-integer? in)
                 (exact-nonnegative-integer? out)
                 (<= out 1024))
      (error 'campaign "unbounded request"))
    (define ticket
      (transition!
       root
       (lambda (s)
         (idle! s)
         (define row
           (hasheq 'arm name 'purpose (symbol->string purpose) 'reserved (list in out) 'actual #f))
         (define next (hash-update s 'attempts (lambda (rows) (append rows (list row)))))
         (check! next name)
         next)))
    (define (record! phase actual disposition reasoning)
      (transition! root
                   (lambda (s)
                     (unless (equal? ticket s)
                       (error 'campaign "stale ticket"))
                     (define rows (hash-ref s 'attempts))
                     (define row (hash-set (last rows) 'actual actual))
                     (define identified
                       (if disposition
                           (hash-set row 'identity-disposition disposition)
                           row))
                     (define final
                       (if reasoning
                           (hash-set identified 'reasoning-tokens reasoning)
                           identified))
                     (hash-set* s 'attempts (append (drop-right rows 1) (list final)) 'phase phase))))
    (define (reject! status)
      (record! "invalid" #f status #f)
      (error 'campaign "invalid stream identity"))
    (define-values (response usage)
      (bounded (min 60 (remaining))
               (if endpoint
                   (lambda () (consume-stream (thunk) endpoint out reject!))
                   thunk)))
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
