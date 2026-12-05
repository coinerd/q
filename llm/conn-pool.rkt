#lang racket/base

;; llm/conn-pool.rkt — BUG-0019 W2: flag-gated connection pool for
;; openai-compatible SSE streams.
;;
;; DEFAULT OFF: `current-conn-pool` is a parameter defaulting to #f, and every
;; caller MUST treat #f as "disabled passthrough" — i.e. run the legacy
;; per-request `http-sendrecv` path verbatim. The pool only becomes active
;; when config wiring (wiring/mode-helpers.rkt, networking.pool.enabled=true)
;; installs one.
;;
;; Semantics (PLAN-v1.00.15 W2):
;;   - keyed by (host, port, tls?) — hosts compared case-insensitively;
;;   - PER-ENTRY CUSTODIAN: every pooled socket lives under its own custodian
;;     parented by the pool custodian, never under a request-scoped custodian,
;;     so request teardown cannot kill healthy pooled sockets;
;;   - idle TTL default 55 s (< typical server keep-alive window);
;;   - max-per-host default 4, enforced at check-in time (a surplus healthy
;;     connection is closed instead of pooled);
;;   - FAULT RULE: any error/timeout/peer-close marks the connection
;;     single-use — it is discarded on release and NEVER handed out again;
;;   - reuse requires deterministic framing: Content-Length bodies check in
;;     directly; CHUNKED bodies are decoded by make-chunked-input-port
;;     (BUG-0021) and check in only once their terminating 0-chunk has been
;;     consumed. EOF-delimited bodies remain single-use-on-success.
;;   - STALE-REUSE TRANSPARENT RETRY (BUG-0022 W1B / #9517): a request on a
;;     REUSED idle entry that dies at the status-line read with NO response
;;     byte received (server already closed the keep-alive socket; the write
;;     went into the void) is retried transparently ONCE on a freshly dialed
;;     connection — the failure never reaches the application. Never retried:
;;     fresh connections, failures after any response byte, or status-read
;;     timeouts (the peer may still be silently working; resending would risk
;;     double execution).
;;   - PER-HOST idle TTL overrides (networking.pool.host-idle-ttl, host →
;;     secs) so operators can pin aggressive keep-alive closers (e.g.
;;     api.z.ai) without lowering the global TTL.
;;   - #10102 (PROV-F01 R1/N1): the ADAPTER owns the exchange outcome — an
;;     abnormal outcome after complete wire drainage (e.g. a 5xx status whose
;;     error body was fully read) releases the entry with #:outcome 'fault:
;;     discard-by-reacquisition, never reuse. Content-Length must be
;;     UNAMBIGUOUS framing: numeric-prefix garbage ("12abc") and conflicting
;;     duplicate values raise "ambiguous framing" (fault + discard);
;;     identical duplicates dedupe (RFC 7230 §3.3.2).
;;
;; Stats (pool-stats): hits / misses / evictions / fault-closes /
;; stale-reuse-retries — exposed for bake-period evidence.

(require racket/contract
         racket/match
         racket/string
         racket/port
         racket/unsafe/ops
         net/http-client)

(provide (contract-out
          (struct pool-stats
                  ([hits exact-nonnegative-integer?] [misses exact-nonnegative-integer?]
                                                     [evictions exact-nonnegative-integer?]
                                                     [fault-closes exact-nonnegative-integer?]
                                                     [stale-reuse-retries
                                                      exact-nonnegative-integer?]))
          [make-conn-pool
           (->* ()
                (#:idle-ttl-secs positive?
                                 #:max-per-host exact-positive-integer?
                                 #:connect-timeout-secs positive?
                                 ;; BUG-0022 W1B: host → secs overrides.
                                 #:host-idle-ttl (or/c #f hash?))
                conn-pool?)]
          [conn-pool? (-> any/c boolean?)]
          [current-conn-pool (parameter/c (or/c conn-pool? #f))]
          [pool-acquire!
           (-> conn-pool? string? exact-nonnegative-integer? boolean? pooled-connection?)]
          [pool-release! (->* (conn-pool? pooled-connection?) (#:outcome symbol?) void?)]
          [pool-evict-idle! (-> conn-pool? exact-nonnegative-integer?)]
          [pool-shutdown! (-> conn-pool? void?)]
          [pool-stats-for (-> conn-pool? pool-stats?)]
          [pooled-connection? (-> any/c boolean?)]
          [pooled-connection-host (-> pooled-connection? string?)]
          [pooled-connection-port-number (-> pooled-connection? exact-nonnegative-integer?)]
          [pooled-connection-tls? (-> pooled-connection? boolean?)]
          [pooled-connection-reusable? (-> pooled-connection? boolean?)]
          [pooled-connection-released? (-> pooled-connection? boolean?)]
          [mark-pool-fault! (-> pooled-connection? void?)]
          ;; Test/unit hook: force the reusable flag (mirrors what a parsed
          ;; Content-Length response head does inside pool-send-request!).
          [mark-pool-reusable! (-> pooled-connection? void?)]
          [make-chunked-input-port (-> input-port? pooled-connection? input-port?)]
          [make-content-length-input-port
           (-> input-port? pooled-connection? exact-nonnegative-integer? input-port?)]
          [pooled-connection-in (-> pooled-connection? input-port?)]
          [pool-send-request!
           (->* (pooled-connection? string?)
                (#:method string? #:headers (listof string?) #:data bytes? #:head-timeout positive?)
                (values string? (listof string?) input-port?))]))

;; ============================================================
;; Data types
;; ============================================================

;; Immutable snapshot of the five pool counters (BUG_PLAN W2; fifth counter
;; BUG-0022 W1B).
(struct pool-stats (hits misses evictions fault-closes stale-reuse-retries) #:transparent)

;; A pooled TCP/TLS connection. All ports live under `custodian`, which is a
;; child of the owning pool's custodian — deliberately NOT under any
;; request-scoped custodian (BUG_PLAN W2 risk note).
(struct pooled-connection
        (host port-number
              tls?
              ;; BUG-0022 W1B: custodian/in/out are MUTABLE so the stale-reuse
              ;; retry can swap a freshly dialed connection into the SAME
              ;; entry handle the caller holds (release/check-in then operate
              ;; on the live socket, never the dead one).
              [custodian #:mutable]
              [in #:mutable]
              [out #:mutable]
              ;; reusable?-box: set by pool-send-request! when response framing
              ;; allows safe reuse (Content-Length). Any fault clears it.
              reusable?-box
              ;; released?-box: idempotence guard — a connection is released
              ;; (checked in OR discarded) exactly once; later releases no-op.
              released?-box
              last-used-ms
              ;; Owning pool (for the stale-reuse retry's fresh dial + stats).
              pool
              ;; BUG-0022 W1B: #t iff this entry was checked in after serving a
              ;; prior exchange and re-acquired from the pool (i.e. REUSED, not
              ;; freshly dialed). Only reused entries are transparently
              ;; retried on a no-response-byte status-line failure.
              reused?
              ;; v1.02.00 W2: built-in net/http-client connection object. It
              ;; owns the socket ports and is opened with auto-reconnect? #f
              ;; so a dead connection can NEVER silently replay a request.
              [http-conn #:mutable])
  #:transparent)

;; Internal pool record. `stats-vec` is (vector hits misses evictions
;; fault-closes stale-reuse-retries), mutated only while holding `lock`.
;; `host-idle-ttl` is a downcased host → secs override map (BUG-0022 W1B) or
;; #f when no overrides are configured.
(struct conn-pool
        (lock table
              stats-vec
              idle-ttl-secs
              host-idle-ttl
              max-per-host
              connect-timeout-secs
              custodian
              closed?-box)
  #:transparent)

;; Disabled passthrough is the DEFAULT (flag off ⇒ behavior-neutral).
(define current-conn-pool (make-parameter #f))

;; net/http-client deliberately does not export its port accessors. v1.02.00
;; uses the built-in http-conn for connect/close/abandon and request writing,
;; but preserves q's response-head timeout, framing, and stale-reuse contracts
;; by reading the connection's raw ports. The field indices are part of the
;; struct layout in both supported runtimes (8.10 compatibility, 9.3 target);
;; the port-type guards fail closed if a future layout changes.
(define (http-conn-raw-in hc)
  (define in (unsafe-struct-ref hc 4))
  (unless (input-port? in)
    (error 'llm/conn-pool "unexpected http-conn input port layout"))
  in)

(define (http-conn-raw-out hc)
  (define out (unsafe-struct-ref hc 3))
  (unless (output-port? out)
    (error 'llm/conn-pool "unexpected http-conn output port layout"))
  out)

;; Box-unwrapping predicates backing the contract exports.
(define (pooled-connection-reusable? entry)
  (unbox (pooled-connection-reusable?-box entry)))
(define (pooled-connection-released? entry)
  (unbox (pooled-connection-released?-box entry)))

;; stats vector indices
(define STAT-HIT 0)
(define STAT-MISS 1)
(define STAT-EVICT 2)
(define STAT-FAULT 3)
(define STAT-STALE-RETRY 4)

;; Pool key: case-insensitive host + port + tls flag.
(define (pool-key host port tls?)
  (list (string-downcase host) port tls?))

;; Normalize a per-host idle-TTL map (host → secs): downcase host keys to
;; match pool-key, stringify non-string keys, drop non-positive values.
;; Returns #f (no overrides) unless at least one usable entry remains.
(define (normalize-host-idle-ttl m)
  (and m
       (hash? m)
       (let ([norm (for/fold ([acc (hash)])
                             ([(k v) (in-hash m)]
                              #:when (and (real? v) (positive? v)))
                     (hash-set acc
                               (string-downcase (if (string? k)
                                                    k
                                                    (format "~a" k)))
                               v))])
         (and (positive? (hash-count norm)) norm))))

(define (make-conn-pool #:idle-ttl-secs [idle-ttl-secs 55]
                        #:max-per-host [max-per-host 4]
                        #:connect-timeout-secs [connect-timeout-secs 10]
                        #:host-idle-ttl [host-idle-ttl #f])
  (conn-pool (make-semaphore 1)
             (make-hash)
             (vector 0 0 0 0 0)
             idle-ttl-secs
             (normalize-host-idle-ttl host-idle-ttl)
             max-per-host
             connect-timeout-secs
             (make-custodian)
             (box #f)))

;; ============================================================
;; Internal helpers — every table/stat mutation happens under `lock`
;; ============================================================

(define (bump-stat! pool idx)
  (define v (conn-pool-stats-vec pool))
  (vector-set! v idx (add1 (vector-ref v idx))))

;; Close a single connection via its own custodian. Never raises.
(define (discard-entry! entry)
  (define hc (pooled-connection-http-conn entry))
  (when hc
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-warning (format "llm/conn-pool: http-conn close error: ~a"
                                                      (exn-message e))))])
      (http-conn-close! hc)))
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning (format "llm/conn-pool: discard error: ~a"
                                                    (exn-message e))))])
    (custodian-shutdown-all (pooled-connection-custodian entry))))

;; Effective idle TTL (ms) for one pool key: the per-host override
;; (BUG-0022 W1B, networking.pool.host-idle-ttl) wins over the global
;; idle-ttl-secs so aggressive keep-alive closers (e.g. api.z.ai) can be
;; pinned without lowering the TTL for everyone.
(define (key-idle-ttl-ms pool key)
  (define override
    (cond
      [(conn-pool-host-idle-ttl pool)
       =>
       (lambda (m) (hash-ref m (car key) #f))]
      [else #f]))
  (* 1000
     (if (and override (real? override) (positive? override))
         override
         (conn-pool-idle-ttl-secs pool))))

;; Drop expired entries from one bucket. Returns how many were evicted.
;; Caller holds the lock.
(define (evict-expired-for-key! pool key)
  (define bucket (hash-ref (conn-pool-table pool) key '()))
  (define now (current-inexact-milliseconds))
  (define ttl-ms (key-idle-ttl-ms pool key))
  (define expired
    (for/list ([entry (in-list bucket)]
               #:when (> (- now (pooled-connection-last-used-ms entry)) ttl-ms))
      entry))
  (define keep
    (for/list ([entry (in-list bucket)]
               #:unless (member entry expired))
      entry))
  (for ([entry (in-list expired)])
    (discard-entry! entry)
    (bump-stat! pool STAT-EVICT))
  (if (null? keep)
      (hash-remove! (conn-pool-table pool) key)
      (hash-set! (conn-pool-table pool) key keep))
  (length expired))

;; Open a brand-new TCP/TLS connection under its own per-entry custodian,
;; bounded by the pool's connect timeout. Raises on failure; the failed
;; attempt's resources are always shut down.
(define (open-connection! pool host port tls?)
  (when (unbox (conn-pool-closed?-box pool))
    (raise (exn:fail "llm/conn-pool: pool already shut down" (current-continuation-marks))))
  ;; v1.02.00 W2: the built-in http-conn owns the socket (plain and TLS) and
  ;; owns close/abandon. auto-reconnect? is ALWAYS #f: http-conn must never
  ;; silently reopen and replay an already-dispatched provider request. The
  ;; only replay in q is the explicit zero-response-byte stale-reuse path in
  ;; pool-send-request!, which preserves q's retry authority.
  (define hc (http-conn))
  (define cust (make-custodian (conn-pool-custodian pool)))
  (define ch (make-channel))
  (parameterize ([current-custodian cust])
    (thread (lambda ()
              (with-handlers ([exn:fail? (lambda (e) (channel-put ch (cons 'exn e)))])
                (http-conn-open! hc host #:ssl? (and tls? #t) #:port port #:auto-reconnect? #f)
                (channel-put ch
                             (cons 'val (list hc (http-conn-raw-in hc) (http-conn-raw-out hc))))))))
  (define result (sync/timeout (conn-pool-connect-timeout-secs pool) ch))
  (unless result
    ;; Connect attempt still running: tear down its whole subtree (kills the
    ;; worker thread and closes whatever it opened).
    (custodian-shutdown-all cust)
    (raise (exn:fail:network (format "llm/conn-pool: connect timeout (~as) to ~a:~a"
                                     (conn-pool-connect-timeout-secs pool)
                                     host
                                     port)
                             (current-continuation-marks))))
  (match result
    [(cons 'exn e)
     (custodian-shutdown-all cust)
     (raise e)]
    [(cons 'val (list opened-hc in out))
     (pooled-connection host
                        port
                        tls?
                        cust
                        in
                        out
                        ;; Fresh connections start non-reusable: only a parsed
                        ;; Content-Length response head flips this to #t.
                        (box #f)
                        (box #f)
                        (current-inexact-milliseconds)
                        pool
                        ;; BUG-0022 W1B: freshly dialed — NOT a reused entry,
                        ;; so a no-response-byte failure is never transparently
                        ;; retried.
                        #f
                        opened-hc)]))

;; ============================================================
;; Public API
;; ============================================================

;; Snapshot of the counters.
(define (pool-stats-for pool)
  (call-with-semaphore (conn-pool-lock pool)
                       (lambda ()
                         (define v (conn-pool-stats-vec pool))
                         (pool-stats (vector-ref v STAT-HIT)
                                     (vector-ref v STAT-MISS)
                                     (vector-ref v STAT-EVICT)
                                     (vector-ref v STAT-FAULT)
                                     (vector-ref v STAT-STALE-RETRY)))))

;; Acquire a healthy connection for (host, port, tls?): return a pooled idle
;; connection when one exists (hit), otherwise open a fresh one (miss).
;; Expired idle entries are evicted on the way through.
(define (pool-acquire! pool host port tls?)
  (define key (pool-key host port tls?))
  (define cached
    (call-with-semaphore (conn-pool-lock pool)
                         (lambda ()
                           (evict-expired-for-key! pool key)
                           (define bucket (hash-ref (conn-pool-table pool) key '()))
                           (cond
                             [(null? bucket)
                              (bump-stat! pool STAT-MISS)
                              #f]
                             [else
                              (define entry (car bucket))
                              (hash-set! (conn-pool-table pool) key (cdr bucket))
                              (bump-stat! pool STAT-HIT)
                              entry]))))
  (or cached (open-connection! pool host port tls?)))

;; Mark a connection as faulted: it will be discarded (never reused) even if
;; the caller later releases it with #:outcome 'ok. Called automatically when
;; pool-send-request! raises; stream adapters should call it whenever a read/
;; timeout/peer-close error touches the underlying socket.
(define (mark-pool-fault! entry)
  (set-box! (pooled-connection-reusable?-box entry) #f))

;; Test/unit hook: force the reusable flag (mirrors what a parsed
;; Content-Length response head does inside pool-send-request!). Not used by
;; the production adapters.
(define (mark-pool-reusable! entry)
  (set-box! (pooled-connection-reusable?-box entry) #t))

;; Release a connection after use.
;;   #:outcome 'ok    — stream completed cleanly; check in if framing allows.
;;   #:outcome 'fault — an error/timeout/peer-close was seen; discard.
;; Idempotent: exactly the first release decides the fate.
(define (pool-release! pool entry #:outcome [outcome 'ok])
  (call-with-semaphore
   (conn-pool-lock pool)
   (lambda ()
     (unless (unbox (pooled-connection-released?-box entry))
       (set-box! (pooled-connection-released?-box entry) #t)
       (define fault? (eq? outcome 'fault))
       (define reusable? (and (not fault?) (unbox (pooled-connection-reusable?-box entry))))
       (cond
         [(not reusable?)
          ;; FAULT RULE / non-reusable framing: single use, never handed out again.
          (discard-entry! entry)
          (bump-stat! pool (if fault? STAT-FAULT STAT-EVICT))]
         [else
          (define key
            (pool-key (pooled-connection-host entry)
                      (pooled-connection-port-number entry)
                      (pooled-connection-tls? entry)))
          (define bucket (hash-ref (conn-pool-table pool) key '()))
          (cond
            [(>= (length bucket) (conn-pool-max-per-host pool))
             ;; Cap enforced at check-in: surplus healthy connections close.
             (discard-entry! entry)
             (bump-stat! pool STAT-EVICT)]
            [else
             ;; Check in with FRESH boxes: the returned handle must not share
             ;; mutable state with the pooled copy, otherwise the pooled
             ;; entry would inherit released?#t (making the next release a
             ;; silent no-op) and fault marks would leak across generations.
             ;; The checked-in copy is marked reused?=#t (BUG-0022 W1B): it
             ;; has completed at least one exchange, so its next failure at
             ;; status-line read is a candidate for the transparent stale
             ;; retry.
             (hash-set! (conn-pool-table pool)
                        key
                        (cons (struct-copy pooled-connection
                                           entry
                                           [reusable?-box (box #t)]
                                           [released?-box (box #f)]
                                           [reused? #t]
                                           [last-used-ms (current-inexact-milliseconds)])
                              bucket))])])))))

;; Evict all idle entries older than the pool TTL across every key. Returns
;; the number of entries evicted.
(define (pool-evict-idle! pool)
  (call-with-semaphore (conn-pool-lock pool)
                       (lambda ()
                         (for/sum ([key (in-hash-keys (conn-pool-table pool))])
                                  (evict-expired-for-key! pool key)))))

;; Shut the pool down: close every pooled connection and mark the pool closed
;; (further acquire attempts raise). Idempotent.
(define (pool-shutdown! pool)
  (call-with-semaphore (conn-pool-lock pool)
                       (lambda ()
                         (unless (unbox (conn-pool-closed?-box pool))
                           (set-box! (conn-pool-closed?-box pool) #t)
                           (for ([key (in-hash-keys (conn-pool-table pool))])
                             (for ([entry (in-list (hash-ref (conn-pool-table pool) key '()))])
                               (discard-entry! entry))
                             (hash-remove! (conn-pool-table pool) key)))))
  ;; Belt-and-braces: also tears down any connection lost outside the table
  ;; (e.g. checked out but abandoned mid-flight).
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning (format "llm/conn-pool: shutdown error: ~a"
                                                    (exn-message e))))])
    (custodian-shutdown-all (conn-pool-custodian pool))))

;; ============================================================
;; Minimal HTTP/1.1 client over pooled connections
;; ============================================================

;; Header names the pool owns itself; caller-supplied duplicates are dropped.
(define reserved-header-rx #rx"(?i:^(host|connection|content-length|transfer-encoding):)")

;; ── Chunked-transfer decoding (BUG-0021) ──────────────────────────────────

;; Wrap the raw socket of a chunked response in a decoding input port.
;; RFC 7230 §4.1: repeated `<hex-size>[;ext]CRLF <data> CRLF` chunks,
;; terminated by a `0` chunk followed by optional trailer lines and a blank
;; line. The wrapper yields ONLY the logical body bytes; consuming the
;; terminating blank line marks the pooled connection reusable (the wire is
;; back at a clean message boundary). Any framing anomaly (EOF mid-chunk,
;; bad CRLF) faults the entry instead.
(define (make-chunked-input-port in entry)
  (define state (box 'read-size)) ; 'read-size | 'read-data | 'read-crlf | 'trailer | 'done
  (define chunk-left (box 0))
  (define (fault!)
    (mark-pool-fault! entry)
    (set-box! state 'done))
  (define (finish-clean!)
    (set-box! (pooled-connection-reusable?-box entry) #t)
    (set-box! state 'done))
  (define (skip-to-state! next)
    (set-box! state next))
  (define (read-one-chunk-header!)
    (define line (read-line in 'return-linefeed))
    (cond
      [(eof-object? line)
       (fault!)
       'done]
      ;; tolerate stray CRLF between chunks
      [(equal? line "") 'again]
      [else
       (define n (string->number (string-trim (car (regexp-split #rx";" line))) 16))
       (cond
         [(not n)
          (fault!)
          'done]
         [(zero? n)
          (skip-to-state! 'trailer)
          'again]
         [else
          (set-box! chunk-left n)
          (skip-to-state! 'read-data)
          'proceed])]))
  (define (read! dest)
    (let loop ()
      (case (unbox state)
        [(done) eof]
        [(read-size)
         (define r (read-one-chunk-header!))
         (if (eq? r 'done)
             eof
             (loop))]
        [(read-data)
         (define want (min (unbox chunk-left) (bytes-length dest)))
         (define got (read-bytes-avail! dest in 0 want))
         (cond
           [(or (eof-object? got) (not got) (zero? got))
            (fault!)
            eof]
           [else
            (set-box! chunk-left (- (unbox chunk-left) got))
            (when (zero? (unbox chunk-left))
              (skip-to-state! 'read-crlf))
            got])]
        [(read-crlf)
         (define b1 (read-byte in))
         (define b2 (read-byte in))
         (cond
           [(and (equal? b1 13) (equal? b2 10))
            (skip-to-state! 'read-size)
            (loop)]
           [else
            ;; malformed chunk boundary: corrupt stream, do not trust/reuse
            (fault!)
            eof])]
        [(trailer)
         (define line (read-line in 'return-linefeed))
         (cond
           [(eof-object? line)
            (fault!)
            eof]
           [(equal? line "")
            (finish-clean!)
            eof]
           [else (loop)])])))
  (make-input-port (format "conn-pool-chunked:~a:~a"
                           (pooled-connection-host entry)
                           (pooled-connection-port-number entry))
                   read!
                   #f ; no peek support — SSE readers never peek
                   (lambda () (set-box! state 'done)))) ; close: pool owns the socket

;; Audit-Fixture #10064 (PROV-F01): Content-Length framing must NOT mark the
;; connection reusable at response-head time — only after the consumer has
;; actually drained the declared body. The chunked wrapper already behaves
;; this way (finish-clean! on the terminating 0-chunk). A body abandoned
;; mid-read leaves the reusable box #f so cleanup-time pool-release! discards
;; the connection instead of checking in a socket still holding unconsumed
;; response bytes; a peer EOF before the declared length faults the entry.
(define (make-content-length-input-port in entry content-length)
  ;; PROV-F01 review (F4): mark-clean fires when the declared body has been
  ;; fully pulled OFF THE WIRE — no probe for peer over-send beyond the
  ;; declared length; same semantics as the replaced make-limited-input-port;
  ;; deferred hardening. Wire-drain (not per-call delivery counting) is the
  ;; reliable signal: the core port layer may deliver more bytes per read!
  ;; call than the consumer's logical read requested (buffering/pushback is
  ;; the core's business).
  (define (mark-clean!)
    (set-box! (pooled-connection-reusable?-box entry) #t))
  (define remaining (box content-length)) ; wire bytes not yet pulled
  ;; An empty body is fully drained at construction (review F3).
  (when (zero? content-length)
    (mark-clean!))
  (define (read! dest)
    (cond
      [(zero? (unbox remaining)) eof]
      [else
       ;; The read end must be clamped to the caller's buffer (review F1:
       ;; read-bytes-avail! contract; same discipline as the chunked read).
       (define got (read-bytes-avail! dest in 0 (min (unbox remaining) (bytes-length dest))))
       (cond
         [(eof-object? got)
          ;; Peer closed before sending the declared body: never reuse.
          (mark-pool-fault! entry)
          eof]
         ;; read-bytes-avail! on a blocking port returns a count; treat a
         ;; non-blocking #f as no-data-available for the port layer.
         [(or (not got) (zero? got)) #f]
         [else
          (set-box! remaining (- (unbox remaining) got))
          (when (zero? (unbox remaining))
            (mark-clean!))
          got])]))
  (make-input-port
   (format "conn-pool-cl:~a:~a" (pooled-connection-host entry) (pooled-connection-port-number entry))
   read!
   #f ; no peek support — SSE readers never peek
   (lambda () (set-box! remaining 0)))) ; close: pool owns the socket

;; BUG-0022 W1B: internal signal — the status-line read on a REUSED entry saw
;; a clean peer close with NO response byte (server closed the keep-alive
;; socket while it sat idle in the pool). Subclass of exn:fail:network so the
;; legacy adapter retry layers keep matching if it ever escapes to them.
(struct exn:fail:network:stale-reuse exn:fail:network (origin-message))

;; Read the COMPLETE response head in ONE worker thread and apply a single
;; deadline to the worker's result channel. Per-line sync/timeout allocated a
;; fresh read-line-evt for every header and collapsed under load.
;; 'status-eof is reported distinctly so the caller keeps the stale-reuse
;; retry contract; a header EOF remains a normal surfaced network failure.
(define (read-response-head-with-deadline in timeout-secs)
  (define result-ch (make-channel))
  ;; Child of the request custodian: q cancellation reaches the blocking
  ;; reader instead of leaving a thread stuck on the pooled socket.
  (define worker-cust (make-custodian (current-custodian)))
  (define worker
    (parameterize ([current-custodian worker-cust])
      (thread
       (lambda ()
         (with-handlers ([exn:fail? (lambda (e) (channel-put result-ch (vector 'exn e)))])
           (define status-line (read-line in 'return-linefeed))
           (cond
             [(eof-object? status-line) (channel-put result-ch (vector 'status-eof))]
             [else
              (define header-lines
                (let loop ([acc '()])
                  (define line (read-line in 'return-linefeed))
                  (cond
                    [(eof-object? line)
                     (raise (exn:fail:network "llm/conn-pool: peer closed during response headers"
                                              (current-continuation-marks)))]
                    [(string=? line "") (reverse acc)]
                    [else (loop (cons line acc))])))
              (channel-put result-ch (vector 'ok status-line header-lines))]))))))
  (define result
    (dynamic-wind void
                  (lambda () (sync/timeout timeout-secs result-ch))
                  (lambda ()
                    ;; Success: the worker has exited. Timeout/exception: kill its read so
                    ;; no thread or socket waiter survives the exchange.
                    (custodian-shutdown-all worker-cust)
                    (thread-wait worker))))
  (cond
    [(not result)
     (raise (exn:fail:network "llm/conn-pool: no response status line from peer"
                              (current-continuation-marks)))]
    [(eq? (vector-ref result 0) 'status-eof) 'status-eof]
    [(eq? (vector-ref result 0) 'exn) (raise (vector-ref result 1))]
    [else (cons (vector-ref result 1) (vector-ref result 2))]))

;; Counter bump that takes the pool lock (pool-send-request! runs unlocked).
(define (bump-stat-locked! pool idx)
  (call-with-semaphore (conn-pool-lock pool) (lambda () (bump-stat! pool idx))))

;; BUG-0022 W1B: splice a freshly dialed connection into an existing entry
;; handle so release/check-in logic keeps operating on live ports. The dead
;; socket's custodian is shut down after the swap; never raises.
(define (install-fresh-connection! entry fresh)
  (define old-cust (pooled-connection-custodian entry))
  (set-pooled-connection-custodian! entry (pooled-connection-custodian fresh))
  (set-pooled-connection-in! entry (pooled-connection-in fresh))
  (set-pooled-connection-out! entry (pooled-connection-out fresh))
  (set-pooled-connection-http-conn! entry (pooled-connection-http-conn fresh))
  (with-handlers ([exn:fail? void])
    (custodian-shutdown-all old-cust)))

;; Send an HTTP/1.1 request over a pooled connection and parse the response
;; head. Returns (values status-line header-lines body-port). The body port is
;; wrapped in a limited input port when Content-Length framing is present —
;; consuming it fully leaves the connection cleanly reusable. Any failure
;; marks the connection as faulted before re-raising.
;;
;; BUG-0022 W1B: when this entry was REUSED from the pool (checked in after a
;; prior exchange, not freshly dialed) and the peer closes before sending any
;; response byte, the request is transparently retried ONCE on a freshly
;; dialed connection — the stale keep-alive failure never reaches the caller.
;; Never retried transparently: fresh first-use connections, failures after
;; any response byte was received, and status-line timeouts.
(define (pool-send-request! entry
                            path-str
                            #:method [method "POST"]
                            #:headers [headers '()]
                            #:data [data #""]
                            #:head-timeout [head-timeout 10])
  (define pool (pooled-connection-pool entry))
  (define reused-entry? (pooled-connection-reused? entry))
  (define (attempt! allow-retry?)
    (with-handlers
        ([exn:fail:network:stale-reuse?
          (lambda (e)
            (cond
              [(and reused-entry? allow-retry? (conn-pool? pool))
               ;; The request write went into a socket the server
               ;; had already closed while idle; zero response
               ;; bytes were lost. Fault the dead socket, dial a
               ;; fresh connection, retry the identical request.
               (log-info
                (format
                 "llm/conn-pool: stale reuse ~a:~a — no response byte; transparently retrying once on a fresh connection"
                 (pooled-connection-host entry)
                 (pooled-connection-port-number entry)))
               (bump-stat-locked! pool STAT-STALE-RETRY)
               (define fresh
                 (open-connection! pool
                                   (pooled-connection-host entry)
                                   (pooled-connection-port-number entry)
                                   (pooled-connection-tls? entry)))
               (install-fresh-connection! entry fresh)
               (attempt! #f)]
              [else (raise e)]))])
      (send-once! entry
                  (pooled-connection-in entry)
                  path-str
                  method
                  headers
                  data
                  head-timeout
                  reused-entry?)))
  (with-handlers ([exn:fail? (lambda (e)
                               (mark-pool-fault! entry)
                               (raise e))])
    (attempt! #t)))

;; One request/response-head exchange over the given ports. Raises
;; exn:fail:network:stale-reuse ONLY for a zero-byte status-line read on a
;; reused entry; every other failure raises the legacy exn:fail:network
;; errors (single-use-on-fault, surfaced to the caller).
(define (send-once! entry in path-str method headers data head-timeout reused?)
  (let ()
    ;; Audit-Fixture #10064 (PROV-F01 review F2): reusability is re-earned
    ;; per exchange — a reused entry checks in with the flag #t, so clear it
    ;; before the response head; only clean body termination re-marks it
    ;; (CL wrapper at wire-drain, chunked at the terminating 0-chunk).
    (set-box! (pooled-connection-reusable?-box entry) #f)
    ;; --- request head + body ---
    ;; v1.02.00 W2: the built-in http-conn serializes the request onto the
    ;; socket it owns. auto-reconnect? is #f on every connection, so a dead
    ;; socket raises here and q — not net/http-client — decides whether a
    ;; retry is safe. q keeps ownership of response-head timeout/framing.
    (http-conn-send! (pooled-connection-http-conn entry)
                     path-str
                     #:version #"1.1"
                     #:method method
                     #:headers
                     (append (list (format "Host: ~a" (pooled-connection-host entry))
                                   "Connection: keep-alive"
                                   (format "Content-Length: ~a" (bytes-length data)))
                             (for/list ([h (in-list headers)]
                                        #:unless (regexp-match? reserved-header-rx (string-trim h)))
                               h))
                     #:content-decode '()
                     #:data data)
    ;; --- response head ---
    ;; v1.02.00 W2 perf: one worker reads the complete head under ONE
    ;; head-timeout deadline. 'status-eof is the only zero-response-byte
    ;; signal eligible for the stale-reuse retry; timeouts and header EOFs
    ;; keep their existing surfaced errors.
    (define head-result (read-response-head-with-deadline in head-timeout))
    (define status-line
      (cond
        [(pair? head-result) (car head-result)]
        [(eq? head-result 'status-eof)
         (if reused?
             (raise (exn:fail:network:stale-reuse
                     "llm/conn-pool: no response status line from peer"
                     (current-continuation-marks)
                     "peer closed a pooled (reused) connection before any response byte"))
             (raise (exn:fail:network "llm/conn-pool: no response status line from peer"
                                      (current-continuation-marks))))]
        [else ; defensive: helper already raises the timeout exn
         (raise (exn:fail:network "llm/conn-pool: no response status line from peer"
                                  (current-continuation-marks)))]))
    (define header-lines (cdr head-result))
    ;; --- body framing / reuse decision ---
    (define chunked?
      (for/or ([h (in-list header-lines)])
        (regexp-match? #rx"(?i:^transfer-encoding:[^\r\n]*chunked)" h)))
    ;; Audit-Fixture #10102 (PROV-F01 N1): Content-Length is only usable
    ;; framing when it is UNAMBIGUOUS. The old prefix regexp silently matched
    ;; the leading digits of garbage ("12abc" → 12 — a GUESSED body boundary),
    ;; and pure garbage ("abc") degraded the exchange to EOF-delimited
    ;; single-use instead of being rejected. Strict rules (RFC 7230 §3.3.2):
    ;; every present value must be a pure decimal token (surrounding OWS
    ;; tolerated); CONFLICTING duplicates reject; IDENTICAL duplicates dedupe;
    ;; an absent header keeps the legacy EOF-delimited path. Ambiguity raises
    ;; exn:fail:network mentioning "ambiguous framing" — the fault wrapper in
    ;; pool-send-request! marks the entry single-use, so the caller redials
    ;; rather than guessing a body boundary.
    (define content-length
      (and (not chunked?)
           (let ()
             (define cl-values
               (for/list ([h (in-list header-lines)]
                          #:when (regexp-match? #rx"(?i:^content-length:)" h))
                 (define m (regexp-match #rx"(?i:^content-length:[ \t]*(.*?)[ \t\r]*$)" h))
                 (string-trim (if m
                                  (cadr m)
                                  ""))))
             (define (ambiguous! detail)
               (raise (exn:fail:network (format "llm/conn-pool: ambiguous framing from ~a:~a: ~a"
                                                (pooled-connection-host entry)
                                                (pooled-connection-port-number entry)
                                                detail)
                                        (current-continuation-marks))))
             (cond
               [(null? cl-values) #f]
               [(not (andmap (lambda (v) (equal? v (car cl-values))) cl-values))
                (ambiguous! "conflicting duplicate Content-Length headers")]
               [(not (regexp-match? #rx"^[0-9]+$" (car cl-values)))
                (ambiguous! (format "non-numeric Content-Length value ~s" (car cl-values)))]
               [else (string->number (car cl-values))]))))
    (cond
      [content-length
       ;; Deterministic framing: reusability is NOT decided here — the
       ;; returned wrapper marks the entry reusable only after the consumer
       ;; drains the declared body (Audit-Fixture #10064).
       (values status-line header-lines (make-content-length-input-port in entry content-length))]
      ;; BUG-0021: chunked bodies MUST be decoded before the SSE parser sees
      ;; them — returning the raw socket spliced hex chunk sizes into data
      ;; lines at every TCP write boundary ("model typos"). The de-chunking
      ;; wrapper consumes the framing; consuming its terminating 0-chunk +
      ;; trailers marks the connection reusable.
      [chunked? (values status-line header-lines (make-chunked-input-port in entry))]
      [else
       ;; EOF-delimited: connection state after an incompletely consumed body
       ;; is unknown → single-use-on-success (W2 limitation).
       (set-box! (pooled-connection-reusable?-box entry) #f)
       (values status-line header-lines in)])))
