#lang racket/base

;; tests/test-conn-pool.rkt — BUG-0019 W2 acceptance tests.
;;
;; Coverage (BUG-0019 wave W2; see .planning plan):
;;   1. acquire/release roundtrip: fresh connect is a miss; a connection
;;      whose response had Content-Length framing checks in and the next
;;      acquire is a HIT on the same socket
;;   2. TTL eviction: idle entries older than idle-ttl-secs are discarded
;;   3. max-per-host cap: surplus healthy connections close at check-in
;;   4. single-use-on-fault: faulted entries are never handed out again
;;   5. wiring: flag absent/false keeps current-conn-pool #f (passthrough);
;;      flag true installs a pool with configured bounds
;;   6. fd-leak stress: 100 sequential pooled request cycles + shutdown
;;      return the open-fd count to baseline
;;   7. BUG-0021: chunked-transfer decoding across hostile chunk splits
;;   8. BUG-0022 W1B: stale keep-alive reuse — a request that dies at the
;;      status-line read with ZERO response bytes on a REUSED entry is
;;      transparently retried exactly once on a fresh connection; fresh
;;      first-use failures and failures after partial response bytes stay
;;      surfaced (never retried); per-host idle-TTL overrides
;;      (networking.pool.host-idle-ttl) beat the global TTL.

(require rackunit
         racket/tcp
         racket/format
         racket/port
         racket/string
         (only-in json read-json)
         (only-in "../runtime/settings.rkt" q-settings)
         (only-in "../llm/provider.rkt" provider-stream)
         (only-in "../llm/model.rkt" make-model-request stream-chunk-delta-text)
         (only-in "../llm/openai-compatible.rkt" make-openai-compatible-provider)
         (only-in "../llm/conn-pool.rkt"
                  current-conn-pool
                  make-conn-pool
                  conn-pool?
                  pool-acquire!
                  pool-release!
                  pool-evict-idle!
                  pool-shutdown!
                  pool-stats-for
                  pool-stats-hits
                  pool-stats-misses
                  pool-stats-evictions
                  pool-stats-fault-closes
                  pool-stats-stale-reuse-retries
                  pool-send-request!
                  pooled-connection-reusable?
                  pooled-connection-released?
                  mark-pool-fault!
                  mark-pool-reusable!
                  make-chunked-input-port
                  pooled-connection-in)
         (only-in "../wiring/mode-helpers.rkt" wire-connection-pool!)
         racket/unsafe/ops
         net/http-client)

;; ---- tiny HTTP server standing in for a provider --------------------------
;; Serves up to `max-reqs-per-conn` keep-alive requests per accepted
;; connection, each answered with a Content-Length-framed body (deterministic
;; framing → the pool marks the connection reusable).

(define (make-test-server [max-reqs-per-conn 8])
  ;; Bind on a random high port, retrying on collision (same pattern as
  ;; tests/reproducers/mock-fin-server.rkt).
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (let serve ([n 0])
                    (when (< n max-reqs-per-conn)
                      (define req-line (read-line cin 'return-linefeed))
                      (unless (eof-object? req-line)
                        (let drain ()
                          (define hdr (read-line cin 'return-linefeed))
                          (unless (or (eof-object? hdr) (equal? hdr ""))
                            (drain)))
                        (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                        (flush-output cout)
                        (serve (add1 n)))))
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(define (stop-test-server! alive?-box cust close-thunk)
  (set-box! alive?-box #f)
  (custodian-shutdown-all cust)
  (with-handlers ([exn:fail? void])
    (close-thunk)))

;; One GET roundtrip returning (list status-line body-string).
(define (get-via entry)
  (define-values (status headers body) (pool-send-request! entry "/" #:method "GET"))
  (list status (read-string 2 body)))

;; Count open file descriptors for this process (Linux).
(define (open-fd-count)
  (length (directory-list "/proc/self/fd")))

;; ---- 1. roundtrip ----------------------------------------------------------

(test-case "acquire/release roundtrip reuses the same connection"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  ;; First acquire = fresh connect (miss).
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-misses (pool-stats-for pool)) 1)
                  ;; Complete one Content-Length-framed exchange → reusable → checks in.
                  (check-equal? (get-via e1) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e1)
                  ;; Second acquire = hit on the checked-in connection.
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define stats (pool-stats-for pool))
                  (check-equal? (pool-stats-hits stats) 1 "second acquire is a cache hit")
                  (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 2. TTL eviction -------------------------------------------------------

(test-case "TTL eviction drops expired idle entries"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 1 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (mark-pool-reusable! e1)
                  (pool-release! pool e1)
                  (sleep 1.3)
                  (check-equal? (pool-evict-idle! pool) 1 "one expired idle entry evicted")
                  ;; Next acquire must be a fresh miss, not a stale hit.
                  (void (pool-acquire! pool "127.0.0.1" pno #f))
                  (define stats (pool-stats-for pool))
                  (check-equal? (pool-stats-hits stats) 0 "no hit after TTL expiry")
                  (check-equal? (pool-stats-misses stats) 2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 3. max-per-host cap ---------------------------------------------------

(test-case "max-per-host cap closes surplus healthy connections at check-in"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 1))
                  ;; Two concurrent acquisitions = two live connections.
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (mark-pool-reusable! e1)
                  (mark-pool-reusable! e2)
                  (pool-release! pool e1) ; checks in (bucket empty → kept)
                  (pool-release! pool e2) ; cap 1 exceeded → closed
                  (define stats (pool-stats-for pool))
                  (check-equal? (pool-stats-evictions stats) 1 "surplus healthy conn closed")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 4. single-use-on-fault -------------------------------------------------

(test-case "single-use-on-fault: faulted entry never handed out again"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (mark-pool-reusable! e1)
                  (mark-pool-fault! e1) ; error/timeout/peer-close seen
                  (pool-release! pool e1 #:outcome 'fault)
                  (define stats (pool-stats-for pool))
                  (check-equal? (pool-stats-fault-closes stats) 1 "faulted entry discarded")
                  ;; Next acquire cannot be a hit — nothing healthy was checked in.
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-hits (pool-stats-for pool)) 0)
                  (check-not-eq? e2 e1)
                  (pool-release! pool e2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 5. wiring --------------------------------------------------------------

(test-case "flag absent -> pooling stays disabled"
  (define s (q-settings (hash) (hash) (hash)))
  (parameterize ([current-conn-pool (make-conn-pool)])
    (wire-connection-pool! s)
    (check-false (current-conn-pool) "absent networking.pool.enabled resets to disabled")))

(test-case "flag false -> pooling stays disabled"
  (define s (q-settings (hash) (hash) (hasheq 'networking (hasheq 'pool (hasheq 'enabled #f)))))
  (wire-connection-pool! s)
  (check-false (current-conn-pool)))

(test-case "flag true -> pool installed with configured bounds"
  (define s
    (q-settings (hash)
                (hash)
                (hasheq 'networking
                        (hasheq 'pool (hasheq 'enabled #t 'idle-ttl-secs 7 'max-per-host 2)))))
  (wire-connection-pool! s)
  (check-pred conn-pool? (current-conn-pool))
  (pool-shutdown! (current-conn-pool))
  (current-conn-pool #f))

;; ---- 6. fd-leak stress ------------------------------------------------------

(test-case "100 sequential pooled cycles: fds return to baseline after shutdown"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  (collect-garbage)
                  (collect-garbage)
                  (define baseline (open-fd-count))
                  (define pool (make-conn-pool #:idle-ttl-secs 1 #:max-per-host 2))
                  (for ([_i (in-range 100)])
                    (define e (pool-acquire! pool "127.0.0.1" pno #f))
                    (with-handlers ([exn:fail? (lambda (_e) (pool-release! pool e #:outcome 'fault))])
                      (define-values (_s _h b) (pool-send-request! e "/" #:method "GET"))
                      (read-string 2 b)
                      (pool-release! pool e)))
                  (pool-shutdown! pool)
                  (collect-garbage)
                  (sleep 0.2)
                  (collect-garbage)
                  (check-true (<= (open-fd-count) (+ baseline 3))
                              "no fd leak: post-shutdown fds within noise of baseline"))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 7. BUG-0021: chunked-transfer decoding -------------------------------

;; Server that answers each request with a CHUNKED body whose 7-byte chunks
;; split the logical payload mid-line and mid-token (worst case BUG-0021).
(define (make-chunked-test-server)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  ;; read request head, then emit chunked reply
                  (let drain ()
                    (define hdr (read-line cin 'return-linefeed))
                    (unless (or (eof-object? hdr) (equal? hdr ""))
                      (drain)))
                  (define body
                    (string-append
                     "data: {\"path\": \"/opt/ci/fixture/.planning/waves/W4.md\", "
                     "\"note\": \"chunk boundaries must never corrupt tool arguments\"}\r\n\r\n"
                     "data: [DONE]\r\n\r\n"))
                  (display "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n" cout)
                  (for ([chunk (in-list (for/list ([i (in-range 0 (string-length body) 7)])
                                          (substring body i (min (+ i 7) (string-length body)))))])
                    (fprintf cout "~x\r\n" (string-length chunk))
                    (display chunk cout)
                    (display "\r\n" cout)
                    (flush-output cout))
                  (display "0\r\n\r\n" cout)
                  (flush-output cout)
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "BUG-0021: chunked bodies decode byte-identically across chunk splits"
  (define-values (pno alive? cust close!) (make-chunked-test-server))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 2))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define-values (_s _h decoded) (pool-send-request! e1 "/" #:method "GET"))
     ;; The de-chunked stream must equal the LOGICAL body — no hex sizes,
     ;; no spliced CRLFs, nothing lost at the 7-byte chunk borders.
     (define logical
       (string-append "data: {\"path\": \"/opt/ci/fixture/.planning/waves/W4.md\", "
                      "\"note\": \"chunk boundaries must never corrupt tool arguments\"}\r\n\r\n"
                      "data: [DONE]\r\n\r\n"))
     (check-equal? (port->string decoded) logical)
     ;; Consuming the terminating 0-chunk marks the entry reusable, so the
     ;; release checks it in and the next acquire is a HIT (same socket —
     ;; entries are struct-copies with fresh boxes, so compare the ports).
     (pool-release! pool e1)
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool))
                   1
                   "cleanly terminated chunked body was checked in")
     (check-equal? (pooled-connection-in e2)
                   (pooled-connection-in e1)
                   "hit returned the same underlying socket")
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "BUG-0021: SSE parse over de-chunked stream yields clean JSON lines"
  (define-values (pno alive? cust close!) (make-chunked-test-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 2))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define-values (_s _h decoded) (pool-send-request! e1 "/" #:method "GET"))
                  (define data-lines
                    (for/list ([line (in-lines decoded)]
                               #:when (string-prefix? line "data: "))
                      (substring line 6)))
                  (check-equal? (length data-lines) 2)
                  ;; first line parses as JSON with the path intact (pre-fix this broke)
                  (define parsed (with-input-from-string (car data-lines) read-json))
                  (check-equal? (hash-ref parsed 'path) "/opt/ci/fixture/.planning/waves/W4.md")
                  (check-equal? (cadr data-lines) "[DONE]")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- 8. BUG-0022 W1B: stale-reuse transparent retry ------------------------

;; Shared request-head reader for the W1B mock servers: consumes the request
;; line plus all headers (through the blank line), so a subsequent server-side
;; close has no unread data (clean FIN — no RST race against the client).
(define (drain-request! cin)
  (read-line cin 'return-linefeed)
  (let drain ()
    (define hdr (read-line cin 'return-linefeed))
    (unless (or (eof-object? hdr) (equal? hdr ""))
      (drain))))

(define (serve-content-length-ok! cout)
  (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
  (flush-output cout))

;; Server emulating an aggressive keep-alive closer (the z.ai profile): the
;; FIRST accepted connection serves exactly one request and is then
;; server-closed while idle — but via a half-close (output closed, input held
;; ~3 s) so the pooled client's next write lands in the dead socket without
;; an RST and its status-line read deterministically sees the zero-byte EOF
;; (the exact live BUG-0022 signature). Every LATER connection serves normal
;; keep-alive requests.
(define (make-stale-after-first-server)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ([first-conn? #t])
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (cond
                    [first-conn?
                     (drain-request! cin)
                     (serve-content-length-ok! cout)
                     ;; FIN while the entry sits idle in the pool. Keep the input
                     ;; side open briefly so the client's follow-up write into the
                     ;; dead socket yields a clean read-side EOF, not a reset.
                     (close-output-port cout)
                     (thread (lambda ()
                               (sleep 3)
                               (with-handlers ([exn:fail? void])
                                 (close-input-port cin))))
                     (accept-loop #f)]
                    [else
                     (let serve ([n 0])
                       (when (< n 8)
                         (drain-request! cin)
                         (serve-content-length-ok! cout)
                         (serve (add1 n))))
                     (with-handlers ([exn:fail? void])
                       (close-input-port cin)
                       (close-output-port cout))
                     (when (unbox alive?)
                       (accept-loop #f))]))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "BUG-0022 W1B: stale reused entry transparently retried exactly once"
  (define-values (pno alive? cust close!) (make-stale-after-first-server))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (get-via e1) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e1) ; checked in idle; server closes it right away
     ;; HIT on the now server-closed socket — handed out verbatim.
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool)) 1)
     ;; The request write goes into the dead socket; the status
     ;; read sees EOF with zero response bytes. This call must
     ;; NOT raise: the pool faults the dead socket, dials a
     ;; fresh connection and replays the identical request once.
     (check-equal? (get-via e2)
                   '("HTTP/1.1 200 OK" "ok")
                   "stale keep-alive reuse is transparent to the caller")
     (define stats (pool-stats-for pool))
     (check-equal? (pool-stats-stale-reuse-retries stats) 1 "exactly one stale-reuse retry recorded")
     ;; The entry handle was spliced onto the fresh socket, so
     ;; releasing it checks in a LIVE connection — nothing was
     ;; fault-closed and the retry itself was invisible.
     (check-equal? (pool-stats-fault-closes stats)
                   0
                   "transparent retry faulted nothing the caller owns")
     (pool-release! pool e2)
     (check-equal? (pool-stats-fault-closes (pool-stats-for pool)) 0)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

;; v1.02.00 W2 perf: a server that accepts a request and never answers. The
;; ports stay open so only the client-side head deadline can end the exchange.
(define (make-silent-head-server)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (drain-request! cin)
                  (sleep 5)
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "v1.02.00 W2 perf: one head deadline bounds a silent response head"
  (define-values (pno alive? cust close!) (make-silent-head-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e (pool-acquire! pool "127.0.0.1" pno #f))
                  (define request-cust (make-custodian))
                  (define start (current-inexact-milliseconds))
                  (define msg
                    (with-handlers ([exn:fail:network? exn-message])
                      (parameterize ([current-custodian request-cust])
                        (let-values ([(_status _headers _body)
                                      (pool-send-request! e "/" #:method "GET" #:head-timeout 0.2)])
                          #f))))
                  (define elapsed (- (current-inexact-milliseconds) start))
                  (check-true (and (string? msg) (string-contains? msg "no response status line")))
                  (check-true (< elapsed 2000) "head deadline must bound the wait")
                  (check-equal? (pool-stats-stale-reuse-retries (pool-stats-for pool))
                                0
                                "a head timeout is never replayed as stale reuse")
                  (check-equal? (custodian-managed-list request-cust (current-custodian))
                                '()
                                "head worker and worker custodian must not survive timeout")
                  (check-false (pooled-connection-reusable? e)
                               "timed-out pooled entry is marked single-use")
                  (pool-release! pool e #:outcome 'fault)
                  (check-true (pooled-connection-released? e))
                  (check-true (port-closed? (pooled-connection-in e))
                              "timed-out socket must be closed on fault release")
                  (check-equal? (pool-stats-fault-closes (pool-stats-for pool))
                                1
                                "timed-out entry is counted as a fault close")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

(define (start-silent-head-request! e request-cust)
  (parameterize ([current-custodian request-cust])
    (thread (lambda ()
              (with-handlers ([exn:fail? void])
                (define-values (_status _headers _body)
                  (pool-send-request! e "/" #:method "GET" #:head-timeout 5))
                (void))))))

(test-case "v1.02.00 W2 perf: cancellation terminates the head worker"
  (define-values (pno alive? cust close!) (make-silent-head-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e (pool-acquire! pool "127.0.0.1" pno #f))
                  (define request-cust (make-custodian))
                  (define requester (start-silent-head-request! e request-cust))
                  (sleep 0.1)
                  (custodian-shutdown-all request-cust)
                  (check-true (and (sync/timeout 1 (thread-dead-evt requester)) #t)
                              "cancelled requester thread must terminate")
                  (check-equal? (custodian-managed-list request-cust (current-custodian))
                                '()
                                "cancelled head worker must not survive request shutdown")
                  (pool-release! pool e #:outcome 'fault)
                  (check-true (port-closed? (pooled-connection-in e))
                              "cancelled socket must be closed on fault release")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; Server that drains each request head and closes the connection WITHOUT
;; answering — cleanly (no unread data ⇒ FIN, not RST), so the client's
;; status-line read deterministically sees a zero-byte EOF.
(define (make-silent-close-server)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (drain-request! cin)
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "BUG-0022 W1B: fresh first-use failure is NOT transparently retried"
  (define-values (pno alive? cust close!) (make-silent-close-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  ;; Freshly dialed (miss): a zero-byte status-line failure is
                  ;; a genuine server-side problem and MUST stay surfaced.
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-misses (pool-stats-for pool)) 1)
                  (define msg (box #f))
                  (with-handlers ([exn:fail:network? (lambda (e) (set-box! msg (exn-message e)))])
                    (void (get-via e1)))
                  (check-pred string? (unbox msg) "fresh-connection failure surfaced")
                  (check-true (string-contains? (unbox msg) "no response status line from peer"))
                  (check-equal? (pool-stats-stale-reuse-retries (pool-stats-for pool))
                                0
                                "fresh first-use failure never consumes the stale retry")
                  (pool-release! pool e1 #:outcome 'fault)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; Server whose SECOND request on each connection gets a PARTIAL status line
;; ("HTTP/1.1 20", no CRLF) followed by a clean close: the client receives
;; response bytes, so the failure is past the status-line read and must NOT
;; be transparently retried — retrying could duplicate a processed request.
(define (make-partial-status-server)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (drain-request! cin)
                  (serve-content-length-ok! cout) ; request 1: clean keep-alive
                  (drain-request! cin) ; request 2 on the reused conn
                  (display "HTTP/1.1 20" cout) ; partial status line, no CRLF
                  (flush-output cout)
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "BUG-0022 W1B: failure after partial response bytes is NOT retried"
  (define-values (pno alive? cust close!) (make-partial-status-server))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (get-via e1) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e1)
                  ;; HIT → reused entry, but the server answers the second
                  ;; request with a truncated head: bytes WERE received, so
                  ;; this is a surfaced mid-response failure, not a stale
                  ;; keep-alive.
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-hits (pool-stats-for pool)) 1)
                  (define msg (box #f))
                  (with-handlers ([exn:fail:network? (lambda (e) (set-box! msg (exn-message e)))])
                    (void (get-via e2)))
                  (check-pred string? (unbox msg) "partial-response failure surfaced")
                  (check-true (string-contains? (unbox msg) "peer closed during response headers"))
                  (check-equal? (pool-stats-stale-reuse-retries (pool-stats-for pool))
                                0
                                "post-byte failures never trigger the transparent retry")
                  (pool-release! pool e2 #:outcome 'fault)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

(test-case "BUG-0022 W1B: per-host idle-TTL override beats the global TTL"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind void
                (lambda ()
                  ;; Global TTL 30 s, but 127.0.0.1 pinned to 1 s (the
                  ;; api.z.ai profile); a non-positive override is dropped
                  ;; during normalization and must not poison the map.
                  (define pool
                    (make-conn-pool #:idle-ttl-secs 30
                                    #:max-per-host 4
                                    #:host-idle-ttl (hasheq "127.0.0.1" 1 "bad.example" 0)))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (mark-pool-reusable! e1)
                  (pool-release! pool e1)
                  (sleep 1.3)
                  (check-equal? (pool-evict-idle! pool)
                                1
                                "per-host override (1 s) evicts despite the 30 s global TTL")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

(test-case "wire-connection-pool!: networking.pool.host-idle-ttl installs overrides"
  (define-values (pno alive? cust close!) (make-test-server))
  (dynamic-wind
   void
   (lambda ()
     (define s
       (q-settings
        (hash)
        (hash)
        (hasheq
         'networking
         (hasheq 'pool
                 (hasheq 'enabled #t 'idle-ttl-secs 30 'host-idle-ttl (hasheq "127.0.0.1" 1))))))
     (wire-connection-pool! s)
     (define pool (current-conn-pool))
     (check-pred conn-pool? pool)
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (mark-pool-reusable! e1)
     (pool-release! pool e1)
     (sleep 1.3)
     (check-equal? (pool-evict-idle! pool) 1 "wired host override pins 127.0.0.1 to a 1 s idle TTL")
     (pool-shutdown! pool)
     (current-conn-pool #f))
   (lambda () (stop-test-server! alive? cust close!))))

;; ---- Audit-Fixture #10064 (PROV-F01): abandon-safety -----------------------
;;
;; A Content-Length response head used to mark its connection reusable at
;; head-parse time — BEFORE the consumer drained the declared body. An
;; abandoned body (stream error, timeout, peer-close, cancellation) then
;; checked the socket back in still holding unconsumed response bytes, and
;; the next acquire parsed that garbage as its status line. Reusability is
;; now decided by make-content-length-input-port: reusable only after the
;; declared length is drained; peer EOF before the declared length faults
;; the entry; abandonment leaves the box unset so release discards.

;; Raw scripted peer: for each accepted connection runs (handler cin cout)
;; then closes. Same bind-retry/custodian pattern as make-test-server.
(define (make-raw-server handler)
  (define-values (port-no l)
    (let retry ()
      (define candidate (+ 20000 (random 40000)))
      (with-handlers ([exn:fail:network? (lambda (_e) (retry))])
        (values candidate (tcp-listen candidate 16 #f "127.0.0.1")))))
  (define alive? (box #t))
  (define srv-cust (make-custodian))
  (parameterize ([current-custodian srv-cust])
    (thread (lambda ()
              (let accept-loop ()
                (with-handlers ([exn:fail? void])
                  (define-values (cin cout) (tcp-accept l))
                  (with-handlers ([exn:fail? void])
                    (handler cin cout))
                  (with-handlers ([exn:fail? void])
                    (close-input-port cin)
                    (close-output-port cout))
                  (when (unbox alive?)
                    (accept-loop)))))))
  (values port-no alive? srv-cust (lambda () (tcp-close l))))

(test-case "#10064: abandoned Content-Length body is never reused"
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       ;; Request 1: declares 16 body bytes; the fixture consumer will read
                       ;; only 5 and abandon the rest.
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 16\r\n\r\nPARTIAL-BODY-123" cout)
                       (flush-output cout)
                       ;; Request 2: only ever reached over a FRESH (discarded-then-redialed)
                       ;; connection or an unsafe baseline reuse.
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout))))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define-values (st hs body) (pool-send-request! e1 "/"))
                  (check-equal? st "HTTP/1.1 200 OK")
                  ;; Consume PART of the declared body with an EXACT-count
                  ;; read (bulk consumers like read-string may over-read into
                  ;; an internal buffer and drop the rest — a consumer-side
                  ;; hazard, not a pool-state change), then abandon.
                  (define probe (make-bytes 5))
                  (check-equal? (read-bytes! probe body 0 5) 5)
                  (check-equal? (subbytes probe 0 5) #"PARTI")
                  (pool-release! pool e1)
                  ;; The abandoned connection must be discarded, not checked in.
                  (check-equal? (pool-stats-hits (pool-stats-for pool))
                                0
                                "abandoned body must not check the connection in")
                  ;; The next acquire exchanges cleanly (fresh dial after discard).
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: peer EOF before the declared length faults the entry"
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (drain-request! cin)
                       ;; Declares 16, sends 8, closes: short body.
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 16\r\n\r\nHALF-WAY" cout)
                       (flush-output cout)
                       (close-output-port cout))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define-values (st hs body) (pool-send-request! e1 "/"))
     (check-equal? st "HTTP/1.1 200 OK")
     ;; Drain the 8 delivered bytes, then hit the premature EOF: the
     ;; wrapper faults the entry (reusable box unset).
     (define probe (make-bytes 8))
     (check-equal? (read-bytes! probe body 0 8) 8)
     (check-equal? (subbytes probe 0 8) #"HALF-WAY")
     (check-true (eof-object? (read-char body)))
     (pool-release! pool e1)
     (define stats (pool-stats-for pool))
     ;; Release carries the default outcome, so the short body surfaces as
     ;; a non-reusable eviction, never a check-in.
     (check-equal? (pool-stats-evictions stats) 1 "short body must evict the entry")
     (check-equal? (pool-stats-hits stats) 0 "short-body entry must never be handed out again")
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: fully consumed body checks in for healthy reuse (control)"
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define-values (st hs body) (pool-send-request! e1 "/"))
     ;; Drain the FULL declared body: exactly 2 bytes + EOF.
     (check-equal? (port->string body) "ok")
     (pool-release! pool e1)
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool)) 1 "fully consumed body must stay reusable")
     (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e2)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: abandoned chunked body is never reused (chunked-path control)"
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (drain-request! cin)
                       ;; First chunk only; the terminating 0-chunk never arrives.
                       (display "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nHello\r\n"
                                cout)
                       (flush-output cout))))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define-values (st hs body) (pool-send-request! e1 "/"))
                  (check-equal? (read-string 5 body) "Hello")
                  ;; Abandon mid-stream: the chunked wrapper never saw the
                  ;; terminating 0-chunk, so the entry must not check in.
                  (pool-release! pool e1)
                  (check-equal? (pool-stats-hits (pool-stats-for pool))
                                0
                                "abandoned chunked body must not check the connection in")
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: abandonment on a REUSED entry must not check it back in"
  ;; The reuse-generation hole: pool-release! checks entries in with
  ;; reusable?-box #t, so an abandoned body on the SECOND exchange would
  ;; have re-checked in an unsafe socket had the flag not been cleared
  ;; per exchange (review F2).
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       ;; Exchange 1: clean CL:2 body → healthy check-in.
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout)
                       ;; Exchange 2 (on the REUSED entry): CL:6 body, the
                       ;; consumer abandons after 1 byte.
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 7\r\n\r\nabandon" cout)
                       (flush-output cout)
                       ;; Exchange 3 (fresh dial after the discard): parses
                       ;; cleanly.
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define-values (st hs body) (pool-send-request! e1 "/"))
     (define probe (make-bytes 2))
     (check-equal? (read-bytes! probe body 0 2) 2)
     (check-true (eof-object? (read-char body)))
     (pool-release! pool e1)
     ;; Reuse generation: hit, then abandon the CL body.
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool)) 1 "healthy first exchange must be reused")
     (define-values (st2 hs2 body2) (pool-send-request! e2 "/"))
     (check-equal? st2 "HTTP/1.1 200 OK")
     ;; The production abandonment shape: the consumer stops reading the
     ;; response port entirely (exception, timeout, cancellation
     ;; mid-stream) — zero further body reads after the send.
     (pool-release! pool e2)
     ;; The reused entry's abandoned body must NOT check in.
     (check-equal? (pool-stats-hits (pool-stats-for pool))
                   1
                   "reused-entry abandonment must not re-check in")
     (check-equal? (pool-stats-evictions (pool-stats-for pool))
                   1
                   "the abandoned reused entry must be discarded")
     (define e3 (pool-acquire! pool "127.0.0.1" pno #f))
     ;; A tolerant scripted peer absorbs leftover bytes server-side, so the
     ;; follow-up exchange alone cannot detect an unsafe check-in — the hit
     ;; counter is the discriminator.
     (check-equal? (pool-stats-hits (pool-stats-for pool))
                   1
                   "third acquire must be a fresh dial, not a hit")
     (check-equal? (get-via e3) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e3)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: large Content-Length body drains cleanly via bulk reader"
  ;; Review F1: read! must clamp its read end to the caller's buffer —
  ;; bulk readers pass 4096-byte dests and bodies exceed that routinely.
  (define big-body (make-bytes 5000 (char->integer #\a)))
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 5000\r\n\r\n" cout)
                       (write-bytes big-body cout)
                       (flush-output cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                       (flush-output cout))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define-values (st hs body) (pool-send-request! e1 "/"))
     (check-equal? st "HTTP/1.1 200 OK")
     (check-equal? (port->string body) (make-string 5000 #\a) "5000-byte body round-trips")
     (pool-release! pool e1)
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool))
                   1
                   "fully drained large body must stay reusable")
     (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e2)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10064: empty Content-Length body stays reusable (control)"
  ;; Review F3: remaining=0 must count as fully delivered at construction.
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n" cout)
                       (flush-output cout)
                       (drain-request! cin)
                       (display "HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n" cout)
                       (flush-output cout))))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (define-values (st hs body) (pool-send-request! e1 "/"))
                  (check-equal? st "HTTP/1.1 204 No Content")
                  (check-equal? (port->string body) "")
                  (pool-release! pool e1)
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-hits (pool-stats-for pool))
                                1
                                "empty body must count as fully delivered")
                  (pool-release! pool e2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- Audit-Fixture #10102 (PROV-F01 R1/N1) ---------------------------------
;;
;; R1: an ABNORMAL adapter outcome after the response body was fully drained
;; off the wire must NOT check the connection back in — the next acquire is
;; a REACQUISITION (fresh dial, miss), never a reuse (hit). The pool already
;; exposes the seam (pool-release! #:outcome 'fault), but the adapter's
;; cleanup released EVERY outcome as 'ok, so a fully drained HTTP-error
;; response was handed out again.
;;
;; N1: Content-Length must be UNAMBIGUOUS framing. Numeric-prefix garbage
;; ("12abc" — the old prefix regexp silently matched "12") and CONFLICTING
;; duplicate Content-Length headers are rejected as ambiguous framing:
;; pool-send-request! raises, the entry is faulted, and the fresh peer after
;; the discard runs its OWN script step. Identical duplicates dedupe
;; (RFC 7230 §3.3.3); CL: 0 and chunked controls stay healthy.

;; Per-connection scripted server for #10102. conn->responder maps the
;; 0-based connection ordinal to an (output-port -> void) response writer;
;; every request on one connection gets that connection's response
;; (keep-alive serve loop). A discarded-then-redialed FRESH peer therefore
;; starts at its own script step instead of inheriting the dead connection's
;; script position (the #10064 raw-server scripts are per-connection
;; sequential and cannot express this).
(define (make-scripted-server conn->responder)
  (define conn-count (box -1))
  (make-raw-server (lambda (cin cout)
                     ;; Handler invocations are serialized by make-raw-server's accept loop,
                     ;; so the box update needs no synchronization.
                     (set-box! conn-count (add1 (unbox conn-count)))
                     (define respond! (conn->responder (unbox conn-count)))
                     (let loop ()
                       (define req-line (read-line cin 'return-linefeed))
                       (unless (eof-object? req-line)
                         (define req-cl
                           (let hdr-loop ([len 0])
                             (define hdr (read-line cin 'return-linefeed))
                             (cond
                               [(or (eof-object? hdr) (equal? hdr "")) len]
                               [else
                                (define m
                                  (regexp-match #rx"(?i:^content-length:[ \t]*([0-9]+)[ \t]*$)" hdr))
                                (hdr-loop (if m
                                              (string->number (cadr m))
                                              len))])))
                         ;; Drain the request body off the wire so a follow-up request on the
                         ;; same keep-alive connection starts at a clean boundary.
                         (when (and (real? req-cl) (positive? req-cl))
                           (read-bytes req-cl cin))
                         (respond! cout)
                         (flush-output cout)
                         (loop))))))

(define r1-error-body "{\"error\":{\"message\":\"boom\"}}")

(define r1-sse-body
  "data: {\"id\":\"c1\",\"choices\":[{\"delta\":{\"content\":\"Hi\"}}]}\n\ndata: [DONE]\n")

(test-case "#10102 R1: abnormal outcome after complete drainage is reacquired, not reused"
  (define-values (pno alive? cust close!)
    (make-scripted-server
     (lambda (_n)
       (lambda (cout)
         ;; HTTP 500 with a COMPLETE Content-Length error body: the adapter
         ;; drains it fully (wire clean) and then fails the exchange on the
         ;; status check — the abnormal outcome after complete drainage.
         (fprintf cout
                  "HTTP/1.1 500 Internal Server Error\r\nContent-Length: ~a\r\n\r\n~a"
                  (string-length r1-error-body)
                  r1-error-body)))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define provider
       (make-openai-compatible-provider (hash 'api-key
                                              "test-key"
                                              'base-url
                                              (format "http://127.0.0.1:~a/v1" pno)
                                              'model
                                              "test-model")))
     (define msg (box #f))
     (parameterize ([current-conn-pool pool])
       (with-handlers ([exn:fail? (lambda (e) (set-box! msg (exn-message e)))])
         (void (provider-stream provider (make-model-request '() '() (hash))))))
     (check-pred string? (unbox msg) "the HTTP 500 exchange must surface an error")
     (check-true (and (string? (unbox msg)) (string-contains? (unbox msg) "500")))
     ;; The error body was drained completely (wire clean), but the adapter
     ;; outcome was ABNORMAL: the pool must have DISCARDED the entry. The
     ;; next acquire is a REACQUISITION (miss), never a reuse (hit).
     (define e (pool-acquire! pool "127.0.0.1" pno #f))
     (define stats (pool-stats-for pool))
     (check-equal? (pool-stats-hits stats) 0 "abnormal drained outcome must not be reused")
     (check-equal? (pool-stats-misses stats) 2 "the replacement connection is a fresh reacquisition")
     (pool-release! pool e #:outcome 'fault)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10102 R1 control: healthy wire-drained SSE stream is still reused"
  (define-values (pno alive? cust close!)
    (make-scripted-server (lambda (_n)
                            (lambda (cout)
                              ;; The SSE body ends exactly at the [DONE] line's newline, so the
                              ;; declared Content-Length is fully off the wire the moment the
                              ;; stream terminates normally.
                              (fprintf cout
                                       "HTTP/1.1 200 OK\r\nContent-Length: ~a\r\n\r\n~a"
                                       (string-length r1-sse-body)
                                       r1-sse-body)))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define provider
       (make-openai-compatible-provider (hash 'api-key
                                              "test-key"
                                              'base-url
                                              (format "http://127.0.0.1:~a/v1" pno)
                                              'model
                                              "test-model")))
     (parameterize ([current-conn-pool pool])
       (define gen (provider-stream provider (make-model-request '() '() (hash))))
       (check-equal? (stream-chunk-delta-text (gen)) "Hi")
       (check-false (gen) "[DONE] terminates the stream; cleanup releases the entry"))
     ;; Normal outcome + fully drained wire ⇒ the connection checks in and
     ;; the next acquire is a HIT (healthy reuse preserved).
     (define e (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool)) 1 "healthy drained stream stays reusable")
     (pool-release! pool e)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

;; Shared reject-fixture flow for the N1 ambiguous-framing cases: connection
;; 0 answers with the given raw response (head + body bytes), every fresh
;; peer after the discard answers a clean Content-Length: 2 exchange.
(define (check-ambiguous-cl-rejected! case-name conn0-response)
  (define-values (pno alive? cust close!)
    (make-scripted-server (lambda (n)
                            (lambda (cout)
                              (if (zero? n)
                                  (display conn0-response cout)
                                  (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout))))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (define msg (box #f))
     (with-handlers ([exn:fail:network? (lambda (e) (set-box! msg (exn-message e)))])
       (pool-send-request! e1 "/"))
     (check-pred string? (unbox msg) (format "~a must be rejected as ambiguous framing" case-name))
     (check-true (and (string? (unbox msg)) (string-contains? (unbox msg) "ambiguous framing")))
     (pool-release! pool e1 #:outcome 'fault)
     ;; Correct incompatible fresh-peer script handling: the redialed peer
     ;; starts at its OWN script step and exchanges cleanly.
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (pool-stats-hits (pool-stats-for pool))
                   0
                   "rejected ambiguous framing never checks the connection in")
     (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e2)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))

(test-case "#10102 N1: numeric-prefix garbage Content-Length is rejected as ambiguous framing"
  ;; "12abc" matched the old prefix regexp as 12 — a guessed boundary.
  (check-ambiguous-cl-rejected! "numeric-prefix garbage Content-Length: 12abc"
                                "HTTP/1.1 200 OK\r\nContent-Length: 12abc\r\n\r\nHelloWorld12"))

(test-case "#10102 N1: conflicting duplicate Content-Length headers are rejected"
  (check-ambiguous-cl-rejected!
   "conflicting Content-Length: 5 / 7"
   "HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Length: 7\r\n\r\nabcdefg"))

(test-case "#10102 N1: non-numeric garbage Content-Length is rejected"
  ;; Previously this silently degraded to EOF-delimited single-use instead
  ;; of being rejected outright; ambiguous framing must raise.
  (check-ambiguous-cl-rejected! "non-numeric Content-Length: abc"
                                "HTTP/1.1 200 OK\r\nContent-Length: abc\r\n\r\nabc"))

(test-case "#10102 N1 control: identical duplicate Content-Length dedupes and stays reusable"
  (define-values (pno alive? cust close!)
    (make-scripted-server
     (lambda (_n)
       (lambda (cout)
         (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nContent-Length: 2\r\n\r\nok" cout)))))
  (dynamic-wind void
                (lambda ()
                  (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
                  (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (get-via e1) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e1)
                  (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
                  (check-equal? (pool-stats-hits (pool-stats-for pool))
                                1
                                "identical duplicates keep deterministic framing and stay reusable")
                  (check-equal? (get-via e2) '("HTTP/1.1 200 OK" "ok"))
                  (pool-release! pool e2)
                  (pool-shutdown! pool))
                (lambda () (stop-test-server! alive? cust close!))))

;; ---- v1.02.00 W2: built-in http-conn, no implicit replay -------------------
;;
;; The pool now opens plain/TLS sockets through net/http-client's http-conn.
;; Its automatic reconnection is explicitly disabled: once a pooled
;; connection dies, q must surface a fault rather than let net/http-client
;; silently reopen it and resend an already-dispatched provider request.
(test-case "v1.02.00 W2: pooled http-conn has auto-reconnect off and never silently replays"
  (define requests (box 0))
  (define-values (pno alive? cust close!)
    (make-raw-server (lambda (cin cout)
                       (let loop ()
                         (define req-line (read-line cin 'return-linefeed))
                         (unless (eof-object? req-line)
                           (set-box! requests (add1 (unbox requests)))
                           (drain-request! cin)
                           (display "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" cout)
                           (flush-output cout)
                           (loop))))))
  (dynamic-wind
   void
   (lambda ()
     (define pool (make-conn-pool #:idle-ttl-secs 30 #:max-per-host 4))
     (define e1 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-equal? (get-via e1) '("HTTP/1.1 200 OK" "ok"))
     (pool-release! pool e1)
     ;; Entry field 11 is the http-conn; http-conn field 6 is the
     ;; auto-reconnect? flag. Both layouts are stable across 8.10/9.3.
     (define hc (unsafe-struct-ref e1 11))
     (check-true (http-conn? hc) "pool entries are backed by built-in http-conn")
     (check-false (unsafe-struct-ref hc 6) "http-conn auto-reconnect must stay #f")
     ;; Simulate a dead checked-in socket: closing the http-conn closes both
     ;; ports. Reacquire is still a pool HIT, but the send must fault without
     ;; ever reaching the server.
     (http-conn-close! hc)
     (define e2 (pool-acquire! pool "127.0.0.1" pno #f))
     (check-eq? (unsafe-struct-ref e2 11) hc "dead http-conn is reacquired before the send faults")
     (check-exn exn:fail? (lambda () (pool-send-request! e2 "/")))
     (check-equal? (unbox requests) 1 "no silent http-conn replay/reconnect")
     (pool-release! pool e2 #:outcome 'fault)
     (pool-shutdown! pool))
   (lambda () (stop-test-server! alive? cust close!))))
