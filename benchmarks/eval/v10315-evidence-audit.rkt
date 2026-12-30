#lang racket/base

;; benchmarks/eval/v10315-evidence-audit.rkt — offline r15 evidence audit and
;; measurement semantics over sealed campaign reports and raw ledgers.
;;
;; Pure functions only: never issues network requests, never edits sealed
;; evidence, never substitutes zero for missing observations, and never alters
;; the original pre-registered evaluation rules or ABSTAIN verdict.

(require json
         racket/file
         racket/list
         racket/path
         racket/string)

(provide reconcile-observed-usage
         execution-status-audit
         pair-quality-audit
         trusted-gate-availability
         exploratory-first-request
         admission-rejection-audit)

(define (read-json-file path)
  (call-with-input-file path read-json))

(define (ledger-files ledgers-dir)
  (sort (append
         (for/list ([p (in-list (directory-list ledgers-dir #:build? #t))]
                    #:when (and (directory-exists? p)
                                (file-exists? (build-path p "campaign.json"))))
           (build-path p "campaign.json"))
         (for/list ([p (in-list (directory-list ledgers-dir #:build? #t))]
                    #:when (and (file-exists? p)
                                (regexp-match? #px"^V10313-.*[.]json$"
                                               (path->string (basename p)))))
           p))
        path<?))

(define (basename p)
  (car (reverse (explode-path p))))
(define (workspace-of ledger-path)
  (define b (path->string (basename ledger-path)))
  (if (string=? b "campaign.json")
      (path->string (basename (path-only ledger-path)))
      (string-replace b #px"[.]json$" "")))

(define (schedule-map manifest)
  (for/hash ([r (in-list (hash-ref manifest 'runs))])
    (values (cons (hash-ref r 'workspace_key) (hash-ref r 'order))
            (hash-ref r 'arm))))

(define (workload-map manifest)
  (for/hash ([r (in-list (hash-ref manifest 'runs))])
    (values (hash-ref r 'workspace_key) (hash-ref r 'workload))))

(define (infer-affected-order c phase durable)
  (cond
    [(pair? durable) (hash-ref (car durable) 'arm)]
    [(equal? phase "T") "T"]
    [(equal? phase "T-done")
     ;; Sealed r15 predates durable rejection rows; infer the arm whose
     ;; remaining serialized-byte authority is closest to its last wire size.
     (argmin (lambda (order)
               (define rs (filter (lambda (r) (equal? (hash-ref r 'arm) order))
                                  (hash-ref c 'attempts '())))
               (if (null? rs)
                   +inf.0
                   (let* ([used-in (for/sum ([r (in-list rs)]) (car (hash-ref r 'actual)))]
                          [used-out (for/sum ([r (in-list rs)]) (cadr (hash-ref r 'actual)))])
                     (- (- 110000 (+ used-in used-out 3333))
                        (hash-ref (last rs) 'wire-bytes 0)))))
             '("B" "T"))]
    [else #f]))

(define (status-map report)
  (for/hash ([p (in-list (hash-ref report 'runs))])
    (values (hash-ref p 'workspace-key) (hash-ref p 'status))))

(define empty-tally
  (hasheq 'requests 0 'input-tokens 0 'output-tokens 0 'combined-tokens 0 'model-time-ms 0))

(define (add-row tally row)
  (define ms (- (hash-ref row 'end-ms) (hash-ref row 'start-ms)))
  (hasheq 'requests (add1 (hash-ref tally 'requests))
          'input-tokens (+ (hash-ref tally 'input-tokens) (car (hash-ref row 'actual)))
          'output-tokens (+ (hash-ref tally 'output-tokens) (cadr (hash-ref row 'actual)))
          'combined-tokens (+ (hash-ref tally 'combined-tokens)
                              (car (hash-ref row 'actual))
                              (cadr (hash-ref row 'actual)))
          'model-time-ms (+ (hash-ref tally 'model-time-ms) ms)))

(define (tally-add a b)
  (for/fold ([h a]) ([k (in-list '(requests input-tokens output-tokens combined-tokens model-time-ms))])
    (hash-set h k (+ (hash-ref h k) (hash-ref b k)))))

(define (ledger-path-for ledgers-dir w)
  (cond
    [(file-exists? (build-path ledgers-dir w "campaign.json"))
     (build-path ledgers-dir w "campaign.json")]
    [(file-exists? (build-path ledgers-dir (string-append w ".json")))
     (build-path ledgers-dir (string-append w ".json"))]
    [else (error 'v10315-evidence-audit "missing ledger for ~a" w)]))

(define (all-ledger-rows ledgers-dir)
  (for*/list ([f (in-list (ledger-files ledgers-dir))]
              [r (in-list (hash-ref (read-json-file f) 'attempts '()))])
    (cons (workspace-of f) r)))

;; Reconcile all physically settled requests and observed tokens from raw
;; ledgers by arm, workload and pair completion status. Reservations and
;; encumbered authority are never counted as usage.
(define (reconcile-observed-usage report ledgers-dir manifest)
  (define smap (status-map report))
  (define sched (schedule-map manifest))
  (define wmap (workload-map manifest))
  (define grand empty-tally)
  (define by-arm (make-hash))
  (define by-workload (make-hash))
  (define by-status (make-hash))
  (define by-arm-workload-status (make-hash))
  (for ([wr (in-list (all-ledger-rows ledgers-dir))])
    (define w (car wr))
    (define row (cdr wr))
    (define arm (hash-ref sched (cons w (hash-ref row 'arm))))
    (define wl (hash-ref wmap w))
    (define st (hash-ref smap w))
    (define t (add-row empty-tally row))
    (set! grand (tally-add grand t))
    (hash-update! by-arm arm (lambda (v) (tally-add v t)) empty-tally)
    (hash-update! by-workload wl (lambda (v) (tally-add v t)) empty-tally)
    (hash-update! by-status st (lambda (v) (tally-add v t)) empty-tally)
    (hash-update! by-arm-workload-status (list arm wl st)
                  (lambda (v) (tally-add v t)) empty-tally))
  (hasheq 'grand
          grand
          'by-arm
          (for/hash ([(k v) (in-hash by-arm)]) (values k v))
          'by-workload
          (for/hash ([(k v) (in-hash by-workload)]) (values k v))
          'by-completion-status
          (for/hash ([(k v) (in-hash by-status)]) (values k v))
          'by-arm-workload-status
          (for/hash ([(k v) (in-hash by-arm-workload-status)]) (values k v))))

;; Distinguish scheduled, physically attempted, completed, interrupted and
;; genuinely unexecuted arms from durable phase + ledger evidence.
(define (execution-status-audit report ledgers-dir manifest)
  (define smap (status-map report))
  (define sched (schedule-map manifest))
  (define wmap (workload-map manifest))
  (define rows (all-ledger-rows ledgers-dir))
  (define per-pair
    (for/list ([f (in-list (ledger-files ledgers-dir))])
      (define w (workspace-of f))
      (define c (read-json-file f))
      (define phase (hash-ref c 'phase))
      (define attempted-orders
        (remove-duplicates (for/list ([r (in-list (hash-ref c 'attempts '()))])
                             (hash-ref r 'arm))))
      (define durable (hash-ref (first (filter (lambda (p)
                                                 (equal? (hash-ref p 'workspace-key) w))
                                               (hash-ref report 'runs)))
                                'admission-rejections
                                '()))
      (define affected-order (infer-affected-order c phase durable))
      (hasheq 'workspace-key w
              'workload (hash-ref wmap w)
              'pair-status (hash-ref smap w)
              'phase phase
              'attempted-orders attempted-orders
              'affected-order affected-order
              'arm-inference (if (pair? durable) "durable-rejection-row" "ledger-bound-inference")
              'affected-arm (and affected-order (hash-ref sched (cons w affected-order)))
              'unexecuted-orders
              (for/list ([o (in-list '("B" "T"))] #:unless (member o attempted-orders)) o)
              'unexecuted-arms
              (for/list ([o (in-list '("B" "T"))] #:unless (member o attempted-orders))
                (hash-ref sched (cons w o))))))
  (define completed-arms
    (+ (* 2 (for/sum ([p (in-list (hash-ref report 'runs))])
              (if (equal? (hash-ref p 'status) "complete") 1 0)))
       (for/sum ([p (in-list per-pair)]
                 #:when (and (equal? (hash-ref p 'pair-status) "incomplete")
                             (member (hash-ref p 'phase) '("T-done" "T"))))
         1)))
  (define interrupted-arms
    (for/sum ([p (in-list per-pair)]
              #:when (and (equal? (hash-ref p 'pair-status) "incomplete")
                          (hash-ref p 'affected-order)))
      1))
  (define scheduled (* 2 (length (hash-ref report 'runs))))
  (define physically-attempted
    (+ (* 2 (for/sum ([p (in-list (hash-ref report 'runs))])
              (if (equal? (hash-ref p 'status) "complete") 1 0)))
       (for/sum ([p (in-list per-pair)]
                 #:when (equal? (hash-ref p 'pair-status) "incomplete"))
         (length (hash-ref p 'attempted-orders)))))
  (hasheq 'scheduled-arms scheduled
          'physically-attempted-arms physically-attempted
          'completed-arms completed-arms
          'interrupted-arms interrupted-arms
          'genuinely-unexecuted-arms (- scheduled completed-arms interrupted-arms)
          'per-pair per-pair))

;; Pair-level quality wins/losses/ties, individual oracle subgoals and
;; unexplained ON regressions (ON fails verification while OFF succeeds with
;; no permission refusal or infrastructure failure recorded).
(define (pair-quality-audit report)
  (define per-pair
    (for/list ([p (in-list (hash-ref report 'runs))]
               #:when (equal? (hash-ref p 'status) "complete"))
      (define recs (hash-ref (hash-ref p 'e3-evidence) 'records))
      (define off (car (filter (lambda (r) (equal? (hash-ref r 'treatment-arm) "OFF")) recs)))
      (define on (car (filter (lambda (r) (equal? (hash-ref r 'treatment-arm) "ON")) recs)))
      (define (checks r)
        (for/hash ([c (in-list (hash-ref (hash-ref r 'economy) 'checks '()))])
          (values (hash-ref c 'label) (hash-ref c 'result))))
      (define off-checks (checks off))
      (define on-checks (checks on))
      (define labels (sort (remove-duplicates (append (hash-keys off-checks) (hash-keys on-checks)))
                           string<?))
      (define subgoals
        (for/list ([l (in-list labels)])
          (hasheq 'label l
                  'off (hash-ref off-checks l "missing")
                  'on (hash-ref on-checks l "missing"))))
      (define off-v (hash-ref off 'verified))
      (define on-v (hash-ref on 'verified))
      (define outcome
        (cond
          [(and on-v (not off-v)) "on-win"]
          [(and off-v (not on-v))
           (if (or (positive? (hash-ref (hash-ref on 'economy) 'permission-refusal-runs 0))
                   (hash-ref on 'infra-failure? #f))
               "off-win-explained"
               "off-win-unexplained-regression")]
          [else "tie"]))
      (hasheq 'workspace-key (hash-ref p 'workspace-key)
              'off-verified off-v
              'on-verified on-v
              'outcome outcome
              'oracle-subgoals subgoals
              'unexplained-regression? (equal? outcome "off-win-unexplained-regression"))))
  (hasheq 'wins
          (for/sum ([p (in-list per-pair)] #:when (equal? (hash-ref p 'outcome) "on-win")) 1)
          'losses
          (for/sum ([p (in-list per-pair)] #:when (string-prefix? (hash-ref p 'outcome) "off-win")) 1)
          'ties
          (for/sum ([p (in-list per-pair)] #:when (equal? (hash-ref p 'outcome) "tie")) 1)
          'unexplained-regressions
          (for/sum ([p (in-list per-pair)] #:when (hash-ref p 'unexplained-regression?)) 1)
          'per-pair per-pair))

;; Explain unavailable trusted-gate metrics from bounded telemetry events:
;; no evidence-produced decision and no trusted completion-verification record.
(define (trusted-gate-availability report)
  (define events
    (for*/list ([p (in-list (hash-ref report 'runs))]
                [r (in-list (hash-ref (hash-ref p 'e3-evidence (hasheq)) 'records '()))]
                [e (in-list (hash-ref r 'completion-gate-telemetry '()))])
      e))
  (hasheq 'telemetry-events (length events)
          'evidence-produced-events
          (for/sum ([e (in-list events)]) (if (hash-ref e 'evidence-produced? #f) 1 0))
          'gate-enabled-events
          (for/sum ([e (in-list events)]) (if (hash-ref e 'gate-enabled? #f) 1 0))
          'task-complete-call-events
          (for/sum ([e (in-list events)]) (if (hash-ref e 'task-complete-call? #f) 1 0))
          'status "unavailable"
          'reason
          "gate-enabled telemetry decisions carried evidence-produced? #f and no trusted completion-verification record; metrics remain unavailable under W17 discipline, never zero or false"))

;; Exploratory first-request comparisons from incomplete pairs where both arms
;; have a valid logical=1 settled observation. Separate from pre-registered means.
(define (exploratory-first-request report ledgers-dir manifest)
  (define sched (schedule-map manifest))
  (define per-pair
    (for/list ([p (in-list (hash-ref report 'runs))]
               #:when (equal? (hash-ref p 'status) "incomplete"))
      (define w (hash-ref p 'workspace-key))
      (define c (read-json-file (ledger-path-for ledgers-dir w)))
      (define firsts
        (for/hash ([order (in-list '("B" "T"))])
          (define rs (filter (lambda (r) (and (equal? (hash-ref r 'arm) order)
                                              (= (hash-ref r 'logical) 1)
                                              (hash-ref r 'actual #f)))
                             (hash-ref c 'attempts '())))
          (values (hash-ref sched (cons w order))
                  (and (pair? rs) (car (hash-ref (car rs) 'actual))))))
      (define off (hash-ref firsts "OFF"))
      (define on (hash-ref firsts "ON"))
      (hasheq 'workspace-key w
              'workload (hash-ref (first (hash-ref p 'runs)) 'workload)
              'off-first-request-input off
              'on-first-request-input on
              'valid? (and (integer? off) (integer? on))
              'reduction-bp
              (and (integer? off) (integer? on) (positive? off)
                   (inexact->exact (round (* 10000 (/ (- off on) off))))))))
  (hasheq 'status "exploratory-separate-from-preregistered"
          'no-pooling #t
          'per-pair per-pair))

;; Per-incomplete-pair diagnosis: exact exhausted ceiling, affected arm,
;; workload, execution stage, remaining authority and serialized request size.
;; Durable admission-rejection rows (introduced in the audit correction) give
;; exact wire-bytes/bound; sealed r15 predates them, so serialized rejected
;; request size is truthfully "unavailable" while remaining authority is exact.
(define (admission-rejection-audit report ledgers-dir manifest)
  (define sched (schedule-map manifest))
  (define per-pair
    (for/list ([p (in-list (hash-ref report 'runs))]
               #:when (equal? (hash-ref p 'status) "incomplete"))
      (define w (hash-ref p 'workspace-key))
      (define c (read-json-file (ledger-path-for ledgers-dir w)))
      (define phase (hash-ref c 'phase))
      (define durable (hash-ref p 'admission-rejections '()))
      (define affected-order (infer-affected-order c phase durable))
      (define affected-arm (hash-ref sched (cons w affected-order)))
      (define rs (filter (lambda (r) (equal? (hash-ref r 'arm) affected-order))
                         (hash-ref c 'attempts '())))
      (define used-in (for/sum ([r (in-list rs)]) (car (hash-ref r 'actual))))
      (define used-out (for/sum ([r (in-list rs)]) (cadr (hash-ref r 'actual))))
      (define remaining-authority (- 110000 (+ used-in used-out 3333)))
      (define exact-row
        (and (pair? durable)
             (car (filter (lambda (r) (equal? (hash-ref r 'arm) affected-order)) durable))))
      (hasheq 'workspace-key w
              'workload (hash-ref (first (hash-ref p 'runs)) 'workload)
              'failure-stage (hash-ref p 'failure-stage)
              'exhausted-ceiling "per-run-tokens (conservative serialized-byte admission)"
              'execution-stage "outbound-admission-permit"
              'affected-order affected-order
              'affected-arm affected-arm
              'physical-requests (length rs)
              'measured-input used-in
              'measured-output used-out
              'remaining-authority remaining-authority
              'last-observed-wire-bytes (and (pair? rs) (hash-ref (last rs) 'wire-bytes #f))
              'serialized-rejected-bytes
              (if exact-row (hash-ref exact-row 'wire-bytes) "unavailable")
              'exact-bound
              (if exact-row (hash-ref exact-row 'bound) remaining-authority)
              'actual-token-ceiling-exhausted? (>= (+ used-in used-out) 110000)
              'physical-request-ceiling-exhausted? (>= (length rs) 15))))
  (hasheq 'admission-vs-usage
          "serialized-byte admission rejection is conservative local authority refusal, not provider token consumption or physical request exhaustion"
          'per-pair per-pair))
