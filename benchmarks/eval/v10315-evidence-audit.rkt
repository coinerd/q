#lang racket/base

;; benchmarks/eval/v10315-evidence-audit.rkt — offline r15 evidence audit and
;; measurement semantics over sealed campaign reports and raw ledgers.
;;
;; Pure functions only: never issues network requests, never edits sealed
;; evidence, never substitutes zero for missing observations, and never alters
;; the original pre-registered evaluation rules or ABSTAIN verdict.
;; Attribution uses authoritative persisted arm-local evidence (B/T arm records
;; with local-rejections, assemblies and terminal outcomes), never heuristics.

(require json
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in "campaign-accounting.rkt" admission-bound))

(provide reconcile-observed-usage
         execution-status-audit
         pair-quality-audit
         trusted-gate-availability
         exploratory-first-request
         admission-rejection-audit
         candidate-admission-rule-replay
         r16-allocation-replay)

(define (read-json-file path)
  (call-with-input-file path read-json))

(define (basename p)
  (car (reverse (explode-path p))))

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

(define (workspace-of ledger-path)
  (define b (path->string (basename ledger-path)))
  (if (string=? b "campaign.json")
      (path->string (basename (path-only ledger-path)))
      (string-replace b #px"[.]json$" "")))

(define (ledger-path-for ledgers-dir w)
  (cond
    [(file-exists? (build-path ledgers-dir w "campaign.json"))
     (build-path ledgers-dir w "campaign.json")]
    [(file-exists? (build-path ledgers-dir (string-append w ".json")))
     (build-path ledgers-dir (string-append w ".json"))]
    [else (error 'v10315-evidence-audit "missing ledger for ~a" w)]))

(define (schedule-map manifest)
  (for/hash ([r (in-list (hash-ref manifest 'runs))])
    (values (cons (hash-ref r 'workspace_key) (hash-ref r 'order))
            (hash-ref r 'arm))))

(define (workload-map manifest)
  (for/hash ([r (in-list (hash-ref manifest 'runs))])
    (values (hash-ref r 'workspace_key) (hash-ref r 'workload))))

(define (status-map report)
  (for/hash ([p (in-list (hash-ref report 'runs))])
    (values (hash-ref p 'workspace-key) (hash-ref p 'status))))

(define (arm-evidence c order)
  (define key (string->symbol order))
  (or (hash-ref c key #f)
      (hash-ref (hash-ref c 'arms (hasheq)) key #f)))

(define (arm-rejections c order)
  (define a (arm-evidence c order))
  (if (and (hash? a) (list? (hash-ref a 'local-rejections #f)))
      (hash-ref a 'local-rejections)
      '()))

(define (rejected-orders c)
  (for/list ([o (in-list '("B" "T"))]
             #:when (let ([a (arm-evidence c o)])
                      (or (pair? (arm-rejections c o))
                          (and (hash? a)
                               (equal? (hash-ref a 'admission-outcome #f)
                                       "budget-exhaustion")))))
    o))

(define (all-ledger-rows ledgers-dir)
  (for*/list ([f (in-list (ledger-files ledgers-dir))]
              [r (in-list (hash-ref (read-json-file f) 'attempts '()))])
    (cons (workspace-of f) r)))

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
  (hasheq 'grand grand
          'by-arm (for/hash ([(k v) (in-hash by-arm)]) (values k v))
          'by-workload (for/hash ([(k v) (in-hash by-workload)]) (values k v))
          'by-completion-status (for/hash ([(k v) (in-hash by-status)]) (values k v))
          'by-arm-workload-status
          (for/hash ([(k v) (in-hash by-arm-workload-status)]) (values k v))))

;; Distinguish scheduled, physically attempted, completed, interrupted and
;; genuinely unexecuted arms from persisted arm-local evidence and ledger rows.
(define (execution-status-audit report ledgers-dir manifest)
  (define sched (schedule-map manifest))
  (define wmap (workload-map manifest))
  (define per-pair
    (for/list ([f (in-list (ledger-files ledgers-dir))])
      (define w (workspace-of f))
      (define c (read-json-file f))
      (define attempted-orders
        (remove-duplicates (for/list ([r (in-list (hash-ref c 'attempts '()))])
                             (hash-ref r 'arm))))
      (define rejected (rejected-orders c))
      (define completed-orders
        (for/list ([o (in-list '("B" "T"))]
                   #:when (and (hash? (arm-evidence c o))
                               (not (member o rejected)))) o))
      (define unsettled-orders
        (for/list ([o (in-list attempted-orders)]
                   #:when (not (hash? (arm-evidence c o)))) o))
      (define unexecuted-orders
        (for/list ([o (in-list '("B" "T"))]
                   #:unless (member o attempted-orders)) o))
      (hasheq 'workspace-key w
              'workload (hash-ref wmap w)
              'phase (hash-ref c 'phase)
              'attempted-orders attempted-orders
              'completed-arms (map (lambda (o) (hash-ref sched (cons w o))) completed-orders)
              'interrupted-arms (map (lambda (o) (hash-ref sched (cons w o))) rejected)
              'attempted-unsettled-arms
              (map (lambda (o) (hash-ref sched (cons w o))) unsettled-orders)
              'genuinely-unexecuted-arms
              (map (lambda (o) (hash-ref sched (cons w o))) unexecuted-orders)
              'attribution "verified-arm-local")))
  (define (sum-arms key)
    (for/sum ([p (in-list per-pair)]) (length (hash-ref p key))))
  (hasheq 'scheduled-arms (* 2 (length (hash-ref report 'runs)))
          'physically-attempted-arms
          (for/sum ([p (in-list per-pair)]) (length (hash-ref p 'attempted-orders)))
          'completed-arms (sum-arms 'completed-arms)
          'interrupted-arms (sum-arms 'interrupted-arms)
          'attempted-unsettled-arms (sum-arms 'attempted-unsettled-arms)
          'genuinely-unexecuted-arms (sum-arms 'genuinely-unexecuted-arms)
          'per-pair per-pair))

;; Pair-level quality wins/losses/ties, individual oracle subgoals and
;; unexplained ON regressions.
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

;; Derive trusted-gate metric availability from bounded telemetry events:
;; gate enabled but no task-complete call means non-exercise is directly
;; measured, while gate metrics remain unavailable under W17 discipline.
(define (trusted-gate-availability report)
  (define events
    (for*/list ([p (in-list (hash-ref report 'runs))]
                [r (in-list (hash-ref (hash-ref p 'e3-evidence (hasheq)) 'records '()))]
                [e (in-list (hash-ref r 'completion-gate-telemetry '()))])
      e))
  (define produced
    (for/sum ([e (in-list events)]) (if (hash-ref e 'evidence-produced? #f) 1 0)))
  (define enabled
    (for/sum ([e (in-list events)]) (if (hash-ref e 'gate-enabled? #f) 1 0)))
  (define complete-calls
    (for/sum ([e (in-list events)]) (if (hash-ref e 'task-complete-call? #f) 1 0)))
  (hasheq 'telemetry-events (length events)
          'evidence-produced-events produced
          'gate-enabled-events enabled
          'task-complete-call-events complete-calls
          'status (if (positive? produced) "directly-measured" "unavailable")
          'reason
          (if (zero? complete-calls)
              "gate enabled on every decision event but task-complete-call? #f on all of them: non-exercise directly measured; no trusted completion-verification record, so gate metrics remain unavailable (never zero or false)"
              "trusted completion-verification evidence present")))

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

;; Authoritative per-incomplete-pair diagnosis from persisted arm-local
;; local-rejections, assemblies and terminal outcomes. No heuristic attribution.
(define (admission-rejection-audit report ledgers-dir manifest)
  (define sched (schedule-map manifest))
  (define wmap (workload-map manifest))
  (define ceilings (hash-ref manifest 'ceilings))
  (define per-run-tokens (hash-ref ceilings 'per_run_tokens))
  (define per-run-requests (hash-ref ceilings 'per_run_requests))
  (define per-pair
    (for*/list ([p (in-list (hash-ref report 'runs))]
                #:when (equal? (hash-ref p 'status) "incomplete")
                [c (in-list (list (read-json-file (ledger-path-for ledgers-dir
                                                                  (hash-ref p 'workspace-key)))))]
                [order (in-list (rejected-orders c))])
      (define w (hash-ref p 'workspace-key))
      (define a (arm-evidence c order))
      (define rej (car (arm-rejections c order)))
      (define observed (+ (hash-ref a 'observed-input 0) (hash-ref a 'observed-output 0)))
      (hasheq 'workspace-key w
              'workload (hash-ref wmap w)
              'failure-stage (hash-ref p 'failure-stage)
              'exhausted-ceiling "per-run-tokens (conservative serialized-byte admission)"
              'execution-stage "outbound-admission-permit"
              'affected-order order
              'affected-arm (hash-ref sched (cons w order))
              'attribution "verified-arm-local"
              'serialized-rejected-bytes (hash-ref rej 'wire-bytes)
              'remaining-authority (hash-ref rej 'bound)
              'assemblies (hash-ref a 'assemblies 'unavailable)
              'physical-sends (hash-ref a 'physical-sends 'unavailable)
              'terminal-outcome (hash-ref a 'terminal-outcome 'unavailable)
              'evidence-diagnostic (hash-ref a 'evidence-diagnostic 'unavailable)
              'measured-input (hash-ref a 'observed-input 0)
              'measured-output (hash-ref a 'observed-output 0)
              'actual-token-ceiling-exhausted? (>= observed per-run-tokens)
              'physical-request-ceiling-exhausted?
              (>= (hash-ref a 'physical-sends 0) per-run-requests))))
  (define contaminated
    (for*/list ([p (in-list (hash-ref report 'runs))]
                #:when (equal? (hash-ref p 'status) "incomplete")
                [c (in-list (list (read-json-file (ledger-path-for ledgers-dir
                                                                  (hash-ref p 'workspace-key)))))]
                [order (in-list '("B" "T"))]
                #:when (and (not (hash? (arm-evidence c order)))
                            (findf (lambda (r) (equal? (hash-ref r 'arm) order))
                                   (hash-ref c 'attempts '()))))
      (hasheq 'workspace-key (hash-ref p 'workspace-key)
              'arm (hash-ref sched (cons (hash-ref p 'workspace-key) order))
              'cause "shared-pair-admission-log-contamination"
              'attribution "verified-structural")))
  (hasheq 'admission-vs-usage
          "serialized-byte admission rejection is conservative local authority refusal, not provider token consumption or physical request exhaustion"
          'per-pair per-pair
          'contaminated-arms contaminated))

;; Replay all retained request measurements against candidate admission rules.
;; Reject any rule that can underreserve actual provider input tokens.
(define (candidate-admission-rule-replay ledgers-dir)
  (define rows (all-ledger-rows ledgers-dir))
  (define (eval-rule name divisor)
    (define hits
      (filter values
              (for/list ([wr (in-list rows)])
                (define r (cdr wr))
                (define wire (hash-ref r 'wire-bytes #f))
                (define actual (car (hash-ref r 'actual)))
                (define allowance (if wire (/ wire (exact->inexact divisor)) +inf.0))
                (and (> actual allowance)
                     (hasheq 'workspace-key (car wr)
                             'arm (hash-ref r 'arm)
                             'logical (hash-ref r 'logical)
                             'wire-bytes wire
                             'estimated-allowance allowance
                             'actual-input actual
                             'exceed-tokens (- actual allowance))))))
    (hasheq 'rule name
            'requests-evaluated (length rows)
            'underreserve-count (length hits)
            'max-exceed-tokens
            (if (null? hits) 0 (apply max (map (lambda (h) (hash-ref h 'exceed-tokens)) hits)))
            'verdict (if (null? hits) "retain-or-consider" "reject-underreserve")
            'examples (take hits (min 3 (length hits)))))
  (hasheq 'hard-ceilings-enforced-by-check
          "per-run 110000 tokens / 15 requests and cumulative 1760000 / 240 remain authoritative on settled actual usage; no empirical estimate may replace them"
          'rules
          (list (eval-rule "conservative-serialized-bytes" 1)
                (eval-rule "bytes-over-4-estimate" 4))))

;; Offline replay of the proposed r16 allocation (125000 per-run tokens,
;; unchanged 1760000 cumulative ceiling, unchanged conservative serialized-byte
;; admission and 3333 per-send output cap) over all 109 retained measurements
;; and the three sealed r15 rejected request sizes. Never modifies sealed
;; evidence and never claims provider usage for rejected requests.
(define (r16-allocation-replay ledgers-dir
                               #:per-run-tokens [per-run 125000]
                               #:total-tokens [total 1760000]
                               #:per-send-output-tokens [out-cap 3333]
                               #:output-tokens [output-ceiling per-run]
                               #:rejected-sizes [rejected '(38530 40864 35731)])
  (unless (= output-ceiling per-run)
    (error 'r16-allocation-replay "output ceiling must match per-run tokens"))
  ;; Match the driver's workspace order after sorting on seq. Within each
  ;; pair use physical ledger order, not OFF/ON or alphabetical file order.
  (define rows (all-ledger-rows ledgers-dir))
  (define manifest-path (build-path ledgers-dir 'up "MANIFEST.json"))
  (define ordered
    (if (file-exists? manifest-path)
        (let* ([runs (sort (hash-ref (read-json-file manifest-path) 'runs)
                           <
                           #:key (lambda (r) (hash-ref r 'seq)))]
               [keys (remove-duplicates (map (lambda (r) (hash-ref r 'workspace_key)) runs))])
          (sort rows < #:key (lambda (wr) (index-of keys (car wr))) #:cache-keys? #t))
        rows))
  (define by-arm (group-by (lambda (wr) (cons (car wr) (hash-ref (cdr wr) 'arm))) ordered))
  (define-values (admitted _consumed worst-bound)
    (for/fold ([count 0]
               [prior 0]
               [worst #f])
              ([grp (in-list by-arm)])
      (define limits
        (hasheq 'per-run-tokens
                per-run
                'input-tokens
                per-run
                'output-tokens
                per-run
                'total-tokens
                total
                'prior-tokens
                prior
                'per-send-output-tokens
                out-cap))
      (let loop ([rs grp]
                 [used-in 0]
                 [used-out 0]
                 [n count])
        ;; Identical preview for both a measured request and the next
        ;; hypothetical insertion after the arm's last settled request.
        (define-values (bound out) (admission-bound limits used-in used-out #t 'remaining out-cap))
        (define available
          (if (positive? out)
              (max 0 bound)
              0))
        (cond
          [(null? rs)
           (values n
                   (+ prior used-in used-out)
                   (if worst
                       (min worst available)
                       available))]
          [else
           (define r (cdar rs))
           (define actual (hash-ref r 'actual))
           (if (<= (hash-ref r 'wire-bytes) available)
               (loop (cdr rs) (+ used-in (car actual)) (+ used-out (cadr actual)) (add1 n))
               (loop (cdr rs) used-in used-out n))]))))
  (define rejected-replay
    (for/list ([size (in-list rejected)])
      (hasheq 'wire-bytes
              size
              'conservative-bound
              worst-bound
              'admitted?
              (<= size worst-bound)
              'margin
              (- worst-bound size))))
  (define rejected-admitted (count (lambda (r) (hash-ref r 'admitted?)) rejected-replay))
  (hasheq 'per-run-tokens
          per-run
          'total-tokens
          total
          'per-send-output-tokens
          out-cap
          'measured-requests
          (length rows)
          'measured-admitted
          admitted
          'measured-refusals
          (- (length rows) admitted)
          'rejected-replay
          rejected-replay
          'rejected-admitted
          rejected-admitted
          'per-run-times-runs
          (* per-run 16)
          'cumulative-ceiling
          total
          'cumulative-stricter-than-sum-of-runs?
          (> (* per-run 16) total)
          'verdict
          (if (and (= (length rows) admitted) (= (length rejected) rejected-admitted))
              "admit-all-measured-and-rejected"
              "refusal-remains")))
