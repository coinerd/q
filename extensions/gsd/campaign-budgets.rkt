#lang racket/base

;; campaign-budgets.rkt — GSD campaign cost/token accounting + ceilings
;; (BUG-0042, v1.00.22 W7; originally v1.00.22 W5 / BUG-0039).
;;
;; Extracted VERBATIM from go-orchestrator.rkt (behavior-preserving
;; decomposition). The orchestrator keeps the loop; this module owns:
;;   - the in-process usage observation parameter (runner lambda side)
;;   - raw loop-result -> usage datum extraction (honest accounting:
;;     absent metadata is 'usage-missing, never fake zeros)
;;   - durable per-attempt usage stamping at attempt boundaries
;;   - ceiling resolution (gsd.campaign.max-cost / max-tokens) and the
;;     durable budget pause/clear lifecycle
;; go-orchestrator re-provides these names for compatibility with
;; existing importers; new code should import this module directly.

(require racket/base
         (only-in "../../util/loop-result.rkt" loop-result? loop-result-metadata)
         "campaign-state.rkt"
         (only-in "campaign-repository.rkt" load-campaign-record persist-campaign!)
         (only-in "notify.rkt" notify-terminal-transition*!)
         (only-in "../../runtime/settings.rkt" load-settings)
         (only-in "../../runtime/settings-query.rkt" gsd-campaign-max-cost gsd-campaign-max-tokens))

(provide current-campaign-usage-observation
         loop-result->usage-datum
         record-usage-observation!
         take-usage-observation!
         stamp-observed-usage!
         resolve-campaign-budget
         pause-campaign-if-over-budget!
         resume-after-budget-pause!
         recheck-budget-admission-after-lease!
         load-project-settings-silently)

;; ============================================================
;; v1.00.22 W5 (BUG-0039): campaign cost/token accounting + ceilings.
;;
;; Provider usage metadata rides loop-result's 'usage field but is
;; STRIPPED at the wave-runner-port boundary (wave-execution-outcome is
;; exactly (kind message)). The in-process default-runner path observes
;; the raw loop-result inside the runner lambda — parameterized over a
;; box in execute-campaign-request!'s extent — and the parent retry-loop
;; stamps it onto the durable record at ATTEMPT boundaries (never
;; mid-tool-call). Honest accounting: absent metadata is recorded
;; distinctly as 'usage-missing, never fake zeros (campaign-state's
;; stamp-wave-usage!). Ceilings gsd.campaign.max-cost /
;; gsd.campaign.max-tokens cross → durable pause with a named reason;
;; raising the ceiling + /go resume clears it and continues cleanly (the
;; kind's ceiling must be CONFIGURED for a clear to be provable — an unset
;; ceiling leaves the pause durable; v1.03.03 W2 #10282).
;; ============================================================

(define current-campaign-usage-observation
  (make-parameter #f)) ; box of (cons wave-index usage-datum|#f) | #f

;; Extract an honest usage datum from a raw loop-result, or #f when the
;; provider reported nothing. Tolerant of any metadata shape — junk is
;; treated as absent (usage-missing), never coerced to zeros.
(define (loop-result->usage-datum result)
  (and (loop-result? result)
       (let ([u (hash-ref (loop-result-metadata result) 'usage #f)])
         (and (hash? u)
              (let ()
                (define (num key)
                  (define v (hash-ref u key #f))
                  (cond
                    [(and (real? v) (not (negative? v))) v]
                    [(string? v)
                     (define n (string->number v))
                     (and (real? n) (not (negative? n)) n)]
                    [else #f]))
                (define in (num 'prompt_tokens))
                (define out (num 'completion_tokens))
                (define tot (or (num 'total_tokens) (and (or in out) (+ (or in 0) (or out 0)))))
                (define cost (num 'cost))
                (and (or in out tot cost)
                     (usage-datum in out tot cost (and (hash-ref u 'estimated? #f) #t))))))))

;; Runner-lambda side: observe BEFORE outcome conversion strips metadata.
;; #f in the box means no invocation yet; a pair with a #f datum means
;; an invocation was missing usage. Keep that missing state until drained.
;; Multiple phases share an attempt, so every field needs complete coverage.
(define (record-usage-observation! wave-index run-result)
  (define b (current-campaign-usage-observation))
  (when (box? b)
    (define previous (unbox b))
    (define usage (loop-result->usage-datum run-result))
    (define (sum-field accessor)
      (define a (accessor (cdr previous)))
      (define z (accessor usage))
      (and a z (+ a z)))
    (set-box!
     b
     (cons
      wave-index
      (cond
        [(not previous) usage]
        [(and (equal? (car previous) wave-index) (usage-datum? (cdr previous)) (usage-datum? usage))
         (usage-datum (sum-field usage-datum-input-tokens)
                      (sum-field usage-datum-output-tokens)
                      (sum-field usage-datum-total-tokens)
                      (sum-field usage-datum-cost-usd)
                      (or (usage-datum-estimated? (cdr previous)) (usage-datum-estimated? usage)))]
        [else #f])))))

;; Parent side: drain + reset after an attempt (next attempt starts clean).
(define (take-usage-observation!)
  (define b (current-campaign-usage-observation))
  (and (box? b)
       (let ([v (unbox b)])
         (set-box! b #f)
         v)))

;; Durable per-attempt stamp: load fresh → stamp (datum, or usage-missing
;; when nothing was observed) → persist. Best-effort at attempt
;; boundaries; a stamp failure only logs (campaign liveness over
;; telemetry purity). Idempotent across restarts: stamping a second
;; observation REPLACES the attempt's numbers and re-accumulates the
;; wave totals from the per-attempt fields — no double counting.
(define (stamp-observed-usage! base-dir plan-id wave-index observation #:strict? [strict? #f])
  (with-handlers ([exn:fail? (lambda (e)
                               (if strict?
                                   (raise e)
                                   (log-warning "campaign usage stamp failed: ~a" (exn-message e))))])
    (define rec (load-campaign-record base-dir plan-id))
    (when (and strict? (not rec))
      (error 'stamp-observed-usage! "campaign record unavailable: ~a" plan-id))
    (when rec
      (stamp-wave-usage! rec wave-index (and observation (cdr observation)))
      (persist-campaign! base-dir rec))))

;; Resolve the campaign ceilings from project/user settings.
;; (cons max-cost max-tokens) — each side #f when unset/invalid.
(define (resolve-campaign-budget base-dir)
  (define s (load-project-settings-silently base-dir))
  (define (pos-real v)
    (and (real? v) (positive? v) v))
  (define (pos-int v)
    (and (real? v) (>= (floor v) 1) (inexact->exact (floor v))))
  (cons (pos-real (gsd-campaign-max-cost s)) (pos-int (gsd-campaign-max-tokens s))))

;; Durable ceiling check at an attempt boundary. Returns the pause
;; message string when the campaign is now paused, #f otherwise
;; (within budget, ceilings unset, or the pause could not persist —
;; checked again at the next boundary in the latter case).
(define (pause-campaign-if-over-budget! base-dir plan-id #:strict? [strict? #f])
  (define budget (resolve-campaign-budget base-dir))
  (with-handlers ([exn:fail? (lambda (e)
                               ;; Legacy boundaries stay best-effort (liveness over
                               ;; telemetry). Owned phase boundaries pass #:strict? #t:
                               ;; a load/ceiling/pause-persist failure must STOP the
                               ;; next model dispatch rather than silently allow it —
                               ;; a pause that cannot be durably recorded is not a
                               ;; permission to keep spending.
                               (if strict?
                                   (raise e)
                                   (begin
                                     (log-warning "campaign budget check failed: ~a" (exn-message e))
                                     #f)))])
    (define rec (load-campaign-record base-dir plan-id))
    (when (and strict? (not rec))
      (error 'pause-campaign-if-over-budget!
             "campaign record unavailable for owned budget check: ~a"
             plan-id))
    (cond
      [(not rec) #f]
      ;; Already paused (e.g. resumed with the ceiling untouched):
      ;; surface the existing named reason.
      [(campaign-record-budget-pause rec)
       =>
       campaign-budget-pause-message]
      [else
       (define pause (budget-pause-violation? rec (car budget) (cdr budget)))
       (and pause
            (begin
              (pause-campaign-for-budget! rec pause)
              (persist-campaign! base-dir rec)
              (log-info "campaign ~a paused by budget ceiling (~a)"
                        plan-id
                        (campaign-budget-pause-kind pause))
              (notify-terminal-transition*!
               plan-id
               #f
               'budget-pause
               #:reason (campaign-budget-pause-message pause)
               #:spend (let ([observed (campaign-budget-pause-observed pause)])
                         (and (pair? observed) (number? (car observed)) (car observed))))
              (campaign-budget-pause-message pause)))])))

;; Durable admission gate at the /go entry. A request carries a campaign
;; record snapshot, which may predate a pause persisted by another attempt.
;; Load the authoritative record on EVERY admission and check BOTH ceilings
;; against its cumulative usage before the lease, build stamp or any other
;; effect. A still-crossed ceiling refuses with the named reason; a genuine
;; clearance (both ceilings) clears the durable pause and proceeds with the
;; refreshed record (nothing dropped, nothing re-counted).
;; Returns (values proceed? authoritative-record-or-#f reason-or-#f).
;; `rec` is a compatibility fallback for fixtures that have not persisted a
;; seed yet; whenever a durable record exists it is the sole authority.
(define (resume-after-budget-pause! base-dir plan-id rec)
  (define budget (resolve-campaign-budget base-dir))
  (with-handlers ([exn:fail? (lambda (e)
                               (log-warning "budget admission check failed: ~a" (exn-message e))
                               (values #f #f "campaign budget admission could not be verified"))])
    (define fresh (load-campaign-record base-dir plan-id))
    (define authoritative (or fresh rec))
    (cond
      [(not authoritative) (values #f #f "campaign record disappeared")]
      [else
       (define violation (budget-pause-violation? authoritative (car budget) (cdr budget)))
       (define pause (campaign-record-budget-pause authoritative))
       (cond
         [violation (values #f #f (campaign-budget-pause-message violation))]
         [(and pause (not fresh)) (values #f #f "campaign record disappeared")]
         ;; v1.03.03 W2 (#10282): a durable operator pause may be cleared
         ;; ONLY when clearance is provable under the CURRENT ceilings:
         ;; the pause kind's ceiling must be CONFIGURED, and
         ;; budget-pause-violation? has already proved the recorded usage
         ;; does not cross it. budget-pause-violation? returns #f when the
         ;; kind's ceiling is unset, so the previous unconditional clear
         ;; silently erased an operator pause and dispatched the
         ;; runner/review callback with no ceiling at all — the
         ;; deterministic full-regression failures of
         ;; test-gsd-supplemental-campaign-entry (budget cannot dispatch)
         ;; and test-gsd-lost-author-finish (refuses budget authority
         ;; drift) across dd31f03a5..fc2301dcd (surfaced by 81017271b
         ;; stricter admission authentication). With an unset ceiling the
         ;; pause STAYS durable on the record: downstream refusal paths and
         ;; dispatch boundaries read it from disk and refuse with their own
         ;; typed reasons, and resuming an unset-ceiling pause requires an
         ;; explicit operator clearance (configure the ceiling, or clear
         ;; the pause deliberately).
         [pause
          (if (pause-clearance-proven? pause budget)
              (begin
                (clear-budget-pause! fresh)
                (persist-campaign! base-dir fresh)
                (log-info "campaign ~a budget pause cleared (ceiling raised); resuming" plan-id)
                (values #t fresh #f))
              (values #t #f #f))]
         ;; Keep the legacy refresh shape: only a cleared pause hands a new
         ;; record to the caller. The authoritative record still decided this
         ;; admission; downstream keeps its original snapshot otherwise.
         [else (values #t #f #f)])])))

;; v1.03.03 W2 (#10282): kept for callers that need the provable-clearance
;; predicate: a durable pause may be auto-cleared only when its OWN kind's
;; ceiling is currently CONFIGURED; budget-pause-violation? has already
;; proved the recorded usage does not cross it. An unset ceiling cannot
;; prove an operator pause stale, so nothing may clear it implicitly.
(define (pause-clearance-proven? pause budget)
  (case (campaign-budget-pause-kind pause)
    [(max-cost) (and (real? (car budget)) (positive? (car budget)))]
    [(max-tokens) (and (exact-positive-integer? (cdr budget)))]
    [else #f]))

;; GSD-F1-N1 (#10100): authoritative budget recheck AFTER acquiring the
;; campaign lease (a pause may be persisted while a request waits).
(define (recheck-budget-admission-after-lease! base-dir plan-id authoritative)
  (resume-after-budget-pause! base-dir plan-id authoritative))

;; BUG-0028 S1 (v1.00.19 W2): best-effort project-settings load for the
;; gsd.worktree-isolation wiring at the composition root. NEVER raises —
;; settings unavailable means the key is absent, which resolves to the
;; current-gsd-worktree-isolation default (OFF). (Moved verbatim from
;; go-orchestrator.rkt in v1.00.22 W7.)
(define (load-project-settings-silently base-dir)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (load-settings base-dir)))
