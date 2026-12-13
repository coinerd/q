#lang racket/base

;; runtime/task-memory/task-ledger-store.rkt
;; STABILITY: evolving
;;
;; W1 (#10218): production durability boundary for the active-task ledger.
;;
;; Persists append-only task-ledger-events to a per-session `task-ledger.jsonl`
;; using the EXISTING ledger JSONL codec (events->jsonl/json->ledger-event) —
;; no new persistence format, no new hash-chain, no session-index change.
;; Replays and projects a bounded active-task checkpoint for provider injection
;; across resume / fork / restart.
;;
;; The feature is gated by the session config key `task-ledger-enabled?`
;; (default #f) so feature-off provider payloads stay byte-identical.
;;
;; Layering: runtime module. It reuses the existing task-memory codec/replay/
;; projection and the context-assembly checkpoint renderer; it does not require
;; agent-session (no cycle: task-checkpoint.rkt requires only projection.rkt).

(require racket/dict
         racket/file
         racket/list
         racket/path
         racket/string
         "../../util/ids.rkt"
         "../../util/message/message.rkt"
         "../../util/content/content-parts.rkt"
         "../../util/sha256.rkt"
         "../../util/outcome/outcome-types.rkt"
         "../context-assembly/task-checkpoint.rkt"
         (only-in "../settings-query.rkt" v103-session-flag)
         "types.rkt"
         "codec.rkt"
         "replay.rkt"
         "projection.rkt"
         "outcome-capture.rkt")

(provide task-ledger-enabled?
         task-ledger-path-for
         append-task-ledger-event!
         load-task-ledger-events
         next-session-seq
         project-checkpoint-from-events
         project-checkpoint-from-session
         active-checkpoint-equal?
         checkpoint->message
         checkpoint-secret-free?
         outcome-capture-context
         outcome->durable-event
         persist-classified-outcomes!
         CHECKPOINT-HEADER)

;; ============================================================
;; Feature gate and paths
;; ============================================================

(define LEDGER-FILE "task-ledger.jsonl")
(define CHECKPOINT-HEADER "# Active task checkpoint")

;; True only when the session config explicitly opts into durable task ledger
;; capture. Default #f keeps all pre-W1 sessions byte-identical.
(define (task-ledger-enabled? cfg)
  (and cfg
       (with-handlers ([exn:fail? (lambda (_) #f)])
         ;; SDK session-config implements gen:dict, not hash?. Project only
         ;; an explicit C1 override; leave settings/default resolution alone.
         (define flags
           (if (and (not (hash? cfg)) (dict? cfg) (dict-has-key? cfg 'task-ledger-enabled?))
               (hasheq 'task-ledger-enabled? (dict-ref cfg 'task-ledger-enabled?))
               cfg))
         (eq? #t (v103-session-flag flags 'task-ledger-enabled?)))))

;; The ledger lives beside <session-dir>/session.jsonl.
(define (task-ledger-path-for session-dir)
  (build-path session-dir LEDGER-FILE))

;; ============================================================
;; Append-only storage (reuse the frozen JSONL codec)
;; ============================================================

(define (append-line! path line)
  (make-directory* (path-only path))
  (call-with-output-file path (lambda (out) (displayln line out)) #:exists 'append))

;; Append one durable ledger event. Corrupt/torn trailing lines are tolerated
;; on read but never written: each event is one canonical JSON line.
(define (append-task-ledger-event! session-dir event)
  (unless (task-ledger-event? event)
    (raise-argument-error 'append-task-ledger-event! "task-ledger-event?" event))
  (append-line! (task-ledger-path-for session-dir) (ledger-event->json event)))

;; Load all well-formed events from the session ledger, in append order.
;; A malformed line is skipped (never promoted to authority) and the surviving
;; event sequence stays append-only and deterministic.
(define (load-task-ledger-events session-dir)
  (define path (task-ledger-path-for session-dir))
  (if (not (file-exists? path))
      '()
      (filter values
              (for/list ([line (in-list (file->lines path))]
                         #:when (positive? (string-length (string-trim line))))
                (with-handlers ([exn:fail? (lambda (_) #f)])
                  (json->ledger-event line))))))

;; Monotonic session sequence derived from the durable log itself — no mutable
;; counter survives a restart, and replay ordering stays (session-seq, event-id).
(define (next-session-seq events)
  (add1 (for/fold ([m 0]) ([e (in-list events)])
          (max m (task-ledger-event-session-seq e)))))

;; ============================================================
;; Replay / projection
;; ============================================================

;; Project the bounded active-task checkpoint from a durable event list.
;; Branch provenance is kept on each event; branch-id "*" means all branches
;; (a session ledger never mixes foreign sessions — each session owns its dir).
(define (project-checkpoint-from-events events session-id task-id branch-id)
  (define scoped
    (if (equal? branch-id "*")
        events
        (filter (lambda (e) (equal? (task-ledger-event-branch-id e) branch-id)) events)))
  ;; Exercise the canonical replay path so an unreadable/deduped event cannot
  ;; silently become authoritative; projection is a pure function of the same
  ;; deduplicated, ordered event stream.
  (void (replay-events scoped session-id task-id branch-id))
  (project-active-task-checkpoint (sort scoped < #:key task-ledger-event-session-seq)))

;; Convenience: project directly from a session directory.
(define (project-checkpoint-from-session session-dir session-id task-id branch-id)
  (project-checkpoint-from-events (load-task-ledger-events session-dir) session-id task-id branch-id))

;; Equality predicate for the "replay equals fresh projection" acceptance
;; predicate. Compares the authoritative projection fields, not identity ids.
(define (active-checkpoint-equal? a b)
  (and (equal? (active-task-checkpoint-objective a) (active-task-checkpoint-objective b))
       (equal? (active-task-checkpoint-constraints a) (active-task-checkpoint-constraints b))
       (equal? (active-task-checkpoint-current-phase a) (active-task-checkpoint-current-phase b))
       (equal? (active-task-checkpoint-owned-paths a) (active-task-checkpoint-owned-paths b))
       (equal? (active-task-checkpoint-completed-work a) (active-task-checkpoint-completed-work b))
       (eq? (active-task-checkpoint-verification-state a)
            (active-task-checkpoint-verification-state b))
       (equal? (active-task-checkpoint-blockers a) (active-task-checkpoint-blockers b))
       (= (active-task-checkpoint-event-count a) (active-task-checkpoint-event-count b))))

;; ============================================================
;; Bounded provider injection
;; ============================================================

;; Render a projected checkpoint as a protocol-safe system message, bounded by
;; the existing DEFAULT-CHECKPOINT-TOKEN-BUDGET (no new implicit budget).
(define (checkpoint->message cp)
  (define rec (render-task-checkpoint cp #:token-budget DEFAULT-CHECKPOINT-TOKEN-BUDGET))
  (make-message
   (generate-id)
   #f
   'system
   'task-checkpoint
   (list (make-text-part (string-append CHECKPOINT-HEADER "\n\n" (task-checkpoint-record-text rec))))
   (current-seconds)
   (hasheq)))

;; Negative control: no raw tool-output canary may reach the checkpoint text.
;; The projection derives from safe typed payloads only (path / status / class),
;; never from raw result content.
(define (checkpoint-secret-free? cp canaries)
  (define text (task-checkpoint-record-text (render-task-checkpoint cp)))
  (not (for/or ([c (in-list canaries)])
         (and (string? c) (positive? (string-length c)) (string-contains? text c)))))

;; ============================================================
;; Outcome -> durable event translation (wired at the tool boundary)
;; ============================================================

;; Build the full-fidelity capture context from stable session identity.
;; project/branch/task ids are derived from the session id and project path so
;; they survive restart; turn/request/assembly ids correlate one batch.
(define (outcome-capture-context session-id cfg seq)
  (define project-dir
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (dict-ref cfg 'project-dir #f)))
  ;; Session configs carry project-dir as a plain string in several call
  ;; paths; path->string would reject it. Normalize both shapes explicitly.
  (define project-id
    (if (and project-dir (path-string? project-dir))
        (bytes->hex-string (sha256-bytes (string->bytes/utf-8 (if (path? project-dir)
                                                                  (path->string project-dir)
                                                                  (format "~a" project-dir)))))
        "unknown-project"))
  (make-capture-context #:session-id session-id
                        #:project-id project-id
                        #:task-id (string-append "task:" session-id)
                        #:parent-task-id #f
                        #:branch-id session-id
                        #:turn-id (generate-id)
                        #:request-id (generate-id)
                        #:assembly-id (generate-id)
                        #:session-seq seq))

;; Translate one safe typed outcome to a durable ledger event, or #f.
;; Classification payloads stay in their original in-memory shape (consumed by
;; telemetry and digests); only the persistence boundary normalizes enum-like
;; symbols into JSON strings, so the shared classifier's structure is unchanged
;; for feature-off sessions.
(define (json-safe-payload v)
  (cond
    [(symbol? v) (symbol->string v)]
    [(hash? v)
     (for/hash ([(k x) (in-hash v)])
       (values k (json-safe-payload x)))]
    [(list? v) (map json-safe-payload v)]
    [else v]))

(define (outcome->durable-event ctx outcome)
  (and (typed-tool-outcome? outcome)
       (capture-outcome->event
        ctx
        (struct-copy typed-tool-outcome
                     outcome
                     [payload (json-safe-payload (typed-tool-outcome-payload outcome))]))))

;; Persist a batch of (tool-call . typed-outcome?) pairs durably. Returns the
;; appended events. Session-seq increases monotonically across the batch and
;; across restarts because it is derived from the current durable event list.
(define (persist-classified-outcomes! session-dir session-id cfg classified prior-events)
  (for/list ([pair (in-list classified)]
             [i (in-naturals)]
             #:when (cdr pair))
    (define ctx (outcome-capture-context session-id cfg (+ (next-session-seq prior-events) i)))
    (define event (outcome->durable-event ctx (cdr pair)))
    (append-task-ledger-event! session-dir event)
    event))

;; Keep racket/base happy about the otherwise-unused json import surface: the
;; codec provides the JSON round-trip; no direct jsexpr call is needed here.
(void)
