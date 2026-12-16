#lang racket/base

;; benchmarks/eval/replay-run.rkt — v1.03.05 W1 (#10296)
;;
;; Deterministic scoring of replay-fixture envelopes through the EXISTING
;; harness family. Three scoring surfaces, each exercising actual production
;; paths offline with STUBBED effects:
;;
;;   1. native-family selection counts — bounded family tokens from bash
;;      decision templates; feeds the E4 mis-selection decision (#10299).
;;   2. economy revision-progress — replayed read/write/edit decisions mapped
;;      onto the trusted fixture product allowlist of eval/economy.rkt;
;;      sha256 revision tracking decides whether a decision sequence makes
;;      progress or thrashes. No raw paths leave the envelope (only allowlist
;;      members are observed).
;;   3. continuity retention — decision-derived marker messages are driven
;;      through the PRODUCTION durable compaction path (compact-session-durably!)
;;      and reloaded, measuring how many decision markers survive with the
;;      default (C3-off) configuration. Exercises the real compaction + resume
;;      path per the owner instruction; no provider, no live calls.
;;
;; EVIDENCE CLASS: every record is stamped `replay-fixture`. Scores are
;; deterministic given the same envelopes; they say nothing about historical
;; outcomes, changed model behavior, or realized token savings.

(require json
         racket/file
         racket/list
         racket/path
         racket/string
         (only-in "../../util/message/message.rkt" make-message message-kind)
         (only-in "../../util/content/content-parts.rkt" make-text-part)
         (only-in "../../util/message/message.rkt" message-content)
         (only-in "../../util/content/content-parts.rkt" text-part-text text-part?)
         (only-in "../../runtime/agent-session.rkt" make-agent-session)
         (only-in "../../runtime/session/session-events.rkt" compact-session-durably!)
         (only-in "../../runtime/session/session-types.rkt" session-log-path-for)
         (only-in "../../runtime/session/session-store.rkt" append-entry! load-session-log)
         "../../util/event/event-bus.rkt"
         (only-in "economy.rkt" make-economy)
         (only-in "replay-fixture.rkt" evidence-class-replay assert-envelope-clean!))

(provide native-covered-families
         replay-native-family-counts
         replay-economy-score
         replay-continuity-retention
         make-replay-run-record
         run-replay-scores)

(define native-covered-families '("grep" "ls" "find" "head" "tail" "wc" "cat" "sed"))

;; Envelope accessors over the jsexpr shape.
(define (env-meta env)
  (hash-ref env 'meta (hasheq)))
(define (env-records env)
  (hash-ref env 'records '()))
(define (env-ref env)
  (hash-ref (env-meta env) 'session-ref "unknown"))
(define (rec-turn r)
  (hash-ref r 'turn-index -1))
(define (rec-tool-calls r)
  (hash-ref (hash-ref r 'decision (hasheq)) 'tool-calls '()))
(define (rec-outcome r)
  (define o (hash-ref (hash-ref r 'decision (hasheq)) 'observed-outcome "unknown"))
  (cond
    [(equal? o "error") 'error]
    [(equal? o "ok") 'ok]
    [else 'unknown]))

;; ------------------------------------------------------------
;; 1. Native-family selection counts
;; ------------------------------------------------------------

;; Count bash decisions by bounded family token and whether the family is
;; native-covered. Bounded enums only — no raw command text exists in the
;; envelope (templates carry at most the first alnum token).
(define (replay-native-family-counts envelopes)
  (define counts (make-hash))
  (for ([env (in-list envelopes)])
    (for ([r (in-list (env-records env))])
      (for ([tc (in-list (rec-tool-calls r))])
        (when (equal? (hash-ref tc 'name) "bash")
          (define cmd (hash-ref (hash-ref tc 'args-template (hasheq)) 'command #f))
          (when (string? cmd)
            (define fam (string-downcase cmd))
            (define covered (member fam native-covered-families))
            (define k (string-append fam "/" (if covered "native-covered" "bash-only")))
            (hash-update! counts k add1 0))))))
  (for/hash ([(k c) (in-hash counts)])
    (values (string->symbol k) c)))

;; ------------------------------------------------------------
;; 2. Economy revision-progress scoring
;; ------------------------------------------------------------

;; Replayed read/write/edit decisions whose redacted path template matches a
;; trusted fixture product drive the economy harness; everything else is
;; skipped. Deterministic given a fresh fixture dir. Returns bounded counts.
(define (replay-economy-score envelopes #:fixture-dir fixture-dir #:product-allowlist [products '()])
  (define fixture-path
    (if (string? fixture-dir)
        (string->path fixture-dir)
        fixture-dir))
  (define-values (observe report) (make-economy fixture-path))
  (define observed (box 0))
  (define failed (box 0))
  (for ([env (in-list envelopes)])
    (for ([r (in-list (env-records env))])
      (for ([tc (in-list (rec-tool-calls r))])
        (define name (hash-ref tc 'name))
        (define path-arg (hash-ref (hash-ref tc 'args-template (hasheq)) 'path #f))
        (when (and (member name '("read" "edit" "write"))
                   (string? path-arg)
                   (or (null? products) (member path-arg products)))
          (define done (observe name (hash 'path path-arg)))
          (set-box! observed (add1 (unbox observed)))
          (done (eq? (rec-outcome r) 'error))
          (when (eq? (rec-outcome r) 'error)
            (set-box! failed (add1 (unbox failed))))))))
  (define rep (report '() '()))
  (hasheq 'observed-decisions
          (unbox observed)
          'failed-decisions
          (unbox failed)
          'fixture-complete
          (hash-ref rep 'complete #f)
          'product-changes
          (hash-ref rep 'product-changes 0)
          'repeated-operations
          (hash-ref rep 'repeated-operations 0)
          'fixture-dir
          (path->string fixture-path)))

;; ------------------------------------------------------------
;; 3. Continuity retention through production compaction
;; ------------------------------------------------------------

;; Drive decision-derived markers through the production durable compaction
;; path and measure marker retention in the reloaded (compacted) history.
;; Bounded: at most #:max-sessions sessions per run; markers are synthetic
;; (decision-turn text only — no historical content is reconstructed).
(define (replay-continuity-retention envelopes #:work-dir work-dir #:max-sessions [max-sessions 3])
  (define results
    (for/list ([env (in-list (take envelopes (min max-sessions (length envelopes))))])
      (define ref (env-ref env))
      (define sdir (build-path work-dir (format "replay-~a" ref)))
      (make-directory* sdir)
      (define bus (make-event-bus))
      (define sess
        (make-agent-session (hasheq 'session-dir
                                    sdir
                                    'event-bus
                                    bus
                                    'provider
                                    #f
                                    'tool-registry
                                    #f
                                    'model-name
                                    "replay-fixture"
                                    'system-instructions
                                    '())))
      (define log-path (session-log-path-for sess))
      (define markers
        (for/list ([r (in-list (env-records env))]
                   [i (in-naturals)])
          (format "decision marker r~a t~a outcome-~a" ref (rec-turn r) (rec-outcome r))))
      (define msgs
        (for/list ([m (in-list markers)]
                   [i (in-naturals)])
          (make-message (format "rm-~a-~a" ref i)
                        #f
                        'user
                        'user-message
                        (list (make-text-part m))
                        i
                        (hasheq))))
      ;; Fill past the default effective budget so production compaction fires.
      (define filler-msgs
        (for/list ([i (in-range 40)])
          (make-message (format "rf-~a-~a" ref i)
                        #f
                        'user
                        'user-message
                        (list (make-text-part (make-string 10000 #\z)))
                        (+ 1000 i)
                        (hasheq))))
      (for ([m (in-list (append msgs filler-msgs))])
        (append-entry! log-path m))
      (define outcome
        (compact-session-durably! sess #:load-history (lambda (_) (append msgs filler-msgs))))
      (define reloaded (load-session-log log-path))
      (define reloaded-text
        (string-join (for*/list ([e (in-list reloaded)]
                                 [part (in-list (message-content e))]
                                 #:when (text-part? part))
                       (text-part-text part))
                     " "))
      (define retained (count (lambda (m) (string-contains? reloaded-text m)) markers))
      (hasheq 'session-ref
              ref
              'compaction-outcome
              (symbol->string outcome)
              'markers
              (length markers)
              'markers-retained
              retained
              'retention-ratio
              (if (zero? (length markers))
                  0.0
                  (exact->inexact (/ retained (length markers)))))))
  (hasheq 'sessions
          (length results)
          'results
          results
          'mean-retention
          (if (null? results)
              0.0
              (exact->inexact (/ (for/sum ([r (in-list results)]) (hash-ref r 'retention-ratio))
                                 (length results))))))

;; ------------------------------------------------------------
;; Record assembly + full run
;; ------------------------------------------------------------

(define (make-replay-run-record #:native-families native-families
                                #:economy economy
                                #:continuity continuity
                                #:envelope-count envelope-count
                                #:held-out-excluded-count [held-out-excluded-count 0])
  (hasheq
   'evidence-class
   (symbol->string evidence-class-replay)
   'envelope-count
   envelope-count
   'held-out-excluded-count
   held-out-excluded-count
   'native-family-counts
   native-families
   'economy
   economy
   'continuity
   continuity
   'note
   "replay-fixture class: deterministic scoring of redacted historical decision sequences; not evidence of historical outcomes, changed model behavior, or realized token savings"))

;; Full run: read envelopes from a dir, fail-closed clean-scan each, compute
;; all three surfaces, write the record.
(define (run-replay-scores #:envelope-dir envelope-dir
                           #:out-path out-path
                           #:fixture-dir fixture-dir
                           #:work-dir work-dir
                           #:product-allowlist [products '()]
                           #:max-continuity-sessions [max-cs 3])
  (define files
    (filter (lambda (p) (string-suffix? (path->string p) ".envelope.json"))
            (directory-list envelope-dir #:build? #t)))
  (define envelopes
    (for/list ([f (in-list files)])
      (define j (read-json (open-input-file f)))
      ;; Class gate (review fix, PR #10302): only replay-fixture envelopes are
      ;; scored — a foreign *.envelope.json must not be stamped into this class.
      (unless (equal? (hash-ref (hash-ref j 'meta (hasheq)) 'evidence-class #f)
                      (symbol->string evidence-class-replay))
        (error 'run-replay-scores "refusing to score non-replay-fixture envelope: ~a" f))
      (assert-envelope-clean! j)
      j))
  (define record
    (make-replay-run-record
     #:native-families (replay-native-family-counts envelopes)
     #:economy (replay-economy-score envelopes #:fixture-dir fixture-dir #:product-allowlist products)
     #:continuity (replay-continuity-retention envelopes #:work-dir work-dir #:max-sessions max-cs)
     #:envelope-count (length envelopes)))
  (make-parent-directory* out-path)
  (call-with-output-file out-path #:exists 'replace (lambda (port) (write-json record port)))
  record)
