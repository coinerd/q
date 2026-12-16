#lang racket

;; @speed fast  ;; @suite runtime
;; @boundary integration
;; W2 (milestone #922, #10297): C3 entity-preservation must honor the session flag on
;; the DURABLE /compact path (compact-session-durably! -> compact-and-persist!),
;; not only on the in-turn advisory path.
;;
;; Red-first: before the fix, compact-session-durably! never passes
;; #:preserve-entities?, so compact-and-persist! keeps its #f default and the
;; keyword-recording and appendix tests fail. Feature-off byte identity: when
;; the flag is absent (production default), compact-session-durably! calls the
;; compact proc in exactly its historical form (no keyword), keeping injected
;; 2-arg compact procs compatible.

(require rackunit
         rackunit/text-ui
         racket/file
         "../runtime/agent-session.rkt"
         (only-in "../runtime/session/session-events.rkt" compact-session-durably!)
         (only-in "../runtime/session/session-types.rkt" session-log-path-for)
         (only-in "../runtime/compaction/compactor.rkt" compact-and-persist!)
         (only-in "../runtime/session/session-store.rkt" append-entry! load-session-log)
         (only-in "../util/message/protocol-types.rkt" make-message make-text-part message-kind)
         (only-in "../util/message/message.rkt" message-content)
         (only-in "../util/content/content-parts.rkt" text-part-text)
         "../util/event/event-bus.rkt"
         (only-in "helpers/temp-fs.rkt" with-temp-dir))

(define (make-flagged-session dir bus flag-on?)
  (define base
    (hasheq 'session-dir
            dir
            'event-bus
            bus
            'provider
            #f
            'tool-registry
            #f
            'model-name
            "test"
            'system-instructions
            '()))
  (make-agent-session (if flag-on?
                          (hash-set base 'compaction-entity-preservation-enabled? #t)
                          base)))

(define (hist-msg i text)
  (make-message (format "h-~a" i) #f 'user 'user-message (list (make-text-part text)) i (hasheq)))

;; History engineered so (a) the owned-path message falls into the summarized
;; window and (b) total tokens exceed the default effective budget
;; (DEFAULT-TOKEN-BUDGET-THRESHOLD 100000 - reserve 10000 = 90k tokens), so
;; the durable compaction actually removes messages. 10k-char fillers (~2.5k
;; tokens each; chars/4 heuristic): 40 fillers ~= 100k tokens total > 90k.
(define owned-path-text "plan: edit runtime/compaction/compactor.rkt carefully")
(define (large-filler i)
  (hist-msg (add1 i) (make-string 10000 #\z)))
(define (entity-history)
  (list* (hist-msg 1 owned-path-text)
         (for/list ([i (in-range 40)])
           (large-filler i))))

(define (summary-text-of-log log-path)
  ;; The persisted compaction summary is the appended 'compaction-summary
  ;; message after the seeded 'user history. Return its text content.
  (define entries (load-session-log log-path))
  (for*/first ([e (in-list (reverse entries))]
               #:when (equal? (message-kind e) 'compaction-summary)
               [part (in-list (message-content e))]
               [txt (in-value (if (string? part)
                                  part
                                  (text-part-text part)))])
    txt))

(define (kw-proc received)
  (lambda (history path #:preserve-entities? [pe #f])
    (set-box! received pe)
    (compact-and-persist! history path #:preserve-entities? pe)))

(define (lossy-kw-proc log-hint)
  (lambda (history path #:preserve-entities? [pe #f])
    (compact-and-persist! history
                          path
                          #:summarize-fn (lambda (msgs) "concise lossy summary")
                          #:preserve-entities? pe)))

(define suite
  (test-suite "durable compaction honors entity-preservation flag"

    (test-case "feature-off identity: injected 2-arg compact proc receives no keyword"
      (with-temp-dir (dir)
                     (define bus (make-event-bus))
                     (define sess (make-flagged-session dir bus #f))
                     (define compact-proc-args (box '()))
                     (define outcome
                       (compact-session-durably! sess
                                                 #:load-history (lambda (_) (entity-history))
                                                 #:compact-and-persist
                                                 (lambda (history path)
                                                   (set-box! compact-proc-args
                                                             (cons history (unbox compact-proc-args)))
                                                   (compact-and-persist! history path))))
                     (check-equal? outcome 'completed)
                     (check-equal? (length (unbox compact-proc-args)) 1)))

    (test-case "flag-on durable path applies #:preserve-entities? #t"
      (with-temp-dir (dir)
                     (define bus (make-event-bus))
                     (define sess (make-flagged-session dir bus #t))
                     (define received (box 'unreceived))
                     (define outcome
                       (compact-session-durably! sess
                                                 #:load-history (lambda (_) (entity-history))
                                                 #:compact-and-persist (kw-proc received)))
                     (check-equal? outcome 'completed)
                     (check-equal? (unbox received)
                                   #t
                                   "durable path must forward the C3 flag to the compact proc")))

    (test-case "flag-on durable compact persists dropped owned-path entities"
      (with-temp-dir (dir)
                     (define bus (make-event-bus))
                     (define sess (make-flagged-session dir bus #t))
                     (define log-path (session-log-path-for sess))
                     (for ([m (in-list (entity-history))])
                       (append-entry! log-path m))
                     (define outcome
                       (compact-session-durably! sess
                                                 #:load-history (lambda (_) (entity-history))
                                                 #:compact-and-persist (lossy-kw-proc 'test)))
                     (check-equal? outcome 'completed)
                     (define summary (summary-text-of-log log-path))
                     (check-not-false summary "durable compaction summary entry must exist")
                     (check-true (string-contains? summary "Key Entities Referenced")
                                 "entity appendix must be persisted when the flag is on")
                     (check-true (string-contains? summary "runtime/compaction/compactor.rkt")
                                 "the dropped owned path must be preserved")))

    (test-case "flag-off durable compact does not add the entity appendix"
      (with-temp-dir (dir)
                     (define bus (make-event-bus))
                     (define sess (make-flagged-session dir bus #f))
                     (define log-path (session-log-path-for sess))
                     (for ([m (in-list (entity-history))])
                       (append-entry! log-path m))
                     (define outcome
                       (compact-session-durably! sess #:load-history (lambda (_) (entity-history))))
                     (check-equal? outcome 'completed)
                     (define summary (summary-text-of-log log-path))
                     (check-not-false summary "durable compaction summary entry must exist")
                     (check-false (string-contains? summary "Key Entities Referenced")
                                  "entity appendix must stay absent when the flag is off")))))

(run-tests suite)
