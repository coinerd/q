#lang racket

;; tests/test-task-ledger-store.rkt — W1 (#10218) focused tests for the
;; durable task-ledger boundary and its fork/resume projection continuity.
;;
;; @speed slow
;; @suite default
;; @boundary integration

(require rackunit
         racket/list
         "../benchmarks/eval/continuity.rkt"
         (only-in "../benchmarks/mission/provider.rkt" make-scripted-provider scripted-provider-impl)
         (only-in "../benchmarks/eval/coding.rkt" coding-task-setup lookup-coding-task)
         (prefix-in sess: (only-in "../runtime/agent-session.rkt" fork-session close-session!))
         (only-in "../runtime/session/session-types.rkt"
                  agent-session-session-id
                  agent-session-session-dir)
         "../runtime/task-memory/task-ledger-store.rkt"
         "../runtime/task-memory/types.rkt"
         "../runtime/task-memory/codec.rkt")

(define (one-edit-script)
  (list (list (list 'tools
                    (list (list "edit"
                                (hasheq 'path
                                        "src/calc.rkt"
                                        'old-text
                                        "(define (add a b) (- a b))"
                                        'new-text
                                        "(define (add a b) (+ a b))"))))
              (list 'usage (hasheq 'inputTokens 150 'outputTokens 20)))
        (list (list 'text "done") (list 'usage (hasheq 'inputTokens 60 'outputTokens 20)))))

(define (session-with-ledger enabled?)
  (define-values (project sessions) (make-continuity-dirs))
  ((coding-task-setup (lookup-coding-task 'bug-fix)) project)
  (define prov (make-scripted-provider (one-edit-script) #:name "task-ledger-store-test"))
  (define s (fresh-session (scripted-provider-impl prov) project sessions #:task-ledger enabled?))
  (define-values (sx term) (run-contained-prompt! s "Fix src/calc.rkt" 24 project))
  (values sx term project sessions))

(test-case "append-only ledger round-trips through the frozen JSONL codec"
  (define-values (sx _term _project sessions) (session-with-ledger #t))
  (define dir (agent-session-session-dir sx))
  (define events (load-task-ledger-events dir))
  (check-true (pair? events))
  ;; One event per append; JSONL preserves event identity and digest.
  (for ([e (in-list events)])
    (define roundtrip (json->ledger-event (ledger-event->json e)))
    (check-equal? (task-ledger-event-event-id roundtrip) (task-ledger-event-event-id e))
    (check-equal? (task-ledger-event-content-digest roundtrip) (task-ledger-event-content-digest e)))
  ;; Monotonic session-seq with no mutable counter.
  (check-equal? (next-session-seq events)
                (add1 (apply max (map task-ledger-event-session-seq events))))
  (sess:close-session! sx))

(test-case "replay equals fresh projection and the checkpoint is secret-free"
  (define-values (sx _term _project _sessions) (session-with-ledger #t))
  (define dir (agent-session-session-dir sx))
  (define events (load-task-ledger-events dir))
  (define sid (agent-session-session-id sx))
  (define cp1 (project-checkpoint-from-events events sid (string-append "task:" sid) sid))
  (define cp2 (project-checkpoint-from-session dir sid (string-append "task:" sid) sid))
  (check-true (active-checkpoint-equal? cp1 cp2))
  (check-true (checkpoint-secret-free? cp1 '("LEDGER-CANARY-9f3e2b")))
  (check-equal? (task-ledger-event-event-kind (car events)) 'artifact-modified)
  (sess:close-session! sx))

(test-case "fork carries the durable ledger verbatim with provenance intact"
  (define-values (sx _term _project _sessions) (session-with-ledger #t))
  (define sid (agent-session-session-id sx))
  (define before (load-task-ledger-events (agent-session-session-dir sx)))
  (check-true (pair? before))
  (define fork (sess:fork-session sx))
  (define after (load-task-ledger-events (agent-session-session-dir fork)))
  (check-false (equal? sid (agent-session-session-id fork)))
  (check-equal? (map task-ledger-event-event-id before) (map task-ledger-event-event-id after))
  (check-equal? (map task-ledger-event-branch-id before) (map task-ledger-event-branch-id after))
  (check-true (active-checkpoint-equal?
               (project-checkpoint-from-events before sid (string-append "task:" sid) sid)
               (project-checkpoint-from-events after sid (string-append "task:" sid) sid)))
  (sess:close-session! sx)
  (sess:close-session! fork))

(test-case "feature-off sessions write no ledger and inject no checkpoint"
  (define-values (sx _term _project _sessions) (session-with-ledger #f))
  (check-false (file-exists? (task-ledger-path-for (agent-session-session-dir sx))))
  (check-equal? (load-task-ledger-events (agent-session-session-dir sx)) '())
  (sess:close-session! sx))
