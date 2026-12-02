#lang racket/base

;; @speed slow
;; @suite runtime
;; @boundary integration

;; tests/test-mid-session-dedup-ownership.rkt — RKT-F1 (#10072): mid-session
;; dedup ownership. The authoritative persisted-id set must be SESSION-OWNED
;; and synchronized: the same session's transitions must dedup identically no
;; matter which publisher thread executes them, and sibling sessions must not
;; inherit each other's dedup state.
;;
;; RED on 49ae004d5c: dedup lived in the ambient
;; current-mid-session-persisted-ids parameter. Parameters are thread-local,
;; so a session's second transition executed on a different publisher thread
;; saw a stale/empty set and re-persisted conclusions (duplicate backend
;; writes). Bridge enablement policy (default off) is unchanged.

(require racket/string
         rackunit
         (only-in "../runtime/session/session-events.rkt"
                  maybe-persist-mid-session!
                  current-mid-session-bridge-enabled)
         (only-in "../runtime/memory/conclusion-bridge.rkt"
                  current-conclusion-to-memory-bridge-enabled)
         (only-in "../runtime/memory/service.rkt" current-memory-backend)
         (only-in "../runtime/memory/protocol.rkt" memory-backend)
         (only-in "../runtime/memory/types.rkt" memory-item-id)
         (only-in "../runtime/context-assembly/task-conclusion.rkt" task-conclusion)
         (only-in (submod "../runtime/session/session-types.rkt" internal)
                  set-agent-session-task-conclusions!)
         (only-in "helpers/session-fixture.rkt" make-test-session))

;; Recording mock backend — stores persisted item ids in a box.
(define (make-recording-backend box)
  (memory-backend "recording"
                  (lambda (item)
                    (set-box! box (cons (memory-item-id item) (unbox box)))
                    (hasheq 'ok #t 'id (memory-item-id item)))
                  (lambda (q) '())
                  (lambda (id p) (hasheq 'ok #f))
                  (lambda (id s) (hasheq 'ok #f))
                  (lambda (q) '())
                  (lambda () #t)
                  (lambda (p) (hasheq 'ok #f))))

(define (make-conclusion id)
  (task-conclusion id
                   (format "conclusion ~a" id)
                   'decision
                   'active
                   '()
                   (current-seconds)
                   '()
                   (hasheq)))

;; The backend records transformed item ids ("conc_<id>"); match on suffix.
;; Note Racket's convention: (string-suffix? str1 str2) asks whether str2 is
;; a suffix of str1, so the recorded id goes first.
(define (id-count ids id)
  (length (filter (lambda (x) (string-suffix? x id)) ids)))

(define (run-in-thread thunk)
  (define t (thread thunk))
  (thread-wait t))

;; ---------------------------------------------------------------------
;; RED: cross-thread transitions of the SAME session must not re-persist
;; ---------------------------------------------------------------------

(test-case "RED: same-session transitions on different threads dedup correctly"
  (define recorded (box '()))
  (define mock-backend (make-recording-backend recorded))
  (define sess (make-test-session #:dir "/tmp/q-dedup-xthread"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "c1") (make-conclusion "c2")))
  (parameterize ([current-mid-session-bridge-enabled #t]
                 [current-conclusion-to-memory-bridge-enabled #t]
                 [current-memory-backend mock-backend])
    ;; First forward transition on publisher thread X.
    (run-in-thread (lambda () (maybe-persist-mid-session! sess 'exploration 'planning)))
    (check-equal? (length (unbox recorded)) 2 "sanity: first transition persists both")
    ;; Second forward transition of the SAME session on publisher thread Y.
    ;; RED: thread Y holds a stale/empty ambient set, so c1 and c2 are
    ;; re-persisted (duplicate backend writes).
    (run-in-thread (lambda () (maybe-persist-mid-session! sess 'planning 'implementation)))
    (check-equal? (id-count (unbox recorded) "c1") 1 "c1 must persist exactly once")
    (check-equal? (id-count (unbox recorded) "c2") 1 "c2 must persist exactly once")
    (check-equal? (length (unbox recorded)) 2)))

;; ---------------------------------------------------------------------
;; RED: concurrent transitions of the SAME session persist exactly once
;; ---------------------------------------------------------------------

(test-case "RED: concurrent same-session transitions persist exactly once"
  (define recorded (box '()))
  (define mock-backend (make-recording-backend recorded))
  (define sess (make-test-session #:dir "/tmp/q-dedup-concurrent"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "k1")))
  (parameterize ([current-mid-session-bridge-enabled #t]
                 [current-conclusion-to-memory-bridge-enabled #t]
                 [current-memory-backend mock-backend])
    ;; Two publisher threads race the same transition of the same session.
    (define t1 (thread (lambda () (maybe-persist-mid-session! sess 'exploration 'planning))))
    (define t2 (thread (lambda () (maybe-persist-mid-session! sess 'exploration 'planning))))
    (thread-wait t1)
    (thread-wait t2)
    ;; RED: both threads hold empty ambient sets and both persist k1.
    (check-equal? (id-count (unbox recorded) "k1") 1 "k1 must persist exactly once")))

;; ---------------------------------------------------------------------
;; Control: within one thread, repeated transitions dedup (existing pin)
;; ---------------------------------------------------------------------

(test-case "control: same-thread repeated transitions dedup"
  (define recorded (box '()))
  (define mock-backend (make-recording-backend recorded))
  (define sess (make-test-session #:dir "/tmp/q-dedup-samethread"))
  (set-agent-session-task-conclusions! sess (list (make-conclusion "s1")))
  (parameterize ([current-mid-session-bridge-enabled #t]
                 [current-conclusion-to-memory-bridge-enabled #t]
                 [current-memory-backend mock-backend])
    (maybe-persist-mid-session! sess 'exploration 'planning)
    (maybe-persist-mid-session! sess 'planning 'implementation)
    (check-equal? (id-count (unbox recorded) "s1") 1 "same-thread dedup preserved")))

;; ---------------------------------------------------------------------
;; Control: sibling session is not suppressed by another session's set
;; ---------------------------------------------------------------------

(test-case "control: distinct sessions persist their own conclusions"
  (define recorded (box '()))
  (define mock-backend (make-recording-backend recorded))
  (define sess-a (make-test-session #:dir "/tmp/q-dedup-sess-a"))
  (define sess-b (make-test-session #:dir "/tmp/q-dedup-sess-b"))
  (set-agent-session-task-conclusions! sess-a (list (make-conclusion "a1")))
  (set-agent-session-task-conclusions! sess-b (list (make-conclusion "b1")))
  (parameterize ([current-mid-session-bridge-enabled #t]
                 [current-conclusion-to-memory-bridge-enabled #t]
                 [current-memory-backend mock-backend])
    (maybe-persist-mid-session! sess-a 'exploration 'planning)
    ;; Session B transitions on the SAME thread: its distinct conclusion must
    ;; persist (no cross-session suppression).
    (maybe-persist-mid-session! sess-b 'exploration 'planning)
    (check-equal? (id-count (unbox recorded) "a1") 1)
    (check-equal? (id-count (unbox recorded) "b1")
                  1
                  "session B's distinct conclusion must not be suppressed")))

;; ---------------------------------------------------------------------
;; Control: bridge enablement policy unchanged (default off)
;; ---------------------------------------------------------------------

(test-case "control: bridge enablement policy unchanged"
  (check-equal? (current-mid-session-bridge-enabled) #f))
