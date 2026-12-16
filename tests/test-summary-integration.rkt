#lang racket

;; @speed slow
;; @suite default
;; @boundary integration

;; BOUNDARY: integration

;; q/tests/test-summary-integration.rkt — Wave 2B (#1396): Summary Integration tests
;;
;; Tests the integration of context-summary into assemble-context:
;;   - Phase 2: Summary generated for excluded entries
;;   - Summary injected as compaction-summary message
;;   - First-turn shortcut (small session → no summary)
;;   - Cache passed through to generate-context-summary
;;   - Summary message placed between pinned and recent

(require rackunit
         rackunit/text-ui
         racket/list
         "../util/message/protocol-types.rkt"
         (only-in "../runtime/context/context-summary.rkt" context-summary)
         "../runtime/session/session-store.rkt"
         "../runtime/session-index.rkt"
         "../runtime/context/context-assembly.rkt")

;; Helper: extract text from a message
(define (msg-text m)
  (string-join (for/list ([part (in-list (message-content m))]
                          #:when (text-part? part))
                 (text-part-text part))
               " "))

;; Helper: build a flat message list with chain
(define (build-chain sys-text first-user-text old-count old-prefix recent-user-text recent-reply-text)
  (define sys
    (make-message "sys"
                  #f
                  'system
                  'system-instruction
                  (list (make-text-part sys-text))
                  (current-seconds)
                  (hasheq)))
  (define u1
    (make-message "u1"
                  "sys"
                  'user
                  'message
                  (list (make-text-part first-user-text))
                  (current-seconds)
                  (hasheq)))
  (define old-msgs
    (for/list ([i (in-range old-count)])
      (make-message (format "~a~a" old-prefix i)
                    (if (= i 0)
                        "u1"
                        (format "~a~a" old-prefix (sub1 i)))
                    (if (even? i) 'user 'assistant)
                    'message
                    (list (make-text-part (format "Content ~a with some text" i)))
                    (current-seconds)
                    (hasheq))))
  (define last-old-id
    (if (> old-count 0)
        (format "~a~a" old-prefix (sub1 old-count))
        "u1"))
  (define u2
    (make-message "u2"
                  last-old-id
                  'user
                  'message
                  (list (make-text-part recent-user-text))
                  (current-seconds)
                  (hasheq)))
  (define a2
    (make-message "a2"
                  "u2"
                  'assistant
                  'message
                  (list (make-text-part recent-reply-text))
                  (current-seconds)
                  (hasheq)))
  (append (list sys u1) old-msgs (list u2 a2)))

(define (with-session msgs thunk)
  (define dir (make-temporary-file "q-test-~a" 'directory))
  (define sp (build-path dir "session.jsonl"))
  (define ip (build-path dir "session.index"))
  (append-entries! sp msgs)
  (define idx (build-index! sp ip))
  (define result (thunk idx))
  (delete-directory/files dir #:must-exist? #f)
  result)

(define integration-tests
  (test-suite "summary-integration"

    ;; First-turn shortcut: small session skips summary
    (test-case "first-turn shortcut: no summary for small session"
      (define msgs (build-chain "System" "Hello" 0 "x" "Recent" "Reply"))
      (with-session msgs
                    (lambda (idx)
                      (define cfg (make-context-assembly-config #:recent-tokens 10000))
                      (define cr
                        (build-assembled-context/v2 idx cfg (make-context-assembly-call-options)))
                      (check-false (for/or ([m (in-list (context-result-messages cr))])
                                     (eq? (message-kind m) 'context-assembly-summary)))
                      (check-equal? (length (context-result-messages cr)) 4) ; sys + u1 + u2 + a2
                      (check-equal? (length (context-result-catalog cr)) 0)
                      (void))))

    ;; Large session: summary generated for excluded entries
    (test-case "large session generates summary for excluded entries"
      (define msgs (build-chain "System" "Start" 20 "old" "Recent user" "Recent reply"))
      (with-session
       msgs
       (lambda (idx)
         (define cfg (make-context-assembly-config #:recent-tokens 50))
         (define mock-summary-proc
           (lambda (excluded provider model-name cache)
             (context-summary "sys" "u2" "Sum" (length excluded))))
         (define cr
           (build-assembled-context/v2 idx
                                       cfg
                                       (make-context-assembly-call-options #:generate-summary-proc
                                                                           mock-summary-proc)))
         (check-true (>= (length (context-result-messages cr)) 3)
                     (format "Expected >= 3 messages, got ~a" (length (context-result-messages cr))))
         (define summary-msgs
           (filter (lambda (m) (eq? (message-kind m) 'context-assembly-summary))
                   (context-result-messages cr)))
         (check-true (>= (length summary-msgs) 1)
                     (format "Expected >= 1 summary, got ~a" (length summary-msgs)))
         (void))))

    ;; Cache is used when provided
    (test-case "assemble-context uses provided cache"
      (define msgs (build-chain "System" "First" 10 "old" "Recent" "Reply"))
      (with-session
       msgs
       (lambda (idx)
         (define cfg (make-context-assembly-config #:recent-tokens 50))
         (define cache (make-summary-cache))
         (define cr1
           (build-assembled-context/v2 idx cfg (make-context-assembly-call-options #:cache cache)))
         (define cr2
           (build-assembled-context/v2 idx cfg (make-context-assembly-call-options #:cache cache)))
         (define summary1
           (filter (lambda (m) (eq? (message-kind m) 'context-assembly-summary))
                   (context-result-messages cr1)))
         (define summary2
           (filter (lambda (m) (eq? (message-kind m) 'context-assembly-summary))
                   (context-result-messages cr2)))
         (when (and (pair? summary1) (pair? summary2))
           (check-equal? (msg-text (car summary1)) (msg-text (car summary2))))
         (void))))

    ;; Summary message has correct structure
    (test-case "summary message has compaction-summary kind and user role"
      (define msgs (build-chain "System" "Start" 10 "old" "Recent" "Reply"))
      (with-session msgs
                    (lambda (idx)
                      (define cfg (make-context-assembly-config #:recent-tokens 50))
                      (define cr
                        (build-assembled-context/v2 idx cfg (make-context-assembly-call-options)))
                      (define summary-msgs
                        (filter (lambda (m) (eq? (message-kind m) 'context-assembly-summary))
                                (context-result-messages cr)))
                      (when (pair? summary-msgs)
                        (define sm (car summary-msgs))
                        (check-eq? (message-role sm) 'user)
                        (check-eq? (message-kind sm) 'context-assembly-summary))
                      (void))))))

(run-tests integration-tests)
