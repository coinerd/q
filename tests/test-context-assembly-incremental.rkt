#lang racket

;; @speed fast
;; @suite default
;; @boundary unit

;; W2: incremental context assembly must be observationally identical to a full
;; assembly for growing, branching, and compacted histories.

(require rackunit
         racket/list
         racket/string
         (only-in "../runtime/context-assembly/context-floor.rkt"
                  build-tiered-context
                  tiered-context->message-list
                  tiered-context-tier-a
                  tiered-context-cache
                  extend-tiered-context)
         (only-in "../runtime/context-assembly/turn-context.rkt" assemble-context/pure)
         (only-in "../runtime/session/session-config.rkt" hash->session-config)
         (only-in "../util/message/message.rkt"
                  make-message
                  message-id
                  message-role
                  message-kind
                  message-content)
         (only-in "../util/content/content-parts.rkt"
                  make-text-part
                  make-tool-call-part
                  make-tool-result-part
                  text-part?
                  text-part-text)
         (only-in "../runtime/working-set.rkt" make-working-set working-set-add!)
         (only-in "../util/hook-types.rkt" hook-pass)
         (only-in "../util/version.rkt" q-version))

(define (msg id role kind parts [parent-id #f])
  (make-message id parent-id role kind parts 0 (hasheq)))

(define (text-message id text [role 'user])
  (msg id role 'message (list (make-text-part text))))

(define (tool-outcome id ok?)
  (list
   (msg (string-append "call-" id)
        'assistant
        'message
        (list (make-tool-call-part (string-append "call-" id)
                                   "read"
                                   (hasheq 'path (format "/repo/.planning/PLAN-v~a.md" q-version)))))
   (msg (string-append "result-" id)
        'tool
        'tool-result
        (list (make-tool-result-part (string-append "call-" id) (if ok? "ok" "not found") (not ok?)))
        (string-append "call-" id))))

(define cfg-hash
  (hash 'repo-root
        "/repo"
        'planning-root
        "/repo/.planning"
        'project-dir
        "/repo"
        'tier-b-count
        20
        'tier-c-count
        4
        'max-tokens
        4096))

(define cfg (hash->session-config cfg-hash))

(define (message-ids messages)
  (map message-id messages))

(define (checkpoint-text messages)
  (define cp (findf (lambda (m) (equal? (message-id m) "op-checkpoint")) messages))
  (and cp (let ([part (findf text-part? (message-content cp))]) (and part (text-part-text part)))))

(define base-history
  (append (list (text-message "u1" "first user turn"))
          (tool-outcome "1" #t)
          (for/list ([i (in-range 10)])
            (text-message (format "f~a" i) (format "filler ~a" i)))
          (list (text-message "a1" "first assistant turn" 'assistant))))

(define tail-history
  (append (tool-outcome "2" #f)
          (list (text-message "u2" "second user turn")
                (text-message "a2" "second assistant turn" 'assistant))))

(define alternate-tail
  (list (text-message "u3" "forked user turn")
        (text-message "a3" "forked assistant turn" 'assistant)))

(define (assemble history
                  #:session [session #f]
                  #:state-aware? [state-aware? #f]
                  #:config [config cfg]
                  #:task-state [task-state #f]
                  #:conclusions [conclusions '()]
                  #:hook-dispatcher [hook-dispatcher #f])
  (define-values (messages _hook _tc)
    (assemble-context/pure history
                           config
                           #:session session
                           #:hook-dispatcher hook-dispatcher
                           #:state-aware? state-aware?
                           #:task-state (or task-state (and state-aware? 'implementing))
                           #:conclusions conclusions))
  messages)

(module+ test
  (test-case "incremental tiered context equals full build"
    (define-values (_messages _hook base-tc) (assemble-context/pure base-history cfg))
    (define cache (tiered-context-cache base-history 20 4 '() #f base-tc #f))
    (define extended (extend-tiered-context cache tail-history #:tier-b-count 20 #:tier-c-count 4))
    (check-true (and extended #t))
    (define expected
      (build-tiered-context (append base-history tail-history) #:tier-b-count 20 #:tier-c-count 4))
    (check-equal? (tiered-context->message-list extended) (tiered-context->message-list expected)))

  (test-case "session cache equals uncached assembly across growth"
    (define session (box 'session))
    (define first (assemble base-history #:session session))
    (check-equal? first (assemble base-history))
    (define grown (append base-history tail-history))
    (check-equal? (assemble grown #:session session) (assemble grown)))

  (test-case "branch mismatch falls back to full assembly"
    (define session (box 'session))
    (assemble base-history #:session session)
    (assemble (append base-history tail-history) #:session session)
    (define branched (append base-history alternate-tail))
    (check-equal? (assemble branched #:session session) (assemble branched)))

  (test-case "checkpoint injection and error episodes remain identical"
    (define session (box 'session))
    (define errors (append (tool-outcome "e1" #f) (tool-outcome "e2" #f) (tool-outcome "e3" #f)))
    (define history (append base-history errors))
    (check-equal? (assemble history #:session session) (assemble history)))

  (test-case "state-aware assembly cache equals uncached assembly"
    (define session (box 'session))
    (define first (assemble base-history #:session session #:state-aware? #t))
    (check-equal? first (assemble base-history #:state-aware? #t))
    (define grown (append base-history tail-history))
    (define cached (assemble grown #:session session #:state-aware? #t))
    (define fresh (assemble grown #:state-aware? #t))
    (check-equal? cached fresh))

  (test-case "working-set pins preserve full dynamic tier counts"
    (define history
      (for/list ([i (in-range 250)])
        (text-message (format "m~a" i) (format "message ~a" i))))
    (define pinned (list-ref history 1))
    (define source (take history 249))
    (define tail (drop history 249))
    (define ws (make-working-set))
    (working-set-add! ws "/repo/pinned.rkt" (message-id pinned) 10)
    (define ws-cfg (hash->session-config (hash-set cfg-hash 'working-set ws)))
    (define-values (_messages _hook base-tc) (assemble-context/pure source ws-cfg))
    (check-true (and base-tc #t))
    (define cache (tiered-context-cache source #f 4 (list pinned) #f base-tc #f))
    (define extended (extend-tiered-context cache tail))
    (define expected (build-tiered-context history #:working-set-messages (list pinned)))
    (check-equal? (message-ids (tiered-context->message-list extended))
                  (message-ids (tiered-context->message-list expected))))

  (test-case "state-aware cache uses the effective working set"
    (define outcomes (append-map (lambda (id) (tool-outcome id #t)) '("w1" "w2" "w3" "w4")))
    (define ws (make-working-set))
    (for ([id '("w1" "w2" "w3" "w4")])
      (working-set-add! ws (string-append "/repo/" id ".rkt") (string-append "result-" id) 10))
    (define ws-cfg (hash->session-config (hash-set cfg-hash 'working-set ws)))
    (define source outcomes)
    (define tail (list (text-message "after" "after")))
    (define session (box 'session))
    (assemble source #:session session #:state-aware? #t #:config ws-cfg #:task-state 'verification)
    (define-values (cached _cached-hook cached-tc)
      (assemble-context/pure (append source tail)
                             ws-cfg
                             #:session session
                             #:state-aware? #t
                             #:task-state 'verification))
    (define-values (fresh _fresh-hook fresh-tc)
      (assemble-context/pure (append source tail)
                             ws-cfg
                             #:state-aware? #t
                             #:task-state 'verification))
    (define relevant '("result-w1" "result-w2" "result-w3" "result-w4"))
    (define (relevant-pinned-ids tc)
      (filter (lambda (id) (member id relevant)) (message-ids (tiered-context-tier-a tc))))
    (check-equal? (relevant-pinned-ids cached-tc) (relevant-pinned-ids fresh-tc))
    (check-false (member "result-w1" (relevant-pinned-ids cached-tc))))

  (test-case "checkpoint correlations crossing the cache boundary remain exact"
    (define outcome (tool-outcome "x" #t))
    (define filler
      (for/list ([i (in-range 8)])
        (text-message (format "cp-f~a" i) (format "checkpoint filler ~a" i))))
    (define source (append (list (text-message "u0" "before")) filler (list (first outcome))))
    (define tail (append (list (second outcome)) (list (text-message "u1" "after"))))
    (define history (append source tail))
    (define session (box 'session))
    (assemble source #:session session)
    (define cached (assemble history #:session session))
    (define fresh (assemble history))
    (check-equal? (checkpoint-text cached) (checkpoint-text fresh))
    (check-true (regexp-match? #px"planning-authority" (or (checkpoint-text cached) ""))))

  (test-case "compaction summaries bypass incremental reuse"
    (define compact (msg "cmp" 'user 'compaction-summary (list (make-text-part "summary"))))
    (define filler
      (for/list ([i (in-range 8)])
        (text-message (format "cm-f~a" i) (format "compaction filler ~a" i))))
    (define source (append (list (text-message "u0" "before")) filler (list compact)))
    (define tail (list (text-message "u1" "after")))
    (define history (append source tail))
    (define session (box 'session))
    (assemble source #:session session)
    (check-equal? (assemble history #:session session) (assemble history)))

  (test-case "tier count changes fall back to full assembly"
    (define session (box 'session))
    (assemble base-history #:session session)
    (define changed (hash->session-config (hash-set cfg-hash 'tier-c-count 2)))
    (define grown (append base-history tail-history))
    (check-equal? (assemble grown #:session session #:config changed)
                  (assemble grown #:config changed)))

  (test-case "hook dispatch bypasses the session cache"
    (define session (box 'session))
    (define calls (box 0))
    (define dispatcher
      (lambda _args
        (set-box! calls (add1 (unbox calls)))
        (hook-pass)))
    (assemble base-history #:session session #:hook-dispatcher dispatcher)
    (define grown (append base-history tail-history))
    (check-equal? (assemble grown #:session session #:hook-dispatcher dispatcher)
                  (assemble grown #:hook-dispatcher dispatcher))
    (check-true (positive? (unbox calls)))))
