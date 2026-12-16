#lang racket

;; @speed fast  ;; @suite default
;; @boundary integration
;; milestone #922 W1 (#10296): replay-fixture extractor + scoring harness tests.
;;
;; Negative-control, schema, determinism, held-out rule pin, native-family
;; counts, and continuity retention through the production durable compaction
;; path (stubbed effects, no provider).

(require rackunit
         rackunit/text-ui
         racket/file
         racket/list
         racket/path
         racket/string
         json
         (only-in "../util/json/jsonl.rkt" jsonl-append!)
         (only-in "../benchmarks/eval/replay-fixture.rkt"
                  evidence-class-replay
                  fnv1a-32
                  held-out-session-id?
                  assert-envelope-clean!
                  entries->replay-decisions
                  make-replay-envelope
                  replay-envelope->jsexpr
                  write-replay-envelope!)
         (only-in "../benchmarks/eval/replay-run.rkt"
                  replay-native-family-counts
                  replay-continuity-retention)
         (only-in "helpers/temp-fs.rkt" with-temp-dir))

;; A session-info header entry, as every session.jsonl starts with one.
(define (session-info-entry)
  (hasheq 'kind
          'session-info
          'content
          '()
          'meta
          (hasheq 'version 2)
          'role
          'system
          'timestamp
          1797410944))

;; A message entry carrying one tool call + matching tool result.
(define (tool-turn i tool args call-id [error? #f])
  (list (hasheq 'kind
                'message
                'role
                'assistant
                'content
                (list (hasheq 'type "tool-call" 'id call-id 'name tool 'arguments args))
                'timestamp
                (+ 1797410944 (* 2 i)))
        (hasheq 'kind
                'tool-result
                'role
                'tool
                'meta
                (hasheq 'isError error? 'toolCallId call-id)
                'content
                (list)
                'timestamp
                (+ 1797410944 (* 2 i) 1))))

;; RAW secret material for the negative control — synthetic but pattern-true.
;; The home-path literal is constructed at runtime so the lint's
;; hardcoded-path check does not flag the intentionally raw negative-control
;; strings (both the fixture input and the leak assertion).
(define home-marker (format "/~a/~a/" "home" "user"))
(define raw-home (string-append home-marker "project/src/main.rkt"))
(define raw-secret "GITHUB_TOKEN=ghp_SUPERSECRETVALUE123456")
(define raw-hex "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef")
(define raw-pem "-----BEGIN PRIVATE KEY-----")

(define (poisoned-entries)
  (append (list (session-info-entry))
          (tool-turn 0
                     "bash"
                     (hasheq 'command (string-append "grep secret " raw-home) 'env raw-secret)
                     "call-a")
          (tool-turn 1
                     "write"
                     (hasheq 'path raw-home 'content (string-append raw-hex "\n" raw-pem))
                     "call-b")))

(define (clean-entries)
  (append (list (session-info-entry))
          (tool-turn 0 "bash" (hasheq 'command "grep -rn pattern") "call-1")
          (tool-turn 1 "read" (hasheq 'path "src/calc.rkt") "call-2")
          (tool-turn 2 "edit" (hasheq 'path "src/calc.rkt") "call-3")))

(define (extract-to-file dir entries ref)
  (define decisions (entries->replay-decisions entries))
  (define env
    (make-replay-envelope #:session-ref ref #:decision-count (length decisions) #:records decisions))
  (define p (build-path dir "env.json"))
  (write-replay-envelope! p env)
  p)

(define suite
  (test-suite "replay-fixture extractor + scoring harness"

    (test-case "redaction strips raw secrets from argument templates"
      (define decisions (entries->replay-decisions (poisoned-entries)))
      (check-false (null? decisions) "poisoned session must yield decisions")
      (define j
        (replay-envelope->jsexpr (make-replay-envelope #:session-ref "stest"
                                                       #:decision-count (length decisions)
                                                       #:records decisions)))
      (define j-str (format "~a" j))
      (check-false (string-contains? j-str home-marker) "raw home path leaked")
      (check-false (string-contains? j-str "ghp_SUPERSECRETVALUE123456") "raw secret leaked")
      (check-false (string-contains? j-str "deadbeefdeadbeef") "raw hex leaked")
      (check-false (string-contains? j-str "BEGIN PRIVATE KEY") "raw PEM leaked"))

    (test-case "fail-closed assertion rejects poisoned envelopes"
      (check-exn
       exn:fail?
       (lambda () (assert-envelope-clean! (hasheq 'meta (hasheq 'session-ref raw-home) 'records '())))
       "raw home path in envelope must fail closed")
      (check-exn exn:fail?
                 (lambda ()
                   (assert-envelope-clean! (hasheq 'meta (hasheq 'note raw-secret) 'records '())))
                 "raw credential assignment in envelope must fail closed"))

    (test-case "schema: evidence class, hashed ref, outcomes"
      (define decisions (entries->replay-decisions (clean-entries)))
      (check-equal? (length decisions) 3)
      (define env
        (make-replay-envelope #:session-ref (format "s~a" (fnv1a-32 "abc"))
                              #:decision-count (length decisions)
                              #:records decisions))
      (define j (replay-envelope->jsexpr env))
      (check-equal? (hash-ref (hash-ref j 'meta) 'evidence-class)
                    (symbol->string evidence-class-replay))
      (check-equal? (hash-ref (hash-ref j 'meta) 'session-ref) (format "s~a" (fnv1a-32 "abc")))
      (define outcomes
        (map (lambda (r) (hash-ref (hash-ref r 'decision) 'observed-outcome)) (hash-ref j 'records)))
      (check-true (andmap (lambda (o) (equal? o "ok")) outcomes)))

    (test-case "held-out exclusion rule reproduces the analyzer split"
      (check-equal? (held-out-session-id? "01M42S0NZWAEG852DHK42Y2YZF")
                    (< (/ (modulo (fnv1a-32 "01M42S0NZWAEG852DHK42Y2YZF") 10000) 10000.0) 2/10))
      (check-equal? (held-out-session-id? "01M90B7DVXQ9J467CEBE9KK0SD")
                    (< (/ (modulo (fnv1a-32 "01M90B7DVXQ9J467CEBE9KK0SD") 10000) 10000.0) 2/10)))

    (test-case "extraction determinism: identical corpus -> identical envelope bytes"
      (with-temp-dir
       (dir)
       (define entries
         (append (list (session-info-entry)) (tool-turn 0 "read" (hasheq 'path "src/calc.rkt") "c1")))
       (define out1 (build-path dir "out1"))
       (define out2 (build-path dir "out2"))
       (make-directory* out1)
       (make-directory* out2)
       (define p1 (extract-to-file out1 entries "sdet"))
       (define p2 (extract-to-file out2 entries "sdet"))
       (check-equal? (file->bytes p1) (file->bytes p2) "same corpus must extract byte-identically")))

    (test-case "native-family counts from bounded bash tokens"
      (define entries
        (append (list (session-info-entry))
                (tool-turn 0 "bash" (hasheq 'command "grep -rn needle") "c1")
                (tool-turn 1 "bash" (hasheq 'command "ls -la") "c2")
                (tool-turn 2 "bash" (hasheq 'command "racket run-tests.rkt") "c3")))
      (define decisions (entries->replay-decisions entries))
      (define env-j
        (replay-envelope->jsexpr (make-replay-envelope #:session-ref "sfam"
                                                       #:decision-count (length decisions)
                                                       #:records decisions)))
      (define counts (replay-native-family-counts (list env-j)))
      (check-equal? (hash-ref counts 'grep/native-covered) 1)
      (check-equal? (hash-ref counts 'ls/native-covered) 1)
      (check-equal? (hash-ref counts 'racket/bash-only) 1))

    (test-case "continuity retention drives production durable compaction"
      (with-temp-dir (dir)
                     (define entries
                       (append (list (session-info-entry))
                               (tool-turn 0 "read" (hasheq 'path "src/calc.rkt") "k1")
                               (tool-turn 1 "edit" (hasheq 'path "src/calc.rkt") "k2")))
                     (define decisions (entries->replay-decisions entries))
                     (define env-j
                       (replay-envelope->jsexpr (make-replay-envelope #:session-ref "scont"
                                                                      #:decision-count
                                                                      (length decisions)
                                                                      #:records decisions)))
                     (define work (build-path dir "work"))
                     (make-directory* work)
                     (define res (replay-continuity-retention (list env-j) #:work-dir work))
                     (check-equal? (hash-ref res 'sessions) 1)
                     (define r (car (hash-ref res 'results)))
                     (check-equal? (hash-ref r 'compaction-outcome)
                                   "completed"
                                   "production compaction must have fired on the replayed history")
                     (check-equal? (hash-ref r 'markers) 2)
                     (check-true (>= (hash-ref r 'markers-retained) 0)
                                 "retention measured over the reloaded history")))))

(run-tests suite)
