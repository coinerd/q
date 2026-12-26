#lang racket

;; tests/test-v10311-streaming-compat.rkt — W12 streaming-compatibility qualification
;;
;; Offline qualification of indexed multi-tool streaming compatibility:
;; single/multiple calls per frame, fragmented and interleaved arguments,
;; malformed/conflicting/incomplete/unbounded batch rejection, mixed tool
;; outcomes and subsequent model turns, plus full 18-run production-driver
;; rehearsal with manifest-derived live-equivalent limits.

(require json
         racket/file
         racket/runtime-path
         rackunit
         (only-in "../llm/model.rkt" make-stream-chunk stream-chunk-tool-call-deltas)
         (only-in "../llm/openai-compatible.rkt" normalize-openai-chunk)
         (only-in "../llm/stream.rkt" accumulate-tool-call-deltas)
         (only-in "../agent/stream-reducer.rkt" classify-chunk)
         (only-in "../benchmarks/eval/v10311-driver.rkt"
                  run-v10311-campaign!
                  current-v10311-clock
                  current-v10311-ancestry-check
                  v10311-manifest-limits)
         (only-in "../benchmarks/eval/campaign-accounting.rkt"
                  current-campaign-limits
                  current-campaign-permit-hook)
         "helpers/v10311-loopback.rkt")

(define-runtime-path fixture-dir "fixtures/v10311-campaign")
(define manifest-path (build-path fixture-dir "MANIFEST.json"))
(define auth-path (build-path fixture-dir "AUTHORIZATION.json"))
(define review-path (build-path fixture-dir "REVIEW.md"))
(define auth (call-with-input-file auth-path read-json))
(define manifest (call-with-input-file manifest-path read-json))
(define fixed-clock (lambda () (* 1000 (+ (hash-ref auth 'grant_unix) 60))))
(define pinned-ancestry
  (lambda (sha head)
    (and (equal? sha (hash-ref auth 'qualified_implementation_sha256))
         (string? head)
         (regexp-match? #px"^[0-9a-f]{40}$" head))))

(define transport
  (hasheq 'strict?
          #t
          'q-request-id
          "q-req-1"
          'native-request-id
          "native-1"
          'native-response-id
          "resp-1"
          'endpoint
          "http://127.0.0.1:9/api/coding/paas/v4"
          'max-tokens
          3333))

(define (frame deltas #:finish [finish 'null] #:usage [usage 'null])
  (hasheq
   'id
   "resp-1"
   'model
   "glm-5.3-flash"
   'choices
   (list (hasheq 'index 0 'finish_reason finish 'delta (hasheq 'role "assistant" 'tool_calls deltas)))
   'usage
   usage))

(define (delta idx id name args)
  (hasheq 'index idx 'id id 'type "function" 'function (hasheq 'name name 'arguments args)))

(define (normalize raw)
  (normalize-openai-chunk raw #:requested-model "glm-5.3-flash" #:transport transport))

(test-case "strict adapter preserves multiple indexed tool deltas per frame"
  (define c
    (normalize (frame (list (delta 0 "call-a" "read" "{\"path\":\"a\"}")
                            (delta 1 "call-b" "read" "{\"path\":\"b\"}")))))
  (define deltas (stream-chunk-tool-call-deltas c))
  (check-equal? (length deltas) 2)
  (check-equal? (map (lambda (d) (hash-ref d 'index)) deltas) '(0 1))
  (check-equal? (accumulate-tool-call-deltas (list c))
                (list (hasheq 'id "call-a" 'name "read" 'arguments "{\"path\":\"a\"}")
                      (hasheq 'id "call-b" 'name "read" 'arguments "{\"path\":\"b\"}")))
  (check-equal? (length (filter (lambda (p) (eq? (car p) 'tool-call-delta)) (classify-chunk c))) 2))

(test-case "fragmented and interleaved arguments accumulate exactly once per call"
  (define chunks
    (list (normalize (frame (list (delta 0 "call-a" "edit" "{\"path\":\"a\","))))
          (normalize (frame (list (delta 1 "call-b" "read" "{\"path\":\"b\"}"))))
          (normalize (frame (list (delta 0 "" "" "\"old\":\"x\"}"))))
          (normalize (frame '()
                            #:finish "tool_calls"
                            #:usage (hasheq 'prompt_tokens
                                            10
                                            'completion_tokens
                                            5
                                            'completion_tokens_details
                                            (hasheq 'reasoning_tokens 2))))))
  (check-equal? (accumulate-tool-call-deltas chunks)
                (list (hasheq 'id "call-a" 'name "edit" 'arguments "{\"path\":\"a\",\"old\":\"x\"}")
                      (hasheq 'id "call-b" 'name "read" 'arguments "{\"path\":\"b\"}"))))

(test-case "strict adapter rejects malformed, duplicate-index and unbounded batches"
  (check-exn
   exn:fail?
   (lambda ()
     (normalize
      (frame
       (list
        (hasheq 'id "call-a" 'type "function" 'function (hasheq 'name "read" 'arguments "{}")))))))
  (check-exn exn:fail?
             (lambda ()
               (normalize (frame (list (delta 0 "call-a" "read" "{}")
                                       (delta 0 "call-b" "read" "{}"))))))
  (check-exn exn:fail?
             (lambda ()
               (normalize (frame (for/list ([i (in-range 65)])
                                   (delta i (format "c-~a" i) "read" "{}")))))))

(define (fresh-path suffix)
  (define p
    (build-path (find-system-path 'temp-dir)
                (format "q-v10311-w12-~a-~a" suffix (random 1000000000))))
  (when (file-exists? p)
    (delete-file p))
  p)

(define (run-18-run-rehearsal mode)
  (define root (fresh-path (format "ws-~a" mode)))
  (make-directory* root)
  (define consumption (fresh-path (format "consume-~a" mode)))
  (define count (box 0))
  (define ids (box '()))
  (define ceilings (hash-ref manifest 'ceilings))
  (define limits
    (v10311-manifest-limits ceilings
                            '()
                            (hash-ref auth 'grant_unix)
                            (current-inexact-monotonic-milliseconds)))
  (define report
    (call-with-v10311-loopback
     (lambda (endpoint)
       (parameterize ([current-v10311-clock fixed-clock]
                      [current-v10311-ancestry-check pinned-ancestry]
                      [current-campaign-limits limits]
                      [current-campaign-permit-hook (lambda (id)
                                                      (set-box! ids (append (unbox ids) (list id))))])
         (run-v10311-campaign! #:manifest manifest-path
                               #:authorization auth-path
                               #:review review-path
                               #:workspace-root root
                               #:consumption-record consumption
                               #:out (fresh-path "failure.json")
                               #:simulated? #t
                               #:rehearsal-endpoint endpoint)))
     #:stream-mode mode
     #:count-box count
     #:id-box ids))
  (check-equal? (hash-ref report 'run-count) 18)
  (check-equal? (hash-ref report 'evidence-class) "deterministic-fixture")
  (check-true (hash-ref report 'accounting-integrity))
  (check-false (hash-ref report 'combine-with-original))
  (check-equal? (length (hash-ref report 'runs)) 9)
  (check-true (> (unbox count) 100))
  (for ([pair (in-list (hash-ref report 'runs))])
    (define runs (hash-ref pair 'runs))
    (check-equal? (length runs) 2)
    (check-equal? (sort (map (lambda (r) (hash-ref r 'arm)) runs) string<?) '("OFF" "ON"))
    ;; Counterbalanced ledger arms: exactly one B and one T per pair.
    (check-equal? (sort (map (lambda (r) (hash-ref r 'ledger-arm)) runs) string<?) '("B" "T"))
    (define totals (hash-ref pair 'totals))
    (check-equal? (hash-ref totals 'unresolved) 0)
    (check-equal? (hash-ref totals 'physical-requests) (hash-ref totals 'completed-streams))
    (check-equal? (hash-ref totals 'provider-quota) (hash-ref totals 'completed-streams))
    (check-false (hash-ref totals 'spend-usd)))
  (check-equal? (hash-ref (call-with-input-file consumption read-json) 'single_use) #t)
  report)

(for ([mode '(indexed multi-frame fragmented-interleaved)])
  (test-case (format "18-run production rehearsal with ~a tool-call frames" mode)
    (run-18-run-rehearsal mode)))

(for ([mode '(malformed-batch conflict-batch incomplete-batch unbounded-batch)])
  (test-case (format "loopback rejection of ~a fails closed with durable evidence" mode)
    (define root (fresh-path (format "fault-~a" mode)))
    (make-directory* root)
    (define consumption (fresh-path (format "consume-fault-~a" mode)))
    (define failure (fresh-path (format "failure-~a" mode)))
    (define exn
      (with-handlers ([exn:fail? values])
        (call-with-v10311-loopback (lambda (endpoint)
                                     (parameterize ([current-v10311-clock fixed-clock]
                                                    [current-v10311-ancestry-check pinned-ancestry])
                                       (run-v10311-campaign! #:manifest manifest-path
                                                             #:authorization auth-path
                                                             #:review review-path
                                                             #:workspace-root root
                                                             #:consumption-record consumption
                                                             #:out failure
                                                             #:simulated? #t
                                                             #:rehearsal-endpoint endpoint)))
                                   #:faults (hasheq 1 mode)
                                   #:stream-mode 'indexed)
        #f))
    (check-true (exn:fail? exn))
    (define report (call-with-input-file failure read-json))
    (check-equal? (hash-ref report 'schema) "q-v10311-failure-v1")
    (check-equal? (hash-ref report 'status) "failed")
    (define detail (hash-ref (hash-ref report 'failure) 'detail))
    (if (hash-has-key? detail 'physical-requests)
        (begin
          (check-equal? (hash-ref detail 'completed) 0)
          (check-equal? (hash-ref detail 'physical-requests) 1)
          (check-true (>= (hash-ref detail 'settled-failures) 1)))
        (check-true (hash-has-key? detail 'stage)))
    (define text (with-output-to-string (lambda () (write report))))
    (check-false (regexp-match? #px"(?i:bearer|api[-_]?key|secret|password)" text))))
