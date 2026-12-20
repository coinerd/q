#lang racket

;; W1 measurement-integrity tests: harness preview cost is a separate
;; attribution bucket, not q-local reasoning work and not provider wait.

(require rackunit
         (only-in racket/base void)
         "../benchmarks/mission/provider.rkt"
         "../benchmarks/mission/runner.rkt"
         (only-in "../llm/model.rkt" make-model-request)
         (only-in "../llm/provider.rkt" provider-send provider-stream))

(test-case "scripted provider records preview serialization separately"
  (define sp (make-scripted-provider (list (list (list 'text "done")))))
  (define req (make-model-request (list (hasheq 'role "user" 'content "hello")) #f #f))
  (void (provider-send (scripted-provider-impl sp) req))
  (define records (provider-call-records sp))
  (check-equal? (length records) 1)
  (for ([r (in-list records)])
    (check-true (hash-has-key? r 'preview-ms))
    (check-true (>= (hash-ref r 'preview-ms) 0.0)))
  (check-true (>= (provider-preview-ms sp) 0.0))
  (check-true (<= (provider-preview-ms sp) 1000.0)))

(test-case "streaming preview cost stays out of provider wait"
  ;; A large request makes preview serialization measurable; draining the
  ;; generator must not charge that serialization to provider wait.
  (define big (make-string 500000 #\x))
  (define sp (make-scripted-provider (list (list (list 'text "done")))))
  (define req (make-model-request (list (hasheq 'role "user" 'content big)) #f #f))
  (define gen (provider-stream (scripted-provider-impl sp) req))
  (let loop ()
    (define chunk (gen))
    (unless (not chunk)
      (loop)))
  (define records (provider-call-records sp))
  (check-equal? (length records) 1)
  (define r (car records))
  (check-true (> (hash-ref r 'preview-ms) (hash-ref r 'wait-ms)))
  (check-true (> (provider-preview-ms sp) (provider-wait-ms sp))))

(test-case "aggregate reports preview-corrected q-local without dropping legacy metric"
  (define round-hashes
    (for/list ([q (in-list '(100.0 200.0 300.0))]
               [p (in-list '(10.0 20.0 30.0))]
               [n (in-list '(1 2 3))])
      (hasheq 'wall-ms
              (+ q 50.0)
              'init-ms
              1.0
              'resume-ms
              #f
              'q-local-overhead-ms
              q
              'q-local-excl-preview-ms
              (- q p)
              'provider-preview-ms
              p
              'provider-wait-ms
              5.0
              'tool-coverage-ms
              2.0
              'turn-gap-p50-ms
              (* 10 n)
              'dispatch-latency-p50-ms
              1.0
              'cpu-ms
              q
              'gc-ms
              1.0
              'status
              'ok)))
  (define agg (aggregate-workload round-hashes #:rounds 3))
  (check-equal? (hash-ref agg 'q-local-overhead-ms-p50) 200.0)
  (check-equal? (hash-ref agg 'q-local-excl-preview-ms-p50) 180.0)
  (check-equal? (hash-ref agg 'provider-preview-ms-p50) 20.0))
