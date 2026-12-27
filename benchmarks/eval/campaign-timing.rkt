#lang racket/base

;; benchmarks/eval/campaign-timing.rkt — single authoritative timing arithmetic
;; and typed, bounded, redacted timeout diagnostics for controlled campaigns.
;;
;; v1.03.13 timing wave: separates the 60,000 ms per-run model budget (actual
;; cumulative provider-attempt duration, including failed attempts) from the
;; 300,000 ms per-arm execution deadline (local tools, sandbox setup,
;; verification and evidence collection). Historical manifests (timing_version 1)
;; retain their original conflated semantics via versioned limits in the driver.

(provide attempt-model-time
         exn:fail:q-timeout?
         exn:fail:q-timeout
         q-timeout-clock
         q-timeout-phase
         q-timeout-measured-ms
         q-timeout-ceiling-ms
         TIMEOUT-CLOCKS
         TIMEOUT-PHASES
         campaign-timeout-diagnostic
         raise-campaign-timeout!
         current-campaign-execution-phase
         current-campaign-timeout-clock
         current-campaign-local-delay-hook)

;; Single authoritative model-time summation over attempt rows (including
;; failed attempts); both start-ms and end-ms are always settled durably.
(define (attempt-model-time attempts)
  (for/sum ([row (in-list (if (list? attempts) attempts '()))])
    (define a (hash-ref row 'start-ms #f))
    (define b (hash-ref row 'end-ms #f))
    (if (and (integer? a) (integer? b) (>= b a))
        (- b a)
        0)))

(struct exn:fail:q-timeout exn:fail (clock phase measured-ms ceiling-ms) #:transparent)
(define q-timeout-clock exn:fail:q-timeout-clock)
(define q-timeout-phase exn:fail:q-timeout-phase)
(define q-timeout-measured-ms exn:fail:q-timeout-measured-ms)
(define q-timeout-ceiling-ms exn:fail:q-timeout-ceiling-ms)

(define TIMEOUT-CLOCKS
  '("per-run-model" "per-arm-execution" "cumulative-model" "campaign-elapsed"))
(define TIMEOUT-PHASES
  '("sandbox-setup" "local-tools" "provider-attempt" "verification"
    "evidence-collection" "pre-dispatch" "interrupted-settlement"))

(define (campaign-timeout-diagnostic e)
  (if (exn:fail:q-timeout? e)
      (hasheq 'timeout-clock (q-timeout-clock e)
              'timeout-phase (q-timeout-phase e)
              'timeout-measured-ms (q-timeout-measured-ms e)
              'timeout-ceiling-ms (q-timeout-ceiling-ms e))
      (hasheq)))

(define (raise-campaign-timeout! clock phase measured ceiling)
  (define safe-clock (if (member clock TIMEOUT-CLOCKS) clock "per-arm-execution"))
  (define safe-phase (if (member phase TIMEOUT-PHASES) phase "local-tools"))
  (define safe-measured (if (and (integer? measured) (>= measured 0)) measured 0))
  (define safe-ceiling (if (and (integer? ceiling) (>= ceiling 0)) ceiling 0))
  (raise (exn:fail:q-timeout
          (format "campaign ~a timeout: ~a ms exceeds ~a ms in ~a"
                  safe-clock safe-measured safe-ceiling safe-phase)
          (current-continuation-marks)
          safe-clock safe-phase safe-measured safe-ceiling)))

(define current-campaign-execution-phase
  (make-parameter
   "local-tools"
   (lambda (v)
     (define s (cond [(symbol? v) (symbol->string v)] [(string? v) v] [else "local-tools"]))
     (if (member s TIMEOUT-PHASES) s "local-tools"))))

(define current-campaign-timeout-clock
  (make-parameter
   "per-arm-execution"
   (lambda (v)
     (if (member v TIMEOUT-CLOCKS) v "per-arm-execution"))))

;; Deterministic test seam for simulating local operation / verification work
;; without real sleeps. Production leaves it #f.
(define current-campaign-local-delay-hook (make-parameter #f))
