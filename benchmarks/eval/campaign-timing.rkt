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
         timeout-candidate
         timeout-candidate?
         timeout-candidate-clock
         timeout-candidate-measured-ms
         timeout-candidate-ceiling-ms
         timeout-candidate-remaining-ms
         governing-timeout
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

;; One candidate deadline: an allowlisted clock, its measured duration and its
;; ceiling, all in the same (integer millisecond) domain. Governing-clock
;; attribution and typed diagnostics derive from this single representation.
(struct timeout-candidate (clock measured-ms ceiling-ms) #:transparent)
(define (timeout-candidate-remaining-ms c)
  (- (timeout-candidate-ceiling-ms c) (timeout-candidate-measured-ms c)))

(define CLOCK-PRIORITY
  '("per-run-model" "cumulative-model" "per-arm-execution" "campaign-elapsed"))

;; Smallest remaining wins; deterministic priority order resolves exact ties.
;; Callers partition candidates by clock domain: outer execution deadlines
;; never receive model-time candidates, while provider-attempt deadlines do.
(define (governing-timeout candidates)
  (define cs (filter timeout-candidate? candidates))
  (unless (pair? cs)
    (error 'governing-timeout "no timeout candidates"))
  (define (priority clock)
    (for/first ([p (in-list CLOCK-PRIORITY)]
                [i (in-naturals)]
                #:when (equal? p clock))
      i))
  (for/fold ([best (car cs)])
            ([c (in-list (cdr cs))])
    (define br (timeout-candidate-remaining-ms best))
    (define cr (timeout-candidate-remaining-ms c))
    (cond
      [(< cr br) c]
      [(> cr br) best]
      [(< (or (priority (timeout-candidate-clock c)) 99)
          (or (priority (timeout-candidate-clock best)) 99))
       c]
      [else best])))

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
  (define (safe-ms v)
    (if (and (real? v) (>= v 0))
        (inexact->exact (floor v))
        0))
  (define safe-measured (safe-ms measured))
  (define safe-ceiling (safe-ms ceiling))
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
