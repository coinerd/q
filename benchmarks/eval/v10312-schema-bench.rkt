#lang racket/base

;; benchmarks/eval/v10312-schema-bench.rkt — v1.03.12 P2 (E1/E3) offline measurement
;;
;; Measures serialized tool-schema composition, per-tool bytes, estimated
;; tokens (bytes/4, an estimate — never provider usage), and E1 CPU/allocation/
;; latency effects. No provider request, no credential, no campaign marker.
;; Historical r9 evidence is never read or modified.

(require json
         racket/file
         racket/list
         racket/port
         racket/set
         (only-in "../../tools/registry.rkt"
                  make-tool-registry
                  list-tools-jsexpr
                  list-active-tools
                  tool->jsexpr)
         (only-in "../../tools/registry-defaults.rkt"
                  register-default-tools!)
         (only-in "../../tools/permission-gate.rkt"
                  make-default-permission-config
                  make-permissive-permission-config
                  permission-config-auto-approved-tools
                  conclusively-unavailable-tool-names
                  permission-config-deny-all-approvals?)
         (only-in "../../runtime/worker-tool-advertisement.rkt"
                  project-unavailable-tools)
         (only-in "real-provider.rkt"
                  make-controlled-config
                  make-controlled-permission-config))

(provide compact-json-bytes
         schema-surface-summary
         controlled-projection-measurement
         e1-serialization-measurement
         controlled-permission-config
         v10312-schema-measurement)

(define (compact-json-bytes v)
  (bytes-length (jsexpr->bytes v)))

(define (schema-name s)
  (define fn (hash-ref s 'function #f))
  (hash-ref (or fn s) 'name "unknown"))

(define (schema-surface-summary schemas)
  (define per-tool
    (sort (map (lambda (s) (cons (schema-name s) (compact-json-bytes s))) schemas)
          string<?
          #:key car))
  (define total (for/sum ([p (in-list per-tool)]) (cdr p)))
  (hasheq 'tools (length per-tool)
          'bytes total
          'estimated-tokens (ceiling (/ total 4))
          'per-tool
          (for/list ([p (in-list per-tool)])
            (hasheq 'name (car p) 'bytes (cdr p)
                    'estimated-tokens (ceiling (/ (cdr p) 4))))))

;; The controlled r9 campaign advertised 36 default tools while auto-approving
;; only five ("read" "edit" "write" "bash" "set-task-state"). Under its strict
;; deny-all callback, 29 further tools have no approval path; the two
;; spawn-* tools retain tool-owned approval and must remain advertised.
(define (controlled-permission-config)
  (make-controlled-permission-config
   (make-controlled-config #:authorized? #t
                           #:tool-set '("read" "edit" "write" "bash" "set-task-state"))))

(define (controlled-projection-measurement [reg (make-tool-registry)])
  (register-default-tools! reg)
  (define full (list-tools-jsexpr reg))
  (define pc (controlled-permission-config))
  (define unavailable (conclusively-unavailable-tool-names pc (map schema-name full)))
  (define projected (project-unavailable-tools full unavailable))
  (define full-summary (schema-surface-summary full))
  (define projected-summary (schema-surface-summary projected))
  (define saved-bytes (- (hash-ref full-summary 'bytes)
                         (hash-ref projected-summary 'bytes)))
  (hasheq 'permission-config
          (hasheq 'auto-approved
                  (sort (set->list (permission-config-auto-approved-tools pc)) string<?)
                  'deny-all-approvals?
                  (permission-config-deny-all-approvals? pc))
          'full full-summary
          'projected projected-summary
          'conclusively-unavailable-count (set-count unavailable)
          'conclusively-unavailable-names (sort (set->list unavailable) string<?)
          'saved-bytes saved-bytes
          'saved-bytes-pct (exact->inexact (/ saved-bytes (hash-ref full-summary 'bytes)))
          'estimated-saved-tokens (- (hash-ref full-summary 'estimated-tokens)
                                     (hash-ref projected-summary 'estimated-tokens))
          'interactive-policy-denies-none?
          (zero? (set-count
                  (conclusively-unavailable-tool-names
                   (make-permissive-permission-config)
                   (map schema-name full))))))

;; E1: cached generation-keyed serialization vs uncached reference.
;; Reports CPU ms, allocated bytes (current-memory-use cumulative delta) and
;; real ms separately over repeated turns.
(define (e1-serialization-measurement [iterations 1000])
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define reference-tools (list-active-tools reg))
  (define (uncached) (map tool->jsexpr reference-tools))
  (define (cached) (list-tools-jsexpr reg))
  ;; Warm the cache and settle the allocator.
  (void (cached))
  (collect-garbage 'major)
  (define (measure thunk)
    (define before-bytes (current-memory-use 'cumulative))
    (define-values (results cpu-ms real-ms gc-ms) (time-apply thunk '()))
    (define after-bytes (current-memory-use 'cumulative))
    (hasheq 'cpu-ms cpu-ms
            'real-ms real-ms
            'gc-ms gc-ms
            'allocated-bytes (- after-bytes before-bytes)
            'checksum (bytes-length (jsexpr->bytes (first results)))))
  (define cached-m (measure (lambda ()
                              (for ([i (in-range iterations)]) (void (cached)))
                              (cached))))
  (define uncached-m (measure (lambda ()
                                (for ([i (in-range iterations)]) (void (uncached)))
                                (uncached))))
  (hasheq 'iterations iterations
          'tools (length reference-tools)
          'cached cached-m
          'uncached uncached-m
          'cpu-saved-ms (- (hash-ref uncached-m 'cpu-ms) (hash-ref cached-m 'cpu-ms))
          'allocated-saved-bytes (- (hash-ref uncached-m 'allocated-bytes)
                                    (hash-ref cached-m 'allocated-bytes))))

(define (v10312-schema-measurement)
  (hasheq 'schema "v10312-schema-measurement-v1"
          'live-calls 0
          'credential-used? #f
          'e3 (controlled-projection-measurement)
          'e1 (e1-serialization-measurement)))

(module+ main
  (write-json (v10312-schema-measurement))
  (newline))
