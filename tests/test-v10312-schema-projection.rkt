#lang racket

;; @covers tools/registry.rkt
;; @covers tools/permission-gate.rkt
;; @covers runtime/worker-tool-advertisement.rkt
;; @covers benchmarks/eval/v10312-schema-bench.rkt

;; @speed fast
;; @suite default
;; @boundary unit

;; P2 (E1) and E3: serialized tool-schema caching differential tests
;; and default-OFF policy-aware projection with zero unauthorized exposure.

(require json
         racket/file
         racket/list
         racket/runtime-path
         racket/set
         rackunit
         "../tools/registry.rkt"
         "../tools/registry-defaults.rkt"
         (only-in "../tools/tool.rkt" make-tool)
         (only-in "../tools/tool-classification.rkt" tool-name-tool-owned-approval?)
         "../tools/tool-struct.rkt"
         "../tools/permission-gate.rkt"
         "../runtime/worker-tool-advertisement.rkt"
         "../benchmarks/eval/v10312-discriminating-workloads.rkt"
         "../benchmarks/eval/v10312-schema-bench.rkt")

(define (reference-schemas reg)
  (map tool->jsexpr (list-active-tools reg)))

(define (schema-name s)
  (hash-ref (hash-ref s 'function s) 'name "unknown"))

(test-case "E1 cached schema serialization matches uncached reference across mutations"
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define cached (list-tools-jsexpr reg))
  (check-equal? cached (reference-schemas reg))
  ;; Repeated reads reuse the immutable cached list.
  (check-eq? cached (list-tools-jsexpr reg))
  (check-equal? (list-active-tools-jsexpr reg) cached)
  ;; register-tool! invalidates.
  (register-tool! reg
                  (make-tool "probe-tool" "probe" (hasheq 'type "object" 'properties (hasheq)) void))
  (check-equal? (list-tools-jsexpr reg) (reference-schemas reg))
  (check-false (not (member "probe-tool" (map schema-name (list-tools-jsexpr reg)))))
  ;; set-active-tools! invalidates in both directions.
  (set-active-tools! reg '("read" "edit" "bash" "probe-tool"))
  (check-equal? (list-tools-jsexpr reg) (reference-schemas reg))
  (check-equal? (length (list-tools-jsexpr reg)) 4)
  (set-active-tools! reg #f)
  (check-equal? (list-tools-jsexpr reg) (reference-schemas reg))
  ;; unregister-tool! invalidates.
  (unregister-tool! reg "probe-tool")
  (check-equal? (list-tools-jsexpr reg) (reference-schemas reg))
  (check-false (member "probe-tool" (map schema-name (list-tools-jsexpr reg)))))

(test-case "E3 default-OFF projection preserves full surface and registry integrity"
  (check-false (current-policy-tool-projection-enabled))
  (check-true (set-empty? (current-conclusively-unavailable-tools)))
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define before (map tool-name (list-active-tools reg)))
  (define full (list-tools-jsexpr reg))
  (check-equal? (length full) 36)
  (check-equal? (map tool-name (list-active-tools reg)) before)
  (check-equal? (length ((make-provider-tool-projector reg (hasheq) #f) full '())) 36))

(test-case "E3 projection removes only conclusively unavailable tools"
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define full (list-tools-jsexpr reg))
  (define pc (controlled-permission-config))
  (check-true (permission-config-deny-all-approvals? pc))
  (define unavailable (conclusively-unavailable-tool-names pc (map schema-name full)))
  (check-equal? (set-count unavailable) 29)
  (define log-box (box '()))
  (define projected
    (parameterize ([current-policy-tool-projection-enabled #t]
                   [current-conclusively-unavailable-tools unavailable]
                   [current-provider-tool-surface-log log-box])
      ((make-provider-tool-projector reg (hasheq) #f) full '())))
  (check-equal? (length projected) 7)
  (check-equal? (sort (map schema-name projected) string<?)
                '("bash" "edit" "read" "set-task-state" "spawn-subagent" "spawn-subagents" "write"))
  ;; Surface log proves the projection was actually applied.
  (check-equal? (length (unbox log-box)) 1)
  (define entry (first (unbox log-box)))
  (check-equal? (hash-ref entry 'before) 36)
  (check-equal? (hash-ref entry 'after) 7)
  (check-equal? (hash-ref entry 'before-bytes) 26819)
  (check-equal? (hash-ref entry 'after-bytes) 7094)
  (check-equal? (length (hash-ref entry 'removed-names)) 29)
  ;; Registry is unchanged; execution-time authorization still applies.
  (check-equal? (length (list-tools-jsexpr reg)) 36)
  (for ([s (in-list projected)])
    (define name (schema-name s))
    (check-false (and (member name '("spawn-subagent" "spawn-subagents"))
                      (set-member? unavailable name)))
    (unless (tool-name-tool-owned-approval? name)
      (check-false (tool-needs-approval? pc name))))
  ;; Interactive/permissive policies never qualify for projection.
  (check-true (set-empty? (conclusively-unavailable-tool-names (make-interactive-permission-config)
                                                               (map schema-name full))))
  (check-true (set-empty? (conclusively-unavailable-tool-names (make-permissive-permission-config)
                                                               (map schema-name full)))))

(test-case "E3 approval-requiring tools are preserved when approval remains possible"
  (define pc
    (make-default-permission-config #:auto-approved (set "read")
                                    #:needs-approval (set "bash" "write")
                                    #:callback (lambda (tool-name args) #t)
                                    #:policy-mode 'strict))
  (check-false (permission-config-deny-all-approvals? pc))
  (check-true (tool-needs-approval? pc "bash"))
  (check-true (set-empty? (conclusively-unavailable-tool-names pc '("read" "bash" "write" "edit"))))
  (check-equal?
   (project-unavailable-tools (list (hasheq 'type "function" 'function (hasheq 'name "read"))
                                    (hasheq 'type "function" 'function (hasheq 'name "bash"))
                                    (hasheq 'type "function" 'function (hasheq 'name "edit")))
                              (set "edit"))
   (list (hasheq 'type "function" 'function (hasheq 'name "read"))
         (hasheq 'type "function" 'function (hasheq 'name "bash")))))

(test-case "E3 measured surface savings and E1 separate CPU/allocation/latency effects"
  (define e3 (controlled-projection-measurement))
  (check-equal? (hash-ref e3 'conclusively-unavailable-count) 29)
  (check-equal? (hash-ref (hash-ref e3 'full) 'tools) 36)
  (check-equal? (hash-ref (hash-ref e3 'projected) 'tools) 7)
  (check-equal? (hash-ref e3 'saved-bytes)
                (- (hash-ref (hash-ref e3 'full) 'bytes) (hash-ref (hash-ref e3 'projected) 'bytes)))
  (check-true (> (hash-ref e3 'saved-bytes-pct) 0.7))
  (check-true (< (hash-ref e3 'saved-bytes-pct) 0.8))
  (check-true (hash-ref e3 'interactive-policy-denies-none?))
  (define e1 (e1-serialization-measurement 200))
  (check-equal? (hash-ref e1 'tools) 36)
  (check-equal? (hash-ref (hash-ref e1 'cached) 'checksum)
                (hash-ref (hash-ref e1 'uncached) 'checksum))
  (check-true (>= (hash-ref e1 'cpu-saved-ms) 0))
  (check-true (> (hash-ref e1 'allocated-saved-bytes) 0)))

(test-case "no-leak guard: projected settings preserve offline gate outcomes"
  (define run-full (b1-offline-gate-baseline))
  (define reg (make-tool-registry))
  (register-default-tools! reg)
  (define pc (controlled-permission-config))
  (define unavailable
    (conclusively-unavailable-tool-names pc (map schema-name (list-tools-jsexpr reg))))
  (define log-box (box '()))
  (define run-projected
    (parameterize ([current-policy-tool-projection-enabled #t]
                   [current-conclusively-unavailable-tools unavailable]
                   [current-provider-tool-surface-log log-box])
      ((make-provider-tool-projector reg (hasheq) #f) (list-tools-jsexpr reg) '())
      (b1-offline-gate-baseline)))
  (check-equal? (length (unbox log-box)) 1)
  (check-equal? (hash-ref (first (unbox log-box)) 'before) 36)
  (check-equal? (hash-ref (first (unbox log-box)) 'after) 7)
  (check-equal? (hash-ref run-projected 'schema-valid?) #t)
  (for ([key '(dw1 dw2 dw3 dw4)])
    (define a (hash-ref (hash-ref run-full 'scenarios) key))
    (define b (hash-ref (hash-ref run-projected 'scenarios) key))
    (for ([field '(off-arm-admitted? off-arm-gate-events
                                     pre-fix-refused?
                                     refusals
                                     admissions
                                     partial-refused?
                                     complete-admitted?
                                     refused?
                                     preflight-reason
                                     attempts)])
      (check-equal? (hash-ref b field (hash-ref a field 'absent)) (hash-ref a field 'absent)))))
