#lang racket/base

;; Provider-facing worker schemas: capture authority before callbacks, then
;; project the completed schema list without changing the shared registry.
(require racket/set
         racket/list
         json
         "../util/worker-tool-policy.rkt"
         (only-in "../util/capability.rkt" canonical-capabilities-snapshot capability-authorized?)
         (only-in "tool-coordinator.rkt" capabilities-for-tool-execution)
         (only-in "layer-adapters.rkt" merge-tool-lists lookup-tool tool-required-capability))

(provide make-provider-tool-projector
         current-policy-tool-projection-enabled
         current-conclusively-unavailable-tools
         current-provider-tool-surface-log
         project-unavailable-tools)

;; v1.03.12 E3: default-OFF policy-aware tool-schema projection. Both
;; parameters are runtime-owned (never derived from model/JSON), snapshotted
;; when the per-turn projector is constructed. The unavailable set must
;; contain only names conclusively denied by the applicable execution policy
;; (strict deny-all callback with no approval path). Tools with a possible
;; approval path, including tool-owned approval, are preserved.
(define current-policy-tool-projection-enabled (make-parameter #f))
(define current-conclusively-unavailable-tools (make-parameter (set)))

;; Optional diagnostic box for offline surface verification; #f by default.
(define current-provider-tool-surface-log (make-parameter #f))

;; Diagnostic-only per-schema wire byte sum; matches schema-surface-summary.
(define (canonical-schema-bytes schemas)
  (for/sum ([s (in-list schemas)])
    (bytes-length (jsexpr->bytes s))))

(define (schema-tool-name schema)
  (if (hash? schema)
      (let ([fn (if (equal? (hash-ref schema 'type #f) "function")
                    (hash-ref schema 'function #f)
                    schema)])
        (and (hash? fn) (hash-ref fn 'name #f)))
      #f))

(define (project-unavailable-tools schemas unavailable)
  (if (or (not unavailable) (set-empty? unavailable))
      schemas
      (filter (lambda (schema)
                (not (set-member? unavailable (schema-tool-name schema))))
              schemas)))

;; Capture execution authority immediately before the provider hook.
(define (make-provider-tool-projector reg config tool-list-proc)
  (define policy (current-worker-tool-policy))
  (define capabilities
    (and policy (canonical-capabilities-snapshot (capabilities-for-tool-execution config))))
  (define projection-enabled? (current-policy-tool-projection-enabled))
  (define unavailable (and projection-enabled? (current-conclusively-unavailable-tools)))
  (lambda (base-tools ext-tools)
    (define assembled
      (assemble-provider-tools base-tools ext-tools reg policy capabilities tool-list-proc))
    (define final-tools
      (if (and projection-enabled? unavailable)
          (project-unavailable-tools assembled unavailable)
          assembled))
    (define log-box (current-provider-tool-surface-log))
    (when (box? log-box)
      (define before-names (sort (filter string? (map schema-tool-name assembled)) string<?))
      (define after-names (sort (filter string? (map schema-tool-name final-tools)) string<?))
      (define log-entry
        (hasheq 'before (length assembled)
                'after (length final-tools)
                'before-names before-names
                'after-names after-names
                'removed-names (sort (remove-duplicates
                                      (filter (lambda (n) (and (string? n)
                                                              (not (member n after-names))))
                                              before-names))
                                     string<?)
                'before-bytes (canonical-schema-bytes assembled)
                'after-bytes (canonical-schema-bytes final-tools)))
      (set-box! log-box (cons log-entry (unbox log-box))))
    final-tools))

;; Registered metadata, never provider schemas, is capability authority.
;; Unknown/malformed projections and registry lookup failures fail closed.
(define (filter-worker-capabilities schemas reg capabilities)
  (for/list ([schema (in-list (or schemas '()))]
             #:when
             (with-handlers ([(lambda (_) #t) (lambda (_) #f)])
               (define name (schema-tool-name schema))
               (define tool (and (string? name) reg (lookup-tool reg name)))
               (and tool (capability-authorized? (tool-required-capability tool) capabilities))))
    schema))

;; Preserve ordinary and injected assembly semantics, but apply both worker
;; policy and capability projection AFTER every built-in/extension/custom merge.
(define (assemble-provider-tools base-tools ext-tools reg policy capabilities tool-list-proc)
  (define projected-tools
    (filter-worker-tools
     (cond
       [tool-list-proc (tool-list-proc base-tools ext-tools)]
       [(and base-tools (pair? ext-tools)) (merge-tool-lists base-tools ext-tools)]
       [else base-tools])
     policy))
  (if policy
      (filter-worker-capabilities projected-tools reg capabilities)
      projected-tools))
