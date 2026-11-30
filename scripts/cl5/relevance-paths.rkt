#lang racket/base

;; scripts/cl5/relevance-paths.rkt — frozen, task-independent relevance sets for
;; the CL0→CL5 relevance-metric amendment. The JSON file is the authority; this
;; module only exposes it to the harness. Relevance is computed from the pinned
;; CL0 corpus revision and never from observed agent behavior.

(require json
         racket/runtime-path)

(define-runtime-path relevance-paths-file "../../docs/reports/CL5-RELEVANCE-PATHS.json")

(define relevance-paths (call-with-input-file relevance-paths-file read-json))

(provide relevance-paths
         relevance-paths-file)
