#lang racket/base

;; scripts/cl5/trial-config-amendment.rkt — pre-execution configuration amendment
;; for the CL5 fresh-context comparison. The original owner-approved config remains
;; untouched in scripts/cl5/experiment-config.rkt. This module is used only by the
;; amended trial series and is pinned in its metadata.

(require "experiment-config.rkt")

(provide amended-config
         amended-provider
         amended-model
         amended-full-id
         amendment-id)

(define amendment-id "cl5-trial-config-amendment-1")
(define amended-provider "openrouter")
(define amended-model "~deepseek/deepseek-flash-latest")
(define amended-full-id (format "~a/~a" amended-provider amended-model))

;; Reason: direct provider `deepseek/deepseek-flash` returned 402 Insufficient
;; Balance before any trial, so the pre-registered experiment cannot be executed
;; with that identity. The amendment is registered before trial 1 and applies to
;; BOTH arms; it is not claimed to be the same model as the direct provider.
(define (amended-config #:pi-version [pi-version #f])
  (hash-set* (experiment-config #:pi-version pi-version)
             'id
             amendment-id
             'provider
             amended-provider
             'model
             amended-model
             'full-id
             amended-full-id))
