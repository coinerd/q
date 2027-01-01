#lang racket/base

;; Operation identity is carried by the original exception, not guessed from its
;; text or from mutable phase state after a worker has unwound.
(provide at-campaign-site
         campaign-failure-site
         current-settlement-failure)

(define sites
  '(preflight authorization
              isolation
              sandbox-setup
              local-tools
              pre-dispatch
              provider-attempt
              settlement
              post-settlement
              verification
              evidence-assembly
              reconciliation
              evidence-validation
              terminal-persistence
              pair-checkpoint
              progress
              report
              failure-report
              diagnostics))
(define site-key (make-continuation-mark-key))
(define current-site-hook (make-parameter void))
;; A reporting worker can lose its own storage while handling an earlier
;; exception. Save only the primary identity in the enclosing pair's box.
(define current-settlement-failure (make-parameter #f))
(module+ test-support
  (provide current-site-hook
           sites))

(define (at-campaign-site site thunk)
  (unless (memq site sites)
    (error 'at-campaign-site "unknown operation"))
  (with-continuation-mark site-key
                          site
                          (begin
                            ((current-site-hook) site)
                            (thunk))))

(define (campaign-failure-site e)
  (continuation-mark-set-first (exn-continuation-marks e) site-key 'unknown))
