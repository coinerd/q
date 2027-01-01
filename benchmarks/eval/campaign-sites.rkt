#lang racket/base

(require (only-in "campaign-timing.rkt" current-campaign-phase-meter)
         (submod "campaign-timing.rkt" site-support))

;; Operation identity is carried by the original exception, not guessed from its
;; text or from mutable phase state after a worker has unwound.
(provide at-campaign-site
         campaign-failure-site
         current-record-failure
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
              terminal-lock
              terminal-read
              terminal-idle
              terminal-quota
              terminal-encode
              terminal-seal
              terminal-write
              terminal-fsync
              terminal-rename
              terminal-directory-sync
              terminal-reload
              pair-checkpoint
              progress
              report
              failure-report
              diagnostics))
(define site-key (make-continuation-mark-key))
(define current-site-hook (make-parameter void))
;; A reporting worker can lose its own storage while handling an earlier
;; exception. Save only the primary identity in the enclosing pair's box.
;; An arm-local exception converted to a record must survive a secondary
;; evidence failure. Never insert an exception object into the journal.
(define current-record-failure (make-parameter #f))
(define current-settlement-failure (make-parameter #f))
(module+ test-support
  (provide current-site-hook
           sites))

(define (at-campaign-site site thunk)
  (unless (memq site sites)
    (error 'at-campaign-site "unknown operation"))
  (define meter (current-campaign-phase-meter))
  (define (run)
    ((current-site-hook) site)
    (thunk))
  (with-continuation-mark site-key
                          site
                          (if meter
                              (call-with-phase meter site run)
                              (run))))

(define (campaign-failure-site e)
  (continuation-mark-set-first (exn-continuation-marks e) site-key 'unknown))
