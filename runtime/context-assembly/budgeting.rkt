#lang typed/racket

;; runtime/context-assembly/budgeting.rkt — config struct, token estimation, budgeting helpers
;;
;; Configuration and budget calculation for context assembly.
;; v0.30.9: Migrated to Typed Racket.

(provide (struct-out context-assembly-config)
         make-context-assembly-config
         (struct-out context-result)
         (struct-out conclusion-budget-config)
         make-conclusion-budget-config)

;; W6: use an opaque message predicate for the result messages field so the
;; TR boundary checks each element shallowly instead of deep-traversing every
;; message as Any on every assembled context.
(require/typed "../../util/message/message.rkt" [#:opaque Message message?])

;; Note: 0 is valid for max-catalog-* (disables catalog)
(struct context-assembly-config
        ([recent-tokens : Positive-Integer] [max-catalog-entries : Nonnegative-Integer]
                                            [max-catalog-tokens : Nonnegative-Integer]
                                            [summary-window : Positive-Integer])
  #:transparent)

;; v0.77.4 W4.2: Conclusion token budget configuration
(struct conclusion-budget-config
        ([max-conclusion-tokens : Positive-Integer] [min-conclusions : Nonnegative-Integer]
                                                    [prefer-categories : (Listof Symbol)])
  #:transparent)

(: make-conclusion-budget-config
   (->* ()
        (#:max-conclusion-tokens Positive-Integer
                                 #:min-conclusions Nonnegative-Integer
                                 #:prefer-categories (Listof Symbol))
        conclusion-budget-config))
(define (make-conclusion-budget-config #:max-conclusion-tokens [max-tokens 2000]
                                       #:min-conclusions [min-c 1]
                                       #:prefer-categories
                                       [prefs (quote (error-cause decision test-result))])
  (conclusion-budget-config max-tokens min-c prefs))

(: make-context-assembly-config
   (->* ()
        (#:recent-tokens Positive-Integer
                         #:max-catalog-entries Nonnegative-Integer
                         #:max-catalog-tokens Nonnegative-Integer
                         #:summary-window Positive-Integer)
        context-assembly-config))
(define (make-context-assembly-config #:recent-tokens [recent 30000]
                                      #:max-catalog-entries [max-entries 40]
                                      #:max-catalog-tokens [max-tokens 2000]
                                      #:summary-window [summary 4000])
  (context-assembly-config recent max-entries max-tokens summary))

;; Result struct — full diagnostics for observability
(struct context-result
        ([messages : (Listof Message)] [total-tokens : Nonnegative-Integer]
                                       [pinned-count : Nonnegative-Integer]
                                       [recent-count : Nonnegative-Integer]
                                       [excluded-count : Nonnegative-Integer]
                                       [over-budget? : Boolean]
                                       [catalog : (Listof Any)]
                                       [summary : (Option Any)])
  #:transparent)
