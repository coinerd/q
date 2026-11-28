#lang racket

;; CL5 Contract Repair A negative controls. These are DIAGNOSTIC tests only:
;; they copy the admitted detector and provider into a temporary tree, mutate
;; the copy with realistic boundary violations, and require the admitted
;; detector to fail. No repository source is mutated and no selection policy is
;; changed.

(require rackunit
         racket/file
         racket/port
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define provider-rel "extensions/gsd/delivery-outcome.rkt")
(define detector-rel "tests/test-gsd-delivery-stop-decision.rkt")
(define raco (or (find-executable-path "raco") (error 'controls "raco not found")))

(define mutations
  (list
   (list "ok-is-classified"
         "(if (eq? kind 'ok)\n      #f"
         "(if (eq? kind 'ok)\n      (delivery-outcome 'ok \"classified\")")
   (list "review-rejected-drops-typed-payload"
         "[(review-rejected) (delivery-outcome 'review-rejected (review-rejected-message data) data)]"
         "[(review-rejected) (delivery-outcome 'review-rejected (review-rejected-message data))]")
   (list "explicit-reason-ignored"
         "(hash-ref data 'reason (or reason-fallback \"awaiting genuine independent review\")))]"
         "(or reason-fallback \"awaiting genuine independent review\"))]")
   (list "legacy-envelope-prefix-changed" "\"review-rejected: \"" "\"review-refused: \"")))

(define (run-detector tmp)
  (define out-path (build-path tmp "detector-stdout.txt"))
  (define err-path (build-path tmp "detector-stderr.txt"))
  (define stdout (open-output-file out-path #:exists 'truncate/replace))
  (define stderr (open-output-file err-path #:exists 'truncate/replace))
  (define stdin (open-input-file "/dev/null"))
  (define-values (proc proc-out proc-in proc-err)
    (parameterize ([current-directory tmp])
      (subprocess stdout stdin stderr raco "test" detector-rel)))
  (subprocess-wait proc)
  (define status (subprocess-status proc))
  (when (input-port? proc-out)
    (close-input-port proc-out))
  (when (output-port? proc-in)
    (close-output-port proc-in))
  (when (input-port? proc-err)
    (close-input-port proc-err))
  (close-output-port stdout)
  (close-output-port stderr)
  (close-input-port stdin)
  (define text (string-append (file->string out-path) (file->string err-path)))
  (delete-file out-path)
  (delete-file err-path)
  (values status text))

(define (mutation-applied? source old new)
  (and (string-contains? source old) (not (equal? source (string-replace source old new)))))

(define (delete-tree root)
  (when (directory-exists? root)
    (define paths
      (sort (for/list ([p (in-directory root)])
              p)
            >
            #:key (lambda (p) (string-length (path->string p)))))
    (for ([p (in-list paths)]
          #:when (file-exists? p))
      (delete-file p))
    (for ([p (in-list paths)]
          #:when (directory-exists? p))
      (delete-directory p))
    (delete-directory root)))

(test-case "baseline admitted detector passes before any mutation"
  (define tmp (make-temporary-directory "cl5-contract-baseline-~a"))
  (dynamic-wind void
                (lambda ()
                  (make-directory* (build-path tmp "extensions" "gsd"))
                  (make-directory* (build-path tmp "tests"))
                  (copy-file (build-path repo-root provider-rel) (build-path tmp provider-rel))
                  (copy-file (build-path repo-root detector-rel) (build-path tmp detector-rel))
                  (define-values (status text) (run-detector tmp))
                  (check-equal? status 0 text))
                (lambda () (delete-tree tmp))))

(test-case "realistic boundary violations make the admitted detector fail"
  (define source (file->string (build-path repo-root provider-rel)))
  (for ([mutation (in-list mutations)])
    (define label (first mutation))
    (define old (second mutation))
    (define new (third mutation))
    (check-true (mutation-applied? source old new) label)
    (define tmp (make-temporary-directory "cl5-contract-control-~a"))
    (dynamic-wind void
                  (lambda ()
                    (make-directory* (build-path tmp "extensions" "gsd"))
                    (make-directory* (build-path tmp "tests"))
                    (copy-file (build-path repo-root detector-rel) (build-path tmp detector-rel))
                    (call-with-output-file (build-path tmp provider-rel)
                                           (lambda (out)
                                             (display (string-replace source old new) out))
                                           #:exists 'truncate/replace)
                    (define-values (status text) (run-detector tmp))
                    (check-false (equal? status 0) (format "~a unexpectedly passed" label))
                    (check-true (or (string-contains? text "FAILURE")
                                    (string-contains? text "failed")
                                    (string-contains? text "error"))
                                (format "~a produced no failure diagnostic: ~a" label text)))
                  (lambda () (delete-tree tmp)))))
