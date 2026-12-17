#lang racket

;; @speed fast  ;; @suite default
;; @boundary unit
;; v1.03.06 W2 (#10307): revision-aware working-set invalidation. RED-first:
;; opt-in revision fields on the snapshot/restore path. Production retention
;; unchanged (revision tracking defaults #f). Evidence: deterministic-fixture;
;; no realized model-token savings claimed.

(require rackunit
         rackunit/text-ui
         racket/file
         racket/set
         "../runtime/task-memory/working-set-continuity.rkt"
         (only-in "../runtime/working-set.rkt"
                  make-working-set
                  working-set-add!
                  working-set-entries
                  working-set-entry-count
                  ws-entry-path))

(define (with-temp-files files thunk)
  (define root (make-temporary-file "wsrev~a" 'directory))
  (dynamic-wind (lambda () (void))
                (lambda ()
                  (for ([(p c) (in-hash files)])
                    (define full (build-path root p))
                    (make-directory* (path-only full))
                    (call-with-output-file full #:exists 'truncate (lambda (o) (display c o))))
                  (thunk root))
                (lambda () (delete-directory/files root))))

(define revision-suite
  (test-suite "working-set revision-aware invalidation"

    (test-case "file-revision stable for unchanged content, changes on edit"
      (with-temp-files
       (hash "a.rkt" "content one")
       (lambda (root)
         (define p (build-path root "a.rkt"))
         (define r1 (file-revision p))
         (check-true (string? r1))
         (check-equal? r1 (file-revision p))
         (call-with-output-file p #:exists 'truncate (lambda (o) (display "content two" o)))
         (check-not-equal? r1 (file-revision p)))))

    (test-case "file-revision returns #f for missing files"
      (with-temp-files (hash)
                       (lambda (root) (check-false (file-revision (build-path root "missing.rkt"))))))

    (test-case "snapshot opt-in records revision; default does not"
      (with-temp-files
       (hash "a.rkt" "alpha" "b.rkt" "beta")
       (lambda (root)
         (define ws (make-working-set))
         (working-set-add! ws "a.rkt" "msg-1" 100)
         (working-set-add! ws "b.rkt" "msg-2" 100)
         (define plain (working-set-snapshot ws))
         (check-false (andmap (lambda (e) (hash-has-key? e 'revision)) plain))
         (define with-rev (working-set-snapshot ws #:include-revisions? #t #:workspace-root root))
         (check-equal? (length with-rev) 2)
         (check-true (andmap (lambda (e) (string? (hash-ref e 'revision #f))) with-rev)))))

    (test-case "revision-aware restore keeps unchanged entries"
      (with-temp-files
       (hash "a.rkt" "alpha" "b.rkt" "beta")
       (lambda (root)
         (define ws (make-working-set))
         (working-set-add! ws "a.rkt" "msg-1" 100)
         (working-set-add! ws "b.rkt" "msg-2" 100)
         (define snap (working-set-snapshot ws #:include-revisions? #t #:workspace-root root))
         (define restored (make-working-set))
         (restore-from-snapshot! restored snap #:revision-aware? #t #:workspace-root root)
         (check-equal? (working-set-entry-count restored) 2))))

    (test-case "revision-aware restore drops edited entries"
      (with-temp-files
       (hash "a.rkt" "alpha" "b.rkt" "beta")
       (lambda (root)
         (define ws (make-working-set))
         (working-set-add! ws "a.rkt" "msg-1" 100)
         (working-set-add! ws "b.rkt" "msg-2" 100)
         (define snap (working-set-snapshot ws #:include-revisions? #t #:workspace-root root))
         (call-with-output-file (build-path root "a.rkt")
                                #:exists 'truncate
                                (lambda (o) (display "alpha-edited" o)))
         (define restored (make-working-set))
         (restore-from-snapshot! restored snap #:revision-aware? #t #:workspace-root root)
         (check-equal? (working-set-entry-count restored) 1)
         (check-equal? (map ws-entry-path (working-set-entries restored)) '("b.rkt")))))

    (test-case "revision-aware restore drops deleted entries"
      (with-temp-files
       (hash "a.rkt" "alpha" "b.rkt" "beta")
       (lambda (root)
         (define ws (make-working-set))
         (working-set-add! ws "a.rkt" "msg-1" 100)
         (working-set-add! ws "b.rkt" "msg-2" 100)
         (define snap (working-set-snapshot ws #:include-revisions? #t #:workspace-root root))
         (delete-file (build-path root "a.rkt"))
         (define restored (make-working-set))
         (restore-from-snapshot! restored snap #:revision-aware? #t #:workspace-root root)
         (check-equal? (working-set-entry-count restored) 1)
         (check-equal? (map ws-entry-path (working-set-entries restored)) '("b.rkt")))))

    (test-case "revision-aware restore crosses workspace roots"
      (with-temp-files
       (hash "a.rkt" "alpha")
       (lambda (root-a)
         (with-temp-files
          (hash "a.rkt" "alpha")
          (lambda (root-b)
            (define ws (make-working-set))
            (working-set-add! ws "a.rkt" "msg-1" 100)
            (define snap (working-set-snapshot ws #:include-revisions? #t #:workspace-root root-a))
            (define ok (make-working-set))
            (restore-from-snapshot! ok snap #:revision-aware? #t #:workspace-root root-b)
            (check-equal? (working-set-entry-count ok) 1)
            (call-with-output-file (build-path root-b "a.rkt")
                                   #:exists 'truncate
                                   (lambda (o) (display "different" o)))
            (define stale (make-working-set))
            (restore-from-snapshot! stale snap #:revision-aware? #t #:workspace-root root-b)
            (check-equal? (working-set-entry-count stale) 0))))))

    (test-case "message-id filter composes with revision check"
      (with-temp-files
       (hash "a.rkt" "alpha" "b.rkt" "beta")
       (lambda (root)
         (define ws (make-working-set))
         (working-set-add! ws "a.rkt" "msg-1" 100)
         (working-set-add! ws "b.rkt" "msg-2" 100)
         (define snap (working-set-snapshot ws #:include-revisions? #t #:workspace-root root))
         (define restored (make-working-set))
         (restore-from-snapshot! restored
                                 snap
                                 #:revision-aware? #t
                                 #:workspace-root root
                                 #:available-message-ids (set "msg-2"))
         (check-equal? (working-set-entry-count restored) 1)
         (check-equal? (map ws-entry-path (working-set-entries restored)) '("b.rkt")))))))

(run-tests revision-suite)
