#lang racket

;; @speed fast  ;; @suite arch

;; BOUNDARY: integration

;; tests/helpers/arch-utils.rkt — Shared architecture test utilities
;;
;; Provides read-based S-expression require extraction and layer
;; boundary checking for architecture fitness/boundary tests.
;; Extracted from test-arch-fitness.rkt and test-arch-boundaries.rkt
;; to eliminate duplication.
;;
;; Refs: FIT-04

(require racket/port
         racket/string
         racket/runtime-path
         racket/list
         "../../scripts/arch-extract.rkt")

(provide extract-requires
         require-spec->paths
         imports-from?
         rkt-files-in
         line-count
         char-count
         count-provides
         q-dir
         rkt-files-in-recursive
         extract-parameters)

;; Read-based require extraction is now shared with the CI arch report and
;; the cycle gate via ../../scripts/arch-extract.rkt. Keeping one parser
;; avoids the private-reader divergence recorded in #10127.

;; Check if any require spec imports from any of the given layer prefixes.
(define (imports-from? req-specs layer-prefixes)
  (for*/or ([spec (in-list req-specs)]
            [path (in-list (require-spec->paths spec))])
    (for/or ([prefix (in-list layer-prefixes)])
      (string-contains? path prefix))))

;; Extract parameter names defined via (make-parameter ...) in a source file.
;; Returns a list of symbols. Handles define, define/typed, and define/contract.
;; Walks all top-level forms recursively; only parameters bound by a define
;; whose value is a (make-parameter ...) form are returned.
(define (extract-parameters filepath)
  (with-handlers ([exn:fail? (lambda (e) '())])
    (define src (file->string filepath))
    (define lines (string-split src "\n"))
    (define rest
      (string-join (if (and (pair? lines) (string-prefix? (car lines) "#lang"))
                       (cdr lines)
                       lines)
                   "\n"))
    (define forms (port->list read (open-input-string rest)))
    (define params '())
    ;; Robust list traversal that tolerates improper (dotted) lists.
    (define (walk-list l)
      (let loop ([l l])
        (when (pair? l)
          (walk (car l))
          (loop (cdr l)))))
    (define (walk form)
      (cond
        [(pair? form)
         (define op (car form))
         (cond
           [(and (memq op '(define define/typed define/contract)) (pair? (cdr form)))
            (define name (cadr form))
            (define value-form
              (cond
                [(pair? name) #f] ; function definition
                [else
                 (cond
                   [(and (pair? (cddr form)) (memq op '(define/typed define/contract)))
                    (caddr (cdr form))]
                   [else (caddr form)])]))
            (when (and value-form (pair? value-form) (eq? (car value-form) 'make-parameter))
              (set! params (cons name params)))]
           [else (void)])
         (walk-list form)]
        [else (void)]))
    (for ([f (in-list forms)])
      (walk f))
    params))

;; ============================================================
;; File system helpers
;; ============================================================

;; BUG-0033: resolve the repo root relative to THIS FILE (tests/helpers/)
;; so arch tests pass from any cwd. Q_DIR remains an explicit override for
;; CI environments that relocate the checkout.
(define-runtime-path repo-root/default "../..")
(define q-dir (simplify-path (string->path (or (getenv "Q_DIR") (path->string repo-root/default)))))

(define (rkt-files-in dir)
  (if (directory-exists? (build-path q-dir dir))
      (filter (λ (f) (regexp-match? #rx"\\.rkt$" (path->string f)))
              (directory-list (build-path q-dir dir) #:build? #t))
      '()))

;; Recursive variant — includes files in subdirectories.
(define (rkt-files-in-recursive dir)
  (define base (build-path q-dir dir))
  (if (directory-exists? base)
      (let loop ([path base])
        (append* (for/list ([f (in-list (directory-list path #:build? #t))])
                   (cond
                     [(directory-exists? f) (loop f)]
                     [(regexp-match? #rx"\\.rkt$" (path->string f)) (list f)]
                     [else '()]))))
      '()))

(define (line-count filepath)
  (with-handlers ([exn:fail? (lambda (e) 0)])
    (length (string-split (file->string filepath) "\n"))))

(define (char-count str ch)
  (for/sum ([c (in-string str)]) (if (char=? c ch) 1 0)))

(define (count-provides filepath)
  (with-handlers ([exn:fail? (lambda (e) 0)])
    (define src (file->string filepath))
    (define in-provide? #f)
    (define depth 0)
    (define count 0)
    (for ([line (in-list (string-split src "\n"))])
      (define trimmed (string-trim line))
      (when (and (not (string-prefix? trimmed ";;")) (> (string-length trimmed) 0))
        (cond
          [(and (not in-provide?) (regexp-match? #rx"^\\(provide" trimmed))
           (set! in-provide? #t)
           (set! depth (char-count trimmed #\())]
          [in-provide? (set! depth (+ depth (char-count trimmed #\() (- (char-count trimmed #\)))))])
        (when in-provide?
          (set! count (+ count (length (regexp-match* #rx"all-from-out" trimmed))))
          (for ([tok (in-list (regexp-match* #rx"[a-zA-Z_][a-zA-Z0-9_-]*!?" trimmed))])
            (unless (member tok
                            '("provide" "all"
                                        "from"
                                        "out"
                                        "all-from-out"
                                        "only"
                                        "in"
                                        "prefix"
                                        "rename"
                                        "struct"
                                        "except"
                                        "define"))
              (set! count (+ count 1)))))
        (when (and in-provide? (<= depth 0))
          (set! in-provide? #f))))
    count))
