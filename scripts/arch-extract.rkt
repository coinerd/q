#lang racket/base

;; Shared, read-based require extraction for architecture gates.
;;
;; The architecture checks historically used three different readers: the
;; CI arch report had a private textual reader, the fitness cycle gate used
;; a regex, and tests/helpers/arch-utils.rkt had a read-based parser. This
;; module is the single supported parser. It reads S-expressions, so quoted
;; data and comments cannot masquerade as requires, and it propagates reader
;; errors so an unreadable source file fails closed.

(require racket/file
         racket/list
         racket/port
         racket/string)

(provide extract-requires
         require-spec->paths
         local-require-paths)

(define (strip-lang-line lines)
  ;; #lang may be preceded by comments or blank lines. Keep any such prefix
  ;; comments, drop only the directive, and leave ordinary source untouched.
  (define-values (prefix rest)
    (splitf-at lines
               (lambda (line)
                 (or (regexp-match? #px"^\\s*$" line)
                     (regexp-match? #px"^\\s*;" line)
                     (regexp-match? #px"^#!" line)))))
  (if (and (pair? rest) (string-prefix? (string-trim (car rest)) "#lang"))
      (append (filter (lambda (line) (not (regexp-match? #px"^#!" line))) prefix) (cdr rest))
      lines))

(define (source-forms filepath)
  (define src (file->string filepath))
  (define rest (string-join (strip-lang-line (string-split src "\n")) "\n"))
  ;; A reader error is deliberately not caught: architecture gates must fail
  ;; closed rather than treat an unreadable file as dependency-free.
  (port->list read (open-input-string rest)))

(define (form-requires form)
  (cond
    [(not (pair? form)) '()]
    [(memq (car form)
           '(require require/typed
                     require/typed/contract))
     (cdr form)]
    [(eq? (car form) 'begin) (append* (map form-requires (cdr form)))]
    ;; (module+ name body ...)
    [(eq? (car form) 'module+) (append* (map form-requires (cddr form)))]
    ;; (module name lang body ...)
    [(eq? (car form) 'module) (append* (map form-requires (cdddr form)))]
    [else '()]))

;; Extract all require-spec sub-forms from a source file, including specs in
;; begin/module/module+ bodies. Returns strings, symbols and nested specs in
;; source order.
(define (extract-requires filepath)
  (append* (map form-requires (source-forms filepath))))

;; Extract all module-path strings from a require-spec.
;; only-in/except-in/rename-in carry the path second; prefix-in carries it
;; last. for-syntax/for-template/for-label/for-meta wrap one or more specs.
(define (require-spec->paths spec)
  (cond
    [(string? spec) (list spec)]
    [(symbol? spec) '()] ; e.g. racket/contract
    [(pair? spec)
     (case (car spec)
       [(only-in except-in rename-in)
        (if (pair? (cdr spec))
            (require-spec->paths (cadr spec))
            '())]
       [(prefix-in)
        (if (pair? (cdr spec))
            (require-spec->paths (last spec))
            '())]
       [(for-syntax for-template
                    for-label
                    for-meta)
        (append* (map require-spec->paths (cdr spec)))]
       [(require/typed require/typed/contract)
        (if (and (pair? (cdr spec)) (string? (cadr spec)))
            (list (cadr spec))
            '())]
       [else (append* (map require-spec->paths (cdr spec)))])]
    [else '()]))

;; Local .rkt dependency paths, deduplicated and in source order.
(define (local-require-paths filepath)
  (remove-duplicates (filter (lambda (p) (and (string? p) (string-suffix? p ".rkt")))
                             (append* (map require-spec->paths (extract-requires filepath))))))
