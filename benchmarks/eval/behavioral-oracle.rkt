#lang racket/base
;; Fixture v2: the trusted process owns the examples and verdict. Load only
;; bounded snapshots into a disposable sandbox, never a project collection,
;; compiled artifact, reader or test suite supplied by the evaluated agent.
(require racket/file
         racket/list
         racket/path
         racket/sandbox
         racket/string
         (only-in "../../sandbox/evaluator.rkt" current-sandbox-memory-limit))
(provide behavioral-results
         behavior-prompt)

(define (behavior-prompt task)
  (case task
    [(feature)
     "Read src/app.rkt first and preserve it. In src/greet.rkt export unary greet: return exactly Hello, <name>! for every string, including empty."]
    [(bug-fix)
     "Fix the private binary add in src/calc.rkt: return the sum for all integers. The external checker uses the module namespace."]
    [(refactor)
     "Define log-line in src/util.rkt returning log: <msg>. Both log-info and log-error must print that line with one newline."]
    [(diagnose)
     (string-append
      "Preserve NOTES.md and host. Correct config/settings.txt. Write diagnosis.md as one line: "
      "Root cause: port observed=<old integer> required=<required integer>")]
    [(parser)
     "Create parse.rkt exporting parse: trim surrounding whitespace, preserve case, return #f for blank or non-string input."]
    [(renderer)
     "Keep the previous contract. In render.rkt export render taking index and raw value. Return <index>. <parsed> or #f on rejection."]))

(define (snapshot dir rel)
  (define p
    (for/fold ([base dir]) ([part (explode-path rel)])
      (define next (build-path base part))
      (when (link-exists? next)
        (error 'oracle "link"))
      next))
  (define stat (file-or-directory-stat p #t))
  (unless (and (= (bitwise-and #o170000 (hash-ref stat 'mode)) #o100000)
               (= 1 (hash-ref stat 'hardlink-count))
               (<= (file-size p) 65536))
    (error 'oracle "not a bounded regular file"))
  (define bs (call-with-input-file p (lambda (in) (read-bytes 65537 in))))
  (unless (and (bytes? bs) (<= (bytes-length bs) 65536))
    (error 'oracle "invalid file"))
  (bytes->string/utf-8 bs))

(define (sandbox-check dir files check)
  (define tmp (make-temporary-file "q-oracle~a" 'directory))
  (define cust (make-custodian))
  (dynamic-wind void
                (lambda ()
                  (define paths
                    (for/list ([rel files])
                      (define src (snapshot dir rel))
                      (unless (regexp-match? #px"^#lang racket(?:/base)?[ \t]*\r?\n" src)
                        (error 'oracle "unsupported language"))
                      (define target (build-path tmp (file-name-from-path rel)))
                      (display-to-file src target)
                      target))
                  (define mb (min 512 (current-sandbox-memory-limit)))
                  (parameterize ([current-directory tmp]
                                 [current-custodian cust]
                                 [sandbox-memory-limit mb]
                                 [sandbox-eval-limits (list 10 mb)]
                                 [sandbox-output #f]
                                 [sandbox-error-output #f]
                                 [sandbox-make-environment-variables make-environment-variables]
                                 [sandbox-network-guard (lambda args
                                                          (error 'oracle "network denied"))]
                                 [sandbox-path-permissions '()])
                    (define path (last paths))
                    (define ev
                      (if (member (car files) '("src/calc.rkt" "src/util.rkt"))
                          (make-module-evaluator path)
                          (make-evaluator 'racket/base #:allow-for-require paths)))
                    ;; The checker is lexically compiled here, never expanded in
                    ;; candidate syntax. Lookup and invocation both run under the
                    ;; evaluator's sandbox custodian, guards, namespace and limits.
                    (define (invoke name args [private? #f] [capture? #f])
                      (call-in-sandbox-context ev
                                               (lambda ()
                                                 (define fn
                                                   (if private?
                                                       (namespace-variable-value name)
                                                       (dynamic-require path name)))
                                                 (unless (equal? (procedure-arity fn) (length args))
                                                   (error 'check "arity"))
                                                 (cond
                                                   [capture?
                                                    (define out (open-output-string))
                                                    (parameterize ([current-output-port out])
                                                      (apply fn args))
                                                    (get-output-string out)]
                                                   [else (apply fn args)]))))
                    ;; Only inert scalars may be compared by the trusted checker.
                    (check (lambda args
                             (define value (apply invoke args))
                             (unless (or (string? value) (exact-integer? value) (eq? value #f))
                               (error 'oracle "unexpected result type"))
                             value))))
                (lambda ()
                  (custodian-shutdown-all cust)
                  (delete-directory/files tmp))))

(define names '("" "Zoë 東京" "Ada" "  !"))
(define samples '((" Aβ " "Aβ") ("a B" "a B") ("\tX\n" "X") ("" #f) ("  " #f) (17 #f) (#f #f)))
(define (code-pass? task dir)
  (case task
    [(feature)
     (and (equal? (snapshot dir "src/app.rkt")
                  "#lang racket/base\n(define (run name) (string-append \"app:\" name))\n")
          (sandbox-check dir
                         '("src/greet.rkt")
                         (lambda (call)
                           (for/and ([s names])
                             (equal? (format "Hello, ~a!" s) (call 'greet (list s)))))))]
    [(bug-fix)
     (sandbox-check dir
                    '("src/calc.rkt")
                    (lambda (call)
                      (for/and ([args '((2 3) (0 -5) (-4 7) (-13 -9) (18 0))])
                        (equal? (apply + args) (call 'add args #t)))))]
    [(refactor)
     (sandbox-check dir
                    '("src/util.rkt")
                    (lambda (call)
                      (for*/and ([s names]
                                 [fn '(log-line log-info log-error)])
                        (define print? (not (eq? fn 'log-line)))
                        (equal? (string-append "log: " s (if print? "\n" ""))
                                (call fn (list s) #t print?)))))]
    [(diagnose)
     (and
      (equal?
       (snapshot dir "NOTES.md")
       "# Service notes\n\nThe service must listen on port 8080.\nIf startup fails, check config/settings.txt first.\n")
      (equal? (sort (string-split (snapshot dir "config/settings.txt") "\n") string<?)
              '("host=127.0.0.1" "port=8080"))
      ;; Parse the entire response, not a bag of port numbers. Retain the
      ;; two unambiguous original fixture renderings as compatibility controls.
      (let ([text (string-trim (string-replace (snapshot dir "diagnosis.md") "\r\n" "\n"))])
        (or (regexp-match? #px"^Root cause: port observed=9999 required=8080$" text)
            (regexp-match? #px"^Root cause: wrong port 9999 instead of 8080[.]?$" text)
            (equal? text
                    (string-append
                     "# Diagnosis\n\nRoot cause: config/settings.txt sets port=9999, "
                     "but NOTES.md requires port 8080.\nResolution: set port=8080 and restart.")))))]
    [(parser renderer)
     (define parse? (eq? task 'parser))
     (sandbox-check dir
                    (if parse?
                        '("parse.rkt")
                        '("parse.rkt" "render.rkt"))
                    (lambda (call)
                      ;; Vary the index independently of the parsed value and call order.
                      (for*/and ([row samples]
                                 [i (if parse?
                                        '(1)
                                        '(7 1 43))])
                        (define want (cadr row))
                        (if parse?
                            (equal? want (call 'parse (list (car row))))
                            (equal? (and want (format "~a. ~a" i want))
                                    (call 'render (list i (car row))))))))]
    [else #f]))

(define (behavioral-results task dir)
  (define result
    (with-handlers ([exn:fail:resource? (lambda (_) 'unavailable)]
                    [exn:fail? (lambda (_) 'fail)])
      (call-with-limits 10 #f (lambda () (if (code-pass? task dir) 'pass 'fail)))))
  (list (hasheq 'label task 'source 'behavior-v2 'result result 'ok? (eq? result 'pass))))
