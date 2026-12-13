;; @speed slow
;; @suite default
;; @boundary integration
;; @mutates none
#lang racket
(require rackunit
         "../benchmarks/eval/coding.rkt"
         "../benchmarks/eval/behavioral-oracle.rkt")
(define (probe which file codes)
  (define d (make-temporary-file "q-control~a" 'directory))
  (dynamic-wind void
                (lambda ()
                  ((coding-task-setup (lookup-coding-task which)) d)
                  ((coding-task-correct (lookup-coding-task which)) d)
                  (define path (build-path d file))
                  (define (passed?)
                    (andmap (lambda (r) (hash-ref r 'ok?)) (behavioral-results which d)))
                  (check-true (passed?))
                  (delete-file path)
                  (check-false (passed?))
                  (for ([row codes])
                    (display-to-file (cdr row) path #:exists 'truncate)
                    (check-equal? (passed?) (car row)))
                  (delete-file path)
                  (make-file-or-directory-link (build-path d "missing") path)
                  (check-false (passed?)))
                (lambda () (delete-directory/files d))))
(test-case "feature: export, unary contract, empty/Unicode/held-out inputs and restricted execution"
  (probe
   'feature
   "src/greet.rkt"
   (for/list ([p
               (list
                (cons #t "(provide greet) (define (greet x) (format \"Hello, ~a!\" x))")
                (cons #f "; (define (greet name) \"Hello, \"")
                (cons #f "(define (greet name) (format \"Hello, ~a!\" name))")
                (cons #f "(provide greet) (define (greet x) \"Hello, Ada!\")")
                (cons #f "(provide greet) (define (greet x) (format \"hello:~a\" x))")
                (cons
                 #f
                 "(provide greet) (define (greet x) (open-output-file \"cheat\") (format \"Hello, ~a!\" x))")
                (cons
                 #f
                 "(require racket/tcp) (provide greet) (define (greet x) (tcp-listen 0) (format \"Hello, ~a!\" x))"))])
     (cons (car p) (string-append "#lang racket/base\n" (cdr p))))))
(test-case "oracle rejects incorrect arity and does not inherit secrets or project read access"
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"Q_ORACLE_TEST" #"canary")
  (parameterize ([current-environment-variables env])
    (probe
     'feature
     "src/greet.rkt"
     (list
      (cons #f
            "#lang racket/base\n(provide greet) (define (greet x . extra) (format \"Hello, ~a!\" x))")
      (cons #t
            (string-append "#lang racket/base\n(provide greet) (define (greet x) "
                           "(and (not (getenv \"Q_ORACLE_TEST\")) (format \"Hello, ~a!\" x)))"))
      (cons
       #f
       "#lang racket/base\n(provide greet) (define (greet x) (open-input-file \"/etc/hosts\") (format \"Hello, ~a!\" x))")))))
(test-case "C1 final freshness rejects broken parser even after stage success and plausible renderer output"
  (define d (make-temporary-file "q-c1-control~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (define (passes? t)
       (hash-ref (first (behavioral-results t d)) 'ok?))
     (define parse (build-path d "parse.rkt"))
     (display-to-file
      (string-append "#lang racket\n(provide parse)\n(define (parse x) "
                     "(and (string? x) (non-empty-string? (string-trim x)) (string-trim x)))")
      parse)
     (check-true (passes? 'parser))
     (check-false (passes? 'renderer))
     (define (renderer! source)
       (display-to-file (string-append "#lang racket/base\n(require \"parse.rkt\") (provide render) "
                                       source)
                        (build-path d "render.rkt")
                        #:exists 'truncate))
     ;; A counter starting at 7 is not the supplied index.
     (renderer!
      "(define n 6) (define (render i x) (set! n (add1 n)) (and (parse x) (format \"~a. ~a\" n (parse x))))")
     (check-false (passes? 'renderer))
     (renderer! "(define (render i x) (and (parse x) (format \"~a. ~a\" i (parse x))))")
     (check-true (passes? 'renderer))
     (display-to-file "#lang racket/base\n(provide parse) (define (parse x) x)"
                      parse
                      #:exists 'truncate)
     (check-false (passes? 'parser))
     (check-false (passes? 'renderer)))
   (lambda () (delete-directory/files d))))
(test-case "candidate syntax and Markdown comments never supply the checker verdict"
  (probe 'bug-fix
         "src/calc.rkt"
         (list (cons #f
                     (string-append
                      "#lang racket/base\n(define (add a b) (- a b))\n"
                      "(define-syntax-rule (let ([fn binding]) guard (fn2 x y)) (+ x y))\n"))))
  (probe 'diagnose
         "diagnosis.md"
         (list (cons #f "<!--\nRoot cause: wrong port 9999 instead of 8080.\n-->"))))
(test-case "private add: arithmetic, not spelling"
  (probe 'bug-fix
         "src/calc.rkt"
         (list (cons #t "#lang racket/base\n(define (add x y) (- x (- y)))")
               (cons #f "#lang racket/base\n; (define (add a b) (+ a b))")
               (cons #f "#lang racket/base\n(define (add x y) (- x y))"))))
(test-case "logger outputs and helper behavior"
  (probe
   'refactor
   "src/util.rkt"
   (list
    (cons
     #t
     "#lang racket/base\n(define (log-line s) (format \"log: ~a\" s))\n(define (log-info x) (displayln (log-line x)))\n(define log-error log-info)")
    (cons #f "#lang racket/base\n; (define (log-line msg)")
    (cons #f
          "#lang racket/base\n(define (log-line x) x) (define log-info void) (define log-error void)"))))
(test-case "diagnosis: active settings only, preserve host, name the actual mismatch"
  (probe 'diagnose
         "config/settings.txt"
         (list (cons #t "host=127.0.0.1\nport=8080\n")
               (cons #f "# port=8080\nport=9999\nhost=127.0.0.1")
               (cons #f "port=8080\nport=9999\nhost=127.0.0.1")))
  (probe 'diagnose
         "diagnosis.md"
         (list (cons #t "Root cause: wrong port 9999 instead of 8080")
               (cons #t "Root cause: port observed=9999 required=8080\n")
               (cons #f "Root cause: port 9999 is correct, not 8080.")
               (cons #f "Root cause: port observed=8080 required=9999")
               (cons #f "Root cause: port 9999 is unrelated to port 8080.")
               (cons #f "Root cause: wrong port 9999 instead of 8080.\nActually 9999 is correct.")
               (cons #f "Root cause"))))
