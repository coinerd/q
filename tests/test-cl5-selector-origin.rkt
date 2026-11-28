#lang racket

(require json
         rackunit
         racket/file
         racket/list
         racket/port
         racket/runtime-path
         racket/string
         racket/system)

(define-runtime-path repo-root "..")
(define workload-path (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-WORKLOAD.json"))
(define selection-path (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-SELECTION.json"))
(define design-path (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-DESIGN.md"))
(define workflow-path (build-path repo-root ".github" "workflows" "cl5-selector-origin-pilot.yml"))
(define workload (call-with-input-file workload-path read-json))
(define selection (call-with-input-file selection-path read-json))
(define design (file->string design-path))
(define workflow (file->string workflow-path))

(define (contains? haystack needle)
  (and (string-index haystack needle) #t))

(define (string-index haystack needle)
  (let loop ([i 0])
    (cond
      [(> i (- (string-length haystack) (string-length needle))) #f]
      [(string=? (substring haystack i (+ i (string-length needle))) needle) i]
      [else (loop (add1 i))])))

(test-case "selector-origin workload freezes the predeclared case rule"
  (check-equal? (hash-ref workload 'schema) "cl5-selector-origin/1")
  (check-equal? (hash-ref workload 'pinned_tree_sha) "d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1")
  (check-equal? (length (hash-ref workload 'comprehensive_files)) 8)
  (check-equal? (hash-ref (hash-ref workload 'command) 'concurrency) 4)
  (check-equal? (map (lambda (c) (hash-ref c 'id)) (hash-ref workload 'cases))
                '("d5" "ec88d463" "5a6dd759" "f264b06d"))
  (check-equal? (hash-ref (hash-ref workload 'schedule) 'warmup) "d5")
  (check-equal? (for/list ([p (in-list (hash-ref (hash-ref workload 'schedule) 'pairs))])
                  (list (hash-ref p 'case) (hash-ref p 'order)))
                '(("d5" "selected-comprehensive") ("ec88d463" "comprehensive-selected")
                                                  ("5a6dd759" "selected-comprehensive")
                                                  ("f264b06d" "comprehensive-selected"))))

(test-case "frozen selection is the integrated layer's fail-closed output"
  (check-equal? (hash-ref selection 'schema) "cl5-selector-origin-selection/1")
  (check-equal? (hash-ref selection 'pinned_tree_sha) (hash-ref workload 'pinned_tree_sha))
  (check-equal? (hash-ref selection 'selection_digest)
                "2ee56969d51f940668085e1e0bee6597c73d98fa45ead108095685af00b3fde9")
  (define cases (hash-ref selection 'cases))
  (check-equal? (length cases) 4)
  (for ([c (in-list cases)])
    (check-equal? (hash-ref c 'instruction) "run-comprehensive")
    (check-false (hash-ref c 'fallback))
    (check-true (subset? (hash-ref c 'required) (hash-ref c 'selected_files)))
    (check-true (subset? (hash-ref workload 'comprehensive_files) (hash-ref c 'selected_files))))
  (define by-id
    (for/hash ([c (in-list cases)])
      (values (hash-ref c 'id) c)))
  (check-equal? (length (hash-ref (hash-ref by-id "d5") 'required)) 23)
  (check-equal? (length (hash-ref (hash-ref by-id "d5") 'selected_files)) 29)
  (for ([id (in-list '("ec88d463" "5a6dd759" "f264b06d"))])
    (check-equal? (length (hash-ref (hash-ref by-id id) 'required)) 0)
    (check-equal? (length (hash-ref (hash-ref by-id id) 'selected_files)) 8)))

(test-case "protocol records full cost and preserves prior records"
  (for ([needle (in-list '("real selection logic"
                           "Full cost per arm is `process wall + measured selection overhead`"
                           "No repeat is authorized"
                           "Not authorized: W3.2 campaign"
                           "40 % improvement claim"
                           "d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1"))])
    (check-true (contains? design needle) needle))
  (check-false (contains? design "A4 comparability"))
  (check-true (contains? workflow "selector-origin-selection.rkt"))
  (check-true (contains? workflow "PINNED_SHA"))
  (check-false (contains? workflow "require image_version"))
  (check-false (regexp-match? #px"(?m:^  (push|pull_request):)" workflow)))

(test-case "local preflight executes the deployed shell function with stubs"
  (define lines (string-split workflow "\n"))
  (define start-index
    (for/first ([line (in-list lines)]
                [i (in-naturals)]
                #:when (regexp-match? #px"^          run_arm\\(\\) \\{" line))
      i))
  (define end-index
    (for/first ([line (in-list lines)]
                [i (in-naturals)]
                #:when (and start-index (> i start-index) (string=? line "          }")))
      i))
  (check-not-false start-index)
  (check-not-false end-index)
  (define shell-function
    (string-join (for/list ([i (in-range start-index (add1 end-index))])
                   (list-ref lines i))
                 "\n"))
  (define calls
    (for/list ([line (in-list (drop lines (add1 end-index)))]
               #:when (regexp-match? #px"^          run_arm [a-z]+ [a-z0-9]+ [a-z0-9]+$" line))
      (string-trim line)))
  (define expected-calls
    '("run_arm selected d5 warm0" "run_arm comprehensive d5 warm0"
                                  "run_arm selected d5 pair1"
                                  "run_arm comprehensive d5 pair1"
                                  "run_arm comprehensive ec88d463 pair2"
                                  "run_arm selected ec88d463 pair2"
                                  "run_arm selected 5a6dd759 pair3"
                                  "run_arm comprehensive 5a6dd759 pair3"
                                  "run_arm comprehensive f264b06d pair4"
                                  "run_arm selected f264b06d pair4"))
  (check-equal? calls expected-calls)
  (define stub-racket
    (string-join
     (list "#!/usr/bin/env bash"
           "set -euo pipefail"
           "out=\"\""
           "for arg in \"$@\"; do"
           "  if [ \"${prev:-}\" = --out ] || [ \"${prev:-}\" = --json-out ]; then out=\"$arg\"; fi"
           "  prev=\"$arg\""
           "done"
           "if [ -n \"$out\" ]; then printf '{}\\n' > \"$out\"; fi"
           "for arg in \"$@\"; do"
           "  case \"$arg\" in"
           "    *selector-origin-selection.rkt|*runner.rkt) exit 0;;"
           "  esac"
           "done"
           "printf 'tests/fake-a.rkt\\ntests/fake-b.rkt\\n'")
     "\n"))
  (define stub-date (string-join '("#!/usr/bin/env bash" "printf '1000\\n'") "\n"))
  (define stub-cat
    (string-join '("#!/usr/bin/env bash" "printf '0.00 0.00 0.00 1/100 12345\\n'") "\n"))
  (define bash-path (find-executable-path "bash"))
  (check-not-false bash-path)
  (define (write-stub! bin name content)
    (define p (build-path bin name))
    (call-with-output-file p #:exists 'replace (lambda (o) (display content o)))
    (check-true (system (format "chmod +x ~a" (path->string p)))))
  (define (prepare-root! root)
    (make-directory* (build-path root "cl5-selector-origin"))
    (make-directory* (build-path root "cl5-pin"))
    (define bin (build-path root "bin"))
    (make-directory* bin)
    (write-stub! bin "racket" stub-racket)
    (write-stub! bin "date" stub-date)
    (write-stub! bin "cat" stub-cat)
    (make-directory* (build-path root "tests"))
    (for ([name (in-list '("fake-a.rkt" "fake-b.rkt"))])
      (call-with-output-file (build-path root "tests" name)
                             #:exists 'replace
                             (lambda (o) (display ";; stub\n" o))))
    (call-with-output-file (build-path root "cl5-selector-origin" "files-comprehensive.txt")
                           #:exists 'replace
                           (lambda (o) (display "tests/fake-a.rkt\ntests/fake-b.rkt\n" o))))
  (define (run-shell! root script)
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set!
     env
     #"PATH"
     (string->bytes/utf-8
      (string-append (path->string (build-path root "bin")) ":" (or (getenv "PATH") ""))))
    (define-values (proc out in err)
      (parameterize ([current-environment-variables env])
        (subprocess #f #f #f bash-path "-c" script)))
    (close-output-port in)
    (define stdout (port->string out))
    (define stderr (port->string err))
    (subprocess-wait proc)
    (values (subprocess-status proc) stdout stderr))
  (define root (make-temporary-directory "cl5-selector-preflight-~a"))
  (dynamic-wind
   void
   (lambda ()
     (prepare-root! root)
     (define script
       (string-join
        (list
         "set -euo pipefail"
         "PINNED_SHA=d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1"
         (format "cd ~a" (path->string root))
         shell-function
         (string-join calls "\n")
         "printf 'load_after=%s\\n' \"$(cat /proc/loadavg)\" >> cl5-selector-origin/schedule.txt")
        "\n"))
     (define-values (rc _stdout stderr) (run-shell! root script))
     (check-equal? rc 0 (format "preflight failed: ~a" stderr))
     (define lines*
       (string-split (file->string (build-path root "cl5-selector-origin" "schedule.txt")) "\n"))
     (check-equal? (length (filter (lambda (l) (string-prefix? l "invocation=")) lines*)) 10)
     (check-equal? (length (filter (lambda (l) (string-prefix? l "result=")) lines*)) 10)
     (check-true (andmap (lambda (l) (contains? l "rc=0"))
                         (filter (lambda (l) (string-prefix? l "result=")) lines*)))
     (define artifacts (directory-list (build-path root "cl5-selector-origin")))
     (check-equal? (length (filter (lambda (p)
                                     (regexp-match? #px"^selection-.*[.]json$" (path->string p)))
                                   artifacts))
                   10)
     (check-equal? (length (filter (lambda (p) (regexp-match? #px"^run-.*[.]json$" (path->string p)))
                                   artifacts))
                   10))
   (lambda () (delete-directory/files root)))
  (define broken-function
    (string-replace shell-function
                    "local arm=\"$1\" case_id=\"$2\" label=\"$3\""
                    "local arm=\"$1\" case_id=\"$2\" label=\"$3\" out=\"$4\""))
  (check-true (contains? broken-function "out=\"$4\""))
  (define bad-root (make-temporary-directory "cl5-selector-preflight-bad-~a"))
  (dynamic-wind void
                (lambda ()
                  (prepare-root! bad-root)
                  (define script
                    (string-join (list "set -euo pipefail"
                                       "PINNED_SHA=d0df0988a8042e6a46d2fd0a0f7d952eaa6733f1"
                                       (format "cd ~a" (path->string bad-root))
                                       broken-function
                                       "run_arm selected d5 warm0")
                                 "\n"))
                  (define-values (rc _stdout stderr) (run-shell! bad-root script))
                  (check-false (= rc 0))
                  (check-true (contains? stderr "unbound variable") stderr))
                (lambda () (delete-directory/files bad-root))))
