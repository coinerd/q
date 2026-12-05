#lang racket

;; tests/test-cl5-b1-admitted-shadow.rkt
;; Pins the CL5 B1 admitted-owner shadow pre-registration: the frozen workload,
;; the frozen real-selector decision, the admitted authority tables that must not
;; move, and the dispatch-only evaluation workflow (including a local execution of
;; its own `run_arm` shell function against stubs).
;; Reads files and runs only a stubbed copy of the workflow shell — it dispatches
;; nothing, runs no suite arm and changes no authority table.

(require json
         rackunit
         racket/file
         racket/list
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         "../util/sha256.rkt"
         (only-in "../util/version.rkt" q-version))

(define-runtime-path repo-root "..")
(define workload-path (build-path repo-root "docs" "reports" "CL5-B1-ADMITTED-SHADOW-WORKLOAD.json"))
(define selection-path
  (build-path repo-root "docs" "reports" "CL5-B1-ADMITTED-SHADOW-SELECTION.json"))
(define design-path (build-path repo-root "docs" "reports" "CL5-B1-ADMITTED-SHADOW-DESIGN.md"))
(define workflow-path (build-path repo-root ".github" "workflows" "cl5-b1-admitted-shadow.yml"))
(define origin-workload-path
  (build-path repo-root "docs" "reports" "CL5-SELECTOR-ORIGIN-WORKLOAD.json"))
(define registry-path (build-path repo-root "scripts" "cl5" "contract-escalation.rkt"))
(define admission-path (build-path repo-root "tests" ".quick-admission.rktd"))

(define workload (call-with-input-file workload-path read-json))
(define selection (call-with-input-file selection-path read-json))
(define design (file->string design-path))
(define workflow (file->string workflow-path))

;; Frozen pins. Any drift is a red test: the records move together with this file.
(define pinned-sha "ac4f46659b8056e5bb78f32431a49c7804b5b06c")
(define workload-sha256 "ffe1e3dc560d7c3821e93645da36ea0378841ea3365aa11caca0894f32fff7bc")
(define selection-file-sha256 "6cbb67dbb0414f040d66e6d0f503cda3a1fe7615fe36830b01a614db93f856fd")
(define selection-digest "17601f6cfb9abb1b286138bb779b55171799e166bf26b003b0f2581d9944dbdb")
(define case-id "b1-retry-decision")
(define changed-file "extensions/gsd/delivery-retry-decision.rkt")
(define owner-detector "tests/test-gsd-delivery-retry-decision.rkt")

;; Admitted authority-table pins from CL5-B1-ADMISSION-PROPOSAL.md ("applied").
(define registry-sha256 "f2e69c664e5ffe984efc252e2ab69c257450a7d243fd8844aa117c1705688d23")
;; Pin updated for this release: tests/.quick-admission.rktd is refreshed after
;; source edits in recorded owner closures. Derive nothing here from a version
;; literal (BUG-0009). docs/reports/* is historical and is deliberately not
;; rewritten; the design report's original pin is kept separate below.
(define admission-sha256 "816d8f338993a5a4279cadfe67f935029ae6fe545563843e6517ab91a1b95b40")
(define design-admission-sha256 "f10870e29caf8adaf4016cccc5edfee2291ca07b88a2a12e2d8f44869e0b51fb")
(define racket-exe-sha256 "7674f17865fa795b21641828d839e689e01a2f17bbdd2b7d71cc59cceafa873c")

(define (contains? haystack needle)
  (and (string-index haystack needle) #t))

(define (string-index haystack needle)
  (let loop ([i 0])
    (cond
      [(> i (- (string-length haystack) (string-length needle))) #f]
      [(string=? (substring haystack i (+ i (string-length needle))) needle) i]
      [else (loop (add1 i))])))

(define (file-sha256 path)
  (sha256-hex (file->bytes path)))

(define (sorted-unique xs)
  (sort (remove-duplicates xs) string<?))

(define (case-by-id record id)
  (for/first ([c (in-list (hash-ref record 'cases))]
              #:when (equal? (hash-ref c 'id) id))
    c))

;; ---------------------------------------------------------------------------
;; Frozen workload
;; ---------------------------------------------------------------------------

(test-case "workload freezes one case on the admitted B1 changed file"
  (check-equal? (hash-ref workload 'schema) "cl5-b1-admitted-shadow/1")
  (check-equal? (file-sha256 workload-path) workload-sha256)
  (check-equal? (hash-ref workload 'pinned_tree_sha) pinned-sha)
  (define cases (hash-ref workload 'cases))
  (check-equal? (length cases) 1)
  (define c (car cases))
  (check-equal? (hash-ref c 'id) case-id)
  (check-equal? (hash-ref c 'changed_files) (list changed-file))
  (check-equal? (hash-ref c 'landed_sha) "b1410006eda9a2a2f08eea84137af3c20599e5e6")
  (check-true (contains? (hash-ref c 'source) "admitted owner"))
  (check-equal? (hash-ref (hash-ref workload 'command) 'runner) "racket scripts/run-tests/runner.rkt")
  (check-equal? (hash-ref (hash-ref workload 'command) 'concurrency) 4)
  (check-equal? (hash-ref (hash-ref workload 'command) 'prepared_environment) "off")
  (check-equal? (hash-ref (hash-ref workload 'command) 'cache) "warm"))

(test-case "comprehensive surface is frozen, explicit and justified"
  (define comprehensive (hash-ref workload 'comprehensive_files))
  (check-equal? (length comprehensive) 9)
  (check-equal? comprehensive (sorted-unique comprehensive))
  (check-not-false (member owner-detector comprehensive))
  ;; The eight reused files are exactly the frozen selector-origin surface, so the
  ;; reduction stays comparable with the earlier pilot instead of being a new one.
  (define origin (call-with-input-file origin-workload-path read-json))
  (check-equal? (sort (remove owner-detector comprehensive) string<?)
                (sort (hash-ref origin 'comprehensive_files) string<?))
  (check-true (contains? (hash-ref workload 'comprehensive_justification) owner-detector))
  (check-equal? (hash-ref (hash-ref workload 'expected_counts) 'comprehensive_files) 9)
  (check-equal? (hash-ref (hash-ref workload 'expected_counts) 'required_files) 6)
  (check-equal? (hash-ref (hash-ref workload 'expected_counts) 'selected_files) 14))

(test-case "schedule warms up and then alternates the arm order"
  (define schedule (hash-ref workload 'schedule))
  (check-equal? (hash-ref (hash-ref schedule 'warmup) 'case) case-id)
  (check-equal? (hash-ref (hash-ref schedule 'warmup) 'order) "selected-comprehensive")
  (define pairs (hash-ref schedule 'pairs))
  (check-equal? (length pairs) 1)
  (check-equal? (hash-ref (car pairs) 'case) case-id)
  (check-equal? (hash-ref (car pairs) 'order) "comprehensive-selected"))

;; ---------------------------------------------------------------------------
;; Frozen real-selector decision
;; ---------------------------------------------------------------------------

(test-case "selection record is the integrated selector's admitted-owner decision"
  (check-equal? (file-sha256 selection-path) selection-file-sha256)
  (check-equal? (hash-ref selection 'schema) "cl5-selector-origin-selection/1")
  (check-equal? (hash-ref selection 'pinned_tree_sha) pinned-sha)
  (check-equal? (hash-ref selection 'selection_digest) selection-digest)
  (check-equal? (hash-ref selection 'comprehensive_files) (hash-ref workload 'comprehensive_files))
  (define c (case-by-id selection case-id))
  (check-not-false c)
  ;; The layer resolved the tree's own contract module: not absent, not fallback.
  (check-equal? (hash-ref c 'state) "present")
  (check-equal? (hash-ref c 'status) "evaluated")
  (check-false (hash-ref c 'fallback))
  (check-equal? (hash-ref c 'problems) '())
  ;; Either admitted outcome is acceptable to the protocol; the conservative
  ;; comprehensive lane is what the admitted tree actually decides.
  (check-not-false (member (hash-ref c 'instruction) '("run-required" "run-comprehensive")))
  (check-equal? (hash-ref c 'instruction) "run-comprehensive")
  (check-equal? (hash-ref c 'verdict) "escalate")
  ;; Admission is effective: the unregistered-owner escalation codes are gone and
  ;; the only remaining escalation is the retained consumer-coverage gap.
  (check-equal? (map (lambda (e) (hash-ref e 'code)) (hash-ref c 'escalations))
                (list "no-consumer-detector"))
  (check-equal? (hash-ref (car (hash-ref c 'escalations)) 'module) changed-file)
  (check-false (contains? (~s (hash-ref c 'escalations)) "unmapped-contract"))
  (check-false (contains? (~s (hash-ref c 'escalations)) "no-required-tests")))

(test-case "selected set is required union comprehensive and counts are pinned"
  (define c (case-by-id selection case-id))
  (define required (hash-ref c 'required))
  (define comprehensive (hash-ref selection 'comprehensive_files))
  (define selected (hash-ref c 'selected_files))
  (check-equal? (length required) 6)
  (check-not-false (member owner-detector required))
  (check-equal? (length comprehensive) 9)
  (check-equal? (length selected) 14)
  (check-equal? selected (sorted-unique (append required comprehensive)))
  (check-true (subset? required selected))
  (check-true (subset? comprehensive selected))
  ;; Every selected and comprehensive file exists in this tree.
  (for ([rel (in-list selected)])
    (check-true (file-exists? (build-path repo-root rel)) rel)))

;; ---------------------------------------------------------------------------
;; Authority tables: admitted state, unchanged, and not reachable from the diff
;; ---------------------------------------------------------------------------

(test-case "authority tables carry the admitted state and did not move"
  (check-equal? (file-sha256 registry-path) registry-sha256)
  (check-equal? (file-sha256 admission-path) admission-sha256)
  (define registry (file->string registry-path))
  (for ([needle (in-list (list changed-file
                               "\"extensions/gsd/review-checkpoint.rkt\""
                               "\"extensions/gsd/review-rejection.rkt\""
                               "\"extensions/gsd/delivery-journal.rkt\""
                               owner-detector))])
    (check-true (contains? registry needle) needle))
  (define record (call-with-input-file admission-path read))
  (define owners (cdr (assoc 'owners record)))
  (define entry (assoc owner-detector owners))
  (check-not-false entry)
  (check-equal? (cdr (assoc 'status (cdr entry))) 'admitted)
  (check-equal? (cdr (assoc 'capability (cdr entry))) #f)
  (check-equal? (sort (map (lambda (p)
                             (if (string? p)
                                 p
                                 (format "~a" p)))
                           (cdr (assoc 'closure (cdr entry))))
                      string<?)
                (list "extensions/gsd/delivery-outcome.rkt" changed-file owner-detector)))

(test-case "the shadow change set cannot touch an authority table"
  (define lines (string-split workflow "\n"))
  (define start-index
    (for/first ([line (in-list lines)]
                [i (in-naturals)]
                #:when (regexp-match? #px"^          allowed='" line))
      i))
  (check-not-false start-index)
  (define end-index
    (for/first ([line (in-list lines)]
                [i (in-naturals)]
                #:when
                (and start-index (> i start-index) (contains? line "test \"$(git diff --name-only")))
      i))
  (check-not-false end-index)
  (define allowed-set
    (for/list ([l (in-list (for/list ([i (in-range start-index end-index)])
                             (list-ref lines i)))])
      (define trimmed (string-trim l))
      (define bare
        (if (string-prefix? trimmed "allowed='")
            (substring trimmed (string-length "allowed='"))
            trimmed))
      (string-trim (if (string-suffix? bare "'")
                       (substring bare 0 (sub1 (string-length bare)))
                       bare))))
  (check-equal? (sort allowed-set string<?)
                (list ".github/workflows/cl5-b1-admitted-shadow.yml"
                      "README.md"
                      (format "artifacts/tier-ownership/v~a-w0/ownership-matrix.json" q-version)
                      "docs/reports/CL5-B1-ADMITTED-SHADOW-DESIGN.md"
                      "docs/reports/CL5-B1-ADMITTED-SHADOW-SELECTION.json"
                      "docs/reports/CL5-B1-ADMITTED-SHADOW-WORKLOAD.json"
                      "tests/test-cl5-b1-admitted-shadow.rkt"))
  (for ([forbidden (in-list (list "scripts/cl5/contract-escalation.rkt"
                                  "tests/.quick-admission.rktd"
                                  "scripts/cl5/contract-layer.rkt"
                                  "scripts/cl5/selector-origin-selection.rkt"
                                  "scripts/run-tests/runner.rkt"))])
    (check-false (member forbidden allowed-set) forbidden))
  ;; ... and the pin-to-head freeze explicitly re-checks those files are untouched.
  (check-true (contains? workflow "test -z \"$(git diff --name-only \"$PINNED_SHA\" HEAD --")))

;; ---------------------------------------------------------------------------
;; Workflow shape
;; ---------------------------------------------------------------------------

(test-case "workflow dispatches by head, freezes inputs and records provenance"
  (check-true (contains? workflow "workflow_dispatch:"))
  (check-false (regexp-match?
                #px"(?m:^  (push|pull_request|pull_request_target|schedule|workflow_call):)"
                workflow))
  (check-false (contains? workflow "continue-on-error"))
  (check-false (contains? workflow "|| true"))
  (check-false (regexp-match? #px"(?m:^\\s*([Rr][Ee][Tt][Rr][Yy]|until |for .*attempt|while true))"
                              workflow))
  (check-equal? (length (regexp-match* #px"(?m:^\\s+run_arm [a-z])" workflow)) 4)
  (check-true (contains? workflow "SOURCE_SHA: ${{ inputs.source-sha }}"))
  (check-true (contains? workflow "test \"$SOURCE_SHA\" = \"$DISPATCH_SHA\""))
  (check-true (contains? workflow "git merge-base --is-ancestor \"$PINNED_SHA\" HEAD"))
  (check-true (contains? workflow (format "PINNED_SHA: ~a" pinned-sha)))
  (check-true (contains? workflow "git worktree add --detach cl5-pin \"$PINNED_SHA\""))
  (check-true (contains? workflow "git -C cl5-pin status --porcelain"))
  (check-true (contains? workflow "scripts/cl5/selector-origin-selection.rkt"))
  (check-true (contains? workflow "provenance.txt"))
  (check-true (contains? workflow "environment.txt"))
  (check-true (contains? workflow "schedule.txt"))
  (check-true (contains? workflow "inputs.txt"))
  (check-true (contains? workflow "if: always()"))
  (check-true (contains? workflow "if-no-files-found: error")))

(test-case "workflow pins both input digests and the frozen decision"
  (check-true (contains? workflow workload-sha256))
  (check-true (contains? workflow selection-file-sha256))
  (check-true (contains? workflow selection-digest))
  (check-true (contains? workflow "EXPECTED_SELECTED_COUNT: '14'"))
  (check-true (contains? workflow "EXPECTED_COMPREHENSIVE_COUNT: '9'"))
  (check-true (contains? workflow "sha256sum -c -"))
  (check-true (contains? workflow registry-sha256))
  (check-true (contains? workflow admission-sha256))
  (check-true (contains? workflow
                         (string-append "member (hash-ref c (quote instruction)) (quote ("
                                        "\\\"run-required\\\" \\\"run-comprehensive\\\""
                                        ")))")))
  ;; Fail closed on a missing or malformed input rather than measuring anyway.
  (for ([needle (in-list (list "exact-source selection digest drifted"
                               "case missing from the selected arm's selection record"
                               "selection digest drifted inside the selected arm"
                               "diff -u cl5-b1-shadow/files-selected-expected.txt"
                               "test \"${#FILES[@]}\" -gt 0"
                               "test -f \"cl5-pin/$f\""))])
    (check-true (contains? workflow needle) needle)))

(test-case "workflow validates the host class without gating the image build"
  (check-true (contains? workflow "HOST MISMATCH"))
  (check-true (contains? workflow "image_os"))
  (check-true (contains? workflow "ImageVersion"))
  ;; Recorded verbatim and shape-checked only: no equality gate on the build.
  (check-false (contains? workflow "require image_version"))
  (check-true (contains? workflow "case \"$image_version\" in"))
  (check-true (contains? workflow "racket_exe_sha256"))
  (check-true (contains? workflow racket-exe-sha256))
  (check-true (contains? workflow "AMD EPYC")))

(test-case "design record states the decision, the cost rule and the limits"
  (for ([needle (in-list (list pinned-sha
                               workload-sha256
                               selection-file-sha256
                               selection-digest
                               registry-sha256
                               design-admission-sha256
                               "Selection overhead is charged to the selected arm only"
                               "14 = required ∪ comprehensive"
                               "no-consumer-detector"
                               "No repeat is authorized"
                               "Not authorized:"
                               "40 % claim"
                               "`run-comprehensive`"))])
    (check-true (contains? design needle) needle))
  ;; Honest obstruction: this case cannot show a saving.
  (check-true (contains? design "larger** than the comprehensive arm (14 vs 9)"))
  (check-true (contains? design "not evidence of savings")))

;; ---------------------------------------------------------------------------
;; Local execution of the workflow's own arm runner against stubs
;; ---------------------------------------------------------------------------

(define (workflow-run-arm-block text)
  (define lines (string-split text "\n"))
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
  (values (string-join (for/list ([i (in-range start-index (add1 end-index))])
                         (list-ref lines i))
                       "\n")
          (drop lines (add1 end-index))))

(test-case "workflow arm schedule is the frozen alternating order"
  (define-values (_fn after) (workflow-run-arm-block workflow))
  (define calls
    (for/list ([line (in-list after)]
               #:when (regexp-match? #px"^          run_arm [a-z]+ [a-z0-9-]+ [a-z0-9]+$" line))
      (string-trim line)))
  (check-equal? calls
                '("run_arm selected b1-retry-decision warm0"
                  "run_arm comprehensive b1-retry-decision warm0"
                  "run_arm comprehensive b1-retry-decision pair1"
                  "run_arm selected b1-retry-decision pair1")))

(test-case "workflow arm runner charges selection overhead to the selected arm"
  (define-values (shell-function after) (workflow-run-arm-block workflow))
  (define calls
    (for/list ([line (in-list after)]
               #:when (regexp-match? #px"^          run_arm [a-z]+ [a-z0-9-]+ [a-z0-9]+$" line))
      (string-trim line)))
  (define fake-files "tests/fake-a.rkt\ntests/fake-b.rkt\n")
  (define stub-racket
    (string-join
     (list
      "#!/usr/bin/env bash"
      "set -euo pipefail"
      "out=\"\""
      "prev=\"\""
      "for arg in \"$@\"; do"
      "  case \"$arg\" in"
      "    *runner.rkt) if [ \"${STUB_RUNNER_RC:-0}\" != 0 ]; then exit \"${STUB_RUNNER_RC}\"; fi;;"
      "  esac"
      "done"
      "out=\"\""
      "prev=\"\""
      "for arg in \"$@\"; do"
      "  if [ \"${prev}\" = --out ] || [ \"${prev}\" = --json-out ]; then out=\"$arg\"; fi"
      "  prev=\"$arg\""
      "done"
      "if [ -n \"$out\" ]; then printf '{}\\n' > \"$out\"; fi"
      "for arg in \"$@\"; do"
      "  case \"$arg\" in"
      "    *selector-origin-selection.rkt) exit 0;;"
      "    *runner.rkt) printf 'stub runner\\n'; exit 0;;"
      "  esac"
      "done"
      "printf 'tests/fake-a.rkt\\ntests/fake-b.rkt\\n'")
     "\n"))
  (define (stub-clock root)
    (string-join (list "#!/usr/bin/env bash"
                       "set -euo pipefail"
                       (format "root=~a" root)
                       "n=1000"
                       "if [ -f \"$root/.clock\" ]; then read -r n < \"$root/.clock\"; fi"
                       "n=$((n + 137))"
                       "printf '%s\\n' \"$n\" > \"$root/.clock\""
                       "printf '%s\\n' \"$n\"")
                 "\n"))
  (define stub-cat
    (string-join '("#!/usr/bin/env bash" "printf '0.00 0.00 0.00 1/100 12345\\n'") "\n"))
  (define bash-path (find-executable-path "bash"))
  (check-not-false bash-path)
  (define (write-stub! bin name content)
    (define p (build-path bin name))
    (call-with-output-file p #:exists 'replace (lambda (o) (display content o)))
    (check-true (system (format "chmod +x ~a" (path->string p)))))
  (define (prepare-root! root)
    (make-directory* (build-path root "cl5-b1-shadow"))
    (make-directory* (build-path root "cl5-pin"))
    (define bin (build-path root "bin"))
    (make-directory* bin)
    (write-stub! bin "racket" stub-racket)
    (write-stub! bin "date" (stub-clock root))
    (write-stub! bin "cat" stub-cat)
    (make-directory* (build-path root "tests"))
    (for ([name (in-list '("fake-a.rkt" "fake-b.rkt"))])
      (call-with-output-file (build-path root "tests" name)
                             #:exists 'replace
                             (lambda (o) (display ";; stub\n" o))))
    (for ([name (in-list '("files-selected-expected.txt" "files-comprehensive-expected.txt"))])
      (call-with-output-file (build-path root "cl5-b1-shadow" name)
                             #:exists 'replace
                             (lambda (o) (display fake-files o)))))
  (define (run-shell! root script [extra-env '()])
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set!
     env
     #"PATH"
     (string->bytes/utf-8
      (string-append (path->string (build-path root "bin")) ":" (or (getenv "PATH") ""))))
    (for ([pair (in-list extra-env)])
      (environment-variables-set! env
                                  (string->bytes/utf-8 (car pair))
                                  (string->bytes/utf-8 (cdr pair))))
    (define-values (proc out in err)
      (parameterize ([current-environment-variables env])
        (subprocess #f #f #f bash-path "-c" script)))
    (close-output-port in)
    (define stdout (port->string out))
    (define stderr (port->string err))
    (subprocess-wait proc)
    (values (subprocess-status proc) stdout stderr))
  (define (preflight-script root)
    (string-join
     (list "set -euo pipefail"
           (format "PINNED_SHA=~a" pinned-sha)
           (format "SELECTION_DIGEST=~a" selection-digest)
           (format "CASE_ID=~a" case-id)
           (format "cd ~a" (path->string root))
           shell-function
           (string-join calls "\n")
           "printf 'load_after=%s\\n' \"$(cat /proc/loadavg)\" >> cl5-b1-shadow/schedule.txt")
     "\n"))
  (define (schedule-fields root)
    (for/list ([line (in-list (string-split
                               (file->string (build-path root "cl5-b1-shadow" "schedule.txt"))
                               "\n"))]
               #:when (string-prefix? line "invocation="))
      (for/hash ([field (in-list (string-split line " "))])
        (define idx (string-index field "="))
        (values (substring field 0 idx) (substring field (add1 idx))))))
  (define root (make-temporary-directory "cl5-b1-shadow-preflight-~a"))
  (dynamic-wind
   void
   (lambda ()
     (prepare-root! root)
     (define-values (rc _stdout stderr) (run-shell! root (preflight-script root)))
     (check-equal? rc 0 (format "preflight failed: ~a" stderr))
     (define records (schedule-fields root))
     (check-equal? (length records) 4)
     (for ([r (in-list records)])
       (define overhead (string->number (hash-ref r "selection_overhead_ms")))
       (define wall (string->number (hash-ref r "process_wall_ms")))
       (define full (string->number (hash-ref r "full_cost_ms")))
       (check-equal? (hash-ref r "files") "2")
       (check-equal? (hash-ref r "rc") "0")
       (check-true (> wall 0))
       (check-equal? full (+ wall overhead))
       (if (equal? (hash-ref r "arm") "selected")
           (check-true (> overhead 0))
           (check-equal? overhead 0)))
     (check-equal? (length (filter (lambda (r)
                                     (> (string->number (hash-ref r "selection_overhead_ms")) 0))
                                   records))
                   2)
     (define artifacts (map path->string (directory-list (build-path root "cl5-b1-shadow"))))
     (check-equal? (length (filter (lambda (p) (regexp-match? #px"^selection-.*[.]json$" p))
                                   artifacts))
                   2)
     (check-equal? (length (filter (lambda (p) (regexp-match? #px"^run-.*[.]json$" p)) artifacts)) 4)
     (check-equal? (length (filter (lambda (p) (regexp-match? #px"^files-selected-b1.*[.]txt$" p))
                                   artifacts))
                   2)
     (check-equal?
      (length (filter (lambda (p) (regexp-match? #px"^files-comprehensive-b1.*[.]txt$" p)) artifacts))
      2)
     (check-true (contains? (file->string (build-path root "cl5-b1-shadow" "schedule.txt"))
                            "load_after=")))
   (lambda () (delete-directory/files root)))
  ;; A failing arm is terminal: no retry, no later invocation.
  (define bad-root (make-temporary-directory "cl5-b1-shadow-preflight-bad-~a"))
  (dynamic-wind
   void
   (lambda ()
     (prepare-root! bad-root)
     (define-values (rc _stdout _stderr)
       (run-shell! bad-root (preflight-script bad-root) (list (cons "STUB_RUNNER_RC" "1"))))
     (check-false (= rc 0))
     (define artifacts (map path->string (directory-list (build-path bad-root "cl5-b1-shadow"))))
     (check-equal? (length (filter (lambda (p) (regexp-match? #px"^selection-.*[.]json$" p))
                                   artifacts))
                   1)
     (check-equal? (filter (lambda (p) (regexp-match? #px"^run-.*[.]json$" p)) artifacts) '())
     (check-equal? (length (filter (lambda (p) (string-prefix? p "invocation="))
                                   (string-split (file->string (build-path bad-root
                                                                           "cl5-b1-shadow"
                                                                           "schedule.txt"))
                                                 "\n")))
                   1))
   (lambda () (delete-directory/files bad-root))))

(test-case "workflow digest gate rejects a drifted selection record"
  (define digest-line
    (for/first ([line (in-list (string-split workflow "\n"))]
                #:when (and (contains? line "racket -e \"")
                            (contains? line "selection digest drifted inside the selected arm")))
      line))
  (check-not-false digest-line)
  ;; Recover the expression the workflow actually evaluates.
  (define trimmed (string-trim digest-line))
  (define m (regexp-match #px"^racket -e \"(.*)\"$" trimmed))
  (check-not-false m)
  (define expression (string-replace (cadr m) "\\\"" "\""))
  (define root (make-temporary-directory "cl5-b1-shadow-digest-~a"))
  (dynamic-wind
   void
   (lambda ()
     (make-directory* (build-path root "cl5-b1-shadow"))
     (define arm-path
       (build-path root "cl5-b1-shadow" (format "selection-selected-~a-warm0.json" case-id)))
     (copy-file selection-path arm-path)
     (define substituted
       (for/fold ([e expression])
                 ([pair (in-list (list (cons "$arm" "selected")
                                       (cons "$case_id" case-id)
                                       (cons "$label" "warm0")
                                       (cons "$SELECTION_DIGEST" selection-digest)))])
         (string-replace e (car pair) (cdr pair))))
     (define ok?
       (parameterize ([current-directory root])
         (system* (find-executable-path "racket") "-e" substituted)))
     (check-true ok?)
     ;; Same gate on a record whose digest was altered must fail closed.
     (define drifted (call-with-input-file arm-path read-json))
     (call-with-output-file
      arm-path
      (lambda (o) (write-json (hash-set drifted 'selection_digest (make-string 64 #\0)) o))
      #:exists 'replace)
     (define drift-ok?
       (parameterize ([current-directory root]
                      [current-error-port (open-output-nowhere)])
         (system* (find-executable-path "racket") "-e" substituted)))
     (check-false drift-ok?))
   (lambda () (delete-directory/files root))))

(test-case "admitted B1 shadow result preserves the observed no-saving outcome"
  (define result-path (build-path repo-root "docs" "reports" "CL5-B1-ADMITTED-SHADOW-RESULT.json"))
  (define result (call-with-input-file result-path read-json))
  (check-equal? (hash-ref result 'schema) "cl5-b1-admitted-shadow-result/1")
  (check-equal? (hash-ref result 'workflow_run_id) 46357744690)
  (check-equal? (hash-ref result 'artifact_zip_sha256)
                "c3edb295841fa5e812f883f7ce3ff58e39b3251e14d5aa318a2bc0ebfc0d6ff9")
  (check-equal? (hash-ref result 'selection_digest) selection-digest)
  (define selector (hash-ref result 'selector))
  (check-equal? (hash-ref selector 'instruction) "run-comprehensive")
  (check-equal? (hash-ref selector 'verdict) "escalate")
  (check-equal? (hash-ref selector 'required_count) 6)
  (check-equal? (hash-ref selector 'comprehensive_count) 9)
  (check-equal? (hash-ref selector 'selected_count) 14)
  (define measurement (hash-ref result 'measurement))
  (define pair1 (hash-ref measurement 'pair1))
  (check-equal? (hash-ref pair1 'comprehensive_full_cost_ms) 206468)
  (check-equal? (hash-ref pair1 'selected_full_cost_ms) 447006)
  (check-equal? (hash-ref pair1 'selected_selection_overhead_ms) 1848)
  (check-true (< (hash-ref measurement 'S_full_cost) 0))
  (check-equal? (hash-ref result 'outcome) "NO_SAVING")
  (check-true (file-exists?
               (build-path repo-root "docs" "reports" "CL5-B1-ADMITTED-SHADOW-RESULT.md"))))
