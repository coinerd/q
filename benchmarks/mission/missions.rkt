#lang racket/base

;; benchmarks/mission/missions.rkt — representative mission workload definitions.
;;
;; Each workload is a `mission-spec`: a scripted provider response sequence
;; (deterministic), the prompts to run, session configuration, and a
;; deterministic expected outcome. Workloads exercise the real q runtime:
;; SDK runtime creation, session lifecycle, context assembly, provider turns,
;; tool scheduling, subagent spawn, persistence and resume.

(require racket/file
         racket/list
         (only-in racket/path path-only)
         racket/string
         "provider.rkt")

(provide (struct-out mission-spec)
         all-workload-names
         lookup-workload
         build-workload)

;; ------------------------------------------------------------
;; Mission spec struct
;; ------------------------------------------------------------

;; name            — symbol
;; description     — string
;; max-iterations  — loop cap for the session
;; parallel?       — parent tool batch parallelism (parallel-tools)
;; setup           : path-string? -> void ; populate the temp project dir
;; script          : path-string? -> (listof turn-spec)
;; prompts         — (listof string); one run-prompt! per prompt
;; resume?         — #t: close the session after the first half of prompts,
;;                   then resume by id and run the rest
;; cancel-after-tool-events — #f or n: cancel the token after n tool starts
;; final-text      — exact expected final assistant text (determinism check)
;; expected-min-spawns — structural assertion for subagent workloads
(struct mission-spec
        (name description
              max-iterations
              parallel?
              setup
              script
              prompts
              resume?
              cancel-after-tool-events
              final-text
              expected-min-spawns)
  #:transparent)

;; ------------------------------------------------------------
;; Helpers
;; ------------------------------------------------------------

(define NOTES-CONTENT
  (string-append "# Project notes\n\n"
                 "The service module exposes a public API with three functions:\n"
                 "- service-start! initializes the runtime and begins the event loop\n"
                 "- service-stop! drains pending work and shuts down cleanly\n"
                 "- service-status returns a snapshot of current worker state\n\n"
                 "Configuration lives in service-config.rkt; defaults are conservative.\n"))

;; filler text used to grow context deterministically
(define (context-filler i)
  (define line
    "Turn record: the agent inspected module boundaries and recorded an observation for later reuse.\n")
  (string-append "Observation block "
                 (number->string i)
                 ":\n"
                 (apply string-append (make-list 24 line))))

;; read NOTES.md tool call item
(define (read-notes)
  (list "read" (hasheq 'path "NOTES.md")))

;; default usage for most turns
(define (usage n-in)
  (list 'usage (hasheq 'inputTokens n-in 'outputTokens 20)))

;; ------------------------------------------------------------
;; Setup functions
;; ------------------------------------------------------------

(define (setup-notes-project dir)
  (define notes (build-path dir "NOTES.md"))
  (write-file-if-missing! notes NOTES-CONTENT)
  (for ([i (in-range 8)])
    (define f (build-path dir (format "src/module-~a.rkt" i)))
    (make-directory* (path-only f))
    (write-file-if-missing!
     f
     (format "#lang racket/base\n;; module ~a\n(define (run-~a x) (+ x ~a))\n" i i i))))

(define (write-file-if-missing! path content)
  (unless (file-exists? path)
    (with-output-to-file path (lambda () (display content)) #:exists 'error)))

;; script for N single-read turns followed by a final text turn
(define (read-loop-script n dir)
  (append (for/list ([i (in-range (sub1 n))])
            (list (list 'tools (list (read-notes))) (usage 200)))
          (list (list (list 'text "Mission complete: all turns executed.") (usage 200)))))

;; script for one batch of K tool calls, then final text
(define (batch-script k dir)
  (define calls
    (for/list ([i (in-range k)])
      (list "read" (hasheq 'path (format "src/module-~a.rkt" i)))))
  (list (list (list 'tools calls) (usage 400))
        (list (list 'text "Batch mission complete.") (usage 400))))

;; script for a repo edit + verify cycle
(define (repo-edit-script dir)
  (list
   (list
    (list
     'tools
     (list (list "write"
                 (hasheq 'path "generated/output.txt" 'content "line one\nline two\nline three\n"))))
    (usage 300))
   (list
    (list
     'tools
     (list
      (list
       "edit"
       (hasheq 'path "generated/output.txt" 'old-text "line two" 'new-text "line two (edited)"))))
    (usage 300))
   (list (list 'tools (list (list "bash" (hasheq 'command "wc -l generated/output.txt"))))
         (usage 300))
   (list (list 'text "Repository modification and verification complete.") (usage 300))))

;; script for a spawn mission: parent spawns one child per turn, children
;; answer from request-addressed provider responses (sequential, deterministic).
;; Child turns must not consume parent script slots: the inherited provider
;; serves both sessions and their relative timing is not part of the contract.
(define (spawn-script n dir)
  (define turns
    (for/list ([i (in-range n)])
      (list (list 'tools
                  (list (list "spawn-subagent"
                              (hasheq 'task
                                      (format "Child task ~a: read NOTES.md and summarize." i)
                                      'max-turns
                                      1))))
            (usage 250))))
  (append turns
          (list (list (list 'text (format "Spawn mission complete: ~a children finished." n))
                      (usage 250)))))

;; growing-context script: N turns each appending a large assistant text block
;; plus one read; final turn text only.
(define (growing-script n dir)
  (append (for/list ([i (in-range (sub1 n))])
            (list (list 'text (context-filler i)) (list 'tools (list (read-notes))) (usage 500)))
          (list (list (list 'text "Growing-context mission complete.") (usage 500)))))

;; cancel script: many read turns; the runner cancels early
(define (cancel-script dir)
  (append (for/list ([i (in-range 50)])
            (list (list 'tools (list (read-notes))) (usage 200)))
          (list (list (list 'text "Should not be reached.") (usage 200)))))

;; ------------------------------------------------------------
;; Workload registry
;; ------------------------------------------------------------

(define turns-prompt
  "Work through the repository notes module by module and keep going until every turn is done.")

(define (mission-spec* name
                       description
                       max-iterations
                       parallel?
                       setup
                       script
                       prompts
                       [resume? #f]
                       [cancel-after #f]
                       [final-text #f]
                       [expected-min-spawns 0])
  (mission-spec name
                description
                max-iterations
                parallel?
                setup
                script
                prompts
                resume?
                cancel-after
                final-text
                expected-min-spawns))

(define (all-workload-names)
  '(turns-10 turns-50
             turns-100
             turns-200
             turns-400
             tools-seq-8
             tools-par-8
             subagents-2
             subagents-4
             subagents-8
             growing-context-30
             resume-continue
             cancel-mid-mission
             repo-edit-verify
             concurrent-2))

(define (lookup-workload name)
  (case name
    [(turns-10)
     (mission-spec* 'turns-10
                    "Single-agent mission, 10 provider turns"
                    20
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 10 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [(turns-50)
     (mission-spec* 'turns-50
                    "Single-agent mission, 50 provider turns"
                    60
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 50 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [(turns-100)
     (mission-spec* 'turns-100
                    "Single-agent mission, 100 provider turns"
                    110
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 100 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [(turns-200)
     (mission-spec* 'turns-200
                    "Single-agent mission, 200 provider turns (scaling probe)"
                    210
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 200 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [(turns-400)
     (mission-spec* 'turns-400
                    "Single-agent mission, 400 provider turns (scaling probe)"
                    410
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 400 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [(tools-seq-8)
     (mission-spec* 'tools-seq-8
                    "One sequential 8-tool batch, then final"
                    10
                    #f
                    setup-notes-project
                    (lambda (d) (batch-script 8 d))
                    (list "Read all eight modules, then summarize.")
                    #f
                    #f
                    "Batch mission complete.")]
    [(tools-par-8)
     (mission-spec* 'tools-par-8
                    "One parallel 8-tool batch, then final"
                    10
                    #t
                    setup-notes-project
                    (lambda (d) (batch-script 8 d))
                    (list "Read all eight modules in parallel, then summarize.")
                    #f
                    #f
                    "Batch mission complete.")]
    [(subagents-2)
     (mission-spec* 'subagents-2
                    "Sequential multi-agent mission with 2 subagents"
                    12
                    #f
                    setup-notes-project
                    (lambda (d) (spawn-script 2 d))
                    (list "Delegate the notes summary to two subagents, then report.")
                    #f
                    #f
                    "Spawn mission complete: 2 children finished."
                    2)]
    [(subagents-4)
     (mission-spec* 'subagents-4
                    "Sequential multi-agent mission with 4 subagents"
                    16
                    #f
                    setup-notes-project
                    (lambda (d) (spawn-script 4 d))
                    (list "Delegate the notes summary to four subagents, then report.")
                    #f
                    #f
                    "Spawn mission complete: 4 children finished."
                    4)]
    [(subagents-8)
     (mission-spec* 'subagents-8
                    "Sequential multi-agent mission with 8 subagents"
                    24
                    #f
                    setup-notes-project
                    (lambda (d) (spawn-script 8 d))
                    (list "Delegate the notes summary to eight subagents, then report.")
                    #f
                    #f
                    "Spawn mission complete: 8 children finished."
                    8)]
    [(growing-context-30)
     (mission-spec* 'growing-context-30
                    "30-turn mission with monotonically growing context"
                    40
                    #f
                    setup-notes-project
                    (lambda (d) (growing-script 30 d))
                    (list turns-prompt)
                    #f
                    #f
                    "Growing-context mission complete.")]
    [(resume-continue)
     (mission-spec* 'resume-continue
                    "8-turn mission, close, resume, continue 4 more turns"
                    20
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 12 d))
                    (list turns-prompt "Continue with the remaining modules.")
                    #t
                    #f
                    "Mission complete: all turns executed.")]
    [(cancel-mid-mission)
     (mission-spec* 'cancel-mid-mission
                    "50-turn script cancelled after 5 tool starts"
                    60
                    #f
                    setup-notes-project
                    cancel-script
                    (list turns-prompt)
                    #f
                    5
                    #f)]
    [(repo-edit-verify)
     (mission-spec* 'repo-edit-verify
                    "Write, edit and verify a repository file (write/edit/bash)"
                    10
                    #t
                    setup-notes-project
                    repo-edit-script
                    (list "Create the output file, edit it, then verify it.")
                    #f
                    #f
                    "Repository modification and verification complete.")]
    [(concurrent-2)
     (mission-spec* 'concurrent-2
                    "Two independent sessions, four round-robin prompts (responsiveness probe)"
                    12
                    #f
                    setup-notes-project
                    (lambda (d) (read-loop-script 4 d))
                    (list "Session A prompt 1: inspect the notes."
                          "Session B prompt 1: inspect the notes."
                          "Session A prompt 2: inspect the notes."
                          "Session B prompt 2: inspect the notes.")
                    #f
                    #f
                    "Mission complete: all turns executed.")]
    [else #f]))

;; build-workload resolves the script against the mission project dir
(define (build-workload name dir)
  (define spec (lookup-workload name))
  (and spec ((mission-spec-setup spec) dir) spec))
