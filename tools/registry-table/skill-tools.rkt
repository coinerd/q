#lang racket/base

;; tools/registry-table/skill-tools.rkt — Skill-related built-in tool specs
;; STABILITY: internal

(require racket/base
         "spec.rkt"
         "../tool.rkt"
         "../builtins/spawn-subagent.rkt"
         "../builtins/skill-router.rkt"
         "../builtins/session-recall.rkt"
         "../builtins/save-conclusion.rkt"
         "../builtins/set-task-state.rkt"
         "../builtins/record-conclusion.rkt"
         "../builtins/delete-lines.rkt")

(provide skill-tool-specs)

(define skill-tool-specs
  (list
   ;; save-conclusion
   (make-tool-spec*
    "save-conclusion"
    "Save a distilled insight or conclusion about the current task."
    (hasheq
     'type
     "object"
     'required
     '("content")
     'properties
     (hasheq
      'content
      (hasheq 'type "string" 'description "The conclusion text")
      'category
      (hasheq 'type
              "string"
              'description
              "Category: fact, decision, pattern, error-cause, test-result (default: fact)")
      'tags
      (hasheq
       'type
       "array"
       'items
       (hasheq 'type "string")
       'description
       "List of relevance tags for state-aware filtering (JSON strings, normalized internally)")))
    tool-save-conclusion
    #f
    'memory-write)
   ;; record_conclusion
   (make-tool-spec*
    "record_conclusion"
    (string-append
     "Record a distilled insight or conclusion about the current task. "
     "Use after discovering important facts, making decisions, identifying patterns, "
     "finding error causes, or getting test results. "
     "Conclusions replace raw file contents in the prompt when the agent moves past exploration, "
     "enabling context optimization.")
    (hasheq
     'type
     "object"
     'required
     '("text")
     'properties
     (hasheq 'text
             (hasheq 'type "string" 'description "The conclusion text")
             'category
             (hasheq 'type
                     "string"
                     'description
                     "Category: fact, decision, pattern, error-cause, test-result (default: fact)")
             'tags
             (hasheq 'type
                     "array"
                     'items
                     (hasheq 'type "string")
                     'description
                     "List of relevance tags for state-aware filtering")))
    tool-record_conclusion
    #f
    'memory-write)
   ;; set-task-state
   (make-tool-spec*
    "set-task-state"
    "Transition the current task state. Valid states: idle, exploration, planning, implementation, verification, debugging."
    (hasheq
     'type
     "object"
     'required
     '("state" "event")
     'properties
     (hasheq
      'state
      (hasheq 'type
              "string"
              'description
              "Target state: idle, exploration, planning, implementation, verification, debugging")
      'event
      (hasheq
       'type
       "string"
       'description
       "Transition event: begin-explore, begin-plan, begin-implement, begin-verify, begin-debug, task-complete, revisit, force-transition")))
    tool-set-task-state
    #f
    'plan-write)
   ;; spawn-subagent
   (make-tool-spec*
    "spawn-subagent"
    "Spawn an isolated child agent to execute a delegated task"
    (hasheq
     'type
     "object"
     'required
     '("task")
     'properties
     (hasheq
      'task
      (hasheq 'type "string" 'description "Task description for the child agent")
      'role
      (hasheq 'type "string" 'description "Role prompt to load")
      'model
      (hasheq 'type "string" 'description "Model override for child")
      'max-turns
      (hasheq 'type "integer" 'description "Max turns (default 5)")
      'tools
      (hasheq 'type
              "array"
              'items
              (hasheq 'type "string")
              'description
              "Allowed tool names for child")
      'capabilities
      (hasheq
       'type
       "array"
       'items
       (hasheq 'type
               "string"
               'enum
               '("read-only" "file-write"
                             "shell-exec"
                             "plan-write"
                             "git-write"
                             "network"
                             "memory-write"
                             "browser"
                             "subagent"))
       'description
       "Capability filter: child only gets tools matching these capabilities. Default: all child-safe tools.")))
    tool-spawn-subagent
    #f
    'subagent)
   ;; spawn-subagents
   (make-tool-spec*
    "spawn-subagents"
    (string-append "Run multiple subagent tasks in parallel with bounded concurrency. "
                   "Each subagent runs its own agent loop (up to max-turns iterations). "
                   "The entire batch must complete within a 5-minute deadline "
                   "(configurable via batch-timeout-ms). "
                   "Recommended: keep tasks focused (1-3 tool calls each), "
                   "use max-turns=5 for quick lookups, max-turns=10 for analysis. "
                   "Fewer jobs (2-3) complete faster than many (6+).")
    (hasheq
     'type
     "object"
     'required
     '("jobs")
     'properties
     (hasheq
      'batchId
      (hasheq 'type
              "string"
              'minLength
              1
              'maxLength
              128
              'pattern
              "^[A-Za-z0-9][A-Za-z0-9._:-]{0,127}$")
      'batch-timeout-ms
      (hasheq
       'type
       "integer"
       'minimum
       10000
       'maximum
       600000
       'description
       "Batch deadline in milliseconds. Default 300000 (5 min). Jobs not finished by deadline are cancelled.")
      'jobs
      (hasheq
       'type
       "array"
       'minItems
       1
       'maxItems
       12
       'description
       "Array of bounded job objects; task is required and delegated capabilities are concrete."
       'items
       (hasheq
        'type
        "object"
        'required
        '("task")
        'properties
        (hasheq
         'task
         (hasheq 'type "string" 'minLength 1 'maxLength 100000)
         'role
         (hasheq 'type "string" 'maxLength 10000)
         'model
         (hasheq 'type "string" 'maxLength 200)
         'max-turns
         (hasheq 'type "integer" 'minimum 1)
         'jobId
         (hasheq 'type
                 "string"
                 'minLength
                 1
                 'maxLength
                 128
                 'pattern
                 "^[A-Za-z0-9][A-Za-z0-9._:-]{0,127}$")
         'capabilities
         (hasheq 'type
                 "array"
                 'items
                 (hasheq 'type
                         "string"
                         'enum
                         '("read-only" "file-write"
                                       "shell-exec"
                                       "plan-write"
                                       "git-write"
                                       "network"
                                       "memory-write"
                                       "browser"
                                       "subagent"))
                 'description
                 "Concrete delegated capabilities; an explicit empty array grants no child tools."))))
      'maxParallel
      (hasheq 'type
              "integer"
              'minimum
              1
              'maximum
              3
              'description
              "Max concurrent subagents (1-3, default 3)")
      'aggregate
      (hasheq 'type "boolean" 'description "Include aggregated summary in response (default true)")))
    tool-spawn-subagents
    #f
    'subagent)
   ;; session_recall
   (make-tool-spec*
    "session_recall"
    (string-append
     "Retrieve earlier session entries that are not in your current context. "
     "Use the Session History Catalog to find relevant entry IDs. "
     "Provide one of: entry_ids (list of IDs), query (text search), or range (from/to IDs). "
     "Returns up to 5 entries per call. Results are ephemeral — only in context for this turn.")
    (hasheq 'type
            "object"
            'required
            '()
            'properties
            (hasheq 'entry_ids
                    (hasheq 'type
                            "array"
                            'items
                            (hasheq 'type "string")
                            'description
                            "Entry IDs to retrieve from session history")
                    'query
                    (hasheq 'type "string" 'description "Text search query to find relevant entries")
                    'range
                    (hasheq 'type
                            "object"
                            'properties
                            (hasheq 'from
                                    (hasheq 'type "string" 'description "Start entry ID")
                                    'to
                                    (hasheq 'type "string" 'description "End entry ID"))
                            'description
                            "Retrieve a range of entries by ID (inclusive)")))
    tool-session-recall
    #f
    'read-only)
   ;; skill-route
   (make-tool-spec*
    "skill-route"
    (string-append
     "Discover, search, load skills, or execute mas-workflow skills. "
     "Actions: list (all skills), match (search), load (full content), workflow (execute pipeline).")
    (hasheq
     'type
     "object"
     'required
     '()
     'properties
     (hasheq 'action
             (hasheq 'type
                     "string"
                     'description
                     "Action: list, match, load, or workflow (execute mas-workflow)")
             'query
             (hasheq 'type "string" 'description "Search query for match action")
             'name
             (hasheq 'type "string" 'description "Skill name for load or workflow action")
             'variables
             (hasheq 'type
                     "object"
                     'description
                     "Template variables for workflow action (e.g., {file: \"src/main.rkt\"})")))
    tool-skill-route
    #f
    'read-only)
   ;; NOTE: discovery actions are read-only, but the workflow action spawns
   ;; child work. The coarse tool-level permission classification therefore
   ;; marks skill-route as needs-approval. Its capability remains read-only for
   ;; compatibility; spawned steps enforce their own declared capabilities.)
   ;; delete-lines
   (make-tool-spec*
    "delete-lines"
    (string-append
     "Delete a bounded range of lines from a file by 1-based line number. Use instead of shell `sed -i`, "
     "`awk -i`, in-place rewrites or redirection when removing 3+ consecutive lines; read the file first "
     "to identify exact line numbers. Deletes are backed up and applied atomically.")
    (hasheq 'type
            "object"
            'required
            '("path" "start-line" "end-line")
            'properties
            (hasheq 'path
                    (hasheq 'type "string" 'description "Path to file")
                    'start-line
                    (hasheq 'type "integer" 'description "1-based start line (inclusive)")
                    'end-line
                    (hasheq 'type "integer" 'description "1-based end line (inclusive)")))
    tool-delete-lines
    "Prefer delete-lines over edit for removing 3+ consecutive lines. Read the file first to identify exact line numbers."
    'file-write)))
