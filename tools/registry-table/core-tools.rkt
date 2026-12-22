#lang racket/base

;; tools/registry-table/core-tools.rkt — Core built-in tool specs
;; STABILITY: internal

(require "../tool.rkt"
         "../builtins/read.rkt"
         "../builtins/write.rkt"
         "../builtins/edit.rkt"
         "../builtins/delete-lines.rkt"
         "../builtins/bash.rkt"
         "../builtins/grep.rkt"
         "../builtins/find.rkt"
         "../builtins/ls.rkt"
         "../builtins/date.rkt"
         "../builtins/git-inspect.rkt")

(provide core-tool-specs)

;; Re-export tool-spec struct from parent (imported via ../tool.rkt's re-export)
(require (only-in "spec.rkt" tool-spec make-tool-spec*))

(define core-tool-specs
  (list
   ;; read
   (make-tool-spec*
    "read"
    (string-append
     "Read a bounded page of file contents with line numbers (default limit 2000 lines; "
     "hard caps 2000 lines and 50000 UTF-8 bytes per page; complete lines only). "
     "Paginate large files with offset/limit and follow the truncation notice's next offset. "
     "A single line larger than the byte cap returns a structured oversized-line error instead of a partial line. "
     "Use this instead of the shell `cat`/`head`/`tail`/`sed -n` commands: pass offset/limit to page through a file "
     "rather than piping its whole content into another command.")
    (hasheq
     'type
     "object"
     'required
     '("path")
     'properties
     (hasheq
      'path
      (hasheq 'type "string" 'description "Path to file to read")
      'offset
      (hasheq 'type "integer" 'minimum 1 'description "1-based line number to start from (default 1)")
      'limit
      (hasheq
       'type
       "integer"
       'minimum
       1
       'description
       "Max display lines per page (default 2000, hard cap 2000; pages are also capped at 50000 UTF-8 bytes)")))
    tool-read
    (string-append
     "When making parallel read calls, include the 'path' parameter in EVERY call. Never pass a bare line number without a path. "
     "Prefer read over `cat`/`head`/`tail` for file inspection; use offset/limit for the wanted page.")
    'read-only)
   ;; write
   (make-tool-spec*
    "write"
    (string-append
     "Write (create or replace) a file with the given content. Use this instead of shell redirection "
     "(`> file`, `cat > file`, `tee`) or heredocs: paths are canonicalized, safe-mode checked, and "
     "writes are size-budgeted and atomic.")
    (hasheq 'type
            "object"
            'required
            '("path" "content")
            'properties
            (hasheq 'path
                    (hasheq 'type "string" 'description "Path to file to write")
                    'content
                    (hasheq 'type "string" 'description "Content to write")))
    tool-write
    (string-append
     "Use write to create or fully replace files instead of shell redirection or heredocs; "
     "for small targeted changes prefer edit, which requires an exact old-text from a prior read.")
    'file-write)
   ;; edit
   (make-tool-spec*
    "edit"
    (string-append
     "Edit a file by replacing exact text. old-text MUST be copied verbatim from a prior read result — do not guess. "
     "Use this instead of in-place `sed -i`/`perl -pi` edits or shell redirection: structured exact replacement "
     "keeps the change reviewable and preserves file identity.")
    (hasheq
     'type
     "object"
     'required
     '("path" "old-text" "new-text")
     'properties
     (hasheq
      'path
      (hasheq 'type "string" 'description "Path to file to edit")
      'old-text
      (hasheq 'type
              "string"
              'description
              "EXACT text to replace, copied verbatim from a read result. Do not type from memory.")
      'new-text
      (hasheq 'type "string" 'description "Replacement text")
      'fuzzy?
      (hasheq
       'type
       "boolean"
       'description
       "Enable whitespace-tolerant matching (default false). Ambiguous matches are rejected; boolean values only.")
      'max-old-text-len
      (hasheq
       'type
       "integer"
       'description
       "Optional per-call override for max old-text length (default 2000, ceiling 2000). Use for whole-form replacements only.")))
    tool-edit
    (string-append
     "IMPORTANT: old-text must match the file content exactly. Copy it verbatim from a prior "
     "read tool result. If edit fails, re-read the file first. "
     "Keep old-text short — ideally under 2000 chars (~80 lines). "
     "If you need to replace a whole nested form, pass max-old-text-len explicitly (up to 2000) "
     "and replace the entire form in one edit; do not split a nested form into partial edits. "
     "Set fuzzy? to boolean true only for whitespace drift; ambiguous fuzzy matches are rejected. "
     "Use edit rather than `sed -i` for targeted changes; prefer write to create or fully replace a file.")
    'file-write)
   ;; bash
   (make-tool-spec* "bash"
                    "Execute a shell command"
                    (hasheq 'type
                            "object"
                            'required
                            '("command")
                            'properties
                            (hasheq 'command
                                    (hasheq 'type "string" 'description "Shell command to run")
                                    'timeout
                                    (hasheq 'type "number" 'description "Timeout in seconds")
                                    'working-directory
                                    (hasheq 'type "string" 'description "Working directory")))
                    tool-bash
                    #f
                    'shell-exec)
   ;; grep
   (make-tool-spec*
    "grep"
    (string-append
     "Search file contents for a symbol or text pattern — use this instead of shell `grep`/`grep -r`/`rg` "
     "for symbol and text discovery. "
     "Accepts a regex pattern and a file or directory path, with glob filtering, case-insensitive matching, "
     "result caps and context lines; recursive directory search is built in.")
    (hasheq 'type
            "object"
            'required
            '("pattern" "path")
            'properties
            (hasheq 'pattern
                    (hasheq 'type "string" 'description "Regex pattern to search for")
                    'path
                    (hasheq 'type "string" 'description "File or directory to search")
                    'glob
                    (hasheq 'type "string" 'description "File glob filter")
                    'case-insensitive?
                    (hasheq 'type "boolean" 'description "Case insensitive match")
                    'max-results
                    (hasheq 'type "integer" 'description "Max matches")
                    'context-lines
                    (hasheq 'type "integer" 'description "Context lines around match")))
    tool-grep
    "Use grep for content search instead of shell `grep -r`/`rg`; for locating files by name use find, not `find | grep`."
    'read-only)
   ;; find
   (make-tool-spec*
    "find"
    (string-append
     "Find files and directories by name or type — use this instead of the shell `find` command "
     "(including `find | grep` pipelines: pass the name glob directly instead of filtering with grep). "
     "R97 output contract: every content result string is an ABSOLUTE filesystem path "
     "(was root-relative display), directly passable as read's path argument; "
     "details carry path-base 'absolute, absolute search-root, scanned, and a 'denied list of structured records "
     "(symlink targets outside the search root, dangling links, safe-mode-denied paths). Directory symlinks are never recursed into.")
    (hasheq
     'type
     "object"
     'required
     '("path")
     'properties
     (hasheq
      'path
      (hasheq
       'type
       "string"
       'description
       (string-append
        "Root directory to search (relative paths resolve against the executing process CWD; results are absolute)"))
      'name
      (hasheq 'type "string" 'description "Filename glob pattern")
      'type
      (hasheq 'type "string" 'description "\"file\", \"dir\", or \"any\"")
      'max-depth
      (hasheq 'type "integer" 'description "Max recursion depth")
      'max-results
      (hasheq 'type "integer" 'description "Max results")))
    tool-find
    "Use find for locating files by name/type instead of shell `find`; results are absolute paths directly usable as read/grep/edit paths."
    'read-only)
   ;; ls
   (make-tool-spec*
    "ls"
    (string-append
     "List directory contents — use this instead of shell `ls` (including `ls -a` and `ls -l`). "
     "For recursive trees (`ls -R`, `tree`) use the find tool with a max-depth bound instead. "
     "Supports hidden files (all?), long format with size/type, and sorting by name/size/date.")
    (hasheq 'type
            "object"
            'required
            '("path")
            'properties
            (hasheq 'path
                    (hasheq 'type "string" 'description "Directory to list")
                    'all?
                    (hasheq 'type "boolean" 'description "Show hidden files")
                    'long?
                    (hasheq 'type "boolean" 'description "Long format with size/type")
                    'sort-by
                    (hasheq 'type "string" 'description "\"name\", \"size\", or \"date\"")))
    tool-ls
    "Use ls to inspect directories instead of shell `ls`; for recursive trees use find."
    'read-only)
   ;; date
   (make-tool-spec*
    "date"
    "Returns the current date and time. Use this tool to learn today's date before answering time-dependent questions."
    (hasheq 'type
            "object"
            'required
            '()
            'properties
            (hasheq 'format
                    (hasheq 'type
                            "string"
                            'description
                            "Output format: iso (default), date, time, unix, weekday, iso-full")))
    tool-date
    #f
    'read-only)
   ;; git-inspect — read-only git inspection with a fixed subcommand enum and flag allowlist
   (make-tool-spec*
    "git-inspect"
    (string-append
     "Inspect a git repository read-only — use this instead of shell `git status`/`git log`/`git diff`/`git show`/`git rev-parse`. "
     "Runs one fixed subcommand (status, log, diff, show, rev-parse) with an allowlisted set of read-only flags; "
     "returns a structured result with output, stderr, truncation and exit code. No mutating git operations are available.")
    git-inspect-schema
    tool-git-inspect
    (string-append
     "Use git-inspect for read-only git questions instead of shell `git`; flags are restricted "
     "to a small allowlist and mutating git verbs are rejected.")
    'read-only)))
