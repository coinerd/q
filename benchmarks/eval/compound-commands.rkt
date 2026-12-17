#lang racket/base

(require json
         racket/file
         racket/hash
         racket/list
         racket/port
         racket/set
         racket/string
         (only-in "../../util/json/jsonl.rkt" jsonl-read-all-valid))

(provide compound-evidence-class
         compound-analyzer-version
         readonly-families
         mutating-families
         execution-families
         ambiguous-families
         navigation-families
         git-readonly-subcommands
         command-unbalanced?
         strip-comments-outside-quotes
         split-top
         split-statements
         first-abstention-trigger
         abstention-triggers
         segment-family
         segment-flags
         classify-segment
         native-coverage-class
         analyze-compound
         profile-key
         aggregate-compounds
         corpus-bash-commands
         analyze-corpus-aggregate)

(define compound-evidence-class 'historical-measured)
(define compound-analyzer-version 1)

(define readonly-families
  (set 'grep
       'ls
       'find
       'head
       'tail
       'wc
       'cat
       'pwd
       'which
       'file
       'stat
       'du
       'df
       'ps
       'date
       'env
       'basename
       'dirname
       'sort
       'uniq
       'diff
       'comm
       'cmp
       'readlink
       'realpath
       'tree
       'whoami
       'id
       'uname
       'hostname
       'free
       'uptime
       'nproc
       'column
       'cut
       'tr
       'tac
       'rev
       'od
       'hexdump
       'md5sum
       'sha1sum
       'sha256sum))

(define mutating-families
  (set 'rm
       'mv
       'cp
       'mkdir
       'rmdir
       'touch
       'chmod
       'chown
       'ln
       'tee
       'truncate
       'shred
       'install
       'strip
       'git-add
       'git-commit
       'git-push
       'git-pull
       'git-checkout
       'git-switch
       'git-restore
       'git-merge
       'git-rebase
       'git-reset
       'git-revert
       'git-clean
       'git-cherry-pick
       'git-stash
       'git-apply
       'git-tag
       'git-rm
       'git-mv
       'git-gc
       'git-prune
       'git-filter-branch
       'raco-make
       'raco-pkg
       'raco-setup
       'raco-fmt
       'raco-link
       'make
       'cmake
       'curl
       'wget
       'apt
       'apt-get
       'pip
       'pip3
       'npm
       'yarn
       'kill
       'pkill
       'killall
       'sync
       'systemctl
       'service))

(define execution-families
  (set 'racket
       'raco
       'python
       'python3
       'perl
       'ruby
       'node
       'nodejs
       'bash
       'sh
       'zsh
       'dash
       'Rscript
       'lua
       'php
       'java
       'javac
       'go
       'gcc
       'g++
       'clang
       'cargo
       'npm-exec
       'raco-test))

;; the bare-dot shell command cannot appear as a symbol literal
(define ambiguous-families
  (set-add (set 'eval
                'exec
                'source
                'sudo
                'su
                'doas
                'xargs
                'parallel
                'expect
                'ssh
                'scp
                'sftp
                'nc
                'ncat
                'telnet
                'awk
                'sed
                'setsid
                'nohup
                'timeout
                'watch
                'find-exec
                'tput
                'clear
                'read
                'pushd
                'popd)
           (string->symbol ".")))

(define navigation-families (set 'cd))

(define git-readonly-subcommands
  (set 'status
       'log
       'diff
       'show
       'branch
       'rev-parse
       'remote
       'describe
       'ls-files
       'blame
       'shortlog
       'cat-file
       'ls-remote
       'config
       '--version
       'symbolic-ref
       'rev-list
       'name-rev
       'verify-commit
       'reflog
       'grep))

;; count raw occurrences of the two quote characters (39 = single, 34 =
;; double) — integer comparison avoids quote-char literals in source
(define (command-unbalanced? line)
  ;; for/fold returns two values - define-values, not define (define +
  ;; a two-valued right-hand side left the oddness check out of scope)
  (define-values (single-count double-count)
    (for/fold ([singles 0]
               [doubles 0])
              ([c (in-string line)])
      (values (+ singles (if (= (char->integer c) 39) 1 0))
              (+ doubles (if (= (char->integer c) 34) 1 0)))))
  (or (odd? single-count) (odd? double-count)))

(define quote-single (integer->char 39))
(define quote-double (integer->char 34))

(define (strip-comments-outside-quotes line)
  (let loop ([i 0]
             [in-s #f]
             [in-d #f]
             [acc '()]
             [prev #\space])
    (if (>= i (string-length line))
        (apply string (reverse acc))
        (let ([c (string-ref line i)])
          (cond
            [(and (char=? c quote-single) (not in-d)) (loop (add1 i) (not in-s) in-d (cons c acc) c)]
            [(and (char=? c quote-double) (not in-s)) (loop (add1 i) in-s (not in-d) (cons c acc) c)]
            [(and (char=? c #\#)
                  (not in-s)
                  (not in-d)
                  (or (= i 0) (member prev (list #\space #\tab))))
             (apply string (reverse acc))]
            [else (loop (add1 i) in-s in-d (cons c acc) c)])))))

(define (split-top line seps)
  (let loop ([i 0]
             [in-s #f]
             [in-d #f]
             [cur '()]
             [sep #f]
             [parts '()])
    (if (>= i (string-length line))
        (reverse (cons (list sep (string-trim (apply string (reverse cur)))) parts))
        (let ([c (string-ref line i)])
          (cond
            [(and (char=? c #\') (not in-d)) (loop (add1 i) (not in-s) in-d (cons c cur) sep parts)]
            [(and (char=? c #\") (not in-s)) (loop (add1 i) in-s (not in-d) (cons c cur) sep parts)]
            [in-d (loop (add1 i) in-s in-d (cons c cur) sep parts)]
            [else
             (if (or in-s in-d)
                 (loop (add1 i) in-s in-d (cons c cur) sep parts)
                 (let ([match (for/first ([s (in-list seps)]
                                          #:when (string-prefix? (substring line i) s))
                                s)])
                   (if match
                       (loop (+ i (string-length match))
                             in-s
                             in-d
                             '()
                             match
                             (cons (list sep (string-trim (apply string (reverse cur)))) parts))
                       (loop (add1 i) in-s in-d (cons c cur) sep parts))))])))))

(define separators-outer '(";" "\n"))
(define separators-inner '("&&" "||" "|"))

(define (split-statements line)
  (cond
    [(command-unbalanced? line) (values #f 'unbalanced-quotes)]
    [else
     (define stripped (strip-comments-outside-quotes line))
     (define raw-statements (split-top stripped separators-outer))
     (define stmts
       (for/list ([pair (in-list raw-statements)])
         (define stmt (cadr pair))
         (for/list ([inner (in-list (split-top stmt separators-inner))]
                    #:unless (equal? "" (cadr inner)))
           (hasheq 'joiner (car inner) 'text (cadr inner)))))
     (values #t (filter pair? stmts))]))

(define (first-abstention-trigger cmd)
  (cond
    [(regexp-match? #px"\\$\\(|`" cmd) 'command-substitution]
    [(regexp-match? #px"<<" cmd) 'heredoc]
    [(and (regexp-match? #px"(^|\\s)(for|while|if|case|until)\\b" cmd)
          (regexp-match? #px"\\b(done|fi|esac)\\b" cmd))
     'control-block]
    [(regexp-match? #px"(^|\\s)(eval|exec|source|sudo|su|doas|xargs)\\b" cmd) 'privileged-or-indirect]
    [(regexp-match? #px"(^|\\s)find\\b.*-exec\\b" cmd) 'find-exec]
    [(regexp-match? #px"&\\s*$" cmd) 'background]
    [(regexp-match? #px"(^|\\s)\\w+\\s*\\(\\)\\s*\\{" cmd) 'function-def]
    [else #f]))

(define (abstention-triggers cmd)
  (define first (first-abstention-trigger cmd))
  (if first
      (list first)
      '()))

(define (env-prefix-token? t)
  (regexp-match? #px"^[A-Za-z_][A-Za-z0-9_]*=" t))

(define (segment-family segment)
  (let loop ([toks (string-split segment)]
             [wrappers '()])
    (cond
      [(null? toks) (values 'empty wrappers)]
      [(env-prefix-token? (car toks)) (loop (cdr toks) wrappers)]
      [(member (car toks) '("timeout" "nohup" "nice" "env"))
       (define t (car toks))
       (define rest (cdr toks))
       (if (and (equal? t "timeout") (pair? rest) (not (string-prefix? (car rest) "-")))
           (loop (cdr rest) (cons t wrappers))
           (loop rest (cons t wrappers)))]
      [else
       (define full (car toks))
       (define cmd (last (string-split full "/")))
       (define args (cdr toks))
       (cond
         [(equal? cmd "git")
          (cond
            [(null? args) (values 'git wrappers)]
            [(string-prefix? (car args) "-") (values 'git wrappers)]
            [else (values (string->symbol (string-append "git-" (car args))) wrappers)])]
         [(equal? cmd "raco")
          (cond
            [(null? args) (values 'raco wrappers)]
            [(member (car args) '("make" "pkg" "setup" "link" "fmt" "test"))
             (values (string->symbol (string-append "raco-" (car args))) wrappers)]
            [else (values 'raco wrappers)])]
         [else (values (string->symbol cmd) wrappers)])])))

(define (segment-flags segment)
  (hasheq 'redirect-out
          (or (regexp-match? #px"(?:^|\\s)(?:>>?|&?>)" segment) (string-contains? segment ">>"))
          'append
          (string-contains? segment ">>")
          'pipe-into-write
          (regexp-match? #px"\\|\\s*(?:sudo\\s+)?tee\\b" segment)
          'cmd-subst
          (regexp-match? #px"\\$\\(|`" segment)
          'heredoc
          (regexp-match? #px"<<" segment)
          'glob
          (regexp-match? #px"(?:^|\\s)\\*|\\?" segment)))

(define (cd-target-class target)
  (cond
    [(equal? target "-") 'previous]
    [(string-prefix? target "/") 'absolute]
    [(string-prefix? target "~") 'home]
    [(string-prefix? target "$") 'env-var]
    [(andmap (lambda (x) (or (equal? x "..") (equal? x "."))) (string-split target "/")) 'upward]
    [(string-prefix? target "./") 'relative-deep]
    [else 'relative]))

(define (classify-segment segment)
  (define-values (fam wrappers) (segment-family segment))
  (cond
    [(equal? fam 'empty) (hasheq 'kind 'empty)]
    [(set-member? navigation-families fam)
     (define toks (string-split segment))
     (define idx
       (for/first ([t (in-list toks)]
                   [i (in-naturals)]
                   #:when (equal? t "cd"))
         i))
     (define target (and idx (< (add1 idx) (length toks)) (list-ref toks (add1 idx))))
     (hasheq 'kind
             'navigation
             'family
             'cd
             'target-class
             (cd-target-class (or target ""))
             'flags
             (segment-flags segment))]
    [else
     (define flags (segment-flags segment))
     (define base
       (hasheq 'kind
               'command
               'family
               fam
               'class
               (cond
                 [(set-member? ambiguous-families fam) 'ambiguous]
                 [(set-member? execution-families fam) 'execution]
                 [(set-member? mutating-families fam) 'mutating]
                 [(set-member? readonly-families fam) 'read-only]
                 [else 'unknown-family])
               'reason
               (cond
                 [(set-member? ambiguous-families fam) 'family]
                 [(set-member? readonly-families fam) 'none]
                 [else 'unmapped-family])))
     (define readonly-with-redir
       (and (equal? (hash-ref base 'class) 'read-only)
            (or (hash-ref flags 'redirect-out) (hash-ref flags 'pipe-into-write))))
     (if readonly-with-redir
         (hash-set base 'class 'read-only-with-redirection)
         base)]))

(define (git-readonly-family? fam)
  (and (symbol? fam)
       (string-prefix? (symbol->string fam) "git-")
       (let ([sub (substring (symbol->string fam) 4)])
         (set-member? git-readonly-subcommands (string->symbol sub)))))

(define (native-coverage-class fam segment)
  (cond
    [(member fam '(grep ls find head tail wc cat pwd)) 'covered]
    [(equal? fam 'sed)
     (if (for/or ([t (in-list (string-split segment))])
           (or (equal? t "-i") (string-prefix? t "-i")))
         'gap-mutating
         'covered)]
    [(member fam '(sort uniq diff comm cmp column cut tr tac)) 'gap]
    [(member fam '(echo printf)) 'covered-stdout-only]
    [(git-readonly-family? fam) 'covered-git-inspect]
    [(and (symbol? fam) (string-prefix? (symbol->string fam) "git-"))
     (if (set-member? mutating-families fam) 'gap-mutating 'gap)]
    [(set-member? execution-families fam) 'by-design-bash]
    [(set-member? mutating-families fam) 'gap-mutating]
    [else 'ambiguous]))

(define (analyze-compound cmd)
  (define trigger (first-abstention-trigger cmd))
  (if trigger
      (hasheq 'abstained trigger)
      (let-values ([(ok stmts) (split-statements cmd)])
        (if (not ok)
            (hasheq 'abstained 'unbalanced-quotes)
            (let ()
              (define segments
                (for*/list ([stmt (in-list stmts)]
                            [stage (in-list stmt)])
                  (hash-union
                   (classify-segment (hash-ref stage 'text))
                   (hasheq 'joiner (hash-ref stage 'joiner) 'text (hash-ref stage 'text)))))
              (define nav (filter (lambda (s) (equal? (hash-ref s 'kind) 'navigation)) segments))
              (define cmds (filter (lambda (s) (equal? (hash-ref s 'kind) 'command)) segments))
              (define dir-state
                (for/list ([s (in-list nav)]
                           #:when (member (hash-ref s 'target-class)
                                          '(relative relative-deep upward absolute home)))
                  (hash-ref s 'target-class)))
              (define class-counts
                (for/fold ([h (hasheq)]) ([s (in-list cmds)])
                  (hash-update h (hash-ref s 'class) add1 0)))
              (define native-coverage
                (for/fold ([h (hasheq)]) ([s (in-list cmds)])
                  (hash-update h
                               (native-coverage-class (hash-ref s 'family) (hash-ref s 'text ""))
                               add1
                               0)))
              (hasheq 'abstained
                      #f
                      'leads-cd
                      (and (pair? segments) (equal? (hash-ref (car segments) 'family) 'cd))
                      'navigation-count
                      (length nav)
                      'cd-target-classes
                      (map (lambda (s) (hash-ref s 'target-class)) nav)
                      'net-directory-change
                      (pair? dir-state)
                      'segment-count
                      (length segments)
                      'command-count
                      (length cmds)
                      'families
                      (map (lambda (s) (hash-ref s 'family)) cmds)
                      'class-counts
                      class-counts
                      'has-mutating
                      (or (hash-has-key? class-counts 'mutating)
                          (hash-has-key? class-counts 'read-only-with-redirection))
                      'has-execution
                      (hash-has-key? class-counts 'execution)
                      'has-ambiguous
                      (or (hash-has-key? class-counts 'ambiguous)
                          (hash-has-key? class-counts 'unknown-family))
                      'native-coverage
                      native-coverage
                      'statement-count
                      (length stmts)))))))

(define (profile-key native-coverage)
  (cond
    ;; the canonical refined profile folds native-coverage `gap`
    ;; (read-only text pipelines) and `gap-mutating` into one `mutating`
    ;; bucket — see research analysis.json cd-leading-coverage-profile.
    [(or (hash-has-key? native-coverage 'gap-mutating) (hash-has-key? native-coverage 'gap))
     'mutating]
    [(hash-has-key? native-coverage 'by-design-bash) 'execution]
    [(hash-has-key? native-coverage 'ambiguous) 'ambiguous]
    [else 'full-native]))

(define (aggregate-compounds records)
  (define abstain-reasons (make-hash))
  (define profile (make-hash))
  (define gap-families (make-hash))
  (define cd-targets (make-hash))
  (define patterns (make-hash))
  (define lens (make-hash))
  (define family-counter (make-hash))
  (define lead-sessions (make-hash))
  (define analyzed (box 0))
  (define abstained (box 0))
  (define cd-leading (box 0))
  (for ([r (in-list records)])
    (cond
      [(hash-ref r 'abstained #f)
       (define a (hash-ref r 'abstained))
       (define reason
         (if (string? a)
             a
             (symbol->string a)))
       (set-box! abstained (add1 (unbox abstained)))
       (hash-update! abstain-reasons reason add1 0)]
      [else
       (set-box! analyzed (add1 (unbox analyzed)))
       (for ([f (in-list (hash-ref r 'families))])
         (hash-update! family-counter f add1 0))
       (when (hash-ref r 'leads-cd #f)
         (set-box! cd-leading (add1 (unbox cd-leading)))
         (hash-set! lead-sessions (hash-ref r 'sid #f) #t)
         (hash-update! lens (hash-ref r 'segment-count) add1 0)
         (for ([t (in-list (hash-ref r 'cd-target-classes))])
           (hash-update! cd-targets t add1 0))
         (define fams (hash-ref r 'families))
         (define pat (string-join (map symbol->string (take fams (min 6 (length fams)))) " -> "))
         (hash-update! patterns (if (equal? pat "") "(nav-only)" pat) add1 0)
         (define key (profile-key (hash-ref r 'native-coverage)))
         (hash-update! profile key add1 0)
         (for ([f (in-list fams)])
           (when (member (native-coverage-class f "") '(gap gap-mutating))
             (hash-update! gap-families f add1 0))))]))
  (hasheq
   'bash-commands
   (length records)
   'abstained
   (unbox abstained)
   'abstain-reasons
   (for/hash ([k (in-hash-keys abstain-reasons)])
     (values k (hash-ref abstain-reasons k)))
   'analyzed
   (unbox analyzed)
   'cd-leading-compounds
   (unbox cd-leading)
   'cd-leading-sessions
   (hash-count lead-sessions)
   'cd-leading-coverage-profile
   (for/hash ([k (in-hash-keys profile)])
     (values k (hash-ref profile k)))
   'cd-leading-gap-families
   (for/hash ([k (in-hash-keys gap-families)])
     (values k (hash-ref gap-families k)))
   'cd-leading-target-classes
   (for/hash ([k (in-hash-keys cd-targets)])
     (values k (hash-ref cd-targets k)))
   'cd-leading-composition-length
   (for/hash ([k (in-hash-keys lens)])
     (values k (hash-ref lens k)))
   'cd-leading-top-patterns
   (for/hash ([k (in-hash-keys patterns)])
     (values k (hash-ref patterns k)))
   'all-families-top
   (for/hash ([k (in-hash-keys family-counter)])
     (values k (hash-ref family-counter k)))
   'note
   "family tokens and shape enums only; no raw command text; recognition only - no permission or equivalence decision"))

(define (session-bash-commands path)
  (define cmds '())
  (for ([e (in-list (jsonl-read-all-valid path))])
    (define k (hash-ref e 'kind #f))
    ;; real session JSONL carries string kinds; normalize to symbols
    (when (equal? k "message")
      (for ([b (in-list (hash-ref e 'content '()))]
            #:when (and (hash? b)
                        (equal? (hash-ref b 'type #f) "tool-call")
                        (equal? (hash-ref b 'name #f) "bash")))
        (define a (hash-ref b 'arguments #f))
        (define c
          (cond
            [(hash? a) (hash-ref a 'command #f)]
            [(string? a)
             (with-handlers ([exn:fail? (lambda (_) #f)])
               (define v (read-json (open-input-string a)))
               (and (hash? v) (hash-ref v 'command #f)))]
            [else #f]))
        (when (string? c)
          (set! cmds (cons c cmds))))))
  (reverse cmds))

(define (corpus-bash-commands corpus-dir)
  (define records '())
  (for ([d (in-list (directory-list corpus-dir #:build? #t))]
        #:when (directory-exists? d))
    (define sp (build-path d "session.jsonl"))
    (when (file-exists? sp)
      (define sid (path->string (last (explode-path d))))
      (for ([c (in-list (session-bash-commands sp))])
        (set! records (cons (hasheq 'sid sid 'command c) records)))))
  (reverse records))

(define (analyze-corpus-aggregate corpus-dir)
  (define records
    (for/list ([r (in-list (corpus-bash-commands corpus-dir))])
      (hash-union r (analyze-compound (hash-ref r 'command)))))
  (aggregate-compounds records))
