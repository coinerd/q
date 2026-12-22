#lang racket/base

;; runtime/goal/workspace-revision.rkt — v1.03.11 W1 (issue #10365)
;;
;; Single, shared source of workspace revision identity for verification
;; evidence binding. Replaces the timestamp-dependent `git stash create`
;; hash used previously by goal-runner.rkt: `git stash create` builds a
;; commit object whose id includes a timestamp, so identical content at a
;; different time yields a different "tree hash" (spurious staleness).
;;
;; The revision digest is a git *tree* object id computed with a temporary
;; index: `git add -A` stages tracked, staged and untracked (non-ignored)
;; files into a throwaway index, then `git write-tree` returns a pure
;; content digest. No timestamp, no commit object, no mutation of the real
;; index or worktree. It is fast because hashing is done by git in C.
;;
;; STABILITY: internal; CONSUMERS: goal-runner.rkt, completion-verification.rkt,
;; trusted-evidence.rkt.

(require racket/file
         racket/port
         racket/string
         racket/system)

(provide current-repo-base-sha
         current-working-tree-hash
         workspace-revision-digest
         current-revision-snapshot
         revision-snapshot)

;; Test seam: when set to (cons base-sha tree-hash), the two helpers return
;; those values instead of shelling out to git. Production leaves it #f.
(define current-revision-snapshot (make-parameter #f))

(define (revision-snapshot base tree)
  (cons base tree))

(define git-path (or (find-executable-path "git") "git"))

;; Current base commit SHA (git rev-parse HEAD). #f if not a repo.
(define (compute-base-sha)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define b (with-output-to-string (lambda () (system* git-path "rev-parse" "HEAD"))))
    (define s (string-trim b))
    (and (not (string=? s "")) s)))

;; Content-based revision digest of the worktree. Uses a temporary index so
;; the real index and worktree are never modified. The resulting git tree id
;; is stable for identical content regardless of when it is captured.
(define (compute-tree-digest)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define idx (make-temporary-file "q-rev-idx-~a"))
    (delete-file idx)
    (dynamic-wind void
                  (lambda ()
                    (parameterize ([current-environment-variables
                                    (environment-variables-copy (current-environment-variables))])
                      (putenv "GIT_INDEX_FILE" (path->string idx))
                      (unless (zero? (system*/exit-code git-path "add" "-A"))
                        (raise (exn:fail "git add failed" (current-continuation-marks))))
                      (define out (with-output-to-string (lambda () (system* git-path "write-tree"))))
                      (define tree (string-trim out))
                      (and (not (string=? tree "")) tree)))
                  (lambda ()
                    (when (file-exists? idx)
                      (delete-file idx))))))

(define (current-repo-base-sha)
  (define snap (current-revision-snapshot))
  (if snap
      (car snap)
      (compute-base-sha)))

(define (current-working-tree-hash)
  (define snap (current-revision-snapshot))
  (if snap
      (cdr snap)
      (let ([base (compute-base-sha)]
            [tree (compute-tree-digest)])
        ;; A clean tree (no relevant files, or git unavailable) falls back to
        ;; the base SHA so evidence still binds to a concrete revision.
        (or tree base))))

;; Public alias for the content-based revision digest (tree hash).
(define (workspace-revision-digest)
  (current-working-tree-hash))
