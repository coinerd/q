#lang racket/base

;; q/ci/prepared-environment/lock-digest.rkt — canonical selected-entry lock digest
;;
;; The prepared-environment identity and the package-lock verifier must bind
;; the SAME reviewed entry for the SAME requested Racket runtime. A whole-file
;; hash would let an edit to an unrelated runtime's entry invalidate or,
;; worse, disguise a cache for a different runtime. This module is therefore
;; the single source for:
;;
;;   1. exact runtime selection from ci/racket-package-lock.rktd, and
;;   2. the pure digest of the selected entry's canonical package table.
;;
;; Failures are raised as user errors with the verifier's established wording
;; so every caller reports the same loud, exact-match-only refusal. No
;; prefix/fallback selection is implemented here.

(require racket/list
         racket/string)

(provide sha256-hex/pure
         lock-entry-digest
         read-selected-lock-entry
         selected-lock-entry-digest)

;; Standard SHA-256, implemented in pure Racket so this module can be loaded
;; by a bare `racket` on a machine (8.10 or 9.3) before any package store has
;; been prepared. This is byte-identical to the former verifier-local backend.
(define (sha256-hex/pure b)
  (define (u32 x)
    (bitwise-and x #xffffffff))
  (define (ror32 x n)
    (bitwise-ior (arithmetic-shift x (- n)) (bitwise-and (arithmetic-shift x (- 32 n)) #xffffffff)))
  (define k
    (list #x428a2f98
          #x71374491
          #xb5c0fbcf
          #xe9b5dba5
          #x3956c25b
          #x59f111f1
          #x923f82a4
          #xab1c5ed5
          #xd807aa98
          #x12835b01
          #x243185be
          #x550c7dc3
          #x72be5d74
          #x80deb1fe
          #x9bdc06a7
          #xc19bf174
          #xe49b69c1
          #xefbe4786
          #x0fc19dc6
          #x240ca1cc
          #x2de92c6f
          #x4a7484aa
          #x5cb0a9dc
          #x76f988da
          #x983e5152
          #xa831c66d
          #xb00327c8
          #xbf597fc7
          #xc6e00bf3
          #xd5a79147
          #x06ca6351
          #x14292967
          #x27b70a85
          #x2e1b2138
          #x4d2c6dfc
          #x53380d13
          #x650a7354
          #x766a0abb
          #x81c2c92e
          #x92722c85
          #xa2bfe8a1
          #xa81a664b
          #xc24b8b70
          #xc76c51a3
          #xd192e819
          #xd6990624
          #xf40e3585
          #x106aa070
          #x19a4c116
          #x1e376c08
          #x2748774c
          #x34b0bcb5
          #x391c0cb3
          #x4ed8aa4a
          #x5b9cca4f
          #x682e6ff3
          #x748f82ee
          #x78a5636f
          #x84c87814
          #x8cc70208
          #x90befffa
          #xa4506ceb
          #xbef9a3f7
          #xc67178f2))
  (define (word-add . xs)
    (u32 (apply + xs)))
  (define (pad! bs)
    ;; Append 0x80, then k zero bytes, then the 64-bit big-endian bit length,
    ;; choosing k in [0,63] so the total is a multiple of 64.
    (define len (bytes-length bs))
    (define pad-n (modulo (- 64 (modulo (+ len 9) 64)) 64))
    (bytes-append bs (bytes 128) (make-bytes pad-n 0) (integer->integer-bytes (* len 8) 8 #f #t)))
  (define (process-block in h0)
    (define (at i)
      (integer-bytes->integer in #f #t (* 4 i) (* 4 (add1 i))))
    (define w (make-vector 64 0))
    (for ([i (in-range 16)])
      (vector-set! w i (at i)))
    (for ([i (in-range 16 64)])
      (define wi-15 (vector-ref w (- i 15)))
      (define wi-2 (vector-ref w (- i 2)))
      (define s0 (bitwise-xor (ror32 wi-15 7) (ror32 wi-15 18) (arithmetic-shift wi-15 -3)))
      (define s1 (bitwise-xor (ror32 wi-2 17) (ror32 wi-2 19) (arithmetic-shift wi-2 -10)))
      (vector-set! w i (word-add (vector-ref w (- i 16)) s0 (vector-ref w (- i 7)) s1)))
    (define a (vector-ref h0 0))
    (define bb (vector-ref h0 1))
    (define c (vector-ref h0 2))
    (define d (vector-ref h0 3))
    (define e (vector-ref h0 4))
    (define f (vector-ref h0 5))
    (define g (vector-ref h0 6))
    (define hh (vector-ref h0 7))
    (for ([i (in-range 64)])
      (define s1 (bitwise-xor (ror32 e 6) (ror32 e 11) (ror32 e 25)))
      (define ch (bitwise-ior (bitwise-and e f) (bitwise-and (bitwise-not e) g)))
      (define temp1 (word-add hh s1 ch (list-ref k i) (vector-ref w i)))
      (define s0 (bitwise-xor (ror32 a 2) (ror32 a 13) (ror32 a 22)))
      (define maj (bitwise-ior (bitwise-and a bb) (bitwise-and a c) (bitwise-and bb c)))
      (define temp2 (word-add s0 maj))
      (set! hh g)
      (set! g f)
      (set! f e)
      (set! e (word-add d temp1))
      (set! d c)
      (set! c bb)
      (set! bb a)
      (set! a (word-add temp1 temp2)))
    (vector (word-add (vector-ref h0 0) a)
            (word-add (vector-ref h0 1) bb)
            (word-add (vector-ref h0 2) c)
            (word-add (vector-ref h0 3) d)
            (word-add (vector-ref h0 4) e)
            (word-add (vector-ref h0 5) f)
            (word-add (vector-ref h0 6) g)
            (word-add (vector-ref h0 7) hh)))
  (define h
    (list->vector
     (list #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19)))
  (define hex-digits "0123456789abcdef")
  (define (word->hex n)
    (define s (make-string 8 #\0))
    (let loop ([i 7]
               [v n])
      (when (>= i 0)
        (string-set! s i (string-ref hex-digits (bitwise-and v 15)))
        (loop (sub1 i) (arithmetic-shift v -4))))
    s)
  (define bytes-in (pad! b))
  (let loop ([off 0]
             [hv h])
    (if (>= off (bytes-length bytes-in))
        (apply string-append
               (for/list ([x (in-vector hv)])
                 (word->hex x)))
        (loop (+ off 64) (process-block (subbytes bytes-in off (+ off 64)) hv)))))

;; Canonical byte encoding of a selected runtime entry. Package names are
;; sorted, so source-format key order and file layout cannot perturb the
;; digest; the runtime version is bound inside the digest as well.
(define (entry-canonical-bytes entry)
  (define version (hash-ref entry 'racket-version #f))
  (define packages (hash-ref entry 'packages #f))
  (unless (and (string? version) (hash? packages))
    (raise-user-error "invalid lock entry: expected racket-version and packages fields"))
  (string->bytes/utf-8
   (format "~s"
           (list 'racket-version version 'packages (sort (hash->list packages) string<? #:key car)))))

(define (lock-entry-digest entry)
  (sha256-hex/pure (entry-canonical-bytes entry)))

;; read-selected-lock-entry : path? string? -> (values exact-positive-integer? hash?)
;; Reads the lock, validates its schema and every entry, and returns the
;; unique entry whose racket-version is EXACTLY `version`.
(define (read-selected-lock-entry lock-path version)
  (define lock
    (with-handlers ([exn:fail? (lambda (e)
                                 (raise-user-error
                                  (format "cannot read ~a: ~a" lock-path (exn-message e))))])
      (call-with-input-file lock-path read)))
  (unless (hash? lock)
    (raise-user-error (format "~a must contain a hash" lock-path)))
  (define schema-revision (hash-ref lock 'schema-revision #f))
  (unless (equal? 2 schema-revision)
    (raise-user-error
     (format (string-append "unsupported lock schema-revision ~s (expected 2); "
                            "the single-runtime schema-revision-1 lock was removed in v1.00.11 W1 — "
                            "migrate to a version-indexed lock")
             schema-revision)))
  (define runtimes (hash-ref lock 'runtimes #f))
  (unless (hash? runtimes)
    (raise-user-error (format "~a must contain a runtimes hash" lock-path)))
  (for ([(runtime entry) (in-hash runtimes)])
    (unless (and (hash? entry)
                 (string? (hash-ref entry 'racket-version #f))
                 (hash? (hash-ref entry 'packages #f))
                 (string=? (hash-ref entry 'racket-version #f) runtime))
      (raise-user-error
       (format
        "runtimes entry ~s is malformed: needs racket-version matching its key and a packages hash"
        runtime))))
  (define entry (hash-ref runtimes version #f))
  (unless entry
    (define available (sort (hash-keys runtimes) string<?))
    (raise-user-error
     (format
      "no lock entry for Racket version ~a; available entries: ~a (exact match required — no cross-runtime fallback)"
      version
      (string-join available ", "))))
  (values schema-revision entry))

(define (selected-lock-entry-digest lock-path version)
  (define-values (_schema entry) (read-selected-lock-entry lock-path version))
  (lock-entry-digest entry))
