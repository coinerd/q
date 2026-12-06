#lang racket

;; tests/test-classify-metadata-line-match.rkt — characterization pins for the
;; metadata-line-match matcher in scripts/run-tests/classify.rkt.
;;
;; v1.02 milestone W1 (#10151) hoists the per-line `pregexp` compilation into a
;; module-level table. These tests pin the matcher semantics BEFORE and AFTER
;; that change so the hoist is behavior-preserving:
;; - tag present with a value, value runs to `;` or end of line
;; - tag present with no value -> empty string (trimmed)
;; - tag absent -> #f
;; - every production tag ("speed" "suite" "requires" "covers" "not-test"
;;   "mutates" "boundary" "isolation") resolves
;; - an unknown tag still matches with the same constructed pattern
;;   (fallback semantics preserved)
;; - a tag with a regex-special character is quoted literally (regexp-quote
;;   semantics preserved)

(require rackunit
         (only-in "../scripts/run-tests/classify.rkt" metadata-line-match))

(define (match-value line tag)
  (define m (metadata-line-match line tag))
  (and m (cadr m)))

(test-case "tag with value captures through end of line"
  (check-equal? (match-value ";; @speed fast" "speed") "fast")
  (check-equal? (match-value ";; @suite all" "suite") "all")
  (check-equal? (match-value ";; @boundary unit" "boundary") "unit"))

(test-case "tag value stops at semicolon"
  (check-equal? (match-value ";; @speed fast ; trailing comment" "speed") "fast")
  (check-equal? (match-value ";; @mutates temp; extra" "mutates") "temp"))

(test-case "tag with no value yields empty string"
  (check-equal? (match-value ";; @requires" "requires") "")
  (check-equal? (match-value ";; @not-test" "not-test") ""))

(test-case "tag absent returns #f"
  (check-false (metadata-line-match ";; plain comment line" "speed"))
  (check-false (metadata-line-match "" "suite")))

(test-case "tag must start at @; mid-line occurrences match"
  (check-equal? (match-value "x ;; @isolation process" "isolation") "process")
  (check-false (metadata-line-match ";; speed without at-sign" "speed")))

(test-case "all production tags resolve"
  (for ([tag (in-list
              '("speed" "suite" "requires" "covers" "not-test" "mutates" "boundary" "isolation"))])
    (define line (string-append ";; @" tag " value-" tag))
    (check-equal? (match-value line tag)
                  (string-append "value-" tag)
                  (format "tag ~a should match" tag))))

(test-case "unknown tag falls back to on-demand pattern with same semantics"
  (check-equal? (match-value ";; @future-tag v1" "future-tag") "v1")
  (check-false (metadata-line-match ";; no marker" "future-tag")))

(test-case "regex-special characters in tag are quoted literally"
  ;; "." in a tag must match a literal dot, not any character
  (check-equal? (match-value ";; @a.b cx" "a.b") "cx")
  (check-false (metadata-line-match ";; @axb cx" "a.b")))

(test-case "whitespace between tag and value is skipped"
  (check-equal? (match-value ";; @speed     fast" "speed") "fast")
  (check-equal? (match-value ";; @speed\tfast" "speed") "fast"))

(test-case "surrounding whitespace in value is trimmed"
  (check-equal? (match-value ";; @speed  fast  " "speed") "fast"))
