#lang racket/base

;; @speed fast
;; @suite default
;; @boundary integration

;; tests/test-browser-configured-settings-seam.rkt — #10106 (ARC-F02-F03-N1)
;;
;; RED fixture: configured screenshot cap and vision must reach the real
;; service/tool consumers, not the browser-settings defaults. The fake adapter
;; returns deterministic bytes; the service, tool handler and settings loader
;; are the production implementations.

(require rackunit
         "../runtime/settings.rkt"
         "../browser/settings.rkt"
         "../browser/service.rkt"
         "../browser/adapter.rkt"
         "../browser/types.rkt"
         "../tools/builtins/browser-tools.rkt"
         "../tools/tool.rkt"
         "../util/content/content-parts.rkt"
         "../util/error/errors.rkt")

;; ---------------------------------------------------------------------------
;; Configured q settings — smaller cap, vision ON, explicit limits
;; ---------------------------------------------------------------------------

(define configured-settings
  (load-browser-settings
   (q-settings-merged (make-minimal-settings #:overrides (hasheq 'browser
                                                                 (hasheq 'enabled?
                                                                         #t
                                                                         'screenshot-max-bytes
                                                                         128
                                                                         'vision-enabled?
                                                                         #t
                                                                         'vision-detail
                                                                         "high"
                                                                         'max-sessions
                                                                         1
                                                                         'max-actions-per-session
                                                                         1
                                                                         'allowed-localhost-ports
                                                                         '(3000)
                                                                         'blocked-paths
                                                                         '("/admin")))))))

(define unconfigured-settings (load-browser-settings (hash)))

;; ---------------------------------------------------------------------------
;; Fake-adapter + real service/tool fixture
;; ---------------------------------------------------------------------------

(define (blank-observation [url "https://example.com"])
  (browser-observation url "Example" "" "" #f #f #f #f '() '() (hasheq) '() #f))

(define (make-fake-adapter bytes)
  (make-browser-adapter
   #:open (lambda (sid target) (blank-observation target))
   #:close (lambda (sid) (void))
   #:navigate (lambda (sid url) (blank-observation url))
   #:observe (lambda (sid selector) (blank-observation))
   #:act (lambda (sid action) (blank-observation))
   #:screenshot (lambda (sid selector full-page?)
                  (browser-observation "" "" "" "" #f #f "image/png" bytes '() '() (hasheq) '() #f))))

(define (make-service settings [bytes (make-bytes 256 65)])
  (make-secure-browser-service (make-fake-adapter bytes) #:settings settings))

;; ---------------------------------------------------------------------------
;; RED: configured values reach the consumers
;; ---------------------------------------------------------------------------

(test-case "configured cap reaches service screenshot enforcement"
  (define svc (make-service configured-settings))
  (define-values (sid _) (browser-open! svc "https://example.com"))
  (define obs (browser-screenshot! svc sid))
  (check-false (browser-observation-screenshot-bytes obs))
  (check-false (browser-observation-screenshot-mime obs)))

(test-case "configured vision reaches browser_screenshot tool"
  (define svc (make-service configured-settings (make-bytes 64 66)))
  ;; The ambient parameter stays at defaults: the tool must read service settings.
  (parameterize ([current-browser-service svc]
                 [current-browser-settings (default-browser-settings)])
    (define-values (sid _) (browser-open! svc "https://example.com"))
    (define content (tool-result-content (handle-browser-screenshot (hasheq 'session-id sid))))
    ;; make-success-result serializes image-part to its jsexpr hash.
    (check-equal? (hash-ref content 'type) "image")
    (check-equal? (hash-ref content 'detail) "high")
    (check-equal? (hash-ref content 'mimeType) "image/png")
    (check-false (string=? (hash-ref content 'data) ""))))

;; ---------------------------------------------------------------------------
;; Controls: unconfigured defaults, URL/session limits unchanged
;; ---------------------------------------------------------------------------

(test-case "unconfigured service keeps default cap and vision off"
  (define svc (make-service unconfigured-settings))
  (parameterize ([current-browser-service svc])
    (define-values (sid _) (browser-open! svc "https://example.com"))
    (define obs (browser-screenshot! svc sid))
    (check-equal? (bytes-length (browser-observation-screenshot-bytes obs)) 256)
    (define content (tool-result-content (handle-browser-screenshot (hasheq 'session-id sid))))
    (check-pred hash? content)
    (check-equal? (hash-ref content 'status) "ok")
    (check-false (image-part? content))))

(test-case "configured cap/vision do not waive URL or session limits"
  (define svc (make-service configured-settings))
  (check-exn q-browser-error? (lambda () (browser-open! svc "file:///etc/passwd")))
  (check-exn q-browser-error? (lambda () (browser-open! svc "http://10.0.0.1/")))
  (check-exn q-browser-error? (lambda () (browser-open! svc "http://localhost:3001/")))
  (check-exn q-browser-error? (lambda () (browser-open! svc "https://example.com/admin")))
  (define-values (sid _) (browser-open! svc "https://example.com"))
  (check-exn q-browser-error? (lambda () (browser-open! svc "https://other.com")))
  (browser-screenshot! svc sid)
  (check-exn q-browser-error? (lambda () (browser-screenshot! svc sid))))
