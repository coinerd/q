#lang racket

;; browser/service.rkt — SecureBrowserService
;;
;; Security chokepoint composing policy + session + adapter + audit.
;; All browser operations flow through this service.

(require "types.rkt"
         (only-in "adapters/playwright-sidecar.rkt" uuid-string)
         "adapter.rkt"
         "policy.rkt"
         "session.rkt"
         "audit.rkt"
         "settings.rkt"
         racket/contract
         "../util/error/errors.rkt")

(provide secure-browser-service?
         secure-browser-service-settings
         (contract-out
          [make-secure-browser-service
           (->*
            [browser-adapter?]
            [#:settings browser-settings? #:event-bus any/c #:artifact-dir (or/c #f string? path?)]
            secure-browser-service?)]
          [generate-session-id (-> string?)]
          [browser-open!
           (->* [secure-browser-service? string?]
                [#:options any/c]
                any)] ; returns (values string? any) — adapter determines result type
          [browser-observe!
           (->* [secure-browser-service? (or/c #f string?)] [#:selector (or/c #f string?)] any)]
          [browser-act! (-> secure-browser-service? (or/c #f string?) browser-action? any)]
          [browser-close! (-> secure-browser-service? (or/c #f string?) void?)]
          [browser-navigate! (-> secure-browser-service? (or/c #f string?) string? any)]
          [browser-screenshot!
           (->* [secure-browser-service? (or/c #f string?)]
                [#:selector (or/c #f string?) #:format string?]
                any)]
          [enforce-screenshot-max-bytes
           (-> browser-observation? exact-nonnegative-integer? browser-observation?)])
         current-browser-service)

;; ---------------------------------------------------------------------------
;; Service struct
;; ---------------------------------------------------------------------------

(struct secure-browser-service
        (adapter ; browser-adapter?
         session-manager ; browser-session-manager
         policy-settings ; browser-policy-settings
         event-bus ; (or/c #f any)
         artifact-dir ; (or/c string? #f)
         settings) ; browser-settings? — configured owner of cap/vision
  #:transparent)

(define (make-secure-browser-service adapter
                                     #:settings [settings (default-browser-settings)]
                                     #:event-bus [event-bus #f]
                                     #:artifact-dir [artifact-dir #f])
  (define policy (browser-settings->policy-settings settings))
  (define mgr
    (make-browser-session-manager #:max-sessions (browser-settings-max-sessions settings)
                                  #:max-actions (browser-settings-max-actions-per-session settings)))
  (secure-browser-service adapter mgr policy event-bus artifact-dir settings))

;; ---------------------------------------------------------------------------
;; Convert browser-settings → browser-policy-settings
;; ---------------------------------------------------------------------------

(define (browser-settings->policy-settings s)
  (make-browser-policy-settings #:allowed-schemes (browser-settings-allowed-schemes s)
                                #:allowed-domains (browser-settings-allowed-domains s)
                                #:allowed-localhost-ports (browser-settings-allowed-localhost-ports s)
                                #:blocked-private-networks?
                                (browser-settings-blocked-private-networks? s)
                                #:blocked-paths (browser-settings-blocked-paths s)))

;; ---------------------------------------------------------------------------
;; Open session
;; ---------------------------------------------------------------------------

(define (browser-open! svc url #:options [options #f])
  (define adapter (secure-browser-service-adapter svc))
  (define policy (secure-browser-service-policy-settings svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define bus (secure-browser-service-event-bus svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  ;; 1. Policy check
  (define-values (ok? reason) (validate-browser-url url policy))
  (unless ok?
    (raise-browser-error (format "browser policy blocked: ~a" reason)
                         'url-blocked
                         (hash 'url url 'reason reason)))

  ;; 2. Create session
  (define session-id (generate-session-id))
  (define info
    (browser-session-info session-id
                          'active
                          (current-milliseconds)
                          (current-milliseconds)
                          'ephemeral
                          (or artifact-dir "/tmp")))
  (browser-session-manager-create! mgr session-id info #:artifact-dir artifact-dir)

  ;; 3. Adapter open
  (define result (with-browser-error-wrap (browser-adapter-open adapter session-id url)))

  ;; 4. Audit log
  (log-browser-action! session-id 'open result artifact-dir)

  ;; 5. Emit event
  (emit-browser-event! bus 'browser.session-opened session-id (hash 'url url))

  (values session-id result))

;; ---------------------------------------------------------------------------
;; Observe
;; ---------------------------------------------------------------------------

(define (browser-observe! svc session-id #:selector [selector #f])
  (define adapter (secure-browser-service-adapter svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define bus (secure-browser-service-event-bus svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  (check-session! mgr session-id)
  (browser-session-manager-record-action! mgr session-id)

  (define result
    (with-browser-error-wrap (browser-adapter-observe adapter session-id #:selector selector)))

  (log-browser-action! session-id 'observe result artifact-dir)
  (emit-browser-event! bus 'browser.action-completed session-id (hash 'action "observe"))
  result)

;; ---------------------------------------------------------------------------
;; Act
;; ---------------------------------------------------------------------------

(define (browser-act! svc session-id action)
  (define adapter (secure-browser-service-adapter svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define bus (secure-browser-service-event-bus svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  (check-session! mgr session-id)
  (browser-session-manager-record-action! mgr session-id)

  (define result (with-browser-error-wrap (browser-adapter-act adapter session-id action)))

  (log-browser-action! session-id 'act result artifact-dir)
  (emit-browser-event! bus 'browser.action-completed session-id (hash 'action "act"))
  result)

;; ---------------------------------------------------------------------------
;; Navigate
;; ---------------------------------------------------------------------------

(define (browser-navigate! svc session-id url)
  (define adapter (secure-browser-service-adapter svc))
  (define policy (secure-browser-service-policy-settings svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define bus (secure-browser-service-event-bus svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  ;; Policy check for new URL
  (define-values (ok? reason) (validate-browser-url url policy))
  (unless ok?
    (raise-browser-error (format "browser policy blocked: ~a" reason)
                         'url-blocked
                         (hash 'url url 'reason reason)))

  (check-session! mgr session-id)
  (browser-session-manager-record-action! mgr session-id)

  (define result (with-browser-error-wrap (browser-adapter-navigate adapter session-id url)))

  (log-browser-action! session-id 'navigate result artifact-dir)
  (emit-browser-event! bus 'browser.action-completed session-id (hash 'action "navigate" 'url url))
  result)

;; ---------------------------------------------------------------------------
;; Screenshot
;; ---------------------------------------------------------------------------

(define (browser-screenshot! svc session-id #:selector [selector #f] #:format [fmt "png"])
  (define adapter (secure-browser-service-adapter svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  (check-session! mgr session-id)
  (browser-session-manager-record-action! mgr session-id)

  (define result
    (with-browser-error-wrap
     (browser-adapter-screenshot adapter session-id #:selector selector #:full-page? #f)))

  ;; Enforce screenshot-max-bytes from the settings owned by this service.
  (define max-bytes
    (browser-settings-screenshot-max-bytes (secure-browser-service-settings svc)))
  (define enforced-result (enforce-screenshot-max-bytes result max-bytes))

  (log-browser-action! session-id 'screenshot enforced-result artifact-dir)
  ;; M2: Emit screenshot-captured event
  (define bus (secure-browser-service-event-bus svc))
  (emit-browser-event! bus
                       'browser.screenshot-captured
                       session-id
                       (hash 'size
                             (if (browser-observation-screenshot-bytes enforced-result)
                                 (bytes-length (browser-observation-screenshot-bytes enforced-result))
                                 0)
                             'mime
                             (or (browser-observation-screenshot-mime enforced-result) "unknown")))
  enforced-result)

;; ---------------------------------------------------------------------------
;; Close session
;; ---------------------------------------------------------------------------

(define (browser-close! svc session-id)
  (define adapter (secure-browser-service-adapter svc))
  (define mgr (secure-browser-service-session-manager svc))
  (define bus (secure-browser-service-event-bus svc))
  (define artifact-dir (secure-browser-service-artifact-dir svc))

  (with-browser-error-wrap (browser-adapter-close adapter session-id))

  (browser-session-manager-destroy! mgr session-id)
  (log-browser-action! session-id 'close 'ok artifact-dir)
  (emit-browser-event! bus 'browser.session-closed session-id (hash))
  (void))

;; ---------------------------------------------------------------------------
;; Screenshot size enforcement (W1: settings enforcement)
;; ---------------------------------------------------------------------------

(define (enforce-screenshot-max-bytes obs max-bytes)
  (define raw (browser-observation-screenshot-bytes obs))
  (cond
    [(not raw) obs] ; no screenshot bytes
    [(<= (bytes-length raw) max-bytes) obs] ; within limit
    ;; H4: Return #f (no screenshot) instead of corrupt truncated bytes
    [else (struct-copy browser-observation obs [screenshot-bytes #f] [screenshot-mime #f])]))

;; ---------------------------------------------------------------------------
;; Session ID generation (W2: crypto-quality entropy)
;; ---------------------------------------------------------------------------

(define (generate-session-id)
  ;; L1: Use uuid-string from playwright-sidecar.rkt (DRY)
  ;; Crypto-quality UUID prefixed with "bs-" for browser session
  (string-append "bs-" (uuid-string)))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(define (check-session! mgr session-id)
  (unless (browser-session-manager-get mgr session-id)
    (raise-browser-error (format "session ~a not found" session-id)
                         'session-expired
                         (hash 'session-id session-id))))

(define-syntax-rule (with-browser-error-wrap expr)
  (with-handlers ([exn:fail? (lambda (e)
                               (if (q-browser-error? e)
                                   (raise e)
                                   (raise-browser-error (format "adapter error: ~a" (exn-message e))
                                                        'adapter-error
                                                        (hash 'original-message (exn-message e)))))])
    expr))

(define current-browser-service (make-parameter #f))
