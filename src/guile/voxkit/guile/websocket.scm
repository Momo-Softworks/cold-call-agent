;;; (voxkit guile websocket) — wss client with custom handshake headers.
;;;
;;; guile-websocket's `open-websocket-for-uri` hardcodes the handshake headers,
;;; but Deepgram and Fish authenticate via an `Authorization` header on the
;;; upgrade request. So we reimplement just the handshake (adding caller
;;; headers) and reuse the library's frame send/receive/close on the returned
;;; port. TLS comes from Guile's stock `open-socket-for-uri` (blocking is fine
;;; for the v1 synchronous session; the fibers rework will revisit nonblocking).
;;;
;;; As with the Cerebras HTTP client, Guile's typed `authorization` header can't
;;; emit a token scheme, so we re-declare it opaque.

(define-module (voxkit guile websocket)
  #:use-module ((gnutls) #:select (base64-encode))
  #:use-module (web socket utils)                    ; make-accept-key
  #:use-module (web socket client)                   ; send/receive/close + entropy
  #:use-module (web client)                          ; open-socket-for-uri (stock)
  #:use-module (web uri)
  #:use-module (web request)
  #:use-module (web response)
  #:use-module (web http)                            ; declare-opaque-header!
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-13)
  #:re-export (websocket-send websocket-receive close-websocket)
  #:export (ws-open))

(declare-opaque-header! "Authorization")

(define (ws->http uri)
  (build-uri (case (uri-scheme uri) ((wss) 'https) ((ws) 'http) (else 'https))
             #:userinfo (uri-userinfo uri)
             #:host (uri-host uri)
             #:port (uri-port uri)
             #:path (uri-path uri)
             #:query (uri-query uri)
             #:validate? #t))

;; Open a WebSocket to `uri`, sending `headers` (alist of (symbol . value)) on
;; the handshake — e.g. `((authorization . "Token abc"))`. Returns the port,
;; usable with the re-exported websocket-send/receive/close-websocket.
(define* (ws-open uri-or-string #:key (headers '()) (verify-certificate? #t))
  (let* ((uri (if (string? uri-or-string) (string->uri uri-or-string) uri-or-string))
         (sock (open-socket-for-uri (ws->http uri)
                                    #:verify-certificate? verify-certificate?)))
    (handshake uri sock headers)
    sock))

(define (handshake uri sock extra-headers)
  (let ((key (base64-encode (get-bytevector-n (default-entropy-port) 16))))
    (let* ((base `((host . (,(uri-host uri) . #f))
                   (upgrade . ("WebSocket"))
                   (connection . (upgrade))
                   (sec-websocket-key . ,key)
                   (sec-websocket-version . "13")))
           (request (build-request uri #:method 'GET
                                   #:headers (append base extra-headers))))
      (write-request request sock)
      (force-output sock))
    (let* ((response (read-response sock))
           (headers (response-headers response))
           (upgrade (assoc-ref headers 'upgrade))
           (accept (assoc-ref headers 'sec-websocket-accept)))
      (unless (and (= (response-code response) 101)
                   upgrade (string-ci=? (car upgrade) "websocket")
                   accept (string=? (string-trim-both accept) (make-accept-key key)))
        (close-port sock)
        (error "WebSocket handshake failed"
               (uri->string uri) (response-code response))))))
