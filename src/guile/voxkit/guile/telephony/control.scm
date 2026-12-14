;;; (voxkit guile telephony control) — local JSON control socket.
;;;
;;; One newline-delimited JSON request is accepted per connection.  The socket
;;; and its containing directory are private to the service account; malformed
;;; or rejected requests receive fixed error codes rather than exception text.

(define-module (voxkit guile telephony control)
  #:use-module (voxkit telephony lead)
  #:use-module (voxkit guile json)
  #:use-module (voxkit guile telephony telephony-service)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:export (make-control-server
            control-server?
            control-server-start!
            control-server-close!
            control-server-path
            dispatch-control-request
            control-request))

(define default-max-request-bytes 65536)

(define-record-type <control-server>
  (%make-control-server service path max-request-bytes mutex listener thread
                        client closed? socket-device socket-inode)
  control-server?
  (service server-service)
  (path control-server-path)
  (max-request-bytes server-max-request-bytes)
  (mutex server-mutex)
  (listener server-listener set-server-listener!)
  (thread server-thread set-server-thread!)
  (client server-client set-server-client!)
  (closed? server-closed? set-server-closed?!)
  (socket-device server-socket-device set-server-socket-device!)
  (socket-inode server-socket-inode set-server-socket-inode!))

(set-record-type-printer!
 <control-server>
 (lambda (server port)
   (format port "#<control-server state: ~a>"
           (if (server-closed? server) "closed" "open"))))

(define (safe-close! port)
  (when port
    (catch #t (lambda () (shutdown port 2)) (lambda _ #f))
    (catch #t (lambda () (close-port port)) (lambda _ #f))))

(define (path-parent path)
  (let ((index (string-rindex path #\/)))
    (cond
     ((not index) ".")
     ((zero? index) "/")
     (else (substring path 0 index)))))

(define (private-parent? path)
  (and (file-exists? path)
       (let ((info (lstat path)))
         (and (eq? 'directory (stat:type info))
              (= (stat:uid info) (getuid))
              (zero? (logand (stat:perms info) #o077))))))

(define* (make-control-server service path
                              #:key
                              (max-request-bytes default-max-request-bytes))
  (unless (telephony-service? service)
    (error "control server requires a telephony service"))
  (unless (and (string? path) (> (string-length path) 1)
               (char=? (string-ref path 0) #\/))
    (error "control socket path must be absolute"))
  (unless (private-parent? (path-parent path))
    (error "control socket parent must be an owned private directory"))
  (unless (and (integer? max-request-bytes) (exact? max-request-bytes)
               (<= 256 max-request-bytes (* 1024 1024)))
    (error "invalid control request size limit"))
  (%make-control-server service path max-request-bytes (make-mutex)
                        #f #f #f #f #f #f))

(define (stale-owned-socket! path)
  (when (file-exists? path)
    (let ((info (lstat path)))
      (unless (and (eq? 'socket (stat:type info))
                   (= (stat:uid info) (getuid)))
        (error "refusing to replace unsafe control socket path"))
      (delete-file path))))

(define (same-bound-socket? server)
  (let ((path (control-server-path server)))
    (and (file-exists? path)
         (let ((info (lstat path)))
           (and (eq? 'socket (stat:type info))
                (= (stat:dev info) (server-socket-device server))
                (= (stat:ino info) (server-socket-inode server)))))))

(define (read-request-line port maximum)
  (let loop ((characters '()) (length 0))
    (when (> length maximum) (error "control request too large"))
    (let ((character (read-char port)))
      (cond
       ((eof-object? character)
        (if (zero? length) character (list->string (reverse characters))))
       ((char=? character #\newline) (list->string (reverse characters)))
       ((or (char=? character #\return)
            (let ((code (char->integer character)))
              (or (< code 32) (= code 127))))
        (error "control request contains an unsafe control character"))
       (else (loop (cons character characters) (+ length 1)))))))

(define (response-ok value)
  `(("ok" . #t) ("result" . ,value)))

(define (response-error code)
  `(("ok" . #f) ("error" . ,code)))

(define (required-string object key)
  (let ((value (jref object key)))
    (unless (string? value) (error "missing control field"))
    value))

(define (optional-boolean object key)
  (let ((entry (and (pair? object) (assoc key object))))
    (if (not entry)
        #f
        (let ((value (cdr entry)))
          (unless (boolean? value) (error "invalid boolean control field"))
          value))))

(define (request->lead request)
  (let ((data (jref request "lead")))
    (unless (pair? data) (error "call command requires lead object"))
    (make-lead
     (required-string data "number")
     (required-string data "person")
     (required-string data "company")
     (required-string data "outreach_reason")
     (required-string data "meeting_objective")
     (required-string data "timezone"))))

(define (dispatch-control-request service request)
  (catch #t
    (lambda ()
      (unless (pair? request) (error "control request must be an object"))
      (let ((command (required-string request "command")))
        (cond
         ((string=? command "status")
          (response-ok (telephony-service-status service)))
         ((string=? command "cancel")
          (if (telephony-service-cancel! service)
              (response-ok (telephony-service-status service))
              (response-error "no-active-call")))
         ((string=? command "call")
          (response-ok
           (telephony-service-call!
            service (request->lead request)
            (required-string request "confirmation")
            #:manual-test? (optional-boolean request "manual_test"))))
         (else (response-error "unsupported-command")))))
    (lambda _ (response-error "request-rejected"))))

(define (serve-client! server client)
  (dynamic-wind
    (lambda ()
      (with-mutex (server-mutex server) (set-server-client! server client)))
    (lambda ()
      (let ((line (read-request-line client (server-max-request-bytes server))))
        (unless (eof-object? line)
          (let ((response
                 (catch #t
                   (lambda ()
                     (dispatch-control-request
                      (server-service server) (decode-json line)))
                   (lambda _ (response-error "malformed-request")))))
            (display (encode-json response) client)
            (newline client)
            (force-output client)))))
    (lambda ()
      (with-mutex (server-mutex server)
        (when (eq? client (server-client server))
          (set-server-client! server #f)))
      (safe-close! client))))

(define (accept-loop server listener)
  (let loop ()
    (unless (with-mutex (server-mutex server) (server-closed? server))
      (let ((client
             (catch #t
               (lambda () (car (accept listener)))
               (lambda _ #f))))
        (when client (serve-client! server client))
        (unless (with-mutex (server-mutex server) (server-closed? server))
          (unless client (usleep 1000))
          (loop))))))

(define (control-server-start! server)
  (with-mutex (server-mutex server)
    (when (server-closed? server) (error "control server is closed"))
    (when (server-listener server) (error "control server is already started")))
  (stale-owned-socket! (control-server-path server))
  (let ((listener (socket AF_UNIX SOCK_STREAM 0)))
    (catch #t
      (lambda ()
        (bind listener AF_UNIX (control-server-path server))
        (chmod (control-server-path server) #o600)
        (listen listener 8)
        (let ((info (lstat (control-server-path server))))
          (with-mutex (server-mutex server)
            (set-server-listener! server listener)
            (set-server-socket-device! server (stat:dev info))
            (set-server-socket-inode! server (stat:ino info))))
        (let ((thread
               (call-with-new-thread (lambda () (accept-loop server listener)))))
          (set-server-thread! server thread))
        server)
      (lambda arguments
        (safe-close! listener)
        (when (and (file-exists? (control-server-path server))
                   (eq? 'socket (stat:type (lstat (control-server-path server)))))
          (delete-file (control-server-path server)))
        (error "unable to start control server")))))

(define (control-server-close! server)
  (let ((listener #f) (client #f) (thread #f) (already? #f))
    (with-mutex (server-mutex server)
      (set! already? (server-closed? server))
      (unless already?
        (set-server-closed?! server #t)
        (set! listener (server-listener server))
        (set! client (server-client server))
        (set! thread (server-thread server))
        (set-server-listener! server #f)
        (set-server-client! server #f)))
    (unless already?
      (safe-close! client)
      (safe-close! listener)
      (when (and thread (not (eq? thread (current-thread))))
        (catch #t (lambda () (join-thread thread)) (lambda _ #f)))
      (when (same-bound-socket? server)
        (delete-file (control-server-path server))))
    #t))

(define (control-request path request)
  (unless (and (string? path) (> (string-length path) 1)
               (char=? (string-ref path 0) #\/))
    (error "control socket path must be absolute"))
  (let ((client (socket AF_UNIX SOCK_STREAM 0)))
    (dynamic-wind
      (lambda () (connect client AF_UNIX path))
      (lambda ()
        (display (encode-json request) client)
        (newline client)
        (force-output client)
        (let ((line (read-request-line client default-max-request-bytes)))
          (when (eof-object? line) (error "control server closed without response"))
          (decode-json line)))
      (lambda () (safe-close! client)))))
