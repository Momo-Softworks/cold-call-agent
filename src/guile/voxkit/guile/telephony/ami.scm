;;; (voxkit guile telephony ami) — restricted outbound Asterisk AMI client.
;;;
;;; This module deliberately exposes no generic AMI action interface.  Trusted
;;; construction fixes the endpoint and dialplan context; an originate accepts
;;; only an already-normalized NANP destination and a canonical UUID.  It owns
;;; at most one active call and never retries an originate whose delivery is
;;; uncertain.

(define-module (voxkit guile telephony ami)
  #:use-module (voxkit telephony lead)
  #:use-module (voxkit guile telephony audiosocket)
  #:use-module (ice-9 match)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-13)
  #:export (read-ami-message
            ami-message-ref
            ami-message-values
            make-ami-client
            ami-client?
            ami-connect!
            ami-originate!
            ami-hangup!
            ami-close!
            ami-client-active-uuid
            ami-event?
            ami-event-type
            ami-event-uuid
            ami-event-action-id
            ami-event-channel
            ami-event-uniqueid
            ami-event-reason))

(define max-line-bytes 8192)
(define max-message-bytes 65536)

(define (ascii-control? character)
  (let ((code (char->integer character)))
    (or (< code 32) (= code 127))))

(define (safe-header-component? value)
  (and (string? value)
       (> (string-length value) 0)
       (not (any ascii-control? (string->list value)))))

(define (safe-token? value)
  (and (safe-header-component? value)
       (every (lambda (character)
                (or (char-alphabetic? character)
                    (char-numeric? character)
                    (memv character '(#\- #\_ #\.))))
              (string->list value))))

(define (read-crlf-line port)
  (let loop ((characters '()) (length 0))
    (when (> length max-line-bytes)
      (error "AMI line exceeds configured limit"))
    (let ((character (read-char port)))
      (cond
       ((eof-object? character)
        (if (zero? length) character
            (error "truncated AMI line")))
       ((char=? character #\newline)
        (error "AMI line used bare LF"))
       ((char=? character #\return)
        (let ((next (read-char port)))
          (unless (and (char? next) (char=? next #\newline))
            (error "AMI line used malformed CRLF"))
          (list->string (reverse characters))))
       (else
        (when (ascii-control? character)
          (error "AMI line contains a control character"))
        (loop (cons character characters) (+ length 1)))))))

(define (split-header line)
  (let loop ((index 0))
    (cond
     ((= index (string-length line))
      (error "malformed AMI header"))
     ((char=? (string-ref line index) #\:)
      (let* ((name (substring line 0 index))
             (raw (substring line (+ index 1) (string-length line)))
             (value (if (and (> (string-length raw) 0)
                             (char=? (string-ref raw 0) #\space))
                        (substring raw 1 (string-length raw))
                        raw)))
        (unless (and (safe-token? name)
                     (not (any ascii-control? (string->list value))))
          (error "invalid AMI header"))
        (cons (string-downcase name) value)))
     (else (loop (+ index 1))))))

(define (read-ami-message port)
  "Read one CRLF-terminated AMI message, preserving repeated header values."
  (let loop ((headers '()) (bytes 0))
    (let ((line (read-crlf-line port)))
      (cond
       ((eof-object? line)
        (if (null? headers) line (error "truncated AMI message")))
       ((> (+ bytes (string-length line) 2) max-message-bytes)
        (error "AMI message exceeds configured limit"))
       ((zero? (string-length line))
        (reverse headers))
       (else
        (loop (cons (split-header line) headers)
              (+ bytes (string-length line) 2)))))))

(define (ami-message-values message name)
  (let ((wanted (string-downcase name)))
    (let loop ((headers message) (values '()))
      (cond
       ((null? headers) (reverse values))
       ((string=? wanted (caar headers))
        (loop (cdr headers) (cons (cdar headers) values)))
       (else (loop (cdr headers) values))))))

(define (ami-message-ref message name)
  (let ((values (ami-message-values message name)))
    (and (pair? values) (car values))))

(define (write-ami-action port fields)
  (for-each
   (lambda (field)
     (unless (and (safe-token? (car field))
                  (safe-header-component? (cdr field)))
       (error "invalid internally constructed AMI action"))
     (display (car field) port)
     (display ": " port)
     (display (cdr field) port)
     (display "\r\n" port))
   fields)
  (display "\r\n" port)
  (force-output port))

(define-record-type <ami-event>
  (%make-ami-event type uuid action-id channel uniqueid reason)
  ami-event?
  (type ami-event-type)
  (uuid ami-event-uuid)
  (action-id ami-event-action-id)
  (channel ami-event-channel)
  (uniqueid ami-event-uniqueid)
  (reason ami-event-reason))

;; AMI channels contain the full destination.  Never let an event's default
;; representation disclose it through a callback error or backtrace.
(set-record-type-printer!
 <ami-event>
 (lambda (event port)
   (format port "#<ami-event type: ~s uuid: ~s>"
           (ami-event-type event) (ami-event-uuid event))))

(define-record-type <ami-client>
  (%make-ami-client host port username secret endpoint context caller-id connector
                    timeout-ms reconnect-attempts on-event mutex write-mutex
                    socket reader closed? counter pending active-uuid
                    active-action-id active-channel active-uniqueid seen)
  ami-client?
  (host client-host)
  (port client-port)
  (username client-username)
  (secret client-secret)
  (endpoint client-endpoint)
  (context client-context)
  (caller-id client-caller-id)
  (connector client-connector)
  (timeout-ms client-timeout-ms)
  (reconnect-attempts client-reconnect-attempts)
  (on-event client-on-event)
  (mutex client-mutex)
  (write-mutex client-write-mutex)
  (socket client-socket set-client-socket!)
  (reader client-reader set-client-reader!)
  (closed? client-closed? set-client-closed?!)
  (counter client-counter set-client-counter!)
  (pending client-pending set-client-pending!)
  (active-uuid ami-client-active-uuid set-client-active-uuid!)
  (active-action-id client-active-action-id set-client-active-action-id!)
  (active-channel client-active-channel set-client-active-channel!)
  (active-uniqueid client-active-uniqueid set-client-active-uniqueid!)
  (seen client-seen set-client-seen!))

;; The default record printer would expose the login secret and active channel.
(set-record-type-printer!
 <ami-client>
 (lambda (client port)
   (format port "#<ami-client state: ~a>"
           (if (client-closed? client) "closed" "open"))))

(define* (default-connector host port)
  (let ((socket-port (socket AF_INET SOCK_STREAM 0)))
    (catch #t
      (lambda ()
        (connect socket-port AF_INET (inet-pton AF_INET host) port)
        socket-port)
      (lambda arguments
        (catch #t (lambda () (close-port socket-port)) (lambda _ #f))
        (error "unable to connect to AMI")))))

(define* (make-ami-client host port username secret
                          #:key
                          (endpoint "cold-call-trunk")
                          (context "cold-call-outbound")
                          (caller-id #f)
                          (connector default-connector)
                          (timeout-ms 5000)
                          (reconnect-attempts 1)
                          (on-event (lambda (_event) #t)))
  (unless (member host '("127.0.0.1" "localhost"))
    (error "AMI client is restricted to the loopback interface"))
  (unless (and (integer? port) (exact? port) (<= 1 port 65535))
    (error "invalid AMI port"))
  (unless (and (safe-token? username)
               (safe-header-component? secret)
               (safe-token? endpoint)
               (safe-token? context))
    (error "invalid AMI client configuration"))
  (unless (or (not caller-id)
              (let ((normalized (normalize-nanp-number caller-id)))
                (and normalized (string=? normalized caller-id))))
    (error "invalid outbound caller ID"))
  (unless (and (procedure? connector) (procedure? on-event))
    (error "AMI callbacks must be procedures"))
  (unless (and (integer? timeout-ms) (exact? timeout-ms) (> timeout-ms 0)
               (integer? reconnect-attempts) (exact? reconnect-attempts)
               (>= reconnect-attempts 0))
    (error "invalid AMI timeout or reconnect policy"))
  (%make-ami-client host port username secret endpoint context caller-id connector
                    timeout-ms reconnect-attempts on-event
                    (make-mutex) (make-mutex) #f #f #f 0 '()
                    #f #f #f #f '()))

(define (with-client-lock client thunk)
  (with-mutex (client-mutex client) (thunk)))

(define (next-action-id! client prefix)
  (with-client-lock
   client
   (lambda ()
     (let ((next (+ 1 (client-counter client))))
       (set-client-counter! client next)
       (string-append "cca-" prefix "-" (number->string next))))))

(define (close-socket! socket-port)
  (when socket-port
    (catch #t (lambda () (shutdown socket-port 2)) (lambda _ #f))
    (catch #t (lambda () (close-port socket-port)) (lambda _ #f))))

(define (read-banner port)
  (let ((banner (read-crlf-line port)))
    (unless (and (string? banner)
                 (>= (string-length banner) 22)
                 (string=? "Asterisk Call Manager/"
                           (substring banner 0 22)))
      (error "invalid AMI greeting"))))

(define (login-on-port! client port)
  (read-banner port)
  (write-ami-action
   port `(("Action" . "Login")
          ("Username" . ,(client-username client))
          ("Secret" . ,(client-secret client))
          ("Events" . "on")))
  (let ((response (read-ami-message port)))
    (unless (and (list? response)
                 (string-ci=? "Success"
                              (or (ami-message-ref response "Response") "")))
      (error "AMI authentication failed"))))

(define (pending-set! client action-id response)
  (with-client-lock
   client
   (lambda ()
     (let ((entry (assoc action-id (client-pending client))))
       (when entry (set-cdr! entry response))))))

(define (variable-value message name)
  (let loop ((values (ami-message-values message "Variable")))
    (cond
     ((null? values) #f)
     ((and (> (string-length (car values)) (+ (string-length name) 1))
           (string=? (string-append name "=")
                     (substring (car values) 0 (+ (string-length name) 1))))
      (substring (car values) (+ (string-length name) 1)
                 (string-length (car values))))
     (else (loop (cdr values))))))

(define (event-correlated? client message)
  (let ((action-id (ami-message-ref message "ActionID"))
        (uuid (variable-value message "CCA_CALL_UUID"))
        (channel (ami-message-ref message "Channel"))
        (uniqueid (ami-message-ref message "Uniqueid")))
    (and (ami-client-active-uuid client)
         (or (and action-id (client-active-action-id client)
                  (string=? action-id (client-active-action-id client)))
             (and uuid (string=? uuid (ami-client-active-uuid client)))
             (and channel (client-active-channel client)
                  (string=? channel (client-active-channel client)))
             (and uniqueid
                  (or (string=? uniqueid (ami-client-active-uuid client))
                      (and (client-active-uniqueid client)
                           (string=? uniqueid
                                     (client-active-uniqueid client)))))))))

(define (event-signature type message)
  ;; Newstate: Up and OriginateResponse: Success are alternate reports of the
  ;; same answer transition.  Normalize them so callbacks observe it once.
  (if (eq? type 'answered)
      "answered"
      (string-join
       (map (lambda (name) (or (ami-message-ref message name) ""))
            '("Event" "ActionID" "Response" "Reason" "Channel" "Uniqueid"
              "Cause"))
       "\x1f")))

(define (originate-outcome message)
  (if (string-ci=? (or (ami-message-ref message "Response") "") "Success")
      'answered
      (let ((reason (ami-message-ref message "Reason")))
        (cond
         ((and reason (string=? reason "5")) 'busy)
         ((and reason (string=? reason "0")) 'no-answer)
         (else 'failed)))))

(define (emit-event! client type message)
  (let ((event #f))
    (with-client-lock
     client
     (lambda ()
       (when (event-correlated? client message)
         (let ((signature (event-signature type message)))
           (unless (member signature (client-seen client))
             (set-client-seen! client (cons signature (client-seen client)))
             (let ((channel (or (ami-message-ref message "Channel")
                                (client-active-channel client)))
                   (uniqueid (or (ami-message-ref message "Uniqueid")
                                 (client-active-uniqueid client))))
               (when channel (set-client-active-channel! client channel))
               (when uniqueid (set-client-active-uniqueid! client uniqueid))
               (set! event
                     (%make-ami-event
                      type (ami-client-active-uuid client)
                      (client-active-action-id client) channel uniqueid
                      (cond
                       ((eq? type 'hangup)
                        (let ((cause (ami-message-ref message "Cause")))
                          (if (and cause (string->number cause))
                              (string->number cause) 'unknown)))
                       ((memq type '(busy no-answer failed)) type)
                       (else #f))))
               (when (memq type '(busy no-answer failed hangup disconnected))
                 (set-client-active-uuid! client #f)
                 (set-client-active-action-id! client #f)
                 (set-client-active-channel! client #f)
                 (set-client-active-uniqueid! client #f))))))))
    (when event
      (catch #t
        (lambda () ((client-on-event client) event))
        (lambda _ #f)))))

(define (handle-message! client message)
  (let ((response (ami-message-ref message "Response"))
        (action-id (ami-message-ref message "ActionID"))
        (event (ami-message-ref message "Event")))
    ;; Event messages such as OriginateResponse also carry Response and
    ;; ActionID, but must not overwrite the action's immediate response.
    (when (and response action-id (not event))
      (pending-set! client action-id message))
    (cond
     ((and event (string-ci=? event "OriginateResponse"))
      (emit-event! client (originate-outcome message) message))
     ((and event (string-ci=? event "Hangup"))
      (emit-event! client 'hangup message))
     ((and event
           (string-ci=? event "Newstate")
           (or (string-ci=?
                (or (ami-message-ref message "ChannelStateDesc") "") "Up")
               (string=? (or (ami-message-ref message "ChannelState") "")
                         "6")))
      (emit-event! client 'answered message))
     ((and event (or (string-ci=? event "Newchannel")
                     (string-ci=? event "Newstate")))
      ;; Non-Up channel events only enrich exact channel correlation.
      (when (event-correlated? client message)
        (with-client-lock
         client
         (lambda ()
           (let ((channel (ami-message-ref message "Channel"))
                 (uniqueid (ami-message-ref message "Uniqueid")))
             (when channel (set-client-active-channel! client channel))
             (when uniqueid (set-client-active-uniqueid! client uniqueid))))))))))

(define (reader-loop client port)
  (catch #t
    (lambda ()
      (let loop ()
        (let ((message (read-ami-message port)))
          (unless (eof-object? message)
            (handle-message! client message)
            (loop)))))
    (lambda _ #f))
  (let ((notify? #f))
    (with-client-lock
     client
     (lambda ()
       (when (eq? port (client-socket client))
         (set-client-socket! client #f)
         (set! notify? (and (not (client-closed? client))
                            (ami-client-active-uuid client))))))
    (when notify?
      (emit-event! client 'disconnected
                   `(("actionid" . ,(or (client-active-action-id client) "")))))))

(define (ami-connect! client)
  (with-client-lock
   client
   (lambda ()
     (when (client-closed? client)
       (error "AMI client is closed"))))
  (if (with-client-lock client (lambda () (client-socket client)))
      #t
      (let loop ((attempt 0))
        (let ((port #f))
          (catch #t
            (lambda ()
              (set! port ((client-connector client)
                          (client-host client) (client-port client)))
              (unless (port? port) (error "AMI connector returned no port"))
              (login-on-port! client port)
              (with-client-lock
               client
               (lambda ()
                 (when (client-closed? client) (error "AMI client is closed"))
                 (set-client-socket! client port)))
              (let ((reader (call-with-new-thread
                             (lambda () (reader-loop client port)))))
                (set-client-reader! client reader))
              #t)
            (lambda _
              (close-socket! port)
              (if (< attempt (client-reconnect-attempts client))
                  (loop (+ attempt 1))
                  (error "unable to establish authenticated AMI session"))))))))

(define (send-action/wait! client action-id fields)
  (let ((port (with-client-lock
               client
               (lambda ()
                 (let ((port (client-socket client)))
                   (unless port (error "AMI session is unavailable"))
                   (set-client-pending!
                    client (cons (cons action-id #f) (client-pending client)))
                   port)))))
    (catch #t
      (lambda ()
        (with-mutex (client-write-mutex client)
          (write-ami-action port fields)))
      (lambda _ (error "AMI action write failed")))
    (let* ((ticks-per-ms (/ internal-time-units-per-second 1000))
           (deadline (+ (get-internal-real-time)
                        (* (client-timeout-ms client) ticks-per-ms))))
      (let loop ()
        (let ((response
               (with-client-lock
                client
                (lambda ()
                  (let ((entry (assoc action-id (client-pending client))))
                    (and entry (cdr entry)))))))
          (cond
           (response
            (with-client-lock
             client
             (lambda ()
               (set-client-pending!
                client
                (filter (lambda (entry) (not (string=? (car entry) action-id)))
                        (client-pending client)))))
            (unless (string-ci=? (or (ami-message-ref response "Response") "")
                                 "Success")
              (error "AMI action was rejected"))
            response)
           ((>= (get-internal-real-time) deadline)
            (close-socket! port)
            (error "AMI action timed out"))
           (else (usleep 1000) (loop))))))))

(define (valid-canonical-uuid? uuid)
  (and (string? uuid)
       (= (string-length uuid) 36)
       (catch #t
         (lambda () (uuid-string->bytevector uuid) #t)
         (lambda _ #f))))

(define (ami-originate! client number uuid)
  (let ((normalized (normalize-nanp-number number)))
    (unless (and normalized (string=? normalized number))
      (error "originate requires an already-normalized NANP destination")))
  (unless (valid-canonical-uuid? uuid)
    (error "originate requires a canonical UUID"))
  (ami-connect! client)
  (let ((action-id (next-action-id! client "originate")))
    (with-client-lock
     client
     (lambda ()
       (when (ami-client-active-uuid client)
         (error "AMI client already owns an active call"))
       (set-client-active-uuid! client uuid)
       (set-client-active-action-id! client action-id)
       (set-client-active-channel! client #f)
       (set-client-active-uniqueid! client #f)
       (set-client-seen! client '())))
    (catch #t
      (lambda ()
        (send-action/wait!
         client action-id
         (append
          `(("Action" . "Originate")
            ("ActionID" . ,action-id)
            ("Channel" . ,(string-append "PJSIP/" number "@"
                                         (client-endpoint client)))
            ("Context" . ,(client-context client))
            ("Exten" . "s")
            ("Priority" . "1")
            ("Async" . "true")
            ("ChannelId" . ,uuid))
          (if (client-caller-id client)
              `(("CallerID" . ,(client-caller-id client)))
              '())
          `(("Variable" . ,(string-append "CCA_CALL_UUID=" uuid)))))
        action-id)
      (lambda arguments
        (with-client-lock
         client
         (lambda ()
           (set-client-active-uuid! client #f)
           (set-client-active-action-id! client #f)
           (set-client-active-channel! client #f)
           (set-client-active-uniqueid! client #f)))
        (error "AMI originate failed")))))

(define (ami-hangup! client)
  (let ((channel
         (with-client-lock
          client
          (lambda ()
            (or (client-active-channel client)
                (error "active AMI channel is not yet known"))))))
    (let ((action-id (next-action-id! client "hangup")))
      (send-action/wait!
       client action-id
       `(("Action" . "Hangup")
         ("ActionID" . ,action-id)
         ("Channel" . ,channel)))
      #t)))

(define (ami-close! client)
  (let ((port #f) (reader #f) (already? #f))
    (with-client-lock
     client
     (lambda ()
       (set! already? (client-closed? client))
       (unless already?
         (set-client-closed?! client #t)
         (set! port (client-socket client))
         (set! reader (client-reader client))
         (set-client-socket! client #f))))
    (unless already?
      (when port
        (catch #t
          (lambda ()
            (with-mutex (client-write-mutex client)
              (write-ami-action port '(("Action" . "Logoff")))))
          (lambda _ #f))
        (close-socket! port))
      (when (and reader (not (eq? reader (current-thread))))
        (catch #t (lambda () (join-thread reader)) (lambda _ #f))))
    #t))
