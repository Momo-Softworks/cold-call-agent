;;; (voxkit protocol) — browser <-> server wire messages.
;;;
;;; The JSON control/transcript channel between the Hoot frontend and the Guile
;;; server. (Raw audio travels as separate BINARY WebSocket frames, not through
;;; here.) Internal messages are tagged lists; `message->wire` renders them as
;;; string-keyed alists ready for JSON, and `wire->message` parses them back.
;;;
;;; This is the ONE core module that must also compile under Hoot (the browser
;;; speaks it too), so it imports only (scheme base) — no SRFI, no Guile-isms.

(define-library (voxkit protocol)
  (export ;; constructors (internal representation)
          client-hello client-start-call client-end-call
          ui-transcript ui-control ui-status
          ;; predicate/accessor
          message? message-type
           ;; codec
          message->wire wire->message)
  (import (scheme base))
  (begin

    (define (message? x) (and (pair? x) (symbol? (car x))))
    (define (message-type m) (car m))
    (define (field m i) (list-ref (cdr m) i))

    ;; --- client -> server ---
    (define (client-hello info) (list 'hello info))
    (define (client-start-call) (list 'start-call))
    (define (client-end-call) (list 'end-call))
    ;; --- server -> client ---
    (define (ui-transcript text speaker) (list 'transcript text speaker))
    (define (ui-control name) (list 'control name))
    (define (ui-status state) (list 'status state))

    ;; internal -> JSON-ready alist
    (define (message->wire m)
      (case (message-type m)
        ((hello) (w "hello" (list (cons "info" (field m 0)))))
        ((start-call) (w "start-call" '()))
        ((end-call) (w "end-call" '()))
        ((transcript)
         (w "transcript" (list (cons "text" (field m 0))
                               (cons "speaker" (symbol->string (field m 1))))))
        ((control) (w "control" (list (cons "name" (symbol->string (field m 0))))))
        ((status) (w "status" (list (cons "state" (symbol->string (field m 0))))))
        (else (error "protocol: unknown message" m))))

    (define (w type fields) (cons (cons "type" type) fields))

    ;; JSON-parsed alist -> internal message
    (define (wire->message a)
      (let ((type (aref a "type")))
        (cond
         ((string=? type "hello") (client-hello (aref a "info")))
         ((string=? type "start-call") (client-start-call))
         ((string=? type "end-call") (client-end-call))
         ((string=? type "transcript")
          (ui-transcript (aref a "text") (string->symbol (aref a "speaker"))))
         ((string=? type "control")
          (ui-control (string->symbol (aref a "name"))))
         ((string=? type "status")
          (ui-status (string->symbol (aref a "state"))))
         (else (error "protocol: unknown wire type" type)))))

    (define (aref a key)
      (let ((p (assoc key a)))
        (if p (cdr p) (error "protocol: missing field" key))))))
