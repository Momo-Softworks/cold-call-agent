;;; (voxkit guile telephony call) — operator control CLI.

(define-module (voxkit guile telephony call)
  #:use-module (voxkit telephony lead)
  #:use-module (voxkit guile telephony control)
  #:use-module (voxkit guile json)
  #:use-module (ice-9 rdelim)
  #:export (call-command-request call-main main))

(define default-control-path "/run/cold-call-agent/control.sock")

(define (usage-error)
  (error
   "usage: cold-call-agent-call [--socket PATH] status|cancel|call [options]"))

(define (extract-global-options arguments)
  (let loop ((rest arguments)
             (path (or (getenv "CCA_CONTROL_SOCKET") default-control-path)))
    (cond
     ((null? rest) (usage-error))
     ((string=? (car rest) "--socket")
      (unless (pair? (cdr rest)) (usage-error))
      (loop (cddr rest) (cadr rest)))
     (else (cons path rest)))))

(define call-option-keys
  '(("--number" . "number")
    ("--person" . "person")
    ("--company" . "company")
    ("--reason" . "outreach_reason")
    ("--objective" . "meeting_objective")
    ("--timezone" . "timezone")
    ("--confirmation" . "confirmation")))

(define (parse-call-options arguments)
  (let loop ((rest arguments) (values '()))
    (cond
     ((null? rest) values)
     ((string=? (car rest) "--manual-test")
      (when (assoc "manual_test" values) (usage-error))
      (loop (cdr rest) (cons '("manual_test" . #t) values)))
     ((not (pair? (cdr rest))) (usage-error))
     (else
      (let ((mapping (assoc (car rest) call-option-keys)))
        (unless mapping (usage-error))
        (when (assoc (cdr mapping) values) (usage-error))
        (loop (cddr rest) (cons (cons (cdr mapping) (cadr rest)) values)))))))

(define (required-option options key)
  (let ((entry (assoc key options)))
    (unless (and entry (string? (cdr entry))) (usage-error))
    (cdr entry)))

(define* (call-command-request arguments
                               #:optional
                               (confirmation-reader #f)
                               (manual-confirmation-reader #f))
  (unless (pair? arguments) (usage-error))
  (let ((command (car arguments)) (rest (cdr arguments)))
    (cond
     ((or (string=? command "status") (string=? command "cancel"))
      (unless (null? rest) (usage-error))
      `(("command" . ,command)))
     ((string=? command "call")
      (let* ((options (parse-call-options rest))
             (lead
              (make-lead
               (required-option options "number")
               (required-option options "person")
               (required-option options "company")
               (required-option options "outreach_reason")
               (required-option options "meeting_objective")
               (required-option options "timezone")))
             (manual-test? (and (assoc-ref options "manual_test") #t))
             (provided (assoc "confirmation" options))
             (confirmation
              (cond
               (provided
                (when manual-test?
                  (error "manual test requires interactive confirmation"))
                (cdr provided))
               (manual-test?
                (unless manual-confirmation-reader
                  (error "manual test requires yes/no confirmation"))
                (if (manual-confirmation-reader
                     (string-append (lead-redacted-number lead)
                                    " | " (lead-timezone lead)))
                    (lead-confirmation-code lead)
                    ""))
               (else
                (unless confirmation-reader
                  (error "interactive confirmation is required"))
                (confirmation-reader (lead-confirmation-code lead))))))
        `(("command" . "call")
          ("lead" . (("number" . ,(lead-number lead))
                      ("person" . ,(lead-person lead))
                      ("company" . ,(lead-company lead))
                      ("outreach_reason" . ,(lead-outreach-reason lead))
                      ("meeting_objective" . ,(lead-meeting-objective lead))
                      ("timezone" . ,(lead-timezone lead))))
          ("confirmation" . ,confirmation)
          ("manual_test" . ,manual-test?))))
     (else (usage-error)))))

(define (interactive-confirmation code)
  (format #t "Confirm this outbound call exactly:~%~a~%> " code)
  (force-output)
  (let ((line (read-line)))
    (if (eof-object? line) "" line)))

(define (interactive-manual-confirmation summary)
  (format #t "Call ~a? [y/N] " summary)
  (force-output)
  (let ((line (read-line)))
    (and (not (eof-object? line))
         (or (string-ci=? line "y")
             (string-ci=? line "yes")))))

(define (call-main arguments)
  (catch #t
    (lambda ()
      (let* ((parsed (extract-global-options (cdr arguments)))
             (path (car parsed))
             (request (call-command-request
                       (cdr parsed)
                       interactive-confirmation
                       interactive-manual-confirmation))
             (response (control-request path request)))
        (display (encode-json response))
        (newline)
        (if (assoc-ref response "ok") 0 1)))
    (lambda _
      (display (encode-json '(("ok" . #f) ("error" . "command-failed"))))
      (newline)
      1)))

(define (main arguments)
  (exit (call-main arguments)))
