;;; (voxkit guile telephony manual-test) — one-shot manual test authorization.
;;;
;;; The token contains one normalized destination and a short expiry.  It is
;;; atomically renamed away before validation, then deleted on every outcome.
;;; This module never logs or returns the destination.

(define-module (voxkit guile telephony manual-test)
  #:use-module (voxkit telephony lead)
  #:use-module (ice-9 rdelim)
  #:export (make-manual-test-authorizer))

(define %maximum-token-bytes 128)
(define %maximum-ttl-seconds 300)

(define (default-timestamp)
  (inexact->exact (floor (current-time))))

(define (private-regular-token? info)
  (and (eq? 'regular (stat:type info))
       (= (stat:uid info) (getuid))
       (= (logand (stat:perms info) #o777) #o600)
       (<= (stat:size info) %maximum-token-bytes)))

(define (valid-consumed-token? path lead timestamp)
  (let ((info (false-if-exception (lstat path))))
    (and info
         (private-regular-token? info)
         (call-with-input-file path
           (lambda (port)
             (let* ((number (read-line port))
                    (expiry-text (read-line port))
                    (extra (read-line port))
                    (expiry (and (string? expiry-text)
                                 (string->number expiry-text))))
               (and (string? number)
                    (eof-object? extra)
                    (integer? expiry)
                    (exact? expiry)
                    (> expiry timestamp)
                    (<= expiry (+ timestamp %maximum-ttl-seconds))
                    (string=? number (lead-number lead)))))))))

(define* (make-manual-test-authorizer path
                                      #:key (timestamp default-timestamp))
  (unless (and (string? path) (> (string-length path) 0))
    (error "manual test token path must be nonempty"))
  (unless (procedure? timestamp)
    (error "manual test timestamp must be a procedure"))
  (lambda (lead)
    (unless (lead? lead)
      (error "manual test authorization requires a validated lead"))
    (let ((consumed
           (string-append path ".consumed."
                          (number->string (getpid)) "."
                          (number->string (get-internal-real-time)))))
      (if (not (catch #t
                 (lambda () (rename-file path consumed) #t)
                 (lambda _ #f)))
          #f
          (dynamic-wind
            (lambda () #t)
            (lambda ()
              (catch #t
                (lambda ()
                  (valid-consumed-token? consumed lead (timestamp)))
                (lambda _ #f)))
            (lambda ()
              (when (false-if-exception (lstat consumed))
                (delete-file consumed))))))))
