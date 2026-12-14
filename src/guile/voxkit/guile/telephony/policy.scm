;;; (voxkit guile telephony policy) — fail-closed outbound call preflight.

(define-module (voxkit guile telephony policy)
  #:use-module (voxkit telephony lead)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 time)
  #:use-module (srfi srfi-9)
  #:export (make-call-policy call-policy?
            call-window-open?
            call-preflight-reason
            call-allowed?))

(define timezone-mutex (make-mutex))

(define-record-type <call-policy>
  (%make-call-policy start-minute end-minute weekdays suppressed?
                     zoneinfo-directory)
  call-policy?
  (start-minute policy-start-minute)
  (end-minute policy-end-minute)
  (weekdays policy-weekdays)
  (suppressed? policy-suppressed?)
  (zoneinfo-directory policy-zoneinfo-directory))

(define (valid-minute? value)
  (and (integer? value) (exact? value) (<= 0 value 1440)))

(define (valid-weekdays? weekdays)
  (and (list? weekdays)
       (pair? weekdays)
       (let loop ((rest weekdays) (seen '()))
         (or (null? rest)
             (and (integer? (car rest))
                  (exact? (car rest))
                  (<= 0 (car rest) 6)
                  (not (memv (car rest) seen))
                  (loop (cdr rest) (cons (car rest) seen)))))))

(define (default-zoneinfo-directory)
  (or (getenv "TZDIR")
      (let loop ((candidates '("/usr/share/zoneinfo"
                               "/run/current-system/profile/share/zoneinfo"
                               "/etc/zoneinfo")))
        (cond
         ((null? candidates) #f)
         ((file-exists? (car candidates)) (car candidates))
         (else (loop (cdr candidates)))))))

(define* (make-call-policy #:key
                           (start-minute (* 9 60))
                           (end-minute (* 17 60))
                           (weekdays '(1 2 3 4 5))
                           (suppressed? (lambda (number) #f))
                           (zoneinfo-directory
                            (default-zoneinfo-directory)))
  (unless (and (valid-minute? start-minute)
               (valid-minute? end-minute)
               (< start-minute end-minute))
    (error "calling window must be a nonempty same-day minute range"
           start-minute end-minute))
  (unless (valid-weekdays? weekdays)
    (error "calling weekdays must be unique integers from zero through six"
           weekdays))
  (unless (procedure? suppressed?)
    (error "suppression check must be a procedure" suppressed?))
  (unless (and (string? zoneinfo-directory)
               (file-exists? zoneinfo-directory))
    (error "an existing zoneinfo directory is required"
           zoneinfo-directory))
  (%make-call-policy start-minute end-minute weekdays suppressed?
                     zoneinfo-directory))

(define (timezone-file policy timezone)
  (string-append (policy-zoneinfo-directory policy) "/" timezone))

(define (ensure-known-timezone! policy timezone)
  (let ((path (timezone-file policy timezone)))
    (unless (and (file-exists? path)
                 (eq? 'regular (stat:type (stat path))))
      (error "unknown IANA timezone" timezone))))

(define (call-with-timezone timezone procedure)
  ;; libc timezone conversion is process-global.  Serialize it and restore TZ
  ;; even when conversion or user code raises.
  (lock-mutex timezone-mutex)
  (let ((old-timezone (getenv "TZ")))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (setenv "TZ" timezone)
        (tzset)
        (procedure))
      (lambda ()
        (if old-timezone
            (setenv "TZ" old-timezone)
            (unsetenv "TZ"))
        (tzset)
        (unlock-mutex timezone-mutex)))))

(define (local-calendar-time policy lead epoch-seconds)
  (unless (lead? lead) (error "call policy requires a validated lead"))
  (unless (and (integer? epoch-seconds)
               (exact? epoch-seconds)
               (>= epoch-seconds 0))
    (error "call policy requires a nonnegative epoch timestamp"
           epoch-seconds))
  (let ((timezone (lead-timezone lead)))
    (ensure-known-timezone! policy timezone)
    (call-with-timezone timezone (lambda () (localtime epoch-seconds)))))

(define (call-window-open? policy lead epoch-seconds)
  (unless (call-policy? policy)
    (error "expected call policy" policy))
  (let* ((calendar (local-calendar-time policy lead epoch-seconds))
         (minute (+ (* 60 (tm:hour calendar)) (tm:min calendar))))
    (and (memv (tm:wday calendar) (policy-weekdays policy))
         (<= (policy-start-minute policy) minute)
         (< minute (policy-end-minute policy))
         #t)))

(define* (call-preflight-reason policy lead epoch-seconds confirmation
                                #:key (schedule-override? #f))
  (cond
   ((not (lead-confirmation-matches? lead confirmation))
    'confirmation-mismatch)
   ((and (not schedule-override?)
         (not (call-window-open? policy lead epoch-seconds)))
    'outside-calling-window)
   (((policy-suppressed? policy) (lead-number lead))
    'suppressed)
   (else #f)))

(define* (call-allowed? policy lead epoch-seconds confirmation
                        #:key (schedule-override? #f))
  (not (call-preflight-reason policy lead epoch-seconds confirmation
                              #:schedule-override? schedule-override?)))
