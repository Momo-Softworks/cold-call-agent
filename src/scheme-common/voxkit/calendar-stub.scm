;;; (voxkit calendar-stub) — an in-memory calendar tool set.
;;;
;;; Two tools, get_availability and book_slot, with canned-but-plausible data so
;;; the whole tool loop is exercisable with no external auth. Pure and
;;; stateless: booking just returns a confirmation. A real backend (Google
;;; Calendar, etc.) drops in later behind the same (voxkit tools)
;;; interface. Arguments/results are string-keyed alists (JSON shape).
;;;
;;; R7RS.

(define-library (voxkit calendar-stub)
  (export calendar-registry get-availability-tool book-slot-tool
          make-scheduling-registry capture-contact-tool end-call-tool
          booking-horizon-days business-slots format-long-date)
  (import (scheme base)
          (voxkit tools))
  (begin

    (define (arg args key default)
      (let ((p (assoc key args))) (if p (cdr p) default)))

    ;; --- get_availability ----------------------------------------------
    (define get-availability-tool
      (make-tool
       "get_availability"
       "Return open meeting time slots for a given day."
       (list (cons "type" "object")
             (cons "properties"
                   (list (cons "day"
                               (list (cons "type" "string")
                                     (cons "description"
                                           "The day, e.g. 'Monday' or '2026-08-03'.")))))
             (cons "required" (list "day")))
       (lambda (args)
         (let ((day (arg args "day" "unspecified")))
           (list (cons "day" day)
                 (cons "slots" (list "09:00" "11:30" "15:00")))))))

    ;; --- book_slot -----------------------------------------------------
    (define book-slot-tool
      (make-tool
       "book_slot"
       "Book a meeting at a specific day and time."
       (list (cons "type" "object")
             (cons "properties"
                   (list (cons "day"
                               (list (cons "type" "string")
                                     (cons "description" "The day to book.")))
                         (cons "time"
                               (list (cons "type" "string")
                                     (cons "description" "The time, e.g. '11:30'.")))
                         (cons "name"
                               (list (cons "type" "string")
                                     (cons "description" "Attendee name (optional).")))))
             (cons "required" (list "day" "time")))
       (lambda (args)
         (list (cons "status" "confirmed")
               (cons "day" (arg args "day" "unspecified"))
               (cons "time" (arg args "time" "unspecified"))
               (cons "name" (arg args "name" ""))))))

    (define calendar-registry
      (make-registry (list get-availability-tool book-slot-tool)))

    ;; --- real scheduling logic (port of python/core.py) ------------------
    ;; `make-scheduling-registry` returns the agent's live tool set with date
    ;; validation relative to TODAY (an ISO "YYYY-MM-DD" string; #f = lenient,
    ;; skipping past/horizon checks for offline/REPL use). Adds capture_contact
    ;; and a terminal end_call, matching the Python agent's tools. The shell
    ;; injects the real `today` per call.

    (define booking-horizon-days 21)
    (define business-slots '("09:00" "11:30" "15:00"))
    (define weekday-names
      #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))
    (define month-names
      #("January" "February" "March" "April" "May" "June" "July" "August"
        "September" "October" "November" "December"))

    (define (aref a k default)
      (let ((p (assoc k a))) (if p (cdr p) default)))

    ;; parse "YYYY-MM-DD" -> (year month day) or #f (trusts the model's ISO).
    (define (parse-iso-date s)
      (and (string? s)
           (= (string-length s) 10)
           (char=? (string-ref s 4) #\-)
           (char=? (string-ref s 7) #\-)
           (let ((y (string->number (substring s 0 4)))
                 (m (string->number (substring s 5 7)))
                 (d (string->number (substring s 8 10))))
             (and (integer? y) (integer? m) (integer? d)
                  (<= 1 m 12) (<= 1 d 31)
                  (list y m d)))))

    ;; Days since 1970-01-01 (Howard Hinnant's civil algorithm), for pure,
    ;; library-free date comparison and weekday.
    (define (days-from-civil y m d)
      (let* ((y2 (if (<= m 2) (- y 1) y))
             (era (quotient (if (>= y2 0) y2 (- y2 399)) 400))
             (yoe (- y2 (* era 400)))
             (mp (if (> m 2) (- m 3) (+ m 9)))
             (doy (+ (quotient (+ (* 153 mp) 2) 5) (- d 1)))
             (doe (+ (* yoe 365) (quotient yoe 4)
                     (- (quotient yoe 100)) doy)))
        (+ (* era 146097) doe -719468)))

    (define (iso->days s)
      (let ((ymd (parse-iso-date s)))
        (and ymd (days-from-civil (car ymd) (cadr ymd) (list-ref ymd 2)))))

    ;; Monday=0 … Sunday=6 (1970-01-01 was a Thursday = 3).
    (define (py-weekday days) (modulo (+ days 3) 7))

    ;; "2026-08-05" -> "Wednesday, August 5, 2026" (falls back to the input if
    ;; unparseable). Used by the operating-logic fragment to state today's date.
    (define (format-long-date iso)
      (let ((ymd (parse-iso-date iso)))
        (if (not ymd)
            iso
            (let* ((y (car ymd)) (m (cadr ymd)) (d (list-ref ymd 2))
                   (days (days-from-civil y m d)))
              (string-append (vector-ref weekday-names (py-weekday days))
                             ", " (vector-ref month-names (- m 1))
                             " " (number->string d)
                             ", " (number->string y))))))

    (define (need-date)
      (list (cons "status" "need_date")
            (cons "reason"
                  "no clear date yet - ask them for a specific weekday or date")))
    (define (unavailable reason)
      (list (cons "status" "unavailable") (cons "reason" reason)))

    (define (availability day-str today-str)
      (let ((dd (iso->days day-str)))
        (if (not dd)
            (need-date)
            (let* ((pyw (py-weekday dd))
                   (today-days (and today-str (iso->days today-str))))
              (cond
               ((and today-days (<= dd today-days))
                (unavailable
                 "same-day and past dates can't be booked; offer an upcoming weekday"))
               ((and today-days (> (- dd today-days) booking-horizon-days))
                (unavailable
                 (string-append
                  "that is further out than we schedule (within about "
                  (number->string booking-horizon-days) " days)")))
               ((>= pyw 5)
                (unavailable "that lands on a weekend; consults are weekdays"))
               (else
                (list (cons "status" "ok")
                      (cons "date" day-str)
                      (cons "weekday" (vector-ref weekday-names pyw))
                      (cons "slots" business-slots))))))))

    (define (pad2 n)
      (if (< n 10) (string-append "0" (number->string n)) (number->string n)))
    (define (normalize-time t)
      (if (not (string? t))
          ""
          (let loop ((i 0))
            (cond
             ((>= i (string-length t)) t)   ; no colon: leave as-is
             ((char=? (string-ref t i) #\:)
              (let ((h (string->number (substring t 0 i)))
                    (m (string->number (substring t (+ i 1) (string-length t)))))
                (if (and (integer? h) (integer? m))
                    (string-append (pad2 h) ":" (pad2 m))
                    t)))
             (else (loop (+ i 1)))))))

    (define (availability-params)
      (list (cons "type" "object")
            (cons "properties"
                  (list (cons "day"
                              (list (cons "type" "string")
                                    (cons "description"
                                          "The requested day as an ISO date (YYYY-MM-DD).")))))
            (cons "required" (list "day"))))

    (define (scheduling-availability-tool today)
      (make-tool
       "get_availability"
       "Check open consult slots for a day (ISO date). Returns the open times, or a status of 'unavailable'/'need_date' with a reason to relay."
       (availability-params)
       (lambda (args) (availability (aref args "day" "") today))))

    (define (scheduling-book-tool today)
      (make-tool
       "book_slot"
       "Book the consult once they've agreed to a specific slot. Returns 'confirmed', or 'rejected' with a reason if the day/time isn't valid."
       (list (cons "type" "object")
             (cons "properties"
                   (list (cons "day"
                               (list (cons "type" "string")
                                     (cons "description" "ISO date (YYYY-MM-DD).")))
                         (cons "time"
                               (list (cons "type" "string")
                                     (cons "description" "24-hour time (HH:MM); one of the offered slots.")))
                         (cons "name"
                               (list (cons "type" "string")
                                     (cons "description" "Attendee name for the invite, if known.")))))
             (cons "required" (list "day" "time")))
       (lambda (args)
         (let* ((day (aref args "day" ""))
                (tm (normalize-time (aref args "time" "")))
                (name (aref args "name" ""))
                (av (availability day today)))
           (cond
            ((not (string=? (aref av "status" "") "ok"))
             (list (cons "status" "rejected")
                   (cons "reason" (aref av "reason" "that day can't be booked"))))
            ((member tm business-slots)
             (list (cons "status" "confirmed")
                   (cons "date" (aref av "date" day))
                   (cons "weekday" (aref av "weekday" ""))
                   (cons "time" tm)
                   (cons "name" name)))
            (else
             (list (cons "status" "rejected")
                   (cons "reason" "that time isn't one of the open slots")
                   (cons "slots" business-slots))))))))

    (define capture-contact-tool
      (make-tool
       "capture_contact"
       "Save the prospect's preferred follow-up when they're interested but can't commit to a time now -- a partial win."
       (list (cons "type" "object")
             (cons "properties"
                   (list (cons "method"
                               (list (cons "type" "string")
                                     (cons "description" "How to follow up, e.g. 'email' or 'phone'.")))
                         (cons "detail"
                               (list (cons "type" "string")
                                     (cons "description" "The address or number they gave.")))))
             (cons "required" (list "method" "detail")))
       (lambda (args)
         (list (cons "status" "captured")
               (cons "method" (aref args "method" ""))
               (cons "detail" (aref args "detail" ""))))))

    ;; Terminal: invoking end_call ends the conversation (the reducer emits
    ;; hang-up instead of prompting the LLM again).
    (define end-call-tool
      (make-tool
       "end_call"
       "Hang up the phone. Call this BY ITSELF with no spoken words in the same turn -- your closing line was already your goodbye. Use it once the caller has said goodbye or clearly finished (consult booked, firm decline, or asked not to be contacted)."
       (list (cons "type" "object") (cons "properties" '()))
       (lambda (args) (list (cons "status" "ending")))
       #t))

    (define (make-scheduling-registry today)
      (make-registry (list (scheduling-availability-tool today)
                           (scheduling-book-tool today)
                           capture-contact-tool
                           end-call-tool)))))
