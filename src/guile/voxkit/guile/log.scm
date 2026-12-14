;;; (voxkit guile log) — lightweight timestamped logging + timers.
;;;
;;; For benchmarking the live voice path: every line is stamped with monotonic
;;; milliseconds since process start, so latencies read straight off the log.
;;; `make-timer` gives a turn-relative clock ("+123ms since the caller stopped").
;;; Writes go to stderr behind a mutex so concurrent threads don't interleave.

(define-module (voxkit guile log)
  #:use-module (ice-9 format)
  #:use-module (ice-9 threads)
  #:export (now-ms log! make-timer timer-ms timer-log!))

(define %t0 (get-internal-real-time))
(define %units internal-time-units-per-second)
(define %mutex (make-mutex))

;; Monotonic milliseconds since this module loaded.
(define (now-ms)
  (quotient (* 1000 (- (get-internal-real-time) %t0)) %units))

(define %enabled
  (let ((v (getenv "CCA_LOG")))
    (not (or (not v) (string=? v "") (string=? v "0")))))

;; (log! "tag" "fmt ~a" args...) -> "[   1234ms] tag: message" on stderr.
(define (log! tag fmt . args)
  (when %enabled
    (with-mutex %mutex
      (format (current-error-port) "[~7d ms] ~a: ~a~%"
              (now-ms) tag (apply format #f fmt args))
      (force-output (current-error-port)))))

;; A turn-relative timer: (make-timer) captures a zero point.
(define (make-timer) (now-ms))
(define (timer-ms t) (- (now-ms) t))

;; (timer-log! t "tag" "fmt" args...) -> logs "+<elapsed>ms <message>".
(define (timer-log! t tag fmt . args)
  (log! tag "+~ams ~a" (timer-ms t) (apply format #f fmt args)))
