;;; (voxkit guile audio) — local mic/speaker via PipeWire (pulse tools).
;;;
;;; Raw s16le PCM over subprocess pipes: `parec` captures the mic to stdout,
;;; `pacat` plays stdin to the speaker (both are PipeWire's PulseAudio-compat
;;; tools). This is the native/local audio transport for the CLI voice loop; the
;;; browser (Hoot) transport will implement the same read/write shape later.
;;;
;;; The speaker is spawned with a real PID (via `spawn` over a pipe we own) so
;;; barge-in can SIGKILL it for an INSTANT cut. `pacat` greedily slurps all of
;;; stdin into its own memory, so closing the pipe would make it drain seconds of
;;; buffered audio before exiting — measured at ~2.2s. Killing avoids that.

(define-module (voxkit guile audio)
  #:use-module (ice-9 popen)
  #:use-module (srfi srfi-9)
  #:use-module (rnrs bytevectors)
  #:use-module (rnrs io ports)
  #:use-module (ice-9 format)
  #:export (mic-open audio-read audio-close
            speaker-open speaker-write! speaker-kill! speaker-close))

;; Mic: raw s16le PCM at `rate` Hz, mono, on the pipe's stdout. `latency-msec`
;; keeps parec from buffering audio ahead of us (that buffering shows up as lag
;; between the caller speaking and us getting the samples to send to Deepgram).
(define* (mic-open #:key (rate 16000) (latency-msec 50))
  (open-pipe* OPEN_READ "parec"
              (format #f "--rate=~a" rate) "--channels=1" "--format=s16le"
              (format #f "--latency-msec=~a" latency-msec)
              "--stream-name=cold-call-agent-mic"))

;; Read up to `n` bytes of PCM (bytevector), or the EOF object.
(define (audio-read port n) (get-bytevector-n port n))
(define (audio-close port) (close-pipe port))

;; --- Speaker (killable) ---------------------------------------------------
(define-record-type <speaker>
  (make-speaker port pid)
  speaker?
  (port speaker-port)                   ; write-end of the pipe feeding pacat
  (pid  speaker-pid))                   ; pacat's PID, for kill

(define* (speaker-open #:key (rate 44100) (latency-msec 60))
  (let* ((p (pipe))                     ; (input . output)
         (read-end (car p))
         (write-end (cdr p))
         (pid (spawn "pacat"
                     (list "pacat"
                           (format #f "--rate=~a" rate) "--channels=1" "--format=s16le"
                           (format #f "--latency-msec=~a" latency-msec)
                           "--stream-name=cold-call-agent-out")
                     #:input read-end)))
    (close-port read-end)               ; the child holds it now
    (make-speaker write-end pid)))

(define (speaker-write! sp bv)
  (put-bytevector (speaker-port sp) bv)
  (force-output (speaker-port sp)))

;; Instant cut: SIGKILL pacat (drops its buffered audio), reap it, drop the pipe.
(define (speaker-kill! sp)
  (false-if-exception (kill (speaker-pid sp) SIGKILL))
  (false-if-exception (waitpid (speaker-pid sp)))
  (false-if-exception (close-port (speaker-port sp))))

;; Graceful: let pacat drain, then reap. For clean shutdown, not barge-in.
(define (speaker-close sp)
  (false-if-exception (close-port (speaker-port sp)))
  (false-if-exception (waitpid (speaker-pid sp))))
