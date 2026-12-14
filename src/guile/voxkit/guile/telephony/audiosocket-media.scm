;;; (voxkit guile telephony audiosocket-media) — AudioSocket PCM media adapter.
;;;
;;; This module owns one AudioSocket transport.  It authenticates the transport
;;; with the first UUID frame, exposes accepted 16 kHz PCM through the neutral
;;; media interface, and serializes outbound frames through one bounded writer.
;;; PCM exists only in memory while it is being forwarded; it is never logged or
;;; persisted here.

(define-module (voxkit guile telephony audiosocket-media)
  #:use-module (voxkit guile telephony audiosocket)
  #:use-module (voxkit guile media)
  #:use-module (ice-9 threads)
  #:use-module (rnrs bytevectors)
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-9)
  #:export (make-audiosocket-media))

(define telephony-sample-rate 16000)
(define default-max-buffer-bytes 64000)
(define idle-frame-useconds 20000)
(define frame-payload-bytes 640)
(define idle-frame-payload (make-bytevector frame-payload-bytes 0))
(define eof-value
  (let ((port (open-input-string ""))) (read-char port)))

(define-record-type <audiosocket-media-state>
  (%make-state input output expected-uuid max-buffer-bytes on-remote-hangup
               mutex changed queue pending-bytes active-bytes epoch
               authenticated? closed? remote-signaled? writer)
  state?
  (input state-input)
  (output state-output)
  (expected-uuid state-expected-uuid)
  (max-buffer-bytes state-max-buffer-bytes)
  (on-remote-hangup state-on-remote-hangup)
  (mutex state-mutex)
  (changed state-changed)
  (queue state-queue set-state-queue!)
  (pending-bytes state-pending-bytes set-state-pending-bytes!)
  (active-bytes state-active-bytes set-state-active-bytes!)
  (epoch state-epoch set-state-epoch!)
  (authenticated? state-authenticated? set-state-authenticated?!)
  (closed? state-closed? set-state-closed?!)
  (remote-signaled? state-remote-signaled? set-state-remote-signaled?!)
  (writer state-writer set-state-writer!))

(define (with-state-lock state procedure)
  (lock-mutex (state-mutex state))
  (dynamic-wind
    (lambda () #f)
    procedure
    (lambda () (unlock-mutex (state-mutex state)))))

(define (state-is-closed? state)
  (with-state-lock state (lambda () (state-closed? state))))

(define (safe-shutdown-port port)
  ;; Guile does not expose SHUT_RDWR as a Scheme constant; POSIX defines it as
  ;; 2.  Custom/non-socket ports simply raise here and are closed below.
  (catch #t (lambda () (shutdown port 2)) (lambda _ #f)))

(define (safe-close-port port)
  (catch #t (lambda () (close-port port)) (lambda _ #f)))

(define (close-state! state)
  (let ((close-now? #f)
        (writer #f))
    (with-state-lock
     state
     (lambda ()
       (unless (state-closed? state)
         (set-state-closed?! state #t)
         (set-state-epoch! state (+ 1 (state-epoch state)))
         (set-state-queue! state '())
         (set-state-pending-bytes! state 0)
         (set! close-now? #t)
         (set! writer (state-writer state))
         (broadcast-condition-variable (state-changed state)))))
    (when close-now?
      ;; Shutdown releases a socket blocked in kernel I/O before close waits on
      ;; any port-internal lock.  Generic test ports safely ignore shutdown.
      (safe-shutdown-port (state-input state))
      (unless (eq? (state-output state) (state-input state))
        (safe-shutdown-port (state-output state)))
      (safe-close-port (state-input state))
      (unless (eq? (state-output state) (state-input state))
        (safe-close-port (state-output state)))
      (when (and writer (not (eq? writer (current-thread))))
        (catch #t (lambda () (join-thread writer)) (lambda _ #f)))))
  #t)

(define (signal-remote! state reason)
  (let ((notify? #f))
    (with-state-lock
     state
     (lambda ()
       (when (and (not (state-closed? state))
                  (not (state-remote-signaled? state)))
         (set-state-remote-signaled?! state #t)
         (set! notify? #t))))
    (when notify?
      ;; Stop transport activity before user code observes the remote end.  The
      ;; callback may itself close the runner/media and is therefore isolated.
      (close-state! state)
      (catch #t
        (lambda () ((state-on-remote-hangup state) reason))
        (lambda _ #f))))
  eof-value)

(define (authenticate! state frame)
  (cond
   ((not (= (audiosocket-frame-type frame) #x01))
    (signal-remote! state 'uuid-required)
    #f)
   ((not (string=? (audiosocket-frame-uuid frame)
                   (state-expected-uuid state)))
    (signal-remote! state 'uuid-mismatch)
    #f)
   (else
    (with-state-lock
     state
     (lambda ()
       (unless (state-closed? state)
         (set-state-authenticated?! state #t)
         (broadcast-condition-variable (state-changed state)))))
    (not (state-is-closed? state)))))

(define (read-frame state)
  (catch #t
    (lambda () (read-audiosocket-frame (state-input state)))
    (lambda _
      (signal-remote! state 'protocol-error)
      eof-value)))

(define (authenticate-initial-frame! state)
  (let ((frame (read-frame state)))
    (if (eof-object? frame)
        (begin
          (signal-remote! state 'eof)
          #f)
        (authenticate! state frame))))

(define (read-pcm! state count)
  (if (state-is-closed? state)
      eof-value
      (let ((frame (read-frame state)))
        (cond
         ((eof-object? frame)
          (if (state-is-closed? state)
              eof-value
              (signal-remote! state 'eof)))
         ((not (with-state-lock
                state (lambda () (state-authenticated? state))))
          (if (authenticate! state frame)
              (read-pcm! state count)
              eof-value))
         ((= (audiosocket-frame-type frame) #x00)
          (signal-remote! state 'terminate))
         ((= (audiosocket-frame-type frame) #xff)
          (signal-remote! state 'remote-error))
         ((not (= (audiosocket-frame-type frame) #x12))
          (signal-remote! state 'unsupported-media))
         ((odd? (bytevector-length (audiosocket-frame-payload frame)))
          (signal-remote! state 'protocol-error))
         (else (audiosocket-frame-payload frame))))))

(define (split-pcm-frames payload)
  (let ((length (bytevector-length payload)))
    (if (zero? length)
        (list (make-bytevector 0))
        (let loop ((offset 0) (frames '()))
          (if (= offset length)
              (reverse frames)
              (let* ((count (min frame-payload-bytes (- length offset)))
                     (frame (make-bytevector count)))
                (bytevector-copy! payload offset frame 0 count)
                (loop (+ offset count) (cons frame frames))))))))

(define (enqueue-pcm! state payload)
  (unless (bytevector? payload)
    (error "AudioSocket media output must be a bytevector" payload))
  (let ((length (bytevector-length payload)))
    (when (odd? length)
      (error "AudioSocket PCM payload must contain complete s16le samples"
             length))
    (when (> length (state-max-buffer-bytes state))
      (error "AudioSocket PCM frame exceeds bounded output buffer"
             length (state-max-buffer-bytes state)))
    (let ((frames (split-pcm-frames payload)))
      (lock-mutex (state-mutex state))
      (let ((my-epoch (state-epoch state)))
        (let wait ()
          (cond
           ((state-closed? state)
            (unlock-mutex (state-mutex state))
            #f)
           ((not (= my-epoch (state-epoch state)))
            ;; A discard happened while this stale producer was blocked.
            (unlock-mutex (state-mutex state))
            #f)
           ((> (+ (state-active-bytes state)
                   (state-pending-bytes state)
                   length)
                (state-max-buffer-bytes state))
            (wait-condition-variable (state-changed state)
                                     (state-mutex state))
            (wait))
           (else
            (set-state-queue!
             state
             (append (state-queue state)
                     (map (lambda (frame) (cons my-epoch frame)) frames)))
            (set-state-pending-bytes!
             state (+ (state-pending-bytes state) length))
            (broadcast-condition-variable (state-changed state))
            (unlock-mutex (state-mutex state))
            #t)))))))

(define (discard-pcm! state)
  (with-state-lock
   state
   (lambda ()
     (unless (state-closed? state)
       (set-state-epoch! state (+ 1 (state-epoch state)))
       (set-state-queue! state '())
       (set-state-pending-bytes! state 0)
       (broadcast-condition-variable (state-changed state)))))
  #t)

(define (deadline-after-useconds useconds)
  (let* ((now (gettimeofday))
         (microseconds (+ (cdr now) useconds)))
    (cons (+ (car now) (quotient microseconds 1000000))
          (modulo microseconds 1000000))))

(define (next-output! state)
  (lock-mutex (state-mutex state))
  (let ((deadline (deadline-after-useconds idle-frame-useconds)))
    (let wait ()
      (cond
       ((state-closed? state)
        (unlock-mutex (state-mutex state))
        #f)
       ((not (state-authenticated? state))
        (wait-condition-variable (state-changed state) (state-mutex state))
        (wait))
       ((wait-condition-variable
         (state-changed state) (state-mutex state) deadline)
        ;; Queue and discard signals may wake us early, but output remains tied
        ;; to this tick's original deadline.  Only close may end the wait early.
        (wait))
       ((not (null? (state-queue state)))
        (let* ((item (car (state-queue state)))
               (payload (cdr item))
               (length (bytevector-length payload)))
          (set-state-queue! state (cdr (state-queue state)))
          (set-state-pending-bytes!
           state (- (state-pending-bytes state) length))
          (set-state-active-bytes! state length)
          (unlock-mutex (state-mutex state))
          (list (car item) payload)))
       (else
        ;; Asterisk's AudioSocket channel treats an outbound gap as a dead
        ;; transport.  Emit one 20 ms slin16 silence frame on an empty tick.
        (let ((epoch (state-epoch state)))
          (set-state-active-bytes! state 0)
          (unlock-mutex (state-mutex state))
          (list epoch idle-frame-payload)))))))

(define (current-output? state epoch)
  (with-state-lock
   state
   (lambda ()
     (and (not (state-closed? state))
          (= epoch (state-epoch state))))))

(define (finish-output! state)
  (with-state-lock
   state
   (lambda ()
     (set-state-active-bytes! state 0)
     (broadcast-condition-variable (state-changed state)))))

(define (write-pcm-frame! state payload)
  (catch #t
    (lambda ()
      (write-audiosocket-frame
       (state-output state)
       (make-pcm-frame telephony-sample-rate payload))
      (force-output (state-output state))
      #t)
    (lambda _ #f)))

(define (writer-loop! state)
  (let loop ()
    (let ((item (next-output! state)))
      (when item
        (let ((failed? #f)
              (epoch (car item))
              (payload (cadr item)))
          (when (and (current-output? state epoch)
                     (not (write-pcm-frame! state payload)))
            (set! failed? #t))
          (finish-output! state)
          (if failed?
              (signal-remote! state 'write-error)
              (loop)))))))

(define* (make-audiosocket-media input output expected-uuid
                                 #:key
                                 (max-buffer-bytes default-max-buffer-bytes)
                                 (on-remote-hangup (lambda (reason) #f)))
  (unless (input-port? input)
    (error "AudioSocket media requires an input port" input))
  (unless (output-port? output)
    (error "AudioSocket media requires an output port" output))
  ;; Validate and canonicalize through the framing codec.
  (let ((expected-uuid
         (uuid-bytevector->string (uuid-string->bytevector expected-uuid))))
    (unless (and (integer? max-buffer-bytes)
                 (exact? max-buffer-bytes)
                 (> max-buffer-bytes 0))
      (error "AudioSocket output buffer bound must be a positive exact integer"
             max-buffer-bytes))
    (unless (procedure? on-remote-hangup)
      (error "AudioSocket remote-hangup callback must be a procedure"
             on-remote-hangup))
    (let ((state
           (%make-state input output expected-uuid max-buffer-bytes
                        on-remote-hangup
                        (make-mutex) (make-condition-variable)
                        '() 0 0 0 #f #f #f #f)))
      (catch #t
        (lambda ()
          ;; Asterisk sends the UUID frame immediately after connecting.  Read
          ;; and verify it before provider startup.  Commit one complete silence
          ;; frame synchronously before returning so provider connection work
          ;; cannot starve the writer before Asterisk's first read deadline.
          ;; After this startup frame, the background thread is the sole writer.
          (when (authenticate-initial-frame! state)
            (if (write-pcm-frame! state idle-frame-payload)
                (let ((writer
                       (call-with-new-thread (lambda () (writer-loop! state)))))
                  (set-state-writer! state writer))
                (signal-remote! state 'write-error)))
          (make-media telephony-sample-rate
                      (lambda (count) (read-pcm! state count))
                      (lambda (payload) (enqueue-pcm! state payload))
                      (lambda () (discard-pcm! state))
                      (lambda () (close-state! state))))
        (lambda (key . args)
          (close-state! state)
          (apply throw key args))))))
