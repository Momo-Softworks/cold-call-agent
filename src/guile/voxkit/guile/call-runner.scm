;;; (voxkit guile call-runner) — reusable conversation orchestration.

(define-module (voxkit guile call-runner)
  #:use-module (voxkit guile media)
  #:use-module (voxkit guile session)
  #:use-module (voxkit guile log)
  #:use-module (voxkit guile providers deepgram)
  #:use-module (voxkit guile providers cerebras)
  #:use-module (voxkit guile providers fish)
  #:use-module (voxkit events)
  #:use-module (voxkit context)
  #:use-module (voxkit markers)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 atomic)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:use-module (srfi srfi-13)
  #:use-module (rnrs bytevectors)
  #:export (make-call-providers call-providers?
            make-default-call-providers
            make-call-runner call-runner?
            call-runner-start!
            call-runner-run!
            call-runner-inject!
            call-runner-cancel!
            call-runner-wait!
            call-runner-close!
            call-runner-current-state
            call-runner-generation))

;; Provider operations are explicit so tests and future transports need no live
;; vendor connections.  All callbacks are synchronous except that the runner
;; places receive and response work on its own threads.
(define-record-type <call-providers>
  (make-call-providers stt-open stt-send stt-receive stt-close
                       llm-stream llm-warm
                       tts-open tts-start tts-text tts-flush tts-stop
                       tts-receive tts-close)
  call-providers?
  (stt-open providers-stt-open)
  (stt-send providers-stt-send)
  (stt-receive providers-stt-receive)
  (stt-close providers-stt-close)
  (llm-stream providers-llm-stream)
  (llm-warm providers-llm-warm)
  (tts-open providers-tts-open)
  (tts-start providers-tts-start)
  (tts-text providers-tts-text)
  (tts-flush providers-tts-flush)
  (tts-stop providers-tts-stop)
  (tts-receive providers-tts-receive)
  (tts-close providers-tts-close))

;; reference-id / tts-model let an agent's voice override the deployment default
;; (see (voxkit agent) voice); #f falls back to the configured Fish voice/model.
(define* (make-default-call-providers config
                                      #:key
                                      (tts-latency "balanced")
                                      (tts-chunk #f)
                                      (reference-id #f)
                                      (tts-model #f))
  (make-call-providers
   (lambda (sample-rate)
     (deepgram-open config #:sample-rate sample-rate
                    #:eot-threshold 0.5 #:eot-timeout-ms 2000))
   deepgram-send-audio!
   deepgram-receive
   deepgram-close
   (lambda (messages tools on-delta on-tool-call on-done)
     (cerebras-stream config messages tools
                      #:on-delta on-delta
                      #:on-tool-call on-tool-call
                      #:on-done on-done))
   (lambda ()
     (cerebras-stream config
                      (list (system-message "Reply with 'ok'.")
                            (user-message "ok"))
                      '()
                      #:on-delta (lambda (_) #f)
                      #:on-tool-call (lambda (a b c) #f)
                      #:on-done (lambda (_) #f)))
   (lambda () (if tts-model (fish-open config #:model tts-model) (fish-open config)))
   (lambda (connection sample-rate)
     (fish-start! connection config #:format "pcm" #:sample-rate sample-rate
                  #:latency tts-latency #:chunk-length tts-chunk
                  #:reference-id reference-id))
   fish-text!
   fish-flush!
   fish-stop!
   fish-receive
   fish-close))

(define-record-type <call-runner>
  (%make-call-runner config core-config media providers
                     capture-rate capture-chunk tts-whole?
                     tts-min-flush tts-first-flush show-tags? warm? llm-warm?
                     on-caller on-agent on-interim on-interrupted
                     on-remote-close on-error
                     session-box gen cur-fish cur-gen worker spare-fish
                     turn-timer first-token? first-audio? first-fish-text?
                     first-flush? flush-chars mic-voiced?
                     stt-box mic-thread started? closed? keepalive)
  call-runner?
  (config runner-config)
  (core-config runner-core-config)
  (media runner-media)
  (providers runner-providers)
  (capture-rate runner-capture-rate)
  (capture-chunk runner-capture-chunk)
  (tts-whole? runner-tts-whole?)
  (tts-min-flush runner-tts-min-flush)
  (tts-first-flush runner-tts-first-flush)
  (show-tags? runner-show-tags?)
  (warm? runner-warm?)
  (llm-warm? runner-llm-warm?)
  (on-caller runner-on-caller)
  (on-agent runner-on-agent)
  (on-interim runner-on-interim)
  (on-interrupted runner-on-interrupted)
  (on-remote-close runner-on-remote-close)
  (on-error runner-on-error)
  (session-box runner-session-box)
  (gen runner-gen)
  (cur-fish runner-cur-fish)
  (cur-gen runner-cur-gen)
  (worker runner-worker)
  (spare-fish runner-spare-fish)
  (turn-timer runner-turn-timer)
  (first-token? runner-first-token?)
  (first-audio? runner-first-audio?)
  (first-fish-text? runner-first-fish-text?)
  (first-flush? runner-first-flush?)
  (flush-chars runner-flush-chars)
  (mic-voiced? runner-mic-voiced?)
  (stt-box runner-stt-box)
  (mic-thread runner-mic-thread)
  (started? runner-started?)
  (closed? runner-closed?)
  (keepalive runner-keepalive))

;; Config contains provider credentials, while callbacks/media can contain call
;; state.  Keep thread exceptions and backtraces from printing either.
(set-record-type-printer!
 <call-runner>
 (lambda (runner port)
   (display "#<call-runner>" port)))

(define (default-caller text)
  (format #t "~%you> ~a~%" text)
  (force-output))
(define (default-agent text)
  (format #t "~%agent> ~a~%" text)
  (force-output))
(define (default-interim text)
  (format #t "\r  … ~a\x1b[K" text)
  (force-output))
(define (default-interrupted)
  (format #t "~%[interrupted]~%")
  (force-output))
(define (default-remote-close)
  (format #t "~%[deepgram closed]~%")
  (force-output))
(define (default-error key args)
  (format #t "~%[turn error — ~a]~%" key)
  (force-output))

(define* (make-call-runner #:key config core-config media
                           (providers #f)
                           (capture-rate 16000)
                           (capture-chunk 1600)
                           (tts-whole? #t)
                           (tts-min-flush 200)
                           (tts-first-flush 80)
                                                       (show-tags? #f)
                                                       (warm? #t)
                                                       (llm-warm? #t)
                                                       (on-caller default-caller)
                           (on-agent default-agent)
                           (on-interim default-interim)
                           (on-interrupted default-interrupted)
                           (on-remote-close default-remote-close)
                           (on-error default-error))
  (unless (media? media) (error "call runner requires media" media))
  (unless core-config (error "call runner requires core config"))
  (let* ((providers (or providers (make-default-call-providers config)))
         (runner
          (%make-call-runner
                       config core-config media providers capture-rate capture-chunk
                       tts-whole? tts-min-flush tts-first-flush show-tags? warm? llm-warm?
                       on-caller on-agent on-interim on-interrupted on-remote-close on-error
           (make-atomic-box #f)
           (make-atomic-box 0)
           (make-atomic-box #f)
           (make-atomic-box -1)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box (make-timer))
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box 0)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f)
           (make-atomic-box #f))))       ; keepalive thread
    (atomic-box-set!
     (runner-session-box runner)
     (make-session
      #:config core-config
      #:llm (make-runner-llm runner)
      #:speak (lambda (text) (runner-speak-token! runner text))
      #:transcript (lambda (text who) (runner-transcript! runner text who))
      #:cancel (lambda () (close-current-fish! runner))
      #:stop-playback
      (lambda () ((media-discard-playback (runner-media runner))))
      ;; Session commands run inside the response worker.  Close from a
      ;; separate thread so cleanup can safely join that worker.
      #:hang-up
      (lambda ()
        (call-with-new-thread (lambda () (call-runner-close! runner))))))
    runner))

(define (runner-session runner)
  (atomic-box-ref (runner-session-box runner)))
(define (call-runner-current-state runner)
  (session-current-state (runner-session runner)))
(define (call-runner-generation runner)
  (atomic-box-ref (runner-gen runner)))
(define (now-gen runner) (call-runner-generation runner))
(define (mine? runner)
  (= (atomic-box-ref (runner-cur-gen runner)) (now-gen runner)))
(define (bump-gen! runner)
  (atomic-box-set! (runner-gen runner) (+ 1 (now-gen runner))))
(define (turn-zero runner) (atomic-box-ref (runner-turn-timer runner)))
(define (blank? text) (string=? (string-trim-both text) ""))

;; Barge-in gate: how many recognized words the caller must produce before we
;; cancel the agent mid-response. Cancelling on the raw Deepgram StartOfTurn made
;; the agent cut itself off on phone-line noise/echo; requiring a couple of real
;; words (Python used 2) filters that out. CCA_BARGE_MIN_WORDS overrides; 0
;; restores barge on the first interim transcript.
(define %barge-min-words
  (let ((v (getenv "CCA_BARGE_MIN_WORDS")))
    (or (and v (string->number v)) 2)))

(define (word-count text)
  (let loop ((chars (string->list text)) (in-word? #f) (n 0))
    (cond ((null? chars) n)
          ((char-whitespace? (car chars)) (loop (cdr chars) #f n))
          (in-word? (loop (cdr chars) #t n))
          (else (loop (cdr chars) #t (+ n 1))))))

(define (check-current! runner)
  (unless (mine? runner) (throw 'barged)))

(define (make-runner-llm runner)
  (lambda (messages tools emit)
    ((providers-llm-stream (runner-providers runner))
     messages tools
     (lambda (text)
       (check-current! runner)
       (when (atomic-box-swap! (runner-first-token? runner) #f)
         (timer-log! (turn-zero runner) "llm" "first token"))
       (emit (llm-delta text)))
     (lambda (id name arguments)
       (check-current! runner)
       (timer-log! (turn-zero runner) "llm" "tool-call ~a" name)
       (emit (llm-tool-call id name arguments)))
     (lambda (_)
       (check-current! runner)
       (timer-log! (turn-zero runner) "llm" "generation done")
       (emit (llm-done))))))

(define (sentence-break? text)
  (string-index text (lambda (c) (memv c '(#\. #\? #\! #\newline #\;)))))
(define (split-sentences text)
  (let ((length (string-length text)))
    (let loop ((index 0) (start 0) (parts '()))
      (cond
       ((>= index length)
        (reverse (if (> length start)
                     (cons (substring text start length) parts)
                     parts)))
       ((and (memv (string-ref text index) '(#\. #\! #\?))
             (or (= (+ index 1) length)
                 (char-whitespace? (string-ref text (+ index 1)))))
        (let scan ((end (+ index 1)))
          (if (and (< end length) (char-whitespace? (string-ref text end)))
              (scan (+ end 1))
              (loop end end (cons (substring text start end) parts)))))
       (else (loop (+ index 1) start parts))))))
(define (question-sentence? text)
  (let ((trimmed (string-trim-right text)))
    (and (> (string-length trimmed) 0)
         (char=? (string-ref trimmed (- (string-length trimmed) 1)) #\?))))

(define (provider-tts-text! runner fish text)
  ((providers-tts-text (runner-providers runner)) fish text))
(define (provider-tts-flush! runner fish)
  ((providers-tts-flush (runner-providers runner)) fish))

(define (whole-send! runner fish text)
  (let loop ((sentences (split-sentences text)) (buffer ""))
    (cond
     ((null? sentences)
      (unless (string=? buffer "")
        (provider-tts-text! runner fish buffer)
        (provider-tts-flush! runner fish)))
     ((question-sentence? (car sentences))
      (unless (string=? buffer "")
        (provider-tts-text! runner fish buffer)
        (provider-tts-flush! runner fish))
      (provider-tts-text! runner fish (car sentences))
      (provider-tts-flush! runner fish)
      (loop (cdr sentences) ""))
     (else
      (loop (cdr sentences) (string-append buffer (car sentences)))))))

(define (runner-speak-token! runner text)
  (when (and (not (runner-tts-whole? runner)) (mine? runner))
    (let ((fish (atomic-box-ref (runner-cur-fish runner))))
      (when fish
        (when (atomic-box-swap! (runner-first-fish-text? runner) #f)
          (timer-log! (turn-zero runner) "tts" "first text -> fish"))
        (provider-tts-text! runner fish text)
        (atomic-box-set! (runner-flush-chars runner)
                         (+ (atomic-box-ref (runner-flush-chars runner))
                            (string-length text)))
        (when (and (sentence-break? text)
                   (>= (atomic-box-ref (runner-flush-chars runner))
                       (if (atomic-box-ref (runner-first-flush? runner))
                           (runner-tts-first-flush runner)
                           (runner-tts-min-flush runner))))
          (when (atomic-box-swap! (runner-first-flush? runner) #f)
            (timer-log! (turn-zero runner) "tts" "first flush"))
          (provider-tts-flush! runner fish)
          (atomic-box-set! (runner-flush-chars runner) 0))))))

(define (runner-transcript! runner text who)
  (cond
   ((eq? who 'caller) ((runner-on-caller runner) text))
   ((eq? who 'agent)
    ((runner-on-agent runner)
     (if (runner-show-tags? runner) text (strip-markers text)))
    (when (and (runner-tts-whole? runner) (mine? runner))
      (let ((fish (atomic-box-ref (runner-cur-fish runner))))
        (when fish
          (timer-log! (turn-zero runner) "tts" "whole text -> fish (~a chars)"
                      (string-length text))
          (whole-send! runner fish text)))))))

(define (close-fish! runner fish)
  (when fish
    (catch #t
      (lambda () ((providers-tts-close (runner-providers runner)) fish))
      (lambda _ #f))))

(define (warm-fish! runner)
  (when (and (runner-warm? runner)
             (not (atomic-box-ref (runner-closed? runner))))
    (catch #t
      (lambda ()
        (let ((fish ((providers-tts-open (runner-providers runner)))))
          (if (atomic-box-ref (runner-closed? runner))
              (close-fish! runner fish)
              (let ((old (atomic-box-swap! (runner-spare-fish runner) fish)))
                (close-fish! runner old)
                ;; Close may have swapped the spare before this warmup
                ;; installed it.  Remove it ourselves if shutdown won.
                (when (atomic-box-ref (runner-closed? runner))
                  (when (eq? (atomic-box-compare-and-swap!
                              (runner-spare-fish runner) fish #f)
                             fish)
                    (close-fish! runner fish)))))))
      (lambda _ #f))))

;; Keep the warm Fish spare FRESH. A Fish socket that sits idle through a long
;; caller turn gets dropped server-side, and the next turn then pays a cold
;; reconnect — the biggest time-to-first-audio spikes the Python spike hit. While
;; idle (no active response worker), refresh the spare every few seconds. 1 s
;; granularity keeps shutdown prompt (close joins this thread).
(define keepalive-interval-seconds 8)
(define (keepalive-loop! runner)
  (let loop ((ticks 0))
    (unless (atomic-box-ref (runner-closed? runner))
      (sleep 1)
      (unless (atomic-box-ref (runner-closed? runner))
        (let ((ticks (+ ticks 1)))
          (if (>= ticks keepalive-interval-seconds)
              (begin
                (when (and (runner-warm? runner)
                           (not (atomic-box-ref (runner-worker runner))))
                  (log! "warm" "keepalive: refreshing idle fish spare")
                  (warm-fish! runner))
                (loop 0))
              (loop ticks)))))))

(define (take-fish! runner)
  (let* ((spare (atomic-box-swap! (runner-spare-fish runner) #f))
         (fish (or spare ((providers-tts-open (runner-providers runner))))))
    (catch #t
      (lambda ()
        ((providers-tts-start (runner-providers runner))
         fish (media-sample-rate (runner-media runner)))
        (timer-log! (turn-zero runner) "tts" "fish ready (~a)"
                    (if spare "warm spare" "cold open"))
        fish)
      (lambda (key . args)
        (close-fish! runner fish)
        (apply throw key args)))))

(define (close-current-fish! runner)
  (close-fish! runner (atomic-box-swap! (runner-cur-fish runner) #f)))

(define (close-owned-fish! runner fish)
  (when (eq? (atomic-box-compare-and-swap!
              (runner-cur-fish runner) fish #f)
             fish)
    (close-fish! runner fish)))

(define (receive-fish! runner fish my-gen)
  (let ((bytes 0))
    (let loop ()
      (let ((message ((providers-tts-receive (runner-providers runner)) fish)))
        (cond
         ((eq? message 'eof) bytes)
         ((and (pair? message) (memq (car message) '(finish closed))) bytes)
         ((and (pair? message) (eq? (car message) 'audio))
          (let ((payload (cdr message)))
            (when (atomic-box-swap! (runner-first-audio? runner) #f)
              (timer-log! (turn-zero runner) "tts" "first audio (~a bytes)"
                          (bytevector-length payload)))
            (set! bytes (+ bytes (bytevector-length payload)))
            (when (= my-gen (now-gen runner))
              (catch #t
                (lambda () ((media-write-pcm (runner-media runner)) payload))
                (lambda _ #f)))
            (loop)))
         (else (loop)))))))

(define (report-turn-error! runner key args)
  (unless (eq? key 'barged)
    (log! "error" "turn failed: ~s ~s" key args)
    ((runner-on-error runner) key args)))

(define (run-response-event! runner event)
  (let ((fish #f)
        (receive-thread #f)
        (my-gen (now-gen runner)))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (set! fish (take-fish! runner))
        (atomic-box-set! (runner-cur-fish runner) fish)
        (atomic-box-set! (runner-cur-gen runner) my-gen)
        ;; Cancellation may have happened while the provider was opening or
        ;; starting Fish, before there was a current connection to close.
        (unless (and (= my-gen (now-gen runner))
                     (not (atomic-box-ref (runner-closed? runner))))
          (close-owned-fish! runner fish)
          (throw 'barged))
        (set! receive-thread
              (call-with-new-thread
               (lambda () (receive-fish! runner fish my-gen))))
        (catch #t
          (lambda () (session-inject! (runner-session runner) event))
          (lambda (key . args) (report-turn-error! runner key args)))
        (catch #t
          (lambda ()
            (when (mine? runner)
              ((providers-tts-flush (runner-providers runner)) fish)
              ((providers-tts-stop (runner-providers runner)) fish)))
          (lambda _ #f))
        (when receive-thread
          (let ((total (catch #t
                         (lambda () (join-thread receive-thread))
                         (lambda _ 0))))
            (timer-log! (turn-zero runner) "turn"
                        "done — ~a audio bytes (~1,2fs)"
                        total (/ total 2.0 (media-sample-rate (runner-media runner)))))))
      (lambda ()
        (close-owned-fish! runner fish)
        (when (and (runner-warm? runner)
                   (not (atomic-box-ref (runner-closed? runner))))
          (call-with-new-thread (lambda () (warm-fish! runner))))))))

(define (reset-turn! runner)
  (atomic-box-set! (runner-turn-timer runner) (make-timer))
  (atomic-box-set! (runner-first-token? runner) #t)
  (atomic-box-set! (runner-first-audio? runner) #t)
  (atomic-box-set! (runner-first-fish-text? runner) #t)
  (atomic-box-set! (runner-first-flush? runner) #t)
  (atomic-box-set! (runner-flush-chars runner) 0))

(define (start-response-event! runner event)
  (if (atomic-box-ref (runner-closed? runner))
      #f
      (begin
        (call-runner-cancel! runner)
        (reset-turn! runner)
        (when (end-of-turn? event)
          ;; word count only — keep caller speech content out of the log so
          ;; timing logs are safe to enable in production and share.
          (log! "turn" "caller turn (~a words)"
                (word-count (end-of-turn-transcript event))))
        ;; Do not let a fast provider finish before the worker is visible to
        ;; cancel/close.  The worker waits until its thread object is stored.
        (let ((mutex (make-mutex))
              (condition (make-condition-variable))
              (ready? #f))
          (let ((thread
                 (call-with-new-thread
                  (lambda ()
                    (lock-mutex mutex)
                    (let wait ()
                      (unless ready?
                        (wait-condition-variable condition mutex)
                        (wait)))
                    (unlock-mutex mutex)
                    (dynamic-wind
                      (lambda () #f)
                      (lambda ()
                        (catch #t
                          (lambda () (run-response-event! runner event))
                          (lambda (key . args)
                            (report-turn-error! runner key args))))
                      (lambda ()
                        (atomic-box-compare-and-swap!
                         (runner-worker runner) (current-thread) #f)))))))
            (atomic-box-set! (runner-worker runner) thread)
            (lock-mutex mutex)
            (set! ready? #t)
            (broadcast-condition-variable condition)
            (unlock-mutex mutex)
            ;; If close won the race before the worker was registered, it
            ;; could not see this thread.  Claim and stop it here.
            (if (atomic-box-ref (runner-closed? runner))
                (begin (call-runner-cancel! runner) #f)
                thread))))))

(define (call-runner-inject! runner event)
  (unless (atomic-box-ref (runner-closed? runner))
    (cond
     ((or (end-of-turn? event) (call-connected? event))
      (start-response-event! runner event))
     ((start-of-turn? event)
      (call-runner-cancel! runner)
      (session-inject! (runner-session runner) event))
     (else (session-inject! (runner-session runner) event)))))

(define (call-runner-wait! runner)
  (let ((thread (atomic-box-ref (runner-worker runner))))
    (when thread
      (catch #t (lambda () (join-thread thread)) (lambda _ #f))
      (when (eq? (atomic-box-ref (runner-worker runner)) thread)
        (atomic-box-set! (runner-worker runner) #f)))))

(define (call-runner-cancel! runner)
  (let ((thread (atomic-box-ref (runner-worker runner))))
    (when (and thread
               (eq? (atomic-box-compare-and-swap!
                     (runner-worker runner) thread #f)
                    thread))
      (let ((timer (make-timer)))
        (bump-gen! runner)
        (catch #t
          (lambda () ((media-discard-playback (runner-media runner))))
          (lambda _ #f))
        (timer-log! timer "barge" "speaker flushed")
        (close-current-fish! runner)
        (unless (eq? thread (current-thread))
          (catch #t (lambda () (join-thread thread)) (lambda _ #f)))
        (timer-log! timer "barge" "worker stopped")))))

(define (chunk-rms payload)
  (let ((samples (quotient (bytevector-length payload) 2)))
    (if (zero? samples)
        0
        (let loop ((index 0) (sum 0))
          (if (= index samples)
              (inexact->exact (round (sqrt (/ sum samples))))
              (let ((sample
                     (bytevector-s16-ref payload (* index 2) (endianness little))))
                (loop (+ index 1) (+ sum (* sample sample)))))))))

(define (capture-loop! runner stt)
  (let loop ()
    (unless (atomic-box-ref (runner-closed? runner))
      (let ((chunk ((media-read-pcm (runner-media runner))
                    (runner-capture-chunk runner))))
        (unless (eof-object? chunk)
          (let ((energy (chunk-rms chunk)))
            (cond
             ((and (> energy 400)
                   (not (atomic-box-ref (runner-mic-voiced? runner))))
              (atomic-box-set! (runner-mic-voiced? runner) #t)
              (log! "mic" "voice onset (rms ~a) — we have your audio now" energy))
             ((and (< energy 200)
                   (atomic-box-ref (runner-mic-voiced? runner)))
              (atomic-box-set! (runner-mic-voiced? runner) #f))))
          (catch #t
            (lambda () ((providers-stt-send (runner-providers runner)) stt chunk))
            (lambda _ #f))
          (loop))))))

(define (call-runner-start! runner)
  (when (atomic-box-ref (runner-closed? runner))
    (error "cannot start a closed call runner"))
  (when (eq? (atomic-box-compare-and-swap!
              (runner-started? runner) #f #t)
             #f)
    (let ((stt #f))
      (catch #t
        (lambda ()
          (set! stt ((providers-stt-open (runner-providers runner))
                     (runner-capture-rate runner)))
          (atomic-box-set! (runner-stt-box runner) stt)
          (atomic-box-set!
           (runner-mic-thread runner)
           (call-with-new-thread (lambda () (capture-loop! runner stt)))))
        (lambda (key . args)
          (atomic-box-set! (runner-stt-box runner) #f)
          (when stt
            (catch #t
              (lambda ()
                ((providers-stt-close (runner-providers runner)) stt))
              (lambda _ #f)))
          (atomic-box-set! (runner-started? runner) #f)
          (apply throw key args))))
    (when (runner-warm? runner)
      (warm-fish! runner)
      ;; keep the fish spare hot across long caller turns
      (atomic-box-set! (runner-keepalive runner)
                       (call-with-new-thread
                        (lambda () (keepalive-loop! runner))))
      (when (runner-llm-warm? runner)
        (catch #t
          (lambda ()
            (call-with-new-thread
             (lambda ()
               (catch #t
                 (lambda ()
                   ((providers-llm-warm (runner-providers runner)))
                   (log! "warm" "llm path ready"))
                 (lambda _ #f)))))
          (lambda _ #f)))))
  runner)

(define (handle-stt-event! runner event)
  (cond
   ((not event) #t)
   ((start-of-turn? event)
    ;; Do NOT barge here: a raw StartOfTurn fires on noise/echo and the agent
    ;; cuts itself off. We wait for enough recognized words (transcript, below).
    (log! "dg" "start-of-turn — you're speaking")
    #t)
   ((transcript? event)
    (let ((text (transcript-text event)))
      (unless (blank? text)
        ((runner-on-interim runner) text)
        ;; barge only once the caller has said enough real words
        (when (and (atomic-box-ref (runner-worker runner))
                   (>= (word-count text) %barge-min-words))
          (log! "barge" "talking over agent (~a words)" (word-count text))
          (call-runner-cancel! runner)
          ((runner-on-interrupted runner)))))
    #t)
   ((eager-end-of-turn? event)
    (log! "dg" "eager-eot (~a words) — EndOfTurn should follow soon"
          (word-count (eager-end-of-turn-transcript event)))
    #t)
   ((and (end-of-turn? event) (not (blank? (end-of-turn-transcript event))))
    (log! "dg" "end-of-turn confirmed")
    (start-response-event! runner event)
    #t)
   (else #t)))

(define (call-runner-run! runner)
  (dynamic-wind
    (lambda () (call-runner-start! runner))
    (lambda ()
      (let loop ()
        (unless (atomic-box-ref (runner-closed? runner))
          (let ((event
                 ((providers-stt-receive (runner-providers runner))
                  (atomic-box-ref (runner-stt-box runner)))))
            (if (eq? event 'eof)
                ((runner-on-remote-close runner))
                (begin (handle-stt-event! runner event) (loop)))))))
    (lambda () (call-runner-close! runner))))

(define (call-runner-close! runner)
  (when (eq? (atomic-box-compare-and-swap!
              (runner-closed? runner) #f #t)
             #f)
    (call-runner-cancel! runner)
    ;; Also cover a provider failure between acquiring Fish and registering the
    ;; response worker's normal cleanup.
    (close-current-fish! runner)
    (let ((stt (atomic-box-swap! (runner-stt-box runner) #f)))
      (when stt
        (catch #t
          (lambda () ((providers-stt-close (runner-providers runner)) stt))
          (lambda _ #f))))
    ;; Closing the source is what releases a blocking capture read; join only
    ;; after that callback has had the chance to wake it.
    (catch #t
      (lambda () ((media-close (runner-media runner))))
      (lambda _ #f))
    (let ((thread (atomic-box-swap! (runner-mic-thread runner) #f)))
      (when (and thread (not (eq? thread (current-thread))))
        (catch #t (lambda () (join-thread thread)) (lambda _ #f))))
    (let ((ka (atomic-box-swap! (runner-keepalive runner) #f)))
      (when (and ka (not (eq? ka (current-thread))))
        (catch #t (lambda () (join-thread ka)) (lambda _ #f))))
    (close-fish! runner
                 (atomic-box-swap! (runner-spare-fish runner) #f)))
  #t)
