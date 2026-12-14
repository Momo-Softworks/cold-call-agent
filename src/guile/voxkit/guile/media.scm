;;; (voxkit guile media) — transport-neutral PCM source and sink.

(define-module (voxkit guile media)
  #:use-module (srfi srfi-9)
  #:export (make-media media?
            media-sample-rate
            media-read-pcm
            media-write-pcm
            media-discard-playback
            media-close))

(define-record-type <media>
  (%make-media sample-rate read-pcm write-pcm discard-playback close)
  media?
  (sample-rate media-sample-rate)
  (read-pcm media-read-pcm)
  (write-pcm media-write-pcm)
  (discard-playback media-discard-playback)
  (close media-close))

(define (make-media sample-rate read-pcm write-pcm discard-playback close)
  (unless (and (integer? sample-rate) (exact? sample-rate) (> sample-rate 0))
    (error "media sample rate must be a positive exact integer" sample-rate))
  (for-each (lambda (entry)
              (unless (procedure? (cdr entry))
                (error "media callback must be a procedure" (car entry))))
            `((read-pcm . ,read-pcm)
              (write-pcm . ,write-pcm)
              (discard-playback . ,discard-playback)
              (close . ,close)))
  (%make-media sample-rate read-pcm write-pcm discard-playback close))
