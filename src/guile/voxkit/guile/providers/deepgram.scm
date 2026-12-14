;;; (voxkit guile providers deepgram) — streaming STT adapter (Flux).
;;;
;;; Deepgram Flux over WebSocket (wss://api.deepgram.com/v2/listen), auth header
;;; `Authorization: Token <key>`. We send raw linear16 PCM binary frames and
;;; receive JSON messages. Flux does the turn detection for us; this adapter
;;; maps its TurnInfo events onto the core's neutral events:
;;;
;;;   {"type":"Connected", ...}                             -> #f (ignored)
;;;   {"type":"TurnInfo","event":"StartOfTurn", ...}        -> (start-of-turn)
;;;   {"type":"TurnInfo","event":"Update","transcript":t}   -> (transcript t #f)
;;;   {"type":"TurnInfo","event":"EagerEndOfTurn", ...}     -> (eager-end-of-turn t)
;;;   {"type":"TurnInfo","event":"TurnResumed", ...}        -> (turn-resumed)
;;;   {"type":"TurnInfo","event":"EndOfTurn","transcript":t}-> (end-of-turn t)

(define-module (voxkit guile providers deepgram)
  #:use-module (voxkit guile websocket)
  #:use-module (voxkit guile json)
  #:use-module (voxkit guile config)
  #:use-module (voxkit events)
  #:export (deepgram-open deepgram-send-audio! deepgram-receive
            deepgram-finalize! deepgram-close))

;; Flux turn-detection knobs (all optional; passed through as query params):
;;   eot-threshold      0.5-0.9  confidence to call EndOfTurn; LOWER = snappier.
;;   eager-eot-threshold 0.3-0.9 speculative EagerEndOfTurn; must be <= eot.
;;   eot-timeout-ms     500-60000 max trailing silence before forcing turn end.
(define* (deepgram-open cfg #:key (sample-rate 16000)
                                  (eot-threshold #f)
                                  (eager-eot-threshold #f)
                                  (eot-timeout-ms #f))
  (define (opt name val) (if val (string-append "&" name "=" (number->string val)) ""))
  (ws-open (string-append "wss://api.deepgram.com/v2/listen"
                          "?model=" (deepgram-model cfg)
                          "&encoding=linear16"
                          "&sample_rate=" (number->string sample-rate)
                          (opt "eot_threshold" eot-threshold)
                          (opt "eager_eot_threshold" eager-eot-threshold)
                          (opt "eot_timeout_ms" eot-timeout-ms))
           #:headers `((authorization
                        . ,(string-append "Token " (deepgram-api-key cfg))))))

(define (deepgram-send-audio! ws pcm-bytevector)
  (websocket-send ws pcm-bytevector))

;; Ask Deepgram to finish the current turn (flush) — sent as a JSON text frame.
(define (deepgram-finalize! ws)
  (websocket-send ws "{\"type\":\"CloseStream\"}"))

(define (deepgram-close ws) (close-websocket ws))

;; Read one message and return a neutral core event, #f (ignored), or 'eof.
(define (deepgram-receive ws)
  (let ((m (websocket-receive ws)))
    (cond
     ((eof-object? m) 'eof)
     ((string? m) (turn-info->event (decode-json m)))
     ((pair? m) 'eof)                    ; server close (code . reason)
     (else #f))))

(define (turn-info->event o)
  (if (not (equal? (jref o "type") "TurnInfo"))
      #f                                 ; Connected / metadata / etc.
      (let ((event (jref o "event"))
            (text (or (jref o "transcript") "")))
        (cond
         ((equal? event "StartOfTurn") (start-of-turn))
         ((equal? event "Update") (transcript text #f))
         ((equal? event "EagerEndOfTurn") (eager-end-of-turn text))
         ((equal? event "TurnResumed") (turn-resumed))
         ((equal? event "EndOfTurn") (end-of-turn text))
         (else #f)))))
