;;; (voxkit guile providers fish) — streaming TTS adapter.
;;;
;;; Fish.audio realtime TTS over a MessagePack WebSocket
;;; (wss://api.fish.audio/v1/tts/live). Auth is `Authorization: Bearer` plus a
;;; `model` header (s1 | s2-pro). Protocol:
;;;   client -> start {request:{text:"",reference_id,format,sample_rate,latency}}
;;;             text  {text:"..."}   (stream LLM tokens, markers and all)
;;;             flush {}             (force synthesis at a natural break)
;;;             stop  {}             (end of utterance)
;;;   server -> audio  {audio:<bytes>}   finish {reason}
;;; Emotion markers ([happy] …) pass through untouched — Fish consumes them.

(define-module (voxkit guile providers fish)
  #:use-module (voxkit guile websocket)
  #:use-module (voxkit guile msgpack)
  #:use-module (voxkit guile config)
  #:use-module (rnrs bytevectors)
  #:export (fish-open fish-start! fish-text! fish-flush! fish-stop!
            fish-receive fish-close fish-say))

(define %url "wss://api.fish.audio/v1/tts/live")

(define* (fish-open cfg #:key (model (fish-model cfg)))
  (ws-open %url
           #:headers `((authorization . ,(string-append "Bearer " (fish-api-key cfg)))
                       (model . ,model))))

(define (send-event ws alist) (websocket-send ws (msgpack-encode alist)))

;; latency: "normal" (best quality, the playground's default) | "balanced" | "low".
;; chunk-length: text segment size Fish synthesizes at a time, 100-300 (default
;; 300); smaller returns first audio sooner and streams in more even pieces.
;; temperature / top-p: synthesis randomness (both default 0.7 server-side).
;; Lower = more consistent, controlled prosody run-to-run; higher = more varied.
;; reference-id: override the synthesized voice (Fish reference_id); defaults to
;; the deployment's configured voice. An agent's own voice flows in here.
(define* (fish-start! ws cfg #:key (format "pcm") (sample-rate 44100)
                                    (latency "normal") (chunk-length #f)
                                    (temperature #f) (top-p #f)
                                    (reference-id #f))
  (send-event ws
   (list (cons "event" "start")
         (cons "request"
               (append
                (list (cons "text" "")
                      (cons "reference_id" (or reference-id (fish-voice-id cfg) ""))
                      (cons "format" format)
                      (cons "sample_rate" sample-rate)
                      (cons "latency" latency))
                (if chunk-length (list (cons "chunk_length" chunk-length)) '())
                (if temperature (list (cons "temperature" temperature)) '())
                (if top-p (list (cons "top_p" top-p)) '()))))))

(define (fish-text! ws text) (send-event ws (list (cons "event" "text") (cons "text" text))))
(define (fish-flush! ws) (send-event ws (list (cons "event" "flush"))))
(define (fish-stop! ws) (send-event ws (list (cons "event" "stop"))))
(define (fish-close ws) (close-websocket ws))

;; Read one server event -> 'eof | (audio . bytevector) | (finish . reason)
;;                          | (closed . pair) | (other . value)
(define (fish-receive ws)
  (let ((frame (websocket-receive ws)))
    (cond
     ((eof-object? frame) 'eof)
     ((bytevector? frame)
      (let* ((ev (msgpack-decode frame)) (type (assoc-ref ev "event")))
        (cond ((equal? type "audio") (cons 'audio (assoc-ref ev "audio")))
              ((equal? type "finish") (cons 'finish (assoc-ref ev "reason")))
              (else (cons 'other ev)))))
     ((pair? frame) (cons 'closed frame))     ; server close (code . reason)
     (else (cons 'other frame)))))

;; Synthesize one complete utterance, calling (on-audio bytevector) per chunk.
;; Returns the finish reason (or 'eof).
(define* (fish-say cfg text on-audio #:key (format "pcm") (sample-rate 44100)
                                          (latency "normal") (chunk-length #f)
                                          (temperature #f) (top-p #f))
  (let ((ws (fish-open cfg)))
    (fish-start! ws cfg #:format format #:sample-rate sample-rate
                 #:latency latency #:chunk-length chunk-length
                 #:temperature temperature #:top-p top-p)
    (fish-text! ws text)
    (fish-flush! ws)
    (fish-stop! ws)
    (let loop ()
      (let ((m (fish-receive ws)))
        (cond
         ((eq? m 'eof) (fish-close ws) 'eof)
         ((eq? (car m) 'audio) (on-audio (cdr m)) (loop))
         ((eq? (car m) 'finish) (fish-close ws) (cdr m))
         ((eq? (car m) 'closed) (fish-close ws) 'closed)
         (else (loop)))))))
