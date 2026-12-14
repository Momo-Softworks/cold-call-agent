;;; (voxkit guile session) — the imperative shell that drives the core.
;;;
;;; A session holds the pure conversation state and pumps it: inject an event,
;;; run the reducer, then INTERPRET each command it returns against real effects
;;; (LLM streaming, tool dispatch, speech out, transcript out, cancellation).
;;; The core stays pure; every effect is a handler passed in here, so the same
;;; driver serves the text REPL harness and, later, the audio/WebSocket server.
;;;
;;; This v1 driver is synchronous (depth-first): interpreting `call-llm` streams
;;; the LLM and feeds its deltas/tool-calls straight back as events. Full-duplex
;;; barge-in will move this onto fibers + channels; the handler seam is the same.

(define-module (voxkit guile session)
  #:use-module (srfi srfi-9)
  #:use-module (voxkit events)
  #:use-module (voxkit commands)
  #:use-module (voxkit state)
  #:use-module (voxkit context)
  #:use-module (voxkit tools)
  #:use-module (voxkit machine)
  #:use-module (voxkit guile json)
  #:export (make-session session? session-inject! session-current-state))

(define-record-type <session>
  (mk-session core-config state llm speak transcript cancel stop-playback hang-up)
  session?
  (core-config session-core-config)
  (state session-state set-session-state!)
  (llm session-llm)
  (speak session-speak)
  (transcript session-transcript)
  (cancel session-cancel)
  (stop-playback session-stop-playback)
  (hang-up session-hang-up))

;; Handlers:
;;   llm        : (messages tools emit) -> streams, calling (emit <event>) for
;;                each llm-delta / llm-tool-call / llm-done.
;;   speak      : (text) -> realise a chunk of assistant speech.
;;   transcript : (text speaker) -> surface a transcript line ('caller | 'agent).
;;   cancel        : () -> abandon in-flight LLM/TTS (barge-in).
;;   stop-playback : () -> flush queued media; optional for text-only callers.
;;   hang-up       : () -> end the call; optional for non-telephony callers.
(define* (make-session #:key config llm speak
                            (transcript (lambda (t who) #f))
                            (cancel (lambda () #f))
                            (stop-playback (lambda () #f))
                            (hang-up (lambda () #f)))
  (mk-session config (make-state config) llm speak transcript cancel
              stop-playback hang-up))

(define (session-current-state s) (session-state s))

;; Inject one event and process it (and everything it triggers) to quiescence.
(define (session-inject! s ev)
  (let ((r (handle-event (session-state s) ev)))
    (set-session-state! s (result-state r))
    (for-each (lambda (c) (interpret! s c)) (result-commands r))))

(define (interpret! s c)
  (cond
   ((speak? c) ((session-speak s) (speak-text c)))
   ((emit-transcript? c)
    ((session-transcript s) (emit-transcript-text c) (emit-transcript-speaker c)))
   ((call-llm? c)
    ((session-llm s) (call-llm-messages c) (call-llm-tools c)
     (lambda (ev) (session-inject! s ev))))
   ((execute-tool? c)
    ;; arguments arrive as a JSON string; decode for the pure tool proc, then
    ;; re-encode the result as a string (tool message content must be a string).
    (let* ((args (decode-json (execute-tool-arguments c)))
           (value (registry-dispatch
                   (config-tools (session-core-config s))
                   (execute-tool-name c)
                   args)))
      (session-inject! s (tool-result (execute-tool-id c) (encode-json value)))))
   ((cancel-speech? c) ((session-cancel s)))
   ((stop-playback? c) ((session-stop-playback s)))
   ((hang-up? c) ((session-hang-up s)))
   (else #f)))
