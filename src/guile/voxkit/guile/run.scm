;;; (voxkit guile run) — the composition root: run an agent over a transport.
;;;
;;; This is the single seam that turns an agent bundle (voxkit agent) into a
;;; running conversation. It hides every wiring detail behind two builders that
;;; share `agent->config`, so a transport picks an agent and never learns which
;;; one it is:
;;;
;;;   make-agent-session — the simple synchronous text/LLM path (no audio).
;;;                        Used by the REPL and tests.
;;;   make-agent-runner  — the full-duplex audio path (STT + LLM + TTS + media,
;;;                        barge-in, cancellation). Used by telephony and the
;;;                        voice loop. The agent's voice (voxkit agent) selects
;;;                        the Fish reference_id / model automatically.
;;;
;;; `default-text-llm` wires a Cerebras streaming handler for the text path so a
;;; caller only needs provider config; `agent-opener-event` yields the deterministic
;;; call-connected opener a transport injects to start the turn.

(define-module (voxkit guile run)
  #:use-module (ice-9 optargs)
  #:use-module (voxkit agent)
  #:use-module (voxkit context)
  #:use-module (voxkit events)
  #:use-module (voxkit guile session)
  #:use-module (voxkit guile call-runner)
  #:use-module (voxkit guile providers cerebras)
  #:export (make-agent-session
            make-agent-runner
            default-text-llm
            agent-opener-event))

;; --- the deterministic opener as an injectable event ------------------------
;; A transport injects this first to make the agent speak its opener before the
;; caller talks. Returns #f when the agent defines no opener.
(define (agent-opener-event agent)
  (let ((opener (agent-opener agent)))
    (and (string? opener) (> (string-length opener) 0)
         (call-connected opener))))

;; --- text / LLM path --------------------------------------------------------
;; A ready-to-use streaming LLM handler over Cerebras, shaped for make-session:
;; (messages tools emit) -> streams, emitting llm-delta / llm-tool-call / llm-done.
(define (default-text-llm provider-config)
  (lambda (messages tools emit)
    (cerebras-stream provider-config messages tools
                     #:on-delta (lambda (t) (emit (llm-delta t)))
                     #:on-tool-call (lambda (id name args)
                                      (emit (llm-tool-call id name args)))
                     #:on-done (lambda (_reason) (emit (llm-done))))))

;; Build a session for AGENT. `llm` is the streaming handler (e.g. default-text-llm);
;; the remaining seams (speak/transcript/cancel/…) pass straight through to
;; make-session. The core config comes from the agent, so tools/persona/voice
;; are all the agent's.
(define* (make-agent-session agent
                             #:key
                             llm
                             (speak (lambda (t) #f))
                             (transcript (lambda (t who) #f))
                             (cancel (lambda () #f))
                             (stop-playback (lambda () #f))
                             (hang-up (lambda () #f)))
  (unless (agent? agent) (error "make-agent-session: not an agent" agent))
  (unless llm (error "make-agent-session requires an #:llm handler"))
  (make-session #:config (agent->config agent)
                #:llm llm
                #:speak speak
                #:transcript transcript
                #:cancel cancel
                #:stop-playback stop-playback
                #:hang-up hang-up))

;; --- audio path -------------------------------------------------------------
;; Build a full-duplex call-runner for AGENT. `config` is the provider/secrets
;; config; `media` is the audio transport. Providers default to the standard
;; Deepgram/Cerebras/Fish stack with the agent's voice applied. All IO callbacks
;; forward to make-call-runner.
(define* (make-agent-runner agent
                            #:key
                            config media
                            (providers #f)
                            (tts-latency "balanced")
                            (tts-chunk #f)
                            (on-caller #f)
                            (on-agent #f)
                            (on-interim #f)
                            (on-interrupted #f)
                            (on-remote-close #f)
                            (on-error #f))
  (unless (agent? agent) (error "make-agent-runner: not an agent" agent))
  (unless config (error "make-agent-runner requires provider #:config"))
  (let* ((voice (agent-voice agent))
         (providers (or providers
                        (make-default-call-providers
                         config
                         #:tts-latency tts-latency
                         #:tts-chunk tts-chunk
                         #:reference-id (voice-id voice)
                         #:tts-model (voice-model voice))))
         ;; forward only the IO callbacks the caller actually overrode, so
         ;; make-call-runner's own defaults apply otherwise.
         (kw (append
              (if on-caller (list #:on-caller on-caller) '())
              (if on-agent (list #:on-agent on-agent) '())
              (if on-interim (list #:on-interim on-interim) '())
              (if on-interrupted (list #:on-interrupted on-interrupted) '())
              (if on-remote-close (list #:on-remote-close on-remote-close) '())
              (if on-error (list #:on-error on-error) '()))))
    (apply make-call-runner
           #:config config
           #:core-config (agent->config agent)
           #:media media
           #:providers providers
           kw)))
