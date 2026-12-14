;;; (voxkit events) — neutral, provider-agnostic events.
;;;
;;; Events are FACTS the imperative shell (src/guile/session.scm) feeds to the
;;; pure reducer (voxkit machine). They carry no vendor detail: a
;;; Deepgram TurnInfo, a Cerebras stream delta, and a Fish audio frame all
;;; arrive here as the same shapes, so the core never knows which vendor is wired.
;;;
;;; Representation: a tagged list `(kind field ...)`. Chosen over records so the
;;; reducer can `case` on the kind and so the data prints/serialises trivially.
;;; Pure R7RS — must load under native Guile AND compile under Hoot.

(define-library (voxkit events)
  (export make-event event? event-kind
          ;; constructors
          call-connected
          start-of-turn eager-end-of-turn turn-resumed end-of-turn
          transcript llm-delta llm-tool-call llm-done tool-result
          tts-audio playback-done
          ;; predicates
          call-connected?
          start-of-turn? eager-end-of-turn? turn-resumed? end-of-turn?
          transcript? llm-delta? llm-tool-call? llm-done? tool-result?
          tts-audio? playback-done?
          ;; accessors
          call-connected-opener
          transcript-text transcript-final?
          end-of-turn-transcript eager-end-of-turn-transcript
          llm-delta-text
          llm-tool-call-id llm-tool-call-name llm-tool-call-arguments
          tool-result-id tool-result-value
          tts-audio-bytes)
  (import (scheme base))
  (begin

    (define (make-event kind . fields) (cons kind fields))
    (define (event? x) (and (pair? x) (symbol? (car x))))
    (define (event-kind e) (car e))
    (define (field e i) (list-ref (cdr e) i))

    ;; --- constructors ---------------------------------------------------
    ;; Neutral call lifecycle. The opener is supplied by the call controller.
    (define (call-connected opener) (make-event 'call-connected opener))
    ;; STT / turn-taking (from Deepgram Flux TurnInfo)
    (define (start-of-turn) (make-event 'start-of-turn))
    (define (eager-end-of-turn text) (make-event 'eager-end-of-turn text))
    (define (turn-resumed) (make-event 'turn-resumed))
    (define (end-of-turn text) (make-event 'end-of-turn text))
    (define (transcript text final?) (make-event 'transcript text final?))
    ;; LLM stream (from Cerebras)
    (define (llm-delta text) (make-event 'llm-delta text))
    (define (llm-tool-call id name arguments)
      (make-event 'llm-tool-call id name arguments))
    (define (llm-done) (make-event 'llm-done))
    ;; tool loop
    (define (tool-result id value) (make-event 'tool-result id value))
    ;; TTS / playback
    (define (tts-audio bytes) (make-event 'tts-audio bytes))
    (define (playback-done) (make-event 'playback-done))

    ;; --- predicates -----------------------------------------------------
    (define (kind=? k) (lambda (e) (and (event? e) (eq? (event-kind e) k))))
    (define call-connected?    (kind=? 'call-connected))
    (define start-of-turn?     (kind=? 'start-of-turn))
    (define eager-end-of-turn? (kind=? 'eager-end-of-turn))
    (define turn-resumed?      (kind=? 'turn-resumed))
    (define end-of-turn?       (kind=? 'end-of-turn))
    (define transcript?        (kind=? 'transcript))
    (define llm-delta?         (kind=? 'llm-delta))
    (define llm-tool-call?     (kind=? 'llm-tool-call))
    (define llm-done?          (kind=? 'llm-done))
    (define tool-result?       (kind=? 'tool-result))
    (define tts-audio?         (kind=? 'tts-audio))
    (define playback-done?     (kind=? 'playback-done))

    ;; --- accessors ------------------------------------------------------
    (define (call-connected-opener e) (field e 0))
    (define (transcript-text e) (field e 0))
    (define (transcript-final? e) (field e 1))
    (define (end-of-turn-transcript e) (field e 0))
    (define (eager-end-of-turn-transcript e) (field e 0))
    (define (llm-delta-text e) (field e 0))
    (define (llm-tool-call-id e) (field e 0))
    (define (llm-tool-call-name e) (field e 1))
    (define (llm-tool-call-arguments e) (field e 2))
    (define (tool-result-id e) (field e 0))
    (define (tool-result-value e) (field e 1))
    (define (tts-audio-bytes e) (field e 0))))
