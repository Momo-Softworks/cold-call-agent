;;; (voxkit agent) — a complete, swappable agent bundle.
;;;
;;; An *agent* is everything the framework needs to run one personality: who it
;;; is (persona + mission), what it can do (a (voxkit tools) registry), any
;;; extra context fragments it injects, how it opens a conversation, and which
;;; voice / TTS style it speaks in. Bundling this in one value is what makes
;;; personalities drop-in: a transport (text REPL, telephony, …) takes an agent
;;; and never needs to know which one it is.
;;;
;;;   (make-agent 'name "sam" 'persona "…" 'mission "…"
;;;               'tools some-registry 'voice (make-voice 'tts 'markers 'id "…"))
;;;
;;; `agent->config` turns the bundle into the (voxkit context) config the pure
;;; reducer consumes, so nothing downstream is agent-aware. The goal (persona +
;;; mission) stays the priority-0 fragment; the chosen voice decides the TTS
;;; fragment; the agent's own `fragments` ride along as extra fragments.
;;;
;;; Pure R7RS. Constructors take plists (like `state-set`) so callers name only
;;; the fields they care about and defaults fill the rest.

(define-library (voxkit agent)
  (export make-agent agent?
          agent-name agent-persona agent-mission agent-tools
          agent-fragments agent-opener agent-voice
          agent-goal agent->config
          make-voice voice? voice-tts voice-id voice-model
          voice-tts-fragment default-voice)
  (import (scheme base)
          (voxkit goal)
          (voxkit tools)
          (voxkit context))
  (begin

    ;; --- plist helper: fold 'key val … pairs onto a defaults alist ----------
    (define (plist-fold kvs base)
      (let loop ((kvs kvs) (a base))
        (if (null? kvs)
            a
            (loop (cddr kvs) (alist-put a (car kvs) (cadr kvs))))))
    (define (alist-put a k v)
      (cond ((null? a) (list (cons k v)))
            ((eq? (caar a) k) (cons (cons k v) (cdr a)))
            (else (cons (car a) (alist-put (cdr a) k v)))))

    ;; --- voice --------------------------------------------------------------
    ;; tts   — 'markers (LLM emits inline emotion markers; Fish speaks them)
    ;;         | 'plain (no markers) — selects the context TTS fragment.
    ;; id    — provider voice reference (e.g. Fish reference_id) or #f.
    ;; model — optional provider model override or #f.
    (define default-voice
      (list (cons 'tts 'markers) (cons 'id #f) (cons 'model #f)))
    (define (make-voice . kvs) (plist-fold kvs default-voice))
    (define (voice? x) (and (pair? x) (if (assq 'tts x) #t #f)))
    (define (voice-tts v) (cdr (assq 'tts v)))
    (define (voice-id v) (cdr (assq 'id v)))
    (define (voice-model v) (cdr (assq 'model v)))

    ;; The TTS style contributes a context fragment (or none). 'markers pulls in
    ;; the Fish emotion-marker instructions; 'plain speaks literal text.
    (define (voice-tts-fragment v)
      (case (voice-tts v)
        ((markers) fish-emotion-fragment)
        (else #f)))

    ;; --- agent --------------------------------------------------------------
    (define (make-agent . kvs)
      (plist-fold kvs
                  (list (cons 'name "agent")
                        (cons 'persona "")
                        (cons 'mission "")
                        (cons 'tools (make-registry '()))
                        (cons 'fragments '())
                        (cons 'opener #f)
                        (cons 'voice default-voice))))

    ;; Distinguished from a bare goal (which also has 'persona) by 'voice.
    (define (agent? x) (and (pair? x) (if (assq 'voice x) #t #f)))
    (define (agent-ref a k) (cdr (assq k a)))
    (define (agent-name a) (agent-ref a 'name))
    (define (agent-persona a) (agent-ref a 'persona))
    (define (agent-mission a) (agent-ref a 'mission))
    (define (agent-tools a) (agent-ref a 'tools))
    (define (agent-fragments a) (agent-ref a 'fragments))
    (define (agent-opener a) (agent-ref a 'opener))
    (define (agent-voice a) (agent-ref a 'voice))

    ;; The persona + mission as the priority-0 goal fragment source.
    (define (agent-goal a) (make-goal (agent-persona a) (agent-mission a)))

    ;; Collapse the bundle into the reducer's config: goal, tools, the voice's
    ;; TTS fragment, and the agent's own extra fragments.
    (define (agent->config a)
      (make-config (agent-goal a)
                   (agent-tools a)
                   (voice-tts-fragment (agent-voice a))
                   (agent-fragments a)))))
