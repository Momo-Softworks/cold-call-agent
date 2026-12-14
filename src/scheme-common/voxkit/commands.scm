;;; (voxkit commands) — neutral effects the reducer requests.
;;;
;;; The pure reducer (voxkit machine) never performs IO. It returns
;;; COMMANDS — data describing what the imperative shell should do next. The
;;; shell (src/guile/session.scm) interprets each command against the live
;;; providers. This is the whole seam that keeps the core platform-free.
;;;
;;; Representation mirrors events: a tagged list `(kind field ...)`.
;;; Pure R7RS — loads under native Guile AND compiles under Hoot.

(define-library (voxkit commands)
  (export make-command command? command-kind
          ;; constructors
          speak call-llm cancel-speech execute-tool stop-playback
          emit-transcript hang-up
          ;; predicates
          speak? call-llm? cancel-speech? execute-tool? stop-playback?
          emit-transcript? hang-up?
          ;; accessors
          speak-text
          call-llm-messages call-llm-tools
          execute-tool-id execute-tool-name execute-tool-arguments
          emit-transcript-text emit-transcript-speaker)
  (import (scheme base))
  (begin

    (define (make-command kind . fields) (cons kind fields))
    (define (command? x) (and (pair? x) (symbol? (car x))))
    (define (command-kind c) (car c))
    (define (field c i) (list-ref (cdr c) i))

    ;; --- constructors ---------------------------------------------------
    ;; Speak a chunk of assistant text (may contain [emotion] markers).
    (define (speak text) (make-command 'speak text))
    ;; Ask the LLM for a completion given assembled messages + tool schemas.
    (define (call-llm messages tools) (make-command 'call-llm messages tools))
    ;; Barge-in: abandon in-flight LLM + TTS work.
    (define (cancel-speech) (make-command 'cancel-speech))
    ;; Run a tool the LLM asked for; its result comes back as a tool-result event.
    (define (execute-tool id name arguments)
      (make-command 'execute-tool id name arguments))
    ;; Tell the browser to flush its playback buffer.
    (define (stop-playback) (make-command 'stop-playback))
    ;; Surface a transcript line to the UI. `speaker` is 'caller or 'agent.
    (define (emit-transcript text speaker)
      (make-command 'emit-transcript text speaker))
    ;; End the call.
    (define (hang-up) (make-command 'hang-up))

    ;; --- predicates -----------------------------------------------------
    (define (kind=? k) (lambda (c) (and (command? c) (eq? (command-kind c) k))))
    (define speak?          (kind=? 'speak))
    (define call-llm?       (kind=? 'call-llm))
    (define cancel-speech?  (kind=? 'cancel-speech))
    (define execute-tool?   (kind=? 'execute-tool))
    (define stop-playback?  (kind=? 'stop-playback))
    (define emit-transcript? (kind=? 'emit-transcript))
    (define hang-up?        (kind=? 'hang-up))

    ;; --- accessors ------------------------------------------------------
    (define (speak-text c) (field c 0))
    (define (call-llm-messages c) (field c 0))
    (define (call-llm-tools c) (field c 1))
    (define (execute-tool-id c) (field c 0))
    (define (execute-tool-name c) (field c 1))
    (define (execute-tool-arguments c) (field c 2))
    (define (emit-transcript-text c) (field c 0))
    (define (emit-transcript-speaker c) (field c 1))))
