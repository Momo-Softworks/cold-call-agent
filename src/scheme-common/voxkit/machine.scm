;;; (voxkit machine) — the pure conversation reducer.
;;;
;;;   handle-event : state x event -> (state . commands)
;;;
;;; This is the functional core. It performs NO IO; it folds an incoming event
;;; into a new state and a list of commands the shell will carry out. It owns the
;;; whole turn-taking policy: caller turn -> LLM -> (tool loop) -> speak, plus
;;; barge-in (caller starts talking while the agent is thinking/speaking).
;;;
;;; R7RS + SRFI 1.

(define-library (voxkit machine)
  (export handle-event result-state result-commands run-events)
  (import (scheme base) (srfi 1)
          (voxkit events)
          (voxkit commands)
          (voxkit state)
          (voxkit context)
          (voxkit tools))
  (begin

    (define (result st cmds) (cons st cmds))
    (define (result-state r) (car r))
    (define (result-commands r) (cdr r))

    (define (handle-event st ev)
      (case (event-kind ev)
        ((call-connected) (on-call-connected st (call-connected-opener ev)))
        ((start-of-turn) (on-start-of-turn st))
        ((transcript) (on-transcript st ev))
        ((end-of-turn) (on-end-of-turn st (end-of-turn-transcript ev)))
        ((eager-end-of-turn turn-resumed) (result st '())) ; v1: ignore
        ((llm-delta) (on-llm-delta st (llm-delta-text ev)))
        ((llm-tool-call) (on-llm-tool-call st ev))
        ((llm-done) (on-llm-done st))
        ((tool-result) (on-tool-result st ev))
        ((playback-done) (on-playback-done st))
        (else (result st '()))))

    ;; A newly connected call starts with controller-supplied deterministic
    ;; agent speech. It is never represented as caller input or sent to the LLM.
    ;; Ignore duplicates and late lifecycle events once conversation history
    ;; exists or the initial listening phase has ended.
    (define (on-call-connected st opener)
      (if (and (eq? (state-phase st) 'listening)
               (null? (state-history st)))
          (result (state-set st
                             'phase 'speaking
                             'history (list (assistant-message opener)))
                  (list (speak opener)
                        (emit-transcript opener 'agent)))
          (result st '())))

    ;; Caller began speaking. If the agent is mid-response, that's barge-in:
    ;; cancel in-flight LLM + TTS and flush playback. Otherwise it's a normal
    ;; start of a caller turn.
    (define (on-start-of-turn st)
      (if (memq (state-phase st) '(thinking speaking))
          (result (state-set st
                             'phase 'listening
                             'partial "" 'partial-tools '()
                             'gen (+ 1 (state-gen st)))
                  (list (cancel-speech) (stop-playback)))
          (result (state-set st 'phase 'listening) '())))

    ;; Interim caller transcript: surface to the UI only; end-of-turn commits it.
    (define (on-transcript st ev)
      (result st (list (emit-transcript (transcript-text ev) 'caller))))

    ;; Caller finished a turn: record it, ask the LLM.
    (define (on-end-of-turn st text)
      (let* ((history (append (state-history st) (list (user-message text))))
             (config (state-config st)))
        (result (state-set st 'phase 'thinking 'history history
                           'partial "" 'partial-tools '())
                (list (emit-transcript text 'caller)
                      (call-llm (assemble-messages config history)
                                (assemble-tools config))))))

    ;; A token of assistant speech: stream it to TTS, accumulate for history.
    (define (on-llm-delta st text)
      (result (state-set st 'phase 'speaking
                         'partial (string-append (state-partial st) text))
              (list (speak text))))

    ;; The LLM asked to call a tool: accumulate; act on llm-done.
    (define (on-llm-tool-call st ev)
      (let ((call (list (cons 'id (llm-tool-call-id ev))
                        (cons 'name (llm-tool-call-name ev))
                        (cons 'arguments (llm-tool-call-arguments ev)))))
        (result (state-set st 'partial-tools
                           (append (state-partial-tools st) (list call)))
                '())))

    ;; End of an LLM response. Either it requested tools (run them, then loop)
    ;; or it produced final content (commit it; keep speaking until playback).
    (define (on-llm-done st)
      (let ((tool-calls (state-partial-tools st))
            (partial (state-partial st)))
        (if (pair? tool-calls)
            (let ((history (append (state-history st)
                                   (list (assistant-tool-calls-message tool-calls))))
                  (ids (map (lambda (c) (cdr (assq 'id c))) tool-calls))
                  ;; A terminal tool (end_call) ends the call: run it for its
                  ;; record, but don't loop back to the LLM afterwards.
                  (terminal?
                   (let ((reg (config-tools (state-config st))))
                     (any (lambda (c) (registry-terminal? reg (cdr (assq 'name c))))
                          tool-calls))))
              (result (state-set st 'phase 'thinking 'history history
                                 'pending ids 'partial-tools '() 'partial ""
                                 'ending terminal?)
                      (map (lambda (c)
                             (execute-tool (cdr (assq 'id c))
                                           (cdr (assq 'name c))
                                           (cdr (assq 'arguments c))))
                           tool-calls)))
            (let ((history (append (state-history st)
                                   (list (assistant-message partial)))))
              (result (state-set st 'history history 'partial "")
                      (list (emit-transcript partial 'agent)))))))

    ;; A tool returned. Record it; when all pending tools are in, ask the LLM again.
    (define (on-tool-result st ev)
      (let* ((id (tool-result-id ev))
             (history (append (state-history st)
                              (list (tool-message id (tool-result-value ev)))))
             (pending (remove (lambda (p) (equal? p id)) (state-pending st))))
        (if (null? pending)
            (if (state-ending? st)
                ;; A terminal tool ran: end the call rather than prompting again.
                (result (state-set st 'phase 'listening 'history history
                                   'pending '())
                        (list (hang-up)))
                (let ((config (state-config st)))
                  (result (state-set st 'phase 'thinking 'history history 'pending '())
                          (list (call-llm (assemble-messages config history)
                                          (assemble-tools config))))))
            (result (state-set st 'history history 'pending pending) '()))))

    ;; Playback drained: back to listening (unless barge-in already did).
    (define (on-playback-done st)
      (result (state-set st 'phase 'listening) '()))

    ;; Test helper: fold a list of events, collecting all commands in order.
    (define (run-events st events)
      (let loop ((st st) (events events) (cmds '()))
        (if (null? events)
            (cons st cmds)
            (let ((r (handle-event st (car events))))
              (loop (result-state r) (cdr events)
                    (append cmds (result-commands r)))))))))
