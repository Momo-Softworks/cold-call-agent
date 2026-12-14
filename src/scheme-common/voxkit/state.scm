;;; (voxkit state) — the conversation state value.
;;;
;;; Modelled as an immutable association list keyed by symbol, with a functional
;;; `state-set` that returns a NEW state (the reducer never mutates). An alist is
;;; used instead of define-record-type so the reducer can update any subset of
;;; fields in one call and so the state extends without touching a constructor.
;;;
;;; Fields:
;;;   phase         — 'listening | 'thinking | 'speaking
;;;   config        — assembled-context inputs (goal, tools, tts fragment); opaque here
;;;   history       — LLM messages, oldest first (no system message; that's assembled fresh)
;;;   partial       — assistant text accumulated during the current turn
;;;   partial-tools — tool calls accumulated from the current LLM stream
;;;   pending       — tool-call ids we are still awaiting results for
;;;   gen           — barge-in generation counter (bumped on cancel; telemetry)
;;;
;;; Pure R7RS.

(define-library (voxkit state)
  (export make-state state? state-set state-ref
          state-phase state-config state-history
          state-partial state-partial-tools state-pending state-gen
          state-ending?)
  (import (scheme base))
  (begin

    (define (make-state config)
      (list (cons 'phase 'listening)
            (cons 'config config)
            (cons 'history '())
            (cons 'partial "")
            (cons 'partial-tools '())
            (cons 'pending '())
            (cons 'gen 0)
            ;; set once a terminal tool (e.g. end_call) has been invoked, so the
            ;; tool loop hangs up instead of prompting the LLM again.
            (cons 'ending #f)))

    (define (state? x)
      (and (pair? x) (pair? (car x)) (if (assq 'phase x) #t #f)))

    (define (state-ref st key) (cdr (assq key st)))

    ;; Functional update: (state-set st 'phase 'thinking 'partial "") -> new state.
    (define (state-set st . kvs)
      (let loop ((st st) (kvs kvs))
        (if (null? kvs)
            st
            (loop (alist-replace st (car kvs) (cadr kvs)) (cddr kvs)))))

    (define (alist-replace al key val)
      (cond ((null? al) (list (cons key val)))
            ((eq? (caar al) key) (cons (cons key val) (cdr al)))
            (else (cons (car al) (alist-replace (cdr al) key val)))))

    ;; Named accessors for readability at call sites.
    (define (state-phase st) (state-ref st 'phase))
    (define (state-config st) (state-ref st 'config))
    (define (state-history st) (state-ref st 'history))
    (define (state-partial st) (state-ref st 'partial))
    (define (state-partial-tools st) (state-ref st 'partial-tools))
    (define (state-pending st) (state-ref st 'pending))
    (define (state-gen st) (state-ref st 'gen))
    (define (state-ending? st)
      (let ((e (assq 'ending st))) (and e (cdr e))))))
