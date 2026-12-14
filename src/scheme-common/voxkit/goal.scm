;;; (voxkit goal) — an agent's mission/persona as a context contributor.
;;;
;;; A goal is the highest-priority (priority-0) fragment injected into the LLM
;;; system prompt: the persona (who the agent is, how it sounds) plus the
;;; mission (what it is trying to do). It is the primitive that a full agent
;;; bundle is built from — see (voxkit agent), which pairs a goal with tools, a
;;; voice, and openers. Concrete personas live under (voxkit agents …), e.g.
;;; (voxkit agents sam); nothing here is tied to any one of them.
;;;
;;; Pure R7RS.

(define-library (voxkit goal)
  (export make-goal goal? goal-persona goal-mission
          goal->fragment)
  (import (scheme base))
  (begin

    (define (make-goal persona mission)
      (list (cons 'persona persona) (cons 'mission mission)))
    (define (goal? x) (and (pair? x) (if (assq 'persona x) #t #f)))
    (define (goal-persona g) (cdr (assq 'persona g)))
    (define (goal-mission g) (cdr (assq 'mission g)))

    ;; A context fragment is (priority . text); the goal sits at priority 0
    ;; so it leads the assembled system prompt.
    (define (goal->fragment g)
      (cons 0 (string-append (goal-persona g) "\n\n" (goal-mission g))))

))
