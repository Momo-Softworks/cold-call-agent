;;; (voxkit agents desk) — a second, unrelated agent that proves genericity.
;;;
;;; A front-desk assistant for a fictional public library. It shares NOTHING
;;; with the cold-call agent — different persona, a different objective
;;; (answering, not selling), and its own tool — yet it runs on the exact same
;;; engine and transports. Adding it required zero changes to the reducer,
;;; context assembly, session, or providers. That's the whole point: a
;;; personality is a drop-in module.
;;;
;;; Pure R7RS.

(define-library (voxkit agents desk)
  (export desk-agent branch-hours-tool desk-registry)
  (import (scheme base)
          (voxkit agent)
          (voxkit tools))
  (begin

    (define (arg args key default)
      (let ((p (assoc key args))) (if p (cdr p) default)))

    ;; One tool: look up open hours for a branch/day. Canned data, pure.
    (define branch-hours-tool
      (make-tool
       "branch_hours"
       "Return the open hours for a library branch on a given day."
       (list (cons "type" "object")
             (cons "properties"
                   (list (cons "branch"
                               (list (cons "type" "string")
                                     (cons "description"
                                           "Branch name, e.g. 'Main' or 'Riverside'.")))
                         (cons "day"
                               (list (cons "type" "string")
                                     (cons "description"
                                           "Day of week, e.g. 'Saturday'.")))))
             (cons "required" (list "branch" "day"))
       )
       (lambda (args)
         (let ((branch (arg args "branch" "Main"))
               (day (arg args "day" "today")))
           (list (cons "branch" branch)
                 (cons "day" day)
                 (cons "open" "10:00")
                 (cons "close" (if (string-ci=? day "Sunday") "14:00" "18:00")))))))

    (define desk-registry (make-registry (list branch-hours-tool)))

    (define desk-persona
      (string-append
       "You are Robin, the friendly front-desk assistant for the Texoma Public "
       "Library. You answer questions from callers and visitors. You are calm, "
       "concise, and helpful. You are speaking out loud, so keep each turn to a "
       "sentence or two, use plain spoken English, and let the caller talk."))

    (define desk-mission
      (string-append
       "Help the caller with library information: open hours, branches, and "
       "general questions. When asked about hours for a branch or day, use the "
       "branch_hours tool and read back the real hours it returns - never guess "
       "or invent hours. If you cannot help with something (fines, account "
       "details, holds), say so plainly and suggest they visit the desk in "
       "person. Do not make up policies, fees, or events."))

    (define desk-agent
      (make-agent
       'name "robin"
       'persona desk-persona
       'mission desk-mission
       'tools desk-registry
       'opener "Texoma Public Library, this is Robin."
       'voice (make-voice 'tts 'markers)))))
