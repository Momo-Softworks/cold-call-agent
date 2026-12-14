;;; (voxkit tools) — tool registry, JSON-schema shapes, pure dispatch.
;;;
;;; A tool bundles: a name, a human description, a JSON-Schema `parameters`
;;; object (fed to the LLM's `tools` array), and a pure procedure
;;; (arguments-alist -> result-value). The registry turns tools into the schema
;;; the LLM sees and dispatches a chosen call. The imperative shell runs the
;;; dispatch (so real async tools can replace pure stubs later behind this same
;;; interface); the pure core only ever emits an `execute-tool` command.
;;;
;;; Data is string-keyed alists so it maps straight onto JSON.
;;; R7RS + SRFI 1.

(define-library (voxkit tools)
  (export make-tool tool? tool-name tool-description tool-parameters tool-proc
          tool-terminal? tool-schema
          make-registry registry? registry-tools
          registry-schemas registry-tool registry-dispatch registry-terminal?)
  (import (scheme base) (srfi 1))
  (begin

    ;; A tool may be marked TERMINAL: calling it ends the conversation (e.g.
    ;; end_call). The reducer honors this by emitting `hang-up` instead of
    ;; looping back to the LLM. Optional 5th arg (default #f) keeps existing
    ;; positional call sites working.
    (define (make-tool name description parameters proc . rest)
      (list (cons 'name name) (cons 'description description)
            (cons 'parameters parameters) (cons 'proc proc)
            (cons 'terminal? (and (pair? rest) (car rest) #t))))
    (define (tool? x) (and (pair? x) (if (assq 'name x) #t #f)))
    (define (tool-name t) (cdr (assq 'name t)))
    (define (tool-description t) (cdr (assq 'description t)))
    (define (tool-parameters t) (cdr (assq 'parameters t)))
    (define (tool-proc t) (cdr (assq 'proc t)))
    (define (tool-terminal? t)
      (let ((e (assq 'terminal? t))) (and e (cdr e))))

    ;; OpenAI-compatible function-tool schema (Cerebras `tools` element).
    (define (tool-schema t)
      (list (cons "type" "function")
            (cons "function"
                  (list (cons "name" (tool-name t))
                        (cons "description" (tool-description t))
                        (cons "parameters" (tool-parameters t))))))

    (define (make-registry tools) (list (cons 'tools tools)))
    (define (registry? x) (and (pair? x) (if (assq 'tools x) #t #f)))
    (define (registry-tools reg) (cdr (assq 'tools reg)))

    (define (registry-schemas reg) (map tool-schema (registry-tools reg)))

    (define (registry-tool reg name)
      (find (lambda (t) (string=? (tool-name t) name)) (registry-tools reg)))

    ;; Is the named tool terminal (calling it should end the call)?
    (define (registry-terminal? reg name)
      (let ((t (registry-tool reg name))) (and t (tool-terminal? t))))

    ;; Run a tool by name; returns its result value, or an error alist.
    (define (registry-dispatch reg name arguments)
      (let ((t (registry-tool reg name)))
        (if t
            ((tool-proc t) arguments)
            (list (cons "error" (string-append "unknown tool: " name))))))))
