;;; (voxkit guile env) — environment / secret access.
;;;
;;; Secrets come from the process environment (set either by the Guix Home
;;; `cold-call-agent-keys` service, or by sourcing a gitignored env/.env). This
;;; module reads them and, for the non-Guix path, can pull KEY=VALUE lines out
;;; of an env file into the environment. Part of the imperative shell, so plain
;;; Guile is fine here.

(define-module (voxkit guile env)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-13)
  #:export (env-ref require-env load-dotenv!))

;; Return the variable's value, or `default` (or #f) when unset/empty.
(define* (env-ref name #:optional (default #f))
  (let ((v (getenv name)))
    (if (and v (not (string=? v ""))) v default)))

;; Like env-ref but errors when the variable is missing — for secrets.
(define (require-env name)
  (or (env-ref name)
      (error "cold-call-agent: missing required environment variable" name)))

;; Populate the environment from a KEY=VALUE file (e.g. env/.env), skipping
;; blanks, comments, and any key already set. Returns the number applied.
(define (load-dotenv! path)
  (if (not (file-exists? path))
      0
      (call-with-input-file path
        (lambda (port)
          (let loop ((n 0))
            (let ((line (read-line port)))
              (if (eof-object? line)
                  n
                  (loop (+ n (apply-dotenv-line line))))))))))

(define (apply-dotenv-line line)
  (let ((s (string-trim-both line)))
    (if (or (string=? s "")
            (char=? (string-ref s 0) #\#)
            (not (string-index s #\=)))
        0
        (let* ((i (string-index s #\=))
               (key (string-trim-both (substring s 0 i)))
               (val (unquote-value (string-trim-both (substring s (+ i 1))))))
          (if (and (not (string=? key "")) (not (getenv key)))
              (begin (setenv key val) 1)
              0)))))

(define (unquote-value v)
  (let ((n (string-length v)))
    (if (and (>= n 2)
             (or (and (char=? (string-ref v 0) #\") (char=? (string-ref v (- n 1)) #\"))
                 (and (char=? (string-ref v 0) #\') (char=? (string-ref v (- n 1)) #\'))))
        (substring v 1 (- n 1))
        v)))
