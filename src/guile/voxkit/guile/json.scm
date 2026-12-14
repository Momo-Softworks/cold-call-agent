;;; (voxkit guile json) — bridge between core data and guile-json.
;;;
;;; guile-json renders JSON objects from ALISTS but JSON arrays only from
;;; VECTORS (a plain list is always read as an object). Our portable core uses
;;; lists for arrays, so `->json-ready` converts before encoding:
;;;   object  = alist whose every element is (string|symbol . value)
;;;   array   = any other proper list, and the empty list '()
;;; On decode, guile-json already gives alists for objects and vectors for
;;; arrays; `jref` reads an object field, `jarray->list` unpacks an array.

(define-module (voxkit guile json)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:export (encode-json decode-json ->json-ready jref jarray->list))

(define (encode-json x) (scm->json-string (->json-ready x)))
(define (decode-json str) (json-string->scm str))

(define (json-object? x)
  (and (pair? x) (list? x)
       (every (lambda (e) (and (pair? e) (or (string? (car e)) (symbol? (car e))))) x)))

(define (key->string k) (if (symbol? k) (symbol->string k) k))

(define (->json-ready x)
  (cond ((null? x) #())                        ; empty list -> empty JSON array
        ((vector? x) (list->vector (map ->json-ready (vector->list x))))
        ((json-object? x)
         (map (lambda (e) (cons (key->string (car e)) (->json-ready (cdr e)))) x))
        ((pair? x) (list->vector (map ->json-ready x)))
        (else x)))                             ; strings, numbers, #t/#f, 'null

;; Read a field from a decoded JSON object (alist), #f if absent.
(define (jref obj key) (and (pair? obj) (assoc-ref obj key)))

;; A decoded JSON array is a vector; turn it into a list (or '() if #f/empty).
(define (jarray->list v)
  (cond ((vector? v) (vector->list v))
        ((not v) '())
        (else v)))
