;;; (voxkit markers) — emotion-marker handling.
;;;
;;; Fish.audio takes inline bracket markers like "[happy]" / "[whispering]" in
;;; the text stream. The LLM emits them; the Fish adapter passes them through
;;; verbatim, but the UI transcript and any non-marker TTS adapter must strip
;;; them. This module is the single place that knows the marker syntax.
;;;
;;; Pure R7RS.

(define-library (voxkit markers)
  (export strip-markers has-markers? passthrough-markers)
  (import (scheme base))
  (begin

    ;; Marker-aware TTS (Fish) leaves the text untouched.
    (define (passthrough-markers text) text)

    (define (has-markers? text)
      (let loop ((chars (string->list text)))
        (cond ((null? chars) #f)
              ((char=? (car chars) #\[) #t)
              (else (loop (cdr chars))))))

    ;; Remove every "[...]" span, then collapse the whitespace the removal
    ;; leaves behind and trim the ends. A removed marker becomes a space so
    ;; words the model jammed against a tag ("Sherman[pause]Did") don't fuse;
    ;; collapse-spaces then dedupes and trims.
    (define (strip-markers text)
      (let loop ((chars (string->list text)) (in-marker? #f) (acc '()))
        (cond
         ((null? chars) (collapse-spaces acc))
         ((char=? (car chars) #\[) (loop (cdr chars) #t acc))
         ((char=? (car chars) #\]) (loop (cdr chars) #f (cons #\space acc)))
         (in-marker? (loop (cdr chars) #t acc))
         (else (loop (cdr chars) #f (cons (car chars) acc))))))

    ;; chars is a reversed list; return a trimmed, single-spaced string.
    (define (collapse-spaces rev-chars)
      (let loop ((chars (reverse rev-chars)) (prev-space? #t) (acc '()))
        (cond
         ((null? chars) (list->string (reverse (drop-trailing-space acc))))
         ((space? (car chars))
          (if prev-space?
              (loop (cdr chars) #t acc)
              (loop (cdr chars) #t (cons #\space acc))))
         (else (loop (cdr chars) #f (cons (car chars) acc))))))

    (define (space? c) (or (char=? c #\space) (char=? c #\newline)
                           (char=? c #\tab) (char=? c #\return)))

    (define (drop-trailing-space rev-acc)
      (if (and (pair? rev-acc) (char=? (car rev-acc) #\space))
          (cdr rev-acc)
          rev-acc))))
