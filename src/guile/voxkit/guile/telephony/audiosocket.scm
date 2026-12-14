;;; (voxkit guile telephony audiosocket) — policy-free AudioSocket framing.
;;;
;;; An AudioSocket frame is a one-byte type, a two-byte unsigned big-endian
;;; payload length, and that many payload bytes.  This module handles only the
;;; wire format and structural validation; call lifecycle and media policy live
;;; elsewhere.

(define-module (voxkit guile telephony audiosocket)
  #:use-module (rnrs bytevectors)
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-9)
  #:export (make-audiosocket-frame
            audiosocket-frame?
            audiosocket-frame-type
            audiosocket-frame-payload
            read-audiosocket-frame
            write-audiosocket-frame
            make-terminate-frame
            make-uuid-frame
            make-dtmf-frame
            make-pcm-frame
            make-error-frame
            audiosocket-frame-uuid
            audiosocket-frame-dtmf
            audiosocket-frame-sample-rate
            audiosocket-type->sample-rate
            audiosocket-sample-rate->type
            uuid-string->bytevector
            uuid-bytevector->string))

(define-record-type <audiosocket-frame>
  (%make-audiosocket-frame type payload)
  audiosocket-frame?
  (type audiosocket-frame-type)
  (payload audiosocket-frame-payload))

(define pcm-type-rates
  '((#x10 . 8000)
    (#x11 . 12000)
    (#x12 . 16000)
    (#x13 . 24000)
    (#x14 . 32000)
    (#x15 . 44100)
    (#x16 . 48000)
    (#x17 . 96000)
    (#x18 . 192000)))

(define (audiosocket-type->sample-rate type)
  (let ((entry (assv type pcm-type-rates)))
    (and entry (cdr entry))))

(define (audiosocket-sample-rate->type sample-rate)
  (let loop ((mappings pcm-type-rates))
    (cond
     ((null? mappings) #f)
     ((= sample-rate (cdar mappings)) (caar mappings))
     (else (loop (cdr mappings))))))

(define (supported-type? type)
  (or (= type #x00)
      (= type #x01)
      (= type #x03)
      (= type #xff)
      (if (audiosocket-type->sample-rate type) #t #f)))

(define (validate-frame type payload)
  (unless (and (integer? type) (exact? type) (<= 0 type #xff))
    (error "AudioSocket frame type must be one byte" type))
  (unless (supported-type? type)
    (error "unsupported AudioSocket frame type" type))
  (unless (bytevector? payload)
    (error "AudioSocket payload must be a bytevector" payload))
  (let ((length (bytevector-length payload)))
    (when (> length #xffff)
      (error "AudioSocket payload exceeds unsigned 16-bit length" length))
    (case type
      ((#x00)
       (unless (zero? length)
         (error "AudioSocket terminate payload must be empty" length)))
      ((#x01)
       (unless (= length 16)
         (error "AudioSocket UUID payload must be 16 bytes" length)))
      ((#x03)
       (unless (= length 1)
         (error "AudioSocket DTMF payload must be one byte" length))))))

(define (make-audiosocket-frame type payload)
  (validate-frame type payload)
  (%make-audiosocket-frame type payload))

(define (make-terminate-frame)
  (make-audiosocket-frame #x00 (make-bytevector 0)))

(define (make-uuid-frame uuid)
  (make-audiosocket-frame
   #x01
   (if (string? uuid) (uuid-string->bytevector uuid) uuid)))

(define (make-dtmf-frame digit)
  (unless (char? digit)
    (error "AudioSocket DTMF digit must be a character" digit))
  (let ((code (char->integer digit)))
    (unless (<= 0 code #x7f)
      (error "AudioSocket DTMF digit must be ASCII" digit))
    (make-audiosocket-frame #x03 (u8-list->bytevector (list code)))))

(define (make-pcm-frame sample-rate payload)
  (let ((type (audiosocket-sample-rate->type sample-rate)))
    (unless type
      (error "unsupported AudioSocket PCM sample rate" sample-rate))
    (make-audiosocket-frame type payload)))

(define (make-error-frame payload)
  (make-audiosocket-frame #xff payload))

(define (audiosocket-frame-uuid frame)
  (unless (= (audiosocket-frame-type frame) #x01)
    (error "not an AudioSocket UUID frame" frame))
  (uuid-bytevector->string (audiosocket-frame-payload frame)))

(define (audiosocket-frame-dtmf frame)
  (unless (= (audiosocket-frame-type frame) #x03)
    (error "not an AudioSocket DTMF frame" frame))
  (integer->char (bytevector-u8-ref (audiosocket-frame-payload frame) 0)))

(define (audiosocket-frame-sample-rate frame)
  (audiosocket-type->sample-rate (audiosocket-frame-type frame)))

;; Return EOF only when no byte of a new header has arrived.  Once a frame has
;; begun, every remaining byte is mandatory.
(define (read-audiosocket-frame port)
  (let ((type (get-u8 port)))
    (if (eof-object? type)
        type
        (begin
          (unless (supported-type? type)
            (error "unsupported AudioSocket frame type" type))
          (let* ((length-bytes (read-exactly port 2 "frame header"))
                 (length (bytevector-u16-ref length-bytes 0 (endianness big)))
                 (payload (read-exactly port length "frame payload")))
            (make-audiosocket-frame type payload))))))

(define (read-exactly port length description)
  (let ((out (make-bytevector length)))
    (let loop ((offset 0))
      (if (= offset length)
          out
          (let ((count (get-bytevector-n! port out offset (- length offset))))
            (cond
             ((eof-object? count)
              (error "early EOF in AudioSocket" description offset length))
             ((zero? count)
              (error "early EOF in AudioSocket" description offset length))
             (else (loop (+ offset count)))))))))

(define (write-audiosocket-frame port frame)
  (unless (audiosocket-frame? frame)
    (error "expected an AudioSocket frame" frame))
  (let* ((type (audiosocket-frame-type frame))
         (payload (audiosocket-frame-payload frame))
         (length (bytevector-length payload))
         (wire (make-bytevector (+ 3 length))))
    (validate-frame type payload)
    (bytevector-u8-set! wire 0 type)
    (bytevector-u16-set! wire 1 length (endianness big))
    (bytevector-copy! payload 0 wire 3 length)
    ;; Asterisk's channel driver reads from a nonblocking socket.  Commit the
    ;; complete frame in one port write so it cannot observe a header before
    ;; the corresponding payload has been submitted to the transport.
    (put-bytevector port wire)))

(define (hex-value character)
  (cond
   ((and (char>=? character #\0) (char<=? character #\9))
    (- (char->integer character) (char->integer #\0)))
   ((and (char>=? character #\a) (char<=? character #\f))
    (+ 10 (- (char->integer character) (char->integer #\a))))
   ((and (char>=? character #\A) (char<=? character #\F))
    (+ 10 (- (char->integer character) (char->integer #\A))))
   (else (error "invalid hexadecimal UUID character" character))))

(define (valid-uuid-shape? uuid)
  (and (= (string-length uuid) 36)
       (char=? (string-ref uuid 8) #\-)
       (char=? (string-ref uuid 13) #\-)
       (char=? (string-ref uuid 18) #\-)
       (char=? (string-ref uuid 23) #\-)))

(define (uuid-string->bytevector uuid)
  (unless (and (string? uuid) (valid-uuid-shape? uuid))
    (error "UUID must use canonical 8-4-4-4-12 form" uuid))
  (let ((out (make-bytevector 16)))
    (let loop ((source 0) (target 0))
      (if (= target 16)
          out
          (let* ((source (if (memv source '(8 13 18 23)) (+ source 1) source))
                 (high (hex-value (string-ref uuid source)))
                 (low (hex-value (string-ref uuid (+ source 1)))))
            (bytevector-u8-set! out target (+ (* high 16) low))
            (loop (+ source 2) (+ target 1)))))))

(define hex-digits "0123456789abcdef")

(define (byte->hex-characters byte)
  (list (string-ref hex-digits (quotient byte 16))
        (string-ref hex-digits (modulo byte 16))))

(define (uuid-bytevector->string bytes)
  (unless (and (bytevector? bytes) (= (bytevector-length bytes) 16))
    (error "UUID payload must contain 16 bytes" bytes))
  (let loop ((index 0) (characters '()))
    (if (= index 16)
        (list->string (reverse characters))
        (let* ((characters
                (if (memv index '(4 6 8 10))
                    (cons #\- characters)
                    characters))
               (hex (byte->hex-characters (bytevector-u8-ref bytes index))))
          ;; Characters are accumulated in reverse order.
          (loop (+ index 1)
                (cons (cadr hex) (cons (car hex) characters)))))))
