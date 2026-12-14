;;; (voxkit guile msgpack) — a minimal MessagePack codec.
;;;
;;; Fish.audio's realtime WebSocket speaks MessagePack and Guix has no msgpack
;;; package, so we hand-roll the subset we need: nil, bool, int, float64, str,
;;; bin, array, map. One MessagePack object per binary WS frame.
;;;
;;; Scheme <-> MessagePack mapping (matches the guile-json bridge conventions):
;;;   map    <-> alist whose entries are (string|symbol . value)  [objects]
;;;   array  <-> vector                                            [arrays]
;;;   str    <-> string        bin <-> bytevector
;;;   int    <-> integer       float64 <-> inexact real
;;;   nil    <-> 'null         bool <-> #t/#f

(define-module (voxkit guile msgpack)
  #:use-module (rnrs bytevectors)
  #:use-module (rnrs io ports)
  #:use-module (srfi srfi-1)
  #:export (msgpack-encode msgpack-decode))

;; --- encode ---------------------------------------------------------------
(define (msgpack-encode x)
  (call-with-values open-bytevector-output-port
    (lambda (port extract) (mp-write x port) (extract))))

(define (mp-write x port)
  (cond
   ((eq? x 'null) (put-u8 port #xc0))
   ((boolean? x) (put-u8 port (if x #xc3 #xc2)))
   ((and (integer? x) (exact? x)) (write-int x port))
   ((real? x) (put-u8 port #xcb) (put-be-double port (exact->inexact x)))
   ((string? x) (write-str x port))
   ((bytevector? x) (write-bin x port))
   ((vector? x) (write-array (vector->list x) port))
   ((mp-map? x) (write-map x port))
   ((null? x) (write-array '() port))
   ((pair? x) (write-array x port))
   (else (error "msgpack: cannot encode" x))))

(define (mp-map? x)
  (and (pair? x) (list? x)
       (every (lambda (e) (and (pair? e) (or (string? (car e)) (symbol? (car e))))) x)))

(define (put-be port n size)
  (let ((bv (make-bytevector size 0)))
    (case size
      ((1) (bytevector-u8-set! bv 0 n))
      ((2) (bytevector-u16-set! bv 0 n (endianness big)))
      ((4) (bytevector-u32-set! bv 0 n (endianness big)))
      ((8) (bytevector-u64-set! bv 0 n (endianness big))))
    (put-bytevector port bv)))

(define (put-be-double port x)
  (let ((bv (make-bytevector 8 0)))
    (bytevector-ieee-double-set! bv 0 x (endianness big))
    (put-bytevector port bv)))

(define (write-int n port)
  (cond
   ((and (>= n 0) (<= n 127)) (put-u8 port n))
   ((and (< n 0) (>= n -32)) (put-u8 port (+ 256 n)))
   ((and (>= n 0) (<= n #xff)) (put-u8 port #xcc) (put-be port n 1))
   ((and (>= n 0) (<= n #xffff)) (put-u8 port #xcd) (put-be port n 2))
   ((and (>= n 0) (<= n #xffffffff)) (put-u8 port #xce) (put-be port n 4))
   ((>= n 0) (put-u8 port #xcf) (put-be port n 8))
   ((>= n -128) (put-u8 port #xd0) (put-be port (+ n 256) 1))
   ((>= n -32768) (put-u8 port #xd1) (put-be port (+ n 65536) 2))
   ((>= n -2147483648) (put-u8 port #xd2) (put-be port (+ n 4294967296) 4))
   (else (put-u8 port #xd3) (put-be port (+ n 18446744073709551616) 8))))

(define (write-str s port)
  (let* ((bv (string->utf8 s)) (len (bytevector-length bv)))
    (cond ((<= len 31) (put-u8 port (+ #xa0 len)))
          ((<= len #xff) (put-u8 port #xd9) (put-be port len 1))
          ((<= len #xffff) (put-u8 port #xda) (put-be port len 2))
          (else (put-u8 port #xdb) (put-be port len 4)))
    (put-bytevector port bv)))

(define (write-bin bv port)
  (let ((len (bytevector-length bv)))
    (cond ((<= len #xff) (put-u8 port #xc4) (put-be port len 1))
          ((<= len #xffff) (put-u8 port #xc5) (put-be port len 2))
          (else (put-u8 port #xc6) (put-be port len 4)))
    (put-bytevector port bv)))

(define (write-array lst port)
  (let ((len (length lst)))
    (cond ((<= len 15) (put-u8 port (+ #x90 len)))
          ((<= len #xffff) (put-u8 port #xdc) (put-be port len 2))
          (else (put-u8 port #xdd) (put-be port len 4)))
    (for-each (lambda (e) (mp-write e port)) lst)))

(define (write-map alist port)
  (let ((len (length alist)))
    (cond ((<= len 15) (put-u8 port (+ #x80 len)))
          ((<= len #xffff) (put-u8 port #xde) (put-be port len 2))
          (else (put-u8 port #xdf) (put-be port len 4)))
    (for-each (lambda (e)
                (mp-write (key->string (car e)) port)
                (mp-write (cdr e) port))
              alist)))

(define (key->string k) (if (symbol? k) (symbol->string k) k))

;; --- decode ---------------------------------------------------------------
(define (msgpack-decode bv)
  (call-with-values (lambda () (mp-read bv 0)) (lambda (v i) v)))

;; returns (values value next-index)
(define (mp-read bv i)
  (let ((b (bytevector-u8-ref bv i)))
    (cond
     ((< b #x80) (values b (+ i 1)))                         ; positive fixint
     ((< b #x90) (read-map bv (+ i 1) (- b #x80)))           ; fixmap
     ((< b #xa0) (read-array bv (+ i 1) (- b #x90)))         ; fixarray
     ((< b #xc0) (read-str bv (+ i 1) (- b #xa0)))           ; fixstr
     ((= b #xc0) (values 'null (+ i 1)))
     ((= b #xc2) (values #f (+ i 1)))
     ((= b #xc3) (values #t (+ i 1)))
     ((= b #xc4) (read-bin bv (+ i 1) 1))
     ((= b #xc5) (read-bin bv (+ i 1) 2))
     ((= b #xc6) (read-bin bv (+ i 1) 4))
     ((= b #xcb) (values (bytevector-ieee-double-ref bv (+ i 1) (endianness big)) (+ i 9)))
     ((= b #xcc) (read-uint bv (+ i 1) 1))
     ((= b #xcd) (read-uint bv (+ i 1) 2))
     ((= b #xce) (read-uint bv (+ i 1) 4))
     ((= b #xcf) (read-uint bv (+ i 1) 8))
     ((= b #xd0) (read-sint bv (+ i 1) 1))
     ((= b #xd1) (read-sint bv (+ i 1) 2))
     ((= b #xd2) (read-sint bv (+ i 1) 4))
     ((= b #xd3) (read-sint bv (+ i 1) 8))
     ((= b #xd9) (read-str-len bv (+ i 1) 1))
     ((= b #xda) (read-str-len bv (+ i 1) 2))
     ((= b #xdb) (read-str-len bv (+ i 1) 4))
     ((= b #xdc) (read-array-len bv (+ i 1) 2))
     ((= b #xdd) (read-array-len bv (+ i 1) 4))
     ((= b #xde) (read-map-len bv (+ i 1) 2))
     ((= b #xdf) (read-map-len bv (+ i 1) 4))
     ((>= b #xe0) (values (- b 256) (+ i 1)))                ; negative fixint
     (else (error "msgpack: unsupported byte" b)))))

(define (read-uint bv i size)
  (values (case size
            ((1) (bytevector-u8-ref bv i))
            ((2) (bytevector-u16-ref bv i (endianness big)))
            ((4) (bytevector-u32-ref bv i (endianness big)))
            ((8) (bytevector-u64-ref bv i (endianness big))))
          (+ i size)))

(define (read-sint bv i size)
  (values (case size
            ((1) (bytevector-s8-ref bv i))
            ((2) (bytevector-s16-ref bv i (endianness big)))
            ((4) (bytevector-s32-ref bv i (endianness big)))
            ((8) (bytevector-s64-ref bv i (endianness big))))
          (+ i size)))

(define (read-str bv i len)
  (values (utf8->string (subbv bv i len)) (+ i len)))
(define (read-str-len bv i size)
  (call-with-values (lambda () (read-uint bv i size))
    (lambda (len j) (read-str bv j len))))

(define (read-bin bv i size)
  (call-with-values (lambda () (read-uint bv i size))
    (lambda (len j) (values (subbv bv j len) (+ j len)))))

(define (read-array bv i n)
  (let loop ((k 0) (i i) (acc '()))
    (if (= k n)
        (values (list->vector (reverse acc)) i)
        (call-with-values (lambda () (mp-read bv i))
          (lambda (v j) (loop (+ k 1) j (cons v acc)))))))
(define (read-array-len bv i size)
  (call-with-values (lambda () (read-uint bv i size))
    (lambda (n j) (read-array bv j n))))

(define (read-map bv i n)
  (let loop ((k 0) (i i) (acc '()))
    (if (= k n)
        (values (reverse acc) i)
        (call-with-values (lambda () (mp-read bv i))
          (lambda (key j)
            (call-with-values (lambda () (mp-read bv j))
              (lambda (val m) (loop (+ k 1) m (cons (cons key val) acc)))))))))
(define (read-map-len bv i size)
  (call-with-values (lambda () (read-uint bv i size))
    (lambda (n j) (read-map bv j n))))

(define (subbv bv i len)
  (let ((out (make-bytevector len)))
    (bytevector-copy! bv i out 0 len)
    out))
