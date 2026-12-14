;;; (voxkit guile telephony call-journal) — private call metadata and suppression.
;;;
;;; The suppression store contains only keyed HMAC-SHA256 identifiers and last
;;; four digits.  Per-call JSONL contains no raw audio and never receives the
;;; full destination number through this API.  This module emits no operational
;;; log messages.

(define-module (voxkit guile telephony call-journal)
  #:use-module (voxkit telephony lead)
  #:use-module (voxkit guile json)
  #:use-module (gnutls)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-9)
  #:export (make-call-journal call-journal?
            call-journal-suppression-path
            call-journal-call-path
            journal-suppressed?
            journal-suppress!
            journal-start-call!
            journal-append-state!
            journal-append-timing!
            journal-append-tool-result!
            journal-append-transcript!
            journal-finish-call!
            journal-prune-transcripts!))

(define-record-type <call-journal>
  (%make-call-journal root calls-directory suppression-path token-procedure
                      retention-days mutex)
  call-journal?
  (root journal-root)
  (calls-directory journal-calls-directory)
  (suppression-path call-journal-suppression-path)
  ;; A closure captures the key so Guile's default record printer/backtraces
  ;; cannot render secret key bytes as a public record field.
  (token-procedure journal-token-procedure)
  (retention-days journal-retention-days)
  (mutex journal-mutex))

(define (with-journal-lock journal procedure)
  (lock-mutex (journal-mutex journal))
  (dynamic-wind
    (lambda () #f)
    procedure
    (lambda () (unlock-mutex (journal-mutex journal)))))

(define (ensure-directory! path)
  (unless (file-exists? path)
    (mkdir path #o700))
  (unless (eq? 'directory (stat:type (lstat path)))
    (error "journal path must be a real directory" path))
  (chmod path #o700))

(define (key->bytevector key)
  (cond
   ((bytevector? key) key)
   ((string? key) (string->utf8 key))
   (else (error "suppression HMAC key must be a string or bytevector"))))

(define (copy-secret-key key)
  (let* ((source (key->bytevector key))
         (copy (make-bytevector (bytevector-length source))))
    (bytevector-copy! source 0 copy 0 (bytevector-length source))
    copy))

(define* (make-call-journal root key #:key (retention-days 30))
  (unless (and (string? root) (> (string-length root) 0))
    (error "call journal requires a state directory" root))
  (let ((key (copy-secret-key key)))
    (when (< (bytevector-length key) 32)
      (error "suppression HMAC key must contain at least 32 bytes"))
    (unless (and (integer? retention-days)
                 (exact? retention-days)
                 (> retention-days 0))
      (error "transcript retention must be a positive day count"
             retention-days))
    (ensure-directory! root)
    (let ((calls-directory (string-append root "/calls")))
      (ensure-directory! calls-directory)
      (%make-call-journal
       root calls-directory (string-append root "/suppression.jsonl")
       (lambda (normalized-number)
         (bytevector->hex
          (hmac-direct mac/sha256 key (string->utf8 normalized-number))))
       retention-days (make-mutex)))))

(define (valid-call-id? call-id)
  (and (string? call-id)
       (<= 1 (string-length call-id) 64)
       (let loop ((characters (string->list call-id)))
         (or (null? characters)
             (and (or (char-alphabetic? (car characters))
                      (char-numeric? (car characters))
                      (char=? (car characters) #\-))
                  (loop (cdr characters)))))))

(define (call-journal-call-path journal call-id)
  (unless (call-journal? journal) (error "expected call journal"))
  (unless (valid-call-id? call-id)
    (error "call id must contain only letters, digits, and hyphens" call-id))
  (string-append (journal-calls-directory journal) "/" call-id ".jsonl"))

(define (validate-timestamp timestamp)
  (unless (and (integer? timestamp) (exact? timestamp) (>= timestamp 0))
    (error "journal timestamp must be a nonnegative exact integer" timestamp)))

(define (safe-text label value maximum)
  (unless (string? value) (error "journal text must be a string" label value))
  (when (> (string-length value) maximum)
    (error "journal text exceeds limit" label maximum))
  (when (let loop ((characters (string->list value)))
          (and (pair? characters)
               (let ((code (char->integer (car characters))))
                 (or (and (or (< code 32) (= code 127))
                          (not (char-whitespace? (car characters))))
                     (loop (cdr characters))))))
    (error "journal text contains an unsafe control character" label))
  value)

(define (name-string label value)
  (safe-text label
             (if (symbol? value) (symbol->string value) value)
             120))

(define (bytevector->hex bytes)
  (define digits "0123456789abcdef")
  (let loop ((index 0) (characters '()))
    (if (= index (bytevector-length bytes))
        (list->string (reverse characters))
        (let ((byte (bytevector-u8-ref bytes index)))
          (loop (+ index 1)
                (cons (string-ref digits (modulo byte 16))
                      (cons (string-ref digits (quotient byte 16))
                            characters)))))))

(define (suppression-token journal normalized-number)
  ((journal-token-procedure journal) normalized-number))

(define (normalize-destination number)
  (let ((normalized (normalize-nanp-number number)))
    (unless normalized
      (error "suppression requires a valid non-prohibited NANP destination"
             (nanp-validation-error number)))
    normalized))

(define (secure-append-unlocked! path object)
  (let ((port #f))
    (dynamic-wind
      (lambda ()
        (set! port
              (open path
                    (logior O_WRONLY O_CREAT O_APPEND O_CLOEXEC O_NOFOLLOW)
                    #o600))
        (chmod path #o600))
      (lambda ()
        (display (encode-json object) port)
        (newline port)
        (force-output port)
        (fsync (fileno port)))
      (lambda ()
        (when port
          (catch #t (lambda () (close-port port)) (lambda _ #f)))))))

(define (ensure-private-regular-file! path)
  (unless (eq? 'regular (stat:type (lstat path)))
    (error "journal data path must be a regular file"))
  (chmod path #o600))

(define (suppressed-unlocked? journal token)
  (let ((path (call-journal-suppression-path journal)))
    (if (not (file-exists? path))
        #f
        (begin
          (ensure-private-regular-file! path)
          (let ((port
                 (open path (logior O_RDONLY O_CLOEXEC O_NOFOLLOW))))
            (dynamic-wind
              (lambda () #f)
              (lambda ()
                (let loop ()
                  (let ((line (read-line port)))
                    (cond
                     ((eof-object? line) #f)
                     ((string=? line "") (loop))
                     (else
                      (let* ((entry (decode-json line))
                             (stored (jref entry "hmac_sha256")))
                        (unless (and (string? stored)
                                     (= (string-length stored) 64))
                          (error "malformed suppression entry"))
                        (if (string=? stored token)
                            #t
                            (loop))))))))
              (lambda () (close-port port))))))))

(define (journal-suppressed? journal number)
  (let* ((normalized (normalize-destination number))
         (token (suppression-token journal normalized)))
    (with-journal-lock
     journal
     (lambda () (suppressed-unlocked? journal token)))))

(define allowed-suppression-reasons '(opt-out operator policy))

(define (journal-suppress! journal number reason timestamp)
  (validate-timestamp timestamp)
  (unless (memq reason allowed-suppression-reasons)
    (error "unsupported suppression reason" reason))
  (let* ((normalized (normalize-destination number))
         (token (suppression-token journal normalized))
         (last-four (substring normalized 6 10)))
    (with-journal-lock
     journal
     (lambda ()
       (unless (suppressed-unlocked? journal token)
         (secure-append-unlocked!
          (call-journal-suppression-path journal)
          `((timestamp . ,timestamp)
            (hmac_sha256 . ,token)
            (last_four . ,last-four)
            (reason . ,(symbol->string reason))))))))
  #t)

(define (append-call-event! journal call-id entry require-existing?)
  (let ((path (call-journal-call-path journal call-id)))
    (with-journal-lock
     journal
     (lambda ()
       (if require-existing?
           (unless (file-exists? path)
             (error "call journal has not been started" call-id))
           (when (file-exists? path)
             (error "call journal already exists" call-id)))
       (secure-append-unlocked! path entry)))))

(define (journal-start-call! journal call-id lead timestamp)
  (validate-timestamp timestamp)
  (unless (lead? lead) (error "call start requires a validated lead" lead))
  (append-call-event!
   journal call-id
   `((kind . "call-start")
     (timestamp . ,timestamp)
     (call_id . ,call-id)
     (destination . ,(lead-redacted-number lead))
     (destination_last_four . ,(lead-last-four lead))
     (person . ,(lead-person lead))
     (company . ,(lead-company lead))
     (outreach_reason . ,(lead-outreach-reason lead))
     (meeting_objective . ,(lead-meeting-objective lead))
     (timezone . ,(lead-timezone lead)))
   #f))

(define (journal-append-state! journal call-id timestamp state)
  (validate-timestamp timestamp)
  (append-call-event!
   journal call-id
   `((kind . "state")
     (timestamp . ,timestamp)
     (state . ,(name-string 'state state)))
   #t))

(define (journal-append-timing! journal call-id timestamp metric milliseconds)
  (validate-timestamp timestamp)
  (unless (and (number? milliseconds) (>= milliseconds 0))
    (error "timing must be nonnegative" milliseconds))
  (append-call-event!
   journal call-id
   `((kind . "timing")
     (timestamp . ,timestamp)
     (metric . ,(name-string 'metric metric))
     (milliseconds . ,milliseconds))
   #t))

(define (journal-append-tool-result! journal call-id timestamp tool status summary)
  (validate-timestamp timestamp)
  (append-call-event!
   journal call-id
   `((kind . "tool-result")
     (timestamp . ,timestamp)
     (tool . ,(name-string 'tool tool))
     (status . ,(name-string 'status status))
     (summary . ,(safe-text 'summary summary 2000)))
   #t))

(define (journal-append-transcript! journal call-id timestamp speaker text)
  (validate-timestamp timestamp)
  (unless (memq speaker '(caller agent))
    (error "transcript speaker must be caller or agent" speaker))
  (append-call-event!
   journal call-id
   `((kind . "transcript")
     (timestamp . ,timestamp)
     (speaker . ,(symbol->string speaker))
     (text . ,(safe-text 'transcript text 20000)))
   #t))

(define (journal-finish-call! journal call-id timestamp outcome)
  (validate-timestamp timestamp)
  (append-call-event!
   journal call-id
   `((kind . "call-finish")
     (timestamp . ,timestamp)
     (outcome . ,(name-string 'outcome outcome)))
   #t))

(define (jsonl-name? name)
  (and (> (string-length name) 6)
       (string=? ".jsonl"
                 (substring name (- (string-length name) 6)
                            (string-length name)))))

(define (journal-prune-transcripts! journal now)
  (validate-timestamp now)
  (let ((cutoff (- now (* (journal-retention-days journal) 86400))))
    (with-journal-lock
     journal
     (lambda ()
       (let loop ((names (scandir (journal-calls-directory journal)))
                  (removed 0))
         (if (null? names)
             removed
             (let* ((name (car names))
                    (path (string-append (journal-calls-directory journal)
                                         "/" name)))
               (if (and (jsonl-name? name)
                        (file-exists? path)
                        (eq? 'regular (stat:type (lstat path)))
                        (< (stat:mtime (stat path)) cutoff))
                   (begin (delete-file path)
                          (loop (cdr names) (+ removed 1)))
                   (loop (cdr names) removed)))))))))
