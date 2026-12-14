;;; (voxkit guile providers cerebras) — streaming LLM adapter.
;;;
;;; Cerebras is OpenAI-compatible: POST /chat/completions with stream:true and
;;; read Server-Sent Events. This adapter turns that stream into three
;;; callbacks the session will translate into core events:
;;;   on-delta      : text token of assistant speech
;;;   on-tool-call  : (id name arguments-alist) once a tool call is complete
;;;   on-done       : 'done | 'eof — the response finished
;;;
;;; Guile's typed `authorization` header cannot emit a Bearer token68, so we
;;; re-declare it as an opaque pass-through header once at load time.

(define-module (voxkit guile providers cerebras)
  #:use-module (web client)
  #:use-module (web http)
  #:use-module (web response)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 receive)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 atomic)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (voxkit guile json)
  #:use-module (voxkit guile config)
  #:export (cerebras-stream))

(declare-opaque-header! "Authorization")

;; --- Reused keep-alive connection, nesting-safe ---------------------------
;; One idle TLS socket to Cerebras is reused across sequential turns to skip the
;; per-call handshake. But the tool loop nests LLM calls *inside* the streaming
;; read of the parent call (the core fires the next call-llm from on-done), and a
;; concurrent thread (startup warm-up) can also call in. A single shared socket
;; can't serve those safely — a nested request injected mid-response corrupts it.
;; So a busy flag guards it: the first caller claims the shared socket; any
;; nested or concurrent caller transparently uses a private one-shot socket.
;; Sequential turns — the common case — reuse; the socket is kept only after a
;; response drains fully to EOF, and dropped on any error/barge/stale connection.
(define %conn (make-atomic-box #f))     ; idle reusable socket (or #f)
(define %busy (make-atomic-box #f))     ; #t while someone owns %conn

(define (ensure-shared! url)
  (or (atomic-box-ref %conn)
      (let ((s (open-socket-for-uri url))) (atomic-box-set! %conn s) s)))

(define (drop-shared!)
  (let ((s (atomic-box-swap! %conn #f)))
    (when s (false-if-exception (close-port s)))))

(define (backoff! attempt)
  (format (current-error-port)
          "[cerebras] 429 rate-limited — backoff ~ams (attempt ~a)~%"
          (* attempt 400) attempt)
  (usleep (* attempt 400000)))          ; 400ms, 800ms, 1200ms

;; One streaming POST on SOCK -> 'ok | 'rate-limited | (http-error code text).
;; Throws 'barged straight through; other IO errors propagate to the caller.
(define (attempt-request sock url body headers on-delta on-tool-call on-done)
  (receive (resp port)
      (http-post url #:port sock #:keep-alive? #t #:streaming? #t
                 #:body body #:headers headers)
    (let ((code (response-code resp)))
      (cond
       ((= code 200)
        (set-port-encoding! port "UTF-8")
        (read-sse port on-delta on-tool-call on-done)   ; drains to EOF
        'ok)
       ((= code 429) 'rate-limited)
       (else (list 'http-error code (get-string-all port)))))))

(define* (cerebras-stream cfg messages tools
                          #:key (on-delta (lambda (t) #f))
                                (on-tool-call (lambda (id name args) #f))
                                (on-done (lambda (reason) #f)))
  (let ((url (string-append (cerebras-base-url cfg) "/chat/completions"))
        (body (encode-json
               (append (list (cons "model" (cerebras-model cfg))
                             (cons "messages" messages)
                             (cons "stream" #t))
                       (let ((effort (cerebras-reasoning-effort cfg)))
                         (if (and (string? effort) (> (string-length effort) 0))
                             (list (cons "reasoning_effort" effort))
                             '()))
                       (if (null? tools) '()
                           (list (cons "tools" tools) (cons "tool_choice" "auto"))))))
        (headers `((content-type . (application/json))
                   (authorization . ,(string-append "Bearer " (cerebras-api-key cfg))))))
    (if (eq? (atomic-box-compare-and-swap! %busy #f #t) #f)
        ;; We own the shared connection: reuse it, reconnecting on failure.
        (dynamic-wind
          (lambda () #f)
          (lambda () (run-shared url body headers on-delta on-tool-call on-done))
          (lambda () (atomic-box-set! %busy #f)))
        ;; Shared socket in use (nested tool-loop call or concurrent thread):
        ;; a private one-shot socket, so the shared one is never corrupted.
        (run-private url body headers on-delta on-tool-call on-done))))

(define (run-shared url body headers od otc odone)
  (let retry ((attempt 1))
    (let ((outcome
           (catch #t
             (lambda () (attempt-request (ensure-shared! url) url body headers od otc odone))
             (lambda (key . args)
               (drop-shared!)             ; socket now mid-response; discard it
               (if (eq? key 'barged) (apply throw key args))
               (list 'io key)))))
      (cond
       ((eq? outcome 'ok) #t)             ; socket kept for the next turn
       ((eq? outcome 'rate-limited)
        (drop-shared!)
        (if (< attempt 4) (begin (backoff! attempt) (retry (+ attempt 1)))
            (error "cerebras: rate limited after retries")))
       ((and (pair? outcome) (eq? (car outcome) 'http-error))
        (drop-shared!)
        (error "cerebras: HTTP error" (cadr outcome) (caddr outcome)))
       (else                              ; io error: reconnect and retry
        (if (< attempt 3) (retry (+ attempt 1)) (error "cerebras: request failed")))))))

(define (run-private url body headers od otc odone)
  (let retry ((attempt 1))
    (let* ((sock (open-socket-for-uri url))
           (outcome
            (catch #t
              (lambda () (attempt-request sock url body headers od otc odone))
              (lambda (key . args)
                (false-if-exception (close-port sock))
                (if (eq? key 'barged) (apply throw key args))
                (list 'io key)))))
      (false-if-exception (close-port sock))   ; one-shot: always closed
      (cond
       ((eq? outcome 'ok) #t)
       ((eq? outcome 'rate-limited)
        (if (< attempt 4) (begin (backoff! attempt) (retry (+ attempt 1)))
            (error "cerebras: rate limited after retries")))
       ((and (pair? outcome) (eq? (car outcome) 'http-error))
        (error "cerebras: HTTP error" (cadr outcome) (caddr outcome)))
       (else
        (if (< attempt 3) (retry (+ attempt 1)) (error "cerebras: request failed")))))))

;; --- SSE loop -------------------------------------------------------------
;; `acc` maps a tool-call index -> (list id name args-string), built up across
;; chunks, then flushed as complete tool calls when the stream ends.
;; Reads the whole SSE body to EOF — important for keep-alive: we must consume
;; the entire chunked response (past [DONE]) so the socket is positioned for the
;; next request. `on-done` fires exactly once, at [DONE] or EOF.
(define (read-sse port on-delta on-tool-call on-done)
  (let loop ((acc '()) (done? #f))
    (let ((line (read-line port)))
      (cond
       ((eof-object? line)
        (unless done? (flush-tools acc on-tool-call) (on-done 'eof)))
       ((string-prefix? "data:" line)
        (let ((payload (string-trim (substring line 5))))
          (if (string=? payload "[DONE]")
              (begin
                (unless done? (flush-tools acc on-tool-call) (on-done 'done))
                (loop acc #t))                  ; keep draining to EOF
              (loop (process-chunk (decode-json payload) acc on-delta) done?))))
       (else (loop acc done?))))))              ; comments / blank lines

(define (process-chunk chunk acc on-delta)
  (let* ((choices (jarray->list (jref chunk "choices")))
         (choice (and (pair? choices) (car choices)))
         (delta (and choice (jref choice "delta"))))
    (if (not delta)
        acc
        (let ((content (jref delta "content"))
              (tool-calls (jref delta "tool_calls")))
          (when (and content (string? content) (not (string=? content "")))
            (on-delta content))
          (if tool-calls
              (fold merge-tool-call acc (jarray->list tool-calls))
              acc)))))

;; Merge one streamed tool-call fragment into the accumulator.
(define (merge-tool-call tc acc)
  (let* ((index (or (jref tc "index") 0))
         (fn (jref tc "function"))
         (id (jref tc "id"))
         (name (and fn (jref fn "name")))
         (arg-frag (and fn (jref fn "arguments")))
         (prev (assv-ref acc index)))
    (assv-set acc index
              (list (or id (list-ref/def prev 0 #f))
                    (or name (list-ref/def prev 1 #f))
                    (string-append (list-ref/def prev 2 "") (or arg-frag ""))))))

(define (flush-tools acc on-tool-call)
  (for-each
   (lambda (entry)
     (let* ((spec (cdr entry))
            (id (list-ref spec 0))
            (name (list-ref spec 1))
            (args-str (list-ref spec 2))
            ;; Pass arguments as the RAW JSON string. OpenAI/Cerebras require
            ;; function.arguments to be a string, and the core forwards it
            ;; opaquely; the session decodes it just before tool dispatch.
            (args (if (string=? args-str "") "{}" args-str)))
       (when name (on-tool-call id name args))))
   (sort acc (lambda (a b) (< (car a) (car b))))))

;; --- tiny integer-keyed alist helpers ---
(define (assv-ref alist k) (let ((p (assv k alist))) (and p (cdr p))))
(define (assv-set alist k v)
  (cons (cons k v) (filter (lambda (p) (not (eqv? (car p) k))) alist)))
(define (list-ref/def lst i default)
  (if (and lst (> (length lst) i)) (list-ref lst i) default))
