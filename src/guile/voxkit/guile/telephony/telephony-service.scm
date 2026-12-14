;;; (voxkit guile telephony telephony-service) — one-call telephony lifecycle.
;;;
;;; The service is the single owner of call state.  AMI and AudioSocket may
;;; arrive in either order; a conversation starts exactly once after both AMI
;;; answer and UUID-authenticated media are available.  All terminal signals
;;; converge on one asynchronous cleanup path.

(define-module (voxkit guile telephony telephony-service)
  #:use-module (voxkit context)
  #:use-module (voxkit events)
  #:use-module (voxkit agent)
  #:use-module (voxkit agents sam)
  #:use-module (voxkit telephony lead)
  #:use-module (voxkit tools)
  #:use-module (voxkit guile telephony ami)
  #:use-module (voxkit guile telephony audiosocket-media)
  #:use-module (voxkit guile telephony call-journal)
  #:use-module (voxkit guile call-runner)
  #:use-module (voxkit guile json)
  #:use-module (voxkit guile media)
  #:use-module (voxkit guile telephony policy)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:export (make-telephony-service
            telephony-service?
            telephony-service-call!
            telephony-service-status
            telephony-service-cancel!
            telephony-service-attach-audiosocket!
            telephony-service-wait!
            telephony-service-close!
            telephony-service-pending-count
            telephony-service-worker-count))

(define terminal-states '(completed failed))

(define-record-type <call-context>
  (%make-call-context call-id uuid lead state outcome started-ms answered-ms
                      connected-ms ami media runner runner-thread watchdog
                      cleanup-started? media-attaching?)
  call-context?
  (call-id context-call-id)
  (uuid context-uuid)
  (lead context-lead)
  (state context-state set-context-state!)
  (outcome context-outcome set-context-outcome!)
  (started-ms context-started-ms)
  (answered-ms context-answered-ms set-context-answered-ms!)
  (connected-ms context-connected-ms set-context-connected-ms!)
  (ami context-ami set-context-ami!)
  (media context-media set-context-media!)
  (runner context-runner set-context-runner!)
  (runner-thread context-runner-thread set-context-runner-thread!)
  (watchdog context-watchdog set-context-watchdog!)
  (cleanup-started? context-cleanup-started? set-context-cleanup-started?!)
  (media-attaching? context-media-attaching? set-context-media-attaching?!))

(define-record-type <telephony-service>
  (%make-telephony-service policy journal provider-config agent providers ami-factory
                           manual-test-authorizer media-factory runner-factory
                           uuid-generator clock-ms
                           timestamp answer-timeout-ms provider-timeout-ms
                           hard-duration-ms opener mutex changed closed? active
                           pending last-status threads)
  telephony-service?
  (policy service-policy)
  (journal service-journal)
  (provider-config service-provider-config)
  (agent service-agent)
  (providers service-providers)
  (ami-factory service-ami-factory)
  (manual-test-authorizer service-manual-test-authorizer)
  (media-factory service-media-factory)
  (runner-factory service-runner-factory)
  (uuid-generator service-uuid-generator)
  (clock-ms service-clock-ms)
  (timestamp service-timestamp)
  (answer-timeout-ms service-answer-timeout-ms)
  (provider-timeout-ms service-provider-timeout-ms)
  (hard-duration-ms service-hard-duration-ms)
  (opener service-opener)
  (mutex service-mutex)
  (changed service-changed)
  (closed? service-closed? set-service-closed?!)
  (active service-active set-service-active!)
  (pending service-pending set-service-pending!)
  (last-status service-last-status set-service-last-status!)
  (threads service-threads set-service-threads!))

(set-record-type-printer!
 <call-context>
 (lambda (context port)
   (format port "#<telephony-call id: ~s state: ~s>"
           (context-call-id context) (context-state context))))

(set-record-type-printer!
 <telephony-service>
 (lambda (service port)
   (format port "#<telephony-service state: ~s>"
           (let ((active (service-active service)))
             (if active (context-state active)
                 (let ((status (service-last-status service)))
                   (or (and status (assoc-ref status "state")) 'idle)))))))

(define (default-clock-ms)
  (inexact->exact
   (floor (* 1000 (/ (get-internal-real-time)
                     internal-time-units-per-second)))))

(define (default-timestamp)
  (inexact->exact (floor (current-time))))

(define (default-uuid-generator)
  (let ((uuid
         (call-with-input-file "/proc/sys/kernel/random/uuid"
           (lambda (port) (read-line port)))))
    (unless (and (string? uuid) (= (string-length uuid) 36))
      (error "unable to obtain a call UUID"))
    uuid))

(define (default-media-factory input output uuid on-remote)
  (make-audiosocket-media input output uuid #:on-remote-hangup on-remote))

(define (valid-timeout? value)
  (and (integer? value) (exact? value) (> value 0)))

(define* (make-telephony-service #:key policy journal provider-config providers
                                 (agent make-sam-agent)
                                 ami-factory
                                 (manual-test-authorizer (lambda (lead) #f))
                                 (media-factory default-media-factory)
                                 (runner-factory #f)
                                 (uuid-generator default-uuid-generator)
                                 (clock-ms default-clock-ms)
                                 (timestamp default-timestamp)
                                 (answer-timeout-ms 30000)
                                 (provider-timeout-ms 15000)
                                 (hard-duration-ms (* 15 60 1000))
                                 (opener (render-disclosure-opener
                                          "Sam" "Momo Computing")))
  (unless (call-policy? policy) (error "telephony service requires call policy"))
  (unless (call-journal? journal)
    (error "telephony service requires call journal"))
  (unless (or (call-providers? providers) (procedure? runner-factory))
    (error "telephony service requires providers or a runner factory"))
  (for-each
   (lambda (entry)
     (unless (procedure? (cdr entry))
       (error "telephony service callback must be a procedure" (car entry))))
   `((ami-factory . ,ami-factory)
     (manual-test-authorizer . ,manual-test-authorizer)
     (media-factory . ,media-factory)
     (uuid-generator . ,uuid-generator)
     (clock-ms . ,clock-ms)
     (timestamp . ,timestamp)))
  (unless (every valid-timeout?
                 (list answer-timeout-ms provider-timeout-ms hard-duration-ms))
    (error "telephony timeouts must be positive exact milliseconds"))
  (unless (and (string? opener) (> (string-length opener) 0))
    (error "telephony opener must be nonempty"))
  ;; agent may be a static agent value or a (today-iso) -> agent factory.
  (unless (or (agent? agent) (procedure? agent))
    (error "telephony service requires an agent or (today)->agent factory" agent))
  (%make-telephony-service
   policy journal provider-config agent providers ami-factory manual-test-authorizer
   media-factory runner-factory uuid-generator clock-ms timestamp answer-timeout-ms
   provider-timeout-ms hard-duration-ms opener (make-mutex)
   (make-condition-variable) #f #f '() #f '()))

(define (with-service-lock service thunk)
  (with-mutex (service-mutex service) (thunk)))

(define (%remove-thread! service thread)
  (with-service-lock
   service
   (lambda ()
     (set-service-threads!
      service (delq thread (service-threads service)))
     (broadcast-condition-variable (service-changed service)))))

;; Register before the child can finish, avoiding a fast-completion visibility
;; race in worker accounting and wait/close.
(define (%spawn-locked! service thunk)
  (let ((gate (make-mutex)) (thread #f))
    (lock-mutex gate)
    (set! thread
          (call-with-new-thread
           (lambda ()
             (lock-mutex gate)
             (unlock-mutex gate)
             (dynamic-wind
               (lambda () #t)
               thunk
               (lambda () (%remove-thread! service (current-thread)))))))
    (set-service-threads! service (cons thread (service-threads service)))
    (unlock-mutex gate)
    thread))

(define (spawn-service-thread! service thunk)
  (with-service-lock service (lambda () (%spawn-locked! service thunk))))

(define (status-for-context context)
  `(("state" . ,(symbol->string (context-state context)))
    ("call_id" . ,(context-call-id context))
    ("uuid" . ,(context-uuid context))
    ("destination" . ,(lead-redacted-number (context-lead context)))
    ("outcome" . ,(if (context-outcome context)
                        (symbol->string (context-outcome context))
                        #f))))

(define (idle-status)
  '(("state" . "idle")
    ("call_id" . #f)
    ("uuid" . #f)
    ("destination" . #f)
    ("outcome" . #f)))

(define (telephony-service-status service)
  (with-service-lock
   service
   (lambda ()
     (let ((active (service-active service)))
       (if active (status-for-context active)
           (or (service-last-status service) (idle-status)))))))

(define (telephony-service-pending-count service)
  (with-service-lock service (lambda () (length (service-pending service)))))

(define (telephony-service-worker-count service)
  (with-service-lock service (lambda () (length (service-threads service)))))

(define (journal-state! service context state)
  (journal-append-state! (service-journal service) (context-call-id context)
                         ((service-timestamp service)) state))

(define (transition! service context state)
  (let ((changed? #f))
    (with-service-lock
     service
     (lambda ()
       (when (and (eq? context (service-active service))
                  (not (context-cleanup-started? context))
                  (not (eq? state (context-state context))))
         (set-context-state! context state)
         (set! changed? #t)
         (broadcast-condition-variable (service-changed service)))))
    (when changed? (journal-state! service context state))
    changed?))

(define (safe-summary value)
  (let ((text (catch #t
                (lambda () (encode-json value))
                (lambda _ "tool result unavailable"))))
    (if (> (string-length text) 2000) (substring text 0 2000) text)))

;; Wrap the (resolved) agent's own tools so every call is journaled.
;; Agent-agnostic: whatever registry the agent carries, its tools log identically.
(define (journaled-registry service agent context)
  (make-registry
   (map
    (lambda (tool)
      (make-tool
       (tool-name tool) (tool-description tool) (tool-parameters tool)
       (lambda (arguments)
         (catch #t
           (lambda ()
             (let ((result ((tool-proc tool) arguments)))
               (journal-append-tool-result!
                (service-journal service) (context-call-id context)
                ((service-timestamp service)) (tool-name tool) 'success
                (safe-summary result))
               result))
           (lambda _
             (journal-append-tool-result!
              (service-journal service) (context-call-id context)
              ((service-timestamp service)) (tool-name tool) 'error
              "tool execution failed"))))
       ;; preserve the terminal? flag so end_call still ends the call
       (tool-terminal? tool)))
    (registry-tools (agent-tools agent)))))

;; Today (ISO) from the service clock — drives date-aware agents/tools.
(define (service-today service)
  (strftime "%Y-%m-%d" (localtime ((service-timestamp service)))))

;; The agent may be a static value or a (today-iso) -> agent factory.
(define (resolve-agent service today)
  (let ((a (service-agent service)))
    (if (procedure? a) (a today) a)))

;; Build the per-call config from the service's agent (default Sam). Resolves the
;; agent for today, journals its tools, and injects the agent's own fragments
;; (e.g. Sam's operating-logic fragment) plus the untrusted lead — all
;; priority-sorted after the goal, before the TTS fragment.
(define (core-config-for service context)
  (let* ((today (service-today service))
         (agent (resolve-agent service today)))
    (make-config
     (agent-goal agent)
     (journaled-registry service agent context)
     (voice-tts-fragment (agent-voice agent))
     (append (agent-fragments agent)
             (list (lead->fragment (context-lead context)))))))

(define (request-finish! service context outcome terminal hangup?)
  (let ((started? #f))
    (with-service-lock
     service
     (lambda ()
       (when (and (eq? context (service-active service))
                  (not (context-cleanup-started? context)))
         (set-context-cleanup-started?! context #t)
         (set-context-outcome! context outcome)
         (set-context-state! context 'ending)
         (set! started? #t)
         (%spawn-locked!
          service
          (lambda () (cleanup-call! service context terminal hangup?)))
         (broadcast-condition-variable (service-changed service)))))
    started?))

(define (safe-close-port! port)
  (when port
    (catch #t (lambda () (shutdown port 2)) (lambda _ #f))
    (catch #t (lambda () (close-port port)) (lambda _ #f))))

(define (cleanup-call! service context terminal hangup?)
  (catch #t (lambda () (journal-state! service context 'ending)) (lambda _ #f))
  (let ((runner (context-runner context))
        (media (context-media context))
        (ami (context-ami context)))
    (when (and runner (not (eq? runner 'starting)))
      (catch #t (lambda () (call-runner-close! runner)) (lambda _ #f)))
    (let ((thread (context-runner-thread context)))
      (when (and thread (not (eq? thread (current-thread))))
        ;; A provider can stall before returning a connection that its normal
        ;; close operation could interrupt.  Provider timeout is the one path
        ;; where bounded shutdown therefore requires cancelling that startup
        ;; worker before joining it.
        (when (eq? (context-outcome context) 'provider-timeout)
          (catch #t (lambda () (cancel-thread thread)) (lambda _ #f)))
        (catch #t (lambda () (join-thread thread)) (lambda _ #f))))
    (when (and media (not (eq? media 'attaching)))
      (catch #t (lambda () ((media-close media))) (lambda _ #f)))
    (when (and hangup? ami)
      (catch #t (lambda () (ami-hangup! ami)) (lambda _ #f)))
    (when ami (catch #t (lambda () (ami-close! ami)) (lambda _ #f))))
  (let ((watchdog (context-watchdog context)))
    (when (and watchdog (not (eq? watchdog (current-thread))))
      (catch #t (lambda () (join-thread watchdog)) (lambda _ #f))))
  (catch #t (lambda () (journal-state! service context terminal)) (lambda _ #f))
  (catch #t
    (lambda ()
      (journal-finish-call! (service-journal service) (context-call-id context)
                            ((service-timestamp service))
                            (context-outcome context)))
    (lambda _ #f))
  (with-service-lock
   service
   (lambda ()
     (set-context-state! context terminal)
     (set-service-pending!
      service
      (filter (lambda (entry) (not (string=? (car entry)
                                             (context-uuid context))))
              (service-pending service)))
     (set-service-last-status! service (status-for-context context))
     (when (eq? context (service-active service))
       (set-service-active! service #f))
     (broadcast-condition-variable (service-changed service)))))

(define (watchdog-loop service context)
  (let loop ()
    (let ((decision
           (with-service-lock
            service
            (lambda ()
              (cond
               ((or (not (eq? context (service-active service)))
                    (context-cleanup-started? context)) #f)
               ((and (eq? (context-state context) 'dialing)
                     (>= ((service-clock-ms service))
                         (+ (context-started-ms context)
                            (service-answer-timeout-ms service))))
                '(answer-timeout failed #t))
               ((and (eq? (context-state context) 'screening)
                     (context-answered-ms context)
                     (>= ((service-clock-ms service))
                         (+ (context-answered-ms context)
                            (service-provider-timeout-ms service))))
                '(provider-timeout failed #t))
               ((and (eq? (context-state context) 'connected)
                     (context-connected-ms context)
                     (>= ((service-clock-ms service))
                         (+ (context-connected-ms context)
                            (service-hard-duration-ms service))))
                '(duration-limit completed #t))
               (else 'continue))))))
      (cond
       ((not decision) #t)
       ((eq? decision 'continue) (usleep 5000) (loop))
       (else (request-finish! service context (car decision)
                              (cadr decision) (caddr decision)))))))

(define (journal-transcript! service context text speaker)
  (catch #t
    (lambda ()
      (journal-append-transcript!
       (service-journal service) (context-call-id context)
       ((service-timestamp service)) speaker text))
    (lambda _
      (request-finish! service context 'journal-error 'failed #t))))

(define (make-runner service context media)
  (let ((factory (service-runner-factory service)))
    (if factory
        (factory
         (context-lead context) media
         (lambda (text) (journal-transcript! service context text 'caller))
         (lambda (text) (journal-transcript! service context text 'agent))
         (lambda () (request-finish! service context 'provider-closed 'failed #t))
         (lambda (_key _args)
           (request-finish! service context 'provider-error 'failed #t)))
        (make-call-runner
         #:config (service-provider-config service)
         #:core-config (core-config-for service context)
         #:media media
         #:providers (service-providers service)
         ;; Keep the benchmarked CLI warmup behavior.  Deepgram opens
         ;; synchronously, Fish is pre-opened, and Cerebras warms asynchronously
         ;; while the deterministic disclosure (which bypasses the LLM) plays.
         #:on-caller
         (lambda (text)
           (journal-transcript! service context text 'caller)
           (when (opt-out-transcript? text)
             (catch #t
               (lambda ()
                 (journal-suppress!
                  (service-journal service)
                  (lead-number (context-lead context)) 'opt-out
                  ((service-timestamp service))))
               (lambda _ #f))
             (request-finish! service context 'opt-out 'completed #t)))
         #:on-agent
         (lambda (text) (journal-transcript! service context text 'agent))
         #:on-interim (lambda (_text) #t)
         #:on-interrupted (lambda () #t)
         #:on-remote-close
         (lambda ()
           (request-finish! service context 'provider-closed 'failed #t))
         #:on-error
         (lambda (_key _args)
           (request-finish! service context 'provider-error 'failed #t))))))

(define (maybe-start-connected! service context)
  (let ((media #f) (start? #f))
    (with-service-lock
     service
     (lambda ()
       (when (and (eq? context (service-active service))
                  (not (context-cleanup-started? context))
                  (context-answered-ms context)
                  (context-media context)
                  (not (context-runner context)))
         (set! media (context-media context))
         (set-context-runner! context 'starting)
         (set! start? #t))))
    (when start?
      (catch #t
        (lambda ()
          (let ((runner (make-runner service context media)))
            (with-service-lock
             service
             (lambda ()
               (if (or (not (eq? context (service-active service)))
                       (context-cleanup-started? context))
                   (set! start? #f)
                   (set-context-runner! context runner))))
            (if (not start?)
                (call-runner-close! runner)
                (let ((thread
                       (spawn-service-thread!
                        service
                        (lambda ()
                          (catch #t
                            (lambda ()
                              ;; Stay in screening until provider startup has
                              ;; actually completed.  The screening watchdog
                              ;; therefore bounds both media arrival and STT
                              ;; connection establishment.
                              (call-runner-start! runner)
                              (let ((ready? #f))
                                (with-service-lock
                                 service
                                 (lambda ()
                                   (when (and
                                          (eq? context
                                               (service-active service))
                                          (not (context-cleanup-started?
                                                context))
                                          (eq? (context-state context)
                                               'screening))
                                     (set-context-connected-ms!
                                      context ((service-clock-ms service)))
                                     (set! ready? #t))))
                                (if ready?
                                    (begin
                                      (when (transition! service context
                                                         'connected)
                                        (journal-append-timing!
                                         (service-journal service)
                                         (context-call-id context)
                                         ((service-timestamp service))
                                         'answer-to-connected
                                         (- (context-connected-ms context)
                                            (context-answered-ms context)))
                                        (call-runner-inject!
                                         runner
                                         (call-connected
                                          (service-opener service))))
                                      (call-runner-run! runner))
                                    (call-runner-close! runner))))
                            (lambda _
                              (request-finish! service context
                                               'provider-error 'failed #t)))))))
                  (with-service-lock
                   service
                   (lambda ()
                     (set-context-runner-thread! context thread)))))))
        (lambda _
          (request-finish! service context 'provider-error 'failed #t))))))

(define (handle-ami-event! service context event)
  (when (and (ami-event? event)
             (string=? (ami-event-uuid event) (context-uuid context)))
    (case (ami-event-type event)
      ((answered)
       (let ((accepted? #f))
         (with-service-lock
          service
          (lambda ()
            (when (and (eq? context (service-active service))
                       (not (context-cleanup-started? context))
                       (not (context-answered-ms context)))
              (set-context-answered-ms! context ((service-clock-ms service)))
              (set! accepted? #t))))
         (when accepted?
           (transition! service context 'screening)
           (maybe-start-connected! service context))))
      ((busy no-answer failed)
       (request-finish! service context (ami-event-type event) 'failed #f))
      ((hangup)
       (request-finish!
        service context
        (if (eq? (context-state context) 'connected)
            'remote-hangup 'screening-hangup)
        (if (eq? (context-state context) 'connected) 'completed 'failed)
        #f))
      ((disconnected)
       (request-finish! service context 'ami-disconnected 'failed #f))
      (else #f))))

(define* (telephony-service-call! service lead confirmation
                                  #:key (manual-test? #f))
  (unless (lead? lead) (error "call command requires a validated lead"))
  (unless (string? confirmation) (error "call confirmation must be a string"))
  (unless (boolean? manual-test?)
    (error "manual test flag must be boolean"))
  (let* ((uuid ((service-uuid-generator service)))
         (context
          (%make-call-context uuid uuid lead 'preflight #f
                              ((service-clock-ms service)) #f #f #f #f #f #f
                              #f #f #f)))
    (with-service-lock
     service
     (lambda ()
       (when (service-closed? service)
         (error "telephony service is closed"))
       (when (service-active service)
         (error "one outbound call is already active"))
       (set-service-active! service context)
       (set-service-pending! service
                             (cons (cons uuid context)
                                   (service-pending service)))))
    (catch #t
      (lambda ()
        (journal-start-call! (service-journal service) uuid lead
                             ((service-timestamp service)))
        (journal-state! service context 'preflight)
        (let* ((manual-authorized?
                (and manual-test?
                     ((service-manual-test-authorizer service) lead)))
               (reason
                (if (and manual-test? (not manual-authorized?))
                    'manual-test-unauthorized
                    (call-preflight-reason
                     (service-policy service) lead ((service-timestamp service))
                     confirmation
                     #:schedule-override? manual-authorized?))))
          (if reason
              (begin
                (request-finish! service context reason 'failed #f)
                (telephony-service-wait! service)
                (telephony-service-status service))
              (let ((ami
                     ((service-ami-factory service)
                      (lambda (event) (handle-ami-event! service context event)))))
                (set-context-ami! context ami)
                (transition! service context 'dialing)
                (set-context-watchdog!
                 context
                 (spawn-service-thread!
                  service (lambda () (watchdog-loop service context))))
                (catch #t
                  (lambda ()
                    (ami-originate! ami (lead-number lead) uuid)
                    (telephony-service-status service))
                  (lambda _
                    (request-finish! service context 'originate-error 'failed #f)
                    (telephony-service-status service)))))))
      (lambda _
        (request-finish! service context 'preflight-error 'failed #f)
        (telephony-service-status service)))))

(define (handle-media-terminal! service context reason)
  (let ((connected?
         (with-service-lock
          service
          (lambda () (eq? (context-state context) 'connected)))))
    (request-finish!
     service context
     (string->symbol
      (string-append "media-"
                     (if (symbol? reason) (symbol->string reason) "error")))
     (if (and connected? (memq reason '(terminate eof)))
         'completed
         'failed)
     #t)))

(define (telephony-service-attach-audiosocket! service input output)
  (let ((context #f) (uuid #f))
    (with-service-lock
     service
     (lambda ()
       (set! context (service-active service))
       (unless (and context
                    (not (context-cleanup-started? context))
                    (memq (context-state context) '(dialing screening)))
         (error "no pending call accepts AudioSocket media"))
       (when (or (context-media context) (context-media-attaching? context))
         (error "AudioSocket media is already attached"))
       (set-context-media-attaching?! context #t)
       (set! uuid (context-uuid context))))
    (catch #t
      (lambda ()
        (let ((media
               ((service-media-factory service) input output uuid
                (lambda (reason)
                  (handle-media-terminal! service context reason)))))
          (with-service-lock
           service
           (lambda ()
             (set-context-media-attaching?! context #f)
             (if (or (not (eq? context (service-active service)))
                     (context-cleanup-started? context))
                 (set! uuid #f)
                 (set-context-media! context media))))
          (if uuid
              (begin (maybe-start-connected! service context) #t)
              (begin ((media-close media)) #f))))
      (lambda arguments
        (with-service-lock
         service
         (lambda () (set-context-media-attaching?! context #f)))
        (safe-close-port! input)
        (unless (eq? input output) (safe-close-port! output))
        (request-finish! service context 'media-error 'failed #t)
        #f))))

(define (telephony-service-cancel! service)
  (let ((context (with-service-lock service (lambda () (service-active service)))))
    (and context (request-finish! service context 'cancelled 'completed #t))))

(define (telephony-service-wait! service)
  (lock-mutex (service-mutex service))
  (let loop ()
    (if (and (not (service-active service))
             (null? (service-threads service)))
        (begin (unlock-mutex (service-mutex service)) #t)
        (begin
          (wait-condition-variable (service-changed service)
                                   (service-mutex service))
          (loop)))))

(define (telephony-service-close! service)
  (let ((context #f))
    (with-service-lock
     service
     (lambda ()
       (set-service-closed?! service #t)
       (set! context (service-active service))))
    (when context
      (request-finish! service context 'shutdown 'completed #t))
    (telephony-service-wait! service)
    #t))
