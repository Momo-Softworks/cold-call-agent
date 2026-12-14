;;; (voxkit guile telephony main) — telephony daemon wiring.
;;;
;;; Deployment supplies secrets and private directories through the environment.
;;; The listener surfaces are fixed to loopback AudioSocket and a private Unix
;;; control socket; all call policy remains in telephony-service.scm.

(define-module (voxkit guile telephony main)
  #:use-module (voxkit guile telephony ami)
  #:use-module (voxkit guile telephony call-journal)
  #:use-module (voxkit guile call-runner)
  #:use-module (voxkit guile config)
  #:use-module (voxkit guile telephony control)
  #:use-module (voxkit guile env)
  #:use-module (voxkit guile telephony manual-test)
  #:use-module (voxkit guile telephony policy)
  #:use-module (voxkit guile telephony telephony-service)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-9 gnu)
  #:export (make-production-service
            make-telephony-daemon
            telephony-daemon?
            telephony-daemon-start!
            telephony-daemon-close!
            telephony-daemon-wait!
            main))

(define %production-ami-endpoint "voipms-endpoint")
(define %production-ami-context "agent-outbound")
(define %startup-stage "initialization")

(define-record-type <telephony-daemon>
  (%make-telephony-daemon service control-path audio-port mutex control listener
                          thread closed?)
  telephony-daemon?
  (service daemon-service)
  (control-path daemon-control-path)
  (audio-port daemon-audio-port)
  (mutex daemon-mutex)
  (control daemon-control set-daemon-control!)
  (listener daemon-listener set-daemon-listener!)
  (thread daemon-thread set-daemon-thread!)
  (closed? daemon-closed? set-daemon-closed?!))

(set-record-type-printer!
 <telephony-daemon>
 (lambda (daemon port)
   (format port "#<telephony-daemon state: ~a>"
           (if (daemon-closed? daemon) "closed" "open"))))

(define (required-environment name)
  (or (env-ref name)
      (error "missing required telephony environment setting" name)))

(define (environment-port name default)
  (let* ((text (env-ref name (number->string default)))
         (value (and text (string->number text))))
    (unless (and (integer? value) (exact? value) (<= 1 value 65535))
      (error "invalid telephony port setting" name))
    value))

;; Call-lifecycle timeouts are env-tunable so the live-call debug loop can adjust
;; them without a rebuild. provider-timeout bounds media arrival + STT/Fish
;; handshake before the call is "connected"; on cold vendor connections the old
;; 15 s default was tight, hence 20 s here.
(define (environment-timeout name default)
  (let* ((text (env-ref name (number->string default)))
         (value (and text (string->number text))))
    (unless (and (integer? value) (exact? value) (> value 0))
      (error "invalid telephony timeout setting" name))
    value))

(define (make-production-service)
  (set! %startup-stage "configuration")
  (let* ((config (validate-config! (load-config)))
         (state-directory (required-environment "CCA_STATE_DIR"))
         (hmac-key (required-environment "CCA_HMAC_KEY"))
         (ami-user (required-environment "CCA_AMI_USERNAME"))
         (ami-secret (required-environment "CCA_AMI_SECRET"))
         (caller-id (required-environment "CCA_CALLER_ID")))
    (set! %startup-stage "journal")
    (let* ((journal (make-call-journal state-directory hmac-key))
           (policy
            (make-call-policy
             #:suppressed? (lambda (number)
                             (journal-suppressed? journal number)))))
      (set! %startup-stage "providers")
      (let ((providers (make-default-call-providers config)))
        (set! %startup-stage "service assembly")
        (make-telephony-service
         #:policy policy
         #:journal journal
         #:provider-config config
         #:providers providers
         #:answer-timeout-ms
         (environment-timeout "CCA_ANSWER_TIMEOUT_MS" 30000)
         #:provider-timeout-ms
         (environment-timeout "CCA_PROVIDER_TIMEOUT_MS" 20000)
         #:hard-duration-ms
         (environment-timeout "CCA_HARD_DURATION_MS" (* 15 60 1000))
         #:manual-test-authorizer
         (make-manual-test-authorizer
          (env-ref "CCA_MANUAL_TEST_TOKEN"
                   "/run/cold-call-agent/manual-test.allow"))
         #:ami-factory
         (lambda (on-event)
           (make-ami-client "127.0.0.1" 5038 ami-user ami-secret
                            #:endpoint %production-ami-endpoint
                            #:context %production-ami-context
                            #:caller-id caller-id
                            #:on-event on-event)))))))

(define* (make-telephony-daemon service
                                #:key
                                (control-path
                                 (env-ref "CCA_CONTROL_SOCKET"
                                          "/run/cold-call-agent/control.sock"))
                                (audio-port
                                 (environment-port "CCA_AUDIOSOCKET_PORT" 9092)))
  (unless (telephony-service? service)
    (error "daemon requires a telephony service"))
  (%make-telephony-daemon service control-path audio-port (make-mutex)
                          #f #f #f #f))

(define (safe-close! port)
  (when port
    (catch #t (lambda () (shutdown port 2)) (lambda _ #f))
    (catch #t (lambda () (close-port port)) (lambda _ #f))))

(define (audio-accept-loop daemon listener)
  (let loop ()
    (unless (with-mutex (daemon-mutex daemon) (daemon-closed? daemon))
      (let ((client
             (catch #t
               (lambda () (car (accept listener)))
               (lambda _ #f))))
        (when client
          (catch #t
            (lambda ()
              (telephony-service-attach-audiosocket!
               (daemon-service daemon) client client))
            (lambda _ (safe-close! client))))
        (unless (with-mutex (daemon-mutex daemon) (daemon-closed? daemon))
          (unless client (usleep 1000))
          (loop))))))

(define (telephony-daemon-start! daemon)
  (with-mutex (daemon-mutex daemon)
    (when (daemon-closed? daemon) (error "telephony daemon is closed"))
    (when (daemon-listener daemon) (error "telephony daemon already started")))
  (let ((listener (socket AF_INET SOCK_STREAM 0))
        (control #f))
    (catch #t
      (lambda ()
        (setsockopt listener SOL_SOCKET SO_REUSEADDR 1)
        (bind listener AF_INET (inet-pton AF_INET "127.0.0.1")
              (daemon-audio-port daemon))
        (listen listener 4)
        (set! control
              (make-control-server (daemon-service daemon)
                                   (daemon-control-path daemon)))
        (control-server-start! control)
        (with-mutex (daemon-mutex daemon)
          (set-daemon-listener! daemon listener)
          (set-daemon-control! daemon control))
        (set-daemon-thread!
         daemon
         (call-with-new-thread
          (lambda () (audio-accept-loop daemon listener))))
        daemon)
      (lambda _
        (when control (control-server-close! control))
        (safe-close! listener)
        (error "unable to start telephony daemon")))))

(define (telephony-daemon-close! daemon)
  (let ((listener #f) (control #f) (thread #f) (already? #f))
    (with-mutex (daemon-mutex daemon)
      (set! already? (daemon-closed? daemon))
      (unless already?
        (set-daemon-closed?! daemon #t)
        (set! listener (daemon-listener daemon))
        (set! control (daemon-control daemon))
        (set! thread (daemon-thread daemon))
        (set-daemon-listener! daemon #f)
        (set-daemon-control! daemon #f)))
    (unless already?
      (safe-close! listener)
      (when control (control-server-close! control))
      (telephony-service-close! (daemon-service daemon))
      (when (and thread (not (eq? thread (current-thread))))
        (catch #t (lambda () (join-thread thread)) (lambda _ #f))))
    #t))

(define (telephony-daemon-wait! daemon)
  (let ((thread (with-mutex (daemon-mutex daemon) (daemon-thread daemon))))
    (when thread (join-thread thread)))
  #t)

(define (main arguments)
  (catch #t
    (lambda ()
      (let ((service (make-production-service)))
        (set! %startup-stage "daemon construction")
        (let ((daemon (make-telephony-daemon service)))
          (set! %startup-stage "daemon startup")
          (telephony-daemon-start! daemon)
          (sigaction SIGINT (lambda _ (telephony-daemon-close! daemon)))
          (sigaction SIGTERM (lambda _ (telephony-daemon-close! daemon)))
          (set! %startup-stage "daemon wait")
          (telephony-daemon-wait! daemon)
          0)))
    (lambda _
      (format (current-error-port)
              "cold-call-agent telephony service failed during ~a\n"
              %startup-stage)
      1)))
