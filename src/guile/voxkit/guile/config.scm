;;; (voxkit guile config) — server configuration.
;;;
;;; Non-secret defaults live here (versioned in the app); secrets and the Fish
;;; voice come from the environment via (voxkit guile env). Model
;;; *versions* are config, not env vars, so a deploy pins them.
;;;
;;; A config is nested string-keyed alists; accessors below keep call sites tidy.

(define-module (voxkit guile config)
  #:use-module (voxkit guile env)
  #:use-module (srfi srfi-1)
  #:export (load-config validate-config!
            config-cerebras config-fish config-deepgram config-http-port
            cerebras-api-key cerebras-base-url cerebras-model
            cerebras-reasoning-effort
            fish-api-key fish-voice-id fish-model
            deepgram-api-key deepgram-model))

(define (load-config)
  (list
   (cons 'cerebras
         (list (cons 'api-key (env-ref "CEREBRAS_API_KEY"))
               (cons 'base-url (env-ref "CEREBRAS_BASE_URL" "https://api.cerebras.ai/v1"))
               ;; Models available on this account: gpt-oss-120b (best tool
               ;; use), zai-glm-4.7, gemma-4-31b. Override with CEREBRAS_MODEL.
               (cons 'model (env-ref "CEREBRAS_MODEL" "gpt-oss-120b"))
               ;; gpt-oss is a reasoning model; low/medium/high (none/minimal
               ;; 400). "high" matches the proven Python setting (discipline);
               ;; lower is snappier. Empty string omits the field.
               (cons 'reasoning-effort
                     (env-ref "CEREBRAS_REASONING_EFFORT" "high"))))
   (cons 'fish
         (list (cons 'api-key (env-ref "FISH_API_KEY"))
               (cons 'voice-id (env-ref "FISH_VOICE_ID"))
               ;; Fish model version sent as the `model` header.
               (cons 'model (env-ref "FISH_MODEL" "s2.1-pro-free"))))
   (cons 'deepgram
         (list (cons 'api-key (env-ref "DEEPGRAM_API_KEY"))
               (cons 'model (env-ref "DEEPGRAM_MODEL" "flux-general-en"))))
   (cons 'http-port (string->number (env-ref "HTTP_PORT" "8080")))))

;; Error if any required secret is missing. `needs` selects which providers to
;; enforce, so a Cerebras-only probe need not have Fish/Deepgram keys.
(define* (validate-config! cfg #:optional (needs '(cerebras fish deepgram)))
  (for-each
   (lambda (which)
     (case which
       ((cerebras) (need cfg 'cerebras 'api-key "CEREBRAS_API_KEY"))
       ((fish)
        (need cfg 'fish 'api-key "FISH_API_KEY")
        (let ((voice-id (need cfg 'fish 'voice-id "FISH_VOICE_ID")))
          (unless (valid-fish-voice-id? voice-id)
            (error "cold-call-agent: invalid Fish voice ID"))))
       ((deepgram) (need cfg 'deepgram 'api-key "DEEPGRAM_API_KEY"))))
   needs)
  cfg)

(define (need cfg section key envname)
  (let ((value (assoc-ref (assoc-ref cfg section) key)))
    (if (and (string? value) (> (string-length value) 0))
        value
        (error "cold-call-agent: missing required config" envname))))

(define (valid-fish-voice-id? value)
  (and (= (string-length value) 32)
       (every (lambda (character)
                (or (char-numeric? character)
                    (char<=? #\a character #\f)))
              (string->list value))))

;; --- accessors ---
(define (config-cerebras cfg) (assoc-ref cfg 'cerebras))
(define (config-fish cfg) (assoc-ref cfg 'fish))
(define (config-deepgram cfg) (assoc-ref cfg 'deepgram))
(define (config-http-port cfg) (assoc-ref cfg 'http-port))

(define (cerebras-api-key cfg) (assoc-ref (config-cerebras cfg) 'api-key))
(define (cerebras-base-url cfg) (assoc-ref (config-cerebras cfg) 'base-url))
(define (cerebras-model cfg) (assoc-ref (config-cerebras cfg) 'model))
(define (cerebras-reasoning-effort cfg)
  (assoc-ref (config-cerebras cfg) 'reasoning-effort))

(define (fish-api-key cfg) (assoc-ref (config-fish cfg) 'api-key))
(define (fish-voice-id cfg) (assoc-ref (config-fish cfg) 'voice-id))
(define (fish-model cfg) (assoc-ref (config-fish cfg) 'model))

(define (deepgram-api-key cfg) (assoc-ref (config-deepgram cfg) 'api-key))
(define (deepgram-model cfg) (assoc-ref (config-deepgram cfg) 'model))
