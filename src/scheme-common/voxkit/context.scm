;;; (voxkit context) — config, LLM messages, and prompt assembly.
;;;
;;; Context is built from CONTRIBUTORS, not hardcoded. A config bundles:
;;;   goal         — the mission/persona (priority-0 fragment)
;;;   tools        — a (voxkit tools) registry (its schemas + a prompt note)
;;;   tts-fragment — provider-supplied text, e.g. Fish's emotion-marker
;;;                  instructions, or #f. Swapping the TTS provider swaps this
;;;                  fragment automatically; other providers could contribute too.
;;;
;;; `assemble-messages` prepends a freshly-built system message to the history;
;;; `assemble-tools` yields the LLM `tools` array. Message constructors live here
;;; so the reducer and assembler agree on shape. String-keyed alists -> JSON.
;;;
;;; R7RS + SRFI 1.

(define-library (voxkit context)
  (export make-config config? config-goal config-tools config-tts-fragment
          config-extra-fragments
          fragment-priority fragment-text
          fish-emotion-fragment
          assemble-system assemble-messages assemble-tools
          ;; message constructors
          system-message user-message assistant-message
          assistant-tool-calls-message tool-message)
  (import (scheme base) (srfi 1)
          (voxkit goal)
          (voxkit tools))
  (begin

    ;; --- config ---------------------------------------------------------
    ;; extra-fragments is an optional list of (priority . text) fragments an
    ;; agent (or a transport, e.g. telephony's per-call lead data) contributes
    ;; on top of the goal and TTS fragments. They are merged and priority-sorted
    ;; with everything else in `collect-fragments`.
    (define (make-config goal tools tts-fragment . rest)
      (list (cons 'goal goal) (cons 'tools tools)
            (cons 'tts-fragment tts-fragment)
            (cons 'extra-fragments (if (pair? rest) (car rest) '()))))
    (define (config? x) (and (pair? x) (if (assq 'goal x) #t #f)))
    (define (config-goal c) (cdr (assq 'goal c)))
    (define (config-tools c) (cdr (assq 'tools c)))
    (define (config-tts-fragment c) (cdr (assq 'tts-fragment c)))
    (define (config-extra-fragments c)
      (let ((e (assq 'extra-fragments c))) (if e (cdr e) '())))

    ;; --- fragments ------------------------------------------------------
    ;; A fragment is (priority . text); lower priority leads the prompt.
    (define (fragment-priority f) (car f))
    (define (fragment-text f) (cdr f))

    ;; The Fish TTS provider contributes this so the LLM emits inline markers.
    (define fish-emotion-fragment
      (cons 50
            (string-append
             "Everything you write is read aloud by a text-to-speech voice, so "
             "write only what should be spoken, exactly the way it is said. "
             "Spell numbers, times, and dates as spoken words - say 'eleven "
             "thirty', 'nine in the morning', 'three in the afternoon', "
             "'Thursday the third' - never digits, a 24-hour clock, symbols, or "
             "abbreviations, and convert any time or number a tool hands back "
             "(like 09:00 or 15:00) into those spoken words before you say it. "
             "Shape your delivery with an occasional inline direction in square "
             "brackets, placed right before the words it affects - a tone cue "
             "like [warm], [reassuring], or [thoughtful], or a brief [pause] "
             "where a real person would breathe. Use them lightly: about one per "
             "turn at most, and only for a genuine shift in feeling, never on "
             "every sentence and never theatrical. Never tag a question with an "
             "emotion - it makes questions sound worse, not better. What makes a "
             "question sound kind is the WORDING: soften the verb and frame it "
             "conversationally, with an easy lead-in and a casual tail, like "
             "'So, who's been looking after your IT these days?' rather than a "
             "clipped, bare 'Who handles your IT?'. A direct wh-question sounds "
             "like an interrogation; a gently framed one sounds warm. Ask each "
             "question this way, as its own short sentence. "
             "Keep your normal punctuation and spacing around any tag, and write "
             "nothing else in brackets.")))

    (define (collect-fragments config)
      (let ((base (list (goal->fragment (config-goal config))))
            (tts (config-tts-fragment config))
            (extra (config-extra-fragments config)))
        (append base (if tts (list tts) '()) extra)))

    ;; insertion sort by priority (R7RS-small has no sort)
    (define (sort-fragments fs)
      (fold (lambda (f acc) (insert-by-priority f acc)) '() fs))
    (define (insert-by-priority f sorted)
      (cond ((null? sorted) (list f))
            ((<= (fragment-priority f) (fragment-priority (car sorted)))
             (cons f sorted))
            (else (cons (car sorted) (insert-by-priority f (cdr sorted))))))

    (define (assemble-system config)
      (join-paragraphs (map fragment-text (sort-fragments (collect-fragments config)))))

    (define (join-paragraphs strs)
      (cond ((null? strs) "")
            ((null? (cdr strs)) (car strs))
            (else (string-append (car strs) "\n\n" (join-paragraphs (cdr strs))))))

    ;; --- messages -------------------------------------------------------
    (define (system-message text) (msg "system" text))
    (define (user-message text) (msg "user" text))
    (define (assistant-message text) (msg "assistant" text))
    (define (msg role content)
      (list (cons "role" role) (cons "content" content)))

    ;; assistant turn that requests tool calls (OpenAI shape)
    (define (assistant-tool-calls-message calls)
      (list (cons "role" "assistant")
            (cons "content" "")
            (cons "tool_calls" (map call->wire calls))))
    (define (call->wire c)
      (list (cons "id" (cdr (assq 'id c)))
            (cons "type" "function")
            (cons "function"
                  (list (cons "name" (cdr (assq 'name c)))
                        (cons "arguments" (cdr (assq 'arguments c)))))))

    (define (tool-message id content)
      (list (cons "role" "tool")
            (cons "tool_call_id" id)
            (cons "content" content)))

    ;; --- top-level assembly --------------------------------------------
    (define (assemble-messages config history)
      (cons (system-message (assemble-system config)) history))

    (define (assemble-tools config)
      (registry-schemas (config-tools config)))))
