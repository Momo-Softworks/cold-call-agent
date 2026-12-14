;;; guix.scm — immutable package for the native cold-call-agent service.

(use-modules (guix build-system copy)
             (guix gexp)
             (guix licenses)
             (guix packages)
             (gnu packages bash)
             (gnu packages guile)
             (gnu packages guile-xyz)
             (gnu packages tls)
             (ice-9 ftw)
             (srfi srfi-1)
             (srfi srfi-13))

(define %source-root
  (canonicalize-path (dirname (current-filename))))

;; Package only runtime code.  In particular, never intern tmp/, test output,
;; recordings, deployment state, or credentials into the Guix store.
(define (runtime-source? file stat)
  (let ((relative
         (if (string=? file %source-root)
             ""
             (string-drop file (+ 1 (string-length %source-root))))))
    (or (member relative
                '("" "guix.scm" "src" "src/scheme-common" "src/guile"))
        (string-prefix? "src/scheme-common/" relative)
        (string-prefix? "src/guile/" relative))))

(package
  (name "cold-call-agent")
  (version "0.1.0")
  (source
   (local-file %source-root "cold-call-agent-source"
               #:recursive? #t
               #:select? runtime-source?))
  (build-system copy-build-system)
  (arguments
   (list
    #:install-plan
    #~'(("src/scheme-common/voxkit/"
         "share/guile/site/3.0/voxkit")
        ("src/guile/voxkit/"
         "share/guile/site/3.0/voxkit"))
    #:phases
    #~(modify-phases %standard-phases
        (add-after 'install 'install-entry-points
          (lambda* (#:key inputs outputs #:allow-other-keys)
            (let* ((out (assoc-ref outputs "out"))
                   (guile (search-input-file inputs "/bin/guile"))
                   (sh (search-input-file inputs "/bin/sh"))
                   (bin (string-append out "/bin"))
                   (site (string-append out "/share/guile/site/3.0"))
                   (load-path (getenv "GUILE_LOAD_PATH"))
                   (compiled-path (getenv "GUILE_LOAD_COMPILED_PATH"))
                   (daemon (string-append bin "/cold-call-agentd"))
                   (control (string-append bin "/cold-call-agent-call")))
              (mkdir-p bin)
              (call-with-output-file daemon
                (lambda (port)
                  (format port
                          "#!~a\nexec ~a --no-auto-compile -L ~a -c '~a' \"$@\"\n"
                          sh guile site
                          "(begin (use-modules (voxkit guile telephony main)) (exit (main (command-line))))")))
              (call-with-output-file control
                (lambda (port)
                  (format port
                          "#!~a\nexec ~a --no-auto-compile -L ~a -c '~a' \"$@\"\n"
                          sh guile site
                          "(begin (use-modules (voxkit guile telephony call)) (main (command-line)))")))
              (chmod daemon #o555)
              (chmod control #o555)
              (for-each
               (lambda (program)
                 (wrap-program program
                   `("GUILE_LOAD_PATH" ":" prefix
                     ,(filter identity (list site load-path)))
                   `("GUILE_LOAD_COMPILED_PATH" ":" prefix
                     ,(filter identity (list compiled-path)))))
               (list daemon control))))))))
  (inputs
   (list bash-minimal
         guile-3.0
         guile-json-4
         guile-websocket
         guile-gnutls))
  (home-page #f)
  (synopsis "Native Guile cold-call telephony service")
  (description
   "Cold Call Agent is a native Guile service that coordinates one guarded
outbound call through Asterisk AudioSocket, streaming speech providers, and a
private local control socket.  This package contains runtime Scheme modules and
operator entry points only; credentials and mutable call state remain outside
the Guix store.")
  ;; This private project does not yet declare a redistribution license.
  (license #f))
