;;; The ui-server as its own process: the GUI's adapter.
;;;
;;; interface.md §The process model: a deployment is one logical agent (one harness
;;; process, resident); the interface server is a separate process, a client of the
;;; harness (protocol-direct) and a server to the GUI. protocol.md §Transport: "a
;;; deployment that spawns the harness speaks this protocol over its standard streams".
;;;
;;; The child announces its private socket over the launcher pipe.

(define-module (eutopia web-adapter)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 format)
  #:use-module (eutopia web)
  #:export (web-adapter-main web-adapter-connection web-adapter-set-locale!))

(define (web-adapter-connection argv)
  "Start the harness as a child process (ARGV: the program and its arguments) and answer
   the one port pair spoken to it: (in . out) read its standard output and write its
   standard input."
  (let ((p (apply open-pipe* OPEN_BOTH argv)))
    (unless p (error "web-adapter: the harness could not be started" argv))
    (cons p p)))

;;; A port's encoding is fixed when the port is opened, and Guile takes it from the locale
;;; the process was started with. A service manager that passes no LANG leaves the process
;;; on `ANSI_X3.4-1968`: every non-ASCII character written to a port — a session file, an
;;; event stream, a child's stdin — becomes `?`, and the text is gone before anything can
;;; read it back. The program knows what it speaks (UTF-8 on the wire, UTF-8 in a session
;;; file), so it sets the locale itself rather than depending on who started it.
(define (web-adapter-set-locale!)
  "Put this process on a UTF-8 locale, whatever the environment says."
  (or (setlocale LC_ALL "C.UTF-8")
      (setlocale LC_ALL "en_US.utf8")
      (setlocale LC_ALL "en_US.UTF-8")
      (setlocale LC_ALL "")
      #t))

(define* (web-adapter-main argv #:key (port 8000) (host INADDR_LOOPBACK) (assets #f))
  "Run the interface server as its own process: spawn the harness with ARGV, speak the
   protocol on its standard streams, and serve the interface on PORT.

   This is the launcher a `(serve web)` deployment runs. The harness is the child; this
   process is the adapter the browser talks to (interface.md §The server)."
  (web-adapter-set-locale!)
  (let* ((pipe (apply open-pipe* OPEN_BOTH "env" "EUTOPIA_WEB_TRANSPORT=unix" argv))
         (path (read pipe)))
    (define (connect-tab)
      (let ((client (socket AF_UNIX SOCK_STREAM 0)))
        (connect client AF_UNIX path)
        (make-web-state client client assets)))
    (unless (string? path) (error "web-adapter: no listener from harness"))
    ;; Losing an HTTP or SSE peer must not terminate the adapter.
    (sigaction SIGPIPE SIG_IGN)
    (dynamic-wind
      (lambda () #t)
      (lambda () (web-serve (make-web-state #f #f assets) port host connect-tab))
      (lambda () (close-pipe pipe)))))
