;;; eutopia-ui-server — the interface server: protocol messages into interface state, and a
;;; real-time channel to the browser.
;;;
;;; Written from docs/reference/ui-server.md. It is a separate process: it reaches the
;;; harness through the protocol, the same way a command-line client does, and cannot bypass
;;; it. It turns what the harness pushes into interface state and hands the browser an SSE
;;; stream plus a small JSON endpoint; it decides nothing for the user, caches no harness
;;; state, and infers nothing beyond the stream.
;;;
;;; The one thing it does store is the interface's own state: the tab table and where the user
;;; last read (ui-server.md §One tab is one connection).

(define-module (eutopia web)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 binary-ports)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 match)
  #:use-module (json)
  #:export (component-provides component-version
            web-handle-request web-http-response web-parse-request
            make-web-state web-state-handler
            web-last-seen web-subscribers web-state-input web-state-output
            web-subscribe! web-unsubscribe! web-dispatch-notification
            web-routes web-serve web-server
            web-session-list web-session-prompt web-session-attach
            web-session-history web-session-answer web-session-models
            web-session-select-model
            read-json-line write-json-line web-start-reader!
            web-json-call web-client-call))

(define (component-provides) '(eutopia-ui-server))
(define (component-version) "0.2.0")

;;; ---------------------------------------------------------------------------
;;; The harness connection: one JSON-RPC line in, one out
;;; ---------------------------------------------------------------------------
;;;
;;; The harness is a protocol host on the other end of a port pair (stdio of the harness
;;; process, when the server spawns it). This is a client of the direct wire: it sends a
;;; method and waits for the reply with the same id, and hands notifications to whoever is
;;; listening for that session's updates.

(define (read-json-line port)
  "One JSON value from PORT, or #f at end of input."
  (let loop ()
    (let ((line (read-line port)))
      (cond ((eof-object? line) #f)
            ((string-null? (string-trim-both line)) (loop))
            (else (catch #t (lambda () (json->value (json-string->scm line)))
                         (lambda (key . args) (loop))))))))

(define (json->value value)
  "guile-json parses a JSON array as a vector; this turns arrays into lists so a caller sees
plain lists everywhere."
  (cond ((vector? value) (map json->value (vector->list value)))
        ((and (list? value) (every pair? value))
         (map (lambda (p) (cons (car p) (json->value (cdr p)))) value))
        ((pair? value) (cons (json->value (car value)) (json->value (cdr value))))
        (else value)))

(define (json-output value)
  "VALUE in the shape guile-json serialises: an object stays an alist, an array becomes a
vector (the module does not treat a list of objects as an array), and every value is
converted the same way."
  (cond ((vector? value) (list->vector (map json-output (vector->list value))))
        ((and (list? value) (pair? value)
              (every (lambda (p) (and (pair? p)
                                      (or (string? (car p)) (symbol? (car p)))))
                     value))
         (map (lambda (p)
                (cons (if (symbol? (car p)) (symbol->string (car p)) (car p))
                      (json-output (cdr p))))
              value))
        ((and (list? value) (pair? value))
         (list->vector (map json-output value)))
        ((pair? value) (cons (json-output (car value)) (json-output (cdr value))))
        (else value)))

(define (write-json-line port value)
  (display (scm->json-string (json-output value)) port)
  (newline port)
  (force-output port))

(define-record-type <web-state>
  (make-web-state-raw in out next-id reply-lock tabs last-seen subscribers replies reader)
  web-state?
  ;; the harness connection
  (in web-state-in)
  (out web-state-out)
  ;; next JSON-RPC id
  (next-id web-state-next-id set-web-state-next-id!)
  (reply-lock web-state-lock)
  ;; the interface's own state: tabs, and where the user last read (last_seen)
  (tabs web-state-tabs set-web-state-tabs!)
  (last-seen web-state-last-seen set-web-state-last-seen!)
  ;; subscribers: (session-id . subscriber), each subscriber a procedure of an event
  (subscribers web-state-subscribers set-web-state-subscribers!)
  ;; replies that have arrived, waiting for their caller: (id . result)
  (replies web-state-replies set-web-state-replies!)
  (reader web-state-reader set-web-state-reader!))

(define (make-web-state in out)
  "A web state over a harness connection."
  (make-web-state-raw in out 0 (make-mutex) '() '() '() '() #f))

(define (web-start-reader! state)
  "One reader owns the harness input port. A message with an id becomes a reply a caller is
waiting on; a notification goes to the subscribers. Started once per state."
  (unless (web-state-reader state)
    (set-web-state-reader!
     state
     (call-with-new-thread
      (lambda ()
        (let loop ()
          (let ((msg (read-json-line (web-state-in state))))
            (when msg
              (if (and (pair? msg) (assoc-ref msg "id"))
                  (let ((id (assoc-ref msg "id")))
                    (with-mutex (web-state-lock state)
                      (set-web-state-replies!
                       state (cons (cons id (assoc-ref msg "result"))
                                   (web-state-replies state)))))
                  (web-dispatch-notification state msg))
              (loop)))))))))

(define (web-json-call state method params)
  "Send one protocol method and wait for its reply. Answers the JSON value of `result`."
  (web-start-reader! state)
  (let* ((lock (web-state-lock state))
         (id (begin (with-mutex lock
                      (set-web-state-next-id! state (+ 1 (web-state-next-id state)))
                      (web-state-next-id state)))))
    (write-json-line (web-state-out state)
                     `(("jsonrpc" . "2.0")
                       ("id" . ,id)
                       ("method" . ,method)
                       ("params" . ,(or params '()))))
    ;; wait for the reader to deliver this id's reply
    (let loop ((tries 0))
      (let ((p (with-mutex lock (assq id (web-state-replies state)))))
        (cond
         (p (with-mutex lock
              (set-web-state-replies!
               state (filter (lambda (x) (not (equal? (car x) id)))
                             (web-state-replies state))))
            (cdr p))
         ((> tries 6000) #f)
         (else (usleep 10000) (loop (+ tries 1))))))))

(define (web-dispatch-notification state msg)
  "A server-to-client message: a session/update or a session/request. Hand it to the
subscribers of the session it names; where it names none, to all of them."
  (let* ((params (assoc-ref msg "params"))
         (session (and (list? params) (assoc-ref params "session")))
         (event (list (cons 'method (assoc-ref msg "method"))
                      (cons 'params params)
                      (cons 'id (assoc-ref msg "id")))))
    (for-each (lambda (s)
                (when (or (not session) (equal? (car s) session))
                  ((cdr s) event)))
              (web-state-subscribers state))))

(define (web-state-input state)
  "The port the harness speaks on: this connection's input."
  (web-state-in state))

(define (web-state-output state)
  "The port the harness is written to."
  (web-state-out state))

(define (web-last-seen state)
  "Where the user last read: the interface's own state."
  (web-state-last-seen state))

(define (web-subscribers state)
  "The subscribers of the event stream."
  (web-state-subscribers state))

(define (web-subscribe! state session subscriber)
  "Register SUBSCRIBER (a procedure of one event) for SESSION's stream."
  (set-web-state-subscribers!
   state (cons (cons session subscriber) (web-state-subscribers state)))
  subscriber)

(define (web-unsubscribe! state session subscriber)
  (set-web-state-subscribers!
   state (remove (lambda (p) (and (equal? (car p) session) (eq? (cdr p) subscriber)))
                 (web-state-subscribers state))))

;; A one-shot client for tests and the small JSON endpoint: call and return the result.
(define (web-client-call state method params)
  (web-json-call state method params))

;;; ---------------------------------------------------------------------------
;;; The routes the browser gets (ui-server.md: turns protocol messages into interface state)
;;; ---------------------------------------------------------------------------
;;;
;;; A route answers an interface value: what the browser renders and what it sends back. It
;;; reads the protocol through `web-json-call`; it never reaches the harness any other way.

(define (web-session-list state)
  "The sessions the harness lists: what the sidebar renders."
  (web-json-call state "session/list" (list (cons "limit" 100))))

(define (param-list base optional)
  "BASE as an alist, with each (key . value) of OPTIONAL added when its value is #f.
Order is the order of the base, then the optional ones."
  (append base (filter (lambda (p) (cdr p)) optional)))

(define (web-session-history state session cursor limit order)
  "One page of a session's projected history."
  (let ((params (param-list
                 (list (cons "session" session) (cons "limit" limit)
                       (cons "order" (if order order "latest")))
                 (list (cons "cursor" cursor)))))
    (web-json-call state "session/history" params)))

(define (web-session-prompt state session text mode)
  "A message from the user, with its input mode when one is given."
  (let ((params (if mode
                    (list (cons "session" session) (cons "text" text) (cons "mode" mode))
                    (list (cons "session" session) (cons "text" text)))))
    (web-json-call state "session/prompt" params)))

(define (web-session-answer state session id answer)
  "What the user chose for a session/request: passed back unchanged."
  (web-json-call state "session/answer"
                 (list (cons "session" session) (cons "id" id) (cons "answer" answer))))

(define (web-session-models state)
  (web-json-call state "session/models" '()))

(define (web-session-select-model state session provider model reasoning)
  (let ((params (param-list
                 (list (cons "session" session) (cons "provider" provider)
                       (cons "model" model))
                 (list (cons "reasoning" reasoning)))))
    (web-json-call state "session/select-model" params)))

(define (web-session-attach state session cursor limit order)
  "Subscribe this tab to SESSION's stream through the protocol's attach, and answer the page
the attach returns: `items`, `cursor`, `has_more`, `seq`."
  (let ((params (param-list
                 (list (cons "session" session) (cons "limit" limit)
                       (cons "order" (if order order "latest")))
                 (list (cons "cursor" cursor)))))
    (web-json-call state "session/attach" params)))

(define (web-state-handler state)
  "The routes, as one procedure of (method path query body) -> (status headers body).

   The interface's own state lives here: the tab table and where the user last read. It is
   the one thing the server stores; everything else is read from the harness when asked."
  (lambda (method path query body)
    (cond
     ;; The interface's own state: last_seen, the user's view.
     ((and (string=? method "POST") (string=? path "/api/seen"))
      (let* ((doc (and body (json-string->scm body)))
             (session (assoc-ref doc "session"))
             (cursor (assoc-ref doc "cursor")))
        (when session
          (set-web-state-last-seen!
           state (cons (cons session cursor) (web-state-last-seen state))))
        (values 200 '() (scm->json-string (json-output (list (cons "seen" session)))))))
     ((and (string=? method "GET") (string=? path "/api/last-seen"))
      (values 200 '() (scm->json-string (json-output (web-state-last-seen state)))))
     ;; The protocol, proxied: the browser names a method and its params.
     ((and (string=? method "POST") (string=? path "/api/rpc"))
      (let* ((doc (json-string->scm body))
             (call (assoc-ref doc "method"))
             (params (assoc-ref doc "params")))
        (values 200 '() (scm->json-string (json-output (web-json-call state call params))))))
     ((and (string=? method "GET") (string=? path "/api/sessions"))
      (values 200 '() (scm->json-string (json-output (web-session-list state)))))
     (else (values 404 '() "not found")))))

;;; ---------------------------------------------------------------------------
;;; The browser side: minimal HTTP/1.1, with SSE for the real-time channel
;;; ---------------------------------------------------------------------------
;;;
;;; (web server) in Guile collects a procedure body into a bytevector before sending it, so it
;;; cannot hold a connection open for an event stream. The server therefore speaks HTTP over
;;; its own socket: one request per connection, and for `text/event-stream` the port is kept
;;; open and written as events arrive.

(define (web-parse-request port)
  "Read one HTTP request from PORT: (method path query headers body)."
  (let* ((line (read-line port))
         (parts (and line (string-split line #\space)))
         (method (and parts (car parts)))
         (target (and parts (pair? (cdr parts)) (cadr parts)))
         (headers '())
         (body "")
         (length 0))
    ;; headers end at a blank line
    (let loop ((h '()))
      (let ((hl (read-line port)))
        (cond
         ((or (eof-object? hl) (string-null? (string-trim-both hl)))
          (set! headers h))
         (else (loop (cons hl h))))))
    (for-each (lambda (h)
                (let ((colon (string-index h #\:)))
                  (when (and colon (string-prefix-ci? "content-length" h))
                    (set! length (string->number
                                  (string-trim-both (substring h (+ colon 1))))))))
              headers)
    (when (and length (> length 0))
      ;; Read exactly LENGTH chars: a buffered socket port's read-string may pull past it.
      (set! body (let loop ((n length) (acc '()))
                   (if (= n 0)
                       (list->string (reverse acc))
                       (let ((ch (read-char port)))
                         (if (eof-object? ch)
                             (list->string (reverse acc))
                             (loop (- n 1) (cons ch acc))))))))
    (let* ((q (and target (string-index target #\?)))
           (path (if q (substring target 0 q) target))
           (query (if q (substring target (+ q 1)) "")))
      (values (or method "GET") (or path "/") query headers body))))

(define (web-http-response port status headers body)
  "Write a complete HTTP/1.1 response on PORT."
  (let ((body (if (string? body) body (if body (format #f "~a" body) ""))))
    (format port "HTTP/1.1 ~a ~a\r\n" status
            (case status ((200) "OK") ((400) "Bad Request") ((401) "Unauthorized")
                         ((404) "Not Found") (else "Internal Server Error")))
    (for-each (lambda (h) (format port "~a: ~a\r\n" (car h) (cdr h))) headers)
    (format port "Content-Length: ~a\r\nConnection: close\r\n\r\n"
            (bytevector-length (string->utf8 body)))
    (display body port)
    (force-output port)))

(define (web-route-sessions-for-html state)
  (let ((list (web-session-list state)))
    (string-append
     "<!doctype html><html><head><meta charset=\"utf-8\"><title>Eutopia</title></head>"
     "<body><h1>Eutopia</h1><ul id=\"sessions\">"
     (string-join
      (map (lambda (row)
             (format #f "<li data-session=\"~a\">~a</li>"
                     (assoc-ref row "internal")
                     (or (assoc-ref row "internal") "")))
           (if (list? list) list '()))
      "")
     "</ul><script type=\"module\" src=\"/app.js\"></script></body></html>")))

(define (web-serve state port)
  "Serve the interface on PORT (127.0.0.1 only)."
  (let ((sock (socket AF_INET SOCK_STREAM 0)))
    (setsockopt sock SOL_SOCKET SO_REUSEADDR 1)
    (bind sock AF_INET INADDR_LOOPBACK port)
    (listen sock 16)
    (let loop ()
      (let ((client (accept sock)))
        (let ((p (car client)))
          (catch #t
            (lambda ()
              (call-with-values (lambda () (web-parse-request p))
                (lambda (method path query headers body)
                  (cond
                   ;; the event stream: subscribe and hold the connection open
                   ((and (string=? method "GET") (string=? path "/events"))
                    (let* ((sid (and (string-index query #\=)
                                     (substring query (+ 1 (string-index query #\=))))))
                      (format p "HTTP/1.1 200 OK\r\n")
                      (format p "Content-Type: text/event-stream\r\n")
                      (format p "Cache-Control: no-cache\r\n")
                      (format p "Connection: keep-alive\r\n\r\n")
                      (force-output p)
                      (let ((sub (lambda (event)
                                   (catch #t
                                     (lambda ()
                                       (format p "event: ~a\ndata: ~a\n\n"
                                               (assoc-ref event 'method)
                                               (scm->json-string (assoc-ref event 'params)))
                                       (force-output p))
                                     (lambda (k . a) #f)))))
                        (web-subscribe! state (or sid #f) sub)
                        ;; Block until the client goes away: read blocks until EOF.
                        (let ((line (read-line p)))
                          (web-unsubscribe! state (or sid #f) sub)
                          (close-port p)
                          (loop)))))
                   (else
                    (call-with-values
                        (lambda () ((web-state-handler state) method path query body))
                      (lambda (status hdrs rbody)
                        (web-http-response p status
                                           (cons (cons "Content-Type" "application/json")
                                                 hdrs)
                                           rbody)))
                    (close-port p)
                    (loop))))))
            (lambda (key . args)
              (catch #t (lambda () (close-port p)) (lambda (k . a) #f))
              (loop))))))))

(define (web-server state port)
  "Start the interface server in a thread. Answers the thread."
  (call-with-new-thread (lambda () (web-serve state port))))

;;; ---------------------------------------------------------------------------
;;; The component shape
;;; ---------------------------------------------------------------------------

(define (web-routes) '("/" "/events" "/api/sessions" "/api/rpc" "/api/seen" "/api/last-seen"))

(define (web-handle-request state method path query body)
  ((web-state-handler state) method path query body))
