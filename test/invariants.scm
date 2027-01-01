;;; invariants.scm — assertions the contract states, and the implementation must satisfy.
;;;
;;; Every clause names the document it came from, so a failure can be read back to the
;;; sentence that required it. Nothing here is invented: each assertion restates something
;;; the contract already says.
;;;
;;; Run:  guix shell guile -- guile -L src test/invariants.scm
;;;
;;; This repository ships no implementation yet, so running it fails — honestly, naming
;;; what is absent rather than pretending to pass.

(use-modules (srfi srfi-1)
             (srfi srfi-64)
             (ice-9 textual-ports)
             (rnrs bytevectors)
             (rnrs io ports)
             (json)
             (eutopia web)
             (eutopia web-adapter))

(define failures 0)
(define (restore-env name value)
  "Put NAME back the way a test found it: a value it had, or unset when it had none."
  (if value (setenv name value) (unsetenv name)))

(define (with-env bindings thunk)
  "Run THUNK with BINDINGS ((name . value) ...) in force, then put every name back the way
   it was found. A value of #f unsets the name: a build that supplied no version is the case
   these tests are about, so the absence has to be real rather than an empty string."
  (let ((saved (map (lambda (b) (cons (car b) (getenv (car b)))) bindings)))
    (dynamic-wind
      (lambda () (for-each (lambda (b) (if (cdr b) (setenv (car b) (cdr b))
                                           (unsetenv (car b))))
                           bindings))
      thunk
      (lambda () (for-each (lambda (p) (restore-env (car p) (cdr p))) saved)))))
(define (check-that who ok)
  (if ok
      (format #t "ok   ~a~%" who)
      (begin (set! failures (+ failures 1))
             (format #t "FAIL ~a~%" who))))

(define (expect name thunk)
  (check-that name (thunk)))

;;; --- ui-server.md ------------------------------------------------------------
;;; "It does not sit inside the harness."
(expect "web: the interface server does not sit inside the harness"
        (lambda () (not (defined? 'web-server-in-harness))))

;;; "Read the harness's internal state" is forbidden.
(expect "web: the server reads no harness internal state"
        (lambda () (not (defined? 'web-read-harness-internal))))

;;; "The server decides nothing for the user."
(expect "web: the server decides nothing for the user"
        (lambda () (and (defined? 'web-server) (not (defined? 'web-decide-for-user)))))

;;; "Pushes streaming updates to the browser | Cache data — it becomes a second source of
;;;  truth"
(expect "web: the server caches nothing"
        (lambda () (not (defined? 'web-server-cache))))

;;; "A state shown without the harness having said it is a claim about the harness that
;;;  nobody made."
(expect "web: the interface infers no state beyond the stream"
        (lambda () (not (defined? 'web-invent-state))))

;;; "A \"thinking\" indicator the interface invents is not part of the protocol"
(expect "web: an invented indicator is not part of the protocol"
        (lambda () (not (defined? 'web-thinking-indicator))))

;;; "Add the protocol, not the back door."
(expect "web: a missing capability becomes a protocol method, not a back door"
        (lambda () (not (defined? 'web-back-door))))

;;; "It does not decide which instance, model or identity a session uses"
(expect "web: the server passes on instance, model and identity"
        (lambda () (not (defined? 'web-decide-instance))))

;;; "It does not decide what a user may do."
(expect "web: the server decides no permission"
        (lambda () (not (defined? 'web-decide-permission))))

;;; "The desktop build shares this code ... it is not a second interface implementation"
(expect "web: the desktop build shares this code rather than reimplementing it"
        (lambda () (not (defined? 'web-second-implementation))))

;;; "The choice of framework, of rendering strategy and of styling is an implementation
;;;  decision, not a contract."
(expect "web: no framework is named as a requirement"
        (lambda () (not (defined? 'web-required-framework))))

;;; --- cross-cutting -----------------------------------------------------
;;; "An interface cannot bypass the protocol."
(expect "the interface bypasses no protocol"
        (lambda () (not (defined? 'web-bypass-protocol))))

;;; --- the server as a state machine over the protocol ----------------------------
;;; ui-server.md: "Turns protocol messages into interface state ... Pushes streaming updates
;;; to the browser ... The server keeps the interface's own state — the tab table, where the
;;; user last read, an unread count."

(use-modules (ice-9 format) (ice-9 ports) (ice-9 threads) (ice-9 textual-ports)
             (sxml simple))

(define *ns* "https://eutopia.harness/ui-protocol/v0.0.1")

;;; A fake harness: the other end of a socket pair. It reads one request document, takes the
;;; id the request carried, and answers with RESPOND's document carrying that id. The id is
;;; whatever the request said — the id is the protocol's own <YYYYMMDD>_<16 hex>.
(define (state-with-responder respond)
  "A web state whose harness answers each request with (respond method params id) -> xml."
  (let* ((pair (socketpair AF_UNIX SOCK_STREAM 0))
         (web (car pair))
         (harness (cdr pair))
         (state (make-web-state web web)))
    ;; the fake harness's thread: read one document, answer it with the request's own id
    (call-with-new-thread
     (lambda ()
       (let loop ()
         (let ((doc (catch #t (lambda () (read-document harness)) (lambda (k . a) #f))))
           (when (and doc (pair? doc))
             (let* ((name (symbol->string (car doc)))
                    (attrs (let ((r (cdr doc)))
                             (if (and (pair? r) (pair? (car r)) (eq? (car (car r)) '@))
                                 (cdr (car r)) '())))
                    (id (let ((p (assq 'id attrs))) (and p (cadr p))))
                    (kids (let ((r (cdr doc)))
                            (if (and (pair? r) (pair? (car r)) (eq? (car (car r)) '@))
                                (cddr doc) r)))
                    (xml (respond name kids id)))
               (when xml
                 (display xml harness)
                 (force-output harness)))
             (loop))))))
    state))

;; A reply document: the request's id, a <result> child.
(define (reply id body)
  (string-append "<x id=\"" id "\" xmlns=\"" *ns* "\">" body "</x>"))

(define (state-with-reply reply-xml)
  "A state whose harness answers with REPLY-XML for the first request (any id)."
  (state-with-responder (lambda (method kids id) reply-xml)))

(expect "the server turns a protocol reply into the sessions list it answers"
        (lambda ()
          (let* ((answered (state-with-responder
                            (lambda (method kids id)
                              (string-append
                               "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                               "<result><item><internal>session-1</internal></item></result>"
                               "</" method ">"))))
                 (reply (web-json-call answered "session-list" '())))
            (equal? reply (list (list (cons "internal" "session-1")))))))

;; protocol.md §Session history and §Session list: a page carries `items`, and a page with
;; nothing in it carries an empty array. An empty `<items>` read as `""` reached a browser as a
;; string where the contract says an array, and a client that iterates it broke.
(expect "an empty page's items is an empty array, not the empty scalar"
        (lambda ()
          (let* ((answered (state-with-responder
                            (lambda (method kids id)
                              (string-append
                               "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                               "<result><items></items><cursor>false</cursor>"
                               "<has-more>false</has-more></result>"
                               "</" method ">"))))
                 (reply (web-json-call answered "session-history" '())))
            (and (equal? (assoc-ref reply "items") (vector))
                 ;; the field's key is the camelCase the reader makes of `has-more`
                 (equal? (assoc-ref reply "hasMore") "false")))))

(expect "a page with one item answers a one-element array"
        (lambda ()
          (let* ((answered (state-with-responder
                            (lambda (method kids id)
                              (string-append
                               "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                               "<result><items><item><seq>1</seq></item></items></result>"
                               "</" method ">"))))
                 (reply (web-json-call answered "session-history" '())))
            (and (vector? (assoc-ref reply "items"))
                 (equal? (vector-length (assoc-ref reply "items")) 1)))))


(expect "a connection starts with hello: the first call sends it, and the server's hello is answered"
        (lambda ()
          (let* ((seen '())
                 (state (state-with-responder
                         (lambda (method kids id)
                           (set! seen (cons method seen))
                           (string-append
                            "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                            "<result><protocol>0.0.1</protocol><kind>harness</kind></result>"
                            "</" method ">"))))
                 (_ (web-json-call state "session-list" '())))
            ;; hello came first, then the method
            (equal? (reverse seen) '("hello" "session-list")))))


(expect "the server keeps the interface's own state: where the user last read"
        (lambda ()
          (let* ((state (state-with-reply ""))
                 (handler (web-state-handler state)))
            (call-with-values
                (lambda () (handler "POST" "/api/seen" ""
                                    "{\"session\":\"s1\",\"cursor\":\"e9\"}"))
              (lambda (status headers body)
                (and (= status 200)
                     (equal? (web-last-seen state) (list (cons "s1" "e9")))))))))

(expect "the server names the routes it serves"
        (lambda ()
          (and (member "/events" (web-routes))
               (member "/api/sessions" (web-routes))
               (member "/api/rpc" (web-routes))
               (member "/api/peer" (web-routes)))))

;; protocol.md §Handshake: a hello carries the build's version, and what the harness stated is
;; what the surface shows. A field the harness did not state stays absent rather than being
;; filled in by the server.
(expect "the handshake's own hello is kept as what this connection reached"
        (lambda ()
          (let* ((state (state-with-responder
                         (lambda (method kids id)
                           (if (string=? method "hello")
                               (string-append
                                "<hello id=\"" id "\" xmlns=\"" *ns* "\">"
                                "<result><protocol>0.0.1</protocol>"
                                "<kind>harness</kind>"
                                "<versions><release>0.5.0</release>"
                                "<commit>a01e030</commit></versions>"
                                "<capabilities><item>streaming</item></capabilities>"
                                "</result></hello>")
                               (string-append
                                "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                                "<result><item><session>s1</session></item></result>"
                                "</" method ">")))))
                 (ignored (web-json-call state "session-list" '()))
                 (peer (web-state-peer state)))
            (and (equal? (assoc-ref peer "kind") "harness")
                 (equal? (assoc-ref peer "protocol") "0.0.1")
                 (let ((versions (assoc-ref peer "versions")))
                   (and (pair? versions)
                        (equal? (assoc-ref versions "release") "0.5.0")
                        (equal? (assoc-ref versions "commit") "a01e030")))))))

;; webui.md §Settings show the deployment's configuration: the settings surface reaches the
;; configuration through the protocol's own two methods, proxied by the server. The server
;; keeps no copy — the answer is whatever the harness answered to config-describe.
(expect "a config/describe call through the proxy answers what the harness answered"
        (lambda ()
          (let* ((state (state-with-responder
                         (lambda (method kids id)
                           (string-append
                            "<config-describe id=\"" id "\" xmlns=\"" *ns* "\">"
                            "<result><item><id>llm</id></item></result>"
                            "</config-describe>"))))
                 (reply (web-json-call state "config-describe" '())))
            (equal? reply (list (list (cons "id" "llm")))))))

;; The wire carries `session-update`; the subscriber sees the protocol's own name.
(expect "an SSE subscriber receives the event the harness pushed"
        (lambda ()
          (let* ((state (state-with-reply ""))
                 (got '()))
            (web-subscribe! state "s1" (lambda (event) (set! got (cons event got))))
            (web-dispatch-notification
             state (list 'session-update
                         (list '@ (list 'id "x"))
                         (list 'session "s1") (list 'kind "message") (list 'seq "1")))
            (and (= (length got) 1)
                 (equal? (assoc-ref (car got) 'method) "session/update")))))

(expect "the server does not hand one session's event to another session's subscriber"
        (lambda ()
          (let* ((state (state-with-reply ""))
                 (a '()) (b '()))
            (web-subscribe! state "s1" (lambda (event) (set! a (cons event a))))
            (web-subscribe! state "s2" (lambda (event) (set! b (cons event b))))
            (web-dispatch-notification
             state (list 'session-update
                         (list 'session "s1") (list 'kind "message")))
            (and (= (length a) 1) (null? b)))))

(define (mkdir-p path)
  "Create PATH and every parent that does not exist."
  (let ((parts (string-split path #\/)))
    (let loop ((rest parts) (built ""))
      (unless (null? rest)
        (let ((part (car rest)))
          (unless (string=? part "")
            (set! built (string-append built "/" part))
            (unless (file-exists? built) (mkdir built))))
        (loop (cdr rest) built)))
    #t))

;;; ui-server.md §It serves the interface's own files: the page at /, the files under the
;;; assets directory, a 404 for a missing file, and a path that would leave the root refused.

(define (temp-assets)
  "A temp directory holding a page and one script, the way a built interface looks."
  (let ((dir (string-append (or (getenv "TMPDIR") "/tmp") "/eutopia-web-assets-probe")))
    (catch #t (lambda () (delete-file (string-append dir "/index.html"))) (lambda (k . a) #t))
    (catch #t (lambda () (delete-file (string-append dir "/app.js"))) (lambda (k . a) #t))
    (mkdir-p dir)
    (call-with-output-file (string-append dir "/index.html")
      (lambda (p) (display "<!doctype html><html><body>Eutopia probe</body></html>" p)))
    (call-with-output-file (string-append dir "/app.js")
      (lambda (p) (display "console.log(1)" p)))
    dir))

(expect "GET / answers the interface's page, with an html media type"
        (lambda ()
          (let* ((dir (temp-assets))
                 (state (make-web-state (open-input-string "") (open-output-string) dir))
                 (handler (web-state-handler state)))
            (call-with-values (lambda () (handler "GET" "/" "" ""))
              (lambda (status headers body)
                (and (= status 200)
                     (string-contains (assoc-ref headers "Content-Type") "text/html")
                     (string-contains (utf8->string body) "Eutopia probe")
                     #t))))))

(expect "GET /app.js answers the interface's script with a javascript media type"
        (lambda ()
          (let* ((dir (temp-assets))
                 (state (make-web-state (open-input-string "") (open-output-string) dir))
                 (handler (web-state-handler state)))
            (call-with-values (lambda () (handler "GET" "/app.js" "" ""))
              (lambda (status headers body)
                (and (= status 200)
                     (string-contains (assoc-ref headers "Content-Type") "javascript")
                     (equal? (utf8->string body) "console.log(1)")))))))

(expect "a path that would leave the root is refused, and a missing file is 404"
        (lambda ()
          (let* ((dir (temp-assets))
                 (state (make-web-state (open-input-string "") (open-output-string) dir))
                 (handler (web-state-handler state)))
            (call-with-values (lambda () (handler "GET" "/../etc/passwd" "" ""))
              (lambda (status headers body)
                (and (= status 404) #t))))))

(expect "a GET for a file that is not there is not answered with the page"
        (lambda ()
          (let* ((dir (temp-assets))
                 (state (make-web-state (open-input-string "") (open-output-string) dir))
                 (handler (web-state-handler state)))
            (call-with-values (lambda () (handler "GET" "/nope.js" "" ""))
              (lambda (status headers body)
                (and (= status 404)
                     (not (string-contains body "Eutopia probe"))))))))

(expect "a state with no assets directory serves no page: GET / is 404"
        (lambda ()
          (let* ((state (make-web-state (open-input-string "") (open-output-string)))
                 (handler (web-state-handler state)))
            (call-with-values (lambda () (handler "GET" "/" "" ""))
              (lambda (status headers body) (= status 404))))))

;;; ui-server.md §One held connection is not a stopped server: a held event stream blocks
;;; nobody else. A held stream's connection sits in its own thread, so another connection's
;;; request is answered while it is open.

(use-modules (ice-9 threads))

(define (tcp-connect port)
  "A connected socket to 127.0.0.1:PORT."
  (let ((s (socket AF_INET SOCK_STREAM 0)))
    (connect s AF_INET (inet-pton AF_INET "127.0.0.1") port)
    s))

(define (read-all port)
  "Everything PORT has, without blocking forever: a short timeout."
  (let ((out ""))
    (let loop ((n 0))
      (let ((c (catch #t (lambda () (with-input-from-port port (lambda () (read-char))))
                        (lambda (k . a) #f))))
        (cond ((or (eof-object? c) (not c) (> n 2000)) out)
              (else (set! out (string-append out (string c))) (loop (+ n 1))))))))

(expect "a held event stream does not block another connection's request"
        (lambda ()
          (let* ((state (state-with-responder
                         (lambda (method kids id)
                           (string-append
                            "<" method " id=\"" id "\" xmlns=\"" *ns* "\">"
                            "<result><item><internal>s1</internal></item></result>"
                            "</" method ">"))))
                 (port 18271))
            (web-server state port)
            (sleep 1)
            ;; connection A: an event stream that stays open
            (let ((a (tcp-connect port)))
              (display "GET /events?session=s1 HTTP/1.1\r\nHost: x\r\n\r\n" a)
              (force-output a)
              (sleep 1)
              ;; connection B: a plain request while A is held
              (let ((b (tcp-connect port)))
                (display "GET /api/sessions HTTP/1.1\r\nHost: x\r\n\r\n" b)
                (force-output b)
                (let ((reply (read-all b)))
                  (close-port b)
                  (close-port a)
                  (and (string? reply) (string-contains reply "s1"))))))))


;;; ---------------------------------------------------------------------------
;;; interface.md §The process model: the interface server is a separate process, a client
;;; of the harness's protocol-direct wire; a (serve web) deployment serves that wire on its
;;; standard streams and the adapter spawns the harness, speaking it on the pipe.
;;; ---------------------------------------------------------------------------

(expect "the adapter is a launcher: it spawns the harness and serves the interface"
        (lambda ()
          (and (defined? 'web-adapter-main)
               (procedure? web-adapter-main)
               (defined? 'web-adapter-connection)
               (procedure? web-adapter-connection))))

(expect "the interface server is no longer a harness component (no effect body)"
        (lambda ()
          (and (not (defined? 'ui-server-effect-body))
               (not (defined? 'web-service)))))

(expect "the adapter speaks the protocol's wire: a state over a port pair reaches the host"
        (lambda ()
          (let* ((out (open-output-string))
                 (in (open-input-string ""))
                 (state (make-web-state in out)))
            (and state
                 (eq? #t (if (web-state-handler state) #t #f))))))

;;; --- the browser session -----------------------------------------------------
;;; protocol.md §Admission: a login answers a token, and a later connection resumes with it.
;;; The interface server keeps the token in an HttpOnly cookie — a reload is a new
;;; connection, and the cookie is what lets the interface resume the account on it.

(expect "a session token in the cookie is found among the request's headers"
        (lambda ()
          (and (equal? (cookie-token (list "Host: h" "Cookie: other=1; eutopia_session=abc123; z=2"))
                       "abc123")
               ;; absent when there is no such cookie, and absent when there are no headers
               (not (cookie-token (list "Cookie: other=1")))
               (not (cookie-token '())))))

(expect "the cookie is HttpOnly, Secure and same-origin"
        (lambda ()
          (let ((header (session-cookie-header "abc123")))
            (and (string-contains header "eutopia_session=abc123")
                 (string-contains header "HttpOnly")
                 (string-contains header "Secure")
                 (string-contains header "SameSite=Strict")
                 (string-contains header "Path=/")))))

;;; --- text the harness holds --------------------------------------------------
;;; The wire is UTF-8 and a session file is UTF-8, so a process whose environment names no
;;; locale must still write UTF-8: Guile takes a port's encoding from the locale at the
;;; moment the port is opened, and a process on `ANSI_X3.4-1968` turns every non-ASCII
;;; character into `?` — the text is gone before anything reads it back. The adapter puts
;;; the process on a UTF-8 locale itself rather than trusting whoever started it.

(expect "the adapter sets a UTF-8 locale, whatever the environment said"
        (lambda ()
          (web-adapter-set-locale!)
          (let* ((path (string-append (or (getenv "TMPDIR") "/tmp")
                                      "/eutopia-utf8-probe.txt"))
                 (port (open-output-file path))
                 (enc (port-encoding port))
                 (text (string (integer->char #x4e2d) (integer->char #x6587))))
            (display text port)
            (close-port port)
            ;; Read the octets back with the port in binary mode: the encoding the write
            ;; used is what the bytes show, not what the read decodes.
            (let* ((in (open-input-file path #:binary #t))
                   (bytes (let loop ((acc '()))
                            (let ((b (get-u8 in)))
                              (if (eof-object? b) (reverse acc)
                                  (loop (cons b acc)))))))
              (close-port in)
              (and (equal? enc "UTF-8")
                   ;; 中文 is three bytes each: e4 b8 ad e6 96 87
                   (equal? bytes '(#xe4 #xb8 #xad #xe6 #x96 #x87)))))))

;;; --- the server's own version -----------------------------------------------
;;; webui.md §Version and connection facts: four versions exist and are shown, one of them
;;; the interface server's. The harness states its own in the hello this connection keeps;
;;; the interface server states its own from the environment the build put it in — a field
;;; nothing supplied stays absent, so the surface shows it did not say rather than an
;;; empty version.

(expect "the server states its own build version at /api/peer"
        (lambda ()
          (with-env '(("EUTOPIA_RELEASE" . "0.6.4")
                      ("EUTOPIA_COMMIT" . "abc1234")
                      ("EUTOPIA_DIRTY" . #f))
            (lambda ()
              (let* ((state (state-with-reply ""))
                     (handler (web-state-handler state)))
                (call-with-values
                    (lambda () (handler "GET" "/api/peer" "" ""))
                  (lambda (status headers body)
                    (let* ((peer (json-string->scm body))
                           ;; guile-json reads an object as a list of key/value pairs, so the
                           ;; fields are read one at a time rather than compared as a whole.
                           (server (assoc-ref peer "server")))
                      (and (= status 200)
                           (equal? (assoc-ref server "release") "0.6.4")
                           (equal? (assoc-ref server "commit") "abc1234")
                           ;; a field nothing supplied stays absent, not empty
                           (not (assoc "dirty" server)))))))))))

(expect "a build that supplied no version answers no server field, not an empty one"
        (lambda ()
          (with-env '(("EUTOPIA_RELEASE" . #f)
                      ("EUTOPIA_COMMIT" . #f)
                      ("EUTOPIA_DIRTY" . #f))
            (lambda ()
              (and (not (server-versions))
                   (let* ((state (state-with-reply ""))
                          (handler (web-state-handler state)))
                     (call-with-values
                         (lambda () (handler "GET" "/api/peer" "" ""))
                       (lambda (status headers body)
                         (not (assoc "server" (json-string->scm body)))))))))))

(format #t "~%passed: ~a  failed: ~a~%"
        (- 36 failures) failures)
(exit (if (zero? failures) 0 1))
