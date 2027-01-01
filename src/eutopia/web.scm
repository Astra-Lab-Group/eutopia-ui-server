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
  #:use-module (srfi srfi-19)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 binary-ports)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 match)
  #:use-module (sxml simple)
  #:use-module (json)
  #:export (web-handle-request web-http-response web-parse-request
            cookie-token session-cookie-header
            make-web-state web-state-handler
            web-last-seen web-subscribers web-state-input web-state-output
            web-state-peer server-versions
            web-subscribe! web-unsubscribe! web-dispatch-notification
            web-routes web-serve web-server web-handle-connection
            web-session-list web-session-prompt web-session-attach
            web-session-history web-session-answer web-session-models
            web-session-select-model
            read-document write-document new-id
            web-start-reader!
            document-page
            web-json-call web-client-call))


;;; ---------------------------------------------------------------------------
;;; The harness connection: one XML document in, one out
;;; ---------------------------------------------------------------------------
;;;
;;; The harness is a protocol host on the other end of a port pair (stdio of the harness
;;; process, when the server spawns it). This is a client of the direct wire: it sends a
;;; method and waits for the reply with the same id, and hands notifications to whoever is
;;; listening for that session's updates.
;;;
;;; protocol.md §Transport: one message is one complete XML document; the method's name is
;;; its element, `id` the only attribute, every parameter and result field a child element
;;; (kebab-case). A list is repeated <item> elements.

(define *namespace* "https://eutopia.harness/ui-protocol/v0.0.1")

(define (kebab name)
  "A field name as the element name the document writes: camelCase to kebab-case.
   A slash is the old spelling of a method's separator; the wire's element name is the
   dashed form (`session/attach` and `session-attach` are the one element `session-attach`)."
  (let* ((s (if (symbol? name) (symbol->string name) name))
         (out '()))
    (string-for-each
     (lambda (c)
       (cond ((char-upper-case? c)
              (set! out (cons (char-downcase c) (cons #\- out))))
             ((char=? c #\/) (set! out (cons #\- out)))
             (else (set! out (cons c out)))))
     s)
    (list->string (reverse out))))

(define (case-fold name)
  "An element name as the field a caller reads: kebab-case to camelCase."
  (let* ((s (if (symbol? name) (symbol->string name) name))
         (parts (string-split s #\-)))
    (if (null? parts)
        s
        (string-append (car parts)
                       (string-concatenate
                        (map (lambda (p)
                               (if (string-null? p) p
                                   (string-append (string (char-upcase (string-ref p 0)))
                                                  (substring p 1))))
                             (cdr parts)))))))

(define (strip-namespace sxml)
  "Strip this vocabulary's namespace prefix from every element name xml->sxml produced."
  (define (strip-name n)
    (if (symbol? n)
        (let* ((s (symbol->string n))
               (pre (string-append *namespace* ":")))
          (if (string-prefix? pre s)
              (string->symbol (substring s (string-length pre)))
              n))
        n))
  (define (walk x)
    (cond ((not (pair? x)) x)
          ((eq? (car x) '@) x)
          (else (cons (strip-name (car x)) (map walk (cdr x))))))
  (map walk (if (and (pair? sxml) (eq? (car sxml) '*TOP*)) (cdr sxml) (list sxml))))

(define (read-document port)
  "One complete document from PORT as a stripped SXML element, or #eof.
   xml->sxml stops at the root element's close, so a stream of documents reads one at a time."
  (if (eof-object? (lookahead-char port))
      (eof-object)
      (let ((doc (catch #t (lambda () (xml->sxml port #:trim-whitespace? #t))
                        (lambda (key . args) #f))))
        (cond ((eof-object? doc) doc)
              ((not doc) #f)
              (else (car (strip-namespace doc)))))))

(define (attrs-of element)
  "The `(@ (name value) ...)` attribute list of ELEMENT as an alist of symbols, or ()."
  (let ((p (and (pair? (cdr element)) (pair? (cadr element)) (eq? (car (cadr element)) '@))))
    (if p
        (map (lambda (a)
               (cons (car a) (if (pair? (cdr a)) (cadr a) "")))
             (cdr (cadr element)))
        '())))

(define (children-of element)
  "ELEMENT's children with its attribute list removed."
  (let ((rest (cdr element)))
    (if (and (pair? rest) (pair? (car rest)) (eq? (car (car rest)) '@))
        (cddr element)
        rest)))

(define (document-value element)
  "An SXML element as the value a caller reads: an alist of (camelCase-key . value).
   A list of repeated <item> children is a Scheme list; a scalar's text is its string.

   An element with no children is `\"\"`, the empty scalar — except where the caller knows the
   field is a collection. `document-value-list` is that reading: a field the contract says is
   an array is an array even when it is empty, because a client that receives `\"\"` for `items`
   cannot iterate it and the contract says it always can."
  (let ((kids (children-of element)))
    (cond
     ((null? kids) "")
     ((every (lambda (c) (and (pair? c) (eq? (car c) 'item))) kids)
      (map document-value kids))
     ((every (lambda (c) (and (pair? c) (symbol? (car c)))) kids)
      (map (lambda (c)
             (cons (case-fold (car c)) (document-value c)))
           kids))
     (else (apply string-append
                  (map (lambda (c) (if (string? c) c (document-value c))) kids))))))

(define (document-page element)
  "A reply's `result` as the caller reads it, with the fields the protocol says are arrays
   read as arrays. protocol.md §Session history and §Session list: a page carries `items`, and
   an empty page carries an empty array — a client that gets `\"\"` cannot iterate it.

   The rewrite works from the element's own children, not from the alist `document-value`
   made: an empty `<items>` reaches `document-value` as the bare symbol `items`, so the alist
   has an entry `(\"items\")` with no value to correct."
  (let ((value (document-value element)))
    (if (and (list? value) (every pair? value))
        (map (lambda (field)
               (let ((key (car field)))
                 (if (or (equal? key "items") (equal? key "capabilities"))
                     (let ((raw (child-element element key)))
                       ;; A field is the pair (key . value). The value is a vector (what
                       ;; guile-json writes as an array); consing keeps the entry a pair, while
                       ;; a two-element list would make assoc-ref read its cdr as (`(#())`).
                       (cons key (if raw
                                     (list->vector (document-value-list raw))
                                     (vector))))
                     field)))
             value)
        value)))

(define (child-element element key)
  "The child element whose wire name folds to KEY, or #f."
  (let loop ((kids (children-of element)))
    (cond ((null? kids) #f)
          ((and (pair? (car kids)) (symbol? (caar kids))
                (string=? (case-fold (caar kids)) key))
           (car kids))
          (else (loop (cdr kids))))))

(define (document-value-list element)
  "An element the contract says holds a list of <item> children, as that list.
   An empty element is the empty list, never the empty string: an array field is always an
   array. `read-document` parses a self-closing element as `(items)` — the name alone — so an
   element with no element children is the empty list either way."
  (let ((kids (children-of element)))
    (cond
     ((null? kids) '())
     ;; the parser's reading of `<items></items>`: the element, no children
     ((every symbol? kids) '())
     (else (map document-value kids)))))

(define (wire-value v)
  "A value as the wire writes it: text, a number as its digits, a boolean as true/false."
  (cond ((string? v) v)
        ((number? v) (number->string v))
        ((boolean? v) (if v "true" "false"))
        ((symbol? v) (symbol->string v))
        (else v)))

(define (wire-inner v)
  "VALUE as the children the document writes: an alist becomes child elements, a list
   repeated <item> elements, a scalar its text."
  (cond
   ((and (pair? v) (every (lambda (p) (and (pair? p) (or (symbol? (car p)) (string? (car p))))) v))
    (map (lambda (p)
           (list (string->symbol (kebab (car p))) (wire-inner (cdr p))))
         v))
   ;; JSON arrays arrive from guile-json as vectors. Keep their array shape when
   ;; crossing into the XML wire; treating a vector as a scalar silently writes
   ;; `#(...)` as text and loses attachment references and other lists.
   ((vector? v) (map (lambda (x) (list 'item (wire-inner x))) (vector->list v)))
   ((list? v) (map (lambda (x) (list 'item (wire-inner x))) v))
   (else (wire-value v))))

(define (write-document port element)
  "Write one complete XML document on PORT: ELEMENT as (`(name (@ (id ...))) . children)."
  (sxml->xml element port)
  (force-output port))

(define (new-id)
  "A fresh protocol id: <YYYYMMDD>_<16 hex>, a UTC date, an underscore, sixteen hex digits."
  (let* ((d (current-date 0))
         (day (string-pad (number->string (date-year d)) 4 #\0))
         (mon (string-pad (number->string (date-month d)) 2 #\0))
         (dom (string-pad (number->string (date-day d)) 2 #\0))
         (hex "0123456789abcdef"))
    (let loop ((n 16) (acc '()))
      (if (zero? n)
          (string-append day mon dom "_" (list->string acc))
          (loop (- n 1) (cons (string-ref hex (random 16)) acc))))))

(define (json-output value)
  "VALUE in the shape guile-json serialises: an object stays an alist, an array becomes a
vector (the module does not treat a list of objects as an array), and every value is
converted the same way.

   An empty list is an empty array, not the empty scalar: guile-json writes `'()` as `\"\"`, so
   a page whose `items` is empty answered a string where protocol.md says an array, and a
   client that iterates it broke. A field the contract calls a collection is a vector here."
  (cond ((vector? value) (list->vector (map json-output (vector->list value))))
        ((null? value) (vector))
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

(define-record-type <web-state>
  (make-web-state-raw in out next-id reply-lock hello-lock tabs last-seen subscribers replies reader greeted assets peer)
  web-state?
  ;; the harness connection
  (in web-state-in)
  (out web-state-out)
  ;; the wire id of the last request sent
  (next-id web-state-next-id set-web-state-next-id!)
  (reply-lock web-state-lock)
  (hello-lock web-state-hello-lock)
  ;; the interface's own state: tabs, and where the user last read (last_seen)
  (tabs web-state-tabs set-web-state-tabs!)
  (last-seen web-state-last-seen set-web-state-last-seen!)
  ;; subscribers: (session-id . subscriber), each subscriber a procedure of an event
  (subscribers web-state-subscribers set-web-state-subscribers!)
  ;; replies that have arrived, waiting for their caller: (id . result)
  (replies web-state-replies set-web-state-replies!)
  (reader web-state-reader set-web-state-reader!)
  ;; whether the connection's hello was answered (protocol.md §Handshake)
  (greeted web-state-greeted0 set-web-state-greeted!)
  ;; the directory the interface's built files live in, or #f when there is none
  (assets web-state-assets)
  ;; the harness's own hello, as it answered: what this connection reached
  (peer web-state-peer0 set-web-state-peer!))

(define (web-state-greeted? state) (and (web-state-greeted0 state) #t))

;;; What the peer stated about itself, as the alist `/api/peer` serves. An empty answer is the
;;; protocol's own `protocol` and `kind` and nothing else: a field the harness did not state is
;;; absent, so a surface shows it did not say.
(define (web-state-peer state)
  (or (web-state-peer0 state) '()))

;;; protocol.md §Handshake: a hello carries the program version of the build behind it, so a
;;; surface can tell the reader what it reached without asking anything else (webui.md
;;; §Version and connection facts). The harness states its own in the hello this connection
;;; keeps; the interface server states its own the same way — from the environment the build
;;; put it in, never hard-coded in the source, because a tree claiming a release it is not
;;; would be a claim nobody made. A value nothing supplied stays absent: the surface then
;;; shows this build did not say, which is a different fact from an empty version.
(define (build-environment name)
  (let ((value (getenv name)))
    (and value (not (string=? value "")) value)))

(define (server-versions)
  "What this build states about itself, as the `server` element `/api/peer` answers with.
   #f when the build supplied no version — absent, not empty."
  (let* ((release (build-environment "EUTOPIA_RELEASE"))
         (commit (build-environment "EUTOPIA_COMMIT"))
         (dirty (build-environment "EUTOPIA_DIRTY"))
         (fields (append (if release (list (cons "release" release)) '())
                         (if commit (list (cons "commit" commit)) '())
                         (if dirty (list (cons "dirty" dirty)) '()))))
    (and (pair? fields) fields)))

(define* (make-web-state in out #:optional (assets #f))
  "A web state over a harness connection. ASSETS is the directory the interface's built files
   live in; #f means the server serves no page."
  (make-web-state-raw in out 0 (make-mutex) (make-mutex) '() '() '() '() #f #f assets #f))

(define (web-start-reader! state)
  "One reader owns the harness input port. A message with an id becomes a reply a caller is
waiting on; a notification goes to the subscribers. Started once per state."
  (unless (web-state-reader state)
    (set-web-state-reader!
     state
     (call-with-new-thread
      (lambda ()
        (let loop ()
          (let ((doc (read-document (web-state-in state))))
            (unless (eof-object? doc)
              (when doc
                (if (and (pair? doc) (assq 'id (attrs-of doc))
                         (or (assq 'result (children-of doc))
                             (assq 'error (children-of doc))))
                    (let* ((id (cdr (assq 'id (attrs-of doc))))
                           (result (assq 'result (children-of doc)))
                           (error (assq 'error (children-of doc))))
                      (with-mutex (web-state-lock state)
                        (set-web-state-replies!
                         state (cons (cons id
                                           (if result
                                               ;; The fields the protocol says are arrays are
                                               ;; read as arrays even when empty; every other
                                               ;; field keeps the scalar reading.
                                               (document-page result)
                                               (list (cons "error" (document-value error)))))
                                     (web-state-replies state)))))
                    (catch #t (lambda () (web-dispatch-notification state doc))
                            (lambda (k . a) #f))))
              ;; `(loop)` was inside the `unless`: when the harness end closes, `doc` is the
              ;; eof object and the reader stops. (eof-object is #t in a boolean position, so
              ;; a `(when doc ...)` guard loops forever: that burned 240% CPU on one thread.)
              (loop)))))))))

(define (web-send! state method params)
  "Write one protocol document for METHOD and wait for the reply carrying its id."
  (let* ((lock (web-state-lock state))
         (id (new-id)))
    (with-mutex lock
      (web-start-reader! state)
      (write-document (web-state-out state)
                      (list (string->symbol (kebab method))
                            (list '@ (list 'id id) (list 'xmlns *namespace*))
                            (if (null? (or params '())) "" (wire-inner params))))
      (force-output (web-state-out state)))
    ;; wait for the reader to deliver this id's reply
    (let loop ((tries 0))
      (let ((p (with-mutex lock (assoc id (web-state-replies state)))))
        (cond
         (p (with-mutex lock
              (set-web-state-replies!
               state (filter (lambda (x) (not (equal? (car x) id)))
                             (web-state-replies state))))
            (cdr p))
         ((> tries 6000) #f)
         (else (usleep 10000) (loop (+ tries 1))))))))

(define (web-call state method params)
  "Send one protocol method over the wire and wait for its reply. Answers the value of `result`.
   A connection starts with a `hello` (protocol.md §Handshake): the first call sends it, and
   the server's own hello is what makes the connection usable."
  ;; The reply reader must remain free while the first caller waits for hello.
  (with-mutex (web-state-hello-lock state)
    (unless (web-state-greeted? state)
      (let ((reply (web-hello! state)))
        (when (or (not reply) (and (list? reply) (assoc-ref reply "error")))
          (error "harness handshake failed"))
        ;; What the harness stated about itself is kept for the surface to show
        ;; (protocol.md §Handshake: a hello carries the build's version). A field it did not
        ;; state stays absent rather than being filled in here.
        (set-web-state-peer! state reply)
        (set-web-state-greeted! state #t))))
  (web-send! state method params))

;; The name the routes were written against; a protocol call is a protocol call.
(define web-json-call web-call)

(define (web-hello! state)
  "The handshake a connection starts with (protocol.md §Handshake): the client's version,
kind and capability set; answers the server's own hello as an alist."
  (web-send! state "hello"
             (list (cons "protocol" "0.0.1")
                   (cons "kind" "ui-server")
                   (cons "capabilities" '("streaming" "tool-calls" "approval"
                                          "questions" "cancel")))))

(define (web-dispatch-notification state doc)
  "A server-to-client document: `session-update` or `session-request`. Hand it to the
subscribers of the session it names; where it names none, to all of them.

   A `session-request`'s id is an XML attribute (protocol.md §Transport: the only attribute a
   message carries is id), not a child element - so it is read from the attributes, unlike
   an update's fields which are all children. The answer the browser sends names that id."
  (let* ((name (symbol->string (car doc)))
         (method (if (string=? name "session-update") "session/update"
                     (cond ((string=? name "session-request") "session/request")
                           ((string=? name "session-request-settled") "session/request-settled")
                           (else name))))
         (params (document-value doc))
         (session (and (pair? params) (assoc-ref params "session")))
         (rid (let ((p (assq 'id (attrs-of doc)))) (and p (cdr p))))
         (event (list (cons 'method method)
                      (cons 'params params)
                      (cons 'id (or rid (and (pair? params) (assoc-ref params "id")))))))
    (for-each (lambda (s)
                (when (or (not (car s)) (not session) (equal? (car s) session))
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
  (web-json-call state "session-list" (list (cons "limit" 100))))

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
    (web-json-call state "session-history" params)))

(define (web-session-prompt state session text mode)
  "A message from the user, with its input mode when one is given."
  (let ((params (if mode
                    (list (cons "session" session) (cons "text" text) (cons "mode" mode))
                    (list (cons "session" session) (cons "text" text)))))
    (web-json-call state "session-prompt" params)))

(define (web-session-answer state session id answer)
  "What the user chose for a session/request, back over the wire.

   An answer is not a method: it is a reply document carrying the request's own id and a
   <result> child (protocol.md §Transport: 'a reply carries the request's id and a <result>
   child'). The direct wire's reader settles the pending request from that. SENT as a bare
   document, not through web-send!: the harness sends no reply to it."
  (with-mutex (web-state-lock state)
    (write-document (web-state-out state)
                    (list 'session-answer
                          (list '@ (list 'id id) (list 'xmlns *namespace*))
                          (list 'result answer)))
    (force-output (web-state-out state)))
  (values 'sent))

(define (web-session-models state)
  (web-json-call state "session-models" '()))

(define (web-session-select-model state session provider model reasoning)
  (let ((params (param-list
                 (list (cons "session" session) (cons "provider" provider)
                       (cons "model" model))
                 (list (cons "reasoning" reasoning)))))
    (web-json-call state "session-select-model" params)))

(define (web-session-attach state session cursor limit order)
  "Subscribe this tab to SESSION's stream through the protocol's attach, and answer the page
the attach returns: `items`, `cursor`, `has_more`, `seq`."
  (let ((params (param-list
                 (list (cons "session" session) (cons "limit" limit)
                       (cons "order" (if order order "latest")))
                 (list (cons "cursor" cursor)))))
    (web-json-call state "session-attach" params)))

(define (web-media-type path)
  "The media type of a file from its extension; a file with an unknown one is octet-stream."
  (let ((ext (let ((i (string-index-right path #\.)))
               (and i (substring path (+ i 1))))))
    (cond ((member ext '("html" "htm")) "text/html; charset=utf-8")
          ((string=? ext "js") "text/javascript; charset=utf-8")
          ((string=? ext "css") "text/css; charset=utf-8")
          ((string=? ext "json") "application/json")
          ((string=? ext "svg") "image/svg+xml")
          ((string=? ext "png") "image/png")
          ((member ext '("jpg" "jpeg")) "image/jpeg")
          ((string=? ext "woff2") "font/woff2")
          ((string=? ext "woff") "font/woff")
          ((string=? ext "ico") "image/x-icon")
          (else "application/octet-stream"))))

(define (web-asset-path root path)
  "PATH resolved inside ROOT, or #f when it would leave ROOT or is a directory.
   A path is never followed outside the root: `..` segments are refused outright."
  (if (or (not root) (not (file-exists? root)))
      #f
      (let* ((clean (let loop ((parts (string-split path #\/)) (out '()))
                      (cond ((null? parts) (reverse out))
                            ((member (car parts) '("" ".")) (loop (cdr parts) out))
                            ((string=? (car parts) "..") #f)
                            (else (loop (cdr parts) (cons (car parts) out)))))))
        (and clean
             (let ((full (string-join (cons root clean) "/")))
               (and (file-exists? full)
                    (not (eq? 'directory (stat:type (stat full))))
                    full))))))

(define (web-serve-asset state path)
  "One GET for a file the interface ships: the page for `/`, the file otherwise.
   Answers (status headers body), or #f when ASSETS is not set or the file is not there.

   The body is the file's bytes, not a string: an asset is whatever bytes are on disk, and
   reading it through the port's encoding makes the Content-Length disagree with what is
   written (in a non-UTF-8 locale, ERR_CONTENT_LENGTH_MISMATCH in the browser)."
  (let* ((root (web-state-assets state))
         (rel (if (string=? path "/") "index.html" path))
         (file (web-asset-path root rel)))
    (and file
         (list 200
               (list (cons "Content-Type" (web-media-type file)))
               (call-with-input-file file get-bytevector-all)))))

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
     ;; What this connection reached: the harness's own hello, kept when the handshake was
     ;; made (protocol.md §Handshake), and this build's own statement about itself under
     ;; `server` — two statements, each under its own key, neither filling in the other. A
     ;; field the harness did not state stays absent, and a build that supplied no version
     ;; answers no `server`, not an empty one.
     ((and (string=? method "GET") (string=? path "/api/peer"))
      (let* ((peer (web-state-peer state))
             (server (server-versions)))
        (values 200 '() (scm->json-string
                         (json-output (if server
                                          (append peer (list (cons "server" server)))
                                          peer))))))
     ;; The protocol, proxied: the browser names a method and its params.
     ((and (string=? method "POST") (string=? path "/api/rpc"))
      (let* ((doc (json-string->scm body))
             (call (assoc-ref doc "method"))
             (params (assoc-ref doc "params")))
        (cond
         ;; An answer to a session-request is a reply document (the request's id + a
         ;; <result> child), not a protocol method: protocol.md §Transport has no
         ;; `session-answer` method. It settles the pending request on the wire.
         ((equal? call "session-answer")
          (web-session-answer state
                              (assoc-ref params "session")
                              (assoc-ref params "id")
                              (assoc-ref params "answer"))
          (values 200 '() (scm->json-string (json-output (list (cons "sent" #t))))))
         (else
          ;; The harness answers the token a login issued (protocol.md §Admission). The
          ;; interface server stores it in an HttpOnly cookie and does not hand it to the
          ;; surface's script: the browser then presents it on the next connection, and
          ;; `serve-tab` forwards it back for the harness to honour or refuse.
          ;;
          ;; A login the harness refused arrives as { error: … }, not as a token, and sets
          ;; no cookie: a failed login leaves the browser exactly as it was.
          (let ((answer (web-json-call state call params)))
            (if (and (equal? call "access-login")
                     (string? answer)
                     (not (string-null? answer)))
                (begin
                  (values 200 (list (cons "Set-Cookie" (session-cookie-header answer)))
                          (scm->json-string (json-output answer))))
                (values 200 '() (scm->json-string (json-output answer)))))))))
     ((and (string=? method "GET") (string=? path "/api/sessions"))
      (values 200 '() (scm->json-string (json-output (web-session-list state)))))
     ;; The interface's own files: the page at `/`, and every file the interface ships.
     ;; A GET for a path that is not a route and not a file answers 404, not the page.
     ((string=? method "GET")
      (let ((asset (catch #t (lambda () (web-serve-asset state path))
                         (lambda (k . a) #f))))
        (if asset
            (apply values asset)
            (values 404 '() "not found"))))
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
      ;; HTTP counts octets, not characters, including in login requests.
      (let ((bytes (get-bytevector-n port length)))
        (unless (and (bytevector? bytes) (= length (bytevector-length bytes)))
          (error "incomplete HTTP body"))
        (set! body (utf8->string bytes))))
    (let* ((q (and target (string-index target #\?)))
           (path (if q (substring target 0 q) target))
           (query (if q (substring target (+ q 1)) "")))
      (values (or method "GET") (or path "/") query headers body))))

(define (web-body-bytes body)
  "BODY as the bytes on the wire: a bytevector as it is, a string in UTF-8, nothing empty."
  (cond ((bytevector? body) body)
        ((string? body) (string->utf8 body))
        (body (string->utf8 (format #f "~a" body)))
        (else (bytevector))))

(define (web-http-response port status headers body)
  "Write a complete HTTP/1.1 response on PORT. BODY is bytes or a string (UTF-8)."
  (let ((bytes (web-body-bytes body)))
    (format port "HTTP/1.1 ~a ~a\r\n" status
            (case status ((200) "OK") ((400) "Bad Request") ((401) "Unauthorized")
                         ((404) "Not Found") (else "Internal Server Error")))
    (for-each (lambda (h) (format port "~a: ~a\r\n" (car h) (cdr h))) headers)
    (format port "Content-Length: ~a\r\nConnection: close\r\n\r\n"
            (bytevector-length bytes))
    (put-bytevector port bytes)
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

(define (fresh-tab-handle)
  (call-with-input-file "/dev/urandom"
    (lambda (in)
      (string-concatenate
       (map (lambda (b) (format #f "~2,'0x" b))
            (bytevector->u8-list (get-bytevector-n in 24)))))
    #:binary #t))

(define (lookup-tab state headers)
  (let ((key (find (lambda (h) (string-prefix-ci? "X-Eutopia-Tab:" h)) headers)))
    (and key (with-mutex (web-state-lock state)
               (assoc-ref (web-state-tabs state)
                          (string-trim-both (substring key (+ 1 (string-index key #\:)))))))))

;; The browser session: the harness issues a token when an account is admitted
;; (protocol.md §Admission), and the interface server keeps it in an HttpOnly cookie. A
;; reload is a new socket connection with no login behind it; the cookie is what lets the
;; interface resume the account on the new connection instead of asking for the password.
(define *session-cookie* "eutopia_session")

(define (cookie-token headers)
  "The session token in HEADERS' Cookie line, or #f when there is none."
  (let ((line (find (lambda (h) (string-prefix-ci? "Cookie:" h)) headers)))
    (and line
         (let loop ((parts (string-split (string-trim-both (substring line (+ 1 (string-index line #\:)))) #\;)))
           (if (null? parts)
               #f
               (let ((pair (string-trim-both (car parts))))
                 (if (string-prefix? (string-append *session-cookie* "=") pair)
                     (string-trim-both (substring pair (+ 1 (string-length *session-cookie*))))
                     (loop (cdr parts)))))))))

(define (session-cookie-header token)
  "A Set-Cookie that stores TOKEN for this origin only."
  (format #f "~a=~a; Path=/; HttpOnly; Secure; SameSite=Strict" *session-cookie* token))

(define* (web-handle-connection state p #:optional connect-tab)
  "Serve one accepted connection. A held event stream blocks only this thread: the accept
loop goes on, so a tab's stream never stops another tab's requests."
  (define (hold-events state sid handle)
    (format p "HTTP/1.1 200 OK\r\n")
    (format p "Content-Type: text/event-stream\r\n")
    (format p "Cache-Control: no-cache\r\n")
    (format p "Connection: keep-alive\r\n\r\n")
    (force-output p)
    (let ((sub (lambda (event)
                 (catch #t
                   (lambda ()
                     ;; a session/request's id is an XML attribute on the wire; the browser
                     ;; sends it back with its answer, so the data object carries it here
                     ;; (protocol.md §Transport: id is the message's one attribute).
                     (let* ((params (json-output (assoc-ref event 'params)))
                            (params (if (and (assoc-ref event 'id)
                                             (list? params)
                                             (not (assoc "id" params)))
                                        (cons (cons "id" (assoc-ref event 'id)) params)
                                        params)))
                       (format p "event: ~a\ndata: ~a\n\n"
                               (assoc-ref event 'method)
                               (scm->json-string params)))
                     (force-output p))
                   (lambda (k . a) #f)))))
      (web-subscribe! state sid sub)
      (when handle
        (format p "event: tab/ready\ndata: ~a\n\n" (scm->json-string handle))
        (force-output p))
      (read-line p)
      (web-unsubscribe! state sid sub)))
  (define (serve-tab req-headers)
    (let* ((client (connect-tab)) (handle (fresh-tab-handle))
           (socket (web-state-input client)))
      (dynamic-wind
        (lambda ()
          (with-mutex (web-state-lock state)
            (set-web-state-tabs! state (acons handle client (web-state-tabs state)))))
        (lambda ()
          ;; A token in the cookie resumes the account this tab belongs to, before the
          ;; browser can send a request on it. The interface server holds the cookie and
          ;; forwards the token; the harness holds the decision and answers what it means,
          ;; so a token the harness no longer honours leaves the tab unauthenticated
          ;; rather than trusted.
          (let ((token (cookie-token req-headers)))
            (when token
              (catch #t
                (lambda () (web-call client "access-resume" (list (cons "token" token))))
                (lambda (k . a) #f))))
          (hold-events client #f handle))
        (lambda ()
          (with-mutex (web-state-lock state)
            (set-web-state-tabs! state
              (filter (lambda (row) (not (equal? (car row) handle)))
                      (web-state-tabs state))))
          (shutdown socket 2)
          (close-port socket)))))
  (catch #t
    (lambda ()
      (call-with-values (lambda () (web-parse-request p))
        (lambda (method path query headers body)
          (cond
           ((and (string=? method "GET") (string=? path "/events"))
            (if connect-tab (serve-tab headers)
                (hold-events state (and (string-index query #\=)
                                        (substring query (+ 1 (string-index query #\=)))) #f)))
           (else
            (call-with-values
                (lambda ()
                  (let ((client (if (and connect-tab (string-prefix? "/api/" path))
                                    (lookup-tab state headers) state)))
                    (if client ((web-state-handler client) method path query body)
                        (values 401 '() "tab is not connected"))))
              (lambda (status hdrs rbody)
                ;; The route's own Content-Type wins; only a route that named none is JSON.
                (let ((given (assoc-ref hdrs "Content-Type")))
                  (web-http-response p status
                                     (if given hdrs
                                         (cons (cons "Content-Type" "application/json") hdrs))
                                     rbody)))))))))
    (lambda (key . args) #f))
  (catch #t (lambda () (close-port p)) (lambda (k . a) #f)))

(define* (web-serve state port #:optional (host INADDR_LOOPBACK) connect-tab)
  "Serve the interface on PORT at HOST (INADDR_LOOPBACK by default: the interface and its
server are one origin, and a browser on another host reaches it through a tunnel or a
reverse proxy rather than by exposing the port). Each connection runs in its own thread, so
a held event stream blocks nobody else."
  (let ((sock (socket AF_INET SOCK_STREAM 0)))
    (setsockopt sock SOL_SOCKET SO_REUSEADDR 1)
    (bind sock AF_INET host port)
    (listen sock 64)
    (let loop ()
      (let ((client (accept sock)))
        (let ((p (car client)))
          (call-with-new-thread (lambda () (web-handle-connection state p connect-tab)))
          (loop))))))

(define (web-server state port)
  "Start the interface server in a thread. Answers the thread."
  (call-with-new-thread (lambda () (web-serve state port))))

;;; ---------------------------------------------------------------------------
;;; The component shape
;;; ---------------------------------------------------------------------------

(define (web-routes) '("/" "/events" "/api/sessions" "/api/rpc" "/api/seen" "/api/last-seen" "/api/peer"))

(define (web-handle-request state method path query body)
  ((web-state-handler state) method path query body))

;;; ---------------------------------------------------------------------------
;;; Configuration values, read from a component row or a launcher
;;; ---------------------------------------------------------------------------

(define (web-config-value config key default)
  "CONFIG's value for KEY, or DEFAULT. CONFIG is an alist, the shape a component row's
   `(config ((key value)))` carries."
  (let ((p (and (list? config) (assq key (filter pair? config)))))
    (if (and p (pair? (cdr p))) (cadr p) default)))

(define (web-host-value v)
  "A host the configuration names. No value, or the word loopback, is INADDR_LOOPBACK; the
   word any is INADDR_ANY; an address string is parsed."
  (cond ((not v) INADDR_LOOPBACK)
        ((and (string? v) (or (string=? v "loopback") (string=? v "127.0.0.1")))
         INADDR_LOOPBACK)
        ((and (string? v) (string=? v "any")) INADDR_ANY)
        ((string? v) (inet-pton AF_INET v))
        (else INADDR_LOOPBACK)))

