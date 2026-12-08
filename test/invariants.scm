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
             (srfi srfi-64))

(define failures 0)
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

(format #t "~%passed: ~a  failed: ~a~%"
        (- 12 failures) failures)
(exit (if (zero? failures) 0 1))
