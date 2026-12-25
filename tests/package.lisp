(defpackage #:tui-protocol/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:tui #:tui-protocol) (#:tp #:terminal-protocol)
                    (#:tl #:terminal-backend-lisp)))
(in-package #:tui-protocol/tests)

(defun octets (s) (encoding-protocol:encode-utf-8 s))

(defmacro with-emulator ((var cols rows) &body body)
  `(tp:with-terminal (,var :backend (make-instance 'tl:lisp-backend) :cols ,cols :rows ,rows)
     ,@body))
