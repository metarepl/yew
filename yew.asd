;;;								-*- Lisp -*-
;;; yew.asd -- System definition for YEW
;;;

(load (merge-pathnames "leopard.lisp"
                       (or *compile-file-truename*
                           *load-truename*)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; place leopard beside the current asd file
  (load (merge-pathnames "leopard.lisp"
                         (or *compile-file-truename*
                             *load-truename*)))
  ;; exclude self from dependencies being loaded or blow the stack
  (setf leopard:*self* (or *load-truename*
                           *compile-file-truename*))
  ;; other settings
  (setf leopard:*verbosity* :warnings)

  ;; maybe the package does not exist when the reader sees it so we use symbol call
  ;; find and load all asd below here
  ;; (uiop:symbol-call :leopard 'run)

  (leopard:run)
  )

(in-package :asdf-user)

(asdf:defsystem "yew"
  :description "Is this a lisp machine or a goddamn jungle"
  :author "RIP Nibby Nebbulous <nibbula -(. @ .)- gmail.com> RIP"
  :license "GPL-3.0-only"
  :version (:read-file-form "VERSION.txt")
  :long-description "You wouldn't dare to enter here you have been warned"
  :in-order-to ((asdf:test-op (asdf:test-op "yew/tests")))
  :depends-on  #.(leopard:used-system-names))
