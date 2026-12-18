;;;								-*- Lisp -*-
;;; yew.asd -- System definition for YEW
;;;

;;; best practices, here so you can ignore them just for now
;;; https://gitlab.common-lisp.net/asdf/asdf/blob/master/doc/best_practices.md

(eval-when (:compile-toplevel :load-toplevel :execute)

  (print "BEWARE OF THE LEOPARD")

  ;; &&& maybe put these defs in own package?

  (defparameter *invoking-asd* (or *compile-file-truename*
                                   *load-truename*))
  (defparameter *system-root-dir* (uiop:pathname-directory-pathname *invoking-asd*))

  (defparameter *all-top-asd-files*
    (asdf/source-registry:collect-asds-in-directory
     *system-root-dir*
     (lambda (x) (identity x))))

  ;; (print "====setup")
  ;; (print *invoking-asd*)
  ;; (print *system-root-dir*)
  ;; (print *all-top-asd-files*)

  ;; (print "====before set")
  ;; (print asdf:*source-registry-parameter*)

  ;; (print "====set")

  (asdf:initialize-source-registry
   `(:source-registry
     ;; :ignore-inherited-configuration
     :inherit-configuration
     (:directory (:here))
     (:include (:here "asdf.conf"))))
  ;; ,(merge-pathnames "asdf.conf" *system-root-dir*)

  ;; (print "====after set")
  ;; (print asdf:*source-registry-parameter*)

  )

(in-package :asdf-user)

(asdf:defsystem "yew"
  :description "You wouldn't dare enter here"
  :author "RIP Nibby Nebbulous <nibbula -(. @ .)- gmail.com> RIP"
  :license "GPL-3.0-only"
  :version (:read-file-form "VERSION.txt")
  :long-description "Is this a lisp machine or a goddamn jungle"
  ;; :in-order-to ((asdf:test-op (asdf:test-op "yew/tests")))
  :depends-on  ("branch-deblarg"
                "branch-doc"
                "branch-image"
                "branch-inator"
                "branch-io"
                "branch-iof"
                "branch-lib"
                "branch-lish"
                "branch-los"
                "branch-opsys"
                "branch-rl"
                "branch-syntax"
                "branch-terminal"
                "branch-tools"
                "branch-unicode"))
