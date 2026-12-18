;;;								-*- Lisp -*-
;;; yew.asd -- System definition for YEW
;;;

;;; best practices, here so you can ignore them just for now
;;; https://gitlab.common-lisp.net/asdf/asdf/blob/master/doc/best_practices.md

(eval-when (:compile-toplevel :load-toplevel :execute)
  )

(print "BEWARE OF THE LEOPARD")

(defpackage :leopard
  (:use #:common-lisp)
  (:export :*invoking-asd*
           :*system-root-dir*
           :*all-top-asd-files*
           :*all-sub-asd-files*))

(in-package :leopard)

(defparameter *invoking-asd* (or *compile-file-truename*
                                 *load-truename*))

*package*
(defparameter *system-root-dir* (uiop:pathname-directory-pathname *invoking-asd*))

(defparameter *all-top-asd-files*
  (asdf/source-registry:collect-asds-in-directory
   *system-root-dir*
   (lambda (x) (identity x))))

(defparameter *all-sub-asd-files* nil)
(asdf/source-registry:collect-sub*directories-asd-files
 *system-root-dir*
 :collect (lambda (x) (pushnew
                       (enough-namestring x *system-root-dir* )
                       *all-sub-asd-files* :test #'string=))
 :ignore-cache t)
(setf *all-sub-asd-files* (reverse *all-sub-asd-files*))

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

  ;; (print "====after set")
  ;; (print asdf:*source-registry-parameter*)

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
