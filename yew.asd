;;;								-*- Lisp -*-
;;; yew.asd -- System definition for YEW
;;;

;;; best practices, here so you can ignore them just for now
;;; https://gitlab.common-lisp.net/asdf/asdf/blob/master/doc/best_practices.md

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; actually dont
  )

(print "BEWARE OF THE LEOPARD")

(defpackage :leopard
  (:use #:common-lisp)
  (:documentation "Hunts in the yew to find every subsystem for asdf.
Very sorry, but it is going to mangle your source-registry-parameter.
You can recover it from leopard:*source-registry-parameter-original*
asdf.conf sets a separate tree on all the branches of yew.
Maybe the leopard will go away someday, for now the yew susbsytems are too numerous to apply asdf best practices.")
  (:export :*invoking-asd*
           :*system-root-dir*
           :*source-registry-parameter-original*
           :*all-top-asd-files*
           :*all-sub-asd-files*))

(in-package :leopard)

(defvar *source-registry-parameter-original*
  asdf:*source-registry-parameter*
  "before leopard got it")

;; (print "====before set")
;; (print *source-registry-parameter-original*)

(defparameter *invoking-asd* (or *compile-file-truename*
                                 *load-truename*)
  "the asd file that invoked leopard")

(defparameter *system-root-dir* (uiop:pathname-directory-pathname *invoking-asd*)
  "parent dir of invoking-asdf
should contain asdf.conf which configures asdf to tree into branches to find susbsystems")

(defparameter *all-top-asd-files*
  (asdf/source-registry:collect-asds-in-directory
   *system-root-dir*
   (lambda (x) (identity x))))

(defparameter *all-sub-asd-files* nil
  "all asd files as found by asdf recursing below the system-root-dir")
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
  :description "you wouldnt dare"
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
