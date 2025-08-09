;;;								-*- Lisp -*-
;;; scrollback.asd - System definition for scrollback
;;;

(defsystem scrollback
  :name               "scrollback"
  :description        "Scrollback buffer for terminals."
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control     :git
  :long-description   "Scrollback buffer for terminals."
  :depends-on (:dlib :collections :fatchar)
  :components
  ((:file "scrollback")))
