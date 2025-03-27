;;;								-*- Lisp -*-
;;; file-format.asd - System definition for file-format
;;;

(defsystem file-format
  :name               "file-format"
  :description        "Generic file formats."
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control     :git
  :long-description   "Generic file formats."
  :depends-on (:dlib :magic :flexi-streams)
  :components
  ((:file "file-format")))
