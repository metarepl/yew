;;;								-*- Lisp -*-
;;; font.asd - System definition for font
;;;

(defsystem font
  :name               "font"
  :description        "Generic fonts."
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control     :git
  :long-description   "Generic fonts."
  :depends-on (:file-format)
  :components
  ((:file "font")))
