;;;								-*- Lisp -*-
;;; font-pcf.asd - System definition for font-pcf
;;;

(defsystem font-pcf
  :name               "font-pcf"
  :description        "PCF font files"
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control     :git
  :long-description   "PCF font files"
  :depends-on (:dlib :file-format :font)
  :components
  ((:file "font-pcf")))
