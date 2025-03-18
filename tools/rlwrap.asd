;;;								-*- Lisp -*-
;;; rlwrap.asd - System definition for rlwrap
;;;

(defsystem rlwrap
  :name               "rlwrap"
  :description        "Run a program adding input line editing."
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control     :git
  :long-description   "Run a program adding input line editing."
  :depends-on (:dlib :opsys :terminal :terminal-ansi :ansi-terminal :rl
               :lisp-term :unicode :lish)
  :components
  ((:file "rlwrap")))
