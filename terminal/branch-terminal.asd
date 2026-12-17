;;;								-*- Lisp -*-
;;; branch-terminal.asd -- System definition for a branch of yew
;;;

(defsystem branch-terminal
  :name               "branch-terminal"
    :description        "terminal like we plug into it or terminal like the dr looks sad?"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :ansi
     :ansi-terminal
     :grid
     :lisp-term
     :scrollback
     :terminal-ansi
     :terminal
     :terminal-config
     :terminal-crunch
     :terminal-crunch-test
     :terminal-curses
     :terminal-dumb
     :terminal-dumb-color
     :terminal-ms
     :terminal-null
     :terminal-test
     :terminal-utils
     :terminal-x11)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-terminal-test)))
  )
