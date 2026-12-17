;;;								-*- Lisp -*-
;;; branch-io.asd -- System definition for a branch of yew
;;;

(defsystem branch-io
  :name               "branch-io"
    :description        "into io i go"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :color-stripe
     :completion
     :curses
     :curses-test
     :fatchar-io
     :fui
     :grout
     :grout-test
     :keymap
     :keysyms
     :linux-console
     :linux-fb
     :linux-fb-test
     :renderp
     :style
     :table-html-renderer
     :table-print
     :terminal-table
     :theme
     :theme-default
     :unipose)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-io-test)))
  )
