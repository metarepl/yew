;;;								-*- Lisp -*-
;;; branch-lish.asd -- System definition for a branch of yew
;;;

(defsystem "branch-lish"
  :name               "branch-lish"
  :description        "lish-is-some-holy.sh"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
  :licence            "GPL-3.0-only"
  :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on (;; systems of yew
               "lish-config"
               "lish-test"
               "lish")
    ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-lish-test)))
  )
