;;;								-*- Lisp -*-
;;; branch-syntax.asd -- System definition for a branch of yew
;;;

(defsystem branch-syntax
  :name               "branch-syntax"
    :description        "its a trap"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on
  (;; systems of yew
   :reader-ext
   :syntax
   :syntax-lisp
   :syntax-lisp-test)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-syntax-test)))
  )
