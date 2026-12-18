;;;								-*- Lisp -*-
;;; branch-deblarg.asd -- System definition for a branch of yew
;;;

(defsystem "branch-deblarg"
  :name               "branch-deblarg"
  :description        "a bug creeps into deblarg"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
  :licence            "GPL-3.0-only"
  :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on (;; systems of yew
               "deblarg"
               "source-path")
    ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-deblarg-test)))
  )
