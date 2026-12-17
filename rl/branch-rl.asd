;;;								-*- Lisp -*-
;;; branch-rl.asd -- System definition for a branch of yew
;;;

(defsystem branch-rl
  :name               "branch-rl"
    :description        "the ricky ticky tavy rl"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
  :licence            "GPL-3.0-only"
  :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on
  (;; systems of yew
   :rl
   :rl-config
   :rl-widget)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-rl-test)))
  )
