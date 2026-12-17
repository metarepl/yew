;;;								-*- Lisp -*-
;;; branch-opsys.asd -- System definition for a branch of yew
;;;

(defsystem branch-opsys
  :name               "branch-opsys"
    :description        "the sixth serpent slides into opsys"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :opsys
     :opsys-config
     :opsys-test
     :opsys-unix-test)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-opsys-test)))
  )
