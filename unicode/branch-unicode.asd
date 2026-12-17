;;;								-*- Lisp -*-
;;; branch-unicode.asd -- System definition for a branch of yew
;;;

(defsystem branch-unicode
  :name               "branch-unicode"
    :description        "you did not see a unicode, they dont exist"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :extract
     :unicode
     :unicode-test)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-unicode-test)))
  )
