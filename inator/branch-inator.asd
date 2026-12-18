;;;								-*- Lisp -*-
;;; branch-inator.asd -- System definition for a branch of yew
;;;

(defsystem "branch-inator"
  :name               "branch-inator"
    :description        "vines growing into inator"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :curses-inator
     :fancy-inator
     :file-inator
     :inator
     :pick-list
     :spot
     :table-viewer
     :terminal-inator
     :tree-editor
     :tree-viewer
     :view-generic)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-inator-test)))
  )
