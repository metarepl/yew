;;;								-*- Lisp -*-
;;; branch-tools.asd -- System definition for a branch of yew
;;;

(defsystem branch-tools
  :name               "branch-tools"
    :description        "crudely fashioned bronze tools"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
  (;; systems of yew
   :altchar
   :char-picker
   :chart
   :checksum
   :color-hash
   :dired
   ;; :imgcat ;; not real
   :md5sum
   :pager
   :pick-hist
   :print-table
   :puca
   :qlip
   :ql-stats
   :rlwrap
   :test
   :tiny-repl
   :view
   :view-audio
   ;; :view-chart ;; not real
   :view-code
   :view-html
   :view-image
   :view-image-fb
   :view-image-popi
   :view-image-x11
   :view-json
   :view-lisp
   :view-org
   :view-table
   :view-tree
   :view-video
   :xterm-control)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-tools-test)))
  )
