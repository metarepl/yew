;;;								-*- Lisp -*-
;;; branch-iof.asd -- System definition for a branch of yew
;;;

(defsystem "branch-iof"
  :name               "branch-iof"
  :description        "for flies"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
  :licence            "GPL-3.0-only"
  :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on
  (;; systems of yew
   :dtt
   :export-table
   :file-format
   :filter-stream
   :font
   :font-pcf
   :glob
   :libmagic
   :magic
   :pipe-buffer
   ;; :read-table ;; asd file is dead
   :utf8b-stream)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-iof-test)))
  ;; :filter-stream-test
  ;; :glob-test
  ;; :pipe-buffer-test
  )
