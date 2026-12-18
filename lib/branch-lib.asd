;;;								-*- Lisp -*-
;;; branch-lib.asd -- System definition for a branch of yew
;;;

(defsystem "branch-lib"
  :name               "branch-lib"
  :description        "a wet limb into lib"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
  :licence            "GPL-3.0-only"
  :source-control	:git
  :long-description   "Well how would you have made sense of all this?"
  :depends-on
  (;; systems of yew
   :calendar
   :char-util
   :collections
   :collections-l2
   :color-names
   :compound-string
   :config
   :dbase64
   :dcolor
   :dgray
   :dlib
   :dlib-interactive
   :dlib-misc
   :dl-list
   :dtime
   :fatchar
   :locale
   :locale-data
   :ochar
   :options
   :ostring
   :parse-util
   :prefix-tree
   :stretchy
   :string-expand
   :table)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-lib-test)))
  ;; :dbase64-test
  ;; :dcolor-test
  ;; :dlib-misc-test
  ;; :dlib-test
  ;; :dl-list-test
  ;; :dtime-test
  ;; :parse-util-test
  ;; :prefix-tree-test
  ;; :stretchy-test
  )
