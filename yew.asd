;;;								-*- Lisp -*-
;;; yew.asd -- System definition for YEW
;;;

(defsystem yew
    :name               "yew"
    :description        "is this a lisp machine or a goddamn jungle"
    ;;:version            "0.1.0"
    :version		(:read-file-form "version.lisp")
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> RIP"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "You wouldn't dare to enter here. you have been warned"
    :depends-on
    (;; branches of yew
     :branch-deblarg
     :branch-doc
     :branch-image
     :branch-inator
     :branch-io
     :branch-iof
     :branch-lib
     :branch-los
     :branch-opsys
     :branch-rl
     :branch-syntax
     :branch-terminal
     :branch-tools
     :branch-unicode)
    ;; :in-order-to ((asdf:test-op (asdf:test-op :yew-test)))
  )
