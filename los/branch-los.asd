;;;								-*- Lisp -*-
;;; branch-los.asd -- System definition for a branch of yew
;;;

(defsystem branch-los
  :name               "branch-los"
    :description        "a lost cat wandered into los"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
  (;; systems of yew
   :apropos
   :basename
   :cal
   :cat
   :clear
   :cut
   :date
   :df
   :dirname
   :du
   :dump
   :file
   :find
   :finfo
   :free
   :getconf
   :grep
   :groups
   :head
   :id
   :locate
   :los-config
   :los-util
   :ls
   :man
   :mkdir
   :nice
   :ps
   :renice
   :resize
   :result
   :rm
   :sed
   :slowcat
   :slurp
   :snip
   :sort
   :sort-by
   :stat
   :strings
   :stty
   :tail
   :tee
   :touch
   :tr
   :tty
   :uname
   :uniq
   :unzip
   :uptime
   :w
   :wc
   :where
   :who)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-los-test)))
  )
