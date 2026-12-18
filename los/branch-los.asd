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
   ;; :date ;; asd is not real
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
   ;; :head ;; asd is not real
   :id
   :locate
   :los-config
   :los-util
   :ls
   :man
   :mkdir
   :nice
   :ps
   ;; :renice ;; asd is not real
   :resize
   :result
   :rm
   :sed
   :slowcat
   ;; :slurp ;; s not real
   :snip
   :sort
   :sort-by
   ;; :stat ;; not real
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
   ;; :uptime ;; not real
   ;; :w ;; nor
   :wc
   :where
   :who)
  ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-los-test)))
  )
