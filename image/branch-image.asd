;;;								-*- Lisp -*-
;;; branch-image.asd -- System definition for a branch of yew
;;;

(defsystem "branch-image"
  :name               "branch-image"
    :description        "the sand drifts into the image"
    :author             "Nibby Nebbulous <nibbula -(. @ .)- gmail.com> May God have mercy on his soul"
    :licence            "GPL-3.0-only"
    :source-control	:git
    :long-description   "Well how would you have made sense of all this?"
    :depends-on
    (;; systems of yew
     :image
     :image-gif
     :image-jpeg
     :image-ops
     :image-png
     :image-tiff
     :image-xbm)
    ;; :in-order-to ((asdf:test-op (asdf:test-op :branch-image-test)))
  )
