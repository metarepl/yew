;;;
;;; font.lisp - Generic fonts.
;;;

(defpackage :font
  (:documentation "Generic fonts.")
  (:use :cl :file-format)
  (:export
   #:font
   #:font-name
   #:font-glyph
   #:read-font
   #:write-font
   ))
(in-package :font)

(defclass font ()
  ((name
    :initarg :name :accessor font-name
    :documentation "Name of the font.")
   (glyph
    :initarg :glyph :accessor font-glyph :type hash-table
    :initform (make-hash-table :size 128) ; @@@ measure
    :documentation "Hash table of character glyphs by character code."))
  (:documentation "A generic set of character glyphs."))

(defun make-font (&rest args)
  "Make a font. ‘args’ are keys passed to make-instance."
  (apply #'make-instance 'font args))

(defclass font-format (file-format)
  ()
  (:documentation "Storage format of a font."))

;; (defun read-font (font file-or-stream)
;;   (read-file font file-or-stream))

;; (defun write-font (font file-or-stream)
;;   (write-file font file-or-stream))

;; End
