;;;
;;; scrollback.lisp - Terminal scrollback buffer.
;;;

(defpackage :scrollback
  (:documentation "Terminal scrollback buffer.")
  (:use :cl :dlib :collections :fatchar)
  (:export
   #:scrollback
   #:scrollback-lines
   #:scrollback-bottom
   #:scrollback-initial-size
   #:scrollback-index
   #:add-line
   #:add-lines
   #:add-blank-lines
   ))
(in-package :scrollback)

(defparameter *default-initial-size* 4000
  "Number of scrolled lines to save. if not specified.")

(defclass scrollback (ordered-collection)
  ((lines
    :initarg :lines :accessor scrollback-lines :initform #() :type vector
    :documentation "An adjustable array of lines.")
   (bottom
    :initarg :bottom :accessor scrollback-bottom :initform -1 :type fixnum
    :documentation "The end of the circular buffer.")
   (initial-size
    :initarg :initial-size :accessor scrollback-initial-size :initform nil
    :documentation "How many lines to start with."))
  (:documentation "A circular buffer of lines."))

(defmethod initialize-instance
    :after ((o scrollback) &rest initargs &key &allow-other-keys)
  "Initialize a scrollback."
  (let ((size (or (getf initargs :size)
		  (slot-value o 'initial-size)
                  *default-initial-size*)))
    (setf (slot-value o 'lines) (make-array size
					    :fill-pointer t
					    :adjustable (eq size t)))))

(defun scrollback-index (scrollback n)
  "Return the real index into scrollback for ‘n’."
  (with-slots (lines bottom) scrollback
    (if (minusp bottom)
	;; We're not full yet. Just index backward.
	n
	;; We're full, so we have to offset from the bottom.
	(if (< (+ bottom n) (length lines))
	    (+ bottom n)
	    (- n (- (length lines) bottom))))))

(defmethod oelt ((o scrollback) n)
  (aref (scrollback-lines o) (scrollback-index o n)))

(defmethod (setf oelt) (value (o scrollback) n)
  (setf (aref o (scrollback-index o n)) value))

(defmethod olength ((o scrollback))
  (length (scrollback-lines o)))

(defun add-line (scrollback item)
  "Add the line ‘item’ to the scrollback."
  (with-slots (lines bottom) scrollback
    (cond
      ((minusp bottom)
       (when (not (vector-push item lines))
	 (setf bottom 1
	       (oelt lines 0) item)))
      (t
       (setf (oelt lines bottom) item)
       (incf bottom)
       (when (>= bottom (length lines))
	 (setf bottom 0))))))

;; (defvar *empty-fs* (make-fat-string :length 0))
;;
;; (defun snip-line (grid-line)
;;   "Trim off trailing unset grid chars. Replace other NIL grid chars with space.
;; If it's all unset, just return the empty fat-string."
;;   ;; Find the last empty.
;;   (let ((last (position-if #'grid-char-c :from-end t))
;; 	copy)
;;     (if (zerop last)
;; 	*empty-fs*
;; 	(loop :for i :from 0 :below last
;; 	   :do
;; 	   (when (not (grid-char-c (aref grid-line i)))
;; 	     (when (not copy)
;; 	       (setf copy (copy-grid-string

(defun add-lines (scrollback lines-to-add)
  "Add the ‘lines-to-add’ to the ‘scrollback’. Lines should be fatchar-strings."
  (let ((last 0))
    (flet ((convert-to-span (line)
             ;; Find the last valid character
             (setf last (or (position-if #'fatchar-c line :from-end t)
			    (length line)))
             (cond
               ((or (zerop (length line)) (zerop last))
                '())
               (t
                (fatchar-string-to-span (osubseq line 0 (1+ last)))))))
      (map nil (_ (add-line scrollback (convert-to-span _)))
	   lines-to-add))))

(defun add-blank-lines (scrollback n)
  "Add ‘n’ blank lines to the ‘scrollback’."
  (loop :repeat n :do (add-line scrollback "")))

;; End
