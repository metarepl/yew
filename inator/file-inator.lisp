;;;
;;; file-inator.lisp - Inators that use files.
;;;

(defpackage :file-inator
  (:documentation "Inators that use files.")
  (:use :cl :dlib :inator :keymap :char-util :view-generic)
  (:export
   ;; Classes
   #:file-inator
   #:file-inator-file-name
   ;; Generic functions
   #:next-file
   #:previous-file
   #:done-with-files
   #:save-file
   #:save-file-as
   #:revert-file
   #:open-file
   ;; Macros
   #:with-file-list
   ;; Keymaps
   #:*default-file-inator-keymap*
   #:*default-file-inator-escape-keymap*
   #:*default-file-inator-ctrl-x-keymap*
   ))
(in-package :file-inator)

;; Keymaps are copies of the default inator ones, with our additions.

(defkeymap *default-file-inator-keymap-additions* ()
  `((,(ctrl #\x) . *default-file-inator-ctrl-x-keymap*)
    (,(meta-char #\n) . next-file)
    (,(meta-char #\p) . previous-file)
    (#\escape    . *default-file-inator-escape-keymap*)))

(defparameter *default-file-inator-keymap*
  (copy-keymap *default-inator-keymap* :name '*default-file-inator-keymap*))
(add-keymap *default-file-inator-keymap-additions*
	    *default-file-inator-keymap*)

(defparameter *default-file-inator-escape-keymap*
  (copy-keymap *default-inator-escape-keymap*
	       :name '*default-file-inator-escape-keymap*))

(defparameter *default-file-inator-escape-keymap-additions*
  (build-escape-map *default-file-inator-keymap-additions*))
(add-keymap *default-file-inator-escape-keymap-additions*
	    *default-file-inator-escape-keymap*)

(defkeymap *default-file-inator-ctrl-x-keymap* ()
  `((,(ctrl #\S)	. save-file)
    (,(ctrl #\W)	. save-file-as)
    (,(ctrl #\R)	. revert-file)
    (,(ctrl #\F)	. open-file)))

(defclass file-inator (inator)
  ((file-name
    :initarg :file-name :accessor file-inator-file-name :initform nil
    :documentation "The name of the current file being edited."))
  (:default-initargs
   :default-keymap *default-file-inator-keymap-additions*)
  (:documentation "An inator that uses files."))

;; File operations

(defgeneric next-file (file-inator)
  (:documentation "Go to the next file.")
  (:method ((inator file-inator))
    (when (find-restart 'next-file)
      (invoke-restart 'next-file))))

(defgeneric previous-file (file-inator)
  (:documentation "Go to the previous file.")
  (:method ((inator file-inator))
    (when (find-restart 'previous-file)
      (invoke-restart 'previous-file))))

(defgeneric done-with-files (file-inator)
  (:documentation "Tell the file looper we're done with it.")
  (:method ((inator file-inator))
    (when (find-restart 'done-with-files)
      (invoke-restart 'done-with-files))))

(defmethod quit ((i file-inator))
  (call-next-method)
  (done-with-files i))

(defgeneric save-file (file-inator)
  (:documentation "Save the current file."))

(defgeneric save-file-as (file-inator)
  (:documentation "Save the current file as a different name."))

(defgeneric revert-file (file-inator)
  (:documentation "Revert the current buffer"))

(defgeneric open-file (file-inator)
  (:documentation "Open a file.")
  (:method (inator)
    ;; @@@ doesn't work yet because terminal-inator:prompt would need rl
    (let ((file (prompt inator "Open file: ")))
      (handler-case
          (view file)
        (error (c)
          (message inator "Can't open file: ~a~%~a" file c))))))

;; This doesn't really have to be an inator specific thing, but it is useful
;; for them. The names of the restarts _do_ have to come from somewhere.

(defmacro with-file-list ((var list &key index (exit-at-end t))
                          &body body)
  "Evaluate the ‘body’ in a return-able loop with next-file and previous-file
restarts set up to move through the ‘list’, and ‘var’ bound to the current file.
Provide ‘index’ to use a custom index variable."
  (with-unique-names (i files len exit-p)
    (let ((%index (or index i)))
      `(let* ((,%index 0)
	      (,files (coerce ,list 'vector))
	      (,len (length ,files))
              (,exit-p ,exit-at-end)
	      ,var)
	 (block nil
           (when (not ,exit-p)
             (decf ,len)) ;; so we don't go off the end
	   (loop :while (or (not ,exit-p) (< ,%index ,len)) :do
	     (restart-case
		 (progn
		   (setf ,var (aref ,files ,%index))
		   ,@body
                   (incf ,%index))
	       (file-inator:next-file ()
		 :report "Go to the next file."
		 (when (< ,%index ,len)
		   (incf ,%index)))
	       (file-inator:previous-file ()
		 :report "Go to the previous file."
		 (when (> ,%index 0)
		   (decf ,%index)))
               (file-inator:done-with-files ()
                 (return)))))))))

;; End
