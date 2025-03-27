;;;
;;; file-format.lisp - Generic file formats.
;;;

(defpackage :file-format
  (:documentation
"Generic file formats.

Formats should be subclassed from ‘file-format’ and provide values for all
of it's slots.

ASDF systems should be named <category>-<format-tag>, which probably means
one should have a couple of files like:
  <category>-<format-tag>.lisp
  <category>-<format-tag>.asd

Formats should call ‘register-file-format’ when loaded.

Formats should at least provide methods for one of reading or writing,
so either ‘read-file-format’ and ‘read-file-synopsis-format’,
or ‘write-file-format’. Of course it is nice to have methods for both reading
and writing.
")
  (:use :cl :dlib :magic)
  (:export
   #:file-format
   #:*file-formats*
   #:find-file-format
   #:register-file-format
   #:guess-file-format
   #:guess-registered-file-type
   #:read-file-format
   #:write-file-format
   #:unknown-file-type
   #:read-file
   #:read-file-synopsis
   #:write-file
   ))
(in-package :file-format)

(defclass file-format ()
  ((name
    :initarg :name :accessor file-format-name
    :documentation "Name of the format.")
   (description
    :initarg :description :accessor file-format-description
    :documentation "Description of the format.")
   (extensions
    :initarg :extensions :accessor file-format-extensions
    :type list :initform nil
    :documentation "List of file name extensions associated with the format.")
   (mime-types
    :initarg :mime-types :accessor file-format-mime-types
    :type list :initform nil
    :documentation "List of MIME types associated with the format."))
  (:documentation "Storage format of something."))

(defvar *file-formats* nil
  "List of known files formats.")

(defun find-file-format (type &key by)
  "Find a file format. ‘by’ is one of :tag :mime :ext. If ‘by’ isn't specified,
we try to figure it out."
  (ecase by
    (:tag  (cdr (find type *file-formats* :key #'car)))
    (:mime (cdr (find type *file-formats*
		      :test (lambda (a b) (find a b :test #'equalp))
		      :key (_ (file-format-mime-types (cdr _))))))
    (:ext  (cdr (find type *file-formats*
		      :test (lambda (a b) (find a b :test #'equalp))
		      :key (_ (file-format-extensions (cdr _))))))
    ((nil)
     (typecase type
       (file-format type)
       (keyword (or (cdr (find type *file-formats* :key #'car))
		    (find-file-format (string type) :by :ext)
		    (find-file-format (string type) :by :mime)))
       (string
	(or (find-file-format (string type) :by :ext)
	    (find-file-format (string type) :by :mime)))
       (t (find-file-format (string type) :by :tag))))))

(defun register-file-format (tag object)
  "Register the file format ‘object’ to be findable with ‘tag’."
  (pushnew (cons tag object) *file-formats* :key #'car))

(defgeneric guess-file-format (thing format)
  (:documentation "Return true if we guess that ‘thing’ is in ‘format’."))

(defun coerce-to-stream-or-filename (thing)
  (typecase thing
    ((vector (unsigned-byte 8))
     (flexi-streams:make-flexi-stream   ; @@@ get rid of dependency
      (flexi-streams:make-in-memory-input-stream thing)
      ;; :element-type '(unsigned-byte 8)
      ))
    (t thing)))

(defun guess-registered-file-type (thing)
  "Return the guessed format of ‘thing’, from the registered file formats."
  (block nil
    (loop :for (nil . obj) :in *file-formats* ;; actually (tag . obj)
       :do
       (when (guess-file-format (coerce-to-stream-or-filename thing) obj)
	 (return obj)))))

(defparameter *known-file-types*
  '((:image (:jpeg :png :gif :tiff :xbm))
    (:font (:pcf)))
  "List of pre-known file format tags.")

(defun find-category (format)
  (or (loop :for (category name-list) :in *known-file-types*
            :when (find format name-list)
            :return category)
      (loop :for (name . obj) :in *known-file-types*
            :when (eq format name)
            ;; Assume the first category is okay.
            :return (first (split-sequence
                            #\/ (first (file-format-mime-types obj)))))))

(defun format-file-name (category format-tag)
;;               /\      /\
;;              (  `----'  )
  (format nil "~(~a~)-~(~a~)" category format-tag))
;;                   db
;;                 \____/

(defun load-file-format (format-tag &key quiet category)
  (let ((cat (or category (find-category format-tag))))
    ;; @@@ error if we don't have a category??
    (handler-case
      (progn
	#+quicklisp (ql:quickload (format-file-name cat format-tag)
				  :silent quiet)
	#-quicklisp
	(asdf:load-system (format-file-name cat format-tag)
			  :verbose (not quiet)))
      ((or #+quicklisp ql:system-not-found
	   asdf:missing-component) ()
        (cerror "Skip the file."
	        'unknown-file-type
	        :format-arguments `(nil ,format-tag))))))

(defun load-known-formats (&key quiet)
  "Load all the file formats we know about. This is useful to make sure
‘read-file’ knows about all the formats."
  (loop :for category :in *known-file-types* :do
    (loop :for tag :in (second category) :do
      (load-file-format tag :quiet quiet :category category))))

(defgeneric read-file-format (file format)
  (:documentation "Read a ‘file’ or stream with specific ‘format’."))

(defgeneric read-file-synopsis-format (file format)
  (:documentation
   "Read a synopsis of an object from ‘file’ or stream with a specific ‘format’."))

(define-condition unknown-file-type (simple-error) ()
  (:default-initargs
   ;;:format-control "~s is an object type ~a, which I don't know how to handle."
   :format-control "I don't know how to handle a file type of ~*~a."
    ))

;; @@@ this needs work to search all categories
(defun read-file-with-function (file-or-stream function)
  "Try to read ‘file-or-stream’ as an object. Return an object that contains the
read content, and an ‘file-format’ if we're successful. It tries to guess the
format, but it might help if the format is loaded already. Otherwise it tries
to load a guessed format. It signals unknown-file-type or non--file, if
it can't figure it out."
  (let* (array
	 (thing (typecase file-or-stream
		  (string (pathname (nos:quote-filename file-or-stream)))
		  (pathname file-or-stream)
		  (stream
		   (coerce-to-stream-or-filename
		    (setf array
			  (flexi-streams:with-output-to-sequence
			      (str :element-type '(unsigned-byte 8))
			    (copy-stream file-or-stream str :errorp nil
					 :element-type '(unsigned-byte 8))))))
		  (t file-or-stream))) 	; hope it's okay?
	 type format)
    (flet ((read-it ()
	     (funcall function thing format)))
      (cond
	;; First let the registered formats try guessing.
	((setf format (guess-registered-file-type (or array thing)))
	 (values (read-it) format))
	;; Then try the system guesser, and autoloading the format.
	((setf type (cond
		      (array (guess-content-type array))
		      (thing (guess-file-type thing))
		      (t (error "neither thing or array"))))
         ;; Verify the category is what we think? @@@ Is this useful?
         (when (and (find-category format)
                    (not (equal (content-type-category type)
                                (find-category format))))
           (cerror "Skip the object."
		   'unknown-file-type
		   :format-arguments `(,thing #| file-or-stream |#
				       ,(content-type-name type))))
	 (when (not (setf format (find-file-format
				  (s+ (content-type-category type) "/"
				      (content-type-name type))
				  :by :mime)))
	   ;; Try to autoload
	   (load-file-format (content-type-name type)
                             :category (content-type-category type))
	   ;; And look for it registered again.
	   (setf format (find-file-format
			 (s+ (content-type-category type) "/"
			     (content-type-name type))
			 :by :mime)))
	 (if format
	     (values (read-it) format)
	     (cerror "Skip the object."
		     'unknown-file-type
		     :format-arguments `(,thing #| file-or-stream |#
					 ,(content-type-name type)))))
	(t
	 (cerror "Skip the file"
		 ;; 'non-image-file
		 'unknown-file-type
		 :format-arguments `(,thing #|file-or-stream|#)))))))

(defun read-file (file-or-stream)
  "Try to read ‘file-or-stream’ as an object. Return the object, and an
‘file-format’, if we're successful. It tries to guess the format, but it might
help if the format is loaded already. Otherwise it tries to load a guessed
format. It signals unknown-file-type if it can't figure it out."
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (read-file-with-function file-or-stream #'read-file-format))

(defun read-file-synopsis (file-or-stream)
  "Try to read a synopsis of the object in ‘file-or-stream’. Return an object
of the normal class but without the content data, and a ‘file-format’ if we're
successful. It tries to guess the format, but it might help if the format is
loaded already. Otherwise it tries to load a guessed format. It signals
unknown-file-type if it can't figure it out."
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (read-file-with-function file-or-stream #'read-file-synopsis-format))

(defgeneric write-file-format (object stream format)
  (:documentation "Write an ‘object’ to ‘stream’ with specific ‘format’."))

(defun write-file (object file-or-stream format)
  "Try to write ‘object’ to ‘file-or-stream’ in ‘format’. Signal an error if we
fail, which, among other possiblities, will be unknown-file-type if format isn't
a known type, or a file-error if we can't open it."
  (let ((real-format (find-file-format format)))
    (if (not real-format)
	(progn
	  ;; Try to autoloading
	  (load-file-format (string-downcase format))
	  (when (not (setf real-format (find-file-format format)))
	    (cerror "Skip the object."
		    'unknown-file-type
		    :format-arguments `(,file-or-stream ,format))))
	(typecase file-or-stream
	  ((or pathname string)
	   (with-open-file (stream file-or-stream
				   :direction :output
				   :if-does-not-exist :create
				   :element-type '(unsigned-byte 8))
	     (write-file-format object stream format)))
	  (stream
	   ;; @@@ make sure it's a binary stream or convert it with flexistreams
	   ;; like above?
	   (write-file-format object file-or-stream format))))))

;; End
