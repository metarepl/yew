;;;
;;; unix/filesystem2.lisp - Unix interface to files and filesystems second file
;;;

(in-package :opsys-unix)

(declaim #.`(optimize ,.(getf opsys-config::*config* :optimization-settings)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro with-temporary-thing ((thing-name thing-fd
				   &key prefix
				     (length *default-random-length*)
				     suffix dirp parent
				     cleanup remove (flags 0))
				  &body body)
    #.(format nil *temp-doc* ;; see filesystem1.lisp for *temp-doc*
	      "an open temporary file or directory"
 "‘thing-name’  A symbol which will be set to the the name.
  ‘thing-fd’    A symbol which will be set to an open file descriptor.")
    (with-names (%prefix %suffix %parent %cleanup %dirp parent-fd #|pid|#)
      (let* ((name (or thing-name (gensym "NAME")))
	     (fd   (or thing-fd  (gensym "FD")))
	     (remove-clause
	       (when remove
		 ;; @@@ It might be nice to have a restart, but should we really
		 ;; move doing rm:rmdir in here or on a restart?
		 `((syscall (posix-unlinkat ,parent-fd ,name
					    (if ,%dirp +AT-REMOVEDIR+ 0)))))))
	`(let ((,%prefix (or ,prefix ""))
	       (,%suffix ,suffix)
	       (,%parent ,parent)
	       (,%cleanup ,cleanup)
	       (,%dirp ,dirp)
	       ;; (,pid (ash (getpid) 32))
	       (,parent-fd -1)
	       (,name)
	       (,fd -1))
	   (when (null ,%parent)
	     (setf ,%parent (if (%path-absolute-p ,%prefix)
				"/"
				(uos:current-directory))))
	   (unwind-protect
	      (progn
		(setf ,parent-fd (syscall (posix-open ,%parent
						      #+linux +O_PATH+
						      #-linux 0
						      0)))
		(multiple-value-setq (,name ,fd)
		  (random-open ,parent-fd ,%prefix (ash (getpid) 32) #|,pid|#
			       :dirp ,%dirp
			       :suffix ,%suffix
			       :flags ,flags
			       :random-length ,length))
		,@body)
	     (when ,%cleanup
	       (funcall ,%cleanup ,fd ,parent-fd))
	     ,@remove-clause
	     (when (and ,fd (/= ,fd -1))
	       (syscall (posix-close ,fd)))
	     (when (/= ,parent-fd -1)
	       (syscall (posix-close ,parent-fd))))))))

;; @@@ Consider making it easy to openat an os-stream.
;; @@@ Consider how to use both a name and fd. I guess you could just use
;; with-temporary-thing directly.
  (defmacro with-temporary-directory ((dir-var
				       &key prefix suffix parent as-fd cleanup
					 (remove t) (flags 0) length)
				      &body body)
    #.(format nil *temp-doc*
	      "a temporary directory created"
"‘dir-var’   A symbol which will be set to the the name or file descriptor.")
    `(with-temporary-thing (,@(if as-fd (list nil dir-var) (list dir-var nil))
			    :prefix ,prefix :suffix ,suffix :parent ,parent
			    :cleanup ,cleanup :remove ,remove :flags ,flags
			    :length ,length :dirp t)
       ,@body))

  (defmacro with-temporary-file ((file-var
				  &key prefix suffix parent as-fd cleanup
				    (remove t) (flags 0) length)
				 &body body)
    #.(format nil *temp-doc*
	      "a temporary file"
"‘file-var’   A symbol which will be set to the the name or file descriptor.")
    `(with-temporary-thing (,@(if as-fd (list nil file-var) (list file-var nil))
			    :prefix ,prefix :suffix ,suffix :parent ,parent
			    :cleanup ,cleanup :remove ,remove :flags ,flags
			    :length ,length)
       ,@body)))

(defun mkdtemp (template)
  "Something like POSIX mkdtemp. Using this has various problems. It's
recommended to use with-temporary-directory instead."
  (with-temporary-directory (name :prefix template :remove nil)
    name))

(defun mkstemp (template)
  "Something like POSIX mkstemp. Using this has various problems. It's
recommended to use with-temporary-file instead."
  (with-temporary-file (name :prefix template :remove nil)
    name))

(defun mkostemp (template flags)
  "Something like POSIX mkostemp. Using this has various problems. It's
recommended to use with-temporary-file instead."
  (with-temporary-file (name :prefix template :remove nil :flags flags)
    name))

(defun mkstemps (template suffixlen)
  "Something like POSIX mkstemps. Using this has various problems. It's
recommended to use with-temporary-file instead."
  (let ((end (- (length template) suffixlen)))
    (with-temporary-file (name :prefix (subseq template 0 (- end 6))
			       :remove nil
			       :suffix (subseq template end)
			       :remove nil)
      name)))

(defun mkostemps (template suffixlen flags)
  "Something like POSIX mkostemps. Using this has various problems. It's
recommended to use with-temporary-file instead."
  (let ((end (- (length template) suffixlen)))
    (with-temporary-file (name :prefix (subseq template 0 (- end 6))
			       :remove nil
			       :suffix (subseq template end)
			       :remove nil
			       :flags flags)
      name)))

;; End
