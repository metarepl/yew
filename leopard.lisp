;;;								-*- Lisp -*-
;;; leopard.lisp -- finds every .asd in this tree. eats some of them

;;; best practices, here so you can ignore them just for now
;;; https://gitlab.common-lisp.net/asdf/asdf/blob/master/doc/best_practices.md

;;;   SETUP     an example asd file at top of hierarchy of systems

#|
;; doing this first allows the package to exist
;; not sure yet the exact reason why the duplication helps with fresh images.
(load (merge-pathnames "leopard.lisp"
(or *compile-file-truename*
*load-truename*)))

(eval-when (:compile-toplevel :load-toplevel :execute)
;; place leopard beside the current asd file
(load (merge-pathnames "leopard.lisp"
(or *compile-file-truename*
*load-truename*)))
;; exclude self from dependencies being loaded or blow the stack
(setf leopard:*self* (or *load-truename*
*compile-file-truename*))
;; other settings
(setf leopard:*verbosity* :warnings)

;; maybe the package does not exist when the reader sees it so we use symbol call, but how to set params?
;; find and load all asd below here
;; (uiop:symbol-call :leopard 'run)

;; maybe the package does exist then its easy
(leopard:run))

(in-package :asdf-user)

(asdf:defsystem "yew"
  :description "You wouldn't dare enter here"
  :author "RIP Nibby Nebbulous <nibbula -(. @ .)- gmail.com> RIP"
  :license "GPL-3.0-only"
  :version (:read-file-form "VERSION.txt")
  :long-description "Is this a lisp machine or a goddamn jungle"
  :in-order-to ((asdf:test-op (asdf:test-op "yew/tests")))
  :depends-on  #.(leopard:used-system-names))
|#

;;;   SCAN      when asdf loads the invoking asd file, leopard will
;;;             walk the directory tree below this file
;;;             pruning dirs first:
;;;             (*excluded-dirs* *skip-dir-predicates*)
;;;             collecting .asd files
;;;   FILTER    subset after collection:
;;;             (*excluded-systems* *reject-predicates*)
;;;             ensure the invoking asd file is added to excluded-systems
;;;             then subset with *keep-predicates*
;;;   LOAD      asdf:load-asd each survivor (with retries for ordering problems)
;;;
;;;   INSPECT   afterwards with (leopard:report) or (leopard:print-report).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (uiop:define-package :leopard
    (:use :cl)
    (:export #:*verbosity*
             #:*self*
             #:*warn-on-load*
             #:*excluded-systems*
             #:*excluded-dirs*
             #:*skip-dir-predicates*
             #:*reject-predicates*
             #:*keep-predicates*
             #:asd
             #:asd-p
             #:asd-path
             #:asd-relative
             #:asd-name
             #:asd-status
             #:asd-reason
             #:dot-dir-p
             #:make-regex-predicate
             #:make-substring-predicate
             #:run
             #:found-asds
             #:used-system-names
             #:report
             #:print-report)))

(in-package :leopard)

;; COW = compile-when: evaluate at compile time so this works
;; if it is ever compile-file'd, and so the #. in the defsystem can see it.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro cow (&body body)
    `(eval-when (:compile-toplevel :load-toplevel :execute) ,@body)))

;;; ------------------------------------------------------------------
;;; Configuration
;;; ------------------------------------------------------------------
(cow
  ;; DEFVARs can preset from the REPL before loading.
  (defvar *verbosity* :warnings
    ":silent   = no output
     :warnings = silent except warnings (default)
     :verbose  = report every decision")

  (defvar *warn-on-load* t
    "When true, WARN each time a sub .asd is eaten.")

  (defparameter *self* nil
    "must be set by the invoking asd file using
(setf leopard:*self* (truename (or *load-truename* *compile-file-truename*)))
 ")

  (defparameter *excluded-systems*
    '(;;"experimental-system"
      )
    "System names (= .asd file names), compared with STRING-EQUAL.")

  (defparameter *excluded-dirs*
    '(;; "vendored" "attic" "node_modules" "build"
      )
    "Directory names, or paths relative to this file (e.g. \"vendor/old\").
Pruned before collection, not visited.")

  (defparameter *skip-dir-predicates*
    (list 'dot-dir-p)
    "Functions taking one directory pathname.
when True => skip the directory.")

  (defparameter *reject-predicates*
    '(;; (make-regex-predicate "-(tests?|demo)$")
      )
    "Functions of one ASD. True for any => system is filtered OUT.")

  (defparameter *keep-predicates*
    '(;; (make-regex-predicate "^yew-")
      )
    "Functions of one ASD.
If non-empty, a system must satisfy at least one to be kept.
Applied after *reject-predicates*.")

  (defparameter *root* (uiop:pathname-directory-pathname *self*))

  (defun dir-name (dir)
    (let ((n (car (last (pathname-directory dir)))))
      (if (stringp n) n "")))

  (defun rel-dir (dir)
    (string-right-trim "/" (enough-namestring dir *root*)))

  (defun target-string (x on)
    (etypecase x
      (asd (ecase on
             (:name (asd-name x))
             (:path (asd-relative x))))
      (pathname (namestring x))))

  (defun dot-dir-p (dir)
    (let ((n (dir-name dir)))
      (and (plusp (length n)) (char= (char n 0) #\.))))

  (defun make-substring-predicate (substring &key (on :name))
    "No-dependency predicate. ON is :name or :path (for ASDs)."
    (lambda (x)
      (and (search substring (target-string x on) :test #'char-equal) t)))

  (defun make-regex-predicate (regex &key (on :name))
    "Regex predicate; loads cl-ppcre on demand."
    (unless (find-package :cl-ppcre) (asdf:load-system "cl-ppcre"))
    (let ((scanner (uiop:symbol-call :cl-ppcre '#:create-scanner regex)))
      (lambda (x)
        (let ((s (target-string x on)))
          (and (funcall scanner s 0 (length s)) t))))))

;;; ------------------------------------------------------------------
;;; State and helpers
;;; ------------------------------------------------------------------
(cow
  (defstruct
      (asd (:constructor make-asd (path
                                   relative
                                   name)))
    path
    relative
    name
    (status :found)
    (reason nil))
  ;; status: :found -> :used | :excluded | :failed

  (defvar *found* nil)

  (defvar *skipped-dirs* nil
    "List of (relative-dir . reason).")

  (defun say (fmt &rest args)
    (when (eq *verbosity* :verbose)
      (format t "~&yew: ~?~%" fmt args)))

  (defun complain (fmt &rest args)
    (unless (eq *verbosity* :silent)
      (warn "yew: ~?" fmt args))))

;;; ------------------------------------------------------------------
;;; 1. Scan (directory pruning happens here, before collection)
;;; ------------------------------------------------------------------
(cow
  (defun dir-skip-reason (dir)
    (let ((n (dir-name dir))
          (rel (rel-dir dir)))
      (cond ((find-if (lambda (x) (or (string= x n) (string= x rel)))
                      *excluded-dirs*)
             "in *excluded-dirs*")
            ((some (lambda (p) (funcall p dir)) *skip-dir-predicates*)
             "matched *skip-dir-predicates*"))))

  (defun sorted (list)
    (sort (copy-list list) #'string< :key #'namestring))

  (defun scan (&optional (dir *root*) (seen (make-hash-table :test 'equal)))
    ;; might be a safe scan, better than a guaranteed stack overflow
    (when (null *self*)
      (error "leopard:*self* must be set to prevent infinite regression
in caller.asd after loading:
  (setf leopard:*self* (or *load-truename* *compile-file-truename*))
"))
    ;; symlink cycle guard
    (let ((true (namestring (or (truename dir)))))
      (when (gethash true seen)
        (return-from scan nil))
      (setf (gethash true seen) t))
    ;; scan
    (print leopard:*self*)
    (dolist (f (sorted (uiop:directory-files dir "*.asd")))
      (unless (equal (truename f) *self*)
        (let ((a (make-asd f (enough-namestring f *root*) (pathname-name f))))
          (push a *found*)
          (say "found ~a" (asd-relative a)))))
    ;; walk
    (dolist (sub (sorted (uiop:subdirectories dir)))
      (let ((reason (dir-skip-reason sub)))
        (cond (reason
               (push (cons (rel-dir sub) reason) *skipped-dirs*)
               (say "skip dir ~a/ (~a)" (rel-dir sub) reason))
              (t (scan sub seen)))))))

;;; ------------------------------------------------------------------
;;; 2. Filter (after collection)
;;; ------------------------------------------------------------------
(cow
  (defun exclusion-reason (a)
    (cond ((member (asd-name a) *excluded-systems* :test #'string-equal)
           "in *excluded-systems*")
          ((some (lambda (p) (funcall p a)) *reject-predicates*)
           "matched one of *reject-predicates*")
          ((and *keep-predicates*
                (notany (lambda (p) (funcall p a)) *keep-predicates*))
           "matched none of *keep-predicates*")))

  (defun filter-found ()
    (dolist (a *found*)
      (let ((reason (exclusion-reason a)))
        (cond (reason
               (setf (asd-status a) :excluded (asd-reason a) reason)
               (say "exclude ~a (~a)" (asd-relative a) reason))
              (t (say "keep ~a" (asd-relative a))))))))

;;; ------------------------------------------------------------------
;;; 3. Load
;;; ------------------------------------------------------------------
(cow
  (defun register (asds)
    "LOAD-ASD each. Retries failures until a pass makes no progress, so a
file needing a sibling (e.g. :defsystem-depends-on) still gets loaded."
    (let ((pending asds))
      (loop while pending
            do (let (failed)
                 (dolist (a pending)
                   (handler-case
                       (progn
                         (asdf:load-asd (asd-path a))
                         (setf (asd-status a) :used (asd-reason a) nil)
                         (say "loaded ~a" (asd-relative a))
                         (when *warn-on-load*
                           (complain "loaded ~a" (asd-relative a))))
                     (error (e)
                       (setf (asd-reason a) (princ-to-string e))
                       (push a failed))))
                 (when (= (length failed) (length pending))
                   (dolist (a failed)
                     (setf (asd-status a) :failed)
                     (complain "cannot load ~a: ~a"
                               (asd-relative a) (asd-reason a)))
                   (return))
                 (setf pending (nreverse failed))))))

  (defun check-duplicates ()
    (let ((seen (make-hash-table :test 'equalp)))
      (dolist (a *found*)
        (when (eq (asd-status a) :used)
          (let ((prev (gethash (asd-name a) seen)))
            (when prev
              (complain "system ~a defined twice: ~a and ~a (later wins)"
                        (asd-name a) (asd-relative prev) (asd-relative a)))
            (setf (gethash (asd-name a) seen) a))))))

  (defun found-asds () *found*)

  (defun used-system-names ()
    (remove-duplicates
     (mapcar #'asd-name
             (remove-if-not (lambda (a) (eq (asd-status a) :used)) *found*))
     :test #'string-equal))

  (defun run ()
    (setf *found* nil *skipped-dirs* nil)
    (say "scanning below ~a" *root*)
    (setf *root* (uiop:pathname-directory-pathname *self*))
    (scan)
    (setf *found* (nreverse *found*)
          *skipped-dirs* (nreverse *skipped-dirs*))
    (filter-found)
    (register (remove-if-not (lambda (a) (eq (asd-status a) :found)) *found*))
    (check-duplicates)
    (say "done: ~d found, ~d used"
         (length *found*) (length (used-system-names)))
    nil))

;;; ------------------------------------------------------------------
;;; Report
;;; ------------------------------------------------------------------
(cow
  (defun print-report (&key (report-found nil) (stream *standard-output*))
    (flet ((section (title status &optional reasons)
             (let ((items (remove-if-not (lambda (a) (eq (asd-status a) status))
                                         *found*)))
               (format stream "~%~a (~d)~%" title (length items))
               (dolist (a items)
                 (if reasons
                     (format stream "  ~a  [~a]~%" (asd-relative a) (asd-reason a))
                     (format stream "  ~a~%" (asd-relative a)))))))
      (format stream "~&yew-tree report, root ~a~%" *root*)
      ;; section FOUND
      (when report-found
        (format stream "~%FOUND (~d)~%" (length *found*))
        (dolist (a *found*)
          (format stream "  ~a~%" (asd-relative a))))
      (section "USED" :used)
      (section "EXCLUDED" :excluded t)
      (section "FAILED" :failed t)
      ;; section DIRS
      (format stream "~%SKIPPED DIRS (~d)~%" (length *skipped-dirs*))
      (dolist (d *skipped-dirs*)
        (format stream "  ~a/  [~a]~%" (car d) (cdr d))))
    (values))

  (defun report ()
    "The report as a string."
    (with-output-to-string (s) (print-report :stream s))))
