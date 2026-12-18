;;;
;;; commands.lisp - How Lish does commands
;;;

;; Define command objects through which a command can be invoked. We store a
;; fair amount of command properties, such the arguments to commands,
;; documentation, and things useful for completion.
;;
;; We provide the ‘defcommand’ macro for defining commands. There are also a
;; few subtypes of command such and builtin and external. This file also
;; contains the code for converting from a unix style command invocation, to
;; lisp arguments for the command function.

(in-package :lish)

(define-condition unknown-command-error (shell-error cell-error)
  ((command-string
    :accessor unknown-command-error-command-string
    :initarg :command-string
    :type string
    :documentation "Name of the unknown command."))
  (:report (lambda (c s)
	     (if (shell-error-format c)
		 (format s "~a ~?"
			 (unknown-command-error-command-string c)
			 (shell-error-format c)
			 (shell-error-arguments c))
		 (format s "~a not found"
			 (unknown-command-error-command-string c)))))
  (:documentation "Tried to execute an unknown command."))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Commands

(defclass base-command ()
  ((name
    :accessor command-name :initarg :name
    :documentation "The string word that invokes the command."))
  (:documentation "Minimum common base command."))

(defgeneric command-accepts (command)
  (:documentation "What types the commands accepts as input.")
  (:method ((command base-command)) nil))

(defgeneric command-arglist (command)
  (:documentation "The command's argument list.")
  (:method ((command base-command)) nil))

(defgeneric invoke-command (command args)
  (:documentation "Invoke the command."))

(defgeneric convert-arguments (command args)
  (:documentation
   "Convert ‘args’ from a list of shell-words to what invoke-command needs.")
  (:method ((command base-command) args) args))

(defclass command (base-command)
  ((function
    :accessor command-function    :initarg :function
    :documentation "The function that performs the command.")
   (arglist
    :accessor command-arglist     :initarg :arglist
    :documentation "A list of arguments.")
   (handle-unrecognized
    :initarg :handle-unrecognized :accessor command-handle-unrecognized
    :initform nil :type boolean
    :documentation "True to pass unrecogized arguments to the command.")
   (pass-keys-as
    :initarg :pass-keys-as :accessor command-pass-keys-as
    :initform nil :type symbol
    :documentation
    "Argument name to pass all keyword arguments as. NIL if we don't need it.")
   (auto-help
    :initarg :auto-help :accessor command-auto-help :initform t :type boolean
    :documentation "Automatically handle help arguments.")
   (accepts
    :initarg :accepts :accessor command-accepts :initform :unspecified
    :documentation
    "Sequence of things the command accepts. Probably one of:
     :STREAM		An output stream.
     :GROTTY-STREAM	An output stream which can have terminal decorations.
     :SEQUENCE		A sequnce of objects.
     :UNSPECIFIED	We don't know. This is the default.
     <non-keyword>	A lisp type.
     NIL		Doesn't accept anything.")
   (loaded-from
    :accessor command-loaded-from :initarg :loaded-from :initform nil
    :documentation "Where the command was loaded from."))
  (:documentation "A command defined internally in the shell."))

(defmethod initialize-instance :after ((b command) &rest initargs)
  (declare (ignore initargs))
  ;; Make the default function binding from the name
  (if (not (slot-boundp b 'function))
      (setf (slot-value b 'function)
	    (command-function-name (slot-value b 'name)))))

(defmethod print-object ((o command) stream)
  "Print a lish command in an unreadable way."
  (print-unreadable-object (o stream :identity nil :type t)
    ;; (if (slot-boundp o 'synopsis)
    ;; 	(format stream "~s" (command-synopsis o))
    ;; 	(format stream "~s" (if (slot-boundp o 'name)
    ;; 				(command-name o)
    ;; 				(format stream "<unnamed>"))))))
    (format stream "~a" (posix-synopsis o))))

(defmethod convert-arguments ((command command) args)
  (posix-to-lisp-args command args))

;; Command class hierarchy:
;;
;;  base-command
;;    command
;;      internal-command
;;        shell-command
;;        builtin-command
;;      external-command
;;    autoloaded-command

(defclass internal-command (command)
  ()
  (:documentation "An command implemented in the shell."))

(defmethod invoke-command ((command internal-command) args)
  "Invoke an internal command that has a command function."
  (run-hooks *pre-command-hook* command :command)
  ;; @@@ This idea could be expanded upon. We could probably move some the
  ;; functionality from lish.lisp to invoke-command methods.
  (multiple-value-bind (done new-args) (process-auto-args command args)
    (when done
      ;; If it was handled, return without actually calling the command.
      (return-from invoke-command (values)))
    (setf args new-args))
  (multiple-value-prog1
      (if args
	  (apply (command-function command) args)
	  (funcall (command-function command)))
    (post-command command :command)))

(defclass shell-command (internal-command)
  ()
  (:documentation "A shell command."))

;; (defparameter *initial-commands* nil
;;   "List of initial commands.")

(defvar *command-list* nil
  "List of command names.")

(defvar *lish-commands* nil
  "Hash table of commands. This means that commands are shared by all shell
instances.")

(defun lish-commands ()
  (when (not *lish-commands*)
    (setf *lish-commands* (make-hash-table :test #'equal)))
  *lish-commands*)

;; @@@ {get,set,unset}-command should probably be deprecated for the
;; command method
(defun set-command (name obj)
  (setf (gethash name (lish-commands)) obj))

(defun unset-command (name)
  (remhash name (lish-commands)))

(defun find-command (name)
  (gethash name (lish-commands)))

;; @@@ Now I think find-commmand is a better name. So I guess we should
;; eventually get rid of get-command.
;; (defun get-command (name)
;;   (gethash name (lish-commands)))

(defalias 'get-command 'find-command)

(defgeneric command (name)
  (:documentation
   "Return the command named NAME, or NIL if one isn't defined."))

(defmethod command ((name string))
  (gethash name (lish-commands)))

(defmethod (setf command) ((object command) (name string))
  (setf (gethash name (lish-commands)) object))

(defmethod (setf command) ((object null) (name string))
  (declare (ignore object))
  (remhash name (lish-commands)))

(defun init-commands ()
  "This doesn't really do anything anymore, we're just keeping it in case
we want to use it for something in the future."
  (values))
;;   "Set up the *LISH-COMMANDS* hash table, and load it with the commands from
;; *INITIAL-COMMANDS*, which is likely whatever commands were defined with
;; DEFBUILTIN."
;;   (loop :for (k v) :in *initial-commands*
;;      :do (set-command k v)))

(eval-when (:compile-toplevel :load-toplevel) ; needed by defcommand macro
  (defun command-function-name (n)
    "Return the normal command function symbol for the given command name."
    (intern (concatenate 'string "!" (string-upcase n)))))

#|
(defmacro squirrel-def (package &body body)
  (let ((squirrel-package (s+ package "-DEFS"))
	(defs-sym (gensym "SQUIRREL-DEF")))
    `(if (find-package ,package)
	 (progn ,@body)
	 (progn
	   (when (not (find-package ,squirrel-package))
	     (make-package ,squirrel-package)
	     (let ((,defs-sym (intern "*DEFS*"
				      (find-package ,squirrel-package))))
	       (eval `(defvar ,,defs-sym '()))))
	   (let ((,defs-sym (intern "*DEFS*" (find-package ,squirrel-package))))
	     (set ,defs-sym (cons ',body (symbol-value ,defs-sym))))))))
|#

(defun ignorable-filter (args)
  "Given a lambda list return a list of variable names to ignore."
  (lambda-list-vars args :all-p t))

(defun process-auto-args (command args)
  "Process automatic arguments for ‘command’. Return the if we should return
without invoking the normal command."
  (when (command-auto-help command)
    (let ((h (getf args :help 'zerpy)))
      (when (not (eq h 'zerpy))		; If :help is in args,
	(setf args (remf args :help))	; remove it,
	(when h				; and if it's true,
	  (print-command-help command)	; print it.
	  (return-from process-auto-args (values t args))))))
  ;; Should we complain if an auto :help arg was removed?
  (values nil args))

(defun remove-auto-args (command args)
  "Remove any automatic arguments from ‘arg’ for ‘command’ and return them."
  (when (and (command-auto-help command) (not (null args)))
    (remf args :help)))

;; There should be little distinction between a user defined command and
;; "built-in" command, except perhaps for a warning if you redefine a
;; pre-defined command, and the fact that things defined in the shell are
;; considered "built-in" and listed in help that way.


;; @@@ :KEYS-AS is the deprecated name for :ARGS-AS. :ARGS-AS makes more sense
;; now that we don't have any non-keyword arguments.
;; Someday get rid of :KEYS-AS.

;; @@@@ add a :handlers tag to bind argument error handlers
(defparameter *special-body-tags*
  #(:accepts :keys-as :args-as :no-help :handlers) ;; @@@@@@
  "Keywords with special meanings appearing first in the command body.")

;; This defines a function with the appropriate Lisp argument list.
;; At eval time, which is usually load time, it makes an shell argument list,
;; a command instance with the argument list, and adds the command to the
;; command table. A temporary argument list is made at compile time to
;; figure out the Lisp args.

(defmacro %defcommand (name type do-defun (&rest arglist) &body body)
  "See the documentation for DEFCOMMAND."
  (let ((func-name (command-function-name name))
	(name-string (string-downcase name))
	(accepts :unspecified)
	(my-fixed-body body)
	(fixed-arglist arglist)
	command-arglist
	pass-keys-as params ignorables default-keys rest-var defun-clause
	(auto-help t))
    ;; Pull out special body tags:
    (loop :with tag
       :while (setf tag (find (car my-fixed-body) *special-body-tags*)) :do
       (case tag
	 (:accepts
	  (setf accepts (cadr my-fixed-body)
		my-fixed-body (cddr my-fixed-body)))
	 ((:keys-as :args-as)
	  (setf pass-keys-as (setf rest-var (cadr my-fixed-body))
		my-fixed-body (cddr my-fixed-body)))
	 (:no-help
	  (setf auto-help nil
		my-fixed-body (cddr my-fixed-body)))))
    ;; If there's already a help arg, don't add one.
    (when (find 'help arglist :key #'car :test #'string=)
      (setf auto-help nil))
    (when auto-help
      (setf fixed-arglist
	    (append fixed-arglist
		    (list
		     '(help boolean :long-arg "help" :help "Show the help.")))))
    (setf params
	  ;; We use arglist instead of fixed-arglist, becuase the auto command
	  ;; args (like :help) should be removed before the function is called.
	  (command-to-lisp-args (make-argument-list arglist t)
				:pass-keys-as pass-keys-as)
	  ignorables
	  (when (and params (or pass-keys-as auto-help))
	    `((declare (ignorable ,@(ignorable-filter params)))))
	  ;; Set the &rest parameter from the defaulted args.
	  default-keys
	  (when (and params pass-keys-as)
	    `(setf ,rest-var (list
			      ,@(loop
				  :for a
				  :in (remove rest-var
					      (lambda-list-vars params))
				  :collect (keywordify a)
				  :collect a))))
	  defun-clause
	  (with-decls-and-body (my-fixed-body)
	    (if do-defun
		`((defun ,func-name ,params
		    ,@ignorables
		    ,@doc-and-decls
		    ,default-keys
		    ,@fixed-body))
		`((defun ,func-name ()
		    ,@doc-and-decls
		    ,@fixed-body)))))
    (setf command-arglist (loop :for a :in fixed-arglist
			    :do (check-argument a)
			    :collect
			    `(make-instance
			      ',(new-argument-type-class (second a))
			      ,@(transform-arg a))))
    `(progn
       (when (find-package :lish) ;; Protect against loading without the shell.
	 ,@defun-clause
	 (pushnew ,name-string lish::*command-list* :test #'equal)
	 (set-command ,name-string
		      (make-instance
		       ',type
		       :name ,name-string
		       :loaded-from *load-pathname*
		       :accepts ',accepts
		       :auto-help ,auto-help
		       :pass-keys-as
		       ,(and pass-keys-as `(quote ,pass-keys-as))
		       ;;:arglist (make-argument-list ',arglist)
		       :arglist (list ,@command-arglist)))))))

(defmacro defcommand (name (&rest arglist) &body body)
  "Define a command for the shell.
‘name’ is the name it is invoked by.
‘arglist’ is a shell argument list, which has the form:
  ([(name type [initargs...])...])
where initargs are initializing keyword arguments for calling MAKE-INSTANCE
of ARG-<type>. ‘body’ is the body of the function it calls, which recognizes
some special keywords:
  ‘:accepts’  A single indicator or list of indicators that can be types
              or keywords to indicate what the command accepts from a
              shell pipeline.
  ‘:args-as’  A symbol which will be a list of the keywords and values given to
              the command function. :keys-as is a deprecated synonym.
  ‘:no-help’  A boolean to turn off the automaically generated --help option.
The command function defined is called ‘!name’ and has keyword arguments for
everthing in ‘arglist’."
  `(%defcommand ,name shell-command t (,@arglist) ,@body))

(defclass builtin-command (internal-command)
  ()
  (:documentation "A command that is considered parth of the shell."))

(defun command-built-in-p (command)
  "Return true if a command is a “builtin” command."
  (typep command 'builtin-command))

(defmacro defbuiltin (name (&rest arglist) &body body)
  "Just like DEFCOMMAND, except it sets BUILT-IN-P to T."
  `(%defcommand ,name builtin-command t (,@arglist) ,@body))

(defclass external-command (command)
  ((path
    :initarg :path :accessor external-command-path
    :documentation "File system path of the command.")
   (checksum
    :initarg :checksum :accessor external-command-checksum
    :documentation "Checksum for the data in the command file.")
   (checksum-type
    :initarg :checksum-type :accessor external-command-checksum-type
    :documentation
    "Keyword indicating the algorithm used to calculate the checksum.")
   (manual
    :initarg :manual :accessor external-command-manual
    :initform t :type boolean
    :documentation
    "True if the comannd was defined manually. False if it was defined by
mining command data."))
  (:documentation "A command that is an external program to the shell."))

;; This was going to intialize program-name, but maybe it's not necessary.
;; (defmethod initialize-instance
;;     :after ((o external-command) &rest initargs &key &allow-other-keys)
;;   "Initialize a external-command."
;;   (declare (ignore initargs))
;;   (setf (slot-value o 'program-name)
;; 	(slot-value o 'command-name))
;;   )

(defun command-doc (name &optional doc)
  "Provide more documentation for command named ‘name’. ‘doc’ is a list of
((section-name . \"text\") ...).
This provides documentation beyond what is in ‘defcommand’, and can be used to
generate a man page or other style documentation. Section names should probably
be keywords. Sections named NAME, SYNOPSIS, DESCRIPTION, and OPTIONS can usually
be generated from what's provided to ‘defcommand’, so addtional sections are
typically EXAMPLES, FILES, ENVIRONMENT, EXCEPTIONS, AFFECTED BY, BUGS, AUTHOR,
NOTES, and SEE ALSO.

The ‘text’ of the section should allow some formatting and styling, which isn't
decided yet.

Omitting the ‘doc’ returns the current documentation if any."
  (if doc
      (setf (get (command-function-name name) 'command-doc)
            doc)
      (get (command-function-name name) 'command-doc)))

(defmacro defexternal (name (&rest arglist) &body body)
  "Define an external command for the shell. NAME is the name it is invoked by
and the name of the external program. ARGLIST is a shell argument list."
  `(%defcommand ,name external-command nil (,@arglist) ,@body
    ;; This T is because we usually don't supply anything but a docstring,
    ;; which would otherwise be interpreted as a string to return as the
    ;; function's value.		
    t))

(defun make-external-command (name path arglist doc)
  (pushnew name *command-list* :test #'equal)
  (set-command name
	       (make-instance 'external-command
			      :name name
			      :arglist arglist
			      :path path
			      :manual nil))
  (setf (documentation (command-function-name name) 'function) doc))

(defun undefine-command (name)
  (unset-command name)
  (setf *command-list* (delete name *command-list*)))

(defun in-lisp-path (command)
  "Return true if a command can be found by ASDF."
  ;; (loop :with path
  ;;    :for dir :in *lisp-path* :do
  ;;    (when (setf path (probe-file (s+ dir command)))
  ;;      (asdf::resolve-symlinks path))))	; XXX I know, this is cheating.
  ;; Maybe we should make our own system search function?
  ;;  i.e. push on asdf:*system-definition-search-functions*
  (typecase command
    ((or keyword symbol)
     (ignore-errors (asdf:find-component nil command)))
    (string
     (when (not (position #\/ command))	; looks like a path itself
       (ignore-errors (asdf:find-component nil command))))
    (t nil)))

(defmacro stfu (&body body)
  (let ((nilly (gensym)))
    `(let (,nilly)
       (unwind-protect
	    (progn
	      (setf ,nilly (make-broadcast-stream))
	      (let ((*standard-output*	,nilly)
		    (*error-output*	,nilly)
		    ;; (*debug-io*		,nilly)
		    (*trace-output*	,nilly)
		    (*load-print*		nil)
		    (*load-verbose*	nil)
		    ;;(asdf::*verbose-out*	nil)
		    )
		,@body))
	 (when ,nilly
	   (close ,nilly))))))

(defun load-lisp-command-from (command-name package &key silent)
  "Try to load a command in the Lisp path. Return the command on success or
NIL on failure. The Lisp path is most likely the ASDF path."
  (let* (succeeded)
    (handler-case
	(let ((asdf:*compile-file-warnings-behaviour* :ignore)
	      (asdf:*compile-file-failure-behaviour* :ignore))
	  ;; :error :warn :ignore
	  (if silent
	      (stfu (asdf:oos 'asdf:load-op package :verbose nil))
	      (asdf:oos 'asdf:load-op package :verbose nil))
	  ;; Presumable we succeeded if we didn't get an error.
	  (setf succeeded t))
      (asdf:system-definition-error (c) (declare (ignore c)))
      (asdf:operation-error (c) (declare (ignore c))))
    (if succeeded
	(progn
	  ;; (init-commands sh)
	  (find-command command-name))
	;; failed
	nil)))

(defun load-lisp-command (command &key silent)
  "Try to load a command in the Lisp path. Return the command on success or
NIL on failure. The Lisp path is most likely the ASDF path."
  (load-lisp-command-from command (intern (string-upcase command) :keyword)
			  :silent silent))

(defclass file-based-command (base-command)
  ;; @@@ In the case of source commands, "load" isn't exactly right, so
  ;; we should change it.
  ((load-from
    :initarg :load-from :accessor command-load-from
    :documentation "Where to load the command from."))
  (:documentation "A command loaded from somewhere when invoked."))

(defmethod print-object ((o file-based-command) stream)
  "Print a lish command in an unreadable way."
  (print-unreadable-object (o stream :identity nil :type t)
    (format stream "from ~s" (command-load-from o))))

#|──────────────────────────────────────────────────────────────────────────┤#
 │ Autoloaded commands
 ╰|#

(defclass autoloaded-command (file-based-command)
  ()
  (:documentation "A command automatically loaded from somewhere when invoked."))

;; (defmethod initialize-instance
;;     :after ((o autoloaded-command) &rest initargs &key &allow-other-keys)
;;   "Initialize a autoloaded-command."
;;   (declare (ignore initargs))
;;   (when (not (slot-boundp o 'name))
;;     (error "autoloaded-command must have a name."))
;;   )

;; (defmethod print-object ((o autoloaded-command) stream)
;;   "Print a lish command in an unreadable way."
;;   (print-unreadable-object (o stream :identity nil :type t)
;;     ;; (if (slot-boundp o 'synopsis)
;;     ;; 	(format stream "~s" (command-synopsis o))
;;     ;; 	(format stream "~s" (if (slot-boundp o 'name)
;;     ;; 				(command-name o)
;;     ;; 				(format stream "<unnamed>"))))))
;;     (format stream "from ~s" (command-load-from o))))

(defmethod invoke-command ((command autoloaded-command) args)
  (let ((loaded-command (load-lisp-command-from
			 (command-name command)
			 (command-load-from command)
			 :silent (lish-autoload-quietly *shell*))))
    (typecase loaded-command
      (autoloaded-command
       (error "Autoloading ~a from ~a failed. Probably because the command ~
               wasn't defined in the system."
	      (command-name command)
	      (command-load-from command)))
      (null
       (error "Autoloading ~a from ~a failed. Probably becuase the system is ~
               missing."
	      (command-name command)
	      (command-load-from command)))
      (command
       ;; We can only convert the args AFTER we load the command.
       (let ((lisp-args (posix-to-lisp-args loaded-command args)))
	 (invoke-command loaded-command lisp-args))))))

#|──────────────────────────────────────────────────────────────────────────┤#
 │ Sourced commands
 ╰|#

(defvar *command-args* nil
  "Command arguments when invoking sourced-commands.")

(defclass sourced-command (file-based-command)
  ()
  (:documentation "A command sourced from somewhere when invoked."))

(defun source-command-p (path)
  "Return true if the file in ‘path’ is a source command."
  (block nil
    (handler-case
	(with-open-file (f path :element-type '(unsigned-byte 8))
	  (and (= (read-byte f) (char-code #\;))
	       (= (read-byte f) (char-code #\!))))
      (error () (return nil)))))

(defun make-source-command (path)
  (let* ((command-name (path-file-name path))
	 (command (make-instance 'sourced-command
				 :name command-name
				 :load-from path)))
    (pushnew command-name *command-list* :test #'equal)
    ;; (setf (documentation (command-function-name command-name) 'function)
    ;; 	  docstring)
    (set-command command-name command)))

(defmethod convert-arguments ((command sourced-command) args)
  (shell-words-to-list args))

(defmethod invoke-command ((command sourced-command) args)
  (let ((*command-args* args))
    (load-file (command-load-from command))))

;; (defun load-external-command (command)
;;   "Try to load an external command definition."
;;   (let* ((path (command-pathname command))
;; 	 (path-list (split-path path)))
;;     (when path
;;       path-list
;;       )))

#|
  (defclass arg-list ()
(arg-list-list)
(:documentation "A list of arguments."))

  (defgeneric get-args ()
(:documentation "Return a string to prompt with."))
  (defmethod get-args (arg-list))

  (defgeneric args-help ()
(:documentation "Return a string to prompt with."))
  (defmethod args-help (arg-list))
  |#

#|||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||#
#|| 									||#
#|| Let's try something different.					||#
#|| 									||#
#|||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||#

;; [ ]     optional
;; ( )     mandatory (not optional)
;; ...     repeating
;; a | b   or
;; foo     literal string "foo", not optional
;; --foo   option "foo"
;; <foo>   type foo : arg-<foo>
;; --      start of positional only

;; We already have :optional and :repeating on individual items.
;; We don't have grouping, which we need for mandatory ( ), and "or".
;; We should implement "--".

;; (:or a b c)                          a | b | c
;; (:opt a b c)                         [ a b c ]
;; (:and a b c)                         ( a b c )
;; (:repeat a b c)                      ( a b c )...
;; (:repeat a)                          a...
;; (:opt (:repeat a))                   [a...]
;; --a :positional b c                  --a -- --a
;; (:or ("foo" (:opt x y z))            foo [x] [y] [z]
;;      ("bar" (:opt a b c)))           bar [a] [b] [c]
;; (:case <foo-cmd>			So we can have type based completion.
;;  (foo (x y z))		        foo [x] [y] [z]
;;  (bar (a b c)))		        bar [a] [b] [c]

#|||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||#


#|
  We used to alllow non-keyword arguments for command functions, but this turns
  out to be much more complicated for the small benefit of a slightly nicer
  interface when calling the Lisp version of the command. We now only use
  keywords, so rest of this whole comment is only useful if we want to go back
  to that.

  XXX-- Start of obsolete comment --XXX
  The rules for converting POSIX arguments to lambda lists are fairly
  complicated. Here we try to examine some of the possiblities. We use a
  letter to denote the category of argument:
  m = manditory  o = optional  r = repeating  f = flagged

  When only manditory and optional are present, we don't need keywords.
  The order of manditories vs optionals doesn't matter to lambda lists,
  but does to POSIX.
  Non-flagged optionals must come after manditories.

  m1 m2		(m1 m2)				m1 m2
  m1 m2 o1 o2	(m1 m2 &optional o1 o2)		m1 m2 [o1] [o2]
  o1 o2 m1 m2 	(m1 m2 &optional o1 o2)		[o1] [o2] m1 m2  problematic???
  o1 o2		(&optional o1 o1)		[o1] [o2]

  We can't have more than one non-flagged repeating:
  ro1		(&rest r1)			[ro1...]
  rm1 rm2	ERROR
  ro1 ro2	ERROR
  m1 m2 ro1	(m1 m2 &rest r1)		m1 m2 [ro2...]
  m1 m2 r1 r2	ERROR
  o1 o2 r1	ERROR (o1 and o2 must be flagged)

  rm1		(&rest r1)			r1[...]
  r1 r2		ERROR
  m1 m2 rm1	(m1 m2 &rest r1)		m1 m2 rm1[...]
  m1 m2 ro1	(m1 m2 &rest r1)		m1 m2 [ro1...]
  m1 m2 r1 r2	ERROR
  of1 of2 rm1	(&key of1 of2 r1)		[-12] r1[...]
  of1 of2 ro1	(&key of1 of2 r1)		[-12] [r1...]

  Flagged optional must be done as keywords:
  m1 m2 of1 o2	(m1 m2 &key of1 o2)		[-1] m1 m2 [o2]
  m1 m2 o1 of2	(m1 m2 &key o1 of2)		[-2] m1 m2 [o1]
  m1 m2 of1 of2	(m1 m2 &key o1 of2)		[-2] m1 m2 [o1]
  of1 o2 m1 m2 	(m1 m2 &key of1 o2)		[-1] m1 m2 [o2]
  of1 of2 m1 m2 (m1 m2 &key of1 of2)		[-12] m1 m2
  of1 of2	(&key of1 of2)			[-12]
  o1 of2	(&key of1 of2)			[-2] [o1]
  of1 o2	(&key of1 of2)			[-1] [o2]

  Flagged manditory must be done as keywords, which DOES'T make other
  manditories keywords.
  Manditory flagged treated as optional flagged, except error afterward if
  not present.

  mf1 m2 of1 o2		(m2 &key mf1 of1 o2)	[-of1] [-mf1] [o2] m2
  m1 mf2 o1 of2		(m1 &key mf2 o1 of2)	[-mf2] [-of2] [o1] m1
  mf1 mf2 of1 of2	(&key mf1 mf2 o1 of2)	[-mf1] [-mf2] [-of2] [o1]
  of1 o2 mf1 m2 	(m2 &key of1 o2 mf1)	[-of1] [-mf1] [o2] m2
  of1 of2 m1 mf2 	(m1 &key of1 of2 mf2)	[-of1] [-of2] [-mf2] m1
  mf1 mf2		(&key mf1 mf2)		[-mf1] [-mf2]

  Repeating flagged: can have more than one, but values can't start with
  dashes!
  Repeating flagged manditory and optional are treated the same.
  rf1		(&rest rf1)			[-rf1 foo] [...]
  (*stupid but legal)
  rf1 rf2	(&key rf1 rf2)			[-rf1 foo...] [-rf2 bar...]
  (*can be given in any order, e.g.: -rf2 foo bar -rf1 foo bar baz)

  Flagged arguments can appear in POSIX in multiple ways:
  (:short-arg x :type boolean)		[-x]
  ((:short-arg x :type boolean)   	[-xy]
(:short-arg y :type boolean))
  (:short-arg x :type (not boolean))	[-x arg]
  ((:short-arg x :type (not boolean))	[-x arg] [-y arg]
(:short-arg y :type (not boolean)))
  (:long-arg foo :type boolean)   	[--foo]
  (:long-arg foo :type (not boolean))   [--foo bar]

  |#

;;
;; If there are any optional non-positional args (i.e. optional args with
;; short-arg or long-arg specified, then all the lisp args must be keyworded.
;;
;; @@@ Make argument type classes work, with specific type
;; validation and completion methods.

(defun maybe-flatten (arg value)
  "If ‘arg’ is flattenable, return ‘value’ flattened."
  (if (and (arg-flattenable-p arg)
	   (consp value))
      (flatten value)
      value))

(defun convert-and-flatten-arg (arg value)
  (maybe-flatten arg (convert-arg arg
				  (word-word value)
				  (word-quoted value))))

(defun push-arg (arg value list &key (convert t))
  "Push the word ‘value’ of ‘arg’ on ‘list’, converting it and flattening it,
as appropriate. Return the new list."
  (push (maybe-flatten arg
		       (if convert
			   (convert-arg arg
					(word-word value)
					(word-quoted value))
			   value))
	list))

(defmacro move-arg (old new i arg)
  "Move the I'th item from the OLD to the NEW list, and return both."
  `(progn
     (setf ,new (push-arg ,arg (nth ,i ,old) ,new)
	   ,old (delete-nth ,i ,old))))

(defun arg-key (arg)
  (intern (string-upcase (arg-name arg)) :keyword))

(defmacro move-key (old new i arg keyworded)
  "Move the I'th item from the OLD to the NEW list, and return both."
  `(progn
     (when ,keyworded
       (setf ,new (push (arg-key ,arg) ,new)))
     (setf ,new (push-arg ,arg (nth ,i ,old) ,new))
     (setf ,old (delete-nth ,i ,old))))

(defmacro push-key (new arg value keyworded)
  "Push a possibly keyworded arg VALUE to the NEW list."
  (with-names (val)
    `(progn
       (when ,keyworded
	 (setf ,new (push (arg-key ,arg) ,new)))
       (let ((,val ,value))
	 (setf ,new (push-arg ,arg ,val ,new))))))

(defmacro move-flag (old new i arg)
  `(progn
     (setf ,new (push (arg-key ,arg) ,new))
     (setf ,new (push-arg ,arg (nth (1+ ,i) ,old) ,new))
     (setf ,old (delete-nth ,i ,old)) ; flag
     (setf ,old (delete-nth ,i ,old)) ; arg
     (setf possible-flags (delete ,arg possible-flags))))

(defmacro move-boolean-2 (old new i arg)
  `(progn
     (setf ,new (push (arg-key ,arg) ,new))
     (setf ,new (push t ,new))
     (setf ,old (delete-nth ,i ,old))))

(defmacro move-boolean (old new i arg val)
  (declare (ignore old i))
  `(progn
     (setf ,new (push (arg-key ,arg) ,new))
     (setf ,new (push ,val ,new))
     (setf possible-flags (delete ,arg possible-flags))))

(defmacro move-repeating (old new start arg keyworded &optional until)
  (declare (ignore keyworded))
  (let ((did-one (gensym "move-repeating-did-one")))
    `(progn
       (let (,did-one)
	 (declare (ignorable ,did-one)) ;; @@@ remove if fixed
	 (if ,until
	     (error "can't do until yet") ;; @@@
	     (progn
	       (setf ,new (push (arg-key ,arg) ,new))
	       (setf ,new (push-arg ,arg
				    (mapcar
				     #'(lambda (x)
					 (convert-arg
					  ,arg
					  (word-word x)
					  (word-quoted x)))
				     (nthcdr ,start ,old))
				    ,new :convert nil))
	       (when (length (nthcdr ,start ,old))
		 (setf ,did-one t))
	       (setf ,old (subseq ,old 0 ,start))
	       ;; Push default if we have one and didn't get any values.
	       (when (and (not ,did-one) (arg-default ,arg))
		 (setf ,new (push (arg-key ,arg) ,new))
		 (setf ,new
		       (push-arg ,arg (eval (arg-default ,arg)) ,new
				 :convert nil)))))))))

;; I used to handle default values to arguments here, but they were not getting
;; evaluated properly, so it's probably best to let the command function handle
;; defaulting arguments. It could be confusing to have two different defaulting
;; mechanisms anyway.
;;
;; @@@ But the problem is that when the command function defun gets constructed
;; at compile time, default arguments from the argument class may not be
;; availible yet if the argument class is defined in the same file, since the
;; class may not be fully defined until the end of the compilation phase?
;;
;; So far the only workaround I have is to define the argument class in
;; a different compilation unit (a.k.a. file), which is very inconvenient.
;; There must be another way.

;;; @@@ Potential change:
;;; - defaults get normally evaled at defcommand time
;;; - defaults get re-evaled at arg popping time
;; SO, the default can be the value from the defcommand environment
;; OR if it's quoted or self-quoting, the value at command calling time
;; Maybe this will resolve the problems? But you have to be careful to
;; quote defaults in defcommands.

(defun extract-short-boolean-options (command posix-args)
  "Returns POSIX-ARGS with boolean options removed and as the second value,
a list of the converted boolean options."
  (let* (option-list
	 new-args)
    (loop :with boolean-taken :and boolean-value #| :and flag-taken |#
       :for a :in posix-args
       :when (and (>= (length a) 2)
		  (is-flag-char (char a 0))
		  (not (is-flag-char (char a 1))))
       :do
       (setf boolean-value (is-normal-flag-char (char a 0))
	     #| flag-taken nil |#)
       (loop :for cc :from 1 :below (length a) :do
	  (setf boolean-taken nil)
	  (loop :for arg :in (command-arglist command) :do
	     (if (and (eql (arg-short-arg arg) (char a cc))
		      (eq (arg-type arg) 'boolean))
		 (progn
		   (dbugf :lish-arg "short boolean arg ~s~%" arg)
		   (push (arg-key arg) option-list)
		   (push boolean-value option-list)
		   (setf boolean-taken t))))
	  (when (not boolean-taken)
	    ;; @@@ and some other option not to warn?
	    (arg-warn "Unrecogized boolean flag ~a" (char a cc))))
       :else
       :do (push a new-args))
    (values (nreverse new-args) (nreverse option-list))))

(defun extract-long-boolean-options (command posix-args)
  "Returns POSIX-ARGS with long boolean options removed and as the second value,
a list of the converted boolean options."
  (let* (option-list
	 new-args)
    (loop :with flag-taken :and boolean-value = t
       :for a :in posix-args
       :when (and (>= (length a) 2)
		  (is-flag-char (char a 0))
		  (is-flag-char (char a 1)))
       :do
       (setf flag-taken nil)
       (loop :for arg :in (command-arglist command) :do
	  (if (and (string-equal (arg-long-arg arg) a :start2 2)
		   (eq (arg-type arg) 'boolean))
	      (progn
		(dbugf :lish-arg "long boolean arg ~s~%" arg)
		(push (arg-key arg) option-list)
		(push boolean-value option-list)
		(setf flag-taken t))))
       (when (not flag-taken)
	 ;; @@@ and some other option not to warn?
	 (arg-warn "Unrecogized long boolean flag ~a" a))
       :else
       :do (push a new-args))
    (values (nreverse new-args) (nreverse option-list))))

(defun extract-non-flagged (command posix-args)
  "Returns POSIX-ARGS with non-flagged arguments removed and as the second
value, a list of the converted arguments."
  (declare (ignore command posix-args))
  )

(defun extract-non-flagged-optional (command posix-args)
  "Returns POSIX-ARGS with non-flagged optional arguments removed and as the
second value, a list of the converted arguments."
  (declare (ignore command posix-args))
  )

#| @@@@
(defun extract-repeating (command posix-args)
  "Returns POSIX-ARGS with non flagged arguments removed and as the second
value, a list of the converted arguments."
  (let (new-args)
    (loop :for arg :in (command-arglist command) :do
       (if (arg-repeating arg)
	   (cond
	     ((and (zerop (length posix-args)) (not (arg-optional arg)))
	      (error "Missing mandatory argument: ~a." (arg-name arg)))
;	     ((setf end-flag (arg-end-flag arg command))
;	      ;; collect until end flag
;	      (move-repeating (old-list new-list 0 arg keyworded end-flag)))
;	     (check-for-multipe-repeats
;	      ;; error
;	      )
	     (t
	      ;; collect
	      ;; (move-repeating old-list new-repeating 0 arg keyworded)
	      ))))))
|#

;; This, quite stupidly, treats lists like arrays, so is very inefficient.
(defmacro cut-range (list head-end tail-start)
  "Cut the range between HEAD-END TAIL-START from LIST."
  `(if (zerop ,head-end)
       (setf ,list (nthcdr ,tail-start ,list))
       (rplacd (nthcdr ,head-end ,list)	     ; double
	       (nthcdr ,tail-start ,list)))) ; bad

;; This is what we should use, but we'd have to fix the whole looping below.
(defmacro decent-cut (list head-end tail-start)
  "Cut the part between HEAD-END and TAIL-START out of LIST."
  `(if (eq ,head-end ,list)
       (setf ,list ,tail-start)
       (rplacd ,head-end ,tail-start)))

#|
(defun posix-to-lisp-args (command p-args)
  "Convert POSIX style arguments to lisp arguments. This makes flags like '-t'
become keyword arguments, in a way specified in the command's arglist."
  (let ((arg-list (command-arglist command))
	(new-list '())
	(has-rest-arg nil)
	(flag-args '())
	(spot arg-list))		; place we are in position args

    ;; Pre-scan the command args
    (loop :for a :in arg-list
       :do
       (cond
	 ((arg-rest a)
	  (setf has-rest-arg t))
	 ((and (arg-optional a)
	       (or (arg-short-arg a) (arg-long-arg a) (arg-old-long-arg a)))
	  (push a flag-args))))
    (setf flag-args (nreverse flag-args))

    (loop :for p-arg :in p-args :do
       ;; start state
       ;;   flag-arg
       ;;   first mandatory arg
       ;;   first optional arg
       
       
       (loop :for arg :in arg-list :do
	  (cond
	    ((arg-repeating arg))
	    ((arg-rest arg))
	    ((arg-optional arg))
       
  ))
|#

(defun posix-to-lisp-args (command p-args)
  "Convert POSIX style arguments to lisp arguments. This makes flags like '-t'
become keyword arguments, in a way specified in the command's arglist."
  ;; (when (= (length p-args) 0)
  ;;   (return-from new-posix-to-lisp-args nil))
  ;; (when (equal (command-name command) "env")
  ;;   (break))
  (let ((i 0)            ; Where we are in the old list, so effectively
	                 ; a count of how many posix args we've skipped.
	;; (new-list     '())
	(old-list        (copy-list p-args)) ; so we don't modify it
	(new-flags       '())
	(new-mandatories '())
	(new-optionals   '())
	(new-repeating   '())
	;; (keyworded (args-keyworded (command-arglist command)))
	(keyworded       t)
	(flag-taken      nil)
	(boolean-taken   nil)
	(boolean-value   t)
	possible-flags
	#| (optionals '()) |#
	has-rest-arg
        has-help-arg)

    ;; Pre-set some things
    (loop :for a :in (command-arglist command)
       :do
       (cond
	 ((or (arg-short-arg a) (arg-long-arg a))
	  (push a possible-flags))
	 ((arg-rest a)
	  (setf has-rest-arg t))))

    #|
    (let ((overrides (remove-if-not #'arg-override (command-arglist command))))
      (when (not (null overrides))
	(arg-override
    |#

    ;; Flagged arguments (optional or manditory)
    (dbugf :lish-arg "considering flagged: ~s~%" old-list)
    (loop :with a :and w
       :while (< i (length old-list)) :do
       #| (setf a (car old-list)) |#
       (setf w (nth i old-list)
	     a (word-word w))
       (if (and (stringp a) (> (length a) 0)
		(is-flag-char (char a 0))
		;; Don't consider quoted args as flags.
		(not (word-quoted w)))
	   (if (and (> (length a) 1)
		    (is-flag-char (char a 0))
		    (is-flag-char (char a 1))) ; two dash arg
	       ;; --long-arg
	       (progn
		 (setf flag-taken nil boolean-taken nil)
		 (loop :for arg :in (command-arglist command) :do
		    ;; @@@ have to deal with repeating?
		    (when (equalp (subseq a 2) (arg-long-arg arg))
                      (when (equalp (arg-long-arg arg) "help")
                        (setf has-help-arg t))
		      (if (eq (arg-type arg) 'boolean)
			  (progn
			    (dbugf :lish-arg "boolean long arg ~s~%" arg)
			    (move-boolean-2 old-list new-flags i arg))
			  (progn
			    (dbugf :lish-arg "long arg ~s~%" arg)
			    (move-flag old-list new-flags i arg)))
		      (setf flag-taken t)))
		 (when (not flag-taken)
		   (when (not has-rest-arg)
		     (arg-warn "Unrecognized long option ~a" a))
		   (incf i)))
	       ;; -abcxyz (short args)
	       (progn
		 (setf boolean-taken nil
		       boolean-value (is-normal-flag-char (char a 0))
		       flag-taken nil)
		 (loop :for cc :from 1 :below (length a) :do
		    (setf flag-taken nil)
		    (loop :for arg :in (command-arglist command) :do
		       (when (eql (arg-short-arg arg) (char a cc))
			 (setf flag-taken t)
			 ;; @@@ have to deal with repeating?
			 (if (eq (arg-type arg) 'boolean)
			     (progn
			       (dbugf :lish-arg "short boolean arg ~s~%" arg)
			       (move-boolean old-list new-flags i arg
					     boolean-value)
			       (setf boolean-taken t))
			     (if (/= cc (1- (length a)))
				 (error "Unrecognized flag ~a." a)
				 (progn
				   (dbugf :lish-arg "short arg ~s~%" arg)
				   (when (>= (1+ i) (length old-list))
				     (error "Missing arg for -~c"
					    (arg-short-arg arg)))
				   (move-flag old-list new-flags i arg))))))
		    (when (not flag-taken)
		      (incf i)
		      (when (not has-rest-arg)
			(arg-warn "Unrecognized option ~a" (char a cc)))))
		 (if boolean-taken
		     (setf old-list (delete-nth i old-list))
		     (progn
		       (dbugf :lish-arg "skipping flag value ~a ~w~%"
			      i (nth i old-list))
		       (when (not flag-taken)
			 (incf i))
		       ;;(setf old-list (delete-nth i old-list))
		       ))))
	   ;; Arg doesn't start with a dash, so skip it
	   (progn
	     (dbugf :lish-arg "skipping arg ~a ~w~%" i a)
	     (incf i))))
    ;; @@@ I don't think we have to do this anymore, becuase the defaults
    ;; are put in the function definition, and if we provide the flag it messes
    ;; up :use-supplied-flag.
    ;; Default any left over defaultable flags
    ;; (loop :for a :in possible-flags :do
    ;;    (when (arg-default a)
    ;; 	 (push (arg-key a) new-flags)
    ;; 	 (push (eval (arg-default a)) new-flags)))
    (setf new-flags (nreverse new-flags))
    ;; Non-flagged mandatories.
    (setf i 0)
    (dbugf :lish-arg "considering non-flagged: ~s~%" old-list)
    (loop
       :for arglist-index :from 0
       :for arg :in (command-arglist command) :do
       (when (not (or (arg-optional arg)
		      (arg-has-flag arg)
		      ;; (arg-repeating arg)
		      ))
	 (if (not (plusp (length old-list)))
             (unless has-help-arg
	       (error "Missing mandatory argument: ~a." (arg-name arg)))
	     (progn
	       (dbugf :lish-arg "found mandatory arg ~a~%" arg)
	       ;; (move-arg old-list new-mandatories 0 arg))
	       (if (arg-repeating arg)
		   (progn
		     (dbugf :lish-arg "it's repeating~%")
		     (let* ((remaining-mandatory-count
			     (count-if
			      (_ (not (arg-optional _)))
			      (subseq (command-arglist command)
				      (1+ arglist-index))))
			    (snip-len (- (length old-list)
					 remaining-mandatory-count))
			    (repeating-list
			     (loop
			       :for j :from i :below (+ i snip-len)
			       :for x :in (nthcdr i old-list)
			       :nconc
			       (let ((xx (convert-and-flatten-arg arg x)))
				 (if (listp xx) xx (list xx))))))
		       (when (and (zerop snip-len) (not has-help-arg))
			 ;; Really it's not this one missing, it's the next one.
			 (error "Missing mandatory argument: ~a."
				(arg-name (nth (1+ arglist-index)
					       (command-arglist command)))))
		       (dbugf :lish-arg "remaining-mandatory-count = ~s~%"
			      remaining-mandatory-count)
		       (dbugf :lish-arg "snip-len = ~s~%" snip-len)
		       (dbugf :lish-arg "repeating-list = ~s~%" repeating-list)
		       (push (arg-key arg) new-mandatories)
		       (push repeating-list new-mandatories)
		       ;; cut the repeating args out of old-list
		       (cut-range old-list i (+ i (length repeating-list)))
		       (incf i snip-len)
		       (dbugf :lish-arg "old-list ~s~%i ~s~%" old-list i)))
		   ;; not repeating just move it
		   (progn
		     (dbugf :lish-arg
			    "taking non-reapting mandatory ~s~%" arg)
		     (move-key old-list new-mandatories 0 arg t)
		     (incf i)))))))
    (setf new-mandatories (nreverse new-mandatories))
    ;; Non-flagged optionals
    (dbugf :lish-arg "considering non-flagged optionals: ~s~%" old-list)
    (loop
       :for arg :in (command-arglist command) :do
       (if (and (arg-optional arg) (not (arg-repeating arg))
		(not (arg-has-flag arg)))
	   (if (> (length old-list) 0)
	       (move-key old-list new-optionals 0 arg keyworded)
	       (if (arg-default arg)
	           (push-key new-optionals arg (eval (arg-default arg))
			     keyworded)
	           ;; (move-key arg new-optionals 0 (eval (arg-default arg))
		   ;;  	     keyworded)
		   (incf i)))))        ;; or skip
    (setf new-optionals (nreverse new-optionals))
    ;; Optional repeating
    (dbugf :lish-arg "optional repeating i = ~s old-list = ~s~%" i old-list)
    ;; (setf i 0) 
    (loop #| :with i = 0 :and did-one = nil :and end-flag |#
       :for arg :in (command-arglist command) :do
       (when (and (arg-repeating arg) (arg-optional arg))
	 (move-repeating old-list new-repeating 0 arg keyworded)))
#|
       (if (arg-repeating arg)
	   (cond
	     ;; @@@ I don't think this case can happen anymore, since we deal
	     ;; with it above.
	     ((and (>= i (length old-list)) (not (arg-optional arg)))
	      (error "Missing repeating mandatory argument: ~a." (arg-name arg)))
;	     ((setf end-flag (arg-end-flag arg command))
;	      ;; collect until end flag
;	      (move-repeating (old-list new-list 0 arg keyworded end-flag)))
;	     (check-for-multipe-repeats
;	      ;; error
;	      )
	     (t
	      ;; collect
	      (move-repeating old-list new-repeating 0 arg keyworded)))))
|#
    (setf new-repeating (nreverse new-repeating))
    (when (> (length old-list) 0)
      (arg-warn "Extra arguments: ~w" old-list))
    (concatenate
     'list new-mandatories new-optionals new-repeating new-flags)))

(defun posix-synopsis (command)
  "Return a string with the POSIX style argument synopsis for the COMMAND."
  (with-output-to-string (str)
    (format str "~a" (command-name command))
    ;; boolean flag options
    (loop :with first-time = t
       :for a :in (command-arglist command) :do
       (when (and (eql (arg-type a) 'boolean)
		  (arg-short-arg a))
	 (when first-time
	   (setf first-time nil)
	   (format str " [-"))
	 (format str "~c" (arg-short-arg a)))
       :finally (when (not first-time) (format str "]")))
    ;; non-boolean
    (loop :for a :in (command-arglist command) :do
       (when (not (and (eql (arg-type a) 'boolean)
		       (arg-short-arg a)))
	 (if (arg-optional a)
	     (format str " [")
	     (format str " "))
	 (if (arg-short-arg a)
	     (format str "-~a " (arg-short-arg a))
	     (when (arg-long-arg a)
	       (format str "--~a " (arg-long-arg a))))
	 (format str "~a" (arg-name a))
	 (when (arg-repeating a)
	   (format str "..."))
	 (when (arg-optional a)
	   (format str "]"))))))

#|
(defmacro call-with-keywords (command-name func &rest kw)
  (with-names (args)
    `(let ((,args (loop :with arg-kw
		     :for a :in (lish:command-arglist
				 (lish:find-command ,command-name))
		     :do
		     (setf arg-kw (keywordify (lish:arg-name a)))
		     :if (or (not ,kw) (position arg-kw ,kw))
		     :collect arg-kw
		     :collect (symbolify (lish:arg-name a)))))
       (apply ,func ,args))))
|#

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; These arguemnt types have to come after commands are defined.

(defclass arg-command (arg-choice) () (:documentation "A lish command name."))
(defmethod convert-arg ((arg arg-command) (value string) &optional quoted)
  (declare (ignore arg quoted))
  (find-command value))

(defmethod argument-choices ((arg arg-command))
  "Return the possible path names."
  *command-list*)

;; This is for anything that can be the first word of command line.
(defclass arg-shell-command (arg-choice) ()
  (:documentation "A lish shell command name."))

(defmethod argument-choices ((arg arg-shell-command))
  "Return the possible path names."
  *command-list*)

;; EOF
