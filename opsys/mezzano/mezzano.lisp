;;;
;;; mezzano.lisp - Interface to Mezzano
;;;

(defpackage :opsys-mezzano
  (:documentation "Interface to the Mezzaon operating system.")
  (:use :cl :dlib :opsys-base)
  (:nicknames :os-mezzano :os-mz #|:mos |#)
  (:export
   ;; Things that opsys imports:

   ;; environment.lisp
   #:error-message
   #:environment
   #:environment-variable
   #:env
   #:memory-page-size
   #:processor-count
   #:system-info-names
   #:system-info-description
   #:get-system-info
   #:os-machine-instance
   #:os-machine-type
   #:os-software-type
   #:os-software-version
   #:os-software-release

   ;; users.lisp
   #:get-user-info
   #:user-name
   #:user-home
   #:user-id
   #:user-full-name
   #:user-name-char-p
   #:valid-user-name
   #:get-next-user
   #:user-list
   #:refresh-user-list
   #:is-administrator
   #:group-name
   #:group-id
   #:get-next-group
   #:group-list
   #:refresh-group-list
   #:users-logged-in

   ;; filesystem.lisp
   #:stream-handle-direction
   #:stream-handle-close
   #:with-os-file
   #:read-directory
   #:map-directory
   #:change-directory
   #:current-directory

   #:path-to-absolute
   #:%path-append
   #:%path-absolute-p
   #:parse-path
   #:os-pathname-namestring
   #:os-pathname-pathname
   #:hidden-file-name-p
   #:superfluous-file-name-p

   #:with-locked-file
   #:lock-file
   #:unlock-file
   #:is-executable
   #:command-test

   #:without-access-errors

   #:data-dir
   #:config-dir
   #:data-path
   #:config-path
   #:cache-dir
   #:runtime-dir

   #:mounted-filesystems
   #:get-filesystem-info
   #:mount-point-of-file
   #:filesystem-types
   #:*mount-options*
   #:mount-filesystem
   #:unmount-filesystem

   ;; processes.lisp
   #:suspend-process
   #:resume-process
   #:terminate-process
   #:process-times
   #:process-list
   #:current-process-id
   #:*system-process-type*
   #:system-process-list
   #:system-process-info
   #:wait-and-chill
   #:check-jobs
   #:os-process-priority
   #:*os-process-most-favorable-priority*
   #:*os-process-least-favorable-priority*

   #:*supports-threads-p*
   #:*thread-type*
   #:threadp
   #:make-thread
   #:join-thread
   #:destroy-thread
   #:thread-name
   #:all-threads
   #:current-thread
   #:thread-alive-p

   ;; time.lisp
   #:get-time
   #:set-time
   #:timezone-name
   #:timezone-offset
   #:timer
   #:set-timer

   ;; events.lisp
   #:listen-for
   #:%create-event-set
   #:%destroy-event-set
   #:%add-event
   #:%delete-event
   #:%clear-triggers

   #:await-events
   #:pick-events
   #:map-events
   #:events-pending-p

   ;; admin.lisp
   #:system-power-off
   #:system-restart
   #:system-suspend
   #:swap-on
   #:swap-off

   ;; terminals.lisp
   #:file-handle-terminal-p
   #:file-handle-terminal-name
   #:*default-console-device-name*
   #:open-terminal
   #:close-terminal
   #:read-terminal-char
   #:read-terminal-byte
   #:read-until
   #:write-terminal-char
   #:write-terminal-string
   #:slurp-terminal
   #:set-terminal-mode
   #:get-terminal-mode
   #:get-window-size
   #:reset-terminal-modes
   #:drain-terminal
   #:flush-terminal
   #:terminal-time
   #:query-terminal
   #:with-terminal-signals

   #:get-cursor-position
   #:get-cursor-info
   #:set-cursor-state
   #:set-cursor-position
   #:scroll-console
   #:fill-console-char
   #:fill-console-attribute
   #:get-attributes
   #:set-console-attribute
   #:+FOREGROUND-BLUE+ #:+FOREGROUND-GREEN+ #:+FOREGROUND-RED+
   #:+FOREGROUND-INTENSITY+ #:+BACKGROUND-BLUE+ #:+BACKGROUND-GREEN+
   #:+BACKGROUND-RED+ #:+BACKGROUND-INTENSITY+
   #:get-console-title #:set-console-title

   ;; communication.lisp
   #:network-host-name
   #:network-domain-name
   ))
(in-package :opsys-mezzano)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; mz/environment.lisp

(defun error-message (error-code)
  (declare (ignore error-code))
  "Return a string describing the ‘error-code’."
  "There's no such thing.")

;; Just make up our own environment for the sake of compatibility.
;; It seems like a pointless thing on a Lisp OS.

(defvar *fake-environment* (make-hash-table :test #'equal))

(defun environment ()
  (loop :for key :being :the :hash-keys :of *fake-environment*
    :collect (list key (gethash key *fake-environment*))))

(defun environment-variable (name)
  (gethash name *fake-environment*))

(defalias 'env 'environment-variable)

(defun set-environment-variable (var value)
  (setf (gethash var *fake-environment*) value))

(defsetf environment-variable set-environment-variable
  "Set the environtment variable named ‘var’ to the string ‘value’.")

(defsetf env set-environment-variable
  "Set the environtment variable named ‘var’ to the string ‘value’.")

;; Just guessing for most of these.

(defun memory-page-size ()
  mezzano.supervisor::+4k-page-size+)

(defun processor-count ()
  (mezzano.supervisor::logical-core-count))

(defun system-info-names ()
  nil)

(defun system-info-description (name)
  (declare (ignore name))
  "")

(defun get-system-info (names)
  (declare (ignore name))
  nil)

(defun os-machine-instance ()
  "bogozano")

(defun os-machine-type ()
  (machine-type))

(defun os-machine-version ()
  (machine-version))

(defun os-software-type ()
  "Mezzano")

(defun os-software-version ()
  (software-version))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; mz/users.lisp

;; Fake user stuff, from Windows for now.

(defun get-user-info (&key name id)
  (declare (ignore name id))
  (make-user-info :name "you"
		  :id 2001
		  :full-name "Y. Random Hacker"
		  :home-directory "e:\\"
		  :shell "lish"
		  :primary-group-id 1
		  :guid "123-456-789"
		  :picture "D E R P!"))

(defun user-name (&optional id)
  (declare (ignore id))
  "you")

(defun user-home (&optional (user (user-name)))
  (declare (ignore user))
  (user-homedir-pathname))

(defun user-id (&key name effective)
  "Return the ‘id’ of the user with ‘name’, which defaults to the current user."
  (declare (ignore name effective))
  1024)

(defun user-full-name (&optional id)
  "Return the full name of user with ‘id’, which defaults to the current user."
  (declare (ignore id))
  "Y. Random Hacker")

(defun user-name-char-p (c)
  "Return true if ‘c’ is a valid character in a user name."
  (alphanumericp c))

(defun valid-user-name (username)
  "Return true if ‘username’ could be a valid user name, but not that the user
actually exists."
  (declare (ignore username))
  t)

(defun get-next-user ()
  "Return the next user structure from the user database."
  nil)

(defun user-list ()
  "Return the list of all users."
  (list (get-user-info)))

(defun refresh-user-list ()
  "Make ‘get-next-group’ or ‘group-list’ return potentially updated data."
  )

(defun is-administrator ()
  "Return true if you are root, or effectively root."
  t) ;; Ha! Yes!

(defun group-name (&optional id)
  "Return the name of the group with ‘id’. Defaults to the current group."
  nil)

(defun group-id (&optional name)
  "Return the ‘id’ of the group ‘name’. defaults to the current group."
  nil)

(defun get-next-group ()
  "Return the next group structure from the group database."
  nil)

(defun group-list ()
  "Return the list of all groups."
  nil)

(defun refresh-group-list ()
  "Make ‘get-next-group’ or ‘group-list’ return potentially updated data."
  (values))

(defun users-logged-in ()
  "Return a list of names of logged in users."
  "you")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; mz/filesystem.lisp

;; There is no such thing as a stream "handle". So we just use the stream.

(defun stream-handle-direction (handle)
  "Return a direction for an stream ‘handle’, or NIL if there isn't one."
  (cond
    ((and (typep handle 'mezzano.gray:fundamental-input-stream)
          (typep handle 'mezzano.gray:fundamental-output-stream))
     :io)
    ((typep handle 'mezzano.gray:fundamental-input-stream)
     :input)
    ((typep handle 'mezzano.gray:fundamental-output-stream)
     :output)))

(defun system-handle-close (handle)
  "Close a system handle. Closing a handle still associated with a stream, such
as obtained from ‘stream-system-handle’, could be trouble on some
implementations."
  ;; The system handle is the stream.
  (close handle))

;; There's no underlying system, just do with-open-file.
(defmacro with-os-file ((name file &rest args) &body body)
  `(with-open-file (,name ,file ,@args)
     ,@body))

(defun read-directory (&key dir append-type full omit-hidden (errorp t))
  )

(defun map-directory (function &key dir append-type full omit-hidden collect
                                 recursive (errorp t) post-dir-function)
  )

(defun change-directory (&optional path)
  )

(defun current-directory ()
  (namestring *default-pathname-defaults*))

(defun remove-host (path)
  (loop :for i :from 0 :below (length path) :do
        (case (char path i)
          (#\: (return (if (= i (1- (length path)))
                           ""
                           (subseq path (1+ i)))))
          (#\/ (return path)))
        :finally (return path)))

;; Just use the implementation for most pathname stuff.

(defun %path-absolute-p (path)
  (let ((path (pathname path)))
    (and (pathname-directory path)
         (eq (car (pathname-directory path)) :absolute))))

(defun path-to-absolute (path)
  (when (not (%path-absolute-p *default-pathname-defaults*))
    (error "*default-pathname-defaults* isn't absolute, so we can't figure ~
            out relative paths."))
  (cond
    ((%path-absolute-p path) (namestring path))
    (t
     (let ((path (pathname path))
           (cur (pathname *default-pathname-defaults*))
           (new (merge-pathnames path)))
       (setf (pathname-directory new)
             (append (pathname-directory cur) (cdr (pathname-directory path))))
       (namestring path)))))

(defun %path-append (first-path &rest paths)
  "Append the elements ‘paths’ to ‘first-path’. Put a directory separator
between them if there isn't one already."
  (when (not (or (stringp first-path) (pathnamep first-path)))
    (error "FIRST-PATH should be pathname designator."))
  (let* ((first-path (os-pathname first-path))
         (outer-host (os-pathname-host first-path))
         (outer-device (os-pathname-device first-path)))
    (os-pathname-namestring
     (make-os-pathname
      :path
      (append (os-pathname-path first-path)
              (loop :for p :in (mapcar #'os-pathname paths)
                :when (or (not (equal (os-pathname-host p)) outer-host)
                          (not (equal (os-pathname-device p)) outer-device))
                   :do (error "Device or host in paths to append don't match.")
                :else
                  :nconc (os-pathname-path p)))
      :absolute-p (path-absolute-p first-path)
      :device (os-pathname-device first-path)
      :host (os-pathname-device first-path)))))

(defun parse-path (path)
  (let ((path (pathname path)))
    (make-os-pathname
     :path (cdr (pathname-directory path))
     :absolute-p (eq (car (pathname-directory path) :absolute))
     :device (pathname-device path)
     :host (pathname-host path))))

(defun os-pathname-namestring (os-path)
  (format nil "~@[~a:~]~:[~;/~]~{~a~^/~}"
          (os-pathname-host os-path)
          (os-pathname-absolute-p os-path)
	  (os-pathname-path os-path)))

;; @@@ this doesn't address the quoting issues
(defun os-pathname-pathname (os-path)
  "Return a pathname for an os-pathname."
  (check-type os-path os-pathname)
  (with-accessors ((path os-pathname-path)
		   (absolute-p os-pathname-absolute-p)
		   (device os-pathname-device)
		   (host os-pathname-host)) os-path
    (let* ((name (car (last path)))
	   (pos (position #\. name :from-end t))
	   (type nil))
      ;; This is trouble. When we have a name like ".foo", should we
      ;; have name be "" or nil, and type be "foo", or should we have
      ;; name be ".foo" and type be nil? It seems more popular to have
      ;; it the second way, so that's what we'll do, and just recommend
      ;; that you don't ever go back to old pathnames.
      (when (and pos (plusp pos))
	(setf type (subseq name (1+ pos))
	      name (subseq name 0 pos)))
      ;; This doesn't even address issues such as :version or
      ;; *default-pathname-defaults* etc.
      (make-pathname :host host
		     :device device
		     :directory `(,(if absolute-p :absolute :relative)
				  ,@(butlast path))
		     :name name
		     :type type))))

(defun hidden-file-name-p (name)
  "Return true if the file ‘name’ is normally hidden."
  (and name (> (length name) 0) (char= (char name 0) #\.)))

(defun superfluous-file-name-p (name)
  "Return true if the file NAME is considered redundant. On POSIX file
systems, this means \".\" and \"..\"."
  (and name (> (length name) 0)
       (or (and (= (length name) 1)
		(char= (char name 0) #\.))
	   (and (= (length name) 2)
		(char= (char name 0) #\.)
		(char= (char name 1) #\.)))))

(defmacro with-locked-file ((pathname &key (lock-type :write) (timeout 3)
                                       (increment 0.1)) &body body)
  body)

(defun is-executable (path &key user regular)
  ;; No such thing as executable files?
  nil)

(defun command-test (test path &optional path2)
  ;; Do nothing special.
  (if path2
      (funcall test path path2)
      (funcall test path)))

(defmacro without-access-errors (&body body)
  body)

;; @@@ These are just stupid

(defun maybe-append-app (base app-name)
  (if app-name
      (path-append (user-homedir-pathname) base app-name)
      (path-append (user-homedir-pathname) base)))

(defun data-dir (&optional app-name)
  (maybe-append-app "Data" app-name))

(defun config-dir (&optional app-name)
  (maybe-append-app "Config" app-name))

(defun data-path ()
  '("Data")
  )

(defun config-path ()
  '("Config")
  )

(defun cache-dir (&optional app-name)
  (maybe-append-app "Cache" app-name))

(defun runtime-dir (&optional app-name)
  (maybe-append-app "Runtime-Data" app-name))

(defun mounted-filesystems ()
  )

(defun get-filesystem-info ()
  )

(defun mount-point-of-file ()
  )

(defun filesystem-types ()
  )

(defparameter *mount-options* '())

(defun mount-filesystem ()
  )

(defun unmount-filesystem ()
  )

#|
;; So, you'll notice that using this metadata system can be lossy. I hate to
;; tell you, but that's just already the case with any files on almost every
;; operating system. The only way around that is to make sure every file
;; system storage written in the future allow for arbitrary metadata, like
;; this interface supports. I don't think the filesystems of the past can even
;; be patched to do so. I'm sure you can guess that won't happen. The best we
;; can do is make sure any storage system we create, supports arbitrary
;; metadata, and try deal with the differences. We should probably also be
;; able to give warnings or errors when metadata would be lost. In some cases
;; upper level software can work around this by putting metadata into the
;; normal file data, if the format supports it.

(defclass file-metadata-template ()
  ()
  (:documentation "Generic metadata."))

;; TYPE and FLAGS slots should only have things which can be reliably detected
;; on all systems and have nearly the same meaning and are useful.
(defclass base-file-metadata-template ()
  ((type
    :initarg :type :accessor metadata-template-type :initform nil :type file-type
    :documentation "Most general category of a file.")
   (size
    :initarg :size :accessor metadata-template-size :initform 0 :type integer
    :documentation "Size in bytes.")
   (flags ;; :hidden :immutable :compressed
    :initarg :flags :accessor metadata-template-flags :initform nil :type list
    :documentation "A list of keyword flags.")
   (creation-time
    :initarg :creation-time :accessor template-creation-time
    :initform nil :type dtime
    :documentation "When the file was created.")
   (access-time
    :initarg :access-time :accessor metadata-template-access-time
    :initform nil :type dtime
    :documentation "When the file was last accessed.")
   (modification-time
    :initarg :modification-time :accessor metadata-template-modification-time
    :initform nil :type dtime
    :documentation "When the file was last modified."))
  (:documentation "Least common denominator metadata, as in opsys:file-info."))

;; Supporting the things in uos:file-status
(defclass unix-file-metadata-template ()
  (device
   :initarg :device :accessor metadata-template-device
   :documentation "Device number.")
  (inode
   :initarg :inode :accessor metadata-template-inode :initform  :type 
   :documentation "Unix inode, which us usually an unique index number.")
  (mode
   :initarg :mode :accessor metadata-template-mode :initform 0 :type integer
   :documentation "Unix mode.")
  (links
   :initarg :links :accessor metadata-template-links :initform nil :type 
   :documentation "Number of hard links to the file.")
  (uid
   :initarg :uid :accessor metadata-template-uid
   :initform -1 :type integer
   :documentation "User identification number of the owner of the file.")
  (gid
   :initarg :gid :accessor metadata-template-gid
   :initform -1 :type integer
   :documentation "Group identification number of the group owning the file.")
  (device-type
   :initarg :device-type :accessor metadata-template-device-type
   :documentation "Device type code.")
  (access-time
   :initarg :access-time :accessor metadata-template-access-time
   ;;:initform nil :type uos:timespec
   :documentation "Time of last access.")
  (modify-time
   :initarg :modify-time :accessor metadata-template-modify-time
   ;;:initform nil :type uos:timespec
   :documentation "Time of last modification.")
  (change-time
   :initarg :change-time :accessor metadata-template-change-time
   ;;:initform nil :type uos:timespec
   :documentation "Time of last status change.")
  (birth-time
   :initarg :birth-time :accessor metadata-template-birth-time
   ;;:initform nil :type uos:timespec
   :documentation "Time the file was first created.")
  (size
   :initarg :size :accessor metadata-template-size
   :initform -1 :type integer
   :documentation "Size of the file in bytes.")
  (blocks
   :initarg :blocks :accessor metadata-template-blocks
   :initform -1 :type integer
   :documentation "Number of 512 byte blocks allocated to the file.")
  (block-size
   :initarg :block-size :accessor metadata-template-block-size
   :initform -1 :type integer
   :documentation "Size in bytes of file system blocks.")
  (flags
   :initarg :flags :accessor metadata-template-flags
   ;; :initform nil :type
   :documentation "Unix flags")
  (generation
   :initarg :generation :accessor metadata-template-generation
   ;; :initform nil :type ???
   :documentation "Generation number?"))
  (:documentation "Metadata typical on Unix filesystems."))

(defclass windows-file-metadata-template ()
  ()
  (:documentation "Generic metadata."))

(defclass file-metadata ()
  ((template
    :initarg :template :accessor file-metadata-template :initform nil
    :type (or file-metadata-template null)
    :documentation
    "Class describing the the metadata expected. NIL means, it is what it is.")
   (table
    :initarg :table :accessor file-metadata-table
    :documentation "Table of names and values."))
  (:documentation "Generic file metadata."))

(defun %rudimentary-get-file-info (pathname &key (follow-links t))
  (declare (ignore follow-links))
  (with-open-file (stream pathname :direction :input)
    (make-file-info :size (file-lenth stream)
		    :modification-time (file-write-date stream))))

(defmethod get-file-info-using-host ((host local-file-host) path
				      &key (follow-links t))
  (%rudimentary-get-file-info pathname :follow-links follow-links))

(defmethod get-file-info-using-host ((host remote-file-host) path
				     &key (follow-links t))
  (%rudimentary-get-file-info pathname :follow-links follow-links)))
|#

(defun get-file-info (path &key (follow-links t))
  "Return information about the file described by ‘path’ in a ‘file-info’
structure. If ‘follow-links’ is true (the default), then if ‘path’ is a symbolic
link, return information about the file it's linked to, otherwise return
information about the link itself."
  ;; (let ((path (translate-logical-pathname (merge-pathnames pathspec))))
  ;;   (get-file-info-using-host (pathname-host path) path
  ;;       		      :follow-links follow-links))
  )

(defun file-exists (filename)
  "Check that a file with ‘filename’ exists at the moment. But it might not exist
for long."
  )

(defun os-delete-file (pathname)
  "Delete a file. Doesn't monkey with the name, which should be a string.
Doesn't operate on streams."
  )

(defmacro with-os-file ((var pathname &key
			     (direction :input)
			     if-exists
			     if-does-not-exist) &body body)
  "Evaluate the body with the variable ‘var’ bound to a Windows file handle
opened on ‘filename’. ‘direction’, ‘if-exists’, and ‘if-does-not-exist’ are
simpler versions of the keywords used in Lisp open.
  ‘direction’         - supports :input, :output, and :io.
  ‘if-exists’         - supports :error and :append.
  ‘if-does-not-exist’ - supports :error, and :create.
"
  )

(defun set-file-time (path &key access-time modification-time)
  "Set the given times on ‘path’. The times are ‘os-time’ structures. Either
time can be :now to use the current time."
  )

(defmethod make-symbolic-link ((from string) (to string))
  "Make a symbolic link from ‘from’ to ‘to’."
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *supports-threads-p* t)

(defparameter *thread-type* 'mezzano.supervisor::thread)

(defun threadp (thread)
  (mezzano.supervisor::threadp thread))

(defun make-thread (function &key name)
  (mezzano.supervisor::make-thread function :name name))

(defun join-thread (thread)
  (mezzano.supervisor::thread-join thread))

(defun destroy-thread (thread)
  (mezzano.supervisor::terminate-thread thread))

(defun thread-name (thread)
  (mezzano.supervisor::thread-name thread))

(defun all-threads ()
  (mezzano.supervisor::all-threads))

(defun current-thread ()
  (mezzano.supervisor:current-thread))

(defun thread-alive-p (thread)
  (not (eql (mezzano.supervisor::thread-state thread) :dead)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Processes are just threads.

(defun suspend-process (&optional id)
  (when (or (null id) (eql id (current-thread)))
    ;; We could make a new suspender thread
    (error "suspend-process on current not implemented yet."))
  (mezzano.supervisor::stop-thread id))

(defun resume-process (id)
  (mezzano.supervisor::resume-thread id))

(defun terminate-process (id)
  (destroy-thread id))

(defun process-times (who)
  (let ((user-seconds 0) (user-microseconds 0)
        (system-seconds 0) (system-microseconds 0))
    (labels ((time-to-sec-and-msec (time)
               (let* ((sec (truncate time))
                      (msec (round (* (- time sec) 1000000))))
                 (cons sec msec)))
             (thread-times (thread)
               (let ((tt (time-to-sec-and-msec
                          (float (/ (thread-run-time thread)
                                    internal-time-units-per-second))))
                     (ts (time-to-sec-and-msec
                          (float (/ (thread-allocation-time thread)
                                    internal-time-units-per-second)))))
                 (values (car tt) (cdr tt) (car ts) (cdr ts)))))
      (ecase who
        (:self (thread-times (current-thread)))
        (:children
         ;; @@@ Mezzano doesn't keep track of the thread hierarchy.
         ;; Maybe we could add it?
         (thread-times (current-thread)))))))

(defun process-list ()
  (loop :for tt :in (all-threads)
        :collect (make-os-process
                  :id tt
                  :user (user-name)
                  ;; bytes-consed isn't really size, but it's something
                  :size (mezzano.supervisor::thread-bytes-consed tt)
                  :name (thread-name tt))))

(defun current-process-id ()
  (current-thread))

(defparameter *system-process-type* 'mezzano.supervisor:thread)

(defstruct mezzano-process
  "Detailed information about a Mezzano thread."
  id
  name
  state
  priority
  pool
  run-time
  allocation-time)

(defun system-process-info (id)
  (make-mezzano-process
   :id id
   :name (thread-name id)
   :state (mezzano.supervisor::thread-state id)
   :priority (mezzano.supervisor::thread-priority id)
   :pool (mezzano.supervisor::thread-pool id)
   :run-time (mezzano.supervisor::thread-run-time id)
   :allocation-time (mezzano.supervisor::allocation-time id)))

(defun system-process-list ()
  (loop :for tt :in (all-threads) :collect (system-process-info tt)))

(defun wait-and-chill ()
  ;; @@@ We should wait until a child thread exits, which means we have to
  ;; keep track of child threads.
  )

(defun check-jobs ()
  ;; @@@ We have to see if any child thread changes, which means we have to
  ;; keep track of child threads.
  )

(defun os-process-priority (&key user pid group)
  (when (or user group)
    (error "User or group priority isn't supported."))
  (let ((tt (or pid (current-thread))))
    (mezzano.supervisor::thread-priority thread)))

(defparameter *os-process-most-favorable-priority* :high) ;; :supervisor
(defparameter *os-process-least-favorable-priority* :low)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; time.lisp

;; There are
;; supervisor/time.lisp
;; supervisor/x86-64/time.lisp
;; supervisor/arm64/time.lisp
;; system/time.lisp

(defun high-precision-time-units-to-nanoseconds (itu)
  (* itu (truncate *cpu-speed* 1000000000)))

(defun get-time ()
  ;; @@@ This probably won't work on ARM
  (let ((seconds (get-universal-time))
        ;; The high precisions timer may be unrelated to the gross time which
        ;; in the CMOS "real time clock", but does it matter? Also I'm not
        ;; sure this is even correct and it probably loses precision.
        (nanoseconds (high-precision-time-units-to-nanoseconds
                      (get-high-precision-timer))))
    (values seconds nanoseconds)))

(defun set-time ()
  ;; Seems like this isn't provided. We could use the (setf rtc) code, but it
  ;; seems dangerous. OSdev wiki says we should disable NMI and wait some real
  ;; time [how? with busy loop code?] like so:
  ;;
  ;;   cli             /* Clear interrupts */
  ;;   mov al,index    /* move index address */
  ;;   out 0x70,al     /* copy address to CMOS register */
  ;;   /* some kind of real delay here is probably best */
  ;;   mov al,tvalue   /* move value to al*/
  ;;   out 0x71,al     /* write 1 byte to CMOS */
  ;;   sti             /* Enable interrupts*/
  ;;
  ;; At very least it should probably be inside safe-without-interrupts, but
  ;; what other issues are there? So anyway more research is probably required.
  )

(defun timezone-offset ()
  mezzano.internals::*time-zone*)

(defvar *timezone-name* nil)

(defun timezone-name ()
  ;; I don't think there's a good way to go from timezone-offset to name. You
  ;; would at least need longitude and latitude, and of course an up to date
  ;; database. So we just return one you can set if you want.
  *timezone-name*)

(defsetf timezone-name () (value)
  `(setf *timezone-name* ,value))

;; So I don't know how to make a timer call a callback asynchronously in this
;; thread, so it seems we can't use an interface like this.

(defun timer (&key (type :system))
  "Return the value of the timer of ‘type’ which is ignored, since there's only
one type, which is the value returned by ‘get-internal-run-time’."
  )

(defun set-timer (timer &key (type :real))
  "Set the interval timer to ‘timer’. ‘type’ is ignored since there's only one
type, which is the internal run time, as returned by ‘get-internal-run-time’."
  ;; (mezzano.internals:timer-arm )
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; events.lisp

;; I don't use the event stuff yet, but maybe we need ‘listen-for’ or
;; something like ‘lame-select?’

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; admin

(defun system-power-off ()
  )

(defun system-restart ()
  ;; Unsafe? Doesn't sync disks or wait for snapshotting?
  (mezzano.supervisor:reboot))

(defun system-suspend ()
  )

(defun swap-on ()
  )

(defun swap-off ()
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; terminals.lisp

(defvar *default-console-device-name* "Console") ;; bogus

(defun file-handle-terminal-p (handle)
  )

(defun file-handle-terminal-name ()
  )

(defun open-terminal ()
  )

(defun close-terminal ()
  )

(defun read-terminal-char ()
  )

(defun read-terminal-byte ()
  )

(defun read-until ()
  )

(defun write-terminal-char ()
  )

(defun write-terminal-string ()
  )

(defun slurp-terminal ()
  )

(defun set-terminal-mode ()
  )

(defun get-terminal-mode ()
  )

(defun get-window-size ()
  )

(defun reset-terminal-modes ()
  )

(defun drain-terminal ()
  )

(defun flush-terminal ()
  )

(defun terminal-time ()
  )

(defun query-terminal ()
  )

(defun with-terminal-signals ()
  )

(defun get-cursor-position ()
  )

(defun get-cursor-info ()
  )

(defun set-cursor-state ()
  )

(defun set-cursor-position ()
  )

(defun scroll-console ()
  )

(defun fill-console-char ()
  )

(defun fill-console-attribute ()
  )

(defun get-attributes ()
  )

(defun set-console-attribute (attribute)
  )

;; #:+FOREGROUND-BLUE+
;; #:+FOREGROUND-GREEN+
;; #:+FOREGROUND-RED+
;; #:+FOREGROUND-INTENSITY+
;; #:+BACKGROUND-BLUE+
;; #:+BACKGROUND-GREEN+
;; #:+BACKGROUND-RED+
;; #:+BACKGROUND-INTENSITY+

(defun get-console-title ()
  )

(defun set-console-title (title)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; communication.lisp

(defun network-host-name ()
  (machine-instance))

(defun network-domain-name ()
  "(none)") ;; what glibc does?

;; End
