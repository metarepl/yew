;;;
;;; rlwrap.lisp - Run a program but add input line editing.
;;;

(defpackage :rlwrap
  (:documentation "Run a program adding input line editing.")
  (:use :cl :dlib :fatchar :terminal :ansi-terminal :cffi :opsys :opsys-unix :rl)
  (:import-from :lisp-term
                #:*term* #:term-master #:term-slave2 #:term-ansi
                #:term-quit-flag
                #:term-output-buffer #:term-output-count
                #:push-it #:*heckin-callback* #:safer-utf8-write
                #:emulate)
  (:export
   #:rlwrap
   #:!rlwrap
   ))
(in-package :rlwrap)

(defvar *prompted-once* nil)
(defvar *got-some-output* nil)

(defun rlwrap (program &key prompt)
  (let ((user-prompt prompt))
    (labels
      ((no-more-input ()
         "Return true if we guess there's no more input, after a short wait."
         (let* (real-result
                (result (ignore-errors
                         (setf real-result
                               (uos:lame-select `((,(term-master *term*) :read))
                                                ;; This is very bogus.
                                                0.042)))))
           (dbugf :lisp-term "no-more-input ~s ~s ~s~%"
                  `((,(term-master *term*) :read)) result real-result)
           (not result)))
       (partial-line-p ()
         "Return true if the last character output is not a newline."
         (and (plusp (term-output-count *term*))
              (not (find (aref (term-output-buffer *term*)
                               (1- (term-output-count *term*)))
                         #.(vector (char-code #\newline)
                                   (char-code #\return))))))
       (push-input (&rest args)
         "Send each of ‘args’ to the program as input."
         (nos:with-terminal-mode ((term-slave2 *term*))
           (set-terminal-mode (term-slave2 *term*) :echo nil)
           (map nil (_ (push-it nil _)) args)))
       (doof ()
         (let ((mode (get-terminal-mode (term-slave2 *term*)))
               input (result t))
           (when (plusp (term-output-count *term*))
             (setf *got-some-output* t))
           (when (and *got-some-output*
                      (terminal-mode-echo mode)
                      (terminal-mode-line mode)
                      (not (terminal-mode-raw mode))
                      (partial-line-p)
                      (no-more-input))
             (setf prompt (subseq (term-output-buffer *term*) 0
                                  (term-output-count *term*)))
             (dbugf :lisp-term "prompt 1 ~s~%" prompt)
             (setf prompt
                   (unicode:utf8-bytes-to-string
                    (subseq prompt
                            (let ((pos (position #.(char-code #\newline)
                                                 prompt :from-end t)))
                              (or (and pos (1+ pos))
                                  0)))))
             (dbugf :lisp-term "prompt 2 ~s~%" prompt)

             (when (plusp (term-output-count *term*))
               (safer-utf8-write (term-output-buffer *term*)
                                 0 (term-output-count *term*))
               (finish-output (term-ansi *term*))
               (setf (term-output-count *term*) 0))
             ;; @@@ process-ansi-chars
             (setf input (rl:rl :prompt
                                (or (and user-prompt
                                         (lish:symbolic-prompt-to-string
                                          nil user-prompt))
                                    prompt))
                   *prompted-once* t
                   result nil)
             (when input
               (push-input (unicode:string-to-utf8-bytes input)
                           #.(vector (char-code #\newline)))))
           result)))
      (let ((*heckin-callback* #'doof)
            (*prompted-once* nil)
            (*got-some-output* nil))
        (emulate :program program))
      (values))))

#+lish
(lish:defcommand rlwrap
  ((program string :optional nil :help "Program to run.")
   (prompt object :short-arg #\p
    :help "Prompt to use instead of what the program uses."))
  "Run a program adding command line editing."
  (rlwrap program :prompt prompt))

;; End
