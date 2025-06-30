;;;								-*- Lisp -*-
;;; dgray.asd - System definition for dgray
;;;

(defsystem dgray
  :name               "dgray"
  :description        "Thin portability around Gray streams."
  :version            "0.1.0"
  :author             "Nibby Nebbulous <nibbula -(. @ .)- uucp!gmail.com>"
  :license            "GPL-3.0-only"
  :source-control	:git
  :long-description
"A very thin portability around Gray streams.

This creates a package that imports from the appropriate implementation
dependent Gray streams package, and exports only the necessary symbols. You
can then define your stream classes the inherit from the appropriate subclass
of ‘fundamental-stream’ and re-implement the ‘stream-*’ methods that are
required. This is basically compatible with trivial-gray-streams, but unlike
it, does not introduce another mostly pointless class hierarchy. That does
mean that you may be responsible yourself for fixing minor brokenness of some
implementations.

The clases are:
   fundamental-stream
   fundamental-input-stream fundamental-output-stream
   fundamental-character-stream fundamental-binary-stream
   fundamental-character-input-stream
   fundamental-character-output-stream
   fundamental-binary-input-stream
   fundamental-binary-output-stream

And the methods are:
   stream-read-char
   stream-unread-char stream-read-char-no-hang
   stream-peek-char stream-listen stream-read-line
   stream-clear-input stream-write-char stream-line-column
   stream-start-line-p stream-write-string stream-terpri
   stream-fresh-line stream-finish-output
   stream-force-output
   stream-clear-output stream-advance-to-column
   stream-read-byte stream-write-byte
   stream-file-position

Documentation of how to use all these can be found in Gray's original proposal,
and perhaps more conveniently in the SBCL manual in Section 11.3 “Gray Streams”."
  ;; :depends-on ()
  :components
  ((:file "dgray")))
