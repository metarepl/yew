;;;
;;; pcf.lisp - Read PCF fonts.
;;;

(defpackage :font-pcf
  (:documentation "Read PCF fonts.")
  (:use :cl :dlib :file-format :font)
  (:nicknames :pcf)
  (:export
   #:read-font
   #:read-pcf
   #:pcf-font
   #:pcf-file-format

   ;; internal stuff
   #:pcf-table
   #:pcf-table-type #:prf-table-format #:pcf-table-size #:pcf-table-offset

   #:metric
   #:metric-left-side-bearing
   #:metric-right-side-bearing
   #:metric-character-width
   #:metric-ascent
   #:metric-descent
   #:metric-attributes

   #:accel
   #:accel-no-overlap
   #:accel-constant-metrics
   #:accel-terminal-font
   #:accel-constant-width
   #:accel-ink-inside
   #:accel-ink-metrics
   #:accel-draw-direction
   #:accel-anamorphic
   #:accel-cachable
   #:accel-font-ascent
   #:accel-font-descent
   #:accel-max-overlap
   #:accel-min-bounds
   #:accel-max-bounds
   #:accel-ink-min-bounds
   #:accel-ink-max-bounds

   #:bitmap
   #:bitmap-offset
   #:bitmap-size
   #:bitmap-data

   #:encoding
   #:encoding-first-column
   #:encoding-last-column
   #:encoding-first-row
   #:encoding-last-row
   #:encoding-default-character
   #:encoding-all-exist
   #:encoding-offsets

   #:glyph-name
   #:glyph-name-code
   #:glyph-name-name

   #:pcf
   #:pcf-stream
   #:pcf-tables
   #:pcf-properties
   #:pcf-accelerators
   #:pcf-metrics
   #:pcf-bitmaps
   #:pcf-ink-metrics
   #:pcf-encodings
   #:pcf-glyph-names
   ))
(in-package :font-pcf)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *version* 1))

(defparameter *magic*
  #.(concatenate 'vector
                 (vector *version*)
                 (map 'vector #'char-code (reverse "pcf"))))

(defconstant +default-format+             0)
(defconstant +has-inkbounds+          #x100)
(defconstant +has-compressed-metrics+ #x100)

(defconstant +too-big+ (ash 1 14)
  "A number that's probably too big for a value in the font.")

(defmacro check-too-big (n &optional desc (limit +too-big+))
  "Error if a number ‘n’ is too big to be reasonable. Just call this with
variable name, so you don't get multiple evaluation, mmmkay??"
  `(when (> ,n ,limit)
     (error "~a is too big ~s #x~x." (or ,desc ',n) ,n ,n)))

(defun format-code= (a b)
  (= (logand #xffffff00 a) (logand #xffffff00 b)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *table-type-names*
    '(properties accelerators metrics bitmaps ink-metrics bdf-encodings
      swidths glyph-names bdf-accelerators))

  (defparameter *table-types*
    (loop :for i :from 0
          :for name :in *table-type-names*
          :collect (cons (symbolify (s+ "+" name "+")) (ash 1 i)))))

(defun type-name (number)
  "Return the type name for the type number."
  (car (rassoc number *table-types*)))

(defun type-number (name)
  "Return the type number for the type name."
  (symbol-value name))

(macrolet ((define-types ()
             `(progn
                ,@(loop :for i :from 0
                        :for name :in *table-type-names*
                        :collect
                           `(defconstant ,(symbolify (s+ "+" name "+"))
                              ,(ash 1 i))))))
  (define-types))

(defclass pcf-font (font)
  ()
  (:documentation "A Portable Compiled Format font."))

(defclass pcf-file-format (file-format)
  ()
  (:default-initargs
   :name "PCF"
   :description "X11 Portable Compiled Font"
   :extensions '("pcf")
   :mime-types '("font/x-pcf")))

(defstruct pcf-table
  type
  format
  size
  offset)

(defstruct prop
  num
  name
  string-p
  value)

(defstruct metric
  left-side-bearing
  right-side-bearing
  character-width
  ascent
  descent
  attributes)

(defstruct accel
  no-overlap
  constant-metrics
  terminal-font
  constant-width
  ink-inside
  ink-metrics
  draw-direction
  (anamorphic nil :type boolean)
  (cachable t :type boolean)
  font-ascent
  font-descent
  max-overlap
  min-bounds
  max-bounds
  ink-min-bounds
  ink-max-bounds)

(defstruct bitmap
  offset
  size
  data)

(defstruct encoding
  first-column
  last-column
  first-row
  last-row
  default-character
  (all-exist t :type boolean)
  offsets)

(defstruct glyph-name
  code
  name)

(defstruct pcf
  stream
  tables
  properties
  accelerators
  metrics
  bitmaps
  ink-metrics
  encodings
  glyph-names)

(defun find-table (name pcf)
  "Return the table definition for type ‘name’."
  (find name (pcf-tables pcf) :key #'pcf-table-type))

(defun byte-format (format)
  (if (zerop (logand format (ash 1 2))) :lsb-first :msb-first))

(defun bit-format (format)
  (if (zerop (logand format (ash 1 3))) :lsb-first :msb-first))

(defun read-short (stream &optional (format :lsb-first))
  (when (numberp format)
    (setf format (byte-format format)))
  (ecase format
    (:lsb-first
     (let ((unsigned (logior (read-byte stream)
                             (ash (read-byte stream) 8))))
       (if (logbitp 15 unsigned)
           ;; convert in two's complement
           (- (logand #xffff (1+ (lognot unsigned))))
           unsigned)))
    (:msb-first
     (let ((unsigned (logior (ash (read-byte stream) 8)
                             (read-byte stream))))
       (if (logbitp 15 unsigned)
           ;; (- (ldb (byte 15 0) unsigned))
           (- (logand #xffff (1+ (lognot unsigned))))
           unsigned)))))

(defun read-word (stream &optional (format :lsb-first))
  (let ((word (make-array 4 :element-type '(unsigned-byte 8))))
    (when (numberp format)
      (setf format (byte-format format)))
    (read-sequence word stream)
    (ecase format
      (:lsb-first
       (logior (aref word 0)
               (ash (aref word 1) 8)
               (ash (aref word 2) 16)
               (ash (aref word 3) 24)))
      (:msb-first
       (logior (aref word 3)
               (ash (aref word 2) 8)
               (ash (aref word 1) 16)
               (ash (aref word 0) 24))))))

(defun check-version (stream)
  "Make sure the next word in ‘stream’ is the right version."
  (let ((word (make-array 4 :element-type '(unsigned-byte 8))))
    (read-sequence word stream)
    (equalp word *magic*)))

(defun check-format (stream)
  "Make sure the next word in ‘stream’ is the right format."
  (let ((format (read-word stream)))
    (when (/= (logand format #xffffff00) #x00000000)
      (error "format is wrong? #x~x" format))
    format))

(defun seek-to-table (pcf name)
  (with-slots (stream) pcf
    (let ((table (find-table name pcf)))
      (file-position stream (pcf-table-offset table)))))

(defun read-contents (pcf)
  (with-slots (stream tables) pcf
    (when (not (check-version stream))
      (error "Font version doesn't match for PCF."))
    (let ((count (read-word stream)))
      (setf tables (make-array count))
      (loop :for i :from 0 :below count :do
        (setf (aref tables i) (make-pcf-table
                               :type (type-name (read-word stream))
                               :format (read-word stream)
                               :size (read-word stream)
                               :offset (read-word stream)))))))

(defun read-properties (pcf)
  (with-slots (stream properties) pcf
    (seek-to-table pcf '+properties+)
    (let* ((format (check-format stream))
           (n (read-word stream (byte-format format)))
           prop-string string-size strings props)
      (check-too-big n "Property count")
      (setf props
            (loop :for i :from 0 :below n
                  :collect (make-prop :num (read-word stream format)
                                      :string-p (plusp (read-byte stream))
                                      :value (read-word stream format))))
      ;; @@@ skip padding?
      (let ((skip (- 4 (logand n 3)))) ;; @@@ this is crap
        (setf skip (if (= skip 4) 0 skip))
        (dotimes (i skip)
          (read-byte stream)))
      (setf string-size (read-word stream format))
      (check-too-big string-size "Property string size")
      (setf prop-string (make-array string-size
                                    :element-type '(unsigned-byte 8)))
      (read-sequence prop-string stream)
      (setf prop-string (map 'string (_ (or (code-char _) #\?))
                             prop-string)
            strings (split-sequence (code-char 0) prop-string))
      (loop :for p :in props :do
            (setf (prop-name p) (pop strings))
            (when (prop-string-p p)
              (setf (prop-value p) (pop strings))))
      ;; Convert to an alist.
      (setf (pcf-properties pcf)
            (loop :for p :in props
                  :collect (cons (prop-name p) (prop-value p)))))))

(defun read-metric (pcf format)
  (with-slots (stream) pcf
    (make-metric
     :left-side-bearing   (read-short stream format)
     :right-side-bearing  (read-short stream format)
     :character-width     (read-short stream format)
     :ascent              (read-short stream format)
     :descent             (read-short stream format)
     :attributes          (read-short stream format))))

(defun read-compressed-metric (pcf format)
  (declare (ignore format))
  (flet ((small () (- (read-byte (pcf-stream pcf)) 128)))
    (make-metric
     :left-side-bearing   (small)
     :right-side-bearing  (small)
     :character-width     (small)
     :ascent              (small)
     :descent             (small)
     :attributes          0)))

(defun read-accelerators (pcf type)
  (with-slots (stream tables accelerators) pcf
    (ecase type
      (+accelerators+
       ;; Don't read these +accelerators+ if +bdf-accelerators+ are present.
       (when (find '+bdf-accelerators+ tables :key #'pcf-table-type)
         (return-from read-accelerators nil)))
      (+bdf-accelerators+
       (when (not (find '+bdf-accelerators+ tables :key #'pcf-table-type))
         ;; None to read.
         (return-from read-accelerators nil))))

    (seek-to-table pcf type)

    (let ((format (read-word stream)))
      (when (not (or (format-code= format +DEFAULT-FORMAT+)
                     (format-code= format +HAS-INKBOUNDS+)))
        (error "format for accelerators is wrong? ~s" format))
      (setf accelerators
            (make-accel
             :no-overlap       (read-byte stream)
             :constant-metrics (read-byte stream)
             :terminal-font    (read-byte stream)
             :constant-width   (read-byte stream)
             :ink-inside       (read-byte stream)
             :ink-metrics      (read-byte stream)
             :draw-direction   (prog1 (read-byte stream)
                                 #| padding |# (read-byte stream))
             :font-ascent      (read-word stream format)
             :font-descent     (read-word stream format)
             :max-overlap      (read-word stream format)
             :min-bounds       (read-metric pcf format)
             :max-bounds       (read-metric pcf format)))

      (setf (accel-ink-min-bounds accelerators)
            (if (format-code= format +HAS-INKBOUNDS+)
                (read-metric pcf format)
                (accel-min-bounds accelerators))
            (accel-ink-max-bounds accelerators)
            (if (format-code= format +HAS-INKBOUNDS+)
                (read-metric pcf format)
                (accel-max-bounds accelerators))))))

(defun read-metrics (pcf)
  (with-slots (stream metrics) pcf
    (seek-to-table pcf '+metrics+)
    (let* ((format (read-word stream))
           (compressed-p nil)
           (n (cond
               ((format-code= format +default-format+)
                (read-word stream format))
               ((format-code= format +has-compressed-metrics+)
                (setf compressed-p t)
                (read-short stream format))
               (t
                (error "metrics format is wrong? ~s" format)))))
      (check-too-big n "Metric count" char-code-limit) ;; XXX wrong
      (setf metrics (make-array n))
      (if compressed-p
          (loop :for i :from 0 :below n :do
            (setf (aref metrics i) 
                  (read-compressed-metric pcf format)))
          (loop :for i :from 0 :below n :do
            (setf (aref metrics i) 
                  (read-metric pcf format)))))))

(defconstant +glyph-pad-options+ 4) ; ?
(defconstant +glyph-pad-mask+ 3)

(defun read-bitmaps (pcf)
  (with-slots (stream metrics bitmaps) pcf
    (let (format n)
      (seek-to-table pcf '+bitmaps+)
      (when (not (format-code= (setf format (read-word stream))
                               +default-format+))
        (error "bitmap format isn't right ~x" format))
      (setf n (read-word stream format))
      (when (/= n (length metrics))
        (error "number of bitmaps don't match metrics ~s" n))

      (setf bitmaps (make-bitmap :offset (make-array n)
                                 :size (make-array +glyph-pad-options+)))
      (with-slots (offset size data) bitmaps
        (loop :for i :from 0 :below n :do
          (setf (aref offset i) (read-word stream format)))

        (loop :for i :from 0 :below +glyph-pad-options+ :do
          (setf (aref size i) (read-word stream format)))

        (let ((data-size (aref size (logand format +glyph-pad-mask+))))
          (setf data (make-array data-size :element-type '(unsigned-byte 8)))
          (read-sequence data stream))

        ;; @@@ correct the bit and byte order of ‘data’ based on ‘format’
        ;; @@@ repad glyphs according to metrics if format mismatch?
        ))))

(defun read-ink-metrics (pcf)
  (with-slots (stream metrics ink-metrics) pcf
    ;; Ink metrics are optional?
    (when (find-table '+ink-metrics+ pcf)
      (seek-to-table pcf '+ink-metrics+)
      (let* ((format (read-word stream))
             (compressed-p nil)
             (n (cond
                  ((format-code= format +default-format+)
                   (read-word stream format))
                  ((format-code= format +has-compressed-metrics+)
                   (setf compressed-p t)
                   (read-short stream format))
                  (t
                   (error "Ink metric format code is wrong ~s" format)))))
        (when (/= n (length metrics))
          (error "Ink metrics count differs from metrics count ~s" n))
        (setf ink-metrics (make-array n))
        (if compressed-p
            (loop :for i :from 0 :below n :do
              (setf (aref ink-metrics i) (read-compressed-metric pcf format)))
            (loop :for i :from 0 :below n :do
              (setf (aref ink-metrics i) (read-metric pcf format))))))))

(defun read-encoding (pcf)
  (with-slots (stream encodings) pcf
    (seek-to-table pcf '+bdf-encodings+)
    (let* ((format (read-word stream))
           (n 0))
      (setf encodings (make-encoding
                       :first-column (read-short stream format)
                       :last-column (read-short stream format)
                       :first-row (read-short stream format)
                       :last-row (read-short stream format)
                       :default-character (read-short stream format)))
      (with-slots (first-column last-column first-row last-row
                   default-character all-exist offsets) encodings
        (setf n (* (1+ (- last-column first-column))
                   (1+ (- last-row first-row)))
              offsets (make-array n))
        (loop :with s = 0
          :for i :from 0 :below n :do
            (setf s (read-short stream format)
                  (aref offsets i) s)
            (when (minusp s)
              (setf all-exist nil)))))))

(defun read-string (stream)
  (with-output-to-string (str)
    (loop :with byte
      :do
      (setf byte (read-byte stream))
      (when (and (plusp byte) (code-char byte))
        (write-char (code-char byte) str))
      :while (plusp byte))))

(defun read-glyph-names (pcf)
  (with-slots (stream glyph-names) pcf
    (when (find-table '+glyph-names+ pcf)
      (seek-to-table pcf '+glyph-names+)
      (let* ((format (read-word stream))
             (n (read-word stream format))
             (a (read-word stream format))) ; ??
        (declare (ignore a))
        ;; @@@ check for +default-format+ ?
        (setf glyph-names (make-array n :element-type 'glyph-name
                                      :initial-element (make-glyph-name)))
        (loop :for i :from 0 :below n :do
          (setf (aref glyph-names i)
                (make-glyph-name :code (read-word stream format))))
        (loop :for i :from 0 :below n :do
          (setf (glyph-name-name (aref glyph-names i))
                (read-string stream)))))))

(defun read-data (pcf)
  (read-properties pcf)
  (read-accelerators pcf '+accelerators+)
  (read-metrics pcf)
  (read-bitmaps pcf)
  (read-ink-metrics pcf)
  (read-encoding pcf)
  (read-glyph-names pcf)
  (read-accelerators pcf '+bdf-accelerators+))

(defun read-pcf (file-name &key synopsis)
  (let ((pcf (make-pcf)))
    (with-open-file (stream file-name :direction :input
                                      :element-type '(unsigned-byte 8))
      (setf (pcf-stream pcf) stream)
      (read-contents pcf)
      (cond
        (synopsis
         (read-properties pcf))
        (t
         (read-data pcf))))
    (setf (pcf-stream pcf) nil)
    pcf))

(defun guess-pcf (thing)
  (with-open-file-or-stream (stream thing :direction :input
                                          :element-type '(unsigned-byte 8))
    (check-version stream)))

(defun write-pcf (font thing)
  (declare (ignore font thing)))

#|──────────────────────────────────────────────────────────────────────────┤#
 │ File format methods
 ╰|#

(register-file-format :pcf (make-instance 'pcf-file-format))

(defmethod read-file-format (file (format (eql :pcf)))
  (read-pcf file))

(defmethod read-file-format (file (format pcf-file-format))
  (read-pcf file))

(defmethod write-file-format (font file (format (eql :pcf)))
  (write-pcf font file))

(defmethod write-file-format (font file (format pcf-file-format))
  (write-pcf font file))

(defmethod guess-file-format (file (format (eql :pcf)))
  (guess-pcf file))

(defmethod guess-file-format (file (format pcf-file-format))
  (guess-pcf file))

(defmethod read-file-synopsis-format (file (format (eql :pcf)))
  (read-pcf file :synopsis t))

(defmethod read-file-synopsis-format (file (format pcf-file-format))
  (read-pcf file :synopsis t))

;; End
