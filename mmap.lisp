;;;   -*- Mode: LISP; Package: MMAP; BASE: 10; Syntax: ANSI-Common-Lisp; -*-
;;
;; Copyright (c) 2014, Paul Meurer, University of Bergen
;; https://clarino.uib.no

(in-package :mmap)

#+sbcl
(require :sb-posix)

(defstruct mmap-vector address size type delta)

#+sbcl
(defun mmap-file (file byte-size)
  "Use mmap() to map FILE-STREAM into memory."
  (with-open-file (file-stream file)
    ;;(assert (> (file-length file-stream) 0))
    (let* ((size (file-length file-stream))
	   (addr (unless (zerop size)
		   (sb-posix:mmap nil ;; where to map (NIL if you don't care)?
				  size	; how much?
				  sb-posix:prot-read
				  sb-posix:map-shared
				  (sb-sys:fd-stream-fd file-stream)
				  0)))) ;; offset into the file
      (make-mmap-vector
       :address addr
       :size (* (/ size byte-size) 8)
       :delta (/ byte-size 8)
       :type byte-size))))

#+allegro
(defun mmap-file (file byte-size)
  "Use mmap() to map FILE-STREAM into memory."
  (with-open-file (file-stream file)
    (let* ((size (file-length file-stream))
	   (addr (bytemap::posix-mmap (cffi:null-pointer)
				      size
				      bytemap::PROT_READ
				      bytemap::MAP_SHARED
				      (excl::stream-input-handle file-stream)
				      0)))
      (make-mmap-vector
       :address addr
       :size (* (/ size byte-size) 8)
       :delta (/ byte-size 8)
       :type byte-size))))

(defmethod munmap-file ((mv t))
  nil)

#+sbcl
(defmethod munmap-file ((mv mmap-vector))
  (sb-posix:munmap (mmap-vector-address mv) (* (mmap-vector-size mv) (mmap-vector-delta mv))))

(defun copy-mmap (mmap byte-size)
   "Creates a new encapsulation of the same mmap, with potentially different byte size."
   (make-mmap-vector
    :address (mmap-vector-address mmap)
    :size (/ (* (mmap-vector-size mmap) (mmap-vector-type mmap)) byte-size)
    :delta (/ byte-size 8)
    :type byte-size))

;; Amounts to BODY if WHEN is NIL
#+sbcl
(eval-when (:load-toplevel :compile-toplevel :execute)
  (defmacro with-mmapped-file ((mmap file size &key byte-size writep (when t)) &body body)
    (u::with-gensyms (file-stream fd len addr)
      `(let* ((,file-stream (open ,file :direction (if ,writep :io :input)))
	      (,fd (when ,when (sb-sys:fd-stream-fd ,file-stream)))
	      (,len (when ,fd (file-length ,file-stream)))
	      (,size (when ,fd (* (/ ,len ,byte-size) 8)))
	      (,addr nil))
	 (unwind-protect
	      (progn (when ,fd
		       (setf ,addr
			     (sb-posix:mmap
			      nil
			      ,len ;; how much?
			      (if ,writep (logior sb-posix:prot-read sb-posix:prot-write) sb-posix:prot-read)
			      sb-posix:map-shared
			      ,fd
			      0))) ;; offset into the file
		     (let ((,mmap ,addr))
		       ,@body))
	   (when ,addr (sb-posix:munmap ,addr ,len))
	   (when ,fd (close ,file-stream)))))))

#+allegro
(eval-when (:load-toplevel :compile-toplevel :execute)
  (defmacro with-mmapped-file ((mmap file size &key byte-size writep (when t)) &body body)
    (u::with-gensyms (file-stream fd len addr)
      `(let* ((,file-stream (open ,file :direction (if ,writep :io :input)
				  :if-exists :overwrite))
	      (,fd (when ,when (excl:stream-input-fn ,file-stream)))
	      (,len (when ,fd (file-length ,file-stream)))
	      (,size (when ,fd (* (/ ,len ,byte-size) 8)))
	      (,addr nil))
	 (unwind-protect
	      (progn (when ,fd
		       (setf ,addr
			     (bytemap::posix-mmap
			      (cffi:null-pointer)
			      ,len ;; how much?
			      (if ,writep
				  (logior bytemap::PROT_READ bytemap::PROT_WRITE)
				  bytemap::PROT_READ)
			      bytemap::MAP_SHARED
			      ,fd
			      0))) ;; offset into the file
		     (let ((,mmap ,addr))
		       ,@body))
	   (when ,addr (bytemap::posix-munmap ,addr ,len))
	   (when ,fd (close ,file-stream)))))))

#+sbcl
(defun mmap-ref8 (mmap i)
  (sb-sys::sap-ref-8 (mmap-vector-address mmap) i))

#+sbcl
(defun mmap-ref8a (mmap i)
  (sb-sys::sap-ref-8 mmap i))

#+sbcl
(defun mmap-ref16 (mmap i)
  (sb-sys::sap-ref-16 (mmap-vector-address mmap) (ash i 1)))

#+sbcl
(defun mmap-ref16a (mmap i)
  (declare (fixnum i))
  (sb-sys::sap-ref-16 mmap (ash i 1)))

#+sbcl
(defun mmap-ref32 (mmap i)
  (the fixnum (sb-sys::sap-ref-32 (mmap-vector-address mmap) (ash i 2))))

#+sbcl
(defun mmap-ref32a (mmap i)
  (sb-sys::sap-ref-32 mmap (ash i 2)))

#+allegro
(defmacro set-mmap-ref32a (val mmap i)
  `(setf (sys::memref-int ,mmap
			  0
			  (* ,i 4)
			  :unsigned-long32)
	 ,val))

#+sbcl
(defun mmap-ref64 (mmap i)
  (sb-sys::sap-ref-64 (mmap-vector-address mmap) (ash i 3)))

#+sbcl
(defun mmap-ref64a (mmap i)
  (sb-sys::sap-ref-64 mmap (ash i 3)))

(defun mmap-ref (mmap i)
  (declare (fixnum i))
  (ecase (mmap-vector-type mmap)
    (8 (mmap-ref8 mmap i))
    (16 (mmap-ref16 mmap i))
    (32 (mmap-ref32 mmap i))
    (64 (mmap-ref64 mmap i))))

#+allegro
(ff:def-foreign-type
    mmap
    (:struct
     (vector (:array :unsigned-char))))

#+allegro
(defun mmap-ref64 (mmap i)
  (sys::memref-int (mmap-vector-address mmap)
		   0
		   (* i 8)
		   :unsigned-long64))

#+allegro
(defun mmap-ref32 (mmap i)
  (sys::memref-int (mmap-vector-address mmap)
		   0
		   (* i 4)
		   :unsigned-long32))

#+allegro
(defun mmap-ref32a (mmap i)
  (sys::memref-int mmap
		   0
		   (* i 4)
		   :unsigned-long32))

#+allegro
(defun mmap-ref16 (mmap i)
  (sys::memref-int (mmap-vector-address mmap)
		   0
		   (* i 2)
		   :unsigned-word))

#+allegro
(defun mmap-ref16a (mmap i)
  (sys::memref-int mmap
		   0
		   (* i 2)
		   :unsigned-word))

#+allegro
(defun mmap-ref8 (mmap i)
  (sys::memref-int (mmap-vector-address mmap)
		   0
		   i
		   :unsigned-byte))

#+allegro
(defun mmap-ref8a (mmap i)
  (sys::memref-int mmap
		   0
		   i
		   :unsigned-byte))

#+ccl
(defun mmap-ref8 (mmap i)
  (%get-unsigned-byte (mmap-vector-address mmap) i))

#+ccl
(defun mmap-ref8a (mmap i)
  (%get-unsigned-byte mmap i))


#+ccl
(defun mmap-ref16 (mmap i)
  (%get-unsigned-word (mmap-vector-address mmap) (ash i 1)))

#+ccl
(defun mmap-ref16a (mmap i)
  (declare (fixnum i))
  (%get-unsigned-word mmap (ash i 1)))

#+ccl
(defun mmap-ref32a (mmap i)
  (%get-unsigned-long mmap (ash i 2)))

#+ccl
(defmacro set-mmap-ref32a (val mmap i)
  `(setf (%get-unsigned-long ,mmap (ash ,i 2)) ,val))

#+allegro
(defun set-mmap-ref32a (val mmap i)
  (setf (sys::memref-int mmap 0 (ash i 2) :unsigned-long32) val))

#+ccl
(defun mmap-ref32 (mmap i)
  (%get-unsigned-long (mmap-vector-address mmap) (ash i 2)))

#+ccl
(defun mmap-ref64 (mmap i)
  (%%get-unsigned-longlong (mmap-vector-address mmap) (ash i 3)))

#+ccl
(defun mmap-ref64a (mmap i)
  (%%get-unsigned-longlong mmap (ash i 3)))

#+ccl
(defmacro set-mmap-ref64a (val mmap i)
  `(setf (%%get-unsigned-longlong ,mmap (ash ,i 3)) ,val))

:eof
