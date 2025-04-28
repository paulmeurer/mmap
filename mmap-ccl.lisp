;;;   -*- Mode: LISP; Package: CL-USER; BASE: 10; Syntax: ANSI-Common-Lisp; -*-
;;
;; Copyright (c) 2014, Paul Meurer, University of Bergen
;; https://clarino.uib.no
;; All rights reserved.
;; 

(in-package :cl-user)

(defpackage :mmap
  (:use :common-lisp #+ccl :ccl)
  (:export #:mmap-file #:with-mmapped-file #:with-mmapped-file-when #:munmap-file
	   #:mmap-vector-size #:mmap-vector-address
	   #:mmap-ref #:mmap-ref64 #:mmap-ref32 #:mmap-ref64a #:mmap-ref16a #:set-mmap-ref64a #:mmap-ref32a  #:set-mmap-ref32a #:mmap-ref16a #:mmap-ref8 #:mmap-ref8a))

(in-package :mmap)

(eval-when (:compile-toplevel :execute)
  #+linuxppc-target
  (require "PPC-LINUX-SYSCALLS")
  #+linuxx8664-target
  nil;;(require "X8664-LINUX-SYSCALLS")
  #+darwinppc-target
  (require "DARWINPPC-SYSCALLS")
  #+darwinx8664-target
  (require "DARWINX8664-SYSCALLS")
  #+(and freebsd-target x8664-target)
  (require "X8664-FREEBSD-SYSCALLS")
  )

(eval-when (:load-toplevel :compile-toplevel :execute)
  (defstruct mmap-vector address size type delta))

(eval-when (:load-toplevel :compile-toplevel :execute)
  (defun mmap-file (file byte-size)
    "Use mmap() to map FILE-STREAM into memory."
    (let* ((fd (ccl::fd-open (ccl::native-translated-namestring file) #$O_RDONLY))
	   (len (ccl::fd-size fd)))
      (when (= -1 len)
	(error "mmap-file(): File ~s does not exist." file))
      (let ((addr (#_mmap (%null-ptr) ;; where to map (NIL if you don't care)?
			  len		; how much?
			  #$PROT_READ
			  #$MAP_SHARED ;;(logior #$MAP_PRIVATE #$MAP_FIXED)
			  fd
			  0))) ;; offset into the file
	(ccl::fd-close fd)
	(make-mmap-vector
	 :address addr
	 :size (* (/ len byte-size) 8)
	 :delta (/ byte-size 8)
	 :type byte-size)))))

(defmethod munmap-file ((mv t))
  nil)

(eval-when (:load-toplevel :compile-toplevel :execute)
  (defmethod munmap-file ((mv mmap-vector))
    (#_munmap (mmap-vector-address mv) (* (mmap-vector-size mv) (mmap-vector-delta mv)))))

(defun copy-mmap (mmap byte-size)
   "Creates a new encapsulation of the same mmap, with potentially different byte size."
   (make-mmap-vector
    :address (mmap-vector-address mmap)
    :size (/ (* (mmap-vector-size mmap) (mmap-vector-type mmap)) byte-size)
    :delta (/ byte-size 8)
    :type byte-size))

;; Amounts to BODY if WHEN is NIL
;; FIXME: size is not used.
(eval-when (:load-toplevel :compile-toplevel :execute)
  (defmacro with-mmapped-file ((mmap file size &key byte-size writep (when t)) &body body)
    (u::with-gensyms (fd len nbytes addr)
      `(let* ((,fd (when ,when (ccl::fd-open (ccl::native-translated-namestring ,file) (if ,writep #$O_RDWR #$O_RDONLY))))
	      (,len (when ,fd (ccl::fd-size ,fd)))
	      (,size (when ,fd (* (/ ,len ,byte-size) 8)))
	      (,addr nil))
	 (declare (ignorable ,size))
	 (unwind-protect
	      (progn (when ,fd (setf ,addr (#_mmap (%null-ptr) ;;,addr ;; where to map (NIL if you don't care)?
						   ,len ;; how much?
						   (if ,writep (logior #$PROT_READ #$PROT_WRITE) #$PROT_READ)
						   #$MAP_SHARED
						   ,fd
						   0))) ;; offset into the file
		     (let ((,mmap ,addr))
		       ,@body))
	   (when ,addr (#_munmap ,addr ,len #+orig ,nbytes))
	   (when ,fd (ccl::fd-close ,fd)))))))

#+ccl
(defun mmap-ref8 (mmap i)
  (%get-unsigned-byte (mmap-vector-address mmap) i))

#+ccl
(defun mmap-ref8a (mmap i)
  (%get-unsigned-byte mmap i))


(declaim (inline mmap-ref16a))

#+ccl
(defun mmap-ref16 (mmap i)
  (%get-unsigned-word (mmap-vector-address mmap) (ash i 1)))

#+ccl
(defun mmap-ref16a (mmap i)
  (declare (fixnum i))
  (%get-unsigned-word mmap (ash i 1)))

#+ccl
(defun mmap-ref32a (mmap i)
  (declare (fixnum i) (optimize (speed 3) (safety 0) (space 0)))
  (%get-unsigned-long mmap (ash i 2)))

#+ccl
(defmacro set-mmap-ref32a (val mmap i)
  `(setf (%get-unsigned-long ,mmap (ash ,i 2)) ,val))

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

#+ccl
(defun mmap-ref (mmap i)
  (ecase (mmap-vector-type mmap)
    (8 (mmap-ref8 mmap i))
    (16 (mmap-ref16 mmap i))
    (32 (mmap-ref32 mmap i))
    (64 (mmap-ref64 mmap i))))

:eof
