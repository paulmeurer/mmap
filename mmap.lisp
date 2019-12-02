;;;   -*- Mode: LISP; Package: MMAP; BASE: 10; Syntax: ANSI-Common-Lisp; -*-
;;
;; Copyright (c) 2014, Paul Meurer, Uni Research AS; University of Bergen
;; http://www.computing.uni.no/units/clu
;; http://clarino.uib.no
;; All rights reserved.
;; 
;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions are met:
;;     * Redistributions of source code must retain the above copyright
;;       notice, this list of conditions and the following disclaimer.
;;     * Redistributions in binary form must reproduce the above copyright
;;       notice, this list of conditions and the following disclaimer in the
;;       documentation and/or other materials provided with the distribution.
;;     * Neither the name of Uni Research AS or University of Bergen nor the
;;       names of its contributors may be used to endorse or promote products
;;       derived from this software without specific prior written permission.
;; 
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
;; ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
;; WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;; DISCLAIMED. IN NO EVENT SHALL UNI RESEARCH AS OR THE UNIVERSITY OF BERGEN BE LIABLE
;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
;; (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND
;; ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
;; (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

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

#+test
(with-mmapped-file (array-mmap "projects:iness;lfg-search;new;data;nob-sofie;2011-11-14;child-edge.vert-ary.newest" array-size :byte-size 32 :writep t)
  (debug array-size)(force-output) ;; 771
  (with-mmapped-file (text-mmap "projects:iness;lfg-search;new;data;nob-sofie;2011-11-14;child-edge.vert.newest" text-size :byte-size 16)
    (debug text-size)(force-output) ;; 1499
    #+test
    (sary::sary-multikey-qsort array-mmap text-mmap 0 array-size 0 text-size)))


#+test
(defparameter *mmap* (mmap-file "lisp:projects;korpuskel;data;elev;index.txt" 64))

#+test
(loop for i below 10
     do (print (mmap-ref *mmap* i)))

#+test
(print (mmap-ref *mmap* 1))

#+test
(print (mmap-ref8 *mmap* 1))
#+test
(print (mmap-ref16 *mmap* 5))

#+test
(print (mmap-ref32 *mmap* 1))
#+test
(print (mmap-ref64 *mmap* 2))

#+test
(loop for i below 100
     do (print (code-char (mmap-ref8 *mmap* i))))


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

#+ccl-duplicate
(defmacro set-mmap-ref32a (val mmap i)
  `(setf (sb-sys::sap-ref-32 ,mmap (ash ,i 2)) ,val))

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

#+test
(defparameter *mmap* (mmap-file "lisp:projects;korpuskel;data;avis-old;index.txt" 8))

#+test
(time
 (let (#+allegro
       (size (with-open-file (file-stream "lisp:projects;korpuskel;data;avis-old;index.txt")
	       (file-length file-stream)))
       #+allegro
       (addr (mmap-vector-address *mmap*)))
   (loop for i below 10000000 do
	#+old
	(mmap-ref *mmap* i)
	(sys::memref-int addr 0 i :unsigned-byte))))

#+allegro
(ff:def-foreign-type
    mmap
    (:struct
     (vector (:array :unsigned-char))))

#+allegroxxx
(defun mmap-ref (mmap i)
  (sys::memref-int (mmap-vector-address mmap)
		   0
		   (* i (mmap-vector-delta mmap))
		   (mmap-vector-type mmap)))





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

#+test
(loop for i below 100
     do (print (code-char (mmap-ref *mmap* i))))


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

#+allegroxx
(defmacro set-mmap-ref32a (val mmap i)
  `(setf (sys::memref-int ,mmap 0 (ash ,i 2) :unsigned-long32) ,val))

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

#+cclxxx
(defun mmap-ref (mmap i)
  (ecase (mmap-vector-type mmap)
    (8 (mmap-ref8 mmap i))
    (16 (mmap-ref16 mmap i))
    (32 (mmap-ref32 mmap i))
    (64 (mmap-ref64 mmap i))))

:eof
