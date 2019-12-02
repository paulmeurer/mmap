(in-package :cl-user)

;; TODO: add munmap-file()

(defpackage :mmap
  (:use :common-lisp)
  (:export #:mmap-file #:with-mmapped-file #:with-mmapped-file-when #:munmap-file
	   #:mmap-vector-size #:mmap-vector-address
	   #:mmap-ref #:mmap-ref64 #:mmap-ref32 #:mmap-ref64a #:mmap-ref16a #:set-mmap-ref64a #:mmap-ref32a  #:set-mmap-ref32a #:mmap-ref16a #:mmap-ref8 #:mmap-ref8a))

:eof