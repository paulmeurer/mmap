;;;   -*- Mode: LISP; Package: COMMON-LISP-USER; BASE: 10; Syntax: ANSI-Common-Lisp; -*-
;;
;; Copyright (c) 2014, Paul Meurer, University of Bergen
;; http://clarino.uib.no
;; All rights reserved.

(in-package :cl-user)

(asdf:defsystem :mmap
  :name "mmap"
  :author "Paul Meurer <paul.meurer@uni.no>"
  :maintainer "Paul Meurer <paul.meurer@uni.no>"
  :licence "Lesser Lisp General Public License"
  :description "mmap wrapper"
  :depends-on (#+allegro :bytemap :utilities)
  :serial t
  :components ((:file "package")
	       (:file #-ccl "mmap" #+ccl "mmap-ccl"))
  :in-order-to ((load-op (compile-op :mmap)))
  )

:eof
