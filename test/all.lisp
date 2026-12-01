;;;; test/all.lisp -- every test/*-test.lisp script, in this image, for bin/test.
;;;;
;;;; The scripts stay plain CL a bare Lisp can run alone ($LISP --script
;;;; test/hfs-test.lisp, or under Modus): each loads lib/ and cram's files itself
;;;; unless FS-APPLE and CRAM are already there, as they are here, where ASDF loaded
;;;; them.  Each counts its failures in CL-USER::*FAILS*; RUN zeroes it before a
;;;; script and signals an error if any failed, because test-op ignores what PERFORM
;;;; returns.

(defpackage #:fs-apple/test (:use #:cl) (:export #:run))
(in-package #:fs-apple/test)

(defparameter *scripts*
  '("apm-test" "packbits-test" "rsrc-macbinary-test" "appledouble-diskcopy-test" "hfs-test"))

(defun run ()
  (let ((dir (asdf:system-relative-pathname "fs-apple" "test/"))
        (failed '()))
    (dolist (name *scripts*)
      (let ((fails (intern "*FAILS*" "CL-USER")) (checks (intern "*CHECKS*" "CL-USER")))
        (setf (symbol-value fails) 0 (symbol-value checks) 0)
        (let ((*package* (find-package "CL-USER")))
          (load (merge-pathnames (concatenate 'string name ".lisp") dir)))
        (unless (eql (symbol-value fails) 0) (push name failed))))
    (when failed (error "fs-apple: failed: ~{~a~^, ~}" (reverse failed)))
    t))
