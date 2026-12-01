;;;; standalone.lisp — run the stand-alone test files (adc, crc16, lzma-roundtrip) in this image.
;;;;
;;;; Each of them is also a script of its own (`$LISP --script test/adc.lisp`, or modus), so it
;;;; defines CHECK and *FAILS* at top level.  Here each one is LOADed into a fresh package, so
;;;; their definitions don't meet, and its *FAILS* is read afterwards.

(in-package #:cram/test)

(defparameter *standalone* '("adc" "crc16" "lzma-roundtrip"))

(defun run-standalone ()
  "LOAD each stand-alone test into its own package => true if none failed."
  (let ((ok t))
    (dolist (name *standalone* ok)
      (let ((pkg (make-package (format nil "CRAM/TEST.~:@(~a~)" name) :use '(#:cl))))
        (unwind-protect
             (let ((*package* pkg))
               (load (asdf:system-relative-pathname "cram" (format nil "test/~a.lisp" name)))
               (let ((fails (symbol-value (find-symbol "*FAILS*" pkg))))
                 (unless (zerop fails) (setf ok nil))))
          (delete-package pkg))))))
