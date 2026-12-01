;;;; test/adc.lisp -- ADC-DECOMPRESS on streams built opcode by opcode from the
;;;; format (each of the three opcodes at its limits, an overlapping run, the
;;;; errors).  The whole-disk check is fs-apple's NDIF test, against real Disk
;;;; Copy 6 images.  $LISP --script; the last line is "ADC PASS" or "ADC FAIL".

(unless (find-package "CRAM")
  (load (merge-pathnames "../src/packages.lisp" *load-truename*))
  (load (merge-pathnames "../src/adc.lisp" *load-truename*)))

(defvar *fails* 0)
(defun check (ok label) (unless ok (incf *fails*) (format t "FAIL: ~a~%" label)))
(defun o (&rest xs) (coerce xs '(simple-array (unsigned-byte 8) (*))))
(defun s (str) (map '(simple-array (unsigned-byte 8) (*)) #'char-code str))
(defun dec (&rest xs) (cram:adc-decompress (apply #'o xs)))
(defun same (a b) (equalp (coerce a 'list) (coerce b 'list)))

;; a literal: 1 byte (#x80) and 128 (#xFF)
(check (same (dec #x80 65) (s "A")) "a 1-byte literal")
(let ((lit (loop for i below 128 collect (mod (* 7 i) 256))))
  (check (same (apply #'dec #xFF lit) lit) "a 128-byte literal"))
;; a short match: "abc" then 3 bytes from 3 back (offset 2): abcabc
(check (same (dec #x82 97 98 99 #x00 2) (s "abcabc")) "a short match, the shortest")
;; the longest short match, 18, as a run from 1 back (offset 0): a x 19
(check (same (dec #x80 97 #x3C 0) (s (make-string 19 :initial-element #\a))) "a short match of 18, overlapping")
;; a short match's offset's high bits (B & 3): 260 back
(let* ((lit (loop for i below 260 collect (mod i 251)))
       (v (apply #'dec (append (list #xFF) (subseq lit 0 128) (list #xFF) (subseq lit 128 256)
                               (list #x83) (subseq lit 256 260) (list #x01 3)))))
  (check (same (subseq v 260) (subseq lit 0 3)) "a short match 260 back"))
;; a long match: 4 bytes (#x40) and 67 (#x7F), offsets 0 and 300
(check (same (dec #x80 120 #x40 0 0) (s "xxxxx")) "a long match of 4, a run")
(let* ((lit (loop for i below 301 collect (mod (* 3 i) 256)))
       (v (apply #'dec (append (list #xFF) (subseq lit 0 128) (list #xFF) (subseq lit 128 256)
                               (list #xAC) (subseq lit 256 301) (list #x7F 1 44)))))
  (check (= (length v) (+ 301 67)) "a long match of 67: the length")
  (check (same (subseq v 301) (subseq lit 0 67)) "a long match of 67, 301 back"))
;; SIZE, and the errors
(check (same (cram:adc-decompress (o #x80 65 #x00 0) :size 4) (s "AAAA")) "SIZE agrees")
(check (handler-case (progn (cram:adc-decompress (o #x80 65) :size 2) nil) (error () t)) "SIZE disagrees: an error")
(check (handler-case (progn (dec #x00 5) nil) (error () t)) "a match before the start: an error")
(check (handler-case (progn (dec #x83 1 2) nil) (error () t)) "a literal past the end: an error")
(check (= (length (cram:adc-decompress (o))) 0) "empty")
(format t "~&ADC ~A~%" (if (zerop *fails*) "PASS" "FAIL"))
