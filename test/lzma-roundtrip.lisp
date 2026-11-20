;;;; test/lzma-roundtrip.lisp -- src/lzma.lisp against itself: every kind of
;;;; input through LZMA-COMPRESS and back.  Portable CL (sbcl --script, or Modus,
;;;; with CRAM loaded first or this file's loads).  The last line is
;;;; "LZMA-ROUNDTRIP PASS" or "LZMA-ROUNDTRIP FAIL".  test/lzma-xz.lisp is the
;;;; oracle: xz's own encoder and decoder against ours.

(unless (find-package "CRAM")
  (load (merge-pathnames "../src/packages.lisp" *load-truename*))
  (load (merge-pathnames "../src/lzma.lisp" *load-truename*)))

(defvar *checks* 0)
(defvar *fails* 0)
(defun check (ok label)
  (setq *checks* (+ *checks* 1))
  (unless ok (setq *fails* (+ *fails* 1)) (format t "FAIL: ~a~%" label)))

(defun octets (n fn)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (funcall fn i)))))

(defun round-trip (label v &rest keys)
  (let* ((c (apply #'cram:lzma-compress v keys))
         (d (cram:lzma-decompress c :lc (getf keys :lc 3) :lp (getf keys :lp 0) :pb (getf keys :pb 2)))
         (s (cram:lzma-decompress c :lc (getf keys :lc 3) :lp (getf keys :lp 0) :pb (getf keys :pb 2)
                                    :size (length v))))
    (check (equalp d v) (format nil "~A: to the end marker" label))
    (check (equalp s v) (format nil "~A: by size" label))
    (length c)))

(round-trip "empty" (octets 0 (lambda (i) i)))
(round-trip "one byte" (octets 1 (lambda (i) (+ i 65))))
(round-trip "a run" (octets 5000 (lambda (i) (declare (ignore i)) 7)))
(round-trip "text" (map '(vector (unsigned-byte 8)) #'char-code
                        "the quick brown fox jumps over the lazy dog; the quick brown fox again"))
(round-trip "noise" (let ((x 12345)) (octets 4000 (lambda (i) (declare (ignore i))
                                                    (setq x (mod (+ (* x 1103515245) 12345) 2147483648))
                                                    (ldb (byte 8 16) x)))))
(round-trip "structured" (octets 60000 (lambda (i) (if (< (mod i 1000) 500) (logand (* i 7) 255) (mod (floor i 3) 7)))))
(round-trip "lc 2 lp 1 pb 2" (octets 60000 (lambda (i) (logand (* (floor i 4) 13) 255))) :lc 2 :lp 1 :pb 2)
(round-trip "lc 0 lp 2 pb 0" (octets 30000 (lambda (i) (logand (* (floor i 2) 29) 255))) :lc 0 :lp 2 :pb 0)
(round-trip "rep distances" (octets 40000 (lambda (i) (aref #(1 2 3 4 5 6 7 8 9 10 11) (mod (* i (mod i 4)) 11)))))
(round-trip "matches past 273" (octets 3000 (lambda (i) (mod (floor i 600) 3))) :nice-len 273)
(check (< (round-trip "compresses" (octets 100000 (lambda (i) (mod i 97)))) 2000) "a periodic input compresses")

(format t "~D checks, ~D failed~%LZMA-ROUNDTRIP ~A~%" *checks* *fails* (if (zerop *fails*) "PASS" "FAIL"))
