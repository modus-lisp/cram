;;;; test/lzma-roundtrip.lisp -- src/lzma.lisp against itself: every kind of
;;;; input through LZMA-COMPRESS and back.  Portable CL ($LISP --script, or Modus,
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

;; A PRESET DICTIONARY: matches and reps into it, the first literal's previous
;; byte its last, position contexts from the stream's start (an odd-length
;; dictionary checks that); one prepared dictionary for several blocks.
(defun dict-trip (label dict v &rest keys)
  (let* ((c (apply #'cram:lzma-compress v :dict dict keys))
         (raw (if (typep dict 'cram::lzma-dict) (subseq (cram::lzma-dict-data dict) 0 (cram::lzma-dict-length dict)) dict))
         (d (cram:lzma-decompress c :lc (getf keys :lc 3) :lp (getf keys :lp 0) :pb (getf keys :pb 2)
                                    :size (length v) :dict raw)))
    (check (equalp d v) (format nil "~A: with its dictionary" label))
    (length c)))
(let* ((text (octets 20000 (lambda (i) (logand (* (floor i 3) 37) 255))))
       (dict (subseq text 0 15001))
       (block (subseq text 15001)))
  (dict-trip "dict, odd length" dict block :lc 2 :lp 1 :pb 2 :end-marker nil)
  (check (< (dict-trip "dict helps" dict block :end-marker nil)
            (/ (length (cram:lzma-compress block :end-marker nil)) 2))
         "a dictionary holding the input's like shrinks it")
  (dict-trip "dict, first byte a rep into it" (octets 4 (lambda (i) (declare (ignore i)) 9))
             (octets 100 (lambda (i) (declare (ignore i)) 9)) :end-marker nil))
(let* ((dict (octets 40000 (lambda (i) (logand (+ (* i i) (floor i 7)) 255))))
       (prep (cram:lzma-prepare-dict dict)))
  (dotimes (k 4)
    (dict-trip (format nil "prepared dict, block ~D" k) prep
               (octets (+ 3000 (* k 5000)) (lambda (i) (aref dict (mod (+ (* k 977) (* i 3)) 40000))))
               :lc 2 :lp 1 :pb 2 :end-marker nil))
  ;; the prepared dictionary is not changed by a block
  (check (equalp (subseq (cram::lzma-dict-data prep) 0 40000) dict) "a prepared dictionary stays as it was"))

(format t "~D checks, ~D failed~%LZMA-ROUNDTRIP ~A~%" *checks* *fails* (if (zerop *fails*) "PASS" "FAIL"))
