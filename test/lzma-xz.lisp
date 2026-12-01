;;;; test/lzma-xz.lisp -- src/lzma.lisp against xz (XZ Utils): xz decodes our
;;;; streams, and we decode xz's, at the LC / LP / PB settings modus's Mac
;;;; floppies use and xz's defaults.  SBCL (sb-ext:run-program; xz on PATH).
;;;;   $LISP --script test/lzma-xz.lisp [FILE ...]
;;;; With no FILE, synthetic inputs.  The last line is "LZMA-XZ PASS" or "... FAIL".

(load (merge-pathnames "../src/packages.lisp" *load-truename*))
(load (compile-file (merge-pathnames "../src/lzma.lisp" *load-truename*)
                    :output-file (format nil "/tmp/cram-lzma-~D.fasl" (random 1000000000 (make-random-state t)))))

(defvar *checks* 0)
(defvar *fails* 0)
(defun check (ok label)
  (setq *checks* (+ *checks* 1))
  (unless ok (setq *fails* (+ *fails* 1)) (format t "FAIL: ~a~%" label)))

(defun xz (args input)
  "xz ARGS over INPUT (octets): its output as octets."
  (let* ((in (format nil "/tmp/cram-xz-in-~D" (random 1000000000 (make-random-state t))))
         (out (concatenate 'string in ".out")))
    (with-open-file (o in :direction :output :element-type '(unsigned-byte 8)) (write-sequence input o))
    (sb-ext:run-program "/bin/sh" (list "-c" (format nil "xz ~{~A ~}-c < ~A > ~A" args in out)))
    (prog1 (with-open-file (i out :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length i) :element-type '(unsigned-byte 8)))) (read-sequence v i) v))
      (delete-file in) (delete-file out))))

(defun both-ways (label v lc lp pb)
  ;; the preset INSIDE --lzma1: a bare -6 would switch xz to its LZMA2 chain
  (let* ((filter (format nil "--format=raw --lzma1=lc=~D,lp=~D,pb=~D,dict=8MiB" lc lp pb))
         (ours (cram:lzma-compress v :lc lc :lp lp :pb pb))
         (theirs (xz (list (format nil "--format=raw --lzma1=preset=6,lc=~D,lp=~D,pb=~D,dict=8MiB" lc lp pb)) v)))
    (check (equalp (xz (list filter "-d") ours) v) (format nil "~A: xz decodes ours" label))
    (check (equalp (cram:lzma-decompress theirs :lc lc :lp lp :pb pb) v) (format nil "~A: we decode xz's" label))
    (format t "~A (~D bytes): ours ~D, xz -6 ~D~%" label (length v) (length ours) (length theirs))))

(defun octets (n fn)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (funcall fn i)))))

(let ((files (rest sb-ext:*posix-argv*)))
  (if files
      (dolist (f files)
        (let ((v (with-open-file (i f :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length i) :element-type '(unsigned-byte 8)))) (read-sequence v i) v))))
          (both-ways f v 2 1 2) (both-ways f v 3 0 2)))
      (let ((x 7))
        (dolist (c (list (list "text" (map '(vector (unsigned-byte 8)) #'char-code
                                           (format nil "~{~A ~}" (loop for i below 3000 collect (* i i)))))
                         (list "noise" (octets 20000 (lambda (i) (declare (ignore i))
                                                       (setq x (mod (+ (* x 1103515245) 12345) 2147483648))
                                                       (ldb (byte 8 16) x))))
                         (list "structured" (octets 200000 (lambda (i) (if (< (mod i 1000) 500) (logand (* i 7) 255)
                                                                           (mod (floor i 3) 7)))))))
          (both-ways (first c) (second c) 2 1 2)
          (both-ways (first c) (second c) 3 0 2)
          (both-ways (first c) (second c) 0 4 0)))))

(format t "~D checks, ~D failed~%LZMA-XZ ~A~%" *checks* *fails* (if (zerop *fails*) "PASS" "FAIL"))
