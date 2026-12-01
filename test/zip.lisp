;;;; test/zip.lisp -- write a zip with cram's writer; test/zip.sh checks it from outside.
;;;;
;;;;   $LISP --script test/zip.lisp OUTDIR      (LISP=sbcl or modus)
;;;;
;;;; Writes OUTDIR/test.zip and, for every file entry, OUTDIR/expect/NAME (the same bytes,
;;;; written directly) and OUTDIR/expect.txt (NAME MODE per line).  The entries cover what a
;;;; release needs: empty, tiny, text, incompressible (so STORED), multi-block, a file read
;;;; from a path, executables, nested directories.  Deterministic: the same OUTDIR/test.zip on
;;;; every Lisp.  Last line "ZIP WROTE" or an error.

(unless (find-package "CRAM")
  (dolist (f '("packages" "deflate" "inflate" "zip"))
    (load (merge-pathnames (format nil "../src/~a.lisp" f) *load-truename*))))

(defvar *out* (let ((a (second (symbol-value (find-symbol "*POSIX-ARGV*" "SB-EXT")))))
                (unless a (error "usage: test/zip.lisp OUTDIR"))
                (if (char= (char a (1- (length a))) #\/) a (concatenate 'string a "/"))))

(defun octets (n fn)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (funcall fn i)))))

(defvar *seed* 12345)
(defun rnd () (setf *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648)) (ash *seed* -16))

(defun text (n)
  (let ((words (vector "lisp " "cons " "car " "cdr " "lambda " "(defun " ") " "zip " "deflate "
                       "modus " "glass " (string #\Newline)))
        (len 0))
    (let ((s (with-output-to-string (o)
               (loop while (< len n)
                     do (let ((w (aref words (mod (rnd) 12)))) (write-string w o) (incf len (length w)))))))
      (octets (min n (length s)) (lambda (i) (char-code (char s i)))))))

(defun write-octets (path v)
  (ensure-directories-exist path)
  (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence v s)))

;; (NAME MODE BYTES); a NIL BYTES is a directory
(defvar *entries*
  (list (list "t/" #o755 nil)
        (list "t/empty" #o644 (octets 0 #'identity))
        (list "t/one" #o644 (octets 1 (lambda (i) (declare (ignore i)) 65)))
        (list "t/hello.txt" #o644 (text 200))
        (list "t/run.sh" #o755 (map '(vector (unsigned-byte 8)) #'char-code
                                    (format nil "#!/bin/sh~%echo hello~%")))
        (list "t/sub/" #o755 nil)
        (list "t/sub/deep/" #o700 nil)
        (list "t/sub/deep/random.bin" #o644 (octets 100000 (lambda (i) (declare (ignore i)) (logand (rnd) 255))))
        (list "t/sub/text-300k.txt" #o644 (text 300000))
        (list "t/sub/runs.bin" #o644 (octets 200001 (lambda (i) (if (< (mod i 1000) 700) 0 (mod i 7)))))
        (list "t/sub/exactly-64k" #o644 (text 65536))
        (list "t/bin/" #o755 nil)
        (list "t/bin/tool" #o755 (octets 70000 (lambda (i) (if (zerop (mod i 3)) (logand (rnd) 255) (mod i 256)))))))

(let ((from-path (concatenate 'string *out* "src-file.txt")))
  (write-octets from-path (text 150000))
  (ensure-directories-exist (concatenate 'string *out* "expect/"))
  (with-open-file (s (concatenate 'string *out* "test.zip") :direction :output
                     :element-type '(unsigned-byte 8) :if-exists :supersede)
    (with-open-file (m (concatenate 'string *out* "expect.txt") :direction :output :if-exists :supersede)
      (cram:with-zip-writer (zw s)
        (dolist (e *entries*)
          (destructuring-bind (name mode bytes) e
            (format m "~a ~o~%" name mode)
            (if bytes
                (progn (cram:zip-add-file zw name bytes :mode mode)
                       (write-octets (concatenate 'string *out* "expect/" name) bytes))
                (cram:zip-add-directory zw name :mode mode))))
        ;; a file read from a path, a block at a time
        (format m "t/from-path.txt 644~%")
        (cram:zip-add-file zw "t/from-path.txt" from-path)
        (with-open-file (i from-path :element-type '(unsigned-byte 8))
          (let ((v (make-array (file-length i) :element-type '(unsigned-byte 8))))
            (read-sequence v i)
            (write-octets (concatenate 'string *out* "expect/t/from-path.txt") v)))
        ;; forced methods
        (format m "t/stored.txt 644~%")
        (let ((v (text 5000)))
          (cram:zip-add-file zw "t/stored.txt" v :method :store)
          (write-octets (concatenate 'string *out* "expect/t/stored.txt") v)))))
  ;; names the writer must refuse
  (dolist (bad '("/abs" "a/../b" ".." "a\\b" ""))
    (with-open-file (s (concatenate 'string *out* "bad.zip") :direction :output
                       :element-type '(unsigned-byte 8) :if-exists :supersede)
      (let ((zw (cram:make-zip-writer s)))
        (when (ignore-errors (cram:zip-add-file zw bad (octets 1 #'identity)) t)
          (error "zip: accepted the name ~s" bad))))))
(format t "~&ZIP WROTE~%")
