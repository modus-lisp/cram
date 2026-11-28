;;;; zip.lisp — a zip archive WRITER (PKWARE APPNOTE 6.3), reproducible.
;;;;
;;;;   (with-open-file (s "out.zip" :direction :output :element-type '(unsigned-byte 8))
;;;;     (let ((zw (cram:make-zip-writer s)))
;;;;       (cram:zip-add-directory zw "top/")
;;;;       (cram:zip-add-file zw "top/run.sh" #p"run.sh" :mode #o755)
;;;;       (cram:zip-add-file zw "top/data" octets)
;;;;       (cram:zip-finish zw)))
;;;;
;;;; THE SAME ENTRIES GIVE THE SAME BYTES, on any Lisp, on any day.  Nothing in the archive
;;;; comes from the clock, the host or the file system's metadata: every entry is stamped
;;;; 1980-01-01 00:00 (the DOS epoch), no extra fields are written (no Unix timestamps, no
;;;; uid/gid), entries appear in the order they were added, and the compressor's block
;;;; boundaries are a fixed input size (+ZIP-BLOCK+), not a function of the heap.
;;;;
;;;; Each file is DEFLATEd (method 8) with cram's compressor, a raw stream fed +ZIP-BLOCK+
;;;; bytes at a time, and STORED (method 0) when that does not make it smaller.  The CRC-32
;;;; is cram's.  "Version made by" is 3 (Unix), so the high half of each entry's external
;;;; attributes is its st_mode: unzip and Info-ZIP-style extractors (macOS Archive Utility,
;;;; Python's zipfile with a little help, bsdtar) restore #o755 on an executable.
;;;; Directories get entries of their own (a name ending in /, MS-DOS directory bit set).
;;;;
;;;; MEMORY: a file is read +ZIP-BLOCK+ bytes at a time, so the input is never held whole;
;;;; its compressed bytes are, because the local header in front of them carries their size
;;;; and method, and both are known only at the end (the alternative, a data descriptor,
;;;; would need the method decided first).  So the most held at once is one file's DEFLATE
;;;; output.  Nothing seeks: the output can be any octet stream, a pipe included.
;;;;
;;;; NO ZIP64.  Classic zip holds 65535 entries and 4 GiB of offsets and sizes; past either,
;;;; ZIP-ADD-FILE or ZIP-FINISH signals rather than writing an archive that lies.  Names are
;;;; ASCII (a non-ASCII name signals): the UTF-8 codec this would need lives elsewhere
;;;; (natrium), and cram depends on nothing.

(in-package #:cram)

(defconstant +zip-block+ 65536
  "Input bytes per DEFLATE block (and per read).  Part of the output's definition: change it
   and every compressed entry changes.")

(defconstant +zip-dos-time+ 0 "00:00:00")
(defconstant +zip-dos-date+ (logior (ash 0 9) (ash 1 5) 1) "1980-01-01")

(defstruct (zip-writer (:constructor %make-zip-writer (stream)))
  stream
  (position 0)                 ; bytes written to STREAM so far
  (entries nil)                ; central-directory records, newest first
  (count 0)
  (zstream nil)                ; one raw compressor, RESET per file
  (buffer nil))                ; one +ZIP-BLOCK+ read buffer

(defstruct (zip-entry (:constructor %make-zip-entry))
  name method crc csize usize offset external)

(defun make-zip-writer (stream)
  "A zip writer onto STREAM, an (unsigned-byte 8) output stream.  Add entries with
   ZIP-ADD-FILE and ZIP-ADD-DIRECTORY, then call ZIP-FINISH (which does not close STREAM)."
  (%make-zip-writer stream))

(defmacro with-zip-writer ((var stream) &body body)
  "Bind VAR to a zip writer onto STREAM around BODY, and ZIP-FINISH it on a normal exit."
  `(let ((,var (make-zip-writer ,stream)))
     (multiple-value-prog1 (progn ,@body) (zip-finish ,var))))

;;; ---- bytes out ---------------------------------------------------------------

(defun %zip-out (zw octets &optional (start 0) (end (length octets)))
  (write-sequence octets (zip-writer-stream zw) :start start :end end)
  (incf (zip-writer-position zw) (- end start)))

(defun %le (vec at n bytes)
  (dotimes (i bytes) (setf (aref vec (+ at i)) (logand (ash n (* -8 i)) #xff))))

(defun %zip-name-octets (name)
  (let ((v (make-array (length name) :element-type '(unsigned-byte 8))))
    (dotimes (i (length name) v)
      (let ((c (char-code (char name i))))
        (when (or (> c 127) (< c 32) (= c 92))
          (error "zip: entry name ~s: only printable ASCII without backslashes" name))
        (setf (aref v i) c)))))

(defun %zip-check-name (name)
  (when (or (zerop (length name)) (char= (char name 0) #\/)
            (loop for start = 0 then (1+ slash)
                  for slash = (position #\/ name :start start)
                  thereis (string= ".." name :start2 start :end2 (or slash (length name)))
                  while slash))
    (error "zip: entry name ~s is empty, absolute or climbs out of the archive" name)))

(defun %zip-version-needed (method) (if (= method 8) 20 10))

(defun %zip-local-header (name-octets method crc csize usize)
  (let ((h (make-array (+ 30 (length name-octets)) :element-type '(unsigned-byte 8)
                                                   :initial-element 0)))
    (%le h 0 #x04034b50 4)
    (%le h 4 (%zip-version-needed method) 2)
    (%le h 6 0 2)                                    ; flags: none
    (%le h 8 method 2)
    (%le h 10 +zip-dos-time+ 2) (%le h 12 +zip-dos-date+ 2)
    (%le h 14 crc 4) (%le h 18 csize 4) (%le h 22 usize 4)
    (%le h 26 (length name-octets) 2)
    (%le h 28 0 2)                                   ; no extra field
    (replace h name-octets :start1 30)
    h))

(defun %zip-central-header (e)
  (let* ((no (%zip-name-octets (zip-entry-name e)))
         (h (make-array (+ 46 (length no)) :element-type '(unsigned-byte 8) :initial-element 0))
         (method (zip-entry-method e)))
    (%le h 0 #x02014b50 4)
    (%le h 4 (logior (ash 3 8) 20) 2)                ; made by: Unix, spec 2.0
    (%le h 6 (%zip-version-needed method) 2)
    (%le h 8 0 2)
    (%le h 10 method 2)
    (%le h 12 +zip-dos-time+ 2) (%le h 14 +zip-dos-date+ 2)
    (%le h 16 (zip-entry-crc e) 4) (%le h 20 (zip-entry-csize e) 4) (%le h 24 (zip-entry-usize e) 4)
    (%le h 28 (length no) 2)
    ;; extra 0, comment 0, disk 0, internal attributes 0
    (%le h 38 (zip-entry-external e) 4)
    (%le h 42 (zip-entry-offset e) 4)
    (replace h no :start1 46)
    h))

(defun %zip-check-32 (what n)
  (when (> n #xffffffff)
    (error "zip: ~a is ~:d bytes, past classic zip's 4 GiB (this writer has no Zip64)" what n)))

(defun %zip-record (zw name method crc csize usize external)
  (when (>= (zip-writer-count zw) #xffff)
    (error "zip: more than 65534 entries (this writer has no Zip64)"))
  (%zip-check-32 name usize)
  (%zip-check-32 name csize)
  (let ((offset (zip-writer-position zw)))
    (%zip-check-32 "the archive" offset)
    (%zip-out zw (%zip-local-header (%zip-name-octets name) method crc csize usize))
    (push (%make-zip-entry :name name :method method :crc crc :csize csize :usize usize
                           :offset offset :external external)
          (zip-writer-entries zw))
    (incf (zip-writer-count zw))))

;;; ---- entries ---------------------------------------------------------------------

(defun zip-add-directory (zw name &key (mode #o755))
  "A directory entry NAME (a trailing / is added if missing), Unix mode MODE."
  (let ((name (if (and (plusp (length name)) (char= (char name (1- (length name))) #\/))
                  name
                  (concatenate 'string name "/"))))
    (%zip-check-name name)
    ;; S_IFDIR | MODE in the high half; the MS-DOS directory bit in the low
    (%zip-record zw name 0 0 0 0 (logior (ash (logior #o040000 (logand mode #o7777)) 16) #x10))
    name))

(defun %zip-source-reader (source buffer)
  "A function returning (values VECTOR START END) for SOURCE's next piece, END = START at
   the end, and a function that closes whatever it opened."
  (if (typep source '(or string pathname))
      (let ((s (open source :element-type '(unsigned-byte 8))))
        (values (lambda () (values buffer 0 (read-sequence buffer s)))
                (lambda () (close s))))
      (let ((at 0) (end (length source)))
        (values (lambda ()
                  (let ((s at) (e (min end (+ at +zip-block+))))
                    (setf at e)
                    (values source s e)))
                (lambda () nil)))))

(defun %zip-each-piece (source buffer fn)
  (multiple-value-bind (next done) (%zip-source-reader source buffer)
    (unwind-protect
         (loop (multiple-value-bind (v s e) (funcall next)
                 (when (= s e) (return))
                 (funcall fn v s e)))
      (funcall done))))

(defun zip-add-file (zw name source &key (mode #o644) (method :auto))
  "Add file NAME (a path inside the archive, / separated) with SOURCE's bytes: SOURCE is a
   pathname or namestring to read, or an (unsigned-byte 8) vector.  MODE is the Unix mode
   recorded for it (#o755 for an executable).  METHOD :AUTO deflates and falls back to
   storing when deflating does not shrink it; :STORE and :DEFLATE force one."
  (%zip-check-name name)
  (when (char= (char name (1- (length name))) #\/)
    (error "zip: file name ~s ends in /" name))
  (let* ((buffer (or (zip-writer-buffer zw)
                     (setf (zip-writer-buffer zw)
                           (make-array +zip-block+ :element-type '(unsigned-byte 8)))))
         (zs (let ((z (zip-writer-zstream zw)))
               (if z (reset z) (setf (zip-writer-zstream zw) (make-zstream :raw t)))))
         (crc #xffffffff) (usize 0) (pieces nil) (csize 0)
         (external (ash (logior #o100000 (logand mode #o7777)) 16)))
    ;; pass 1: CRC, size, and (unless storing is forced) the DEFLATE output
    (%zip-each-piece source buffer
                     (lambda (v s e)
                       (setf crc (crc32-update crc v s e))
                       (incf usize (- e s))
                       (unless (eq method :store)
                         (compress zs v :start s :end e)
                         (let ((out (flush-block zs)))
                           (when (plusp (length out))
                             (push out pieces) (incf csize (length out)))))))
    (setf crc (logxor crc #xffffffff))
    (unless (eq method :store)
      (let ((out (finish zs))) (push out pieces) (incf csize (length out))))
    (if (or (eq method :deflate) (and (eq method :auto) (< csize usize)))
        (progn (%zip-record zw name 8 crc csize usize external)
               (dolist (p (nreverse pieces)) (%zip-out zw p)))
        ;; stored: pass 2 copies SOURCE as it is
        (progn (setf pieces nil)
               (%zip-record zw name 0 crc usize usize external)
               (%zip-each-piece source buffer
                                (lambda (v s e) (%zip-out zw v s e)))))
    name))

(defun zip-finish (zw)
  "Write the central directory and its end record.  Returns the archive's size in bytes.
   Does not close the stream."
  (let ((start (zip-writer-position zw)))
    (dolist (e (reverse (zip-writer-entries zw)))
      (%zip-out zw (%zip-central-header e)))
    (let ((size (- (zip-writer-position zw) start))
          (end (make-array 22 :element-type '(unsigned-byte 8) :initial-element 0)))
      (%zip-check-32 "the central directory's offset" start)
      (%le end 0 #x06054b50 4)
      ;; this disk 0, the directory's disk 0
      (%le end 8 (zip-writer-count zw) 2) (%le end 10 (zip-writer-count zw) 2)
      (%le end 12 size 4) (%le end 16 start 4)
      (%le end 20 0 2)                               ; no comment
      (%zip-out zw end)
      (finish-output (zip-writer-stream zw))
      (zip-writer-position zw))))
