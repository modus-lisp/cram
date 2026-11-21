;;;; crc16.lisp -- CRC-16, MSB first (unreflected), any polynomial.
;;;;
;;;; (crc16 data)                     CRC-16/XMODEM: CCITT's #x1021, from 0 --
;;;;                                  MacBinary II's header check
;;;; (crc16 data :init #xFFFF)        CRC-16/CCITT-FALSE
;;;; (crc16 data :poly #x8005)        CRC-16/UMTS (BUYPASS): FLAC's frame check
;;;;
;;;; No final XOR and no reflection; CRC16-UPDATE advances a register over a
;;;; piece.  One 256-entry table per polynomial, made on first use.

(in-package #:cram)

(defvar *crc16-tables* nil "Alist POLY -> its (unsigned-byte 16) table.")

(defun %crc16-table (poly)
  (or (cdr (assoc poly *crc16-tables*))
      (let ((tab (make-array 256 :element-type '(unsigned-byte 16))))
        (dotimes (n 256)
          (let ((c (ash n 8)))
            (dotimes (k 8)
              (setf c (logand (if (logtest c #x8000) (logxor (ash c 1) poly) (ash c 1)) #xFFFF)))
            (setf (aref tab n) c)))
        (push (cons poly tab) *crc16-tables*)
        tab)))

(defun crc16-update (c data &key (poly #x1021) (start 0) (end (length data)))
  "Advance the CRC-16 register C (MSB first, POLY) over DATA[START,END)."
  (let ((tab (%crc16-table poly)))
    (declare (type (simple-array (unsigned-byte 16) (256)) tab))
    (loop for i from start below end
          do (setf c (logand (logxor (ash c 8) (aref tab (logxor (ash c -8) (aref data i)))) #xFFFF)))
    c))

(defun crc16 (data &key (poly #x1021) (init 0) (start 0) (end (length data)))
  "CRC-16 of DATA[START,END), MSB first: by default CRC-16/XMODEM (CCITT's
   #x1021 from 0, MacBinary II's); :INIT #xFFFF is CCITT-FALSE, :POLY #x8005 FLAC's."
  (crc16-update init data :poly poly :start start :end end))
