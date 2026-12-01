;;;; test/crc16.lisp -- CRC16 against the published check values (the CRC
;;;; catalogue's "123456789" for each variant).  $LISP --script; the last line is
;;;; "CRC16 PASS" or "CRC16 FAIL".

(unless (find-package "CRAM")
  (load (merge-pathnames "../src/packages.lisp" *load-truename*))
  (load (merge-pathnames "../src/crc16.lisp" *load-truename*)))

(defvar *fails* 0)
(defun check (got want label)
  (unless (eql got want)
    (incf *fails*) (format t "FAIL: ~A: #x~4,'0X, want #x~4,'0X~%" label got want)))
(defun octets (s) (map '(vector (unsigned-byte 8)) #'char-code s))

(let ((v (octets "123456789")))
  (check (cram:crc16 v) #x31C3 "CRC-16/XMODEM")
  (check (cram:crc16 v :init #xFFFF) #x29B1 "CRC-16/CCITT-FALSE")
  (check (cram:crc16 v :poly #x8005) #xFEE8 "CRC-16/UMTS")
  (check (cram:crc16 (octets "")) 0 "empty")
  (check (cram:crc16 (octets "") :init #xFFFF) #xFFFF "empty, from #xFFFF")
  ;; in pieces, through the register
  (check (cram:crc16-update (cram:crc16 v :end 4) v :start 4) #x31C3 "in two pieces")
  ;; a general vector as well as an octet vector
  (check (cram:crc16 (coerce v 'simple-vector)) #x31C3 "a simple-vector"))
(format t "~&CRC16 ~A~%" (if (zerop *fails*) "PASS" "FAIL"))
