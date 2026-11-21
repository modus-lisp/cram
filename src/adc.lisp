;;;; adc.lisp -- ADC, Apple Data Compression (Disk Copy 6's NDIF images, the
;;;; Finder's compressed files): decompression.
;;;;
;;;; A stream of opcodes, each a byte B:
;;;;   B >= #x80         a literal: the next (B & #x7F) + 1 bytes
;;;;   #x40 <= B < #x80  a long match: (B & #x3F) + 4 bytes from OFFSET + 1 back,
;;;;                     OFFSET the next two bytes, big-endian
;;;;   B < #x40          a short match: ((B >> 2) & #xF) + 3 bytes from OFFSET + 1
;;;;                     back, OFFSET = (B & 3) << 8 | the next byte
;;;; A match may overlap what it writes (a run).  No header, no end marker: the
;;;; input's end is the stream's end.

(in-package #:cram)

(defun adc-decompress (data &key (start 0) (end (length data)) size)
  "The bytes ADC-coded in DATA[START,END), an octet vector.  SIZE, when given,
   is the expected length (an error otherwise)."
  (let ((out (make-array (or size (* 4 (- end start))) :element-type '(unsigned-byte 8)
                                                         :adjustable t :fill-pointer 0))
        (i start))
    (flet ((match (n off)
             (when (> (1+ off) (fill-pointer out))
               (error "cram: ADC match ~D bytes back at output ~D" (1+ off) (fill-pointer out)))
             (dotimes (k n) (vector-push-extend (aref out (- (fill-pointer out) off 1)) out))))
      (loop while (< i end)
            do (let ((b (aref data i)))
                 (cond ((>= b #x80)
                        (let ((n (1+ (logand b #x7F))))
                          (when (> (+ i 1 n) end) (error "cram: ADC literal past the input's end"))
                          (loop for k from (1+ i) below (+ i 1 n) do (vector-push-extend (aref data k) out))
                          (incf i (1+ n))))
                       ((>= b #x40)
                        (when (> (+ i 3) end) (error "cram: ADC match past the input's end"))
                        (match (+ (logand b #x3F) 4) (logior (ash (aref data (+ i 1)) 8) (aref data (+ i 2))))
                        (incf i 3))
                       (t
                        (when (> (+ i 2) end) (error "cram: ADC match past the input's end"))
                        (match (+ (logand (ash b -2) #xF) 3) (logior (ash (logand b 3) 8) (aref data (+ i 1))))
                        (incf i 2))))))
    (when (and size (/= size (fill-pointer out)))
      (error "cram: ADC gave ~D bytes, ~D expected" (fill-pointer out) size))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))
