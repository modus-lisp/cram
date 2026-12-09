;;;; deflate.lisp — DEFLATE (RFC 1951) + zlib (RFC 1950), with SYNC-FLUSH.
;;;;
;;;; Fixed-Huffman blocks + greedy LZ77 (hash-chain match finder over a 32 KB
;;;; window).  The reason cram exists is the persistent ZSTREAM: feed data, then
;;;; SYNC-FLUSH per message — the current block is closed and an empty stored
;;;; block is emitted (Z_SYNC_FLUSH) so the decoder can process everything so far,
;;;; while the LZ77 window carries over.  That's what RFB ZRLE/Tight need and what
;;;; salza2 doesn't expose.  Output is standard zlib, decodable by any inflate.

(in-package #:cram)

;;; ---- bit writer (DEFLATE packs bits LSB-first; Huffman codes MSB-first) -----

;;; OUT is a SIMPLE octet vector and its fill index, grown (doubled) when full and never shrunk:
;;; a stream's writer is the same buffer for the stream's whole life, so a flush allocates
;;; nothing for its bytes.  (An adjustable vector's VECTOR-PUSH-EXTEND is a generic call per
;;; byte -- on modus it consed per byte.)
(defstruct (bitw (:constructor %make-bitw))
  (out (make-array 4096 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (*)))
  (fill 0 :type fixnum)
  (acc 0) (n 0))

(defun %bw-room (bw k)
  "BW's buffer, with room for K more bytes."
  (let* ((o (bitw-out bw)) (need (+ (bitw-fill bw) k)))
    (if (<= need (length o))
        o
        (let ((new (make-array (max need (* 2 (length o))) :element-type '(unsigned-byte 8))))
          (replace new o :end2 (bitw-fill bw))
          (setf (bitw-out bw) new)))))

(declaim (inline %bw-byte))
(defun %bw-byte (bw b)
  (let ((o (%bw-room bw 1)) (f (bitw-fill bw)))
    (setf (aref o f) (logand b #xff) (bitw-fill bw) (1+ f))))

(defun bw-put (bw val nbits)
  "Write the low NBITS of VAL, least-significant bit first."
  (setf (bitw-acc bw) (logior (bitw-acc bw) (ash (logand val (1- (ash 1 nbits))) (bitw-n bw))))
  (incf (bitw-n bw) nbits)
  (loop while (>= (bitw-n bw) 8) do
    (%bw-byte bw (bitw-acc bw))
    (setf (bitw-acc bw) (ash (bitw-acc bw) -8))
    (decf (bitw-n bw) 8)))

(defun rev-bits (v n)
  (let ((r 0)) (dotimes (i n r) (setf r (logior (ash r 1) (logand v 1)) v (ash v -1)))))

(defun bw-huff (bw code len) (bw-put bw (rev-bits code len) len))

(defun bw-align (bw)
  "Pad to a byte boundary with zero bits."
  (when (plusp (bitw-n bw))
    (%bw-byte bw (bitw-acc bw))
    (setf (bitw-acc bw) 0 (bitw-n bw) 0)))

(defun bw-take (bw)
  "The bytes emitted so far (must be byte-aligned), as a fresh vector; clears the output."
  (let ((v (make-array (bitw-fill bw) :element-type '(unsigned-byte 8))))
    (replace v (bitw-out bw) :end2 (bitw-fill bw))
    (setf (bitw-fill bw) 0)
    v))

(defun bw-take-shared (bw)
  "(values BUFFER END): the bytes emitted so far in BW's own buffer, which the next write
   overwrites; clears the output."
  (let ((end (bitw-fill bw)))
    (setf (bitw-fill bw) 0)
    (values (bitw-out bw) end)))

;;; ---- fixed Huffman + length/distance tables (RFC 1951 §3.2) -----------------

(defun canonical-codes (lengths)
  "Assign canonical Huffman codes for the given per-symbol bit LENGTHS."
  (let* ((n (length lengths)) (maxlen (reduce #'max lengths))
         (bl (make-array (1+ maxlen) :initial-element 0))
         (next (make-array (1+ maxlen) :initial-element 0))
         (codes (make-array n :initial-element 0)) (code 0))
    (loop for l across lengths do (when (plusp l) (incf (aref bl l))))
    (loop for bits from 1 to maxlen do
      (setf code (ash (+ code (aref bl (1- bits))) 1) (aref next bits) code))
    (dotimes (i n codes)
      (let ((l (aref lengths i)))
        (when (plusp l) (setf (aref codes i) (aref next l)) (incf (aref next l)))))))

(defun %canonical-codes-into (lengths n codes bl next)
  "CANONICAL-CODES for LENGTHS[0,N) into CODES, with BL and NEXT (16 long) as scratch."
  (fill bl 0) (fill next 0)
  (let ((code 0) (maxlen 0))
    (dotimes (i n) (let ((l (aref lengths i))) (when (plusp l) (incf (aref bl l)) (setf maxlen (max maxlen l)))))
    (setf (aref bl 0) 0)
    (loop for bits from 1 to maxlen do
      (setf code (ash (+ code (aref bl (1- bits))) 1) (aref next bits) code))
    (dotimes (i n codes)
      (let ((l (aref lengths i)))
        (setf (aref codes i) 0)
        (when (plusp l) (setf (aref codes i) (aref next l)) (incf (aref next l)))))))

(defparameter *lit-len*
  (let ((a (make-array 288)))
    (loop for i from 0 to 143 do (setf (aref a i) 8))
    (loop for i from 144 to 255 do (setf (aref a i) 9))
    (loop for i from 256 to 279 do (setf (aref a i) 7))
    (loop for i from 280 to 287 do (setf (aref a i) 8))
    a))
(defparameter *lit-code* (canonical-codes *lit-len*))
(defparameter *dist-len* (make-array 30 :initial-element 5))
(defparameter *dist-code* (canonical-codes *dist-len*))

(defparameter *len-base* #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter *len-extra* #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *dist-base* #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577))
(defparameter *dist-extra* #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defparameter *len-sym*                 ; length (3..258) -> index into *len-base*
  (let ((a (make-array 259)))
    (loop for i from 0 to 28 do
      (loop for l from (aref *len-base* i) to (if (= i 28) 258 (1- (aref *len-base* (1+ i)))) do
        (setf (aref a l) i)))
    a))

(defun %dist-index-slow (d)
  (let ((i 0)) (loop while (and (< i 29) (>= d (aref *dist-base* (1+ i)))) do (incf i)) i))

;;; zlib's two-level table: D-1 below 256 directly, else (D-1)/128 -- every code from 16 up
;;; starts at a multiple of 128 (+1).  The linear search ran four times per match per block.
(defvar *dist-index-table*
  (let ((v (make-array 512 :element-type '(unsigned-byte 8))))
    (dotimes (i 256) (setf (aref v i) (%dist-index-slow (1+ i))))
    (loop for j from 2 below 256 do (setf (aref v (+ 256 j)) (%dist-index-slow (1+ (* j 128)))))
    v))

(defun dist-index (d)
  (let ((d1 (1- d)))
    (if (< d1 256)
        (aref *dist-index-table* d1)
        (aref *dist-index-table* (+ 256 (ash d1 -7))))))

(defun emit-literal (bw b) (bw-huff bw (aref *lit-code* b) (aref *lit-len* b)))

(defun emit-match (bw len dist)
  (let ((i (aref *len-sym* len)))
    (bw-huff bw (aref *lit-code* (+ 257 i)) (aref *lit-len* (+ 257 i)))
    (when (plusp (aref *len-extra* i)) (bw-put bw (- len (aref *len-base* i)) (aref *len-extra* i))))
  (let ((i (dist-index dist)))
    (bw-huff bw (aref *dist-code* i) (aref *dist-len* i))
    (when (plusp (aref *dist-extra* i)) (bw-put bw (- dist (aref *dist-base* i)) (aref *dist-extra* i)))))

;;; ---- LZ77 -> tokens ---------------------------------------------------------

(defconstant +window+ 32768)
(defconstant +min-match+ 3)
(defconstant +max-match+ 258)
(declaim (inline hash3))
(defun hash3 (data i)
  (logand (logxor (ash (aref data i) 8) (ash (aref data (+ i 1)) 4) (aref data (+ i 2))) #xffff))

;;; ---- a block's working storage ---------------------------------------------
;;; Everything a block needs besides its output -- LZ77's tokens, the frequencies, the code
;;; lengths and codes, package-merge's levels and trees -- in one record a stream keeps, every
;;; array grown when a block needs more and never shrunk.  A block allocated all of them afresh
;;; (and a cons per package): ~55 KB for a 900-byte RFB update on modus, collected 45 times a
;;; second while a viewer watched a clock.  Package-merge's trees are nodes in LEFT/RIGHT (a
;;; package is -1-NODE, a leaf its symbol), so the lengths are the ones the conses gave.
(defconstant +pm-cap+ (* 2 286))

(defstruct (dscratch (:constructor make-dscratch))
  (tokens (make-array 4096 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (ntokens 0 :type fixnum)
  (lit-freq (make-array 286 :initial-element 0)) (dist-freq (make-array 30 :initial-element 0))
  (lit-lengths (make-array 286 :initial-element 0)) (dist-lengths (make-array 30 :initial-element 0))
  (lit-codes (make-array 286 :initial-element 0)) (dist-codes (make-array 30 :initial-element 0))
  (cl (make-array 316 :initial-element 0))
  (rle-sym (make-array 316 :initial-element 0)) (rle-extra (make-array 316 :initial-element 0))
  (nrle 0 :type fixnum)
  (cl-freq (make-array 19 :initial-element 0)) (cl-lengths (make-array 19 :initial-element 0))
  (cl-codes (make-array 19 :initial-element 0))
  (bl (make-array 16 :initial-element 0)) (next (make-array 16 :initial-element 0))
  (used (make-array 286 :initial-element 0))
  (ow (make-array 286 :initial-element 0)) (ot (make-array 286 :initial-element 0))
  (pw (make-array +pm-cap+ :initial-element 0)) (pt (make-array +pm-cap+ :initial-element 0))
  (qw (make-array +pm-cap+ :initial-element 0)) (qt (make-array +pm-cap+ :initial-element 0))
  (left (make-array (* 15 +pm-cap+) :initial-element 0))
  (right (make-array (* 15 +pm-cap+) :initial-element 0))
  (stack (make-array 64 :initial-element 0))
  (typed-head nil) (typed-prev nil))     ; the HEAD and PREV LZ77 last found of its typed arm's types

(defun %grow-tokens (sc)
  (let* ((old (dscratch-tokens sc))
         (new (make-array (* 2 (length old)) :element-type 'fixnum)))
    (replace new old)
    (setf (dscratch-tokens sc) new)))

;;; A token is a fixnum: a literal byte (0..255), or a match, LEN (3..258) above bit 16 and
;;; DIST (1..32768) below -- never under 256, and no cons per match.
(declaim (inline %match %match-len %match-dist))
(defun %match (len dist) (logior (ash len 16) dist))
(defun %match-len (tok) (ash tok -16))
(defun %match-dist (tok) (logand tok #xffff))

(defmacro %define-lz77 (name &rest declarations)
  "LZ77's loop as function NAME, with DECLARATIONS about DATA, HEAD and PREV: the tokens into
   scratch SC's (grown as needed), their count in its NTOKENS."
  `(defun ,name (data start end head prev max-chain sc)
     (declare ,@declarations (type fixnum start end max-chain))
     (let ((pos start) (wmask (1- +window+))
           (tv (dscratch-tokens sc)) (nt 0))
       (declare (type fixnum pos wmask nt) (type (simple-array fixnum (*)) tv))
       (macrolet ((emit (x)
                    `(progn (when (= nt (length tv)) (setf tv (%grow-tokens sc)))
                            (setf (aref tv nt) ,x nt (1+ nt)))))
       ;; macros, not LABELS: on modus a local function closing over DATA, HEAD and PREV is a
       ;; closure made at every call (256 bytes a block)
       (macrolet ((mlen (a b)
                    `(let* ((ma ,a) (mb ,b) (l 0) (lim (min +max-match+ (- end mb))))
                       (declare (type fixnum ma mb l lim))
                       (loop while (and (< l lim) (= (aref data (+ ma l)) (aref data (+ mb l)))) do (incf l))
                       l))
                  (insert (i)
                    `(let* ((ii ,i) (h (hash3 data ii)))
                       (declare (type fixnum ii))
                       (setf (aref prev (logand ii wmask)) (aref head h) (aref head h) ii))))
         (loop while (< pos end) do
           (if (<= (+ pos +min-match+) end)
               (let ((best 0) (bp -1) (cand (aref head (hash3 data pos))) (chain 0))
                 (declare (type fixnum best bp cand chain))
                 (loop while (and (>= cand 0) (<= (- pos cand) +window+) (< chain max-chain)) do
                   (let ((l (mlen cand pos)))
                     (when (> l best) (setf best l bp cand))
                     (when (>= best +max-match+) (return)))
                   (setf cand (aref prev (logand cand wmask)) chain (1+ chain)))
                 (insert pos)
                 (if (>= best +min-match+)
                     (progn (emit (%match best (- pos bp)))
                            (loop for k fixnum from 1 below best while (<= (+ pos k +min-match+) end)
                                  do (insert (+ pos k)))
                            (incf pos best))
                     (progn (emit (aref data pos)) (incf pos))))
               (progn (emit (aref data pos)) (incf pos))))))
       (setf (dscratch-ntokens sc) nt)
       sc)))

;;; Two arms of one loop: the typed one for what the stream and the one-shot calls pass
;;; (simple octet vectors, and HEAD/PREV as they make them), and a generic one for any other
;;; vector.  TYPEP decides, so a wrong guess is the slow arm, never a misread.
(%define-lz77 %lz77-octets
  (type (simple-array (unsigned-byte 8) (*)) data)
  (type (simple-array fixnum (65536)) head)
  (type (simple-array fixnum (32768)) prev)
  (optimize (speed 3)))
(%define-lz77 %lz77-generic)

(defun lz77 (data start end head prev max-chain sc)
  "Greedy LZ77 of DATA[START:END] -> scratch SC's tokens (its first NTOKENS): a byte (0..255)
   for a literal, or a match (%MATCH).  HEAD/PREV persist across calls, so a streamed block
   can reference data from an earlier flush (within 32 KB)."
  ;; A stream's HEAD and PREV are checked once, and remembered: modus's TYPEP of a fixnum array
  ;; type consed, at every block
  (if (and (typep data '(simple-array (unsigned-byte 8) (*)))
           (or (and (eq head (dscratch-typed-head sc)) (eq prev (dscratch-typed-prev sc)))
               (and (typep head '(simple-array fixnum (65536)))
                    (typep prev '(simple-array fixnum (32768)))
                    (setf (dscratch-typed-head sc) head (dscratch-typed-prev sc) prev))))
      (%lz77-octets data start end head prev max-chain sc)
      (%lz77-generic data start end head prev max-chain sc)))

;;; ---- length-limited Huffman (boundary package-merge) ------------------------

(defun huffman-lengths (freq n maxbits &optional (sc (make-dscratch)) (lengths (make-array n)))
  "Optimal code lengths (each <= MAXBITS) for symbols 0..N-1 with counts FREQ, into LENGTHS
   (returned).  Unused symbols get length 0.  A package is a weight and a TREE: a symbol, or
   -1-K for node K of scratch SC's LEFT/RIGHT, the two trees it pairs.  Ties merge leaf-first,
   so the lengths are the ones a merge of lists gave."
  (fill lengths 0 :end n)
  (let ((used (dscratch-used sc)) (m 0))
    ;; the used symbols, highest first, then a stable sort by count (the list PUSH and SORT
    ;; this replaced gave that order, and the order decides ties)
    (loop for i from (1- n) downto 0 do (when (plusp (aref freq i)) (setf (svref used m) i) (incf m)))
    (loop for k from 1 below m
          do (let* ((x (svref used k)) (fx (aref freq x)) (j (1- k)))
               (loop while (and (>= j 0) (> (aref freq (svref used j)) fx))
                     do (setf (svref used (1+ j)) (svref used j)) (decf j))
               (setf (svref used (1+ j)) x)))
    (cond
      ((zerop m) lengths)
      ((= m 1) (setf (aref lengths (svref used 0)) 1) lengths)   ; a lone symbol: 1 bit
      (t (let ((ow (dscratch-ow sc)) (ot (dscratch-ot sc))     ; the leaves, by weight
               (pw (dscratch-pw sc)) (pt (dscratch-pt sc))     ; this level's packages
               (qw (dscratch-qw sc)) (qt (dscratch-qt sc))     ; the next level's
               (left (dscratch-left sc)) (right (dscratch-right sc)) (nodes 0)
               (len m))
           (dotimes (k m) (let ((i (svref used k))) (setf (svref ow k) (aref freq i) (svref ot k) i)))
           (replace pw ow :end2 m) (replace pt ot :end2 m)
           (dotimes (level (1- maxbits))                       ; build up to MAXBITS levels
             ;; pair this level's packages in place (pairs are in weight order already), then
             ;; merge them with the leaves into Q
             (let ((np (floor len 2)))
               (dotimes (j np)
                 (setf (svref left nodes) (svref pt (* 2 j)) (svref right nodes) (svref pt (1+ (* 2 j))))
                 (setf (svref pw j) (+ (svref pw (* 2 j)) (svref pw (1+ (* 2 j))))
                       (svref pt j) (- -1 nodes))
                 (incf nodes))
               (let ((a 0) (b 0) (o 0))
                 (loop while (and (< a m) (< b np)) do
                   (if (< (svref pw b) (svref ow a))
                       (setf (svref qw o) (svref pw b) (svref qt o) (svref pt b) b (1+ b))
                       (setf (svref qw o) (svref ow a) (svref qt o) (svref ot a) a (1+ a)))
                   (incf o))
                 (loop while (< a m) do
                   (setf (svref qw o) (svref ow a) (svref qt o) (svref ot a) a (1+ a) o (1+ o)))
                 (loop while (< b np) do
                   (setf (svref qw o) (svref pw b) (svref qt o) (svref pt b) b (1+ b) o (1+ o)))
                 (setf len o)))
             (rotatef pw qw) (rotatef pt qt))
           ;; every leaf under the first 2m-2 packages is one bit of its code
           (let ((stack (dscratch-stack sc)))
             (dotimes (i (min len (- (* 2 m) 2)))
               (let ((sp 1))
                 (setf (svref stack 0) (svref pt i))
                 (loop while (plusp sp) do
                   (let ((tr (svref stack (decf sp))))
                     (if (minusp tr)
                         (let ((k (- -1 tr)))
                           (setf (svref stack sp) (svref left k) (svref stack (1+ sp)) (svref right k))
                           (incf sp 2))
                         (incf (aref lengths tr))))))))
           lengths)))))

;;; ---- token frequencies / sizing / emission ----------------------------------

(defun count-freqs (sc)
  "Scratch SC's literal/length and distance counts for its tokens, into its LIT-FREQ and
   DIST-FREQ (returned as two values)."
  (let ((lit (dscratch-lit-freq sc)) (dist (dscratch-dist-freq sc)) (tv (dscratch-tokens sc)))
    (fill lit 0) (fill dist 0)
    (dotimes (k (dscratch-ntokens sc))
      (let ((tok (aref tv k)))
        (if (< tok 256) (incf (aref lit tok))
            (progn (incf (aref lit (+ 257 (aref *len-sym* (%match-len tok)))))
                   (incf (aref dist (dist-index (%match-dist tok))))))))
    (incf (aref lit 256))                                        ; end-of-block
    (values lit dist)))

(defun token-bits (sc lit-len dist-len)
  (let ((bits (aref lit-len 256)) (tv (dscratch-tokens sc)))
    (dotimes (k (dscratch-ntokens sc))
      (let ((tok (aref tv k)))
        (if (< tok 256) (incf bits (aref lit-len tok))
            (let ((li (aref *len-sym* (%match-len tok))) (di (dist-index (%match-dist tok))))
              (incf bits (+ (aref lit-len (+ 257 li)) (aref *len-extra* li)
                            (aref dist-len di) (aref *dist-extra* di)))))))
    bits))

(defun emit-tokens (bw sc lit-code lit-len dist-code dist-len)
  (let ((tv (dscratch-tokens sc)))
    (dotimes (k (dscratch-ntokens sc))
      (let ((tok (aref tv k)))
        (if (< tok 256) (bw-huff bw (aref lit-code tok) (aref lit-len tok))
            (let ((li (aref *len-sym* (%match-len tok))) (di (dist-index (%match-dist tok))))
              (bw-huff bw (aref lit-code (+ 257 li)) (aref lit-len (+ 257 li)))
              (when (plusp (aref *len-extra* li)) (bw-put bw (- (%match-len tok) (aref *len-base* li)) (aref *len-extra* li)))
              (bw-huff bw (aref dist-code di) (aref dist-len di))
              (when (plusp (aref *dist-extra* di)) (bw-put bw (- (%match-dist tok) (aref *dist-base* di)) (aref *dist-extra* di))))))))
  (bw-huff bw (aref lit-code 256) (aref lit-len 256)))          ; end-of-block

(defun rle-code-lengths (cl n sc)
  "Run-length encode the code-length sequence CL[0,N) into scratch SC's RLE-SYM/RLE-EXTRA
   (symbols 0-15 = a length; 16 = repeat prev 3-6; 17 = zero 3-10; 18 = zero 11-138); the
   count in its NRLE."
  (let ((i 0) (o 0) (sym (dscratch-rle-sym sc)) (extra (dscratch-rle-extra sc)))
    ;; a macro, not a FLET: a local function closing over O is a closure and a cell on modus
    (macrolet ((out (a b) `(setf (svref sym o) ,a (svref extra o) ,b o (1+ o))))
      (loop while (< i n) do
        (let ((v (aref cl i)) (run 1))
          (loop while (and (< (+ i run) n) (= (aref cl (+ i run)) v)) do (incf run))
          (cond
            ((zerop v)
             (loop while (>= run 11) do (let ((r (min run 138))) (out 18 (- r 11)) (incf i r) (decf run r)))
             (loop while (>= run 3)  do (let ((r (min run 10)))  (out 17 (- r 3)) (incf i r) (decf run r)))
             (dotimes (k run) (out 0 0) (incf i)))
            (t (out v 0) (incf i) (decf run)          ; the length itself
               (loop while (>= run 3) do (let ((r (min run 6))) (out 16 (- r 3)) (incf i r) (decf run r)))
               (dotimes (k run) (out v 0) (incf i)))))))
    (setf (dscratch-nrle sc) o)))

(defun bw-append (bw data start end)
  "Bulk-append the byte-aligned raw bytes DATA[start:end] to BW's output (one
   REPLACE, not a per-byte push) — so a stored block is a memcpy, not a loop."
  (let* ((o (%bw-room bw (- end start))) (p (bitw-fill bw)))
    (setf (bitw-fill bw) (+ p (- end start)))
    (replace o data :start1 p :start2 start :end2 end)))

(defun emit-stored (bw data start end final)
  "One stored (BTYPE=00) DEFLATE block for DATA[start:end].  END-START must be
   <= 65535 (the stored length is 16-bit); use EMIT-STORED* for larger ranges."
  (bw-put bw (if final 1 0) 1) (bw-put bw 0 2)                  ; BFINAL, BTYPE=00
  (bw-align bw)
  (let ((len (- end start)))
    (%bw-byte bw len)
    (%bw-byte bw (ash len -8))
    (%bw-byte bw (lognot len))
    (%bw-byte bw (ash (lognot len) -8))
    (bw-append bw data start end)))

(defun emit-stored* (bw data start end final)
  "DATA[start:end] as one or more stored blocks, each <= 65535 bytes; only the
   last carries FINAL.  No LZ77 — a big/incompressible range costs a copy."
  (if (= start end)
      (emit-stored bw data start end final)                    ; empty (final) block
      (loop for s from start below end by 65535
            for e = (min end (+ s 65535))
            do (emit-stored bw data s e (and final (= e end))))))

(defun %last-used (lengths default)
  "The last index of LENGTHS with a nonzero length, else DEFAULT (POSITION-IF consed on modus)."
  (loop for i from (1- (length lengths)) downto 0
        when (plusp (aref lengths i)) return i
        finally (return default)))

(defun emit-block (bw data start end sc final)
  "Emit DATA[START:END] as the smallest of a stored / fixed-Huffman /
   dynamic-Huffman block for scratch SC's tokens."
  (multiple-value-bind (lit-freq dist-freq) (count-freqs sc)
    (let ((lit-lengths (huffman-lengths lit-freq 286 15 sc (dscratch-lit-lengths sc)))
          (dist-lengths (huffman-lengths dist-freq 30 15 sc (dscratch-dist-lengths sc))))
      (when (every #'zerop dist-lengths) (setf (aref dist-lengths 0) 1))  ; keep a valid dist tree
      (let* ((hlit (max 257 (1+ (%last-used lit-lengths 256))))
             (hdist (max 1 (1+ (%last-used dist-lengths 0))))
             (cl (dscratch-cl sc))
             (cl-freq (dscratch-cl-freq sc))
             (rsym (dscratch-rle-sym sc)) (rextra (dscratch-rle-extra sc)))
        (replace cl lit-lengths :end2 hlit)
        (replace cl dist-lengths :start1 hlit :end2 hdist)
        (rle-code-lengths cl (+ hlit hdist) sc)
        (fill cl-freq 0)
        (dotimes (k (dscratch-nrle sc)) (incf (aref cl-freq (svref rsym k))))
        (let* ((cl-lengths (huffman-lengths cl-freq 19 7 sc (dscratch-cl-lengths sc)))
               (nrle (dscratch-nrle sc))
               (hclen 4))
          (loop for i from 18 downto 4 do
            (when (plusp (aref cl-lengths (aref *clen-order* i))) (setf hclen (1+ i)) (return)))
          (let* ((dyn-hdr (+ 3 5 5 4 (* 3 hclen)
                             (loop for k below nrle
                                   sum (let ((sy (svref rsym k)))
                                         (+ (aref cl-lengths sy) (case sy (16 2) (17 3) (18 7) (t 0)))))))
                 (dyn-bits   (+ dyn-hdr (token-bits sc lit-lengths dist-lengths)))
                 (fixed-bits (+ 3 (token-bits sc *lit-len* *dist-len*)))
                 (stored-bits (* 8 (+ 5 (- end start)))))
            (cond
              ((and (<= stored-bits dyn-bits) (<= stored-bits fixed-bits))
               ;; EMIT-STORED*, not EMIT-STORED: a whole one-shot block can exceed
               ;; the 16-bit stored length, and incompressible input is exactly
               ;; when this branch wins.  Splitting is the splitter's job.
               (emit-stored* bw data start end final))
              ((<= fixed-bits dyn-bits)
               (bw-put bw (if final 1 0) 1) (bw-put bw 1 2)     ; fixed
               (emit-tokens bw sc *lit-code* *lit-len* *dist-code* *dist-len*))
              (t
               (bw-put bw (if final 1 0) 1) (bw-put bw 2 2)     ; dynamic
               (bw-put bw (- hlit 257) 5) (bw-put bw (- hdist 1) 5) (bw-put bw (- hclen 4) 4)
               (dotimes (i hclen) (bw-put bw (aref cl-lengths (aref *clen-order* i)) 3))
               (let ((cl-code (%canonical-codes-into cl-lengths 19 (dscratch-cl-codes sc)
                                                     (dscratch-bl sc) (dscratch-next sc))))
                 (dotimes (k nrle)
                   (let ((sy (svref rsym k)) (ex (svref rextra k)))
                     (bw-huff bw (aref cl-code sy) (aref cl-lengths sy))
                     (case sy (16 (bw-put bw ex 2)) (17 (bw-put bw ex 3)) (18 (bw-put bw ex 7))))))
               (emit-tokens bw sc
                            (%canonical-codes-into lit-lengths 286 (dscratch-lit-codes sc)
                                                   (dscratch-bl sc) (dscratch-next sc))
                            lit-lengths
                            (%canonical-codes-into dist-lengths 30 (dscratch-dist-codes sc)
                                                   (dscratch-bl sc) (dscratch-next sc))
                            dist-lengths)))))))))

(defun deflate-block (bw data start end final head prev max-chain &optional (sc (make-dscratch)))
  "Emit DATA[START:END] as one DEFLATE block (best of stored/fixed/dynamic).
   HEAD/PREV are the persistent hash tables (matches can reach earlier flushes); SC the block's
   working storage, which a stream keeps."
  (emit-block bw data start end (lz77 data start end head prev max-chain sc) final))

(defun emit-sync-marker (bw)
  "Z_SYNC_FLUSH: an empty stored block (byte-aligns; decoder flushes so far)."
  (bw-put bw 0 1) (bw-put bw 0 2)                        ; BFINAL=0, BTYPE=00 (stored)
  (bw-align bw)
  (dolist (b '(0 0 #xff #xff)) (%bw-byte bw b)))

;;; ---- adler-32 (RFC 1950) ----------------------------------------------------

(defun adler-step (data start end a b)
  "Adler-32 sums A and B advanced over DATA[START,END).  The two MODs are taken once
   per 5552 bytes, not per byte -- zlib's NMAX, the most bytes after which B still
   fits in 32 bits -- and an octet vector takes a declared loop.  Per byte MODs
   were most of a ZRLE desk's compression time on modus."
  ;; modus: the runtime's own loop (one native instruction on x86-64)
  #+modus
  (when (and (typep data '(simple-array (unsigned-byte 8) (*)))
             (fboundp 'modus.runtime::%adler32-update))
    (return-from adler-step (modus.runtime::%adler32-update data start end a b)))
  (let ((i start))
    (if (typep data '(simple-array (unsigned-byte 8) (*)))
        (locally (declare (type (simple-array (unsigned-byte 8) (*)) data)
                          (type (unsigned-byte 32) a b) (fixnum i end)
                          (optimize (speed 3) (safety 0)))
          (loop while (< i end) do
            (let ((lim (min end (+ i 5552))))
              (declare (fixnum lim))
              (loop while (< i lim) do
                (setf a (+ a (aref data i)) b (+ b a) i (1+ i)))
              (setf a (mod a 65521) b (mod b 65521)))))
        (loop while (< i end) do
          (let ((lim (min end (+ i 5552))))
            (loop while (< i lim) do
              (setf a (+ a (aref data i)) b (+ b a) i (1+ i)))
            (setf a (mod a 65521) b (mod b 65521)))))
    (values a b)))

(defun adler32 (data &optional (start 0) (end (length data)))
  (multiple-value-bind (a b) (adler-step data start end 1 0) (logior (ash b 16) a)))

;;; ---- crc-32 (RFC 1952) ------------------------------------------------------
;;; gzip's integrity check, not zlib's.  A simple octet vector goes through
;;; slicing-by-8 (from beacon: eight bytes per step through eight derived tables),
;;; 1311 MB/s on SBCL and 384 on Modus, against 338 / 244 for one table lookup per
;;; byte.  (Beacon's own copy measures 33 on Modus; the shape is not what is slow.)

(declaim (type (simple-array (unsigned-byte 32) (256)) *crc32-table*))
(defvar *crc32-table*
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 tbl)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logtest c 1) (logxor #xedb88320 (ash c -1)) (ash c -1))))
        (setf (aref tbl n) c)))))

;;; table K (at 256*K) advances a byte that sits K bytes further from the end
(declaim (type (simple-array (unsigned-byte 32) (2048)) *crc32-tables*))
(defvar *crc32-tables*
  (let ((tab (make-array 2048 :element-type '(unsigned-byte 32))))
    (replace tab *crc32-table*)
    (loop for k from 1 below 8 do
      (dotimes (n 256)
        (let ((prev (aref tab (+ (* 256 (1- k)) n))))
          (setf (aref tab (+ (* 256 k) n))
                (logxor (ash prev -8) (aref *crc32-table* (logand prev #xff)))))))
    tab))

(defun %crc32-octets (c data start end tab)
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type (simple-array (unsigned-byte 32) (2048)) tab)
           (type fixnum start end) (type (unsigned-byte 32) c)
           (optimize (speed 3) (safety 0)))
  (let ((i start))
    (declare (type fixnum i))
    (loop while (<= (+ i 8) end) do
      (let ((x (logxor c (logior (aref data i) (ash (aref data (+ i 1)) 8)
                                 (ash (aref data (+ i 2)) 16) (ash (aref data (+ i 3)) 24)))))
        (declare (type (unsigned-byte 32) x))
        (setf c (logxor (aref tab (+ 1792 (logand x #xff)))
                        (aref tab (+ 1536 (logand (ash x -8) #xff)))
                        (aref tab (+ 1280 (logand (ash x -16) #xff)))
                        (aref tab (+ 1024 (ash x -24)))
                        (aref tab (+ 768 (aref data (+ i 4))))
                        (aref tab (+ 512 (aref data (+ i 5))))
                        (aref tab (+ 256 (aref data (+ i 6))))
                        (aref tab (aref data (+ i 7)))))
        (incf i 8)))
    (loop while (< i end)
          do (setf c (logxor (aref tab (logand (logxor c (aref data i)) #xff)) (ash c -8)))
             (incf i))
    c))

(defun %crc-update (c data start end tab)
  (if (typep data '(simple-array (unsigned-byte 8) (*)))
      (%crc32-octets c data start end tab)
      (progn
        (loop for i from start below end   ; TAB's first 256 entries are the byte table
              do (setf c (logxor (aref tab (logand (logxor c (aref data i)) #xff)) (ash c -8))))
        c)))

(defun crc32-update (c data &optional (start 0) (end (length data)))
  "Advance the RAW (un-inverted) CRC-32 register C over DATA[START,END).  Start
   from #xFFFFFFFF and LOGXOR the result with #xFFFFFFFF to finish; this is how a
   caller checksums a stream it sees in pieces."
  (%crc-update c data start end *crc32-tables*))

;;; CRC-32C (Castagnoli, reflected polynomial #x82F63B78): SCTP's and iSCSI's checksum,
;;; the same slicing-by-8 shape over its own tables.
(defun %crc-tables (poly)
  (let ((tab (make-array 2048 :element-type '(unsigned-byte 32))))
    (dotimes (n 256)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logtest c 1) (logxor poly (ash c -1)) (ash c -1))))
        (setf (aref tab n) c)))
    (loop for k from 1 below 8 do
      (dotimes (n 256)
        (let ((prev (aref tab (+ (* 256 (1- k)) n))))
          (setf (aref tab (+ (* 256 k) n)) (logxor (ash prev -8) (aref tab (logand prev #xff)))))))
    tab))

(declaim (type (simple-array (unsigned-byte 32) (2048)) *crc32c-tables*))
(defvar *crc32c-tables* (%crc-tables #x82f63b78))

(defun crc32c (data &optional (start 0) (end (length data)))
  "CRC-32C (Castagnoli) of DATA[START, END)."
  (logxor (%crc-update #xffffffff data start end *crc32c-tables*) #xffffffff))

(defun crc32 (data &optional (start 0) (end (length data)))
  (logxor (crc32-update #xffffffff data start end) #xffffffff))

;;; ---- one-shot ---------------------------------------------------------------

(defun deflate-compress (data &key (max-chain 128))
  "Raw DEFLATE (RFC 1951) bytes for DATA."
  (let ((bw (%make-bitw))
        (head (make-array 65536 :element-type 'fixnum :initial-element -1))
        (prev (make-array +window+ :element-type 'fixnum :initial-element -1)))
    (deflate-block bw data 0 (length data) t head prev max-chain)
    (bw-align bw)
    (bw-take bw)))

(defun gzip-compress (data &key (max-chain 128) (mtime 0))
  "A complete gzip member (RFC 1952: header + DEFLATE + CRC-32 + ISIZE) for DATA.

MTIME defaults to ZERO rather than the clock, and that is the useful default rather than a lazy
one: a build that stamps the time produces a different file from identical input, and anything
downstream that hashes the artefact -- a cache, a content-addressed store, a gateway deciding
whether a client needs a fresh copy -- then reports a change that is only a timestamp."
  (let* ((deflated (deflate-compress data :max-chain max-chain))
         (crc (crc32 data))
         (isize (logand (length data) #xffffffff)))
    (flet ((le32 (n) (vector (logand n #xff) (logand (ash n -8) #xff)
                             (logand (ash n -16) #xff) (logand (ash n -24) #xff))))
      (concatenate '(simple-array (unsigned-byte 8) (*))
                   ;; magic, method=deflate, no flags, mtime, no extra flags, OS=unknown
                   #(#x1f #x8b #x08 #x00)
                   (le32 mtime)
                   #(#x00 #xff)
                   deflated
                   (le32 crc)
                   (le32 isize)))))

(defun zlib-compress (data &key (max-chain 128))
  "A complete zlib stream (RFC 1950: header + DEFLATE + adler-32) for DATA."
  (let ((deflated (deflate-compress data :max-chain max-chain))
        (adler (adler32 data)))
    (concatenate '(simple-array (unsigned-byte 8) (*))
                 #(#x78 #x01) deflated
                 (vector (logand (ash adler -24) #xff) (logand (ash adler -16) #xff)
                         (logand (ash adler -8) #xff) (logand adler #xff)))))

;;; ---- persistent stream (make -> compress* -> sync-flush* [-> finish]) -------

(defstruct (zstream (:constructor %make-zstream))
  ;; a SIMPLE octet vector and its fill index, not an adjustable vector: LZ77's typed arm
  ;; reads it directly (an adjustable vector's every AREF is a generic call on SBCL)
  (data (make-array 4096 :element-type '(unsigned-byte 8)))
  (fill 0)
  (head (make-array 65536 :element-type 'fixnum :initial-element -1))
  (prev (make-array +window+ :element-type 'fixnum :initial-element -1))
  (bw (%make-bitw)) (processed 0) (a 1) (b 0) (header nil) (max-chain 128)
  (raw nil)                                                    ; raw DEFLATE: no zlib header or Adler-32
  (scratch (make-dscratch)))                                    ; every block's working storage

(defun make-zstream (&key (max-chain 128) raw)
  "A persistent compressor.  RAW makes it raw DEFLATE (RFC 1951), as zip and gzip carry it:
   no zlib header, and FINISH writes no Adler-32."
  (%make-zstream :max-chain max-chain :raw raw))

(defun compress (zs bytes &key (start 0) (end (length bytes)))
  "Feed BYTES[START,END) into the stream (buffered until the next SYNC-FLUSH /
   FINISH).  Bulk-copied (not pushed byte by byte) so feeding a big buffer is fast."
  (let* ((d (zstream-data zs)) (s (zstream-fill zs)) (n (- end start)) (need (+ s n)))
    (when (> need (length d))
      (let ((new (make-array (max need (* 2 (length d))) :element-type '(unsigned-byte 8))))
        (replace new d :end2 s)
        (setf d new (zstream-data zs) new)))
    (setf (zstream-fill zs) need)
    (replace d bytes :start1 s :start2 start :end2 end)
    ;; the checksum runs over the caller's BYTES: the same bytes in order, and already there.
    (unless (zstream-raw zs)
      (multiple-value-bind (a b) (adler-step bytes start end (zstream-a zs) (zstream-b zs))
        (setf (zstream-a zs) a (zstream-b zs) b))))
  (values))

(defun %maybe-header (zs)
  (unless (or (zstream-header zs) (zstream-raw zs))
    (%bw-byte (zstream-bw zs) #x78)
    (%bw-byte (zstream-bw zs) #x01)
    (setf (zstream-header zs) t)))

;;; THE STREAM KEEPS A WINDOW, NOT A HISTORY.  A match reaches back at most
;;; +WINDOW+ bytes, so once the flushed data runs past a few windows the buffer
;;; slides down by a multiple of +WINDOW+ -- a multiple so that PREV, indexed by
;;; position mod +WINDOW+, keeps its indexing -- and HEAD/PREV's positions move
;;; with it (those that fall off the front become -1, "none").  Without this a
;;; long-lived stream (one RFB client's ZRLE session) kept every byte it was
;;; ever fed: on a Pi Zero's 50 MB semispace a desk session ran out of heap in
;;; about three minutes.
(defconstant +zstream-slide-at+ (* 4 +window+))

(defun %zstream-slide (zs)
  (let ((p (zstream-processed zs)))
    (when (>= p +zstream-slide-at+)
      (let* ((d (zstream-data zs))
             (off (* +window+ (floor (- p +window+) +window+)))
             (head (zstream-head zs)) (prev (zstream-prev zs)))
        (replace d d :start2 off :end2 (zstream-fill zs))
        (setf (zstream-fill zs) (- (zstream-fill zs) off)
              (zstream-processed zs) (- p off))
        ;; modus: the runtime's own loop (one native instruction on x86-64)
        #+modus
        (when (fboundp 'modus.runtime::%fixnum-vector-rebase)
          (modus.runtime::%fixnum-vector-rebase head off)
          (modus.runtime::%fixnum-vector-rebase prev off)
          (return-from %zstream-slide nil))
        (dotimes (i (length head))
          (let ((v (aref head i))) (setf (aref head i) (if (>= v off) (- v off) -1))))
        (dotimes (i (length prev))
          (let ((v (aref prev i))) (setf (aref prev i) (if (>= v off) (- v off) -1))))))))

(defun sync-flush (zs &key shared)
  "Compress everything fed since the last flush as a (non-final) block, then emit
   a Z_SYNC_FLUSH marker.  Returns the bytes produced (prefix them with a length
   for RFB).  The zlib header prefixes the first flush's output.
   SHARED: (values BUFFER END) instead, the bytes in the stream's own buffer -- nothing
   allocated, and good only until the stream's next call."
  (let ((zw (zstream-bw zs)) (d (zstream-data zs)))
    (%maybe-header zs)
    (deflate-block zw d (zstream-processed zs) (zstream-fill zs) nil
                   (zstream-head zs) (zstream-prev zs) (zstream-max-chain zs) (zstream-scratch zs))
    (setf (zstream-processed zs) (zstream-fill zs))
    (emit-sync-marker zw)
    (%zstream-slide zs)
    (if shared (bw-take-shared zw) (bw-take zw))))

(defun flush-block (zs)
  "Compress everything fed since the last flush as one non-final block, with no sync
   marker, and return the whole bytes produced.  The block need not end on a byte: its last
   bits are held for the next flush or FINISH.  For a compressor fed in pieces -- a big file
   read a buffer at a time -- that never holds the whole input: call it after each piece."
  (let ((zw (zstream-bw zs)) (d (zstream-data zs)))
    (%maybe-header zs)
    (deflate-block zw d (zstream-processed zs) (zstream-fill zs) nil
                   (zstream-head zs) (zstream-prev zs) (zstream-max-chain zs) (zstream-scratch zs))
    (setf (zstream-processed zs) (zstream-fill zs))
    (%zstream-slide zs)
    (bw-take zw)))

(defun sync-flush-stored (zs)
  "Like SYNC-FLUSH but emits the pending data as STORED blocks — no LZ77 match
   search, so a big/incompressible flush costs a bulk copy + adler, not a deep
   deflate (~order-of-magnitude less CPU).  Still valid zlib: a client decodes it
   as ordinary ZRLE.  Trades compression ratio for encode speed — use when the
   link has bandwidth to spare (LAN) and the frame is large/incompressible."
  (let ((zw (zstream-bw zs)) (d (zstream-data zs)))
    (%maybe-header zs)
    (emit-stored* zw d (zstream-processed zs) (zstream-fill zs) nil)
    (setf (zstream-processed zs) (zstream-fill zs))
    (emit-sync-marker zw)
    (%zstream-slide zs)
    (bw-take zw)))

(defun finish (zs)
  "Close the stream: a final block over any un-flushed data + the adler-32.
   Returns the remaining bytes."
  (let ((zw (zstream-bw zs)) (d (zstream-data zs)))
    (%maybe-header zs)
    (deflate-block zw d (zstream-processed zs) (zstream-fill zs) t
                   (zstream-head zs) (zstream-prev zs) (zstream-max-chain zs) (zstream-scratch zs))
    (setf (zstream-processed zs) (zstream-fill zs))
    (bw-align zw)
    (unless (zstream-raw zs)
      (let ((adler (logior (ash (zstream-b zs) 16) (zstream-a zs))))
        (dolist (sh '(24 16 8 0)) (%bw-byte zw (ash adler (- sh))))))
    (bw-take zw)))

(defun reset (zs)
  "Reset the stream to a fresh state (new zlib stream)."
  (setf (zstream-fill zs) 0 (zstream-processed zs) 0
        (zstream-a zs) 1 (zstream-b zs) 0 (zstream-header zs) nil)
  (fill (zstream-head zs) -1) (fill (zstream-prev zs) -1)
  (setf (bitw-fill (zstream-bw zs)) 0
        (bitw-acc (zstream-bw zs)) 0 (bitw-n (zstream-bw zs)) 0)
  zs)
