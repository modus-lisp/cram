;;;; lzma.lisp — LZMA (LZMA1, raw streams), both ways.
;;;;
;;;; The format is Igor Pavlov's (the LZMA SDK, LzmaEnc.c / LzmaDec.c; also the
;;;; ".lzma" and xz formats' payload): a range coder over adaptive 11-bit binary
;;;; probabilities, coding a stream of LITERALS (plain, or "matched" against the
;;;; byte at the last distance), MATCHES (a length 2..273 and a distance), and
;;;; REP matches (one of the last four distances again; a SHORTREP is the last one
;;;; at length 1), steered by a 12-state machine.  LC / LP / PB pick how much of
;;;; the previous byte and of the position select the literal and match contexts.
;;;;
;;;; A RAW stream here is what liblzma's FORMAT_RAW with FILTER_LZMA1 writes and
;;;; reads (`xz --format=raw --lzma1=lc=..,lp=..,pb=..,dict=..`): no header.  The
;;;; decoder needs the parameters and either the output size or an END MARKER (a
;;;; match at distance 2^32 - 1), which the encoder writes unless told not to.
;;;;
;;;; The encoder's parse is the LZMA SDK's FAST one (GetOptimumFast, rule for
;;;; rule) over hash chains (three-byte hashes, a bounded search depth): simpler
;;;; than xz's optimal parse, so its output is larger than `xz -9e` and never
;;;; byte-identical to it -- any LZMA decoder reads it (test/lzma-xz.lisp: xz's
;;;; own decoder, both directions).
;;;;
;;;; Public API:
;;;;   (lzma-compress bytes &key (lc 3) (lp 0) (pb 2) (dict-size 2^23)
;;;;                             (nice-len 273) (depth 256) (end-marker t) dict)
;;;;       -> a fresh (unsigned-byte 8) vector: the raw stream
;;;;   (lzma-decompress stream &key (lc 3) (lp 0) (pb 2) size (start 0) dict)
;;;;       -> (values the output, the index in STREAM after what was used)
;;;;       SIZE: stop after that many bytes; NIL: stop at the end marker
;;;;   (lzma-prepare-dict octets) -> a DICT for many LZMA-COMPRESS calls
;;;;
;;;; A PRESET DICTIONARY (DICT): bytes both sides already hold, as if they had
;;;; just been output -- matches and rep distances may reach back into them, and
;;;; the first literal's previous byte is the dictionary's last.  Position
;;;; contexts (PB, LP) count from the stream's first byte, not the dictionary's.
;;;; Many small streams against one dictionary -- independently decodable blocks
;;;; of code, each primed with code the decoder has in memory anyway -- pack far
;;;; closer to one stream than blocks alone do.  For many calls with one
;;;; dictionary, LZMA-PREPARE-DICT hashes it once.  (liblzma's preset_dict is the
;;;; same idea; its position contexts count from the dictionary's start, so the
;;;; two agree only when the dictionary's length is a multiple of 2^max(PB, LP).)

(in-package #:cram)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defconstant +lzma-match-min+ 2)
(defconstant +lzma-match-max+ 273)
(defconstant +lzma-states+ 12)
(defconstant +lzma-prob-init+ 1024)

(defun lzma-probs (n) (make-array n :element-type '(unsigned-byte 16) :initial-element +lzma-prob-init+))

;;; The model both directions keep: every probability array.
(defstruct (lzma-model (:constructor %make-lzma-model))
  lc lp pb
  (is-match (lzma-probs (* 12 16)))
  (is-rep (lzma-probs 12)) (is-rep-g0 (lzma-probs 12)) (is-rep-g1 (lzma-probs 12))
  (is-rep-g2 (lzma-probs 12)) (is-rep0-long (lzma-probs (* 12 16)))
  literal
  (pos-slot (lzma-probs (* 4 64))) (pos-special (lzma-probs 114)) (pos-align (lzma-probs 16))
  (len (lzma-probs 514)) (rep-len (lzma-probs 514)))

(defun make-lzma-model (lc lp pb)
  (%make-lzma-model :lc lc :lp lp :pb pb :literal (lzma-probs (* #x300 (ash 1 (+ lc lp))))))

;;; length coder layout in a 514-entry array: 0 choice, 1 choice2,
;;; 2 + 8*ps low (3 bits), 130 + 8*ps mid (3 bits), 258 high (8 bits)

(defun lzma-next-state-literal (s) (cond ((< s 4) 0) ((< s 10) (- s 3)) (t (- s 6))))
(defun lzma-next-state-match (s) (if (< s 7) 7 10))
(defun lzma-next-state-rep (s) (if (< s 7) 8 11))
(defun lzma-next-state-shortrep (s) (if (< s 7) 9 11))

(defun lzma-pos-slot (d)
  "The position slot of D (a distance minus one)."
  (if (< d 4) d (let ((n (- (integer-length d) 1))) (+ (* 2 n) (logand (ash d (- 1 n)) 1)))))

;;; ---- the range encoder ------------------------------------------------------

(defstruct (rc-enc (:constructor make-rc-enc ()))
  (low 0) (range #xFFFFFFFF) (cache 0) (cache-size 1)
  (out (make-array 65536 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))

(defun rc-shift-low (rc)
  (let ((low (rc-enc-low rc)))
    (when (or (< low #xFF000000) (>= low #x100000000))
      (let ((carry (ash low -32)) (temp (rc-enc-cache rc)) (out (rc-enc-out rc)))
        (loop do (vector-push-extend (logand (+ temp carry) 255) out)
                 (setq temp #xFF)
              until (zerop (decf (rc-enc-cache-size rc))))
        (setf (rc-enc-cache rc) (logand (ash low -24) 255))))
    (incf (rc-enc-cache-size rc))
    (setf (rc-enc-low rc) (ash (logand low #x00FFFFFF) 8))))

(defun rc-bit (rc probs i bit)
  (let* ((p (aref probs i)) (bound (* (ash (rc-enc-range rc) -11) p)))
    (if (zerop bit)
        (setf (rc-enc-range rc) bound
              (aref probs i) (+ p (ash (- 2048 p) -5)))
        (setf (rc-enc-low rc) (+ (rc-enc-low rc) bound)
              (rc-enc-range rc) (- (rc-enc-range rc) bound)
              (aref probs i) (- p (ash p -5))))
    (loop while (< (rc-enc-range rc) #x1000000)
          do (setf (rc-enc-range rc) (logand (ash (rc-enc-range rc) 8) #xFFFFFFFF))
             (rc-shift-low rc))))

(defun rc-direct (rc value nbits)
  (loop for k from (- nbits 1) downto 0
        do (setf (rc-enc-range rc) (ash (rc-enc-range rc) -1))
           (when (logbitp k value)
             (setf (rc-enc-low rc) (+ (rc-enc-low rc) (rc-enc-range rc))))
           (loop while (< (rc-enc-range rc) #x1000000)
                 do (setf (rc-enc-range rc) (logand (ash (rc-enc-range rc) 8) #xFFFFFFFF))
                    (rc-shift-low rc))))

(defun rc-tree (rc probs base nbits value)
  (let ((m 1))
    (loop for k from (- nbits 1) downto 0
          do (let ((bit (ldb (byte 1 k) value)))
               (rc-bit rc probs (+ base m) bit)
               (setq m (+ (* 2 m) bit))))))

(defun rc-tree-reverse (rc probs base nbits value)
  (let ((m 1))
    (dotimes (k nbits)
      (let ((bit (ldb (byte 1 k) value)))
        (rc-bit rc probs (+ base m) bit)
        (setq m (+ (* 2 m) bit))))))

(defun rc-len (rc probs len pos-state)
  (let ((l (- len +lzma-match-min+)))
    (cond ((< l 8) (rc-bit rc probs 0 0) (rc-tree rc probs (+ 2 (* 8 pos-state) -1) 3 l))
          ((< l 16) (rc-bit rc probs 0 1) (rc-bit rc probs 1 0)
           (rc-tree rc probs (+ 130 (* 8 pos-state) -1) 3 (- l 8)))
          (t (rc-bit rc probs 0 1) (rc-bit rc probs 1 1) (rc-tree rc probs (- 258 1) 8 (- l 16))))))

;;; ---- the encoder ------------------------------------------------------------

(defstruct (lzma-enc (:constructor %make-lzma-enc))
  rc model (state 0) (reps (list 1 1 1 1)) (data nil :type octets)
  (origin 0 :type fixnum))              ; where the input starts in DATA (after a dict)

(defun lzma-enc-literal (e pos)
  (let* ((m (lzma-enc-model e)) (rc (lzma-enc-rc e)) (data (lzma-enc-data e))
         (lc (lzma-model-lc m)) (lp (lzma-model-lp m))
         (rel (- pos (lzma-enc-origin e)))
         (pos-state (logand rel (- (ash 1 (lzma-model-pb m)) 1)))
         (state (lzma-enc-state e))
         (prev (if (> pos 0) (aref data (- pos 1)) 0))
         (base (* #x300 (+ (ash (logand rel (- (ash 1 lp) 1)) lc) (ash prev (- lc 8)))))
         (probs (lzma-model-literal m))
         (byte (aref data pos)))
    (rc-bit rc (lzma-model-is-match m) (+ (* state 16) pos-state) 0)
    (if (< state 7)
        (rc-tree rc probs base 8 byte)            ; probs[1..255]: shared with matched
                                                   ; literals past their first mismatch
        (let ((match-byte (aref data (- pos (first (lzma-enc-reps e)))))
              (offs #x100) (symbol (logior byte #x100)))
          (loop do (setq match-byte (ash match-byte 1))
                   (rc-bit rc probs (+ base offs (logand match-byte offs) (ash symbol -8))
                           (logand (ash symbol -7) 1))
                   (setq symbol (ash symbol 1)
                         offs (logand offs (lognot (logxor match-byte symbol))))
                while (< symbol #x10000))))
    (setf (lzma-enc-state e) (lzma-next-state-literal state))))

(defun lzma-enc-distance (e dist len)
  "A new match: LEN at DIST (a real distance, at least 1)."
  (let* ((m (lzma-enc-model e)) (rc (lzma-enc-rc e)) (d (- dist 1))
         (slot (lzma-pos-slot d)))
    (rc-tree rc (lzma-model-pos-slot m) (- (* 64 (min (- len 2) 3)) 1) 6 slot)
    (when (>= slot 4)
      (let* ((footer (- (ash slot -1) 1))
             (base (ash (logior 2 (logand slot 1)) footer))
             (reduced (- d base)))
        (if (< slot 14)
            (rc-tree-reverse rc (lzma-model-pos-special m) (- base slot 1) footer reduced)
            (progn (rc-direct rc (ash reduced -4) (- footer 4))
                   (rc-tree-reverse rc (lzma-model-pos-align m) 0 4 (logand reduced 15))))))))

(defun lzma-enc-match (e pos dist len)
  (let* ((m (lzma-enc-model e)) (rc (lzma-enc-rc e))
         (pos-state (logand (- pos (lzma-enc-origin e)) (- (ash 1 (lzma-model-pb m)) 1)))
         (state (lzma-enc-state e)))
    (rc-bit rc (lzma-model-is-match m) (+ (* state 16) pos-state) 1)
    (rc-bit rc (lzma-model-is-rep m) state 0)
    (rc-len rc (lzma-model-len m) len pos-state)
    (lzma-enc-distance e dist len)
    (setf (lzma-enc-reps e) (list dist (first (lzma-enc-reps e)) (second (lzma-enc-reps e))
                                  (third (lzma-enc-reps e)))
          (lzma-enc-state e) (lzma-next-state-match state))))

(defun lzma-enc-rep (e pos idx len)
  "Rep distance IDX (0-3) at LEN; LEN 1 with IDX 0 is a SHORTREP."
  (let* ((m (lzma-enc-model e)) (rc (lzma-enc-rc e))
         (pos-state (logand (- pos (lzma-enc-origin e)) (- (ash 1 (lzma-model-pb m)) 1)))
         (state (lzma-enc-state e))
         (reps (lzma-enc-reps e)))
    (rc-bit rc (lzma-model-is-match m) (+ (* state 16) pos-state) 1)
    (rc-bit rc (lzma-model-is-rep m) state 1)
    (if (zerop idx)
        (progn (rc-bit rc (lzma-model-is-rep-g0 m) state 0)
               (rc-bit rc (lzma-model-is-rep0-long m) (+ (* state 16) pos-state) (if (= len 1) 0 1)))
        (progn (rc-bit rc (lzma-model-is-rep-g0 m) state 1)
               (if (= idx 1)
                   (rc-bit rc (lzma-model-is-rep-g1 m) state 0)
                   (progn (rc-bit rc (lzma-model-is-rep-g1 m) state 1)
                          (rc-bit rc (lzma-model-is-rep-g2 m) state (- idx 2))))))
    (if (= len 1)
        (setf (lzma-enc-state e) (lzma-next-state-shortrep state))
        (progn (rc-len rc (lzma-model-rep-len m) len pos-state)
               (setf (lzma-enc-state e) (lzma-next-state-rep state))))
    (destructuring-bind (r0 r1 r2 r3) reps
      (setf (lzma-enc-reps e)
            (case idx (0 reps) (1 (list r1 r0 r2 r3)) (2 (list r2 r0 r1 r3)) (t (list r3 r0 r1 r2)))))))

(defun lzma-enc-end-marker (e pos)
  (let* ((m (lzma-enc-model e)) (rc (lzma-enc-rc e))
         (pos-state (logand (- pos (lzma-enc-origin e)) (- (ash 1 (lzma-model-pb m)) 1)))
         (state (lzma-enc-state e)))
    (rc-bit rc (lzma-model-is-match m) (+ (* state 16) pos-state) 1)
    (rc-bit rc (lzma-model-is-rep m) state 0)
    (rc-len rc (lzma-model-len m) 2 pos-state)
    (lzma-enc-distance e #x100000000 2)))

(defun lzma-match-len (data a b limit)
  "How many bytes at A equal those at B, up to LIMIT."
  (declare (type octets data) (type fixnum a b limit))
  (let ((n 0))
    (declare (type fixnum n))
    (loop while (and (< n limit) (= (aref data (+ a n)) (aref data (+ b n)))) do (incf n))
    n))

(defconstant +lzma-hash-bits+ 16)

(defstruct (lzma-dict (:constructor %make-lzma-dict))
  "A preset dictionary hashed once (LZMA-PREPARE-DICT): its bytes at the start
   of DATA, its positions in HEAD / CHAIN as LZMA-COMPRESS's match finder keeps
   them, INSERTED of them."
  (data nil :type octets) (length 0 :type fixnum) head chain (inserted 0 :type fixnum))

(defun lzma-dict-room (d n)
  "D's DATA and CHAIN, grown to hold the dictionary and N more bytes."
  (let ((need (+ (lzma-dict-length d) n)))
    (when (< (length (lzma-dict-data d)) need)
      (let ((v (make-array need :element-type '(unsigned-byte 8)))
            (c (make-array need :element-type 'fixnum :initial-element -1)))
        (replace v (lzma-dict-data d) :end2 (lzma-dict-length d))
        (replace c (lzma-dict-chain d) :end2 (lzma-dict-length d))
        (setf (lzma-dict-data d) v (lzma-dict-chain d) c)))
    d))

(defun lzma-prepare-dict (bytes)
  "BYTES as a preset dictionary for LZMA-COMPRESS's DICT, hashed once."
  (let* ((n (length bytes))
         (data (make-array n :element-type '(unsigned-byte 8)))
         (head (make-array (ash 1 +lzma-hash-bits+) :element-type 'fixnum :initial-element -1))
         (chain (make-array (max n 1) :element-type 'fixnum :initial-element -1))
         (p 0))
    (replace data bytes)
    (loop while (< (+ p 2) n)
          do (let ((h (logand (logxor (aref data p) (ash (aref data (+ p 1)) 5)
                                      (ash (aref data (+ p 2)) 10))
                              (- (ash 1 +lzma-hash-bits+) 1))))
               (setf (aref chain p) (aref head h) (aref head h) p)
               (incf p)))
    (%make-lzma-dict :data data :length n :head head :chain chain :inserted p)))

(defun lzma-compress (bytes &key (lc 3) (lp 0) (pb 2) (dict-size (ash 1 23))
                                 (nice-len 273) (depth 256) (end-marker t) dict)
  (let* ((d (cond ((null dict) nil)
                  ((lzma-dict-p dict) dict)
                  (t (lzma-prepare-dict dict))))
         (origin (if d (lzma-dict-length d) 0))
         (n (+ origin (length bytes)))
         (hash-bits +lzma-hash-bits+)
         (data (if d
                   (let ((v (lzma-dict-data (lzma-dict-room d (length bytes)))))
                     (replace v bytes :start1 origin) v)
                   (let ((v (make-array n :element-type '(unsigned-byte 8))))
                     (replace v bytes) v)))
         (head (if d
                   (copy-seq (lzma-dict-head d))
                   (make-array (ash 1 hash-bits) :element-type 'fixnum :initial-element -1)))
         (chain (if d (lzma-dict-chain d) (make-array (max n 1) :element-type 'fixnum :initial-element -1)))
         (e (%make-lzma-enc :rc (make-rc-enc) :model (make-lzma-model lc lp pb) :data data
                            :origin origin))
         (inserted (if d (lzma-dict-inserted d) 0)))
    (declare (type octets data) (type fixnum inserted))
    (labels ((hash (p) (logand (logxor (aref data p) (ash (aref data (+ p 1)) 5)
                                       (ash (aref data (+ p 2)) 10))
                               (- (ash 1 hash-bits) 1)))
             (insert-to (p)
               ;; every position below P into the chains
               (loop while (and (< inserted p) (< (+ inserted 2) n))
                     do (let ((h (hash inserted)))
                          (setf (aref chain inserted) (aref head h)
                                (aref head h) inserted)
                          (incf inserted))))
             (matches (p)
               ;; the match finder: (len . dist) pairs at P, each longer than
               ;; the last (so its distance is the nearest for that length),
               ;; shortest first -- as the LZMA SDK's finders report them
               (insert-to p)
               (if (> (+ p 2) (- n 1))
                   nil
                   (let ((limit (min +lzma-match-max+ (- n p))) (best 1) (pairs nil)
                         (c (aref head (hash p))) (k depth))
                     (declare (type fixnum limit best c k))
                     (loop while (and (>= c 0) (> k 0) (<= (- p c) dict-size) (< best limit))
                           do (when (= (aref data (+ c best)) (aref data (+ p best)))
                                (let ((l (lzma-match-len data c p limit)))
                                  (when (> l best)
                                    (setq best l)
                                    (push (cons l (- p c)) pairs)
                                    (when (>= l nice-len) (return)))))
                              (setq c (aref chain c))
                              (decf k))
                     (nreverse pairs))))
             (rep-len (p d limit)
               (if (and (<= d p) (< (+ p 1) n)
                        (= (aref data p) (aref data (- p d)))
                        (= (aref data (+ p 1)) (aref data (+ p 1 (- d)))))
                   (lzma-match-len data (- p d) p limit)
                   0))
             (change-pair (small big) (> (ash big -7) small)))
      ;; THE PARSE: the LZMA SDK's fast one (LzmaEnc.c GetOptimumFast), rule
      ;; for rule: the longest rep, the longest match -- traded for a shorter
      ;; one when its distance is far smaller --, a rep when it is nearly as
      ;; long, a far length-2 match dropped, then a look one byte ahead that
      ;; may make this a literal.
      (let ((pos origin))
        (declare (type fixnum pos))
        (loop while (< pos n)
              do (let* ((avail (min +lzma-match-max+ (- n pos)))
                        (pairs (matches pos))
                        (main-len 0) (main-dist 0) (rep-best 0) (rep-idx 0) (choice nil))
                   (if (< avail 2)
                       (setq choice :literal)
                       (progn
                         (loop for d in (lzma-enc-reps e) for i from 0
                               do (let ((l (rep-len pos d avail)))
                                    (when (> l rep-best) (setq rep-best l rep-idx i))))
                         (when pairs
                           (let ((last (car (last pairs))))
                             (setq main-len (car last) main-dist (cdr last))))
                         (cond
                           ((>= rep-best nice-len) (setq choice :rep main-len rep-best))
                           ((>= main-len nice-len) (setq choice :match))
                           (t
                            (when (>= main-len 2)
                              ;; a match one shorter at a much smaller distance
                              (let ((v (coerce pairs 'vector)))
                                (loop while (and (> (length v) 1)
                                                 (= main-len (+ 1 (car (aref v (- (length v) 2)))))
                                                 (change-pair (cdr (aref v (- (length v) 2))) main-dist))
                                      do (setq v (subseq v 0 (- (length v) 1))
                                               main-len (car (aref v (- (length v) 1)))
                                               main-dist (cdr (aref v (- (length v) 1))))))
                              (when (and (= main-len 2) (>= main-dist #x80)) (setq main-len 1)))
                            (cond
                              ((and (>= rep-best 2)
                                    (or (>= (+ rep-best 1) main-len)
                                        (and (>= (+ rep-best 2) main-len) (>= main-dist (ash 1 9)))
                                        (and (>= (+ rep-best 3) main-len) (>= main-dist (ash 1 15)))))
                               (setq choice :rep main-len rep-best))
                              ((or (< main-len 2) (<= avail 2)) (setq choice :literal))
                              (t
                               ;; one byte ahead
                               (let* ((np (matches (+ pos 1)))
                                      (nl (if np (car (car (last np))) 0))
                                      (nd (if np (cdr (car (last np))) 0)))
                                 (if (and (>= nl 2)
                                          (or (and (>= nl main-len) (< nd main-dist))
                                              (and (= nl (+ main-len 1)) (not (change-pair main-dist nd)))
                                              (> nl (+ main-len 1))
                                              (and (>= (+ nl 1) main-len) (>= main-len 3)
                                                   (change-pair nd main-dist))))
                                     (setq choice :literal)
                                     (if (loop for d in (lzma-enc-reps e)
                                               thereis (>= (rep-len (+ pos 1) d (min (- main-len 1)
                                                                                     (- n pos 1)))
                                                           (- main-len 1)))
                                         (setq choice :literal)
                                         (setq choice :match))))))))))
                   (ecase choice
                     (:literal
                      ;; the byte at the last distance after a match: a SHORTREP
                      (if (and (>= (lzma-enc-state e) 7)
                               (>= pos (first (lzma-enc-reps e)))
                               (= (aref data pos) (aref data (- pos (first (lzma-enc-reps e))))))
                          (lzma-enc-rep e pos 0 1)
                          (lzma-enc-literal e pos))
                      (incf pos))
                     (:rep (lzma-enc-rep e pos rep-idx main-len) (incf pos main-len))
                     (:match (lzma-enc-match e pos main-dist main-len) (incf pos main-len)))))
        (when end-marker (lzma-enc-end-marker e pos))))
    (let ((rc (lzma-enc-rc e)))
      (dotimes (i 5) (rc-shift-low rc))
      (let ((out (make-array (length (rc-enc-out rc)) :element-type '(unsigned-byte 8))))
        (replace out (rc-enc-out rc))
        out))))

;;; ---- the decoder ------------------------------------------------------------

(defun lzma-decompress (stream &key (lc 3) (lp 0) (pb 2) size (start 0) dict)
  (let* ((m (make-lzma-model lc lp pb))
         (in start) (range #xFFFFFFFF) (code 0)
         (origin (length dict))
         (out (let ((o (make-array (+ origin (or size 65536)) :element-type '(unsigned-byte 8)
                                                              :adjustable t :fill-pointer origin)))
                (when dict (replace o dict))
                o))
         (state 0) (rep0 1) (rep1 1) (rep2 1) (rep3 1)
         (pb-mask (- (ash 1 pb) 1)) (lp-mask (- (ash 1 lp) 1)))
    (labels ((next-byte ()
               (if (< in (length stream)) (prog1 (aref stream in) (incf in)) 0))
             (normalize ()
               (when (< range #x1000000)
                 (setq range (logand (ash range 8) #xFFFFFFFF)
                       code (logand (logior (ash code 8) (next-byte)) #xFFFFFFFF))))
             (dbit (probs i)
               (let* ((p (aref probs i)) (bound (* (ash range -11) p)))
                 (prog1 (if (< code bound)
                            (progn (setq range bound) (setf (aref probs i) (+ p (ash (- 2048 p) -5))) 0)
                            (progn (setq range (- range bound) code (- code bound))
                                   (setf (aref probs i) (- p (ash p -5))) 1))
                   (normalize))))
             (direct (nbits)
               (let ((v 0))
                 (dotimes (k nbits v)
                   (setq range (ash range -1))
                   (let ((b (if (>= code range) 1 0)))
                     (when (= b 1) (setq code (- code range)))
                     (setq v (+ (* 2 v) b)))
                   (normalize))))
             (tree (probs base nbits)
               (let ((m 1))
                 (dotimes (k nbits (- m (ash 1 nbits)))
                   (setq m (+ (* 2 m) (dbit probs (+ base m)))))))
             (tree-reverse (probs base nbits)
               (let ((m 1) (v 0))
                 (dotimes (k nbits v)
                   (let ((b (dbit probs (+ base m))))
                     (setq m (+ (* 2 m) b) v (logior v (ash b k)))))))
             (len (probs pos-state)
               (+ +lzma-match-min+
                  (cond ((zerop (dbit probs 0)) (tree probs (+ 2 (* 8 pos-state) -1) 3))
                        ((zerop (dbit probs 1)) (+ 8 (tree probs (+ 130 (* 8 pos-state) -1) 3)))
                        (t (+ 16 (tree probs (- 258 1) 8))))))
             (out-byte (b) (vector-push-extend b out))
             (back (d) (aref out (- (fill-pointer out) d)))
             (done () (and size (>= (fill-pointer out) (+ origin size)))))
      (dotimes (i 5) (setq code (logand (logior (ash code 8) (next-byte)) #xFFFFFFFF)))
      (loop until (done)
            do (let* ((pos (- (fill-pointer out) origin)) (pos-state (logand pos pb-mask)))
                 (if (zerop (dbit (lzma-model-is-match m) (+ (* state 16) pos-state)))
                     ;; a literal
                     (let* ((prev (if (> (fill-pointer out) 0) (back 1) 0))
                            (probs (lzma-model-literal m))
                            (base (* #x300 (+ (ash (logand pos lp-mask) lc) (ash prev (- lc 8)))))
                            (symbol 1))
                       (if (< state 7)
                           (loop while (< symbol #x100)
                                 do (setq symbol (+ (* 2 symbol) (dbit probs (+ base symbol)))))
                           (let ((match-byte (back rep0)) (offs #x100))
                             (loop while (< symbol #x100)
                                   do (setq match-byte (ash match-byte 1))
                                      (let* ((mb (logand match-byte offs))
                                             (b (dbit probs (+ base offs mb symbol))))
                                        (setq symbol (+ (* 2 symbol) b)
                                              offs (if (zerop b) (logand offs (lognot mb)) (logand offs mb)))))))
                       (out-byte (logand symbol 255))
                       (setq state (lzma-next-state-literal state)))
                     (let ((l 0))
                       (if (zerop (dbit (lzma-model-is-rep m) state))
                           ;; a match
                           (progn
                             (setq l (len (lzma-model-len m) pos-state))
                             (let* ((slot (tree (lzma-model-pos-slot m) (- (* 64 (min (- l 2) 3)) 1) 6))
                                    (d (if (< slot 4)
                                           slot
                                           (let* ((footer (- (ash slot -1) 1))
                                                  (base (ash (logior 2 (logand slot 1)) footer)))
                                             (if (< slot 14)
                                                 (+ base (tree-reverse (lzma-model-pos-special m)
                                                                       (- base slot 1) footer))
                                                 (+ base (* 16 (direct (- footer 4)))
                                                    (tree-reverse (lzma-model-pos-align m) 0 4)))))))
                               (when (= d #xFFFFFFFF) (return))         ; the end marker
                               (setq rep3 rep2 rep2 rep1 rep1 rep0 rep0 (+ d 1)
                                     state (lzma-next-state-match state))))
                           ;; a rep match
                           (if (zerop (dbit (lzma-model-is-rep-g0 m) state))
                               (if (zerop (dbit (lzma-model-is-rep0-long m) (+ (* state 16) pos-state)))
                                   (progn (setq state (lzma-next-state-shortrep state) l 1))
                                   (setq l -1))
                               (let ((d 0))
                                 (if (zerop (dbit (lzma-model-is-rep-g1 m) state))
                                     (setq d rep1)
                                     (if (zerop (dbit (lzma-model-is-rep-g2 m) state))
                                         (setq d rep2 rep2 rep1)
                                         (setq d rep3 rep3 rep2 rep2 rep1)))
                                 (setq rep1 rep0 rep0 d l -1))))
                       (when (= l -1)
                         (setq l (len (lzma-model-rep-len m) pos-state)
                               state (lzma-next-state-rep state)))
                       (when (> rep0 (fill-pointer out))
                         (error "lzma: a distance of ~D at ~D" rep0 (fill-pointer out)))
                       (dotimes (k l)
                         (unless (done) (out-byte (back rep0)))))))))
    (let ((v (make-array (- (fill-pointer out) origin) :element-type '(unsigned-byte 8))))
      (replace v out :start2 origin)
      (values v in))))
