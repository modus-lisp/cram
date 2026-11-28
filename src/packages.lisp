;;;; packages.lisp — cram

(defpackage #:cram
  (:use #:cl)
  (:documentation
   "cram — a from-scratch DEFLATE / zlib compressor in pure Common Lisp, tailored
    to what the modus-lisp stack needs: a persistent zlib stream that can be
    SYNC-FLUSHED per message (Z_SYNC_FLUSH) — the thing RFB's ZRLE/Tight encodings
    require and that salza2 doesn't expose.  Output is standard zlib/DEFLATE (RFC
    1950/1951), decoded by any inflate (we verify against chipz).  No FFI; no
    dependencies.")
  (:export
   ;; compress: one-shot
   #:zlib-compress #:gzip-compress #:deflate-compress #:adler32 #:crc32 #:crc32-update #:crc32c #:crc16 #:crc16-update #:adc-decompress
   ;; compress: persistent stream (the reason this exists) make -> compress* -> sync-flush* [-> finish]
   #:make-zstream #:zstream #:compress #:sync-flush #:sync-flush-stored #:flush-block #:finish #:reset
   ;; zip (src/zip.lisp): a reproducible zip WRITER -- DEFLATE or STORE per file, Unix modes
   #:make-zip-writer #:with-zip-writer #:zip-writer #:zip-add-file #:zip-add-directory #:zip-finish
   ;; decompress (returns (values bytes consumed-input-bytes))
   #:zlib-decompress #:deflate-decompress #:gzip-decompress
   ;; decompress a stream through READ and SINK functions, never holding it whole
   #:zlib-inflate-stream #:zlib-inflate-to
   ;; LZW — the OTHER compression this stack meets (GIF; TIFF and PDF LZWDecode are
   ;; the same algorithm packed differently).  See src/lzw.lisp on why the variant is
   ;; an explicit argument and an unimplemented one signals.
   #:lzw-decode
   ;; LZMA (src/lzma.lisp): raw LZMA1 streams both ways, as xz --format=raw reads them
   #:lzma-compress #:lzma-decompress #:lzma-prepare-dict
   ;; tar (src/tar.lisp): the OTHER half of `.tar.gz`.  Reader only.  Entry names are untrusted
   ;; input -- see the file header -- so the extractors refuse an escaping name by default.
   #:tar-extract #:tar-list #:tar-do-entries #:tar-safe-name-p
   #:tar-error #:tar-error-text #:tar-unsafe-name-error #:tar-unsafe-name
   ;; Entropy-coding primitives (src/prefix.lisp): canonical prefix codes, LZ77
   ;; back-references and a hash-addressed recent-value cache.  Shared by DEFLATE
   ;; and by formats that reuse the same machinery with different framing —
   ;; WebP lossless (VP8L) is the first outside caller.
   #:make-bit-reader #:read-bits #:bit-reader-bytes-consumed
   #:bit-reader-overrun-p #:bit-reader-past-end-p
   #:make-prefix-code #:prefix-code #:prefix-code-p #:read-prefix-symbol
   #:read-prefix-coded-int #:lz77-copy
   #:make-recent-cache #:recent-cache #:recent-cache-p
   #:recent-cache-put #:recent-cache-ref #:recent-cache-index))
