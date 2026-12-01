;;;; cram.asd — the stack's compression library: DEFLATE/zlib (with sync-flush) and LZW.

(asdf:defsystem :cram
  :description "The stack's compression library, pure Common Lisp, no FFI and no
dependencies.  DEFLATE/zlib (RFC 1950/1951) both ways, including a persistent,
SYNC-FLUSHable stream — the Z_SYNC_FLUSH that RFB's ZRLE/Tight need and salza2
doesn't expose; output is standard zlib, decodable by any inflate.  Plus LZMA (raw LZMA1)
both ways, and LZW decoding for the formats that use it (GIF today; TIFF and PDF's LZWDecode are the
same algorithm with different packing).  Codecs live HERE and not inside whichever
image format first needed one."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ()
  :serial t
  :components ((:module "src" :serial t
                :components ((:file "packages") (:file "deflate") (:file "inflate") (:file "inflate-stream")
                             (:file "prefix") (:file "lzw") (:file "tar") (:file "lzma") (:file "crc16") (:file "adc") (:file "zip"))))
  :in-order-to ((asdf:test-op (asdf:test-op "cram/test"))))

(asdf:defsystem :cram/test
  :description "Round-trip cram both ways, cross-checked against chipz + salza2."
  :depends-on ("cram" "chipz" "salza2" "uiop")
  :serial t
  :components ((:module "test" :serial t
                :components ((:file "oracle") (:file "tar-oracle") (:file "inflate-stream")
                             (:file "standalone"))))   ; adc, crc16, lzma-roundtrip, in the image
  ;; A failure signals an error: test-op ignores what PERFORM returns.
  :perform (asdf:test-op (o c)
             (unless (and (uiop:symbol-call :cram/test :run-tests)
                          (uiop:symbol-call :cram/test :run-standalone))
               (error "cram: tests failed"))))
