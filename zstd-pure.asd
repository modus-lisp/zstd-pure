;;;; zstd-pure.asd

(defsystem "zstd-pure"
  :description "A from-scratch, pure Common Lisp Zstandard decompressor — no FFI,
                no libzstd.  Reads .zst frames (raw/RLE/compressed blocks, Huffman
                + FSE entropy coding, LZ77 sequences, xxhash64), differential-
                tested byte-for-byte against libzstd."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ()                        ; pure CL, no dependencies
  :serial t
  :components
  ((:module "src"
    :serial t
    :components
    ((:file "packages")
     (:file "util")          ; byte/bit readers, little-endian ints
     (:file "xxhash")        ; xxhash64 (content checksum)
     (:file "frame")         ; frame header + block iteration
     (:file "block")         ; raw / RLE blocks (+ compressed dispatch, filled in later)
     (:file "decode"))))     ; top-level decompress entry
  :in-order-to ((test-op (test-op "zstd-pure/test"))))

(defsystem "zstd-pure/test"
  :depends-on ("zstd-pure")
  :components ((:module "inspect"
               :components ((:file "offline-test"))))
  :perform (test-op (o c) (uiop:symbol-call :zstd-pure.test :run)))
