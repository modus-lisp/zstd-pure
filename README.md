# zstd-pure

A from-scratch **Zstandard decompressor in pure Common Lisp** — no FFI, no
libzstd. It reads `.zst` frames and the streams every modern system sends:
HTTP `Content-Encoding: zstd`, `.tar.zst` archives, package managers, databases.

The Common Lisp ecosystem has DEFLATE/zlib/gzip (chipz, salza2, 3bz) but the
only zstd option is [`cl-zstd`](https://github.com/glv2/cl-zstd) — **C bindings
to libzstd**. This is the pure-Lisp one: clean-room, dependency-free, and
**differential-tested byte-for-byte against libzstd** (via `python zstandard`).

## Status

- **Frame layer** ✅ — magic, frame header (descriptor / window / content size /
  dictionary id / checksum), skippable frames, multi-frame streams.
- **Blocks** ✅ raw + RLE; ⏳ compressed (Huffman + FSE) next.
- **XXH64** ✅ — content-checksum verification (known-answer tested).
- **Compressed blocks** ⏳ — Huffman literals, FSE/tANS sequences, LZ77 execution.

## Layout

```
src/
  util     byte reader (little-endian)
  xxhash   XXH64 content checksum
  frame    frame header parsing
  block    block iteration + raw/RLE (+ compressed dispatch)
  decode   top-level frame loop + checksum/size verification
inspect/
  vectors/        libzstd-produced .zst + original .raw test vectors
  offline-test.lisp  the gate
  run-all.sh
```

## Use

```lisp
(asdf:load-system "zstd-pure")
(zstd-pure:decompress  <octets of a .zst stream>)   ; => octets
```

## License

MIT.
