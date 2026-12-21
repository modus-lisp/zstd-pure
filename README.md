# zstd-pure

A from-scratch **Zstandard codec in pure Common Lisp** — no FFI, no
libzstd. It reads `.zst` frames and the streams every modern system sends:
HTTP `Content-Encoding: zstd`, `.tar.zst` archives, package managers, databases.

The Common Lisp ecosystem has DEFLATE/zlib/gzip (chipz, salza2, 3bz) but the
only zstd option is [`cl-zstd`](https://github.com/glv2/cl-zstd) — **C bindings
to libzstd**. This is the pure-Lisp one: clean-room, dependency-free, and
**differential-tested byte-for-byte against libzstd** (via `python zstandard`).

## Status — complete decompressor ✅

Decodes the full Zstandard format: frame header (window / content size /
dictionary id / checksum), skippable + multi-frame streams; **raw, RLE, and
compressed blocks**; **Huffman** literals (direct & FSE-compressed weights,
1- and 4-stream); **FSE/tANS** sequences (predefined / RLE / FSE / repeat tables);
**LZ77** execution with repeat offsets; and **XXH64** content-checksum verification.

**Differential-tested byte-for-byte against libzstd** (`python zstandard`):
110 cases from empty to ~6 MB, levels 1–22, with/without checksum, exercising
4-stream Huffman, multi-block streams, and RLE/structured/random/text — all decode
identically. The FSE table build also matches the format spec's Appendix A
reference tables exactly.

**Compressor** ✅ — `zstd-pure:compress` produces valid zstd frames: a greedy
LZ77 match finder yields sequences with raw literals, FSE-coded with the
predefined tables (plus an FSE *encoder*, the reverse bit writer, and raw/RLE
fallback for incompressible blocks); optional XXH64 checksum. It's correctness-
and interop-first, not a ratio champion. Verified: **150 fuzz cases** (random
sizes incl. block boundaries, checksums) all round-trip through *both* this
library and libzstd.

**Streaming compressor** ✅ — for a response that is sent in parts, such as
HTTP chunked or server-sent events. `make-stream-encoder` starts one frame;
each `compress-flush` returns blocks that decode at once, so a reader sees
every part as soon as it is sent. Matches reach back into earlier parts, up
to the window you choose (`:window-log`, default 15, a 32 KiB window), so
repeated content across parts costs a few bytes. `compress-finish` ends the
frame. Verified: each prefix of flushes decodes here and under libzstd (the
`zstd` CLI), at windows 2^10 and 2^15.

Not yet: dictionaries, and entropy-coded literals / repeat-offset matching in the
compressor (would improve ratio).

## Layout

```
src/
  util       byte reader (little-endian)
  bitstream  forward (LSB) + reverse (zstd backward) bit readers
  xxhash     XXH64 content checksum
  frame      frame header parsing
  fse        Finite State Entropy (tANS): distribution decode, table build, states
  huffman    Huffman tree description + 1-/4-stream coded decode
  block      raw/RLE + compressed block (literals + sequences + LZ77 execution)
  decode     top-level frame loop + checksum/size verification
  stream     streaming compressor: one frame, flushed on demand
inspect/
  vectors/           libzstd-produced .zst + original .raw test vectors
  offline-test.lisp  the gate (auto-discovers vectors)
  differential.sh    fresh inputs through libzstd, decoded here (needs python3 + zstandard)
bin/
  test               the offline gate
```

## Use

```lisp
(asdf:load-system "zstd-pure")
(zstd-pure:decompress  <octets of a .zst stream>)   ; => octets
(zstd-pure:compress    <octets>)                     ; => octets of a .zst frame

;; streaming: send each part as it is ready
(let ((enc (zstd-pure:make-stream-encoder :window-log 15)))
  (send (zstd-pure:compress-flush enc part-1))       ; frame header + blocks
  (send (zstd-pure:compress-flush enc part-2))       ; blocks
  (send (zstd-pure:compress-finish enc)))            ; the last block
```

zstd-pure is a library; it has no command of its own.

## Tests

```sh
bin/test                   # offline, a second or two
inspect/differential.sh    # by hand: needs python3 + zstandard
```

`bin/test` runs `(asdf:test-system "zstd-pure")`: every committed libzstd vector decoded
byte-for-byte, XXH64 known answers, compress → decompress round trips, and the stream
encoder (each prefix of flushes decodes). It is a Lisp
file that runs on `$LISP` (default `sbcl`): `LISP=modus bin/test`.
`inspect/differential.sh` generates fresh inputs at levels 1–22 with libzstd and checks
each decodes identically here; it stays out of `bin/test` because it needs Python.

## License

MIT; see `LICENSE`.
