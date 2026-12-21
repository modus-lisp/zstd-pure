;;;; inspect/offline-test.lisp — offline gate (reads committed vectors).
;;;;
;;;; Vectors under inspect/vectors/ were produced by libzstd (python zstandard);
;;;; <name>.raw is the original, <name>.lN.zst the level-N frame.  Decoding each
;;;; .zst must reproduce its .raw byte-for-byte.  XXH64 is checked against known
;;;; answers.  The compressor and the stream encoder round-trip through the
;;;; decoder.  Run: bin/test, or in an image (asdf:test-system "zstd-pure")

(defpackage #:zstd-pure.test
  (:use #:cl)
  (:local-nicknames (#:z #:zstd-pure) (#:u #:zstd-pure.util) (#:xxh #:zstd-pure.xxhash))
  (:export #:run))

(in-package #:zstd-pure.test)

(defvar *pass* 0) (defvar *fail* 0)
(defun ok (name good)
  (if good (progn (incf *pass*) (format t "  ok   ~a~%" name))
      (progn (incf *fail*) (format t "  FAIL ~a~%" name))))

(defun slurp (path)
  (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (when s
      (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
        (read-sequence b s) b))))

(defun vectors-dir ()
  (asdf:system-relative-pathname "zstd-pure" "inspect/vectors/"))

(defun str-octets (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(defun test-xxh64 ()
  (format t "~%XXH64 (known answers):~%")
  (ok "xxh64 \"\""   (= (xxh:xxh64 (str-octets ""))     #xef46db3751d8e999))
  (ok "xxh64 \"a\""  (= (xxh:xxh64 (str-octets "a"))    #xd24ec4f1a98c6e5b))
  (ok "xxh64 test"   (= (xxh:xxh64 (str-octets "test")) #x4fdcca5ddb678139)))

(defun test-vectors ()
  "Decode every committed .zst vector and compare to its .raw original
(byte-for-byte).  The .raw name is the prefix before the first dot."
  (format t "~%decode vs libzstd vectors:~%")
  (dolist (zf (sort (directory (merge-pathnames "*.zst" (vectors-dir)))
                    #'string< :key #'namestring))
    (let* ((nm (pathname-name zf))                       ; e.g. "text.l3"
           (base (subseq nm 0 (position #\. nm)))
           (raw (slurp (merge-pathnames (format nil "~a.raw" base) (vectors-dir)))))
      (when raw
        (ok (format nil "~a (~d B)" nm (length raw))
            (ignore-errors (equalp (z:decompress (slurp zf)) raw)))))))

(defun test-compress ()
  "Round-trip: our compressor's output must decode back to the original."
  (format t "~%compress -> decompress round-trip:~%")
  (flet ((rt (label data)
           (ok (format nil "~a (~d B)" label (length data))
               (ignore-errors (equalp (z:decompress (z:compress data)) data)))))
    (rt "empty" (str-octets ""))
    (rt "tiny" (str-octets "hi"))
    (rt "text" (str-octets (with-output-to-string (s) (dotimes (i 100) (write-string "the quick brown fox. " s)))))
    (rt "repeat" (make-array 5000 :element-type '(unsigned-byte 8) :initial-element 65))
    (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))   ; multi-block, mixed
      (dotimes (i 70000) (setf (aref v i) (if (< (mod i 7) 5) 97 (mod i 256))))
      (rt "mixed-70k" v))
    (rt "checksum" (str-octets "checksummed content here, repeated. "))))

(defun cat-octets (parts)
  (let ((out (make-array (reduce #'+ parts :key #'length) :element-type '(unsigned-byte 8)))
        (i 0))
    (dolist (p parts out) (replace out p :start1 i) (incf i (length p)))))

(defun text-octets (seed n)
  "N bytes of word salad from a small vocabulary: compressible, not periodic."
  (let ((words #("the " "quick " "brown " "fox " "jumps " "over " "lazy " "dog " "<li>" "</li>"))
        (out (make-array n :element-type '(unsigned-byte 8)))
        (x seed) (i 0))
    (loop while (< i n) do
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648))
      (loop for ch across (aref words (mod (ash x -16) (length words)))
            while (< i n) do (setf (aref out i) (char-code ch)) (incf i)))
    out))

(defun random-octets (seed n)
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (x seed))
    (dotimes (i n out)
      (setf x (mod (+ (* x 1103515245) 12345) 2147483648)
            (aref out i) (ldb (byte 8 16) x)))))

(defparameter +empty-last-block+
  (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(1 0 0))
  "A raw block of size 0 with Last_Block set: what COMPRESS-FINISH appends.")

(defun stream-ok-p (inputs &rest keys)
  "Compress INPUTS, one flush each, with a stream encoder made from KEYS.
True when every prefix of flushes, closed with an empty last block, decodes
to the inputs so far, and the finished stream decodes to all of them."
  (let ((enc (apply #'z:make-stream-encoder keys))
        (sent '()) (fed '()))
    (dolist (in inputs)
      (push (z:compress-flush enc in) sent)
      (push in fed)
      (unless (equalp (z:decompress (cat-octets (reverse (cons +empty-last-block+ sent))))
                      (cat-octets (reverse fed)))
        (return-from stream-ok-p nil)))
    (equalp (z:decompress (cat-octets (reverse (cons (z:compress-finish enc) sent))))
            (cat-octets inputs))))

(defun test-stream ()
  "Streaming: every flush decodes on its own, and matches reach earlier flushes."
  (format t "~%stream encoder (compress-flush / compress-finish):~%")
  (flet ((rt (label inputs &rest keys)
           (ok (format nil "~a (~d flushes, ~d B)" label (length inputs) (reduce #'+ inputs :key #'length))
               (ignore-errors (apply #'stream-ok-p inputs keys)))))
    (rt "no flushes" '())
    (rt "one empty flush" (list (str-octets "")))
    (rt "small events" (loop for i below 40 collect (str-octets (format nil "data: {\"n\":~d,\"msg\":\"hello\"}~%~%" i))))
    (rt "empty flushes between" (list (str-octets "abcdabcdabcd") (str-octets "") (str-octets "abcdabcd") (str-octets "")))
    (rt "text" (loop for s from 1 to 8 collect (text-octets s 3000)))
    (rt "150k flush, multi-block" (list (text-octets 9 150000) (text-octets 10 20000)))
    (rt "window-log 10, repeats farther than the window"
        (let ((a (text-octets 11 1500))) (list a (text-octets 12 1500) a a))
        :window-log 10)
    (rt "window-log 10, 4k flushes" (loop for s from 1 to 6 collect (text-octets s 4096)) :window-log 10)
    ;; Our decoder accepts any offset it has history for, so check the
    ;; window directly: a flush that repeats 2000 random bytes may only
    ;; match within 1024 bytes.
    (let* ((r (random-octets 5 2000))
           (buf (cat-octets (list r r))))
      (rt "window-log 10, a repeat 2000 B back in one flush" (list buf) :window-log 10)
      (ok "window-log 10: no offset beyond 1024"
          (ignore-errors
           (multiple-value-bind (lits seqs)
               (z::%stream-match (z:make-stream-encoder :window-log 10) buf 0 (length buf) 0)
             (declare (ignore lits))
             (every (lambda (seq) (<= (second seq) 1024)) seqs)))))
    (rt "hash-log 8" (loop for s from 1 to 4 collect (text-octets s 5000)) :hash-log 8)
    (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))
      (dotimes (i 70000) (setf (aref v i) (if (< (mod i 7) 5) 97 (mod i 256))))
      (rt "mixed-70k, split" (list (subseq v 0 30000) (subseq v 30000))))
    (let ((r (random-octets 1 5000)))
      (rt "random, then repeated" (list r r)))
    ;; Random bytes match nothing but the earlier flush, so the repeat is a
    ;; single sequence reaching back into it.
    (let* ((enc (z:make-stream-encoder))
           (event (random-octets 3 2000))
           (first (length (z:compress-flush enc event)))
           (second (length (z:compress-flush enc event))))
      (ok (format nil "repeat of a 2000 B flush costs ~d B (first ~d B)" second first)
          (< second 40)))
    (ok "flush after finish signals zstd-error"
        (let ((enc (z:make-stream-encoder)))
          (z:compress-finish enc)
          (handler-case (progn (z:compress-flush enc (str-octets "x")) nil)
            (z:zstd-error () t))))
    (ok "finish twice returns no more bytes"
        (let ((enc (z:make-stream-encoder)))
          (z:compress-finish enc)
          (zerop (length (z:compress-finish enc)))))
    ;; One history buffer of at most twice the window: a larger flush goes
    ;; through in window-sized parts.
    (dolist (wlog '(10 15))
      (let* ((window (ash 1 wlog)) (n (floor (* 5 window) 2)))
        (rt (format nil "window-log ~d, flushes of 2.5 windows" wlog)
            (list (text-octets 3 n) (random-octets 4 n) (text-octets 3 n) (text-octets 5 100))
            :window-log wlog)
        (ok (format nil "window-log ~d, the buffer stays within 2 windows" wlog)
            (let ((enc (z:make-stream-encoder :window-log wlog)))
              (dotimes (i 3) (z:compress-flush enc (text-octets i n)))
              (<= (length (z::stream-encoder-buf enc)) (* 2 window))))))))

(defun run ()
  (setf *pass* 0 *fail* 0)
  (format t "~&=== zstd-pure offline gate ===~%")
  (test-xxh64)
  (test-vectors)
  (test-compress)
  (test-stream)
  (format t "~%=== ~d passed, ~d failed ===~%" *pass* *fail*)
  (when (plusp *fail*) (error "zstd-pure: ~d failures" *fail*))
  t)
