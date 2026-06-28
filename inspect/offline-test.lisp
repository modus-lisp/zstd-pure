;;;; inspect/offline-test.lisp — offline gate (reads committed vectors).
;;;;
;;;; Vectors under inspect/vectors/ were produced by libzstd (python zstandard);
;;;; <name>.raw is the original, <name>.lN.zst the level-N frame.  Decoding each
;;;; .zst must reproduce its .raw byte-for-byte.  XXH64 is checked against known
;;;; answers.  Run: sbcl --eval '(asdf:test-system "zstd-pure")'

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
  (merge-pathnames "vectors/" (or *load-truename* *compile-file-truename*)))

(defun str-octets (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))

(defun test-xxh64 ()
  (format t "~%XXH64 (known answers):~%")
  (ok "xxh64 \"\""   (= (xxh:xxh64 (str-octets ""))     #xef46db3751d8e999))
  (ok "xxh64 \"a\""  (= (xxh:xxh64 (str-octets "a"))    #xd24ec4f1a98c6e5b))
  (ok "xxh64 test"   (= (xxh:xxh64 (str-octets "test")) #x4fdcca5ddb678139)))

(defun test-vectors ()
  (format t "~%decode vs libzstd vectors:~%")
  (let ((dir (vectors-dir)))
    (dolist (name '("empty" "tiny" "text" "repeat" "random" "lorem"))
      (let ((raw (slurp (merge-pathnames (format nil "~a.raw" name) dir))))
        (when raw
          (dolist (lvl '(1 3 19))
            (let ((zst (slurp (merge-pathnames (format nil "~a.l~d.zst" name lvl) dir))))
              (when zst
                (ok (format nil "~a.l~d (~d B)" name lvl (length raw))
                    (ignore-errors (equalp (z:decompress zst) raw)))))))))))

(defun run ()
  (setf *pass* 0 *fail* 0)
  (format t "~&=== zstd-pure offline gate ===~%")
  (test-xxh64)
  (test-vectors)
  (format t "~%=== ~d passed, ~d failed ===~%" *pass* *fail*)
  (when (plusp *fail*) (error "zstd-pure: ~d failures" *fail*))
  t)
