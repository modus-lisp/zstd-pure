;;;; src/stream.lisp — a streaming zstd compressor that flushes on demand.
;;;;
;;;; One frame spans the whole stream.  MAKE-STREAM-ENCODER fixes the window;
;;;; each COMPRESS-FLUSH compresses the octets it is given into one or more
;;;; non-last blocks and returns them at once, so that a decoder can produce
;;;; everything flushed so far.  Matches may reach back into earlier flushes,
;;;; up to the window, so repeated content across flushes compresses well.
;;;; COMPRESS-FINISH ends the frame with an empty last block.
;;;;
;;;; Memory per encoder: a buffer of up to twice the window, plus a hash
;;;; table of 2^HASH-LOG fixnums.

(in-package #:zstd-pure)

;; The encoder keeps its history and the bytes being compressed in one
;; buffer, BUF, that grows to at most twice the window.  A flush appends to
;; it in place; when the buffer is full, the last WINDOW-SIZE bytes slide to
;; its start.  A flush larger than the window goes through in window-sized
;; parts, so the buffer never outgrows 2 * window.

(defstruct (stream-encoder (:constructor %make-stream-encoder))
  (window-log 15 :type (integer 10 30))
  (window-size 32768 :type fixnum)
  ;; History, then the bytes being compressed: BUF[0:FILL].
  (buf (u:make-octets 0) :type u:octets)
  (fill 0 :type fixnum)
  ;; Stream positions, absolute, of 4-byte sequences, by hash; -1 for none.
  (hash-log 12 :type (integer 8 20))
  (table nil :type (or null (simple-array fixnum (*))))
  ;; The stream position of BUF[0], and of BUF[FILL].
  (base 0 :type fixnum)
  (position 0 :type fixnum)
  ;; Scratch for one block, reused: its literals and its payload.
  (lits (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (payload (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  (header-sent nil)
  (finished nil))

(defun make-stream-encoder (&key (window-log 15) (hash-log 12))
  "A streaming encoder whose matches reach back at most 2^WINDOW-LOG bytes.
A decoder needs that much memory; 15 is a 32 KiB window."
  (check-type window-log (integer 10 30))
  (check-type hash-log (integer 8 20))
  (%make-stream-encoder :window-log window-log
                        :window-size (ash 1 window-log)
                        :hash-log hash-log
                        :table (make-array (ash 1 hash-log) :element-type 'fixnum
                                                            :initial-element -1)))

(defun %stream-frame-header (out window-log)
  "A frame header for a stream: no content size, no checksum, and a window
descriptor instead of the single-segment flag."
  (%push-uint out +zstd-magic+ 4)
  (vector-push-extend 0 out)                            ; FHD: all flags clear
  (vector-push-extend (ash (- window-log 10) 3) out))   ; Window_Descriptor

(declaim (inline %stream-hash))
(defun %stream-hash (b i shift mask)
  (declare (type u:octets b) (type fixnum i shift mask)
           (optimize speed (safety 0)))
  (logand (ash (logand (* (logior (aref b i) (ash (aref b (+ i 1)) 8)
                                  (ash (aref b (+ i 2)) 16) (ash (aref b (+ i 3)) 24))
                          2654435761)
                       #xFFFFFFFF)
               (- shift))
          mask))

(defun %stream-match (enc buf start end base)
  "Greedy LZ77 over BUF[START:END], where BUF[0:START] is history and BUF[0]
is stream position BASE.  Matches may start anywhere in the window, history
included.  Returns (values literals seqs) as MATCH-BLOCK does; LITERALS is
ENC's scratch vector, valid until the next call."
  (declare (type u:octets buf) (type fixnum start end base)
           (optimize speed))
  (let* ((table (stream-encoder-table enc))
         (hash-log (stream-encoder-hash-log enc))
         (shift (- 32 hash-log))
         (mask (1- (ash 1 hash-log)))
         (window (stream-encoder-window-size enc))
         (lits (stream-encoder-lits enc))
         (seqs '()) (i start) (litstart start))
    (declare (type (simple-array fixnum (*)) table) (type fixnum shift mask window i litstart))
    (setf (fill-pointer lits) 0)
    (flet ((same4 (a b)
             (declare (type fixnum a b))
             (and (= (aref buf a) (aref buf b)) (= (aref buf (+ a 1)) (aref buf (+ b 1)))
                  (= (aref buf (+ a 2)) (aref buf (+ b 2))) (= (aref buf (+ a 3)) (aref buf (+ b 3))))))
      (loop while (<= (+ i +min-match+) end) do
        (let* ((h (%stream-hash buf i shift mask))
               (cand (aref table h))                     ; absolute
               (here (+ base i))
               (c (- cand base)))                        ; in BUF
          (declare (type fixnum h cand here c))
          (setf (aref table h) here)
          (if (and (>= cand base) (< c i) (<= (- here cand) window) (same4 c i))
              (let ((ml +min-match+))
                (declare (type fixnum ml))
                (loop while (and (< (+ i ml) end) (= (aref buf (+ c ml)) (aref buf (+ i ml))))
                      do (incf ml))
                (out-append lits buf litstart i)
                (push (list (- i litstart) (- i c) ml) seqs)
                ;; Index the matched bytes; inside a long match, every 4th
                ;; position and the last few are enough.
                (let ((stop (min (+ i ml) (- end +min-match+ -1))))
                  (declare (type fixnum stop))
                  (if (> ml 32)
                      (progn
                        (loop for k of-type fixnum from (1+ i) below stop by 4
                              do (setf (aref table (%stream-hash buf k shift mask)) (+ base k)))
                        (loop for k of-type fixnum from (max (1+ i) (- stop 3)) below stop
                              do (setf (aref table (%stream-hash buf k shift mask)) (+ base k))))
                      (loop for k of-type fixnum from (1+ i) below stop
                            do (setf (aref table (%stream-hash buf k shift mask)) (+ base k)))))
                (incf i ml)
                (setf litstart i))
              (incf i))))
      (out-append lits buf litstart end))
    (values lits (nreverse seqs))))

(defun %stream-block (enc buf bs be lits seqs out)
  "Append to OUT a non-last block for BUF[BS:BE]: compressed from LITS and
SEQS, or raw when that is no smaller."
  (let ((blen (- be bs))
        (payload (stream-encoder-payload enc)))
    (setf (fill-pointer payload) 0)
    (%write-literals-header payload (length lits))
    (out-append payload lits 0 (length lits))
    (if (null seqs)
        (vector-push-extend 0 payload)
        (let ((bits (%encode-sequences seqs)))
          (%num-seq-bytes payload (length seqs))
          (vector-push-extend 0 payload)                ; all Predefined
          (out-append payload bits 0 (length bits))))
    (if (< (fill-pointer payload) blen)
        (progn (%push-uint out (logior (ash 2 1) (ash (fill-pointer payload) 3)) 3)
               (out-append out payload 0 (fill-pointer payload)))
        (progn (%push-uint out (logior (ash 0 1) (ash blen 3)) 3)
               (out-append out buf bs be)))))

(defun %stream-room (enc n)
  "Make room in ENC's buffer for N more bytes (N <= the window): grow it, up to
twice the window, or slide the last window's bytes to its start."
  (let* ((buf (stream-encoder-buf enc))
         (fill (stream-encoder-fill enc))
         (window (stream-encoder-window-size enc))
         (cap (* 2 window)))
    (when (> (+ fill n) (length buf))
      (when (> (+ fill n) cap)
        ;; Keep the last window's bytes; nothing older can be matched.
        (let ((drop (- fill window)))
          (replace buf buf :start2 drop :end2 fill)
          (incf (stream-encoder-base enc) drop)
          (setf fill window (stream-encoder-fill enc) window)))
      (when (> (+ fill n) (length buf))
        (let ((new (u:make-octets (min cap (max (+ fill n) (* 2 (length buf)) 4096)))))
          (replace new buf :end2 fill)
          (setf (stream-encoder-buf enc) new))))))

(defun compress-flush (enc octets)
  "Compress OCTETS as the next part of ENC's stream, and return the bytes to
send now: on the first call, the frame header too.  Everything returned so
far decodes without waiting for more."
  (when (stream-encoder-finished enc)
    (zerr "compress-flush after compress-finish"))
  (let* ((input (u:to-octets octets))
         (n (length input))
         (window (stream-encoder-window-size enc))
         ;; Block_Maximum_Size is the smaller of the window and 128 KiB.
         (block-max (min window +block-max+))
         (out (make-array (+ 16 n) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unless (stream-encoder-header-sent enc)
      (%stream-frame-header out (stream-encoder-window-log enc))
      (setf (stream-encoder-header-sent enc) t))
    ;; In parts of at most a window, so that the buffer stays within 2 * window.
    (loop for from from 0 below n by window
          for count = (min window (- n from))
          do (%stream-room enc count)
             (let* ((buf (stream-encoder-buf enc))
                    (fill (stream-encoder-fill enc))
                    (base (stream-encoder-base enc)))
               (replace buf input :start1 fill :start2 from :end2 (+ from count))
               (loop for bs from fill below (+ fill count) by block-max
                     for be = (min (+ fill count) (+ bs block-max))
                     do (multiple-value-bind (lits seqs) (%stream-match enc buf bs be base)
                          (%stream-block enc buf bs be lits seqs out)))
               (setf (stream-encoder-fill enc) (+ fill count))
               (incf (stream-encoder-position enc) count)))
    (u:to-octets out)))

(defun compress-finish (enc)
  "End ENC's frame with an empty last block, and return the bytes to send."
  (let ((out (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (unless (stream-encoder-finished enc)
      (unless (stream-encoder-header-sent enc)
        (%stream-frame-header out (stream-encoder-window-log enc))
        (setf (stream-encoder-header-sent enc) t))
      (%push-uint out 1 3)                              ; last, raw, size 0
      (setf (stream-encoder-finished enc) t
            (stream-encoder-buf enc) (u:make-octets 0)
            (stream-encoder-fill enc) 0
            (stream-encoder-table enc) nil))
    (u:to-octets out)))
