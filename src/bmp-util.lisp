(in-package #:pea-soup)

(defun write-u16-le (val strm-in)
  (write-byte (ldb (byte 8 0) val) strm-in)
  (write-byte (ldb (byte 8 8) val) strm-in)
)

(defun write-u32-le (val strm-in)
  (write-byte (ldb (byte 8 0) val) strm-in)
  (write-byte (ldb (byte 8 8) val) strm-in)
  (write-byte (ldb (byte 8 16) val) strm-in)
  (write-byte (ldb (byte 8 24) val) strm-in)
)

(defun read-u16-le (strm-out)
  (let ((b0 (read-byte strm-out))
        (b1 (read-byte strm-out)))
    (logior b0 (ash b1 8)))
)

(defun read-u32-le (strm-out)
  (let ((b0 (read-byte strm-out))
        (b1 (read-byte strm-out))
        (b2 (read-byte strm-out))
        (b3 (read-byte strm-out)))
    (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))
)

(defun read-s32-le (strm-out)
  (let ((u (read-u32-le strm-out)))
    (if (logbitp 31 u)
        (- u (ash 1 32))
        u))
)

;; file header (14B) + DIB header (40B) + black/white color table (8B)
(defconstant +BMP_BIT_DATA_BYTE_OFFSET+ 62)

;; `bit-arr-in` must be 2D (rectangular)
;; returns `bmp-path-in` on success
(defun bit-array-to-bmp (bit-arr-in bmp-path-in)
  (declare (type (array bit (* *)) bit-arr-in))
  (destructuring-bind (height-in width-in)
      (array-dimensions bit-arr-in)
    (let* ((row-byte-count (ceiling width-in 8))
           (padded-row-byte-count (* 4 (ceiling row-byte-count 4)))
           (bit-data-byte-count (* padded-row-byte-count height-in))
           (file-byte-count (+ bit-data-byte-count +BMP_BIT_DATA_BYTE_OFFSET+)))
      (with-open-file (strm-out bmp-path-in
                                :direction :output
                                :element-type '(unsigned-byte 8)
                                :if-exists :supersede)
        ;; file header
        ;; `BM`
        (write-byte 66 strm-out)
        (write-byte 77 strm-out)
        (write-u32-le file-byte-count strm-out)
        ;; bfReserved1 + bfReserved2 NULL bytes
        (write-u16-le 0 strm-out)
        (write-u16-le 0 strm-out)
        (write-u32-le +BMP_BIT_DATA_BYTE_OFFSET+ strm-out)

        ;; DIB header
        (write-u32-le 40 strm-out)
        (write-u32-le width-in strm-out)
        (write-u32-le height-in strm-out)
        ;; color planes
        (write-u16-le 1 strm-out)
        ;; bits per pixel
        (write-u16-le 1 strm-out)
        ;; compression
        (write-u32-le 0 strm-out)
        (write-u32-le bit-data-byte-count strm-out)
        ;; horizontal and vertical resolution
        (write-u32-le 2835 strm-out)
        (write-u32-le 2835 strm-out)
        ;; # of colors in palette
        (write-u32-le 2 strm-out)
        ;; # of imporant colors
        (write-u32-le 0 strm-out)

        ;; color table
        ;; black (0, 0, 0, 0)
        (write-u32-le #x00000000 strm-out)
        ;; white (255, 255, 255, 0)
        (write-u32-le #x00ffffff strm-out)

        ;; actual bit data
        (loop for y from (1- height-in) downto 0 do
          (loop with bytes-written = 0
                for x from 0 below width-in by 8
                for byte = 0 do
              (loop for bit-idx from 0 below 8
                    for px = (+ x bit-idx)
                    while (< px width-in)
                    when (= 1 (sbit bit-arr-in y px)) do
                      (setq byte (logior byte (ash 1 (- 7 bit-idx)))))
              (write-byte byte strm-out)
              (incf bytes-written)
            ;; pad each row to 4 byte boundary
            finally
              (loop repeat (- padded-row-byte-count bytes-written) do
                (write-byte 0 strm-out)))))))

  bmp-path-in
)

;; returns the parsed 2D bit array
;;      or an error message string if `bmp-path-in` is missing a file or an invalid BMP file
(defun bmp-to-bit-array (bmp-path-in)
  (handler-case
    (with-open-file (strm-in bmp-path-in
                             :direction :input
                             :element-type '(unsigned-byte 8))
      ;; check for `BM` header
      (unless (and (= 66 (read-byte strm-in))
                   (= 77 (read-byte strm-in)))
        (return-from bmp-to-bit-array "Not a BMP file: missing `BM` header"))
      ;; skip past file size, bfReserved1 + bfReserved2
      (read-u32-le strm-in)
      (read-u16-le strm-in)
      (read-u16-le strm-in)
      (let* ((bit-data-offset-byte-count-in (read-u32-le strm-in))
             (dib-header-byte-count-in (read-u32-le strm-in)))
        (when (/= 40 dib-header-byte-count-in)
          (return-from bmp-to-bit-array "Invalid DIB header size, must be 40 bytes long"))
        (let* ((width-in (read-s32-le strm-in))
               (raw-height-in (read-s32-le strm-in))
               (height-in (abs raw-height-in))
               (top-down-p (minusp raw-height-in))
               (planes-in (read-u16-le strm-in))
               (bits-per-pixel-in (read-u16-le strm-in))
               (compression-in (read-u32-le strm-in)))
          (unless (and (= 1 planes-in)
                       (= 1 bits-per-pixel-in)
                       (zerop compression-in))
            (return-from bmp-to-bit-array "Only uncompressed 1-bit BMP files are supported"))

          (file-position strm-in
                         bit-data-offset-byte-count-in)

          (let* ((ret-bit-arr (make-array (list height-in width-in)
                                          :element-type 'bit))
                 (row-byte-count (ceiling width-in 8))
                 (padded-row-byte-count (* 4 (ceiling row-byte-count 4)))
                 (padding-row-byte-count (- padded-row-byte-count row-byte-count)))
            (loop for row-i from 0 below height-in
                  for y = (if top-down-p
                            row-i
                            (- height-in 1 row-i))
              do
                (loop for x from 0 below width-in by 8
                      for byte = (read-byte strm-in) do
                  (loop for bit-i from 0 below 8
                        for px = (+ x bit-i)
                        while (< px width-in) do
                    (setf (sbit ret-bit-arr y px)
                          (ldb (byte 1 (- 7 bit-i)) byte))))
                ;; skip 4 byte alignment padding
                (loop repeat padding-row-byte-count do
                  (read-byte strm-in)))

            ret-bit-arr))))
    (error (error-in)
      (return-from bmp-to-bit-array (format nil "~A" error-in))))
)
