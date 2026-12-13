(in-package #:pea-soup)

;; EXAMPLE DATA FILE SYNTAX

;; (:setting-one "string value !"
;;  :setting-two 67
;;  :setting-list ("hi" 420 "world")
;;  :setting-sub-obj (:sub-setting-one "hello"
;;                    :sub-setting-two "worlds ?"
;;                    :sub-setting-three -29.67))

(defparameter +MAX_KEY_LENGTH+ 256)
(defparameter +MAX_LAYERS+ 128)
(defparameter +MAX_BYTES+ #x100000)
(defparameter +CHUNK_READER_BUF_SIZE+ 4096)

(defstruct stream-chunk-reader
  (stream nil :type (or null stream))
  (buffer (make-string +CHUNK_READER_BUF_SIZE+ :element-type 'character)
              :type simple-string)
  ;; the below 2 *-poses are indicies within `buffer`, not positions in `stream`
  (cur-pos 0 :type fixnum)
  (end-pos 0 :type fixnum)
)

(declaim (inline --fill-next-chunk
                 --chunked-peek-char
                 --chunked-read-char
                 ;; --chunked-goto-end
                 ;; --fill-prev-chunk
                 ;; --fill-chunk-at-file-pos
                 ;; --chunked-peek-prev-char
                 ;; --chunked-read-prev-char
           ))

;; returns if any characters were read from `chunk-reader-in`'s stream
(declaim (ftype (function (stream-chunk-reader)
                  boolean)
                --fill-next-chunk))
(defun --fill-next-chunk (chunk-reader-in)
  (declare (type stream-chunk-reader chunk-reader-in)
           (optimize (speed 3) (safety 1) (debug 0)))
  (let ((end-pos (read-sequence (stream-chunk-reader-buffer chunk-reader-in)
                                (stream-chunk-reader-stream chunk-reader-in))))
    (setf (stream-chunk-reader-cur-pos chunk-reader-in) 0
          (stream-chunk-reader-end-pos chunk-reader-in) end-pos)
    (> end-pos 0))
)

;; returns the next character in `chunk-reader-in`
;;      or `nil` if there is none next
;; can fill in the next chunk as a side effect in `chunk-reader-in` if the current chunk is exhausted (resets cur-pos and end-pos)
(declaim (ftype (function (stream-chunk-reader)
                  (or null character))
                --chunked-peek-char))
(defun --chunked-peek-char (chunk-reader-in)
  (declare (type stream-chunk-reader chunk-reader-in)
           (optimize (speed 3) (safety 1) (debug 0)))
  ;; run `--fill-next-chunk` if cur-pos >= end-pos
  ;;   get current character from `chunk-reader-in`'s buffer if the current buffer is valid (cur-pos < end-pos OR `--fill-next-chunk` was able to read any characters)
  (when (or (< (stream-chunk-reader-cur-pos chunk-reader-in)
               (stream-chunk-reader-end-pos chunk-reader-in))
            (--fill-next-chunk chunk-reader-in))
    (schar (stream-chunk-reader-buffer chunk-reader-in)
           (stream-chunk-reader-cur-pos chunk-reader-in)))
)

;; returns the next character in `chunk-reader-in`
;;      or `nil` if there is none next
;; increments the cur-pos of `chunk-reader-in` as a side effect
;; can fill in the next chunk as a side effect in `chunk-reader-in` if the current chunk is exhausted (resets cur-pos and end-pos)
(declaim (ftype (function (stream-chunk-reader)
                  (or null character))
                --chunked-read-char))
(defun --chunked-read-char (chunk-reader-in)
  (declare (type stream-chunk-reader chunk-reader-in)
           (optimize (speed 3) (safety 1) (debug 0)))
  ;; run `--fill-next-chunk` if cur-pos >= end-pos
  ;;   get current character from `chunk-reader-in`'s buffer if the current buffer is valid (cur-pos < end-pos OR `--fill-next-chunk` was able to read any characters)
  (when (or (< (stream-chunk-reader-cur-pos chunk-reader-in)
               (stream-chunk-reader-end-pos chunk-reader-in))
            (--fill-next-chunk chunk-reader-in))
    (prog1 (schar (stream-chunk-reader-buffer chunk-reader-in)
                  (stream-chunk-reader-cur-pos chunk-reader-in))
      (incf (stream-chunk-reader-cur-pos chunk-reader-in))))
)

;; ;; moves `chunk-reader-in`'s stream to its end
;; ;;   `--fill-prev-chunk` can be safely called subsequently
;; ;; returns if going to the end succeeded or not
;; (declaim (ftype (function (stream-chunk-reader)
;;                   boolean)
;;                 --chunked-goto-end))
;; (defun --chunked-goto-end (chunk-reader-in)
;;   (declare (type stream-chunk-reader chunk-reader-in)
;;            (optimize (speed 3) (safety 1) (debug 0)))
;;   (let ((strm-in (stream-chunk-reader-stream chunk-reader-in)))
;;     (file-position strm-in (file-length strm-in)))
;; )

;; ;; returns if any characters were read from `chunk-reader-in`'s stream
;; (declaim (ftype (function (stream-chunk-reader)
;;                   boolean)
;;                 --fill-prev-chunk))
;; (defun --fill-prev-chunk (chunk-reader-in)
;;   (declare (type stream-chunk-reader chunk-reader-in)
;;            (optimize (speed 3) (safety 1) (debug 0)))
;;   (let* ((strm-in (stream-chunk-reader-stream chunk-reader-in))
;;          (buffer-in (stream-chunk-reader-buffer chunk-reader-in))
;;          (prev-strm-pos (file-position strm-in))
;;          (decremented-strm-pos (max 0
;;                                     (- prev-strm-pos
;;                                        (length buffer-in))))
;;          (read-count (- prev-strm-pos decremented-strm-pos)))
;;     (file-position strm-in decremented-strm-pos)
;;     (let* ((end-pos (read-sequence buffer-in strm-in :end read-count))
;;            (end-pos-plusp (plusp end-pos)))
;;       ;; put the r/w pointer back where it was before `read-sequence`
;;       (file-position strm-in decremented-strm-pos)
;;       (if end-pos-plusp
;;         (setf (stream-chunk-reader-cur-pos chunk-reader-in) (1- end-pos)
;;               (stream-chunk-reader-end-pos chunk-reader-in) end-pos)
;;         (setf (stream-chunk-reader-cur-pos chunk-reader-in) 0
;;               (stream-chunk-reader-end-pos chunk-reader-in) 0))
;;       end-pos-plusp))
;; )

;; (deftype chunk-reader-side ()
;;   `(member :next :prev))

;; ;; returns if any characters were read from `chunk-reader-in`'s stream
;; ;; `side-in` can be `:next` to get the chunk starting at `file-pos-in`
;; ;;        or can be `:prev` to get the chunk before `file-pos-in`
;; (declaim (ftype (function (stream-chunk-reader (integer 0 *) chunk-reader-side)
;;                   boolean)
;;                 --fill-chunk-at-file-pos))
;; (defun --fill-chunk-at-file-pos (chunk-reader-in file-pos-in side-in)
;;   (declare (type stream-chunk-reader chunk-reader-in)
;;            (type (integer 0 *) file-pos-in)
;;            (type chunk-reader-side side-in)
;;            (optimize (speed 3) (safety 1) (debug 0)))
;;   (file-position (stream-chunk-reader-stream chunk-reader-in)
;;                  file-pos-in)
;;   (if (eq :next side-in)
;;     (--fill-next-chunk chunk-reader-in)
;;     (--fill-prev-chunk chunk-reader-in))
;; )

;; ;; returns the prev character in `chunk-reader-in`
;; ;;      or `nil` if there is none previously
;; ;; can fill in the prev chunk as a side effect in `chunk-reader-in` if the current chunk is exhausted (resets cur-pos and end-pos)
;; (declaim (ftype (function (stream-chunk-reader)
;;                   (or null character))
;;                 --chunked-peek-prev-char))
;; (defun --chunked-peek-prev-char (chunk-reader-in)
;;   (declare (type stream-chunk-reader chunk-reader-in)
;;            (optimize (speed 3) (safety 1) (debug 0)))
;;   (when (or (>= (stream-chunk-reader-cur-pos chunk-reader-in)
;;                 0)
;;             (--fill-prev-chunk chunk-reader-in))
;;     (schar (stream-chunk-reader-buffer chunk-reader-in)
;;            (stream-chunk-reader-cur-pos chunk-reader-in)))
;; )

;; ;; returns the prev character in `chunk-reader-in`
;; ;;      or `nil` if there is none previously
;; ;; decrements the cur-pos of `chunk-reader-in` as a side effect
;; ;; can fill in the prev chunk as a side effect in `chunk-reader-in` if the current chunk is exhausted (resets cur-pos and end-pos)
;; (declaim (ftype (function (stream-chunk-reader)
;;                   (or null character))
;;                 --chunked-read-prev-char))
;; (defun --chunked-read-prev-char (chunk-reader-in)
;;   (declare (type stream-chunk-reader chunk-reader-in)
;;            (optimize (speed 3) (safety 1) (debug 0)))
;;   (when (or (>= (stream-chunk-reader-cur-pos chunk-reader-in)
;;                 0)
;;             (--fill-prev-chunk chunk-reader-in))
;;     (prog1 (schar (stream-chunk-reader-buffer chunk-reader-in)
;;                   (stream-chunk-reader-cur-pos chunk-reader-in))
;;       (decf (stream-chunk-reader-cur-pos chunk-reader-in))))
;; )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (inline --whitespace-p)
         (ftype (function (character)
                  boolean)
                --whitespace-p))
(defun --whitespace-p (char-in)
  (declare (type character char-in)
           (optimize (speed 3) (safety 1) (debug 0)))
  (case char-in
    ((#\Space #\Tab #\Newline #\Return #\Page)
      t))
)

;; mutates `chunk-reader-in` to skip past junk data
;; junk -> whitespace and comments
(defun --parse-past-junk (chunk-reader-in)
  (loop for cur-char = (--chunked-peek-char chunk-reader-in)
        while cur-char do
    (cond
      ;; skip whitespace characters
      ((--whitespace-p cur-char)
        (--chunked-read-char chunk-reader-in))
      ;; skip comment lines
      ((char= cur-char #\;)
        (loop for comment-cur-char = (--chunked-read-char chunk-reader-in)
              while (and comment-cur-char (not (char= comment-cur-char #\Newline)))))
      (t
        (loop-finish))))
)

;; floats and integers
(defun --parse-number (token-in)
  (handler-case
    (let ((dot-pos (position #\. token-in)))
      (if dot-pos
        ;; float
        (let* ((first-char (char token-in 0))
               (sign-p (or (char= first-char #\+) (char= first-char #\-)))
               (int-start-pos (if sign-p 1 0))
               (frc-start-pos (1+ dot-pos))
               (frc-length (- (length token-in)
                              frc-start-pos))
               (num-sign (if (char= first-char #\-)
                           -1
                           1)))
          (when (or (= int-start-pos dot-pos)
                    (zerop frc-length))
            (error "Invalid float"))
          (float (* num-sign
                    (+ (parse-integer token-in :start int-start-pos :end dot-pos)
                       (/ (parse-integer token-in :start frc-start-pos)
                          (expt 10 frc-length))))
                 1.0d0))
        ;; integer
        (parse-integer token-in)))
    (error ()
      (error "Invalid number or thing in general: ~A" token-in)))
)

(defun --parse-string (chunk-reader-in)
  ;; parse past `"`
  (--chunked-read-char chunk-reader-in)
  (with-output-to-string (str-out)
    (loop for cur-char = (--chunked-read-char chunk-reader-in) do
      (cond
        ((null cur-char)
          (error "EOF reached while parsing a string"))
        ;; end of string
        ((char= cur-char #\")
          (loop-finish))
        ;; escaped characters
        ((char= cur-char #\\)
          (let ((escaped-char (--chunked-read-char chunk-reader-in)))
            (unless escaped-char
              (error "EOF reached when expecting a character escape"))
            (case escaped-char
              (#\b
                (write-char #\Backspace str-out))
              (#\f
                (write-char #\Page str-out))
              (#\n
                (write-char #\Newline str-out))
              (#\r
                (write-char #\Return str-out))
              (#\t
                (write-char #\Tab str-out))
              (#\v
                (write-char #\Vt str-out))
              (t
                (write-char escaped-char str-out)))))
        ;; normal characters
        (t
          (write-char cur-char str-out)))))
)

;; keys, booleans, floats, integers
(defun --parse-atom (chunk-reader-in)
       ;; token -> from current `chunk-reader-in` position until next delimiter
  (let ((cur-token (with-output-to-string (str-out)
                     (loop for cur-char = (--chunked-peek-char chunk-reader-in)
                           until (or (null cur-char)
                                     (--whitespace-p cur-char)
                                     (case cur-char
                                       ((#\( #\) #\" #\;)
                                         t)))
                           do (write-char (--chunked-read-char chunk-reader-in) str-out)))))
    (cond
      ((zerop (length cur-token))
        (error "Unexpected empty token"))
      ;; key
      ((char= (char cur-token 0) #\:)
        (when (> (length cur-token) +MAX_KEY_LENGTH+)
          (error "Key is too long, limit: ~A" +MAX_KEY_LENGTH+))
        (when (= 1 (length cur-token))
          (error "Empty token is not allowed (`:`)"))
        (intern (nstring-upcase (subseq cur-token 1)) :keyword))
      ;; booleans (case-insensitive)
      ((string-equal cur-token "t")
        t)
      ((string-equal cur-token "nil")
        nil)
      (t
        (--parse-number cur-token))))
)

;; includes plists and normal lists
(defun --parse-list (chunk-reader-in cur-depth)
  (when (> cur-depth +MAX_LAYERS+)
    (error "Too many layers: exceeded ~A layers of nesting" +MAX_LAYERS+))
  ;; parse past `(`
  (--chunked-read-char chunk-reader-in)
  (let ((parsed-list-elements '()))
    (loop
      (--parse-past-junk chunk-reader-in)
      (let ((cur-char (--chunked-peek-char chunk-reader-in)))
        (cond
          ((null cur-char)
            (error "EOF reached while parsing a list"))
          ;; closing list
          ((char= cur-char #\))
            (--chunked-read-char chunk-reader-in)
            (return (nreverse parsed-list-elements)))
          ;; recurse into another thing
          (t
            (push (--parse-thing chunk-reader-in (1+ cur-depth))
                  parsed-list-elements))))))
)

(defun --parse-thing (chunk-reader-in cur-depth)
  (--parse-past-junk chunk-reader-in)
  (let ((cur-char (--chunked-peek-char chunk-reader-in)))
    (cond
      ((null cur-char)
        (error "EOF reached when expecting something there..."))
      ((char= cur-char #\))
        (error "Invalid closing `)`"))
      ((char= cur-char #\()
        (--parse-list chunk-reader-in cur-depth))
      ((char= cur-char #\")
        (--parse-string chunk-reader-in))
      (t
        (--parse-atom chunk-reader-in))))
)

;; returns the thing (list, integer, float, boolean, or string) that was parsed from file at `path-in`
;;      or throws a `file-error` if `path-in` does not have a file
(defun parse-data-file (path-in)
  (with-open-file (strm-in path-in :direction :input
                                   :external-format :utf-8)
    (when (> (file-length strm-in) +MAX_BYTES+)
      (error "Too large config file at ~A, max byte amount: ~A" path-in +MAX_BYTES+))
    (let* ((chunk-reader (make-stream-chunk-reader :stream strm-in))
           (ret-parsed-thing (--parse-thing chunk-reader 0)))
      (--parse-past-junk chunk-reader)
      (when (--chunked-peek-char chunk-reader)
        (error "Trailing garbage found after valid thing"))
      ret-parsed-thing))
)

;; incrementally parses a newline delimited data file
;; throws a `file-error` if `path-in` does not have a file
;; if `path-in`'s file has a list as its base thing:
;;   returns `t` and calls `on-thing-fn` on each newline delimited thing in `path-in`
;; else:
;;   returns `nil`
;; `on-thing-fn` is a function that takes in `(<data-object-in>)`
(defun incremental-parse-nd-data-file (path-in on-thing-fn)
  (with-open-file (strm-in path-in :direction :input
                                   :external-format :utf-8)
    (let ((chunk-reader (make-stream-chunk-reader :stream strm-in)))
      (loop for _ = (--parse-past-junk chunk-reader)
            for next-char = (--chunked-peek-char chunk-reader)
            while next-char do
        (funcall on-thing-fn (--parse-thing chunk-reader 0)))
      t))
)

;; TODO: check if the `cur-depth` for reading and writing are consistent

(defun serialize-thing-into-stream (strm-in thing-in cur-depth)
  (when (> cur-depth +MAX_LAYERS+)
    (error "Too many layers: exceeded ~A layers of nesting" +MAX_LAYERS+))
  (typecase thing-in
    (keyword
      (write-sequence (concatenate 'string ":" (string-downcase (symbol-name thing-in))) strm-in))
    (float
      (let ((*read-default-float-format* (type-of thing-in)))
        (write-sequence (princ-to-string thing-in) strm-in)))
    (integer
      (write-sequence (princ-to-string thing-in) strm-in))
    (string
      (write-char #\" strm-in)
      (loop for cur-char across thing-in
            for cur-char-code = (char-code cur-char) do
        (case cur-char
          (#\\ (write-sequence "\\\\" strm-in))
          (#\" (write-sequence "\\\"" strm-in))
          (#\Newline (write-sequence "\\n" strm-in))
          (#\Return (write-sequence "\\r" strm-in))
          (#\Tab (write-sequence "\\t" strm-in))
          (#\Backspace (write-sequence "\\b" strm-in))
          (#\Page (write-sequence "\\f" strm-in))
          (#\Vt (write-sequence "\\v" strm-in))
          (otherwise
            (if (or (<= 32 cur-char-code 126)
                    (>= cur-char-code 128))
              (write-char cur-char strm-in)
              (error "Non-serializable character received")))))
      (write-char #\" strm-in))
    (boolean
      (write-sequence (if thing-in "t" "nil") strm-in))
    (list
      (write-char #\( strm-in)
      (loop for cur-thing-sublist on thing-in
            do (serialize-thing-into-stream strm-in (car cur-thing-sublist) (1+ cur-depth))
            when (cdr cur-thing-sublist)
              do (write-char #\Space strm-in))
      (write-char #\) strm-in))
    (t
      (error "Non-serializable thing received: ~A" thing-in)))
)

;; append newline delimited, serialized `vals-in` to file at `path-in`
;;   creates file at `path-in` if none is there
(defun append-or-create-nd-data-file (path-in &rest vals-in)
  (with-open-file (strm-in path-in :direction :output
                                   :if-exists :append
                                   :if-does-not-exist :create
                                   :external-format :utf-8)
    (file-position strm-in (file-length strm-in))
    (dolist (cur-val vals-in)
      (serialize-thing-into-stream strm-in cur-val 1)
      (write-char #\Newline strm-in)))
)

;; returns non-`nil` if successfully created a new file at `path-in` or overwrote an exising one at `path-in`
;;      or `nil` if it already exists `path-in` and was not able to overwrite it
(defun create-data-file (path-in overwrite-p val-in)
  (when (or (not (probe-file path-in))
            overwrite-p)
    (with-open-file (strm-in path-in :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create
                                     :external-format :utf-8)
      (file-position strm-in (file-length strm-in))
      (serialize-thing-into-stream strm-in val-in 1)
      (write-char #\Newline strm-in))
    t)
  
)

;; serializes `thing-in` into a data file at `path-in`
;; returns `t` if succeeds
;;      or `nil` if failed (due to `path-in` being unwritable, or `path-in` already having a file when `overwrite-p` is omitted/`nil`)
;; `overwrite-p` is a boolean flag to automatically overwrite at `path-in` if a file there already exists
;; (defun create-data-file (path-in thing-in &optional overwrite-p)
;;   ;; TODO: make unit tests for this too
;; )
