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

;; mutates `strm-in` to skip past junk data
;; junk -> whitespace and comments
(defun --parse-past-junk (strm-in)
  (loop for cur-char = (peek-char nil strm-in nil nil)
        while cur-char do
    (cond
      ;; skip whitespace characters
      ((--whitespace-p cur-char)
        (read-char strm-in))
      ;; skip comment lines
      ((char= cur-char #\;)
        (loop for comment-cur-char = (read-char strm-in nil nil)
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

(defun --parse-string (strm-in)
  ;; parse past `"`
  (read-char strm-in)
  (with-output-to-string (str-out)
    (loop for cur-char = (read-char strm-in nil nil) do
      (cond
        ((null cur-char)
          (error "EOF reached while parsing a string"))
        ;; end of string
        ((char= cur-char #\")
          (loop-finish))
        ;; escaped characters
        ((char= cur-char #\\)
          (let ((escaped-char (read-char strm-in nil nil)))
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
              (t
                (write-char escaped-char str-out)))))
        ;; normal characters
        (t
          (write-char cur-char str-out)))))
)

;; keys, booleans, floats, integers
(defun --parse-atom (strm-in)
       ;; token -> from current `strm-in` position until next delimiter
  (let ((cur-token (with-output-to-string (str-out)
                     (loop for cur-char = (peek-char nil strm-in nil nil)
                           until (or (null cur-char)
                                     (--whitespace-p cur-char)
                                     (case cur-char
                                       ((#\( #\) #\" #\;)
                                         t)))
                           do (write-char (read-char strm-in) str-out)))))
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
(defun --parse-list (strm-in cur-depth)
  (when (> cur-depth +MAX_LAYERS+)
    (error "Too many layers: exceeded ~A layers of nesting" +MAX_LAYERS+))
  ;; parse past `(`
  (read-char strm-in)
  (let ((parsed-list-elements '()))
    (loop
      (--parse-past-junk strm-in)
      (let ((cur-char (peek-char nil strm-in nil nil)))
        (cond
          ((null cur-char)
            (error "EOF reached while parsing a list"))
          ;; closing list
          ((char= cur-char #\))
            (read-char strm-in)
            (return (nreverse parsed-list-elements)))
          ;; recurse into another thing
          (t
            (push (--parse-thing strm-in (1+ cur-depth))
                  parsed-list-elements))))))
)

(defun --parse-thing (strm-in cur-depth)
  (--parse-past-junk strm-in)
  (let ((cur-char (peek-char nil strm-in nil nil)))
    (cond
      ((null cur-char)
        (error "EOF reached when expecting something there..."))
      ((char= cur-char #\))
        (error "Invalid closing `)`"))
      ((char= cur-char #\()
        (--parse-list strm-in cur-depth))
      ((char= cur-char #\")
        (--parse-string strm-in))
      (t
        (--parse-atom strm-in))))
)

;; returns the thing (list, integer, float, boolean, or string) that was parsed from file at `path-in`
;;      or throws a `file-error` if `path-in` does not have a file
(defun parse-data-file (path-in)
  (with-open-file (strm-in path-in :direction :input
                                   :external-format :utf-8)
    (when (> (file-length strm-in) +MAX_BYTES+)
      (error "Too large config file at ~A, max byte amount: ~A" path-in +MAX_BYTES+))
    (let ((ret-parsed-thing (--parse-thing strm-in 0)))
      (--parse-past-junk strm-in)
      (when (peek-char nil strm-in nil nil)
        (error "Trailing garbage found after valid thing"))
      ret-parsed-thing))
)

;; throws a `file-error` if `path-in` does not have a file
;; if `path-in`'s file has a list as its base thing:
;;   returns `t` and calls `on-pair-fn` on each top-level key-value symbol pair on `path-in`'s base list
;;   if there is a dangling key:
;;     the `value-in` for the last invokation of `on-pair-fn` will be `nil`
;; else:
;;   returns `nil`
;; `on-pair-fn` is a function that takes in `(<key-in> <value-in>)`
(defun incremental-top-level-parse-data-file (path-in on-pair-fn)
  (with-open-file (strm-in path-in :direction :input
                                   :external-format :utf-8)
    (--parse-past-junk strm-in)
    (let ((first-char (read-char strm-in nil nil)))
      (when (and first-char (char= #\( first-char))
        (loop for _ = (--parse-past-junk strm-in)
              for next-char = (peek-char nil strm-in nil nil)
              unless next-char do (error "EOF reached before end of list...")
              until (char= #\) next-char) do
          (funcall on-pair-fn (--parse-thing strm-in 1)
                              (progn
                                (--parse-past-junk strm-in)
                                (case (peek-char nil strm-in nil nil)
                                  (#\)
                                    nil)
                                  ((nil)
                                    (error "EOF reached while parsing for a value..."))
                                  (otherwise
                                    (--parse-thing strm-in 1))))))
        t)))
)

;; if there is no file at `path-in`:
;;   a new file is made there with `val-in` as the only element in its base list
;; else:
;;   if `path-in`'s file has a list as its base thing:
;;     returns `t` and appends `val-in` on that list
;;   else:
;;     returns `nil` and does nothing
;; (defun append-or-create-data-file (path-in val-in)
;;   ;; TODO: make unit tests for this too
;; )
