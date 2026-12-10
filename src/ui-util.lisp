(in-package #:pea-soup)

(deftype ui-element-type ()
  `(member :text :button :input-box))

(defstruct ui-element
  (type :text :type ui-element-type)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (color-pair -1 :type fixnum)
  (focusable-p t :type boolean)
  (text "" :type simple-string)
  (focused-text nil :type (or null simple-string))
  (text-buffer "" :type string)
  (cursor-pos 0 :type fixnum)
  (action nil :type (or null (function () *)))
)

(defstruct ui-state
  (elements (make-array 0 :element-type 'ui-element :adjustable t :fill-pointer 0)
            :type (array ui-element (*)))
  (default-elements-length 0 :type fixnum)
  (focused-element-idx 0 :type fixnum)
)

(cffi:defcstruct --mevent
  (id :short)
  (x :int)
  (y :int)
  (z :int)
  (bstate :unsigned-long)
)

#+windows
(defconstant +PDC_A_REVERSE+ #x00200000)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun in-element-p (element-in test-x-in test-y-in)
  (let ((element-x (ui-element-x element-in))
        (element-y (ui-element-y element-in)))
    (and (>= test-x-in element-x)
         (< test-x-in (+ element-x (ui-element-width element-in)))
         (>= test-y-in element-y)
         (< test-y-in (+ element-y (ui-element-height element-in)))))
)

(defun get-wrapped-lines-bounds-arr (text-buffer-in width-in)
  (loop with cur-col = 0
        with cur-line-start-pos = 0
        with ret-line-list = '()
        with ret-line-list-count = 0
        for i from 0 below (length text-buffer-in)
        for cur-char = (aref text-buffer-in i)
      do
        (cond
          ;; handle hard line break
          ((char= #\Newline cur-char)
            (push (cons cur-line-start-pos i)
                  ret-line-list)
            (incf ret-line-list-count)
            ;; set up the next line's `cur-line-start-pos` + reset `cur-col`
            (setq cur-line-start-pos (1+ i)
                  cur-col 0))
          ;; handle soft line break
          ((>= cur-col width-in)
            (push (cons cur-line-start-pos i)
                  ret-line-list)
            (incf ret-line-list-count)
            ;; the current character is on the next line's `cur-line-start-pos`
            (setq cur-line-start-pos i
                  cur-col 1))
          ;; normal character: keep going
          (t
            (incf cur-col)))
      finally
        ;; push the dangling last line bounds onto `ret-line-list`
        (push (cons cur-line-start-pos (length text-buffer-in))
              ret-line-list)
        (incf ret-line-list-count)
        ;; collect `ret-line-list`'s elements in reverse in an array to return
        (let ((ret-line-arr (make-array ret-line-list-count :element-type '(or null (cons fixnum fixnum))
                                                            :initial-element nil)))
          (loop for cur-line-bounds in ret-line-list
                for j from (1- ret-line-list-count) downto 0
                do
            (setf (aref ret-line-arr j)
                  cur-line-bounds))
          (return ret-line-arr)))
)

;; O(N) scanning tradeoff for not having an advanced newline tracking system to get a faster col-row calculation
(defun get-cursor-col-row (cursor-pos-in lines-arr-in width-in)
  (loop for (cur-line-start . cur-line-end) across lines-arr-in
        for row-i from 0
        ;; if `cursor-pos-in` is between the start and end of this line
        ;;     OR (at the end of the line AND this line a non-fully filled line):
        ;;   return this line's col-row calc
        ;; else:
        ;;   return the last line's col-row calc
        when (and (<= cur-line-start cursor-pos-in)
                  (or (<= cursor-pos-in cur-line-end)
                      (and (= cursor-pos-in cur-line-end)
                           (< (- cur-line-end cur-line-start)
                              width-in))))
    do
      (return (cons (- cursor-pos-in cur-line-start)
                    row-i))
    finally
      (let* ((last-row-i (max 0 (1- (length lines-arr-in))))
             (last-line-bounds (aref lines-arr-in last-row-i)))
        (return (cons (- cursor-pos-in (car last-line-bounds))
                      last-row-i))))
)

;; if `str-in` is shorter than `length-in`:
;;   pads out `str-in` with trailing spaces until it is `length-in` long
;; else:
;;   truncates `str-in` at `length-in` long
(defun str-fit-in-length (str-in length-in)
  (let ((str-length (length str-in)))
    (cond
      ((< str-length length-in)
        (concatenate 'string str-in
                             (make-string (- length-in str-length) :initial-element #\Space)) )
      ((> str-length length-in)
        (subseq str-in 0 length-in))
      (t
        str-in)))
)

;; returns the coordinate (`(cons <x> <y>)`) where the cursor should go
;;      or `nil` if the cursor should stay where it was
(defun render-ui-element (window-ptr-in element-in focused-p)
  (let ((element-x (ui-element-x element-in))
        (element-y (ui-element-y element-in))
        (element-width (ui-element-width element-in))
        (element-height (ui-element-height element-in))
        (element-color-pair (ui-element-color-pair element-in))
        (ret-coords nil))
    (when focused-p
      (charms/ll:wattron window-ptr-in
                         #+windows +PDC_A_REVERSE+
                         #-windows charms/ll:a_reverse))
    (when (/= -1 element-color-pair)
      (charms/ll:wattron window-ptr-in element-color-pair))
    (ecase (ui-element-type element-in)
      ((:text :button)
        (charms/ll:mvwaddstr window-ptr-in element-y element-x
                             (str-fit-in-length (if (and focused-p (ui-element-focused-text element-in))
                                                  (ui-element-focused-text element-in)
                                                  (ui-element-text element-in))
                                                element-width)))
      (:input-box
        (let* ((text-buffer-in (ui-element-text-buffer element-in))
               (cursor-pos-in (min (ui-element-cursor-pos element-in)
                                   (length text-buffer-in)))
               (lines-bounds-arr-in (get-wrapped-lines-bounds-arr text-buffer-in element-width))
               (cursor-col-row-in (get-cursor-col-row cursor-pos-in lines-bounds-arr-in element-width))
               (cur-col (car cursor-col-row-in))
               (cur-row (cdr cursor-col-row-in))
               (scroll-y (max 0 (- cur-row (1- element-height)))))
          (loop for visible-row-i from 0 below element-height
                for line-i = (+ scroll-y visible-row-i)
                for cur-line-bounds = (when (< line-i (length lines-bounds-arr-in))
                                        (aref lines-bounds-arr-in line-i))
                for cur-line-str-start = (if cur-line-bounds
                                           (car cur-line-bounds)
                                           0)
                for cur-line-str-length = (if cur-line-bounds
                                            (- (cdr cur-line-bounds) cur-line-str-start)
                                            0)
                do
            (when (plusp cur-line-str-length)
              (charms/ll:mvwaddnstr window-ptr-in (+ element-y visible-row-i) element-x
                                                  (subseq text-buffer-in cur-line-str-start
                                                                         (+ cur-line-str-start cur-line-str-length))
                                                  cur-line-str-length))
            ;; pad out with trailing spaces if not filled up entire line
            (when (< cur-line-str-length element-width)
              (charms/ll:mvwhline window-ptr-in (+ element-y visible-row-i) (+ element-x cur-line-str-length)
                                                (char-code #\Space)
                                                (- element-width cur-line-str-length))))
          (when focused-p
            (setq ret-coords (cons (+ element-x cur-col)
                             (+ element-y (- cur-row scroll-y))))))))
    (when (/= -1 element-color-pair)
      (charms/ll:wattroff window-ptr-in element-color-pair))
    (when focused-p
      (charms/ll:wattroff window-ptr-in
                         #+windows +PDC_A_REVERSE+
                         #-windows charms/ll:a_reverse))
    ret-coords)
)

(defun render-ui-state (window-ptr-in ui-state-in)
  (charms/ll:wclear window-ptr-in)

  (let ((elements-in (ui-state-elements ui-state-in))
        (focused-element-idx-in (ui-state-focused-element-idx ui-state-in))
        (new-cursor-coords nil))
    (loop for i from 0 below (length elements-in)
          for ret-cursor-coords = (render-ui-element window-ptr-in
                                                     (aref elements-in i)
                                                     (= i focused-element-idx-in))
          when ret-cursor-coords do (setq new-cursor-coords ret-cursor-coords))

    (if new-cursor-coords
      (progn
        (charms/ll:curs-set 1)
        (charms/ll:wmove window-ptr-in (cdr new-cursor-coords) (car new-cursor-coords)))
      (charms/ll:curs-set 0)))

  (charms/ll:wrefresh window-ptr-in)
)

(defun change-element-focus (ui-state-in forward-p)
  (let* ((elements-in (ui-state-elements ui-state-in))
         (element-count (length elements-in))
         (delta (if forward-p 1 -1)))
    (when (plusp element-count)
      (loop with idx = (ui-state-focused-element-idx ui-state-in)
            repeat element-count
                do (setq idx (mod (+ idx delta) element-count))

              when (ui-element-focusable-p (aref elements-in idx))
                do (progn
                     (setf (ui-state-focused-element-idx ui-state-in)
                           idx)
                     (loop-finish)))))
)

;; (defun handle-input-mouse (ui-state-in)
;;   (cffi:with-foreign-object (mouse-event '(:struct --mevent))
;;     (when (= (charms/ll:getmouse mouse-event) charms/ll:ok)
;;       (let ((mouse-x (cffi:foreign-slot-value mouse-event '(:struct --mevent) 'x))
;;             (mouse-y (cffi:foreign-slot-value mouse-event '(:struct --mevent) 'y))
;;             (button-state (cffi:foreign-slot-value mouse-event '(:struct --mevent) 'bstate))
;;             (elements (ui-state-elements ui-state-in)))
;;         (when (plusp (logand button-state (logior charms/ll:button1_clicked
;;                                                   charms/ll:button1_pressed)))
;;           (loop for i from 0 below (length elements)
;;                 for cur-element = (aref elements i)
;;                 when (in-element-p cur-element mouse-x mouse-y) do
;;             ;; make the clicked element focused
;;             (setf (ui-state-focused-element-idx ui-state-in)
;;                   i)
;;             ;; optionally run the `ui-element-action` associated with the button
;;             (when (and (eq (ui-element-type cur-element) :button)
;;                        (ui-element-action cur-element))
;;               (funcall (ui-element-action cur-element)))
;;             (loop-finish))))))
;; )

(defun --ui-element-input-box-insert-char (input-box-element-in character-in)
  (let* ((text-buffer-in (ui-element-text-buffer input-box-element-in))
         (text-buffer-length (length text-buffer-in))
         (cur-cursor-pos (min text-buffer-length (ui-element-cursor-pos input-box-element-in))))
    ;; push a dummy NULL character onto the end of `text-buffer-in`
    (vector-push-extend #\Null text-buffer-in)
    ;; shift up all characters after `cur-cursor-pos`
    (loop for i from text-buffer-length downto (1+ cur-cursor-pos) do
      (setf (aref text-buffer-in i)
            (aref text-buffer-in (1- i))))
    (setf (aref text-buffer-in cur-cursor-pos)         character-in
          (ui-element-cursor-pos input-box-element-in) (1+ cur-cursor-pos)))
)

(defun --ui-element-input-box-delete-before-char (input-box-element-in)
  (let* ((text-buffer-in (ui-element-text-buffer input-box-element-in))
         (text-buffer-length (length text-buffer-in))
         (cur-cursor-pos (min text-buffer-length (ui-element-cursor-pos input-box-element-in))))
    ;; only do smt if `cur-cursor-pos` isn't 0
    (when (plusp cur-cursor-pos)
      ;; shift down all characters from the one before `cur-cursor-pos` to the end of `text-buffer-in`
      (loop for i from (1- cur-cursor-pos) below (1- text-buffer-length) do
        (setf (aref text-buffer-in i)
              (aref text-buffer-in (1+ i))))
      ;; decrement `text-buffer-in`'s length
      (vector-pop text-buffer-in)
      (setf (ui-element-cursor-pos input-box-element-in) (1- cur-cursor-pos))))
  
)

(defun --ui-element-input-box-delete-cur-char (input-box-element-in)
  (let* ((text-buffer-in (ui-element-text-buffer input-box-element-in))
         (text-buffer-length (length text-buffer-in))
         (cur-cursor-pos (min text-buffer-length (ui-element-cursor-pos input-box-element-in))))
    ;; only do smt if not at the end of `text-buffer-in`
    (when (< cur-cursor-pos text-buffer-length)
      ;; shift down all characters from the one **at** `cur-cursor-pos` to the end of `text-buffer-in`
      (loop for i from cur-cursor-pos below (1- text-buffer-length) do
        (setf (aref text-buffer-in i)
              (aref text-buffer-in (1+ i))))
      ;; decrement `text-buffer-in`'s length
      (vector-pop text-buffer-in)))
)

(defun --ui-element-input-box-move-cursor-vertical (input-box-element-in delta-rows-in)
  (let* ((text-buffer-in (ui-element-text-buffer input-box-element-in))
         (element-width (ui-element-width input-box-element-in))
         (lines-bounds-arr-in (get-wrapped-lines-bounds-arr text-buffer-in element-width))
         (cursor-col-row-in (get-cursor-col-row (ui-element-cursor-pos input-box-element-in) lines-bounds-arr-in element-width))
         (target-col (car cursor-col-row-in))
         (target-row (+ (cdr cursor-col-row-in)
                        delta-rows-in)))
    ;; only do if `target-row` is positive and within the number of lines calculated from `input-box-element-in`
    (when (<= 0 target-row (1- (length lines-bounds-arr-in)))
      (let* ((target-line-bounds (aref lines-bounds-arr-in target-row))
             (line-length (- (cdr target-line-bounds) (car target-line-bounds))))
        ;; move cursor-pos to the start of `target-line-bounds` + the column
        (setf (ui-element-cursor-pos input-box-element-in)
              (+ (car target-line-bounds) (min target-col line-length))))))
)

(defun --ui-element-input-box-move-cursor-to-line-edge (input-box-element-in end-p)
  (let* ((text-buffer-in (ui-element-text-buffer input-box-element-in))
         (element-width (ui-element-width input-box-element-in))
         (lines-bounds-arr-in (get-wrapped-lines-bounds-arr text-buffer-in element-width))
         (cursor-col-row-in (get-cursor-col-row (ui-element-cursor-pos input-box-element-in) lines-bounds-arr-in element-width))
         (cur-line-bounds (aref lines-bounds-arr-in (cdr cursor-col-row-in))))
    (setf (ui-element-cursor-pos input-box-element-in)
          (if end-p
            (cdr cur-line-bounds)
            (car cur-line-bounds))))
)

(defun handle-ui-input-chars (first-input-char-code-in get-next-char-code-fn ui-state-in)
  (let ((focused-element (aref (ui-state-elements ui-state-in)
                               (ui-state-focused-element-idx ui-state-in))))
    (case first-input-char-code-in
      ;; ESC
      (27
        (case (funcall get-next-char-code-fn)
          ;; just ESC
          (-1
            (setq *running* nil))
          #-windows
          ;; `[`
          (91
            (case (funcall get-next-char-code-fn)
              ;; Shift tab
              (90
                (change-element-focus ui-state-in nil))
              ;; Up arrow
              (65
                (when (eq (ui-element-type focused-element) :input-box)
                 (--ui-element-input-box-move-cursor-vertical focused-element -1)))
              ;; Down arrow
              (66
                (when (eq (ui-element-type focused-element) :input-box)
                  (--ui-element-input-box-move-cursor-vertical focused-element 1)))
              ;; Right arrow
              (67
                (when (eq (ui-element-type focused-element) :input-box)
                  (setf (ui-element-cursor-pos focused-element)
                        (min (length (ui-element-text-buffer focused-element))
                             (1+ (ui-element-cursor-pos focused-element))))))
              ;; Left arrow
              (68
                (when (eq (ui-element-type focused-element) :input-box)
                  (setf (ui-element-cursor-pos focused-element)
                        (max 0 (1- (ui-element-cursor-pos focused-element))))))
              ;; `3`
              (51
                (case (funcall get-next-char-code-fn)
                  ;; `~` (Delete key)
                  (126
                    (when (eq (ui-element-type focused-element) :input-box)
                      (--ui-element-input-box-delete-cur-char focused-element)))))))))
      ;; TAB
      (9
        (change-element-focus ui-state-in t))
      ;; Windows Shift+Tab
      #+windows
      ((60511 charms/ll:key_btab)
        (change-element-focus ui-state-in nil))

      ;; RET
      ((10 13 charms/ll:key_enter)
        (ecase (ui-element-type focused-element)
          (:button
            (let ((focused-element-action (ui-element-action focused-element)))
              (when focused-element-action
                (funcall focused-element-action))))
          (:input-box
            (when (> (ui-element-height focused-element)
                     1)
              (--ui-element-input-box-insert-char focused-element #\Newline)))
          (:text
            nil)))
      ;; Backspace (8 -> windows ?)
      ((8 127 charms/ll:key_backspace)
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-delete-before-char focused-element)))
      ;; Ctrl+A
      (1
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-move-cursor-to-line-edge focused-element nil)))
      ;; Ctrl+E
      (5
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-move-cursor-to-line-edge focused-element t)))

      #+windows
      ;; Windows DELETE key
      (60490
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-delete-cur-char focused-element)))
      #+windows
      ;; Windows Up arrow
      (60419
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-move-cursor-vertical focused-element -1)))
      #+windows
      ;; Windows Down arrow
      (60418
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-move-cursor-vertical focused-element 1)))
      #+windows
      ;; Windows Right arrow
      (60421
        (when (eq (ui-element-type focused-element) :input-box)
          (setf (ui-element-cursor-pos focused-element)
                (min (length (ui-element-text-buffer focused-element))
                     (1+ (ui-element-cursor-pos focused-element))))))
      #+windows
      ;; Windows Left arrow
      (60420
        (when (eq (ui-element-type focused-element) :input-box)
          (setf (ui-element-cursor-pos focused-element)
                (max 0 (1- (ui-element-cursor-pos focused-element))))))

      ;; Printable ASCII characters
      (otherwise
        (when (eq (ui-element-type focused-element) :input-box)
          (--ui-element-input-box-insert-char focused-element (code-char first-input-char-code-in))))))
)
