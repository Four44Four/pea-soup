(in-package #:pea-soup)

;; to be assigned in `main`
(defvar +BASE_DIR+ nil)
(defvar +LOG_REL_FILE_PATH+ "logs/test.log")
(defvar +MAP_REL_FILE_PATH+ "map-data.bmp")
(defvar +ENTITIES_REL_FILE_PATH+ "entities.data.lisp")
(defvar +CONFIG_REL_FILE_PATH+ "config.data.lisp")

(deftype direction ()
  `(member :up :down :left :right))

(declaim (inline clamp lerp-double))

(defun clamp (v-in min-in max-in)
  (max min-in (min v-in max-in))
)

(defun lerp-double (start-in end-in t-in)
  (declare (type double-float start-in end-in t-in))
  (+ start-in (* t-in (- end-in start-in)))
)

;; returns the largest value that can be stored in `type-spec-in`
;; `type-spec-in` is a type specifier of an unsigned-byte, including `deftype`s of unsigned-byte
(defun compute-unsigned-byte-max (type-spec-in)
  (assert (and (typep 0 type-spec-in)
               (not (typep -1 type-spec-in))))
  (loop for bits from 1
        for candidate = (1- (ash 1 bits))
        while (typep candidate type-spec-in)
        finally (return (1- (ash 1 (1- bits)))))
)

;; opens `file-path-in` using the OS's default associated app
(defun open-in-default-editor (file-path-in)
  (let ((path (uiop:native-namestring (truename file-path-in))))
    (uiop:run-program
     #+darwin  (list "open" path)
     #+win32   (list "cmd" "/c" "start" "" path)
     #-(or darwin win32) (list "xdg-open" path)))
)

(defmacro print-to-log-file (format-str-in &rest format-args-in)
  `(progn
    (ensure-directories-exist +LOG_REL_FILE_PATH+)
    (with-open-file (file-strm +LOG_REL_FILE_PATH+
                               :direction :output
                               :if-exists :append
                               :if-does-not-exist :create)
      (format file-strm ,format-str-in ,@format-args-in)
      (finish-output file-strm)))
)

(defun get-dir-path-basename (path-in)
  (let* ((path-str (namestring path-in))
         (path-length (length path-str)))
    (when (plusp path-length)
      ;; ignore trailing slash if present
      (let* ((end (if (char= (char path-str (1- path-length)) #\/)
                      (1- path-length)
                      path-length))
             (start (position #\/ path-str :end end :from-end t)))
        (subseq path-str (if start (1+ start) 0) end))))
)

;; returns an array of `(cons <file-basename-str> <full-path>)`
(defun get-dir-subdir-names-or-create (dir-path-in)
  (let* ((dir-path-in (uiop:ensure-directory-pathname dir-path-in))
         (_ (ensure-directories-exist dir-path-in))
         (subdirs (uiop:subdirectories dir-path-in))
         (ret-arr (make-array (length subdirs)
                              :element-type '(or null (cons string pathname))
                              :initial-element nil)))
    (loop for cur-filepath in subdirs
          for i from 0 do
      (setf (svref ret-arr i)
            (cons (get-dir-path-basename cur-filepath)
                  cur-filepath)))
    ret-arr)
)

;; returns `file-basename-in` as a path appended with a number depending on how many filename collisions are found in `dir-path-in`
(defun get-unique-filename (dir-path-in file-basename-in file-ext directory-p)
  (let ((dir-path-in (uiop:ensure-directory-pathname dir-path-in)))
    (loop for i from 0
          for cur-filename = (if (zerop i)
                               file-basename-in
                               (format nil "~A-~D" file-basename-in i))
          for cur-filepath = (if directory-p
                               (make-pathname :directory (append (pathname-directory dir-path-in)
                                                                 (list cur-filename))
                                              :name nil
                                              :type nil)

                               (make-pathname :name cur-filename
                                              :type file-ext
                                              :defaults dir-path-in))
          unless (probe-file cur-filepath)
            return cur-filepath))
)

;; ---------------------------------------------------------------------------------------------------------

;; COLORS
(defconstant +NO_COLOR_ID+ -1)
(defconstant +GAME_RESET_AVAILABLE_COLOR_ID+ 11)
(defconstant +GAME_RESET_AVAILABLE_COLOR_PAIR_ID+ 1)

(defvar +YELLOW1_ID+ 0)
(defvar +WALL_COLOR_PAIR+ nil)

(defvar +ALMOST_BLACK_ID+ 0)
(defvar +FLOOR_COLOR_PAIR+ nil)

(defvar +ALMOST_WHITE_ID+ 0)
(defvar +WHITE_BG_COLOR_PAIR+ nil)
(defvar +WHITE_FG_COLOR_PAIR+ nil)

(defvar *cur-available-color-id* +GAME_RESET_AVAILABLE_COLOR_ID+)
(defvar *cur-available-color-pair-id* +GAME_RESET_AVAILABLE_COLOR_PAIR_ID+)

;; returns the color ID assigned for this color
;; `r-in` `g-in` `b-in` are 0-1000
(defun --init-color (r-in g-in b-in)
  (let ((ret-id *cur-available-color-id*))
    (charms/ll:init-color *cur-available-color-id* r-in g-in b-in)
    (incf *cur-available-color-id*)
    ret-id)
)

;; returns the created color-pair bitmask
(defun --init-color-pair (color-id-fg color-id-bg)
  (charms/ll:init-pair *cur-available-color-pair-id* color-id-fg color-id-bg)
  (let ((ret-pair))
    (setq ret-pair (charms/ll:color-pair *cur-available-color-pair-id*))
    (incf *cur-available-color-pair-id*)
    ret-pair)
)

;; like `--init-color` but replaces the color currently in `color-id-override` with the one produced by `r-in`, `g-in`, `b-in`
(defun --init-override-color (color-id-override r-in g-in b-in)
  (charms/ll:init-color color-id-override r-in g-in b-in)
  color-id-override
)

;; like `--init-color-pair` but replaces the color pair currently in `color-pair-id-override` with the one produced by `color-id-fg` `color-id-bg`
(defun --init-override-color-pair (color-pair-id-override color-id-fg color-id-bg)
  (charms/ll:init-pair color-pair-id-override color-id-fg color-id-bg)
  (charms/ll:color-pair color-pair-id-override)
)

(defun init-base-colors ()
  (charms/ll:start-color)
  (charms/ll:use-default-colors)

  (setq +ALMOST_BLACK_ID+ (--init-color 0 40 40))
  (setq +FLOOR_COLOR_PAIR+ (--init-color-pair +ALMOST_BLACK_ID+ +ALMOST_BLACK_ID+))

  (setq +YELLOW1_ID+ (--init-color 467 420 239))
  (setq +WALL_COLOR_PAIR+ (--init-color-pair charms/ll:COLOR_BLACK +YELLOW1_ID+))

  (multiple-value-bind (r g b)
      (color-255-to-1000 223 214 241)
    (setq +ALMOST_WHITE_ID+ (--init-color r g b))
    (setq +WHITE_BG_COLOR_PAIR+ (--init-color-pair +ALMOST_BLACK_ID+ +ALMOST_WHITE_ID+))
    (setq +WHITE_FG_COLOR_PAIR+ (--init-color-pair +ALMOST_WHITE_ID+ +NO_COLOR_ID+)))
)

;; converts 0-255 rgb to 0-1000 rgb
(defun color-255-to-1000 (r-in g-in b-in)
  (values (truncate (* 1000 (/ r-in 255.0)))
          (truncate (* 1000 (/ g-in 255.0)))
          (truncate (* 1000 (/ b-in 255.0))))
)

(defconstant +RED_SHIFT_FACTOR+ 0.7)
(defconstant +GREEN_SHIFT_FACTOR+ 0.7)

;; `r-in` `g-in` `b-in` are 0-1000
(defun color-reddish (r-in g-in b-in)
  (let ((y (+ (* 0.299 r-in) (* 0.587 g-in) (* 0.114 b-in))))
    (values (min 1000 (round (+ y (* (- 1000 y) +RED_SHIFT_FACTOR+ 0.7) (* (- r-in y) (- 1.0 +RED_SHIFT_FACTOR+)))))
            (max 0    (round (+ y (* (- g-in y) (- 1.0 (* +RED_SHIFT_FACTOR+ 0.5))))))
            (max 0    (round (+ y (* (- b-in y) (- 1.0 (* +RED_SHIFT_FACTOR+ 0.8))))))))
)

;; `r-in` `g-in` `b-in` are 0-1000
(defun color-greenish (r-in g-in b-in)
  (let ((y (+ (* 0.299 r-in) (* 0.587 g-in) (* 0.114 b-in))))
    (values (max 0    (round (+ y (* (- r-in y) (- 1.0 (* +GREEN_SHIFT_FACTOR+ 0.6))))))
            (min 1000 (round (+ y (* (- 1000 y) +GREEN_SHIFT_FACTOR+ 0.45) (* (- g-in y) (- 1.0 +GREEN_SHIFT_FACTOR+)))))
            (max 0    (round (+ y (* (- b-in y) (- 1.0 (* +GREEN_SHIFT_FACTOR+ 0.8))))))))
)

;; ---------------------------------------------------------------------------------------------------------

;; AUDIO
(defconstant +AUDIO_CHANNEL_COUNT+ 16)

(defconstant +NO_LOOP_AUDIO+ 0)

(defparameter +ATTACK_MP3_PATH_REL+ "resources/glass_hit.mp3")
(defparameter +ATTACK_MP3+ nil)

(defparameter +HEAL_MP3_PATH_REL+ "resources/magic_spell.mp3")
(defparameter +HEAL_MP3+ nil)

(defparameter +DEATH_MP3_PATH_REL+ "resources/death.mp3")
(defparameter +DEATH_MP3+ nil)

(defmacro with-loaded-audio ((base-dir-path-in) &rest body-in)
  `(progn
     (sdl2-mixer:init :mp3)
     (sdl2-mixer:open-audio 44100 :s16sys 2 2048)
     (sdl2-mixer:allocate-channels +AUDIO_CHANNEL_COUNT+)

     (setq +ATTACK_MP3+ (sdl2-mixer:load-wav (merge-pathnames +ATTACK_MP3_PATH_REL+ ,base-dir-path-in)))
     (setq +HEAL_MP3+ (sdl2-mixer:load-wav (merge-pathnames +HEAL_MP3_PATH_REL+ ,base-dir-path-in)))
     (setq +DEATH_MP3+ (sdl2-mixer:load-wav (merge-pathnames +DEATH_MP3_PATH_REL+ ,base-dir-path-in)))

     ,@body-in

     (sdl2-mixer:free-chunk +ATTACK_MP3+)
     (sdl2-mixer:free-chunk +HEAL_MP3+)
     (sdl2-mixer:free-chunk +DEATH_MP3+)
     (sdl2-mixer:close-audio)
     (sdl2-mixer:quit))
)

(defun try-play-sound (sound-in)
  ;; reserve 1 for death sound
  (when (< (sdl2-mixer:playing -1) (1- +AUDIO_CHANNEL_COUNT+))
    ;; (ignore-errors)
    (sdl2-mixer:play-channel -1 sound-in +NO_LOOP_AUDIO+))
)

(defun try-play-sound-death ()
  (when (< (sdl2-mixer:playing -1) +AUDIO_CHANNEL_COUNT+)
    ;; (ignore-errors)
    (sdl2-mixer:play-channel -1 +DEATH_MP3+ +NO_LOOP_AUDIO+))
)
