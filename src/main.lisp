(in-package #:pea-soup)

;; (eval-when (:compile-toplevel :load-toplevel :execute)
;;   (defparameter +PDC_ALT_LOW_W_CHAR+ (code-char 60599))
;;   (defparameter +PDC_ALT_LOW_S_CHAR+ (code-char 60595))
;;   (defparameter +PDC_ALT_LOW_A_CHAR+ (code-char 60577))
;;   (defparameter +PDC_ALT_LOW_D_CHAR+ (code-char 60580)))

#+windows
  (progn
    (fmakunbound 'charms/ll:endwin)
    (cffi:defcfun ("endwin_u32_4400" charms/ll:endwin) :int)

    ;; i love windows so much !!111!1!1!!!
    (cffi:defcstruct win32-coord
      (x :short)
      (y :short))
    (cffi:defcstruct win32-small-rect
      (left :short)
      (top :short)
      (right :short)
      (bottom :short))
    (cffi:defcstruct win32-console-screen-buffer-info
      (dw-size (:struct win32-coord))
      (dw-cursor-position (:struct win32-coord))
      (w-attribs :unsigned-short)
      (sr-window (:struct win32-small-rect))
      (dw-max-window-size (:struct win32-coord)))
    (cffi:defcfun ("GetStdHandle" win32-get-std-handle) :pointer
      (n-std-handle :int32))
    (cffi:defcfun ("GetConsoleScreenBufferInfo" win32-get-console-screen-buffer-info) :boolean
      (h-console-output :pointer)
      (lp-console-screen-buffer-info :pointer))
    (defconstant +WIN32_STDOUT_HANDLE+ -11)
    (defun win32-get-term-dimensions ()
      (let ((stdout-handle (win32-get-std-handle +WIN32_STDOUT_HANDLE+)))
        (cffi:with-foreign-object (screen-info '(:struct win32-console-screen-buffer-info))
          (if (win32-get-console-screen-buffer-info stdout-handle screen-info)
            (cffi:with-foreign-slots ((left top right bottom)
                                      (cffi:foreign-slot-pointer screen-info '(:struct win32-console-screen-buffer-info) 'sr-window)
                                      (:struct win32-small-rect))
              (values (1+ (- right left))
                      (1+ (- bottom top))))
            ;; failed: return 4 4 as default
            (values 4 4))))))

(defparameter +REFRESH_FPS+ 15)
(defparameter +REFRESH_DELTA_TIME+ (float (/ internal-time-units-per-second +REFRESH_FPS+)
                                     1.0f0))

(defparameter +BASE_DIR+ nil)
(defparameter +LOG_FILE_PATH+ "logs/test.log")
(defparameter +CONFIG_FILE_PATH+ "config.data.lisp")

(defmacro print-to-log-file (format-str-in &rest format-args-in)
  `(progn
    (ensure-directories-exist +LOG_FILE_PATH+)
    (with-open-file (file-strm +LOG_FILE_PATH+
                               :direction :output
                               :if-exists :append
                               :if-does-not-exist :create)
      (format file-strm ,format-str-in ,@format-args-in)
      (finish-output file-strm)))
)

(defmacro do-hash-table ((cur-key-sym-in cur-val-sym-in hash-table-in) &rest body-in)
  (let ((unint-next-fn (gensym))
        (unint-hash-table-in (gensym))
        (unint-ended-p (gensym))
        (has-declares (and (consp (car body-in))
                           (eq 'declare (caar body-in)))))
    `(let ((,unint-hash-table-in ,hash-table-in))
       (with-hash-table-iterator (,unint-next-fn ,unint-hash-table-in)
         (loop
           (multiple-value-bind (,unint-ended-p ,cur-key-sym-in ,cur-val-sym-in) (,unint-next-fn)
             ,@(when has-declares
                 (list (car body-in)))
             (unless ,unint-ended-p
               (return))
             ,@(if has-declares
                 (cdr body-in)
                 body-in))))))
)

(defun clamp (v-in min-in max-in)
  (max min-in (min v-in max-in))
)

(defun ensure-trailing-slash (str-in)
  (if (and (> (length str-in) 0)
           (char= (char str-in (1- (length str-in)))
                  #\/))
    str-in
    (concatenate 'string str-in "/"))
)

(defun init-base-dir ()
  (let ((appdir-in (uiop:getenv "APPDIR")))
    (setq +BASE_DIR+ (if appdir-in
                       ;; (merge-pathnames "/" appdir-in)
                       (ensure-trailing-slash appdir-in)
                       (uiop:getcwd))))
)

(cffi:defcfun ("setlocale" --setlocale) :string
  (category :int)
  (locale :string))

;; ---------------------------------------------------------------------------------------------------------

;; COLORS
(defconstant +NO_COLOR_ID+ -1)

(defvar +YELLOW1_ID+ 0)
(defvar +WALL_COLOR_PAIR+ nil)

(defvar +ALMOST_BLACK_ID+ 0)
(defvar +FLOOR_COLOR_PAIR+ nil)

(defvar *cur-available-color-id* 11)
(defvar *cur-available-color-pair-id* 1)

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

(defun init-base-colors ()
  (charms/ll:start-color)
  (charms/ll:use-default-colors)

  (setq +ALMOST_BLACK_ID+ (--init-color 0 40 40))
  (setq +FLOOR_COLOR_PAIR+ (--init-color-pair +ALMOST_BLACK_ID+ +ALMOST_BLACK_ID+))

  (setq +YELLOW1_ID+ (--init-color 467 420 239))
  (setq +WALL_COLOR_PAIR+ (--init-color-pair charms/ll:COLOR_BLACK +YELLOW1_ID+))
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

(defmacro with-loaded-audio (&rest body-in)
  `(progn
     (sdl2-mixer:init :mp3)
     (sdl2-mixer:open-audio 44100 :s16sys 2 2048)
     (sdl2-mixer:allocate-channels +AUDIO_CHANNEL_COUNT+)

     (setq +ATTACK_MP3+ (sdl2-mixer:load-wav (merge-pathnames +ATTACK_MP3_PATH_REL+ +BASE_DIR+)))
     (setq +HEAL_MP3+ (sdl2-mixer:load-wav (merge-pathnames +HEAL_MP3_PATH_REL+ +BASE_DIR+)))

     ,@body-in

     (sdl2-mixer:free-chunk +ATTACK_MP3+)
     (sdl2-mixer:free-chunk +HEAL_MP3+)
     (sdl2-mixer:close-audio)
     (sdl2-mixer:quit))
)

;; ---------------------------------------------------------------------------------------------------------

(defstruct team
  color-default
  color-hurting
  color-healing
  spawn-center
  spawn-radius
  count)
;; [<team>] or `nil` (if before initialization)
(defvar *teams* nil)
(defvar *player-team-id* 0)

(defun init-teams (config-obj-in)
  (setq *player-team-id* (getf config-obj-in :self-team))
  (unless *player-team-id*
    (setq *player-team-id* 0))

  (let ((config-teams (getf config-obj-in :teams)))
    (unless config-teams
      (error "No teams defined in ~A" +CONFIG_FILE_PATH+))

    (setq *teams* (make-array (length config-teams) :element-type '(or null team) :initial-element nil))

    (loop for cur-config-team in config-teams
          for i from 0 do
      (let ((config-color-triple (getf cur-config-team :color))
            (config-spawn-center (getf cur-config-team :spawn-center)))
        (multiple-value-bind (r-default g-default b-default)
            (color-255-to-1000 (getf config-color-triple :r)
                               (getf config-color-triple :g)
                               (getf config-color-triple :b))
          (multiple-value-bind (r-reddish g-reddish b-reddish)
              (color-reddish r-default g-default b-default)
            (multiple-value-bind (r-greenish g-greenish b-greenish)
                (color-greenish r-default g-default b-default)
              (let ((team-default-color-id (--init-color r-default g-default b-default))
                    (team-reddish-color-id (--init-color r-reddish g-reddish b-reddish))
                    (team-greenish-color-id (--init-color r-greenish g-greenish b-greenish)))
                (setf (aref *teams* i)
                      (make-team :color-default (--init-color-pair charms/ll:COLOR_BLACK team-default-color-id)
                                 :color-hurting (--init-color-pair charms/ll:COLOR_BLACK team-reddish-color-id)
                                 :color-healing (--init-color-pair charms/ll:COLOR_BLACK team-greenish-color-id)
                                 :spawn-center (cons (getf config-spawn-center :x)
                                                     (getf config-spawn-center :y))
                                 :spawn-radius (getf cur-config-team :spawn-radius)
                                 :count (getf cur-config-team :count))))))))))
)

(defun load-config ()
  (let ((config-obj (parse-data-file +CONFIG_FILE_PATH+)))
    (init-teams config-obj))
)

(defparameter +MAP_WIDTH+ 512)
(defparameter +MAP_HEIGHT+ 512)
(defparameter +MAP_SPAWN_RADIUS+ 10)
;; (defparameter +OTHERS_SPAWN_MAX_INIT_RADIUS+ 5)
(defparameter +OTHERS_SPAWN_MAX_TRY_RADIUS+ 10)
(defparameter +FLOOR_DEFAULT_CHAR_CODE+ (char-code #\Space))
(defparameter +WALL_DEFAULT_CHAR_CODE+ (char-code #\Space))
(defparameter +ENTITIES_TICK_DELTA_TIME+ (* 1 internal-time-units-per-second))
(defparameter +ENTITY_NORMAL_ATK_DMG+ 10)
(defparameter +ENTITY_NORMAL_HEAL_AMT+ 10)
(defparameter +ENTITY_MAX_HEALTH+ 100)
(defparameter +ENTITY_NO_DMG_CHAR_CODE+ (char-code #\Space))
(defparameter +ENTITY_LIGHT_DMG_CHAR_CODE+ (char-code #\-))
(defparameter +ENTITY_MEDIUM_DMG_CHAR_CODE+ (char-code #\O))
(defparameter +ENTITY_HEAVY_DMG_CHAR_CODE+ (char-code #\@))
(defparameter +ENTITY_REGEN_AMT_PER_TICK+ 2)
(defparameter +ENTITIES_STATE_UPDATE_DURA_TIME+ (* 2 internal-time-units-per-second))

(deftype entity-state ()
  `(member :neutral :hurting :healing))

(defstruct entity
  (id 0 :type (unsigned-byte 16))
  map-x
  map-y
  team-id
  (state :neutral :type entity-state)
  (health +ENTITY_MAX_HEALTH+) ;; 0 to `+ENTITY_MAX_HEALTH+`
  (prev-map-x -1)
  (prev-map-y -1)
  (prev-display-wall-p nil)
)

(defstruct game-state
  map-wall-data ;; 2d array of bits (1 -> wall, 0 -> no-wall)
  map-entity-data ;; 2d array of integers (entity ids) (0 -> no-entity, >= 1 -> entity)
  ;; these represent the top left corner of the map as the "camera"
  (cur-x 0)
  (cur-y 0)
  (moved-p nil)
  (redraw-p nil)
  (player-entity nil) ;; can be `nil`
  (entities (make-hash-table :test #'eql))
  (cur-entity-id 0 :type (unsigned-byte 16)) ;; starts at 1+ this value
)

;; ---------------------------------------------------------------------------------------------------------

(defun main ()
  (init-base-dir)
  ;; (print-to-log-file "~& .... ~A~%" +BASE_DIR+)

  (sdl2:make-this-thread-main
    #'(lambda ()
      (sdl2:with-init (:audio :timer)
        (with-loaded-audio
          (--setlocale 6 "")
          (charms:with-curses ()
            (charms/ll:curs-set 0)
            (charms:disable-echoing)
            #+windows
              (charms:enable-extra-keys charms:*standard-window*)
            (charms:enable-raw-input :interpret-control-characters t)
            (charms:enable-non-blocking-mode charms:*standard-window*)

            (init-base-colors)

            (handler-case
              (let* ((main-window charms:*standard-window*)
                     (main-window-ptr (charms::window-pointer main-window))
                     (get-next-char-fn #'(lambda ()
                                         (charms:get-char main-window :ignore-error t)))
                     (last-frame-time (get-internal-real-time))
                     (last-win-width 0)
                     (last-win-height 0)
                     (map-pad (charms/ll:newpad +MAP_WIDTH+ +MAP_HEIGHT+))
                     (game-state-instance (make-game-state :map-wall-data (generate-map-wall-data +MAP_WIDTH+ +MAP_HEIGHT+)
                                                           :map-entity-data (make-array (list +MAP_HEIGHT+ +MAP_WIDTH+)
                                                                                        :element-type '(unsigned-byte 16)
                                                                                        :initial-element 0)))
                     (first-frame-p t))
                (load-config)

                ;; populate `map-pad` according to game state
                (loop for x from 0 below +MAP_WIDTH+ do
                  (loop for y from 0 below +MAP_HEIGHT+ do
                    (if (zerop (sbit (game-state-map-wall-data game-state-instance) y x))
                      (progn
                        (charms/ll:wattrset map-pad +FLOOR_COLOR_PAIR+)
                        (charms/ll:mvwaddch map-pad y x +FLOOR_DEFAULT_CHAR_CODE+)
                        ;(charms/ll:wattroff map-pad +FLOOR_COLOR_PAIR+)
                        )
                      (progn
                        (charms/ll:wattrset map-pad +WALL_COLOR_PAIR+)
                        (charms/ll:mvwaddch map-pad y x +WALL_DEFAULT_CHAR_CODE+)
                        ;(charms/ll:wattroff map-pad +WALL_COLOR_PAIR+)
                        ))))

                (start-async-timer "entities tick"
                                   :delay-time +ENTITIES_TICK_DELTA_TIME+
                                   :callback-fn #'(lambda ()
                                                  (tick-all-entities map-pad game-state-instance))
                                   :repeat-p t)

                (sdl2:with-event-loop (:method :poll)
                  (:quit ()
                    t)
                  (:idle ()
                    (let* ((cur-time (get-internal-real-time))
                           (elapsed-time (- cur-time last-frame-time)))
                      (when (>= elapsed-time +REFRESH_DELTA_TIME+)
                        (setf last-frame-time cur-time)

                        (multiple-value-bind (cur-win-width cur-win-height)
                            #+windows
                              (win32-get-term-dimensions)
                            #-windows
                              (charms:window-dimensions main-window)
                          (let ((resized-p (or (/= cur-win-width last-win-width)
                                               (/= cur-win-height last-win-height)))
                                (viewport-width (1- cur-win-width))
                                (viewport-height (1- cur-win-height)))
                            (setf last-win-width cur-win-width
                                  last-win-height cur-win-height)
                            ;; reset `moved-p` + `redraw-p`
                            (setf (game-state-moved-p game-state-instance) nil
                                  (game-state-redraw-p game-state-instance) nil)
                            (run-or-update-async-timers)

                            ;; drain queued input
                            (loop for cur-char = (funcall get-next-char-fn)
                                  while cur-char do
                                    (handle-input-chars cur-char get-next-char-fn game-state-instance
                                                        ;; (1- (- +MAP_WIDTH+ viewport-width))
                                                        ;; (1- (- +MAP_HEIGHT+ viewport-height))
                                                        map-pad))
                            ;; (let ((c (charms/ll:wgetch main-window-ptr)))
                            ;;   (unless (= -1 c)
                            ;;     (print-to-log-file "~& >> ~A~%" c)))

                            (let ((player (game-state-player-entity game-state-instance)))
                              (when (and player
                                         (or first-frame-p resized-p (game-state-moved-p game-state-instance)))
                                (setf (game-state-cur-x game-state-instance) (clamp (- (entity-map-x player) (ash viewport-width -1))
                                                                               0
                                                                               (1- (- +MAP_WIDTH+ viewport-width)))
                                      (game-state-cur-y game-state-instance) (clamp (- (entity-map-y player) (ash viewport-height -1))
                                                                               0
                                                                               (1- (- +MAP_HEIGHT+ viewport-height))))))

                            (when resized-p
                              ;(charms:clear-window main-window)
                              #+windows
                                (charms/ll:resize-term cur-win-height cur-win-width)
                              (charms/ll:wclear main-window-ptr)
                              (charms/ll:clearok main-window-ptr 1)
                              (charms/ll:wnoutrefresh main-window-ptr))

                            ;; do main rendering
                            (let ((cam-map-x (game-state-cur-x game-state-instance))
                                  (cam-map-y (game-state-cur-y game-state-instance)))
                              (when (or first-frame-p
                                        (game-state-moved-p game-state-instance)
                                        resized-p)
                                ;; (print-to-log-file "~&~A <> ~A~%" viewport-width viewport-height)
                                (when first-frame-p
                                  (setf first-frame-p nil)
                                  (on-first-frame map-pad game-state-instance viewport-width viewport-height))
                                ;; redraw entire pad
                                (charms/ll:pnoutrefresh map-pad
                                                        cam-map-y cam-map-x
                                                        0 0
                                                        viewport-height viewport-width)
                                (setf (game-state-redraw-p game-state-instance)
                                      t))
                              (when (game-state-redraw-p game-state-instance)
                                (charms/ll:doupdate))))))
                      (sdl2:delay 1)))))
              (error (error-in)
                (print-to-log-file "~%~A~%" error-in)
                #+sbcl
                  (print-to-log-file "~%~A~%" (with-output-to-string (strm-out)
                                                (sb-debug:backtrace 100 strm-out))))))))))
)

(declaim (inline in-map-bounds-p))
(defun in-map-bounds-p (map-x-in map-y-in)
  (declare (type fixnum map-x-in map-y-in)
           (optimize (speed 3) (safety 0)))
  (and (<= 0 map-x-in (1- +MAP_WIDTH+))
       (<= 0 map-y-in (1- +MAP_HEIGHT+)))
)

(defun try-play-sound (sound-in)
  (when (< (sdl2-mixer:playing -1) +AUDIO_CHANNEL_COUNT+)
    ;; (ignore-errors)
    (sdl2-mixer:play-channel -1 sound-in +NO_LOOP_AUDIO+))
)

(deftype action-type ()
  `(member :move-cam-up :move-cam-down :move-cam-left :move-cam-right
           :move-player-up :move-player-down :move-player-left :move-player-right
           :attack-up :attack-down :attack-left :attack-right
           :heal-up :heal-down :heal-left :heal-right
           :exit))

;; returns an action-type or `nil`
(declaim (ftype (function ((or null character) (function () (or null character)))
                  (or null action-type))
                interpret-chars-input))
(defun interpret-chars-input (char-in get-next-char-fn)
  (case char-in
    (#\w
      :move-player-up)
    (#\s
      :move-player-down)
    (#\a
      :move-player-left)
    (#\d
      :move-player-right)
    (#\i
      :attack-up)
    (#\k
      :attack-down)
    (#\j
      :attack-left)
    (#\l
      :attack-right)
    ;; (#.+PDC_ALT_LOW_W_CHAR+
    ;;   :heal-up)
    ;; (#.+PDC_ALT_LOW_S_CHAR+
    ;;   :heal-down)
    ;; (#.+PDC_ALT_LOW_A_CHAR+
    ;;   :heal-left)
    ;; (#.+PDC_ALT_LOW_D_CHAR+
    ;;   :heal-right)
    (#\I
      :heal-up)
    (#\K
      :heal-down)
    (#\J
      :heal-left)
    (#\L
      :heal-right)
    (#\Esc
      (let ((next-char-in (funcall get-next-char-fn)))
        (case next-char-in
          ;; (#\w
          ;;   :heal-up)
          ;; (#\s
          ;;   :heal-down)
          ;; (#\a
          ;;   :heal-left)
          ;; (#\d
          ;;   :heal-right)
          (t
            (unless next-char-in;(and next-char-in (char= #\[ next-char-in))
              :exit))))))
)

;; `get-next-char-fn` is a zero arg function that returns the next character in the input stream or `nil` if it has ended
(defun handle-input-chars (first-input-char-in get-next-char-fn game-state-in
                           ;; max-cam-map-x max-cam-map-y
                           map-pad-in)
  (case (interpret-chars-input first-input-char-in get-next-char-fn)
    (:exit
      (sdl2:push-event :quit))
    (:move-player-up
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when (and player-entity
                   (move-entity game-state-in map-pad-in player-entity
                                (entity-map-x player-entity) (1- (entity-map-y player-entity))))
          (setf (game-state-moved-p game-state-in)
                t))))
    (:move-player-down
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when (and player-entity
                   (move-entity game-state-in map-pad-in player-entity
                                (entity-map-x player-entity) (1+ (entity-map-y player-entity))))
          (setf (game-state-moved-p game-state-in)
                t))))
    (:move-player-left
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when (and player-entity
                   (move-entity game-state-in map-pad-in player-entity
                                (1- (entity-map-x player-entity))  (entity-map-y player-entity)))
          (setf (game-state-moved-p game-state-in)
                t))))
    (:move-player-right
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when (and player-entity
                   (move-entity game-state-in map-pad-in player-entity
                                (1+ (entity-map-x player-entity)) (entity-map-y player-entity)))
          (setf (game-state-moved-p game-state-in)
                t))))
    (:attack-up
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (attack-entity game-state-in map-pad-in player-entity
                         :up))))
    (:attack-down
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (attack-entity game-state-in map-pad-in player-entity
                         :down))))
    (:attack-left
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (attack-entity game-state-in map-pad-in player-entity
                         :left))))
    (:attack-right
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (attack-entity game-state-in map-pad-in player-entity
                         :right))))
    (:heal-up
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (heal-entity game-state-in map-pad-in player-entity
                       :up))))
    (:heal-down
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (heal-entity game-state-in map-pad-in player-entity
                       :down))))
    (:heal-left
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (heal-entity game-state-in map-pad-in player-entity
                       :left))))
    (:heal-right
      (let ((player-entity (game-state-player-entity game-state-in)))
        (when player-entity
          (heal-entity game-state-in map-pad-in player-entity
                       :right)))))
)

(defun get-display-char-code-entity (entity-in)
  (let ((cur-health (entity-health entity-in)))
    (cond
      ((= cur-health +ENTITY_MAX_HEALTH+)
        +ENTITY_NO_DMG_CHAR_CODE+)
      ((>= cur-health 67)
        +ENTITY_LIGHT_DMG_CHAR_CODE+)
      ((>= cur-health 33)
        +ENTITY_MEDIUM_DMG_CHAR_CODE+)
      (t
        +ENTITY_HEAVY_DMG_CHAR_CODE+)))
)

;; updates `map-pad-in` and `game-state-in`
(defun set-map-cell (map-pad-in game-state-in
                     map-x map-y wall-p-bit)
  (setf (sbit (game-state-map-wall-data game-state-in)
              map-y map-x)
        wall-p-bit)

  (if (zerop wall-p-bit)
    (progn
      (charms/ll:wattrset map-pad-in +FLOOR_COLOR_PAIR+)
      (charms/ll:mvwaddch map-pad-in map-y map-x +FLOOR_DEFAULT_CHAR_CODE+)
      ;(charms/ll:wattroff map-pad-in +FLOOR_COLOR_PAIR+)
      )
    (progn
      (charms/ll:wattrset map-pad-in +WALL_COLOR_PAIR+)
      (charms/ll:mvwaddch map-pad-in map-y map-x +WALL_DEFAULT_CHAR_CODE+)
      ;(charms/ll:wattroff map-pad-in +WALL_COLOR_PAIR+)
      ))

  (mark-pad-dirty game-state-in map-pad-in map-x map-y)
)

(defun get-active-color-pair-entity (entity-in)
  (let ((entity-team (aref *teams* (entity-team-id entity-in))))
    (ecase (entity-state entity-in)
      (:neutral
        (team-color-default entity-team))
      (:hurting
        (team-color-hurting entity-team))
      (:healing
        (team-color-healing entity-team))))
)

;; should be called whenever `entity-in` moves on `map-pad-in`
(defun visual-move-entity (game-state-in map-pad-in entity-in)
  ;; erase `entity-in` at prev map cells
  (let ((prev-map-x (entity-prev-map-x entity-in))
        (prev-map-y (entity-prev-map-y entity-in))
        ;; so on Alacritty (and other GPU optimized terminals), swapping 2 different characters between lines causes screen tearing
        ;; so we can mitigate that by leaving a "trail" of characters to only change 1 character per line jump
        ;;   perhaps in the future this could be more properly addressed via an off-screen anchor grid or smt
        (entity-in-char-code (get-display-char-code-entity entity-in)))
    (unless (or (< prev-map-x 0) (>= prev-map-x +MAP_WIDTH+)
                (< prev-map-y 0) (>= prev-map-y +MAP_HEIGHT+))
      (if (entity-prev-display-wall-p entity-in)
        (progn
          (charms/ll:wattrset map-pad-in +WALL_COLOR_PAIR+)
          (charms/ll:mvwaddch map-pad-in prev-map-y prev-map-x entity-in-char-code)
          ;(charms/ll:wattroff map-pad-in +WALL_COLOR_PAIR+)
          )
        (progn
          (charms/ll:wattrset map-pad-in +FLOOR_COLOR_PAIR+)
          (charms/ll:mvwaddch map-pad-in prev-map-y prev-map-x entity-in-char-code)
          ;(charms/ll:wattroff map-pad-in +FLOOR_COLOR_PAIR+)
          ))
      (mark-pad-dirty game-state-in map-pad-in prev-map-x prev-map-y)))

  (let ((cur-map-x (entity-map-x entity-in))
        (cur-map-y (entity-map-y entity-in)))
    ;; update other wall display information for `entity-in`
    (setf (entity-prev-display-wall-p entity-in)
          (= 1 (sbit (game-state-map-wall-data game-state-in)
                     cur-map-y cur-map-x)))

    ;; draw `entity-in` at new char cell
    (visual-update-entity game-state-in map-pad-in entity-in))
)

(defun visual-update-entity (game-state-in map-pad-in entity-in)
  (let ((cur-map-x (entity-map-x entity-in))
        (cur-map-y (entity-map-y entity-in))
        (cur-color-pair (get-active-color-pair-entity entity-in)))
    (if (zerop (entity-health entity-in))
      ;; dead: clear the spot
      (progn
        (charms/ll:wattrset map-pad-in +FLOOR_COLOR_PAIR+)
        (charms/ll:mvwaddch map-pad-in cur-map-y cur-map-x +FLOOR_DEFAULT_CHAR_CODE+)
        ;(charms/ll:wattroff map-pad-in +FLOOR_COLOR_PAIR+)
        )
      ;; not dead: maybe update the display char
      (progn
        (when cur-color-pair
          (charms/ll:wattrset map-pad-in cur-color-pair))
        (charms/ll:mvwaddch map-pad-in cur-map-y cur-map-x (get-display-char-code-entity entity-in))
        ;(when cur-color-pair
        ;  (charms/ll:wattroff map-pad-in cur-color-pair))
        ))
    (mark-pad-dirty game-state-in map-pad-in cur-map-x cur-map-y))
)

(defun mark-pad-dirty (game-state-in pad-in pad-x pad-y)
  (let ((dirty-screen-x (- pad-x (game-state-cur-x game-state-in)))
        (dirty-screen-y (- pad-y (game-state-cur-y game-state-in))))
    (charms/ll:pnoutrefresh pad-in
                            pad-y pad-x
                            dirty-screen-y dirty-screen-x
                            dirty-screen-y dirty-screen-x)
    (setf (game-state-redraw-p game-state-in)
          t))
)

;; returns a 2d bit array
(defun generate-map-wall-data (width-in height-in)
  (let ((ret-arr (make-array (list height-in width-in)
                             :element-type 'bit
                             :initial-element 0)))
    (loop for x from 0 below width-in do
      (loop for y from 0 below height-in do
        (when (zerop (random (1+ x)))
          (setf (sbit ret-arr y x)
                1))))
    ret-arr)
)

;; --------------------------------------------------------------------------------------------------------------------

(defun on-first-frame (map-pad-in game-state-in
                       viewport-width-in viewport-height-in)
  (let ((player-spawn-map-x (+ (game-state-cur-x game-state-in) (ash viewport-width-in -1)))
        (player-spawn-map-y (+ (game-state-cur-y game-state-in) (ash viewport-height-in -1))))

    (clear-spawn-area map-pad-in game-state-in player-spawn-map-x player-spawn-map-y)

    (spawn-player map-pad-in game-state-in player-spawn-map-x player-spawn-map-y
                  *player-team-id*)

    ;; spawn NPCs
    (loop for cur-team across *teams*
          for i from 0 do
      (let* ((cur-spawn-radius (team-spawn-radius cur-team))
             (cur-spawn-center (team-spawn-center cur-team))
             (cur-spawn-center-x (car cur-spawn-center))
             (cur-spawn-center-y (cdr cur-spawn-center)))
        (dotimes (j (team-count cur-team))
          (let ((entity-spawn-map-x (+ cur-spawn-center-x (- (random (1+ (* 2 cur-spawn-radius)))
                                                          cur-spawn-radius)))
                (entity-spawn-map-y (+ cur-spawn-center-y (- (random (1+ (* 2 cur-spawn-radius)))
                                                          cur-spawn-radius))))
            (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
                (get-next-available-pos game-state-in entity-spawn-map-x entity-spawn-map-y +OTHERS_SPAWN_MAX_TRY_RADIUS+)
              (when cur-spawn-map-x
                (spawn-entity map-pad-in game-state-in
                              cur-spawn-map-x
                              cur-spawn-map-y
                              i))))))))
)

;; creates a new entity and renders it on `map-pad-in` at `map-x-in` `map-y-in` with `team-id-in`
;; returns the created entity instance
;;   modifies `game-state-in` as a side effect
(defun spawn-entity (map-pad-in game-state-in
                     map-x-in map-y-in
                     team-id-in)
  (incf (game-state-cur-entity-id game-state-in))
  (let* ((cur-entity-id (game-state-cur-entity-id game-state-in))
         (ret-entity (make-entity :id cur-entity-id
                                  :map-x map-x-in :map-y map-y-in
                                  :team-id team-id-in)))
    (setf (gethash cur-entity-id
                   (game-state-entities game-state-in))
          ret-entity)
    (setf (aref (game-state-map-entity-data game-state-in) map-y-in map-x-in)
          cur-entity-id)
    (visual-move-entity game-state-in map-pad-in ret-entity)
    ret-entity)
)

;; attempts to move `entity-in` to `new-map-x` `new-map-y`
;; returns non-`nil` if successfully moved `entity-in`
;;         or `nil` if `entity-in` remains at the same place due to cancelled movement
(defun move-entity (game-state-in map-pad-in
                     entity-in
                    new-map-x new-map-y)
  (unless (or (< new-map-x 0) (>= new-map-x +MAP_WIDTH+)
              (< new-map-y 0) (>= new-map-y +MAP_HEIGHT+)
              (= 1 (sbit (game-state-map-wall-data game-state-in)
                         new-map-y new-map-x))
              (/= 0 (aref (game-state-map-entity-data game-state-in)
                           new-map-y new-map-x)))
    (setf (entity-prev-map-x entity-in) (entity-map-x entity-in)
          (entity-prev-map-y entity-in) (entity-map-y entity-in)
          (aref (game-state-map-entity-data game-state-in) new-map-y new-map-x)
            (entity-id entity-in)
          (aref (game-state-map-entity-data game-state-in) (entity-map-y entity-in) (entity-map-x entity-in))
            0
          (entity-map-x entity-in) new-map-x
          (entity-map-y entity-in) new-map-y)


    (visual-move-entity game-state-in map-pad-in entity-in)

    t)
)

(defun maybe-remove-dead-entity (game-state-in entity-in)
  (let ((cur-health (entity-health entity-in)))
    (when (zerop cur-health)
      (setf (aref (game-state-map-entity-data game-state-in) (entity-map-y entity-in) (entity-map-x entity-in))
            0)
      (remhash (entity-id entity-in)
               (game-state-entities game-state-in))
      (when (eq entity-in (game-state-player-entity game-state-in))
        (setf (game-state-player-entity game-state-in)
              nil))))
)

(defun get-entity-id-in-direction (game-state-in direction-in src-map-x src-map-y)
  (declare (type direction direction-in))
  (let ((target-map-x src-map-x)
        (target-map-y src-map-y))
    (ecase direction-in
      (:up (decf target-map-y))
      (:down (incf target-map-y))
      (:left (decf target-map-x))
      (:right (incf target-map-x)))
    (if (in-map-bounds-p target-map-x target-map-y)
      (aref (game-state-map-entity-data game-state-in)
            target-map-y target-map-x)
      0))
)

(defun update-state-entity (game-state-in map-pad-in entity-in entity-state-in)
  (declare (type entity-state entity-state-in))
  ;; if `entity-in` receives another entity-state update:
  ;;   overwrite the current reset-state timer task (we don't want it to reset it >1 times)
  (start-async-timer (concatenate 'string (princ-to-string (entity-id entity-in))
                                          "-reset-state")
                     :delay-time +ENTITIES_STATE_UPDATE_DURA_TIME+
                     :callback-fn #'(lambda ()
                                    (setf (entity-state entity-in)
                                          :neutral)
                                    (visual-update-entity game-state-in map-pad-in entity-in)))
  (setf (entity-state entity-in)
        entity-state-in)
  (visual-update-entity game-state-in map-pad-in entity-in)
)

;; TODO: maybe add  "shield" that can be activated to reduce dmg in the direction of previous movement 

;; deals `+ENTITY_NORMAL_ATK_DMG+` to whatever entity is in `direction-in` relative to `entity-in`
;; returns the attacked entity, or `nil`
;;   also updates `game-state-in` according to if the attack damaged or killed an entity
(defun attack-entity (game-state-in map-pad-in entity-in direction-in)
  (declare (type direction direction-in))
  (let ((target-entity-id 0)
        (src-map-x (entity-map-x entity-in))
        (src-map-y (entity-map-y entity-in)))
    (setq target-entity-id (get-entity-id-in-direction game-state-in direction-in src-map-x src-map-y))
    (unless (zerop target-entity-id)
      (let ((target-entity (gethash target-entity-id
                                    (game-state-entities game-state-in))))
        (decf (entity-health target-entity)
              +ENTITY_NORMAL_ATK_DMG+)
        (when (< (entity-health target-entity) 0)
          (setf (entity-health target-entity)
                0))
        (try-play-sound +ATTACK_MP3+)
        (update-state-entity game-state-in map-pad-in target-entity :hurting)
        (maybe-remove-dead-entity game-state-in target-entity)
        target-entity)))
)

;; heals `+ENTITY_NORMAL_HEAL_AMT+` to whatever entity is in `direction-in` relative to `entity-in`
;; damages `entity-in` if successfully healed
;; returns the healed entity, or `nil`
;;   also updates `game-state-in` according to if the heal succeeded
(defun heal-entity (game-state-in map-pad-in entity-in direction-in)
  (declare (type direction direction-in))
  (let ((target-entity-id 0)
        (src-map-x (entity-map-x entity-in))
        (src-map-y (entity-map-y entity-in)))
    (setq target-entity-id (get-entity-id-in-direction game-state-in direction-in src-map-x src-map-y))
    (unless (zerop target-entity-id)
      (let* ((target-entity (gethash target-entity-id
                                     (game-state-entities game-state-in)))
             (og-target-health (entity-health target-entity)))
        (incf (entity-health target-entity)
              +ENTITY_NORMAL_HEAL_AMT+)
        (when (> (entity-health target-entity) +ENTITY_MAX_HEALTH+)
          (setf (entity-health target-entity)
                +ENTITY_MAX_HEALTH+))
        ;; damage `entity-in` for the amt healed
        (let ((healed-amt (- (entity-health target-entity) og-target-health)))
          (unless (zerop healed-amt)
            (decf (entity-health entity-in)
                  healed-amt)
            (visual-update-entity game-state-in map-pad-in entity-in)
            (maybe-remove-dead-entity game-state-in entity-in)))
        (try-play-sound +HEAL_MP3+)
        (update-state-entity game-state-in map-pad-in target-entity :healing)
        target-entity)))
)

(defun spawn-player (map-pad-in game-state-in
                     map-x-in map-y-in
                     team-id-in)
  (setf (game-state-player-entity game-state-in)
        (spawn-entity map-pad-in game-state-in
                      map-x-in
                      map-y-in
                      team-id-in))
)

(defun clear-spawn-area (map-pad-in game-state-in
                         map-x-in map-y-in)
  (let ((start-x (max 0 (- map-x-in +MAP_SPAWN_RADIUS+)))
        (start-y (max 0 (- map-y-in +MAP_SPAWN_RADIUS+)))
        (end-x-exc (+ map-x-in +MAP_SPAWN_RADIUS+))
        (end-y-exc (+ map-y-in +MAP_SPAWN_RADIUS+)))
    (loop for x from start-x below end-x-exc do
      (loop for y from start-y below end-y-exc do
        (set-map-cell map-pad-in game-state-in
                      x y 0))))
)

;; returns valid map-x and map-y
;;         or `nil` if none are found
;; `max-layers-in` must be >= 1
(defun get-next-available-pos (game-state-in map-x-in map-y-in max-layers-in)
  (let ((ret-map-x map-x-in)
        (ret-map-y map-y-in)
        (map-wall-data (game-state-map-wall-data game-state-in)))
    ;; only attempt searching if the original `map-x-in` and `map-y-in` are not valid
    (unless (zerop (sbit map-wall-data ret-map-y ret-map-x))
      ;; square search out 1 layer at a time
      ;;   return first valid position
      (loop named search-loop
            for layer-i from 1 below max-layers-in do
        (let ((start-x   (clamp (- map-x-in layer-i) 0 (1- +MAP_WIDTH+)))
              (end-x-inc (clamp (+ map-x-in layer-i) 0 (1- +MAP_WIDTH+)))
              (start-y   (clamp (- map-y-in layer-i) 0 (1- +MAP_HEIGHT+)))
              (end-y-inc (clamp (+ map-y-in layer-i) 0 (1- +MAP_HEIGHT+))))
          ;; top + bottom edges
          (loop for x from start-x to end-x-inc do
            (when (zerop (sbit map-wall-data start-y x))
              (setq ret-map-x x
                    ret-map-y start-y)
              (return-from search-loop))
            (when (zerop (sbit map-wall-data end-y-inc x))
              (setq ret-map-x x
                    ret-map-y end-y-inc)
              (return-from search-loop)))
          ;; left + right edges (excluding corners)
          (loop for y from (1+ start-y) below end-y-inc do
            (when (zerop (sbit map-wall-data y start-x))
              (setq ret-map-x start-x
                    ret-map-y y)
              (return-from search-loop))
            (when (zerop (sbit map-wall-data y end-x-inc))
              (setq ret-map-x end-x-inc
                    ret-map-y y)
              (return-from search-loop))))
        finally
          (progn
            (setq ret-map-x nil
                  ret-map-y nil)
            (return-from search-loop))))
    (values ret-map-x ret-map-y))
)

;; ------------------------------------------------------------------------------------------------------------
;; ENTITY BEHAVIORS
;; ------------------------------------------------------------------------------------------------------------

(defun tick-all-entities (map-pad-in game-state-in)
  (regen-all-entities game-state-in map-pad-in)

  ;; stupid move algo
  (let* ((player-entity (game-state-player-entity game-state-in))
         (player-id (and player-entity (entity-id player-entity))))
    (do-hash-table (cur-entity-id cur-entity (game-state-entities game-state-in))
      (when (or (null player-id)
                (/= player-id cur-entity-id))
        (or ;; try acting on adjacent entities first
            (let ((adjacent-data (get-adjacent-entities game-state-in (entity-map-x cur-entity) (entity-map-y cur-entity))))
              (or (attack-adjacent-enemies game-state-in map-pad-in cur-entity adjacent-data)
                  (heal-adjacent-allies game-state-in map-pad-in cur-entity adjacent-data)))
            ;; try moving towards nearby entities
            (move-to-near-entities game-state-in map-pad-in cur-entity
                                   (get-near-entities game-state-in (entity-map-x cur-entity) (entity-map-y cur-entity)))
            ;; fallback to moving in a random direction when no entities nearby
            (move-randomly game-state-in map-pad-in cur-entity)))))
)

;; returns a list of `(cons <entity-id> <direction-from-entity-*-in>)`
;; in the 4 cardinal directions from `entity-x-in` `entity-y-in`
(defun get-adjacent-entities (game-state-in entity-x-in entity-y-in)
  (let ((map-entity-data (game-state-map-entity-data game-state-in))
        (ret-data '()))
    (when (> entity-y-in 0)
      (let ((up-entity-id (aref map-entity-data (1- entity-y-in) entity-x-in)))
        (unless (zerop up-entity-id)
          (push (cons up-entity-id
                      :up)
                ret-data))))
    (when (> entity-x-in 0)
      (let ((left-entity-id (aref map-entity-data entity-y-in (1- entity-x-in))))
        (unless (zerop left-entity-id)
          (push (cons left-entity-id
                      :left)
                ret-data))))
    (when (< entity-y-in (1- +MAP_HEIGHT+))
      (let ((down-entity-id (aref map-entity-data (1+ entity-y-in) entity-x-in)))
        (unless (zerop down-entity-id)
          (push (cons down-entity-id
                      :down)
                ret-data))))
    (when (< entity-x-in (1- +MAP_WIDTH+))
      (let ((right-entity-id (aref map-entity-data entity-y-in (1+ entity-x-in))))
        (unless (zerop right-entity-id)
          (push (cons right-entity-id
                      :right)
                ret-data))))
    ret-data)
)

;; returns a list of `(list <entity-id> <x> <y>)`
;; in a 7x7 square centered on `entity-x-in` `entity-y-in`
(defun get-near-entities (game-state-in entity-x-in entity-y-in)
  (let* ((map-entity-data (game-state-map-entity-data game-state-in))
         (start-x (max 0 (- entity-x-in 3)))
         (start-y (max 0 (- entity-y-in 3)))
         (end-x-exc (min +MAP_WIDTH+ (+ start-x 7)))
         (end-y-exc (min +MAP_HEIGHT+ (+ start-y 7)))
         (ret-data '()))
    (loop for cur-y from start-y below end-y-exc do
      (loop for cur-x from start-x below end-x-exc do
        (let ((cur-entity-id (aref map-entity-data cur-y cur-x)))
          (unless (or (zerop cur-entity-id)
                      (and (= cur-x entity-x-in)
                           (= cur-y entity-y-in)))
            (push (list cur-entity-id cur-x cur-y)
                  ret-data)))))
    ret-data)
)

;; ;; returns new instance of filtered `near-data-in`
;; ;; `near-data-in` is a list of `(list <entity-id> <x> <y>)`
;; (defun filter-near-allies (game-state-in near-data-in entity-in)
;;   (let ((team-id-in (entity-team-id entity-in))
;;         (entities-in (game-state-entities game-state-in)))
;;     (loop for cur-data in near-data-in
;;           when (= team-id-in
;;                   (entity-team-id (gethash (car cur-data) entities-in)))
;;           collect cur-data))
;; )

;; ;; returns new instance of filtered `near-data-in`
;; ;; `near-data-in` is a list of `(list <entity-id> <x> <y>)`
;; (defun filter-near-enemies (game-state-in near-data-in entity-in)
;;   (let ((team-id-in (entity-team-id entity-in))
;;         (entities-in (game-state-entities game-state-in)))
;;     (loop for cur-data in near-data-in
;;           when (/= team-id-in
;;                    (entity-team-id (gethash (car cur-data) entities-in)))
;;           collect cur-data))
;; )

;; attacks an enemy entity from `adjacent-data-in` if one was present
;; returns `nil` if no entity was found for this step
;;      or a direction that was found
;; `adjacent-data-in` is a list of `(cons <entity-id> <direction-from-entity-in)`
(defun attack-adjacent-enemies (game-state-in map-pad-in entity-in adjacent-data-in)
  (let ((entities-in (game-state-entities game-state-in))
        (team-id-in (entity-team-id entity-in)))
    (dolist (cur-data adjacent-data-in)
      ;; attack + break loop on the first non-allied adjacent entity
      (when (/= team-id-in
                (entity-team-id (gethash (car cur-data) entities-in)))
        (attack-entity game-state-in map-pad-in entity-in
                       (cdr cur-data))
        (return (cdr cur-data)))))
)

;; heals an ally entity from `adjacent-data-in` if one was present
;; returns `nil` if no entity was found for this step
;;      or a direction that was found
;; `adjacent-data-in` is a list of `(cons <entity-id> <direction-from-entity-in)`
(defun heal-adjacent-allies (game-state-in map-pad-in entity-in adjacent-data-in)
  (let ((entities-in (game-state-entities game-state-in))
        (team-id-in (entity-team-id entity-in)))
    (dolist (cur-data adjacent-data-in)
      ;; attack + break loop on the first damaged allied adjacent entity
      (let ((cur-entity (gethash (car cur-data) entities-in)))
        (when (and (= team-id-in
                      (entity-team-id cur-entity))
                   (< (entity-health cur-entity) +ENTITY_MAX_HEALTH+))
          (heal-entity game-state-in map-pad-in entity-in
                       (cdr cur-data))
          (return (cdr cur-data))))))
)

;; moves an entity towards an entity in `near-data-in`
;; returns `nil` if no entity was found for this step
;;      or `t` if successful
;; `near-data-in` is a list of `(list <entity-id> <x> <y>)`
(defun move-to-near-entities (game-state-in map-pad-in entity-in near-data-in)
  (let* ((entities-in (game-state-entities game-state-in))
         (team-id-in (entity-team-id entity-in))
         ;; transforms `near-data-in` to `(list <entity> <x> <y>)`
         ;; and filters out all allies at full health
         (near-entities-filtered (loop for cur-data in near-data-in
                                       for cur-entity = (gethash (car cur-data) entities-in)
                                       when (and cur-entity
                                                 (or (/= team-id-in (entity-team-id cur-entity))
                                                     (< (entity-health cur-entity) +ENTITY_MAX_HEALTH+)))
                                       collect cur-entity))
         (x-in (entity-map-x entity-in))
         (y-in (entity-map-y entity-in)))
    (when (zerop (length near-entities-filtered))
      (return-from move-to-near-entities nil))

    (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
        (let ((map-wall-data (game-state-map-wall-data game-state-in))
              (map-entity-data (game-state-map-entity-data game-state-in))
              (near-poses (make-array (* 2 (length near-entities-filtered))
                                      :element-type 'fixnum))
              (+LOOK_RANGE+ 7)
              (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
          ;; populate `near-poses` from `near-entities-filtered`
          (loop for cur-entity in near-entities-filtered
                for i from 0 by 2 do
            (setf (aref near-poses i)      (entity-map-x cur-entity)
                  (aref near-poses (1+ i)) (entity-map-y cur-entity)))
          ;; pathfind to the nearest entity
          (run-bfs-pathfind map-wall-data map-entity-data
                            nil
                            x-in y-in
                            near-poses))
      ;; return based on the output of the pathfind
      (when pathfind-reachable-p
        (ecase pathfind-next-direction
          (:up    (move-entity game-state-in map-pad-in entity-in
                               x-in (1- y-in)))
          (:down  (move-entity game-state-in map-pad-in entity-in
                               x-in (1+ y-in)))
          (:left  (move-entity game-state-in map-pad-in entity-in
                               (1- x-in) y-in))
          (:right (move-entity game-state-in map-pad-in entity-in
                               (1+ x-in) y-in)))
        (return-from move-to-near-entities t)))
    ;; return `nil` otherwise
    nil)
)

;; always returns `t`
(defun move-randomly (game-state-in map-pad-in entity-in)
  (case (random 4)
    (0
      (move-entity game-state-in map-pad-in entity-in
                   (1+ (entity-map-x entity-in)) (entity-map-y entity-in)))
    (1
      (move-entity game-state-in map-pad-in entity-in
                   (1- (entity-map-x entity-in)) (entity-map-y entity-in)))
    (2
      (move-entity game-state-in map-pad-in entity-in
                   (entity-map-x entity-in) (1+ (entity-map-y entity-in))))
    (3
      (move-entity game-state-in map-pad-in entity-in
                   (entity-map-x entity-in) (1- (entity-map-y entity-in)))))
)

(defun regen-all-entities (game-state-in map-pad-in)
  (do-hash-table (cur-entity-id cur-entity (game-state-entities game-state-in))
    (declare (ignore cur-entity-id))
    (when (< (entity-health cur-entity) +ENTITY_MAX_HEALTH+)
      (incf (entity-health cur-entity)
            +ENTITY_REGEN_AMT_PER_TICK+)
      (when (> (entity-health cur-entity) +ENTITY_MAX_HEALTH+)
        (setf (entity-health cur-entity)
              +ENTITY_MAX_HEALTH+)))
    (visual-update-entity game-state-in map-pad-in cur-entity))
)
