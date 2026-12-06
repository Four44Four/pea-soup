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

(defparameter +DEATH_MP3_PATH_REL+ "resources/death.mp3")
(defparameter +DEATH_MP3+ nil)

(defmacro with-loaded-audio (&rest body-in)
  `(progn
     (sdl2-mixer:init :mp3)
     (sdl2-mixer:open-audio 44100 :s16sys 2 2048)
     (sdl2-mixer:allocate-channels +AUDIO_CHANNEL_COUNT+)

     (setq +ATTACK_MP3+ (sdl2-mixer:load-wav (merge-pathnames +ATTACK_MP3_PATH_REL+ +BASE_DIR+)))
     (setq +HEAL_MP3+ (sdl2-mixer:load-wav (merge-pathnames +HEAL_MP3_PATH_REL+ +BASE_DIR+)))
     (setq +DEATH_MP3+ (sdl2-mixer:load-wav (merge-pathnames +DEATH_MP3_PATH_REL+ +BASE_DIR+)))

     ,@body-in

     (sdl2-mixer:free-chunk +ATTACK_MP3+)
     (sdl2-mixer:free-chunk +HEAL_MP3+)
     (sdl2-mixer:free-chunk +DEATH_MP3+)
     (sdl2-mixer:close-audio)
     (sdl2-mixer:quit))
)

;; ---------------------------------------------------------------------------------------------------------

(defparameter +DEFAULT_TEAM_LOW_HEALTH_THRES+ 33)
(defparameter +DEFAULT_NPC_HEAL_MIN_DIFF+ 20)
(defparameter +DEFAULT_NPC_AGGRESSION_BALANCE+ nil)

(defstruct team
  color-default
  color-hurting
  color-healing
  spawn-center
  spawn-radius
  low-health-thres
  heal-min-diff
  aggression-balance
  self-preserve-chance
  wander-override-chance
  count)
;; [<team>] or `nil` (if before initialization)
(defvar *teams* nil)
(defvar *player-team-id* 0)
(defvar *tick-seconds-delay* 1.0d0)

(defvar *player-spawn-p* nil)
(defvar *player-spawn-center* nil)

(defvar *npc-behavior-random-seed* nil)

(defvar +CONFIG_VERSION+ 5)

;; returns `(values :config-ver-mismatch <mismatch-string>)` if the `:config-version` from `config-obj-in` does not match `+CONFIG_VERSION+`
;;      or `(values :missing-required-key <missing-key-string>)` if a required key is missing
;;      or `(values :misc-error <error-message-string>)` if some other error occurs while loading config-file
;;      or `(values t "")` otherwise
(defun init-teams (config-obj-in)
  (handler-case (progn
    (let ((config-version-in (getf config-obj-in :config-version)))
      (unless config-version-in
        (return-from init-teams (values :missing-required-key "Missing `:config-version` in config file")))
      (when (/= config-version-in +CONFIG_VERSION+)
        (return-from init-teams (values :config-ver-mismatch
                                        (format nil "Required config version is `~A`, found config version `~A` in file (read documentation on changes)"
                                                    +CONFIG_VERSION+ config-version-in)))))

    (setq *player-spawn-p* (getf config-obj-in :has-player))

    (setq *player-team-id* (getf config-obj-in :player-team))
    (unless *player-team-id*
      (setq *player-team-id* 0))

    (let ((player-spawn-center-in (getf config-obj-in :player-spawn-center)))
      (if player-spawn-center-in
        (let ((spawn-center-x (getf player-spawn-center-in :x))
              (spawn-center-y (getf player-spawn-center-in :y)))
          (unless spawn-center-x
            (return-from init-teams (values :missing-required-key "No `:player-spawn-center` > `:x` in config file")))
          (unless spawn-center-y
            (return-from init-teams (values :missing-required-key "No `:player-spawn-center` > `:y` in config file")))
          (setq *player-spawn-center* (cons spawn-center-x spawn-center-y)))

        (setq *player-spawn-center* (cons 0 0))))
    

    (setq *tick-seconds-delay* (getf config-obj-in :tick-seconds-delay))
    (unless *tick-seconds-delay*
      (setq *tick-seconds-delay* 1.0d0))
    (setq +ENTITIES_TICK_DELTA_TIME+ (* *tick-seconds-delay* internal-time-units-per-second))

    (let ((npc-behavior-random-seed-in (getf config-obj-in :npc-behavior-random-seed)))
      ;; SBCL locked
      (if npc-behavior-random-seed-in
        (setq *npc-behavior-random-seed* (sb-ext:seed-random-state npc-behavior-random-seed-in))
        (setq *npc-behavior-random-seed* (sb-ext:seed-random-state (get-universal-time)))))

    (let ((config-teams (getf config-obj-in :teams)))
      (unless config-teams
        (return-from init-teams (values :missing-required-key "Missing `:teams` in config file")))

      (setq *teams* (make-array (length config-teams) :element-type '(or null team) :initial-element nil))

      (loop for cur-config-team in config-teams
            for i from 0 do
        (let ((config-color-triple (getf cur-config-team :color))
              (config-spawn-center (getf cur-config-team :spawn-center))
              (config-spawn-radius (getf cur-config-team :spawn-radius))
              (config-team-count (getf cur-config-team :count))
              (config-built-in-settings (getf cur-config-team :built-in-settings)))
          (unless config-color-triple
            (return-from init-teams (values :missing-required-key "No `:teams` > `:color` in config file")))
          (unless config-spawn-center
            (return-from init-teams (values :missing-required-key "No `:teams` > `:spawn-center` in config file")))
          (unless config-spawn-radius
            (return-from init-teams (values :missing-required-key "No `:teams` > `:spawn-radius` in config file")))
          (unless config-team-count
            (return-from init-teams (values :missing-required-key "No `:teams` > `:count` in config file")))

          (let ((red-in (getf config-color-triple :r))
                (green-in (getf config-color-triple :g))
                (blue-in (getf config-color-triple :b))
                (spawn-center-x (getf config-spawn-center :x))
                (spawn-center-y (getf config-spawn-center :y))
                (low-health-thres-in (and config-built-in-settings
                                          (getf config-built-in-settings :low-health-thres)))
                (heal-min-diff-in (and config-built-in-settings
                                       (getf config-built-in-settings :heal-min-diff)))
                (aggression-balance-in (and config-built-in-settings
                                            (getf config-built-in-settings :aggression-balance)))
                (self-preserve-chance-in (and config-built-in-settings
                                              (getf config-built-in-settings :self-preserve-chance)))
                (wander-override-chance-in (and config-built-in-settings
                                                (getf config-built-in-settings :wander-override-chance))))
            (unless red-in
              (return-from init-teams (values :missing-required-key "No `:teams` > `:color` > `:r` in config file")))
            (unless blue-in
              (return-from init-teams (values :missing-required-key "No `:teams` > `:color` > `:b` in config file")))
            (unless green-in
              (return-from init-teams (values :missing-required-key "No `:teams` > `:color` > `:g` in config file")))
            (unless spawn-center-x
              (return-from init-teams (values :missing-required-key "No `:teams` > `:spawn-center` > `:x` in config file")))
            (unless spawn-center-y
              (return-from init-teams (values :missing-required-key "No `:teams` > `:spawn-center` > `:y` in config file")))

            (multiple-value-bind (r-default g-default b-default)
                (color-255-to-1000 red-in green-in blue-in)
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
                                     :spawn-center (cons spawn-center-x spawn-center-y)
                                     :spawn-radius config-spawn-radius
                                     :low-health-thres (or low-health-thres-in
                                                           +DEFAULT_TEAM_LOW_HEALTH_THRES+)
                                     :heal-min-diff (or heal-min-diff-in
                                                        +DEFAULT_NPC_HEAL_MIN_DIFF+)
                                     :aggression-balance (or aggression-balance-in
                                                             +DEFAULT_NPC_AGGRESSION_BALANCE+)
                                     :self-preserve-chance self-preserve-chance-in
                                     :wander-override-chance wander-override-chance-in
                                     :count config-team-count)))))))))))
    (error (error-in)
      (return-from init-teams (values :misc-error (format nil "Error occurred: ~A" error-in)))))
  (values t "")
)

(defun load-config ()
  (let ((config-obj (parse-data-file +CONFIG_FILE_PATH+)))
    (init-teams config-obj))
)

;; (defparameter +MAP_WIDTH+ 512)
;; (defparameter +MAP_HEIGHT+ 512)
;; (defparameter +CHUNK_SHIFT+ 4) ;; 16 (4 bits)
;; (defparameter +CHUNK_INV_SHIFT+ (- +CHUNK_SHIFT+))
;; (defparameter +CHUNK_SIZE+ (ash 1 +CHUNK_SHIFT+))
;; (defparameter +CHUNK_MASK+ (1- +CHUNK_SIZE+))
;; (defparameter +CHUNK_AREA+ (* +CHUNK_SIZE+ +CHUNK_SIZE+))
;; (defparameter +CHUNKS_PER_ROW+ (ceiling +MAP_WIDTH+ +CHUNK_SIZE+))
;; (defparameter +CHUNKS_PER_COL+ (ceiling +MAP_HEIGHT+ +CHUNK_SIZE+))
(defparameter +MAP_SPAWN_RADIUS+ 10)
  ;; (defparameter +OTHERS_SPAWN_MAX_INIT_RADIUS+ 5)
(defparameter +SPAWN_MAX_TRY_RADIUS+ 10)
;; (defparameter +FLOOR_DEFAULT_CHAR_CODE+ (char-code #\Space))
;; (defparameter +WALL_DEFAULT_CHAR_CODE+ (char-code #\Space))
(defparameter +ENTITIES_TICK_DELTA_TIME+ (* 1 internal-time-units-per-second))
(defparameter +ENTITY_NORMAL_ATK_DMG+ 10)
(defparameter +ENTITY_NORMAL_HEAL_AMT+ 10)
(defparameter +ENTITY_NO_DMG_CHAR_CODE+ (char-code #\Space))
(defparameter +ENTITY_LIGHT_DMG_CHAR_CODE+ (char-code #\-))
(defparameter +ENTITY_MEDIUM_DMG_CHAR_CODE+ (char-code #\O))
(defparameter +ENTITY_HEAVY_DMG_CHAR_CODE+ (char-code #\@))
(defparameter +ENTITY_REGEN_AMT_PER_TICK+ 2)
(defparameter +ENTITIES_STATE_UPDATE_DURA_TIME+ (* 2 internal-time-units-per-second))

(defstruct game-state
  map-wall-data ;; 2d array of bits (1 -> wall, 0 -> no-wall)
  ;; map-entity-data ;; 2d array of integers (entity ids) (0 -> no-entity, >= 1 -> entity)
  map-chunks ;; 2d array of `map-chunks`
  ;; these represent the top left corner of the map as the "camera"
  (cur-x 0 :type fixnum)
  (cur-y 0 :type fixnum)
  (moved-p nil :type boolean)
  (redraw-p nil :type boolean)
  (player-entity nil :type (or null entity)) ;; can be `nil`
  (entities (make-hash-table :test #'eql) :type hash-table)
  (cur-entity-id 0 :type entity-id) ;; starts at 1+ this value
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
                     ;; (game-state-instance (make-game-state :map-wall-data (generate-map-wall-data +MAP_WIDTH+ +MAP_HEIGHT+)
                     ;;                                       :map-entity-data (make-array (list +MAP_HEIGHT+ +MAP_WIDTH+)
                     ;;                                                                    :element-type 'entity-id
                     ;;                                                                    :initial-element 0)))
                     (game-state-instance (make-game-state :map-wall-data (generate-map-wall-data +MAP_WIDTH+ +MAP_HEIGHT+)
                                                           :map-chunks (create-chunks +CHUNKS_PER_COL+ +CHUNKS_PER_ROW+ +CHUNK_AREA+)))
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
                            (let ((max-cam-map-x (1- (- +MAP_WIDTH+ viewport-width)))
                                  (max-cam-map-y (1- (- +MAP_HEIGHT+ viewport-height))))
                              (loop for cur-char = (funcall get-next-char-fn)
                                    while cur-char do
                                      (handle-input-chars cur-char get-next-char-fn game-state-instance
                                                          max-cam-map-x max-cam-map-y
                                                          map-pad))
                              ;; (let ((c (charms/ll:wgetch main-window-ptr)))
                              ;;   (unless (= -1 c)
                              ;;     (print-to-log-file "~& >> ~A~%" c)))

                              (let ((player (game-state-player-entity game-state-instance)))
                                (when (and player
                                           (or first-frame-p resized-p (game-state-moved-p game-state-instance)))
                                  (setf (game-state-cur-x game-state-instance) (clamp (- (entity-map-x player) (ash viewport-width -1))
                                                                                 0
                                                                                 max-cam-map-x)
                                        (game-state-cur-y game-state-instance) (clamp (- (entity-map-y player) (ash viewport-height -1))
                                                                                 0
                                                                                 max-cam-map-y)))))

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
                           max-cam-map-x max-cam-map-y
                           map-pad-in)
  (case (interpret-chars-input first-input-char-in get-next-char-fn)
    (:exit
      (sdl2:push-event :quit))
    (:move-player-up
      (let ((player-entity (game-state-player-entity game-state-in)))
        (if player-entity
          (move-entity game-state-in map-pad-in player-entity
                       (entity-map-x player-entity) (1- (entity-map-y player-entity)))
          (setf (game-state-cur-x game-state-in) (game-state-cur-x game-state-in)
                (game-state-cur-y game-state-in) (clamp (1- (game-state-cur-y game-state-in))
                                                 0
                                                 max-cam-map-y)))
        (setf (game-state-moved-p game-state-in)
               t)))
    (:move-player-down
      (let ((player-entity (game-state-player-entity game-state-in)))
        (if player-entity
          (move-entity game-state-in map-pad-in player-entity
                       (entity-map-x player-entity) (1+ (entity-map-y player-entity)))
          (setf (game-state-cur-x game-state-in) (game-state-cur-x game-state-in)
                (game-state-cur-y game-state-in) (clamp (1+ (game-state-cur-y game-state-in))
                                                 0
                                                 max-cam-map-y)))
        (setf (game-state-moved-p game-state-in)
              t)))
    (:move-player-left
      (let ((player-entity (game-state-player-entity game-state-in)))
        (if player-entity
          (move-entity game-state-in map-pad-in player-entity
                       (1- (entity-map-x player-entity))  (entity-map-y player-entity))
          (setf (game-state-cur-x game-state-in) (clamp (1- (game-state-cur-x game-state-in))
                                                 0
                                                 max-cam-map-x)
                (game-state-cur-y game-state-in) (game-state-cur-y game-state-in)))
        (setf (game-state-moved-p game-state-in)
              t)))
    (:move-player-right
      (let ((player-entity (game-state-player-entity game-state-in)))
        (if player-entity
          (move-entity game-state-in map-pad-in player-entity
                       (1+ (entity-map-x player-entity)) (entity-map-y player-entity))
          (setf (game-state-cur-x game-state-in) (clamp (1+ (game-state-cur-x game-state-in))
                                                 0
                                                 max-cam-map-x)
                (game-state-cur-y game-state-in) (game-state-cur-y game-state-in)))
        (setf (game-state-moved-p game-state-in)
              t)))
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
  (let ((player-spawn-map-x (car *player-spawn-center*))
        (player-spawn-map-y (cdr *player-spawn-center*)))

    ;; (clear-spawn-area map-pad-in game-state-in player-spawn-map-x player-spawn-map-y)

    (when *player-spawn-p*
      (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
          (get-next-available-pos (game-state-map-wall-data game-state-in) player-spawn-map-x player-spawn-map-y +SPAWN_MAX_TRY_RADIUS+)
        (if cur-spawn-map-x
          (spawn-player map-pad-in game-state-in
                        cur-spawn-map-x
                        cur-spawn-map-y
                        *player-team-id*)
          (spawn-player map-pad-in game-state-in
                        player-spawn-map-x
                        player-spawn-map-y
                        *player-team-id*))))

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
                (get-next-available-pos (game-state-map-wall-data game-state-in) entity-spawn-map-x entity-spawn-map-y +SPAWN_MAX_TRY_RADIUS+)
              (if cur-spawn-map-x
                (spawn-entity map-pad-in game-state-in
                              cur-spawn-map-x
                              cur-spawn-map-y
                              i)
                (spawn-entity map-pad-in game-state-in
                              cur-spawn-center-x
                              cur-spawn-center-y
                              i))))))))
)

;; creates a new entity and renders it on `map-pad-in` at `map-x-in` `map-y-in` with `team-id-in`
;; returns the created entity instance
;;   modifies `game-state-in` as a side effect
(defun spawn-entity (map-pad-in game-state-in
                     map-x-in map-y-in
                     team-id-in)
  ;; TODO: if this hits the integer limit for `entity-id`, throw an error
  (incf (game-state-cur-entity-id game-state-in))
  (let* ((cur-entity-id (game-state-cur-entity-id game-state-in))
         (ret-entity (make-entity :id cur-entity-id
                                  :map-x map-x-in :map-y map-y-in
                                  :team-id team-id-in)))
    (setf (gethash cur-entity-id
                   (game-state-entities game-state-in))
          ret-entity)
    (chunk-insert (game-state-map-chunks game-state-in) ret-entity
                  map-x-in map-y-in)
    ;; (setf (aref (game-state-map-entity-data game-state-in) map-y-in map-x-in)
    ;;       cur-entity-id)
    (visual-move-entity game-state-in map-pad-in ret-entity)
    ret-entity)
)

;; attempts to move `entity-in` to `new-map-x` `new-map-y`
;; returns non-`nil` if successfully moved `entity-in`
;;         or `nil` if `entity-in` remains at the same place due to cancelled movement
(defun move-entity (game-state-in map-pad-in
                     entity-in
                    new-map-x new-map-y)
  (let ((map-chunks-in (game-state-map-chunks game-state-in)))
    (unless (or (< new-map-x 0) (>= new-map-x +MAP_WIDTH+)
                (< new-map-y 0) (>= new-map-y +MAP_HEIGHT+)
                (= 1 (sbit (game-state-map-wall-data game-state-in)
                           new-map-y new-map-x))
                ;; (/= 0 (aref (game-state-map-entity-data game-state-in)
                ;;              new-map-y new-map-x))
                (/= 0 (chunk-get map-chunks-in new-map-x new-map-y)))
      (chunk-move (game-state-entities game-state-in) map-chunks-in
                  entity-in
                  new-map-x new-map-y)

      (setf (entity-prev-map-x entity-in) (entity-map-x entity-in)
            (entity-prev-map-y entity-in) (entity-map-y entity-in)
            ;; (aref (game-state-map-entity-data game-state-in) new-map-y new-map-x)
            ;;   (entity-id entity-in)
            ;; (aref (game-state-map-entity-data game-state-in) (entity-map-y entity-in) (entity-map-x entity-in))
            ;;   0
            (entity-map-x entity-in) new-map-x
            (entity-map-y entity-in) new-map-y)

      (visual-move-entity game-state-in map-pad-in entity-in)

      t))

)

(defun maybe-remove-dead-entity (game-state-in entity-in)
  (let ((cur-health (entity-health entity-in))
        (entities-in (game-state-entities game-state-in)))
    (when (zerop cur-health)
      ;; (setf (aref (game-state-map-entity-data game-state-in) (entity-map-y entity-in) (entity-map-x entity-in))
      ;;       0)
      (try-play-sound-death)
      (chunk-remove entities-in
                    (game-state-map-chunks game-state-in)
                    entity-in)
      (remhash (entity-id entity-in)
               entities-in)
      (when (eq entity-in (game-state-player-entity game-state-in))
        (setf (game-state-player-entity game-state-in)
              nil))))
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
    (setq target-entity-id (get-entity-id-in-direction (game-state-map-chunks game-state-in) direction-in src-map-x src-map-y))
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
    (setq target-entity-id (get-entity-id-in-direction (game-state-map-chunks game-state-in) direction-in src-map-x src-map-y))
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

;; (defun clear-spawn-area (map-pad-in game-state-in
;;                          map-x-in map-y-in)
;;   (let ((start-x (max 0 (- map-x-in +MAP_SPAWN_RADIUS+)))
;;         (start-y (max 0 (- map-y-in +MAP_SPAWN_RADIUS+)))
;;         (end-x-exc (+ map-x-in +MAP_SPAWN_RADIUS+))
;;         (end-y-exc (+ map-y-in +MAP_SPAWN_RADIUS+)))
;;     (loop for x from start-x below end-x-exc do
;;       (loop for y from start-y below end-y-exc do
;;         (set-map-cell map-pad-in game-state-in
;;                       x y 0))))
;; )

;; ------------------------------------------------------------------------------------------------------------
;; ENTITY BEHAVIORS
;; ------------------------------------------------------------------------------------------------------------

(defun tick-all-entities (map-pad-in game-state-in)
  (regen-all-entities game-state-in map-pad-in)

  ;; stupid move algo
  (let* ((player-entity (game-state-player-entity game-state-in))
         (player-id (and player-entity (entity-id player-entity)))
         (map-chunks-in (game-state-map-chunks game-state-in))
         (entities-in (game-state-entities game-state-in)))
    (do-hash-table (cur-entity-id cur-entity entities-in)
      (when (or (null player-id)
                (/= player-id cur-entity-id))
        (let* ((cur-entity-health (entity-health cur-entity))
               (cur-team (aref *teams* (entity-team-id cur-entity)))
               (cur-entity-health-good-p (>= cur-entity-health (team-low-health-thres cur-team)))
               (cur-team-aggression-balance (team-aggression-balance cur-team))
               (cur-team-self-preserve-chance (team-self-preserve-chance cur-team))
               (cur-team-wander-override-chance (team-wander-override-chance cur-team))
               ;; should this entity prefer attacking/moving to enemy over healing/moving to ally when both choices are available ?
               (aggro-p (and cur-team-aggression-balance
                             (plusp cur-team-aggression-balance)
                             (< (random 1.0 *npc-behavior-random-seed*)
                                cur-team-aggression-balance)))
               ;; should this entity prefer healing/moving to ally over attacking/moving to enemy when both choices are available ?
               (defensive-p (and cur-team-aggression-balance
                                 (minusp cur-team-aggression-balance)
                                 (> (- (random 1.0 *npc-behavior-random-seed*))
                                    cur-team-aggression-balance)))
               (self-preserve-p (or (null cur-team-self-preserve-chance)
                                    (< (random 1.0 *npc-behavior-random-seed*)
                                       cur-team-self-preserve-chance)))
               (wander-override-p (and cur-team-wander-override-chance
                                       (< (random 1.0 *npc-behavior-random-seed*)
                                          cur-team-wander-override-chance))))
          (or ;; try acting on adjacent entities first
              ;;   1. if health >= `low-health-thres` AND `defensive-p` is `nil`:
              ;;        - attack any adjacent enemy
              ;;   2. if health >= `low-health-thres` AND `aggro-p` is `nil`:
              ;;        - heal any adjacent damaged ally
              (let ((adjacent-data (get-adjacent-entities map-chunks-in (entity-map-x cur-entity) (entity-map-y cur-entity))))
                (when cur-entity-health-good-p
                  (or (unless defensive-p
                        (attack-adjacent-enemies game-state-in map-pad-in cur-entity adjacent-data))
                      (unless aggro-p
                        (heal-adjacent-allies game-state-in map-pad-in cur-entity cur-team adjacent-data)))))

              ;; move randomly and ignore other entities if the `wander-override-p` is non-`nil`
              (when wander-override-p
                (move-randomly game-state-in map-pad-in cur-entity)
                t)

              ;; try moving towards nearby entities (try next one if any priority target is inaccessible)
              (multiple-value-bind (need-heal-allies can-heal-allies enemies)
                  (get-near-entities entities-in map-chunks-in cur-entity)
                (if cur-entity-health-good-p
                  (or ;;  1. if health >= `low-health-thres`
                      ;;       AND any allies with >=`heal-min-diff` health *less* than `cur-entity` is near
                      ;;       AND `aggro-p` is `nil`:
                      ;;       - Move towards those allies
                      (when (and (plusp (length need-heal-allies))
                                 (not aggro-p))
                        (move-to-near-entities game-state-in map-pad-in cur-entity
                                               (pos-entity-id-arr-to-poses-arr need-heal-allies)))
                      ;;  2. if health >= `low-health-thres`
                      ;;       AND any enemies are near
                      ;;       AND `defensive-p` is `nil`:
                      ;;       - Move towards those enemies
                      (when (and (plusp (length enemies))
                                 (not defensive-p))
                        (move-to-near-entities game-state-in map-pad-in cur-entity
                                               (pos-entity-id-arr-to-poses-arr enemies))))
                  (or ;;   1. if `health < `low-health-thres`
                      ;;        AND any allies with >=`heal-min-diff` health *more* than `cur-entity` is near:
                      ;;        AND `aggro-p` is `nil`:
                      ;;        - Move towards those allies
                      (when (and (plusp (length can-heal-allies))
                                 (not aggro-p))
                        (move-to-near-entities game-state-in map-pad-in cur-entity
                                               (pos-entity-id-arr-to-poses-arr can-heal-allies)))
                      ;;   2. if health < `low-health-thres`
                      ;;        AND there are enemies near
                      ;;        AND `self-preserve-p` is non-`nil`:
                      ;;        - Move *away* from those enemies
                      (when (and (plusp (length enemies))
                                 self-preserve-p)
                        (move-away-near-entities game-state-in map-pad-in cur-entity
                                                 (pos-entity-id-arr-to-poses-arr enemies))))))

              ;; try moving towards a general direction
              ;;   1. if a direction has allies
              ;;        AND `aggro-p` is `nil`:
              ;;        - Move towards those allies
              ;;   2. if direction has enemies
              ;;        AND ((`aggro-p` is non-`nil` AND `defensive-p` is `nil`)
              ;;              OR health >= `low-health-thres`):
              ;;        - Move towards those enemies
              (macrolet ((get-targets-in-direction (direction-in)
                           `(multiple-value-bind (need-heal-allies can-heal-allies enemies)
                                (get-direction-entities entities-in map-chunks-in cur-entity ,direction-in)
                              (cond
                                ((and (plusp (+ (length need-heal-allies) (length can-heal-allies)))
                                      (not aggro-p))
                                  (concatenate 'vector need-heal-allies can-heal-allies))
                                ((or (and aggro-p (not defensive-p))
                                     cur-entity-health-good-p)
                                  enemies)
                                (t
                                  #())))))
                (let* ((dir-idx (random 4 *npc-behavior-random-seed*))
                       (targets-in-direction (loop for i from 0 below 4
                                                   for cur-dir = (svref #(:up :down :left :right)
                                                                        ;; power of 2 modulo hack (whatever `dir-idx` is, start incrementing from there and wrap around to 0 when 4 is reached)
                                                                        (logand (+ i dir-idx) 3))
                                                   for found-targets = (get-targets-in-direction cur-dir)
                                                   when (plusp (length found-targets))
                                                     return found-targets)))
                  (when targets-in-direction
                    (move-to-far-entities game-state-in map-pad-in cur-entity
                                          (pos-entity-id-arr-to-poses-arr targets-in-direction)))))

              ;;   3. fallback to moving in a random direction when no entities
              (move-randomly game-state-in map-pad-in cur-entity))))))
)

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

;; heals an ally entity from `adjacent-data-in` if one was present and if one has >=`heal-min-diff` less health than `entity-in`'s health
;; returns `nil` if no entity was found for this step
;;      or a direction that was found
;; `adjacent-data-in` is a list of `(cons <entity-id> <direction-from-entity-in)`
(defun heal-adjacent-allies (game-state-in map-pad-in entity-in team-in adjacent-data-in)
  (let ((entities-in (game-state-entities game-state-in))
        (team-id-in (entity-team-id entity-in))
        (entity-in-health (entity-health entity-in)))
    (dolist (cur-data adjacent-data-in)
      ;; attack + break loop on the first damaged allied adjacent entity with >=20 less health than `entity-in`
      (let* ((cur-entity (gethash (car cur-data) entities-in))
             (cur-entity-health (entity-health cur-entity)))
        (when (and (= team-id-in
                      (entity-team-id cur-entity))
                   (< cur-entity-health +ENTITY_MAX_HEALTH+)
                   (>= (- entity-in-health cur-entity-health)
                       (team-heal-min-diff team-in)))
          (heal-entity game-state-in map-pad-in entity-in
                       (cdr cur-data))
          (return (cdr cur-data))))))
)

;; ;; moves an entity towards an entity in `near-data-in`
;; ;; returns `nil` if no entity was found for this step
;; ;;      or `t` if successful
;; ;; `near-data-in` is a list of `(list <entity-id> <x> <y>)`
;; (defun move-to-near-entities (game-state-in map-pad-in entity-in near-data-in)
;;   (let* ((entities-in (game-state-entities game-state-in))
;;          (team-id-in (entity-team-id entity-in))
;;          ;; transforms `near-data-in` to `(list <entity> <x> <y>)`
;;          ;; and filters out all allies at full health
;;          (near-entities-filtered (loop for cur-data in near-data-in
;;                                        for cur-entity = (gethash (car cur-data) entities-in)
;;                                        when (and cur-entity
;;                                                  (or (/= team-id-in (entity-team-id cur-entity))
;;                                                      (< (entity-health cur-entity) +ENTITY_MAX_HEALTH+)))
;;                                        collect cur-entity))
;;          (x-in (entity-map-x entity-in))
;;          (y-in (entity-map-y entity-in)))
;;     (when (zerop (length near-entities-filtered))
;;       (return-from move-to-near-entities nil))

;;     (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
;;         (let ((map-wall-data (game-state-map-wall-data game-state-in))
;;               ;(map-entity-data (game-state-map-entity-data game-state-in))
;;               (map-chunks-in (game-state-map-chunks game-state-in))
;;               (near-poses (make-array (* 2 (length near-entities-filtered))
;;                                       :element-type 'fixnum))
;;               (+LOOK_RANGE+ 7)
;;               (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
;;           ;; populate `near-poses` from `near-entities-filtered`
;;           (loop for cur-entity in near-entities-filtered
;;                 for i from 0 by 2 do
;;             (setf (aref near-poses i)      (entity-map-x cur-entity)
;;                   (aref near-poses (1+ i)) (entity-map-y cur-entity)))
;;           ;; pathfind to the nearest entity
;;           (run-bfs-pathfind map-wall-data map-chunks-in
;;                             nil
;;                             x-in y-in
;;                             near-poses))
;;       ;; return based on the output of the pathfind
;;       (when pathfind-reachable-p
;;         (ecase pathfind-next-direction
;;           (:up    (move-entity game-state-in map-pad-in entity-in
;;                                x-in (1- y-in)))
;;           (:down  (move-entity game-state-in map-pad-in entity-in
;;                                x-in (1+ y-in)))
;;           (:left  (move-entity game-state-in map-pad-in entity-in
;;                                (1- x-in) y-in))
;;           (:right (move-entity game-state-in map-pad-in entity-in
;;                                (1+ x-in) y-in)))
;;         (return-from move-to-near-entities t)))
;;     ;; return `nil` otherwise
;;     nil)
;; )

(defun --move-in-direction (game-state-in map-pad-in entity-in direction-in)
  (declare (type direction direction-in))
  (let ((entity-x (entity-map-x entity-in))
        (entity-y (entity-map-y entity-in)))
    (ecase direction-in
      (:up    (move-entity game-state-in map-pad-in entity-in
                           entity-x (1- entity-y)))
      (:down  (move-entity game-state-in map-pad-in entity-in
                           entity-x (1+ entity-y)))
      (:left  (move-entity game-state-in map-pad-in entity-in
                           (1- entity-x) entity-y))
      (:right (move-entity game-state-in map-pad-in entity-in
                           (1+ entity-x) entity-y))))
)

;; returns if anything in `target-poses-arr-in` is navigable
;; `target-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-to-near-entities (game-state-in map-pad-in entity-in target-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +NEAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-pathfind (game-state-map-wall-data game-state-in)
                          (game-state-map-chunks game-state-in)
                          nil
                          (entity-map-x entity-in)
                          (entity-map-y entity-in)
                          target-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in map-pad-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; returns if anything in `threat-poses-arr-in` is navigable
;; `threat-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-away-near-entities (game-state-in map-pad-in entity-in threat-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +NEAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-flee (game-state-map-wall-data game-state-in)
                      (game-state-map-chunks game-state-in)
                      nil
                      (entity-map-x entity-in)
                      (entity-map-y entity-in)
                      threat-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in map-pad-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; returns if anything in `target-poses-arr-in` is navigable
;; `target-poses-arr-in` should be an array of even length of alternating `<x>` and `<y>` positions within a square of `+NEAR_LOOK_RANGE+` to move towards
(defun move-to-far-entities (game-state-in map-pad-in entity-in target-poses-arr-in)
  (multiple-value-bind (pathfind-reachable-p pathfind-next-direction)
      (let ((+LOOK_RANGE+ +FAR_LOOK_RANGE+)
            (+LOOK_HALF_RANGE+ (truncate +LOOK_RANGE+ 2)))
        (run-bfs-pathfind (game-state-map-wall-data game-state-in)
                          (game-state-map-chunks game-state-in)
                          nil
                          (entity-map-x entity-in)
                          (entity-map-y entity-in)
                          target-poses-arr-in))
    (when (and pathfind-reachable-p pathfind-next-direction)
      (--move-in-direction game-state-in map-pad-in entity-in pathfind-next-direction))
    pathfind-reachable-p)
)

;; always returns `t`
(defun move-randomly (game-state-in map-pad-in entity-in)
  (case (random 4 *npc-behavior-random-seed*)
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
