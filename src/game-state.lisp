(in-package #:pea-soup)

(defvar *active-game-state* nil)
(defvar game-id 0)

#+windows
  (progn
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

;; ---------------------------------------------------------------------------------------------------------

(defparameter +DEFAULT_TEAM_LOW_HEALTH_THRES+ 33)
(defparameter +DEFAULT_NPC_HEAL_MIN_DIFF+ 20)
(defparameter +DEFAULT_NPC_AGGRESSION_BALANCE+ nil)

(defstruct team
  color-default-id
  color-hurting-id
  color-healing-id
  color-default-pair-id
  color-hurting-pair-id
  color-healing-pair-id
  color-default
  color-hurting
  color-healing
  spawn-locations
  random-spawn-center
  random-spawn-radius
  random-spawn-location-seed
  random-count
  low-health-thres
  heal-min-diff
  aggression-balance
  self-preserve-chance
  wander-override-chance
)

(defvar +CONFIG_VERSION+ 7)

(defun init-spawn-entities (game-state-in player-team-id-in)
  (let ((player-spawn-map-x (car (game-state-player-spawn-center game-state-in)))
        (player-spawn-map-y (cdr (game-state-player-spawn-center game-state-in)))
        (map-wall-data-in (game-state-map-wall-data game-state-in))
        (map-chunks-in (game-state-map-chunks game-state-in)))

    (maybe-spawn-player game-state-in player-team-id-in player-spawn-map-x player-spawn-map-y)

    ;; spawn NPCs
    (loop for cur-team across (game-state-teams game-state-in)
          for i from 0 do
      (let ((cur-spawn-locations (team-spawn-locations cur-team)))
        (if cur-spawn-locations
          ;; specified discrete spawn locations from config
          (loop for j from 0 below (length cur-spawn-locations) by 2 do
            (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
                (get-next-available-pos map-wall-data-in map-chunks-in
                                        (aref cur-spawn-locations j)
                                        (aref cur-spawn-locations (1+ j))
                                        +MAP_WIDTH+)
              (when cur-spawn-map-x
                (spawn-entity game-state-in
                              cur-spawn-map-x
                              cur-spawn-map-y
                              i))))
          ;; no discrete spawn locations from config: random spawn in a radius at a center
          (let* ((cur-random-spawn-radius (team-random-spawn-radius cur-team))
                 (cur-random-spawn-center (team-random-spawn-center cur-team))
                 (cur-random-spawn-center-x (car cur-random-spawn-center))
                 (cur-random-spawn-center-y (cdr cur-random-spawn-center))
                 (cur-random-spawn-location-seed (team-random-spawn-location-seed cur-team)))
            (dotimes (j (team-random-count cur-team))
              (let ((entity-spawn-map-x (+ cur-random-spawn-center-x (- (random (1+ (* 2 cur-random-spawn-radius)) cur-random-spawn-location-seed)
                                                                        cur-random-spawn-radius)))
                    (entity-spawn-map-y (+ cur-random-spawn-center-y (- (random (1+ (* 2 cur-random-spawn-radius)) cur-random-spawn-location-seed)
                                                                        cur-random-spawn-radius))))
                (multiple-value-bind (cur-spawn-map-x cur-spawn-map-y)
                    (get-next-available-pos map-wall-data-in map-chunks-in
                                            entity-spawn-map-x entity-spawn-map-y
                                            +MAP_WIDTH+)
                  (when cur-spawn-map-x
                    (spawn-entity game-state-in
                                  cur-spawn-map-x
                                  cur-spawn-map-y
                                  i)))))))))
    )
)

;; returns `(values :config-ver-mismatch <mismatch-string>)` if the `:config-version` from `config-obj-in` does not match `+CONFIG_VERSION+`
;;      or `(values :missing-required-key <missing-key-string>)` if a required key is missing
;;      or `(values :misc-error <error-message-string>)` if some other error occurs while loading config-file
;;      or `(values nil nil)` otherwise
(defun load-config (base-dir-path-in config-file-path-in map-file-path-in entities-file-path-in game-state-in)
  (unless (probe-file config-file-path-in)
    (return-from load-config (values :misc-error (format nil "Missing config file at ~A" config-file-path-in))))

  (let ((config-obj-in (parse-data-file config-file-path-in)))
    (handler-case (progn
      (let ((config-version-in (getf config-obj-in :config-version)))
        (unless config-version-in
          (return-from load-config (values :missing-required-key "Missing `:config-version` in config file")))
        (when (/= config-version-in +CONFIG_VERSION+)
          (return-from load-config (values :config-ver-mismatch
                                           (format nil "Required config version is `~A`, found config version `~A` in file (read documentation on changes)"
                                                       +CONFIG_VERSION+ config-version-in)))))

      (setf (game-state-base-dir-path game-state-in)
            base-dir-path-in)

      (setf (game-state-player-spawn-p game-state-in)
            (getf config-obj-in :has-player))

      (let ((player-spawn-center-in (getf config-obj-in :player-spawn-center)))
        (if player-spawn-center-in
          (let ((spawn-center-x (getf player-spawn-center-in :x))
                (spawn-center-y (getf player-spawn-center-in :y)))
            (unless spawn-center-x
              (return-from load-config (values :missing-required-key "No `:player-spawn-center` > `:x` in config file")))
            (unless spawn-center-y
              (return-from load-config (values :missing-required-key "No `:player-spawn-center` > `:y` in config file")))
            (setf (game-state-player-spawn-center game-state-in)
                  (cons spawn-center-x spawn-center-y)))
          ;; default spawn pos
          (setf (game-state-player-spawn-center game-state-in)
                (cons 0 0))))

      (let ((tick-seconds-delay-in (getf config-obj-in :tick-seconds-delay)))
        (if tick-seconds-delay-in
          (setf (game-state-tick-delta-time game-state-in)
                  (* tick-seconds-delay-in internal-time-units-per-second))
          (setf (game-state-tick-delta-time game-state-in)
                  (float internal-time-units-per-second 1.0d0))))

      (let ((npc-behavior-random-seed-in (getf config-obj-in :npc-behavior-random-seed)))
        ;; SBCL locked
        (if npc-behavior-random-seed-in
          (setf (game-state-npc-behavior-random-seed game-state-in)
                (sb-ext:seed-random-state npc-behavior-random-seed-in))
          (setf (game-state-npc-behavior-random-seed game-state-in)
                (sb-ext:seed-random-state (get-universal-time)))))

      (setf (game-state-map-terrain-type game-state-in)
              (getf config-obj-in :map-terrain-type)
            (game-state-map-terrain-seed game-state-in)
              (or (getf config-obj-in :map-terrain-seed)
                  0)
            (game-state-map-terrain-scale game-state-in)
              (or (getf config-obj-in :map-terrain-scale)
                  1.0d0))

      (let* ((config-teams (getf config-obj-in :teams))
             (teams-arr-out (make-array (length config-teams) :element-type '(or null team) :initial-element nil)))
        (unless config-teams
          (return-from load-config (values :missing-required-key "Missing `:teams` in config file")))

        (setf (game-state-teams game-state-in) teams-arr-out)

        (loop for cur-config-team in config-teams
              for i from 0 do
          (let ((config-color-triple (getf cur-config-team :color))
                (config-spawn-locations (getf cur-config-team :spawn-locations))
                (config-random-spawn-location-seed (getf cur-config-team :random-spawn-location-seed))
                (config-random-spawn-center (getf cur-config-team :random-spawn-center))
                (config-random-spawn-radius (getf cur-config-team :random-spawn-radius))
                (config-random-count (getf cur-config-team :random-count))
                (config-built-in-settings (getf cur-config-team :built-in-settings)))
            (unless config-color-triple
              (return-from load-config (values :missing-required-key "No `:teams` > `:color` in config file")))

            (let ((red-in (getf config-color-triple :r))
                  (green-in (getf config-color-triple :g))
                  (blue-in (getf config-color-triple :b))
                  (random-spawn-center-x (if config-random-spawn-center
                                           (getf config-random-spawn-center :x)
                                           0))
                  (random-spawn-center-y (if config-random-spawn-center
                                           (getf config-random-spawn-center :y)
                                           0))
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
                (return-from load-config (values :missing-required-key "No `:teams` > `:color` > `:r` in config file")))
              (unless blue-in
                (return-from load-config (values :missing-required-key "No `:teams` > `:color` > `:b` in config file")))
              (unless green-in
                (return-from load-config (values :missing-required-key "No `:teams` > `:color` > `:g` in config file")))
              (unless random-spawn-center-x
                (return-from load-config (values :missing-required-key "No `:teams` > `:random-spawn-center` > `:x` in config file")))
              (unless random-spawn-center-y
                (return-from load-config (values :missing-required-key "No `:teams` > `:random-spawn-center` > `:y` in config file")))

              (multiple-value-bind (r-default g-default b-default)
                  (color-255-to-1000 red-in green-in blue-in)
                (multiple-value-bind (r-reddish g-reddish b-reddish)
                    (color-reddish r-default g-default b-default)
                  (multiple-value-bind (r-greenish g-greenish b-greenish)
                      (color-greenish r-default g-default b-default)
                    (let ((team-default-color-id (--init-color r-default g-default b-default))
                          (team-reddish-color-id (--init-color r-reddish g-reddish b-reddish))
                          (team-greenish-color-id (--init-color r-greenish g-greenish b-greenish)))
                      (setf (aref teams-arr-out i)
                            (make-team :color-default-id team-default-color-id
                                       :color-hurting-id team-reddish-color-id
                                       :color-healing-id team-greenish-color-id
                                       :color-default-pair-id *cur-available-color-pair-id*
                                       :color-default (--init-color-pair charms/ll:COLOR_BLACK team-default-color-id)
                                       :color-hurting-pair-id *cur-available-color-pair-id*
                                       :color-hurting (--init-color-pair charms/ll:COLOR_BLACK team-reddish-color-id)
                                       :color-healing-pair-id *cur-available-color-pair-id*
                                       :color-healing (--init-color-pair charms/ll:COLOR_BLACK team-greenish-color-id)
                                       :spawn-locations (and config-spawn-locations
                                                             (let ((ret-arr (make-array (* 2 (length config-spawn-locations)) :element-type 'fixnum)))
                                                               (loop for cur-point in config-spawn-locations
                                                                     for i from 0 by 2
                                                                     for cur-x = (getf cur-point :x)
                                                                     for cur-y = (getf cur-point :y) do
                                                                 (progn
                                                                   (unless cur-x
                                                                     (return-from load-config (values :missing-required-key "No `:teams` > `:spawn-locations` > `:x` in config file")))
                                                                   (unless cur-y
                                                                     (return-from load-config (values :missing-required-key "No `:teams` > `:spawn-locations` > `:y` in config file")))
                                                                   (setf (aref ret-arr i) cur-x
                                                                         (aref ret-arr (1+ i)) cur-y)))
                                                               ret-arr))
                                       :random-spawn-location-seed (sb-ext:seed-random-state (or config-random-spawn-location-seed
                                                                                              0))
                                       :random-spawn-center (cons random-spawn-center-x random-spawn-center-y)
                                       :random-spawn-radius (or config-random-spawn-radius
                                                                10)
                                       :random-count (or config-random-count
                                                         5)
                                       :low-health-thres (or low-health-thres-in
                                                             +DEFAULT_TEAM_LOW_HEALTH_THRES+)
                                       :heal-min-diff (or heal-min-diff-in
                                                          +DEFAULT_NPC_HEAL_MIN_DIFF+)
                                       :aggression-balance (or aggression-balance-in
                                                               +DEFAULT_NPC_AGGRESSION_BALANCE+)
                                       :self-preserve-chance self-preserve-chance-in
                                       :wander-override-chance wander-override-chance-in))))))))))

      (setf (game-state-map-pad game-state-in)
            (charms/ll:newpad +MAP_WIDTH+ +MAP_HEIGHT+))

      (setf (game-state-map-chunks game-state-in)
            (create-chunks +CHUNKS_PER_COL+ +CHUNKS_PER_ROW+ +CHUNK_AREA+))

      (if map-file-path-in
        ;; recreate map-wall-data from `map-file-path-in` if it exists
        (let ((parsed-map-data (bmp-to-bit-array map-file-path-in)))
          (if (stringp parsed-map-data)
            (return-from load-config (values :misc-error (format nil "Error occurred while parsing `~A`: ~A" map-file-path-in parsed-map-data)))
            (setf (game-state-map-wall-data game-state-in)
                  parsed-map-data)))
        ;; generate new map data from `config-obj-in` if no map file is provided
        (setf (game-state-map-wall-data game-state-in)
              (generate-map-wall-data +MAP_WIDTH+ +MAP_HEIGHT+
                                      (game-state-map-terrain-type game-state-in)
                                      (game-state-map-terrain-seed game-state-in)
                                      (game-state-map-terrain-scale game-state-in))))

      (populate-map-pad game-state-in)

      (if entities-file-path-in
        ;; spawn from `entities-file-path-in` if it exists
        (let* ((entities-obj-in (parse-data-file entities-file-path-in))
               (cur-entity-id-in (getf entities-obj-in :cur-entity-id))
               (player-id-in (getf entities-obj-in :player-id))
               (entities-in (getf entities-obj-in :entities)))
          (dolist (cur-plist-entity entities-in)
            (spawn-entity-direct game-state-in (plist-to-entity cur-plist-entity)))
          (when player-id-in
            (setf (game-state-player-entity game-state-in) (svref (game-state-entities game-state-in)
                                                                  player-id-in)))
          (setf (game-state-cur-entity-id game-state-in)
                cur-entity-id-in))
        ;; spawn entities from `config-obj-in` if no entitites file is provided
        (init-spawn-entities game-state-in (or (getf config-obj-in :player-team)
                                               0))))
      (error (error-in)
        (return-from load-config (values :misc-error (format nil "Error occurred: ~A" error-in)))))
    (values nil nil))
)

(defparameter +MAP_SPAWN_RADIUS+ 10)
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
   ;; 2d array of bits (1 -> wall, 0 -> no-wall)
  (map-wall-data (make-array (list 0 0) :element-type 'bit)
                 :type (array bit (* *)))
  ;; 2d array of `map-chunks`
  (map-chunks (make-array (list 0 0) :element-type '(or null map-chunk) :initial-element nil)
              :type (array (or null map-chunk) (* *)))
  (map-pad nil :type (or null cffi:foreign-pointer))
  ;; these represent the top left corner of the map as the "camera"
  (cur-x 0 :type fixnum)
  (cur-y 0 :type fixnum)
  (redraw-whole-screen-p t :type boolean)
  (redraw-p nil :type boolean)
  (player-entity nil :type (or null entity)) ;; can be `nil`
  (entities (make-array #.+ENTITY_ID_MAX+ :element-type '(or null entity) :initial-element nil)
            :type (simple-array (or null entity) (#.+ENTITY_ID_MAX+)))
  (cur-entity-id 0 :type entity-id) ;; starts at 1+ this value

  (base-dir-path nil :type (or null pathname))

  (teams (make-array 0 :element-type '(or null team) :initial-element nil)
         :type (array (or null team) (*)))
  (tick-delta-time 1.0d0 :type double-float)
  (player-spawn-p nil :type boolean)
  (player-spawn-center nil :type (or null (cons fixnum fixnum)))
  (npc-behavior-random-seed nil :type (or null random-state))
  (map-terrain-type nil :type (or null string))
  (map-terrain-seed nil :type (or null fixnum))
  (map-terrain-scale nil :type (or null double-float))

  (paused nil :type boolean)
  ;; (first-tick-p t :type boolean)
)

(defun populate-map-pad (game-state-in)
  (let ((map-pad (game-state-map-pad game-state-in))
        (map-wall-data (game-state-map-wall-data game-state-in)))
    (loop for x from 0 below +MAP_WIDTH+ do
      (loop for y from 0 below +MAP_HEIGHT+ do
        (if (zerop (sbit map-wall-data y x))
          (progn
            (charms/ll:wattrset map-pad +FLOOR_COLOR_PAIR+)
            (charms/ll:mvwaddch map-pad y x +FLOOR_DEFAULT_CHAR_CODE+))
          (progn
            (charms/ll:wattrset map-pad +WALL_COLOR_PAIR+)
            (charms/ll:mvwaddch map-pad y x +WALL_DEFAULT_CHAR_CODE+))))))
)

;; if an error occurred while reloading:
;;   returns a string with an error message
;; else:
;;   returns `nil`
;; mutates `game-state-in` in-place
(defun shallow-reload-game-state (game-state-in)
  (let ((config-obj-in (parse-data-file (merge-pathnames +CONFIG_REL_FILE_PATH+ (game-state-base-dir-path game-state-in))))
        (prev-player-spawn-p (game-state-player-spawn-p game-state-in)))
    (handler-case (progn
      (let ((config-version-in (getf config-obj-in :config-version)))
        (unless config-version-in
          (return-from shallow-reload-game-state "Missing `:config-version` in config file"))
        (when (/= config-version-in +CONFIG_VERSION+)
          (return-from shallow-reload-game-state (format nil "Required config version is `~A`, found config version `~A` in file (read documentation on changes)"
                                                             +CONFIG_VERSION+ config-version-in))))
      (setf (game-state-player-spawn-p game-state-in)
            (getf config-obj-in :has-player))

      (when (game-state-player-entity game-state-in)
        (let ((player-team-id-in (getf config-obj-in :player-team)))
          (if player-team-id-in
            (setf (entity-team-id (game-state-player-entity game-state-in)) player-team-id-in)
            (setf (entity-team-id (game-state-player-entity game-state-in)) 0))))

      (let ((player-spawn-center-in (getf config-obj-in :player-spawn-center)))
        (if player-spawn-center-in
          (let ((spawn-center-x (getf player-spawn-center-in :x))
                (spawn-center-y (getf player-spawn-center-in :y)))
            (unless spawn-center-x
              (return-from shallow-reload-game-state "No `:player-spawn-center` > `:x` in config file"))
            (unless spawn-center-y
              (return-from shallow-reload-game-state "No `:player-spawn-center` > `:y` in config file"))
            (setf (game-state-player-spawn-center game-state-in)
                  (cons spawn-center-x spawn-center-y)))
          ;; default spawn pos
          (setf (game-state-player-spawn-center game-state-in)
                (cons 0 0))))

      (let ((tick-seconds-delay-in (getf config-obj-in :tick-seconds-delay)))
        (if tick-seconds-delay-in
          (setf (game-state-tick-delta-time game-state-in)
                  (* tick-seconds-delay-in internal-time-units-per-second))
          (setf (game-state-tick-delta-time game-state-in)
                  (float internal-time-units-per-second 1.0d0))))

      (let ((npc-behavior-random-seed-in (getf config-obj-in :npc-behavior-random-seed)))
        ;; SBCL locked
        (if npc-behavior-random-seed-in
          (setf (game-state-npc-behavior-random-seed game-state-in)
                (sb-ext:seed-random-state npc-behavior-random-seed-in))
          (setf (game-state-npc-behavior-random-seed game-state-in)
                (sb-ext:seed-random-state (get-universal-time)))))

      ;; (setf (game-state-map-terrain-type game-state-in)
      ;;         (getf config-obj-in :map-terrain-type)
      ;;       (game-state-map-terrain-seed game-state-in)
      ;;         (or (getf config-obj-in :map-terrain-seed)
      ;;             0)
      ;;       (game-state-map-terrain-scale game-state-in)
      ;;         (or (getf config-obj-in :map-terrain-scale)
      ;;             1.0d0))

      (let* ((config-teams (getf config-obj-in :teams))
             (teams-arr-in (game-state-teams game-state-in)))
        (unless config-teams
          (return-from shallow-reload-game-state "Missing `:teams` in config file"))

        ;; (setf (game-state-teams game-state-in) teams-arr-out)

        (loop for cur-config-team in config-teams
              for i from 0 do
          (let ((config-color-triple (getf cur-config-team :color))

                ;; (config-spawn-locations (getf cur-config-team :spawn-locations))
                ;; (config-random-spawn-location-seed (getf cur-config-team :random-spawn-location-seed))
                ;; (config-random-spawn-center (getf cur-config-team :random-spawn-center))
                ;; (config-random-spawn-radius (getf cur-config-team :random-spawn-radius))
                ;; (config-random-count (getf cur-config-team :random-count))

                (config-built-in-settings (getf cur-config-team :built-in-settings)))
            (unless config-color-triple
              (return-from shallow-reload-game-state "No `:teams` > `:color` in config file"))

            (let ((red-in (getf config-color-triple :r))
                  (green-in (getf config-color-triple :g))
                  (blue-in (getf config-color-triple :b))
                  ;; (random-spawn-center-x (if config-random-spawn-center
                  ;;                          (getf config-random-spawn-center :x)
                  ;;                          0))
                  ;; (random-spawn-center-y (if config-random-spawn-center
                  ;;                          (getf config-random-spawn-center :y)
                  ;;                          0))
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
                (return-from shallow-reload-game-state "No `:teams` > `:color` > `:r` in config file"))
              (unless blue-in
                (return-from shallow-reload-game-state "No `:teams` > `:color` > `:b` in config file"))
              (unless green-in
                (return-from shallow-reload-game-state "No `:teams` > `:color` > `:g` in config file"))
              ;; (unless random-spawn-center-x
              ;;   (return-from shallow-reload-game-state "No `:teams` > `:random-spawn-center` > `:x` in config file"))
              ;; (unless random-spawn-center-y
              ;;   (return-from shallow-reload-game-state "No `:teams` > `:random-spawn-center` > `:y` in config file"))

              (multiple-value-bind (r-default g-default b-default)
                  (color-255-to-1000 red-in green-in blue-in)
                (multiple-value-bind (r-reddish g-reddish b-reddish)
                    (color-reddish r-default g-default b-default)
                  (multiple-value-bind (r-greenish g-greenish b-greenish)
                      (color-greenish r-default g-default b-default)
                    (let* ((cur-team (aref teams-arr-in i))
                           (team-default-color-id (--init-override-color (team-color-default-id cur-team) r-default g-default b-default))
                           (team-reddish-color-id (--init-override-color (team-color-hurting-id cur-team) r-reddish g-reddish b-reddish))
                           (team-greenish-color-id (--init-override-color (team-color-healing-id cur-team) r-greenish g-greenish b-greenish)))
                      (setf (team-color-default cur-team) (--init-override-color-pair (team-color-default-pair-id cur-team) charms/ll:COLOR_BLACK team-default-color-id)
                            (team-color-hurting cur-team) (--init-override-color-pair (team-color-hurting-pair-id cur-team) charms/ll:COLOR_BLACK team-reddish-color-id)
                            (team-color-healing cur-team) (--init-override-color-pair (team-color-healing-pair-id cur-team) charms/ll:COLOR_BLACK team-greenish-color-id)
                            (team-low-health-thres cur-team) (or low-health-thres-in
                                                                 +DEFAULT_TEAM_LOW_HEALTH_THRES+)
                            (team-heal-min-diff cur-team) (or heal-min-diff-in
                                                              +DEFAULT_NPC_HEAL_MIN_DIFF+)
                            (team-aggression-balance cur-team) (or aggression-balance-in
                                                                   +DEFAULT_NPC_AGGRESSION_BALANCE+)
                            (team-self-preserve-chance cur-team) self-preserve-chance-in
                            (team-wander-override-chance cur-team) wander-override-chance-in)))))))))
        ;; maybe spawn player (player-spawn-p was `nil` before but is non-`nil` now
        (when (and (not prev-player-spawn-p)
                   (game-state-player-spawn-p game-state-in))
          (maybe-spawn-player game-state-in
                              (or (getf config-obj-in :player-team)
                                  0)
                              (car (game-state-player-spawn-center game-state-in))
                              (cdr (game-state-player-spawn-center game-state-in))))
        ;; kill and remove player (player-spawn-p is `nil` and there is an alive player)
        (let ((player-entity (game-state-player-entity game-state-in)))
          (when (and player-entity
                     (not (game-state-player-spawn-p game-state-in)))
            (setf (entity-health player-entity)
                  0)
            (visual-update-entity game-state-in player-entity)
            (maybe-remove-dead-entity game-state-in player-entity))))
      (error (error-in)
        (return-from shallow-reload-game-state (format nil "[ERROR] >> ~A" error-in)))))

  nil
)

;; returns an new `game-state` from the `map-data.bmp` and `config.data.lisp`
;;      or a string containing the error message if an error occurred
(defun load-existing-config-data (base-dir-path-in ignore-save-data-p)
  (let* ((config-path-in (merge-pathnames +CONFIG_REL_FILE_PATH+ base-dir-path-in))
         (map-path-in (merge-pathnames +MAP_REL_FILE_PATH+ base-dir-path-in))
         (entities-path-in (merge-pathnames +ENTITIES_REL_FILE_PATH+ base-dir-path-in))
         (ret-game-state (make-game-state)))
    ;; read config from disk
    (multiple-value-bind (error-keyword error-str)
        (load-config (pathname base-dir-path-in) config-path-in
                     (if ignore-save-data-p
                       nil
                       (and (probe-file map-path-in) map-path-in))
                     (if ignore-save-data-p
                       nil
                       (and (probe-file entities-path-in) entities-path-in))
                     ret-game-state)
      (when error-keyword
        (return-from load-existing-config-data error-str)))
    ret-game-state)
)

(declaim (inline game-state-running-p))
(defun game-state-running-p (game-state-in)
  (and game-state-in (not (game-state-paused game-state-in)))
)
