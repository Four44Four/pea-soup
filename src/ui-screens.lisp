(in-package #:pea-soup)

(defvar *main-menu-ui-state* (make-ui-state))
(defvar *saved-games-menu-ui-state* (make-ui-state))
(defvar *saved-games-menu-reset-element-count* 0)
(defvar *new-game-menu-ui-state* (make-ui-state))
;; (defvar *game-data-menu-ui-state* (make-ui-state))
(defvar *pause-menu-ui-state* (make-ui-state))

(defvar *notify-text-element* (make-ui-element
                                :type :text
                                :x 1 :y 7 ;; starts on main-menu
                                :width 0 :height 1
                                :focusable-p nil))
(defvar *create-new-game-base-dir-text-buffer* (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))

;; can be a `**-ui-state*` or `nil` (if not displaying a ui)
(defvar *active-ui-state* *main-menu-ui-state*)

(defparameter +SAVED_GAMES_DIR_PATH+ "~/pea-soup-save-data/")
(defparameter +DEFAULT_GAME_FOLDER_NAME+ "untitled_game")

;; IMPORTANT: use this instead of `setq`ing `*active-ui-state* directly`
(defun set-active-ui-state (ui-state-in notify-text-element-y)
  (setf (ui-element-y *notify-text-element*) notify-text-element-y
        (ui-element-width *notify-text-element*) 0
        (ui-element-text *notify-text-element*) "")

  (setq *active-ui-state* ui-state-in)
)

;; returns `nil` if `dir-path-in` is a folder that already exists
;;      or non-`nil` if `dir-path-in` doesn't exist
;; creates the folder at `dir-path-in` if it does not already exist
(defun create-default-game-files (dir-path-in)
  (let ((config-file-dst-path (merge-pathnames +CONFIG_REL_FILE_PATH+ dir-path-in)))
    (multiple-value-bind (created-path created-p)
        (ensure-directories-exist config-file-dst-path)
      (when created-p
        (uiop:copy-file (merge-pathnames +CONFIG_REL_FILE_PATH+ +BASE_DIR+)
                        config-file-dst-path)
        t)))
)

(defun create-game (cur-dir-path init-game-files-p)
  (handler-case
    ;; create the default game files
    (let ((create-default-files-res (and init-game-files-p
                                         (create-default-game-files cur-dir-path))))
      (if (or (not init-game-files-p)
              create-default-files-res)
        ;; immediately start playing it
        (let ((init-game-state-res ;(init-game-state cur-dir-path)
                                   (load-existing-config-data cur-dir-path t)))
          (if (stringp init-game-state-res)
            ;; failure: display the error message
            (let ((display-str (concatenate 'string "[ERROR] >> " init-game-state-res)))
              (setf (ui-element-text *notify-text-element*) display-str
                    (ui-element-width *notify-text-element*) (length display-str))
              (print-to-log-file "~%~A~%" display-str))
            ;; success: use the initialized game-state
            (progn
              (incf game-id)
              (set-active-ui-state nil 0)
              (setq *active-game-state* init-game-state-res)
              ;; (populate-map-pad *active-game-state*)
              (start-async-timer (format nil "entities tick ~A" game-id)
                                 :delay-time (game-state-tick-delta-time *active-game-state*)
                                 :callback-fn #'(lambda ()
                                                (tick-all-entities))
                                 :repeat-p t))))
        ;; handle target directory already existing
        (let ((display-str (concatenate 'string "[ERROR] >> Directory `" cur-dir-path "` already exists !")))
          (setf (ui-element-text *notify-text-element*) display-str
                (ui-element-width *notify-text-element*) (length display-str))
          (print-to-log-file "~%~A~%" display-str))))
    (error (error-in)
      ;; handle creating game failure
      (let ((display-str (format nil "[ERROR] >> ~A" error-in)))
        (setf (ui-element-text *notify-text-element*) display-str
              (ui-element-width *notify-text-element*) (length display-str))
        (print-to-log-file "~%~A~%" display-str))))
)

(defun go-to-saved-games-ui-state ()
  (let ((load-game-buttons-start-y 5)
        ;; read `+SAVED_GAMES_DIR_PATH+` (create it if missing)
        (dir-files-data (get-dir-subdir-names-or-create +SAVED_GAMES_DIR_PATH+)))
    (setf (fill-pointer (ui-state-elements *saved-games-menu-ui-state*))
          *saved-games-menu-reset-element-count*)
    ;; use the returned files to create each button to load a saved game when interacted with
    (loop for i from 0 below (length dir-files-data) do
      (let ((i-captured i))
      (vector-push-extend (make-ui-element
                            :type :button
                            :x 1 :y (+ i load-game-buttons-start-y)
                            :width 40 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text (car (aref dir-files-data i))
                            :action #'(lambda ()
                                      (print-to-log-file "~&~A :: ~A~%" dir-files-data i-captured)
                                      (let ((loaded-game-state-res (load-existing-config-data (cdr (aref dir-files-data i-captured)) nil)))
                                        (if (stringp loaded-game-state-res)
                                          ;; handle loading failure
                                          (let ((display-str (concatenate 'string "[ERROR] >> " loaded-game-state-res)))
                                            (setf (ui-element-text *notify-text-element*) display-str
                                                  (ui-element-width *notify-text-element*) (length display-str))
                                            (print-to-log-file "~%~A~%" display-str))
                                          ;; handle loading success
                                          (progn
                                            (incf game-id)
                                            (set-active-ui-state nil 0)
                                            (setq *active-game-state* loaded-game-state-res)
                                            (start-async-timer (format nil "entities tick ~A" game-id)
                                                               :delay-time (game-state-tick-delta-time *active-game-state*)
                                                               :callback-fn #'(lambda ()
                                                                              (tick-all-entities))
                                                               :repeat-p t))))))
        (ui-state-elements *saved-games-menu-ui-state*)))))
  (set-active-ui-state *saved-games-menu-ui-state*
                       3)
)

(defun update-create-new-game-base-dir-text-buffer ()
  (let* ((prefilled-str (namestring (get-unique-filename +SAVED_GAMES_DIR_PATH+ +DEFAULT_GAME_FOLDER_NAME+ nil t)))
         (prefilled-str-length (length prefilled-str)))
    ;; expand `*create-new-game-base-dir-text-buffer*` if it is too small
    (when (> prefilled-str-length (array-total-size *create-new-game-base-dir-text-buffer*))
      (adjust-array *create-new-game-base-dir-text-buffer* prefilled-str-length))
    ;; move `*create-new-game-base-dir-text-buffer*`'s fill-pointer to the new end
    (setf (fill-pointer *create-new-game-base-dir-text-buffer*)
          prefilled-str-length)
    (replace *create-new-game-base-dir-text-buffer*
             prefilled-str))
)

(defun init-menus-elements ()
  ;; main menu
  (let* ((header-text     (make-ui-element
                            :type :text
                            :x 1 :y 1
                            :width 20 :height 1
                            :text "PEA SOUP [main menu]"
                            :focusable-p nil))
         (new-game-button (make-ui-element
                            :type :button
                            :x 1 :y 3
                            :width 12 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "New game"
                            :action #'(lambda ()
                                      (set-active-ui-state *new-game-menu-ui-state*
                                                           6)
                                      (setf (ui-state-focused-element-idx *new-game-menu-ui-state*)
                                            1)
                                      (update-create-new-game-base-dir-text-buffer))))
         (saves-button    (make-ui-element
                            :type :button
                            :x 1 :y 4
                            :width 12 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Saved games"
                            :action #'(lambda ()
                                      (go-to-saved-games-ui-state))))
         (close-button    (make-ui-element
                            :type :button
                            :x 1 :y 5
                            :width 12 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Close"
                            :action #'(lambda ()
                                      (sdl2:push-event :quit)))))
    (vector-push-extend header-text (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend new-game-button (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend saves-button (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend close-button (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend *notify-text-element* (ui-state-elements *main-menu-ui-state*))
    (setf (ui-state-focused-element-idx *main-menu-ui-state*)
          1))

  ;; pause menu
  (let* ((resume-button   (make-ui-element
                            :type :button
                            :x 1 :y 1
                            :width 20 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Resume"
                            :action #'(lambda ()
                                      (set-active-ui-state nil 0)
                                      (setf (game-state-paused *active-game-state*)
                                            nil)
                                      (incf game-id)
                                      (start-async-timer (format nil "entities tick ~A" game-id)
                                                         :delay-time (game-state-tick-delta-time *active-game-state*)
                                                         :callback-fn #'(lambda ()
                                                                        (tick-all-entities))
                                                         :repeat-p t)
                                      (setf (game-state-redraw-whole-screen-p *active-game-state*)
                                            t)
                                      ;; update all entities on `*active-game-state*` in case colors or another visual thing changed due to a config reload
                                      (loop for cur-entity across (game-state-entities *active-game-state*)
                                            for cur-entity-id upfrom 0
                                            when cur-entity do
                                        (visual-update-entity *active-game-state* cur-entity)))))
         (save-game-button
                          (make-ui-element
                            :type :button
                            :x 1 :y 2
                            :width 20 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Save game"
                            :action #'(lambda ()
                                      (handler-case
                                        (let ((entities-file-path (merge-pathnames +ENTITIES_REL_FILE_PATH+ (game-state-base-dir-path *active-game-state*)))
                                              (map-file-path (merge-pathnames +MAP_REL_FILE_PATH+ (game-state-base-dir-path *active-game-state*))))
                                          ;; serialize entities (including player) into `entities.data.lisp`
                                          ;; (:cur-entity-id <id>
                                          ;;  :player-id <id-or-`nil`>
                                          ;;  :entities ((:id <n> :map-x <x> :map-y <y> :team-id <t> :chunk-active-tiles-idx <c> :state <s> :health <h> :prev-map-x <px> :prev-map-y <py> :prev-display-wall-p <pdw>)
                                          ;;             (:id <n> :map-x <x> :map-y <y> :team-id <t> :chunk-active-tiles-idx <c> :state <s> :health <h> :prev-map-x <px> :prev-map-y <py> :prev-display-wall-p <pdw>)
                                          ;;             (:id <n> :map-x <x> :map-y <y> :team-id <t> :chunk-active-tiles-idx <c> :state <s> :health <h> :prev-map-x <px> :prev-map-y <py> :prev-display-wall-p <pdw>)
                                          ;;             ...))
                                          (create-data-file entities-file-path
                                                            t
                                                            (list :cur-entity-id (game-state-cur-entity-id *active-game-state*)
                                                                  :player-id (let ((player-entity (game-state-player-entity *active-game-state*)))
                                                                               (when player-entity
                                                                                 (entity-id player-entity)))
                                                                  :entities (let ((ret-list '()))
                                                                             (loop for cur-entity across (game-state-entities *active-game-state*)
                                                                                   for cur-entity-id upfrom 0
                                                                                   when cur-entity do
                                                                               (push (entity-to-plist cur-entity)
                                                                                     ret-list))
                                                                              (nreverse ret-list))))
                                          ;; serialize map into `map-data.bmp`
                                          (bit-array-to-bmp (game-state-map-wall-data *active-game-state*)
                                                            map-file-path)
                                          ;; display successful save message
                                          (let ((display-str (format nil "Saved successfully to `~A` and `~A` !" entities-file-path map-file-path)))
                                            (setf (ui-element-text *notify-text-element*) display-str
                                                  (ui-element-width *notify-text-element*) (length display-str))
                                            (print-to-log-file "~%~A~%" display-str)))
                                        (error (error-in)
                                          (let ((display-str (format nil "[ERROR] >> ~A" error-in)))
                                            (setf (ui-element-text *notify-text-element*) display-str
                                                  (ui-element-width *notify-text-element*) (length display-str))
                                            (print-to-log-file "~%~A~%" display-str)))))))
         (reload-config-button
                          (make-ui-element
                            :type :button
                            :x 1 :y 3
                            :width 20 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Reload config file"
                            :action #'(lambda ()
                                      ;; no need to restart "entities tick" async timer event as resuming the game will start it anyways (it is already cancelled)
                                      (let* ((reload-error (shallow-reload-game-state *active-game-state*))
                                             (display-str (if reload-error
                                                            (concatenate 'string "[ERROR] >> " reload-error)
                                                            "Reloaded game successfully !")))
                                        (setf (ui-element-text *notify-text-element*) display-str
                                              (ui-element-width *notify-text-element*) (length display-str))
                                        (when reload-error
                                          (print-to-log-file "~%~A~%" display-str))))))
         (reset-to-config-button
                          (make-ui-element
                            :type :button
                            :x 1 :y 4
                            :width 20 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Reset to config"
                            :action #'(lambda ()
                                      (create-game (game-state-base-dir-path *active-game-state*)
                                                   nil))))
         (exit-button     (make-ui-element
                            :type :button
                            :x 1 :y 5
                            :width 20 :height 1
                            :color-pair +WHITE_BG_COLOR_PAIR+
                            :text "Exit"
                            :action #'(lambda ()
                                      (setq *active-game-state* nil)
                                      (cancel-async-timer (format nil "entities tick ~A" game-id))
                                      (set-active-ui-state *main-menu-ui-state* 7)))))
    (vector-push-extend resume-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend save-game-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend reload-config-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend reset-to-config-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend exit-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend *notify-text-element* (ui-state-elements *pause-menu-ui-state*)))

  ;; saved games menu
  (let* ((back-button (make-ui-element
                        :type :button
                        :x 1 :y 1
                        :width 12 :height 1
                        :text "Back"
                        :color-pair +WHITE_BG_COLOR_PAIR+
                        :action #'(lambda ()
                                  (set-active-ui-state *main-menu-ui-state* 7)))))
    (vector-push-extend back-button (ui-state-elements *saved-games-menu-ui-state*))
    (vector-push-extend *notify-text-element* (ui-state-elements *saved-games-menu-ui-state*))
    (setq *saved-games-menu-reset-element-count* (length (ui-state-elements *saved-games-menu-ui-state*))))

  ;; new game menu
  (let* ((enter-path-text         (make-ui-element
                                    :type :text
                                    :x 1 :y 1
                                    :width 21 :height 1
                                    :focusable-p nil
                                    :color-pair +WHITE_FG_COLOR_PAIR+
                                    :text "Enter save base path:"))
         (base-dir-path-input-box (make-ui-element
                                    :type :input-box
                                    :x 1 :y 2
                                    :width 40 :height 1
                                    :color-pair +WHITE_BG_COLOR_PAIR+
                                    :text-buffer *create-new-game-base-dir-text-buffer*))

         (create-and-play-button  (make-ui-element
                                    :type :button
                                    :x 1 :y 4
                                    :width 6 :height 1
                                    :color-pair +WHITE_BG_COLOR_PAIR+
                                    :text "Create and play"
                                    :action #'(lambda ()
                                              (create-game (ui-element-text-buffer base-dir-path-input-box)
                                                           t))))
         (create-and-edit-button  (make-ui-element
                                    :type :button
                                    :x 8 :y 4
                                    :width 15 :height 1
                                    :color-pair +WHITE_BG_COLOR_PAIR+
                                    :text "Create and Edit"
                                    :action #'(lambda ()
                                              (let* ((cur-dir-path (ui-element-text-buffer base-dir-path-input-box))
                                                     (create-default-files-res (create-default-game-files cur-dir-path)))
                                                (if create-default-files-res
                                                  ;; to saves + open the config file in OS editor if no errors
                                                  (progn
                                                    (setq *active-ui-state* *saved-games-menu-ui-state*)
                                                    (open-in-default-editor (merge-pathnames +CONFIG_REL_FILE_PATH+
                                                                                             cur-dir-path)))
                                                  ;; handle error
                                                  (let ((display-str (concatenate 'string "[ERROR] >> Directory `" cur-dir-path "` already exists !")))
                                                    (setf (ui-element-text *notify-text-element*) display-str
                                                          (ui-element-width *notify-text-element*) (length display-str))
                                                    (print-to-log-file "~%~A~%" display-str)))))))
         (back-button             (make-ui-element
                                    :type :button
                                    :x 25 :y 4
                                    :width 4 :height 1
                                    :color-pair +WHITE_BG_COLOR_PAIR+
                                    :text "Back"
                                    :action #'(lambda ()
                                              (set-active-ui-state *main-menu-ui-state* 7)))))
    (vector-push-extend enter-path-text (ui-state-elements *new-game-menu-ui-state*))
    (vector-push-extend base-dir-path-input-box (ui-state-elements *new-game-menu-ui-state*))
    (vector-push-extend create-and-play-button (ui-state-elements *new-game-menu-ui-state*))
    (vector-push-extend create-and-edit-button (ui-state-elements *new-game-menu-ui-state*))
    (vector-push-extend back-button (ui-state-elements *new-game-menu-ui-state*))
    (vector-push-extend *notify-text-element* (ui-state-elements *new-game-menu-ui-state*)))
)

(defun pause-game-state ()
  (set-active-ui-state *pause-menu-ui-state*
                       7)
  (setf (game-state-paused *active-game-state*)
        t)
  (cancel-async-timer (format nil "entities tick ~A" game-id))
)
