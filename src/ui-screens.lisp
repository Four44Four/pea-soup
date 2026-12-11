(in-package #:pea-soup)

(defvar *main-menu-ui-state* (make-ui-state))
;; (defvar *saves-menu-ui-state* (make-ui-state))
;; (defvar *game-data-menu-ui-state* (make-ui-state))
(defvar *pause-menu-ui-state* (make-ui-state))

;; can be a `**-ui-state*` or `nil` (if not displaying a ui)
(defvar *active-ui-state* *main-menu-ui-state*)
(defvar *pre-pause-player-spawn-p* nil)

;; IMPORTANT: use this instead of `setq`ing `*active-ui-state* directly`
(defun set-active-ui-state (ui-state-in)
  (when ui-state-in
    (let ((default-elements-length-in (ui-state-default-elements-length ui-state-in)))
      (setf (fill-pointer (ui-state-elements ui-state-in))
            default-elements-length-in)
      (adjust-array (ui-state-elements ui-state-in)
                    default-elements-length-in)))

  (setq *active-ui-state* ui-state-in)
)

;; TODO: replace `base-dir-path-in` with the file path of the currently active game for each `:action` callback
(defun init-menus-elements (base-dir-path-in)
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
                            :text "New game"
                            :action #'(lambda ()
                                      (let ((init-game-state-res (init-game-state base-dir-path-in)))
                                        (if (stringp init-game-state-res)
                                          ;; failure: display the error message
                                          (let ((display-str (concatenate 'string "[ERROR] >> " init-game-state-res)))
                                            (vector-push-extend (make-ui-element
                                                                  :type :text
                                                                  :x 1 :y 5
                                                                  :focusable-p nil
                                                                  :width (length display-str) :height 1
                                                                  :text display-str)
                                              (ui-state-elements *main-menu-ui-state*))
                                            (print-to-log-file "~%~A~%" display-str))
                                          ;; success: use the initialized game-state
                                          (progn
                                            (incf game-id)
                                            (set-active-ui-state nil)
                                            (setq *active-game-state* init-game-state-res)
                                            (populate-map-pad *active-game-state*)
                                            (start-async-timer (format nil "entities tick ~A" game-id)
                                                               :delay-time (game-state-tick-delta-time *active-game-state*)
                                                               :callback-fn #'(lambda ()
                                                                              (tick-all-entities))
                                                               :repeat-p t)))))))
         (exit-button     (make-ui-element
                            :type :button
                            :x 1 :y 4
                            :width 12 :height 1
                            :text "Exit"
                            :action #'(lambda ()
                                      (sdl2:push-event :quit)))))
    (vector-push-extend header-text (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend new-game-button (ui-state-elements *main-menu-ui-state*))
    (vector-push-extend exit-button (ui-state-elements *main-menu-ui-state*))
    (setf (ui-state-focused-element-idx *main-menu-ui-state*)
          1)
    (setf (ui-state-default-elements-length *main-menu-ui-state*)
          (length (ui-state-elements *main-menu-ui-state*))))

  ;; pause menu
  (let* ((resume-button   (make-ui-element
                            :type :button
                            :x 1 :y 1
                            :width 20 :height 1
                            :text "Resume"
                            :action #'(lambda ()
                                      (set-active-ui-state nil)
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
                                      ;; maybe spawn player (player-spawn-p was `nil` before but is non-`nil` now
                                      (when (and (not *pre-pause-player-spawn-p*)
                                                 (game-state-player-spawn-p *active-game-state*))
                                        (maybe-spawn-player *active-game-state*
                                                            (car (game-state-player-spawn-center *active-game-state*))
                                                            (cdr (game-state-player-spawn-center *active-game-state*))))
                                      ;; kill and remove player (player-spawn-p is `nil` and there is an alive player)
                                      (let ((player-entity (game-state-player-entity *active-game-state*)))
                                        (when (and player-entity
                                                   (not (game-state-player-spawn-p *active-game-state*)))
                                          (setf (entity-health player-entity)
                                                0)
                                          (visual-update-entity *active-game-state* player-entity)
                                          (maybe-remove-dead-entity *active-game-state* player-entity)))
                                      ;; update all entities on `*active-game-state*` in case colors or another visual thing changed due to a config reload
                                      (loop for cur-entity across (game-state-entities *active-game-state*)
                                            for cur-entity-id upfrom 0
                                            when cur-entity do
                                        (visual-update-entity *active-game-state* cur-entity)))))
         (reload-config-button
                          (make-ui-element
                            :type :button
                            :x 1 :y 2
                            :width 20 :height 1
                            :text "Reload config file"
                            :action #'(lambda ()
                                      ;; no need to restart "entities tick" async timer event as resuming the game will start it anyways (it is already cancelled)
                                      (let* ((reload-error (shallow-reload-game-state base-dir-path-in *active-game-state*))
                                             (display-str (if reload-error
                                                            (concatenate 'string "[ERROR] >> " reload-error)
                                                            "Reloaded game successfully !")))
                                        (vector-push-extend (make-ui-element
                                                              :type :text
                                                              :x 1 :y 4
                                                              :focusable-p nil
                                                              :width (length display-str) :height 1
                                                              :text display-str)
                                          (ui-state-elements *pause-menu-ui-state*))
                                        (when reload-error
                                          (print-to-log-file "~%~A~%" display-str))))))
         (exit-button     (make-ui-element
                            :type :button
                            :x 1 :y 3
                            :width 20 :height 1
                            :text "Exit"
                            :action #'(lambda ()
                                      (setq *active-game-state* nil)
                                      (cancel-async-timer (format nil "entities tick ~A" game-id))
                                      (set-active-ui-state *main-menu-ui-state*)))))
    (vector-push-extend resume-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend reload-config-button (ui-state-elements *pause-menu-ui-state*))
    (vector-push-extend exit-button (ui-state-elements *pause-menu-ui-state*))
    (setf (ui-state-default-elements-length *pause-menu-ui-state*)
          (length (ui-state-elements *pause-menu-ui-state*))))
)

(defun pause-game-state ()
  (setq *pre-pause-player-spawn-p* (game-state-player-spawn-p *active-game-state*))
  (set-active-ui-state *pause-menu-ui-state*)
  (setf (game-state-paused *active-game-state*)
        t)
  (cancel-async-timer (format nil "entities tick ~A" game-id))
)
