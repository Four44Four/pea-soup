(in-package #:pea-soup)

(defconstant +REFRESH_FPS+ 15)
(defconstant +REFRESH_DELTA_TIME+ (float (/ internal-time-units-per-second +REFRESH_FPS+)
                                         1.0f0))

(defvar +BASE_DIR+ nil)
(defparameter *lisp-source-dir* (asdf:system-source-directory :pea-soup))

(cffi:defcfun ("setlocale" --setlocale) :string
  (category :int)
  (locale :string))

#+windows
(progn
  (fmakunbound 'charms/ll:endwin)
  (cffi:defcfun ("endwin_u32_4400" charms/ll:endwin) :int))

(defun ensure-trailing-slash (str-in)
  (if (and (> (length str-in) 0)
           (char= (char str-in (1- (length str-in)))
                  #\/))
    str-in
    (concatenate 'string str-in "/"))
)

(defun init-base-dir ()
  ;; (let ((appdir-in (uiop:getenv "APPDIR")))
  ;;   (setq +BASE_DIR+ (if appdir-in
  ;;                      ;; (merge-pathnames "/" appdir-in)
  ;;                      (ensure-trailing-slash appdir-in)
  ;;                      (uiop:getcwd))))

  ;; SBCL only
  (let ((appdir-path (uiop:getenv "APPDIR")))
    (setq +BASE_DIR+ (cond
                       ((and appdir-path (plusp (length appdir-path)))
                         (ensure-trailing-slash appdir-path))
                       ;; running via SBCL CLI
                       ((member (pathname-name sb-ext:*runtime-pathname*)
                                '("sbcl" "sbcl.exe")
                                :test #'string-equal)
                         *lisp-source-dir*)
                       (t
                         (uiop:pathname-directory-pathname (truename sb-ext:*runtime-pathname*))))))
)

(declaim (inline handle-input-chars))
(defun handle-input-chars (first-input-char-code-in get-next-char-code-fn
                           viewport-width-in viewport-height-in)
  (if *active-ui-state*
    (handle-ui-input-chars first-input-char-code-in get-next-char-code-fn *active-ui-state*)
    (handle-game-input-chars first-input-char-code-in get-next-char-code-fn
                             viewport-width-in viewport-height-in))
)

(defun main ()
  (init-base-dir)

  ;; (format t "~& >>>> ~A~%" +BASE_DIR+)

  (sdl2:make-this-thread-main
    #'(lambda ()
      (sdl2:with-init (:audio :timer)
        (with-loaded-audio (+BASE_DIR+)
          (--setlocale 6 "")
          (charms:with-curses ()
            (charms/ll:curs-set 0)
            (charms:disable-echoing)
            #+windows
              (charms:enable-extra-keys charms:*standard-window*)
            (charms:enable-raw-input :interpret-control-characters t)
            (charms:enable-non-blocking-mode charms:*standard-window*)

            (init-base-colors)
            (init-menus-elements +BASE_DIR+)

            (handler-case
              (let* ((main-window charms:*standard-window*)
                     (main-window-ptr (charms::window-pointer main-window))
                     (get-next-char-code-fn #'(lambda ()
                                              (charms/ll:wgetch main-window-ptr)))
                     (last-frame-time (get-internal-real-time))
                     (last-win-width 0)
                     (last-win-height 0))

                ;; initial render
                (render-ui-state main-window-ptr *active-ui-state*)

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

                            ;; reset `redraw-whole-screen-p` + `redraw-p`
                            (when (game-state-running-p *active-game-state*)
                              (setf (game-state-redraw-whole-screen-p *active-game-state*) nil
                                    (game-state-redraw-p *active-game-state*) nil))

                            (run-or-update-async-timers)

                            (when resized-p
                              #+windows
                                (charms/ll:resize-term cur-win-height cur-win-width)
                              (charms/ll:wclear main-window-ptr)
                              (charms/ll:clearok main-window-ptr 1)
                              (charms/ll:wnoutrefresh main-window-ptr))

                            ;; drain queued input
                            (let ((input-p nil))
                              (loop for cur-char-code = (funcall get-next-char-code-fn)
                                    while (/= -1 cur-char-code) do
                                      (setq input-p t)
                                      (handle-input-chars cur-char-code get-next-char-code-fn
                                                          viewport-width viewport-height))

                              ;; rerender UI whenever input occurs
                              (when (and input-p *active-ui-state*)
                                (render-ui-state main-window-ptr *active-ui-state*))

                              ;; move map camera position if the player moves or the viewport resizes
                              (when (game-state-running-p *active-game-state*)
                                (let ((player-entity (game-state-player-entity *active-game-state*))
                                      (max-cam-map-x (1- (- +MAP_WIDTH+ viewport-width)))
                                      (max-cam-map-y (1- (- +MAP_HEIGHT+ viewport-height))))
                                  (when (and player-entity
                                             (or (game-state-first-frame-p *active-game-state*)
                                                 resized-p
                                                 (game-state-redraw-whole-screen-p *active-game-state*)))
                                    (setf (game-state-cur-x *active-game-state*) (clamp (- (entity-map-x player-entity) (ash viewport-width -1))
                                                                                        0
                                                                                        max-cam-map-x)
                                          (game-state-cur-y *active-game-state*) (clamp (- (entity-map-y player-entity) (ash viewport-height -1))
                                                                                        0
                                                                                        max-cam-map-x))))))

                            (when (game-state-running-p *active-game-state*)
                              (when (or (game-state-first-frame-p *active-game-state*)
                                        (game-state-redraw-whole-screen-p *active-game-state*)
                                        resized-p)
                                (when (game-state-first-frame-p *active-game-state*)
                                  (setf (game-state-first-frame-p *active-game-state*) nil)
                                  (on-first-game-frame viewport-width viewport-height))
                                ;; redraw entire pad
                                (charms/ll:pnoutrefresh (game-state-map-pad *active-game-state*)
                                                        (game-state-cur-y *active-game-state*)
                                                        (game-state-cur-x *active-game-state*)
                                                        0 0
                                                        viewport-height viewport-width)
                                (setf (game-state-redraw-p *active-game-state*)
                                      t))
                              (when (game-state-redraw-p *active-game-state*)
                                (charms/ll:doupdate)))

                            ))))
                    (sdl2:delay 1))))
              (error (error-in)
                ;; (format t "~&[ERROR] >> ~A~%" error-in)
                (print-to-log-file "~%~A~%" error-in)
                #+sbcl
                  (print-to-log-file "~%~A~%" (with-output-to-string (strm-out)
                                                (sb-debug:backtrace 100 strm-out)))))
  )))))
)
