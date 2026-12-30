(in-package :lem-media)

;;; ffmpeg gives the pictures and mpv plays the sound.  A thread waits for the moment of each
;;; picture and turns it into sixel; the editor thread writes it, so it never mixes with
;;; the text of Lem.  When the computer is slow, pictures are left out and the sound goes on.

(defvar *video-width* 800 "The most pixels of width for a video.  Fewer is faster.")
(defvar *video-fps* 12 "Pictures for each second.")
(defvar *window-video-width* 1280 "The same in the window of Lem, which is faster than a terminal.")
(defvar *window-video-fps* 30)

(defstruct player
  sound socket-path socket pending paused
  (position 0.0d0) (since (now))        ; the clock: it was at POSITION at the time SINCE
  (rest-until 0d0)                      ; in a window: no new picture before this moment
  (jump 0))                             ; grows with each jump, so the pictures start again

(defvar *players* (make-hash-table) "media -> player")

(defun player (media) (gethash media *players*))

(defun now () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun clock (player)
  (if (player-paused player) (player-position player)
      (+ (player-position player) (- (now) (player-since player)))))

(defun set-clock (player position)
  (setf (player-position player) (max 0d0 (float position 1d0)) (player-since player) (now)))

;;; mpv

(defun socket-name ()
  (format nil "~A/lem-media-~36R" (string-right-trim "/" (or (uiop:getenv "XDG_RUNTIME_DIR") "/tmp"))
          (random (expt 36 10) (make-random-state t))))

(defun start-sound (path socket)
  (when (program-p "mpv")
    (uiop:launch-program (list "mpv" "--no-config" "--no-terminal" "--no-video" (format nil "--input-ipc-server=~A" socket) "--" path)
                         :output nil :error-output nil :input nil)))

(defun tell (player &rest words)
  "Send a command to mpv.  True if it went."
  (ignore-errors
   (let ((socket (or (player-socket player)
                     (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
                       (sb-bsd-sockets:socket-connect socket (player-socket-path player))
                       (setf (player-socket player) socket)))))
     (sb-bsd-sockets:socket-send
      socket (format nil "{\"command\":[~{~A~^,~}]}~%" (mapcar (lambda (w) (if (stringp w) (format nil "\"~A\"" w) (princ-to-string w))) words)) nil)
     t)))

(defun sound-position (player)
  "Where the sound is, in seconds, or NIL."
  (when (tell player "get_property" "time-pos")
    (ignore-errors
     (let ((stream (sb-bsd-sockets:socket-make-stream (player-socket player) :input t :buffering :none :timeout 0.2 :external-format :utf-8 :auto-close nil)))
       (loop :repeat 20
             :for line := (read-line stream nil)
             :while line
             :do (ppcre:register-groups-bind (whole) ("\"data\":(\\d+(?:\\.\\d+)?)" line)
                   (return (let ((*read-default-float-format* 'double-float)) (float (let ((*read-eval* nil)) (read-from-string whole)) 1d0)))))))))

;;; pictures

(defun video-size (path)
  (ppcre:register-groups-bind (w h)
      ("(\\d+)x(\\d+)" (run "ffprobe" "-v" "error" "-select_streams" "v:0" "-show_entries" "stream=width,height" "-of" "csv=s=x:p=0" path))
    (list (parse-integer w) (parse-integer h))))

(defun start-pictures (path position width height fps format)
  (uiop:launch-program (list "ffmpeg" "-v" "error" "-nostdin" "-ss" (format nil "~,3F" position) "-i" path "-an" "-sn"
                             "-vf" (format nil "fps=~D,scale=~D:~D:flags=fast_bilinear" fps width height)
                             "-pix_fmt" format "-f" "rawvideo" "-")
                       :output :stream :error-output nil :input nil :element-type '(unsigned-byte 8)))

(defun draw-frame (player)
  "Lem draws all its window for each picture, so a video never takes more than half of the time."
  (let ((start (now)) (wait (lem/common/timer:get-next-timer-timing-ms)))
    ;; Lem runs what waits for a quiet moment when no event comes for a while.
    ;; A video sends events all the time, so that has to be done here.
    (when (and wait (<= wait 0)) (lem/common/timer:update-idle-timers))
    (redraw-display)
    (let ((end (now))) (setf (player-rest-until player) (+ end (- end start) -0.01d0)))))

(defun play-pictures (media player width height)
  "Show the pictures at their time until the end or until the player is gone.  Runs in its own thread."
  (let* ((window-p (window-frontend-p)) (fps (if window-p *window-video-fps* *video-fps*))
         (encoder (unless window-p (new-encoder width height)))
         (pixels (make-array (* width height (if window-p 3 1)) :element-type '(unsigned-byte 8)))
         (spare (copy-seq pixels))      ; one is read while the other is on its way to the screen
         (checked (now)) (step (/ 1d0 fps)))
    (flet ((alive () (eq player (player media))))
      (loop
        (let* ((jump (player-jump player)) (start (clock player)) (process (start-pictures (media-path media) start width height fps (if window-p "rgb24" "rgb8")))
               (stream (uiop:process-info-output process)) (ended nil))
          (unwind-protect
               (loop :for index :from 0
                     :for time := (+ start (* index step))
                     :while (and (alive) (= jump (player-jump player)))
                     :do (when (< (read-sequence pixels stream) (length pixels)) (setf ended t) (return))
                         ;; the first picture is late because ffmpeg takes a while to start
                         (when (zerop index) (unless (sound-position player) (set-clock player start)))
                         (loop :while (and (alive) (= jump (player-jump player)) (< (clock player) time))
                               :do (sleep (if (player-paused player) 0.05 (max 0.002 (min 0.05 (- time (clock player)))))))
                         (when (and (not (player-pending player)) (< (player-rest-until player) (now)) (< (- (clock player) time) (* 2 step)))
                           (let ((frame (if window-p (make-bitmap :width width :height height :channels 3 :data pixels) (encode-frame encoder pixels))))
                             (rotatef pixels spare)
                             (setf (player-pending player) t)
                             (send-event (lambda ()
                                           (when (alive)
                                             (setf (media-frame media) frame)
                                             (if window-p (draw-frame player) (after-display)))
                                           (setf (player-pending player) nil)))))
                         (when (and (< 1 (- (now) checked)) (not (player-paused player)))
                           (setf checked (now))
                           (let ((sound (sound-position player)))
                             (when (and sound (< 0.1 (abs (- sound (clock player))))) (set-clock player sound)))))
            (ignore-errors (uiop:terminate-process process))
            (ignore-errors (close stream))
            (ignore-errors (uiop:wait-process process)))
          (when (or ended (not (alive))) (return)))))))

(defun start-video (media)
  (let* ((sound-only (eq :audio (media-type media))) (window (media-window media)) (path (media-path media)) (socket (socket-name)))
    (when (and sound-only (not (program-p "mpv"))) (editor-error "This needs the program mpv"))
    (unless (or sound-only (real-pictures-p)) (editor-error "This terminal shows no video; o opens it in another window"))
    (unless (or sound-only (program-p "ffmpeg")) (editor-error "This needs the program ffmpeg"))
    (multiple-value-bind (columns rows) (picture-room window)
      (let* ((cell (picture-cell))
             (size (unless sound-only
                     (fit-size (or (ignore-errors (video-size path)) (editor-error "This video cannot be read"))
                               (min (if (window-frontend-p) *window-video-width* *video-width*) (* columns (first cell))) (* rows (second cell)))))
             (player (make-player :sound (start-sound path socket) :socket-path socket)))
        (setf (gethash media *players*) player)
        (bt2:make-thread
         (lambda ()
           (ignore-errors
            (if sound-only
                (uiop:wait-process (player-sound player))
                (play-pictures media player (first size) (second size))))
           (send-event (lambda ()
                         (when (eq player (player media)) (stop-video media))
                         (redraw-display))))
         :name "lem-media video")))))

(defun stop-video (media)
  (let ((player (player media)))
    (when player
      (remhash media *players*)
      (setf (media-frame media) nil)
      (when (player-socket player) (ignore-errors (sb-bsd-sockets:socket-close (player-socket player))))
      (when (player-sound player) (ignore-errors (uiop:terminate-process (player-sound player))))
      (ignore-errors (delete-file (player-socket-path player))))))

(define-command media-play () ()
  "Play the video or the sound; again, pause."
  (let ((media (current-media)))
    (if (eq :image (media-type media)) (media-next-page) (toggle-play media))))

(defun toggle-play (media)
  (let ((player (player media)))
    (cond (player (let ((position (clock player)))
                    (setf (player-paused player) (not (player-paused player)))
                    (set-clock player position))
                  (tell player "set_property" "pause" (if (player-paused player) "yes" "no"))
                  (message (if (player-paused player) "Paused" "Playing")))
          ((member (media-type media) '(:video :audio))
           (start-video media)
           (message "Return pauses   [ ] 10 s back, forward   9 0 volume   s stops"))
          (t (turn-page media 1)))))

(defun current-player () (or (player (current-media)) (editor-error "Nothing is playing")))

(defun jump (offset)
  (let ((player (current-player)))
    (set-clock player (+ (clock player) offset))
    (tell player "seek" (format nil "~,2F" (clock player)) "absolute")
    (incf (player-jump player))
    (message "~A" (duration-text (clock player)))))

(define-command media-forward () () "10 seconds forward." (jump 10))
(define-command media-back () () "10 seconds back." (jump -10))
(define-command media-louder () () "More volume." (tell (current-player) "add" "volume" 5))
(define-command media-quieter () () "Less volume." (tell (current-player) "add" "volume" -5))
(define-command media-stop () () "Stop playing." (stop-video (current-media)) (redraw-display))

(define-keys *media-mode-keymap*
  ("]" 'media-forward) ("[" 'media-back) ("0" 'media-louder) ("9" 'media-quieter) ("s" 'media-stop))

(defun stop-all ()
  (dolist (media (loop :for media :being :the :hash-keys :of *players* :collect media)) (stop-video media)))

(add-hook *exit-editor-hook* 'stop-all)
