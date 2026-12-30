(in-package :lem-media)

(defstruct media
  path type (page 1) buffer (caption "") note
  sixel sixel-size                      ; the picture (text, or a bitmap in a window), and the room it was made for
  frame                                 ; the last picture of a video that is playing
  (generation 0) busy)

(defvar *async* t "When NIL, pictures are made at once.  For the tests.")

(define-attribute caption-attribute (t :foreground :base03))

(defun buffer-media (buffer) (buffer-value buffer 'media))

(defun in-background (work then)
  (flet ((attempt () (handler-case (funcall work) (error (e) e))))
    (if *async*
        (bt2:make-thread (lambda () (let ((value (attempt))) (send-event (lambda () (funcall then value) (redraw-display)))))
                         :name "lem-media")
        (funcall then (attempt)))))

(defun write-buffer (buffer function)
  (let ((*inhibit-read-only* t) (read-only (buffer-read-only-p buffer)))
    (setf (buffer-read-only-p buffer) nil
          (variable-value 'enable-syntax-highlight :buffer buffer) nil
          (variable-value 'line-wrap :buffer buffer) nil)
    (erase-buffer buffer)
    (with-point ((point (buffer-start-point buffer) :left-inserting)) (funcall function point))
    (setf (buffer-read-only-p buffer) read-only)
    (buffer-unmark buffer)
    (buffer-start (buffer-point buffer))
    (dolist (window (get-buffer-windows buffer))
      (buffer-start (window-point window))
      (buffer-start (window-view-point window)))))

(defun real-pictures-p ()
  "True when pictures are pictures here, and not colored letters."
  (or (sixel-p) (and (window-frontend-p) (not (eq *method* :blocks)) (program-p "magick"))))

(defun picture-cell ()
  "Pixels of one letter."
  (cond ((window-frontend-p) (window-cell-size)) ((sixel-p) (cell-size)) (t '(8 16))))

(defun media-window (media)
  (first (get-buffer-windows (media-buffer media))))

(defun caption-line (media)
  (format nil "~A  ~A" (file-namestring (file-of (media-path media))) (media-caption media)))

(defun write-caption (media &optional note)
  "The caption is the first line; the picture goes below it."
  (write-buffer (media-buffer media)
                (lambda (point)
                  (insert-string point (caption-line media) :attribute 'caption-attribute)
                  (when note (insert-string point (format nil "~2%  ~A" note) :attribute 'caption-attribute)))))

(defun write-blocks (media rows)
  (write-buffer (media-buffer media)
                (lambda (point)
                  (insert-string point (caption-line media) :attribute 'caption-attribute)
                  (dolist (row rows)
                    (insert-character point #\Newline)
                    (loop :for (upper . lower) :in row
                          :do (insert-string point "▀" :attribute (make-attribute :foreground upper :background lower)))))))

(defun picture-room (window)
  "Columns and rows for the picture in WINDOW: all but the caption and the bar."
  (values (max 1 (1- (window-width window))) (max 1 (- (window-height window) 3))))

(defun window-picture (media)
  "The bitmap to draw for MEDIA, and its size on the screen."
  (let ((still (and media (media-sixel media))) (frame (and media (media-frame media))))
    ;; a video has the size of its first picture, so nothing moves when it starts
    (values (or frame still)
            (and frame still (list (bitmap-width still) (bitmap-height still))))))

(defun request-picture (media window)
  "Make the picture of MEDIA for the size of WINDOW, in the background."
  (multiple-value-bind (columns rows) (picture-room window)
    (let* ((real (real-pictures-p)) (window-p (window-frontend-p)) (cell (picture-cell))
           (width (* columns (first cell))) (height (* rows (second cell)))
           (generation (incf (media-generation media)))
           (path (media-path media)) (kind (media-type media)) (page (media-page media)))
      (when (and real window-p)
        (let ((buffer (media-buffer media)))
          (ensure-canvas buffer (lambda () (window-picture (buffer-media buffer))))))
      (setf (media-busy media) t (media-sixel-size media) (list columns rows page cell))
      (in-background
       (lambda ()
         (unless (= generation (media-generation media)) (error "Not wanted any more"))
         (let ((caption (describe-media path kind page)))
           (handler-case
               (let ((png (make-picture path kind page width height)))
                 (list caption (cond ((not real) (make-blocks png columns rows))
                                             (window-p (png-bitmap png width height))
                                             (t (make-sixel png width height)))))
             (error () (list caption nil)))))
       (lambda (result)
         (when (and (= generation (media-generation media)) (not (deleted-buffer-p (media-buffer media)))
                    (eq media (buffer-media (media-buffer media))))
           (setf (media-busy media) nil)
           (if (typep result 'error)
               (write-caption media "This file cannot be shown")
               (destructuring-bind (caption picture) result
                 (setf (media-caption media) caption)
                 (cond ((null picture)
                        (write-caption media (if (eq kind :audio) "Return or p plays it" "This file cannot be shown")))
                       (real (write-caption media) (setf (media-sixel media) picture))
                       (t (write-blocks media picture)))))))))))

(defun show-media (buffer path &key (page 1))
  "Show the file PATH in BUFFER, which must be on screen.  True if it is a kind of file that can be shown."
  (let ((kind (media-kind path)))
    (when kind
      (clear-media buffer)
      (let ((media (make-media :path (native path) :type kind :page page :buffer buffer)))
        (setf (buffer-value buffer 'media) media)
        (write-caption media)
        (let ((window (media-window media)))
          (when window (request-picture media window))))
      t)))

(defun clear-media (buffer)
  "BUFFER goes back to being only text."
  (let ((media (buffer-media buffer)))
    (when media
      (incf (media-generation media))
      (stop-video media)
      (setf (buffer-value buffer 'media) nil))))

;;; after Lem draws

(defvar *drawn* '() "What is on the screen: lists (MEDIA SIXEL X Y COLUMNS ROWS).")

(defun overlap-p (x y width height window)
  (let ((wx (1- (window-x window))) (wy (1- (window-y window))))
    (and (< wx (+ x width)) (< x (+ wx (window-width window) 2))
         (< wy (+ y height)) (< y (+ wy (window-height window) 2)))))

(defun wanted ()
  "The pictures that should be on screen now."
  (loop :for window :in (window-list)
        :for media := (buffer-media (window-buffer window))
        :for sixel := (and media (or (media-frame media) (media-sixel media)))
        :when sixel
          :append (multiple-value-bind (columns rows) (picture-room window)
                    (let ((x (window-x window)) (y (1+ (window-y window))))
                      (unless (some (lambda (popup) (overlap-p x y columns rows popup)) (frame-floating-windows (current-frame)))
                        (list (list media sixel x y columns rows)))))))

(defun fits-window-p (media window)
  (multiple-value-bind (columns rows) (picture-room window)
    (equal (list columns rows (media-page media) (picture-cell)) (media-sixel-size media))))

(defun after-display ()
  (dolist (window (window-list))
    (let ((media (buffer-media (window-buffer window))))
      ;; the window changed its size: the picture has to be made again
      (when (and media (not (media-frame media)) (not (fits-window-p media window)) (eq window (media-window media)))
        (setf (media-sixel media) nil)
        (request-picture media window))))
  (when (terminal-frontend-p)
    (let ((wanted (wanted)))
      (unless (equal wanted *drawn*)
        (let ((old *drawn*))
          (setf *drawn* wanted)
          (loop :for place :in old
                ;; one frame of a video goes on top of the one before
                :unless (or (member place wanted :test #'equal)
                            (and (media-frame (first place)) (not (eq (second place) (media-sixel (first place)))) ; the first still picture goes away
                                 (find-if (lambda (new) (and (eq (first new) (first place)) (equal (cddr new) (cddr place)))) wanted)))
                  :do (repaint-lines (fourth place) (sixth place)))
          (loop :for (nil sixel x y) :in wanted :do (write-at x y sixel)))))))

(defun forget-drawn (&rest arguments)
  "Something wrote over the whole screen."
  (declare (ignore arguments))
  (setf *drawn* (mapcar (lambda (place) (list* (first place) nil (cddr place))) *drawn*)))

(defmethod lem-if:update-display :after ((implementation t))
  (when (or *drawn* (some (lambda (window) (buffer-media (window-buffer window))) (window-list)))
    (handler-case (after-display)
      (error (e) (setf *drawn* '()) (log:warn "lem-media: ~A" e)))))

(add-hook *after-load-theme-hook* 'forget-drawn)
(add-hook (variable-value 'kill-buffer-hook :global) 'clear-media)
