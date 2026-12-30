(defpackage :lem-media/tests
  (:use :cl :rove :lem-media)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-media/tests)

;; messages on screen start a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defmacro with-text ((buffer text) &body body)
  "Run BODY in a new buffer with TEXT; a | in it is where the cursor goes."
  `(lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
     (with-fake-interface ()
       (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
       (let ((,buffer (lem:make-buffer (symbol-name (gensym "TEST")))) (text ,text))
         (declare (ignorable ,buffer))
         (lem:switch-to-buffer ,buffer)
         (lem:insert-string (lem:current-point) (remove #\| text :count 1))
         (lem:move-to-position (lem:current-point) (1+ (or (position #\| text) (length text))))
         ,@body))))

(defun content (buffer)
  (lem:points-to-string (lem:buffer-start-point buffer) (lem:buffer-end-point buffer)))

(defun key (name) (first (lem-core::parse-keyspec name)))

(defvar *folder* (uiop:ensure-directory-pathname (format nil "~Alem-media-test-~36R/" (uiop:temporary-directory) (random (expt 36 6) (make-random-state t)))))
(defun made (name &rest command)
  (let ((file (merge-pathnames name (ensure-directories-exist *folder*))))
    (unless (uiop:file-exists-p file) (uiop:run-program (append command (list (uiop:native-namestring file)))))
    file))
(defun picture () (made "a red one.png" "magick" "-size" "64x32" "xc:red"))

(deftest kinds
  (ok (eq :image (media-kind "/x/a.PNG")))
  (ok (eq :pdf (media-kind #p"/x/a.pdf")))
  (ok (eq :video (media-kind "/x.y/a.mp4")))
  (ok (null (media-kind "/x.png/readme")))
  (ok (null (media-kind "/x/id_rsa.key"))))

(deftest pictures
  (let ((*cache-directory* (merge-pathnames "cache/" *folder*)))
    (let ((png (lem-media::make-picture (picture) :image 1 32 32)))
      (ok (equal '(32 16) (multiple-value-list (lem-media::png-size png))))
      (testing "sixel starts and ends as it must"
        (let ((sixel (lem-media::make-sixel png 32 32)))
          (ok (eql 2 (mismatch (format nil "~CP" #\Esc) sixel)))
          (ok (search (format nil "~C\\" #\Esc) sixel))))
      (testing "colored letters"
        (let ((rows (lem-media::make-blocks png 8 8)))
          (ok (= 2 (length rows)))
          (ok (= 8 (length (first rows))))
          (ok (string-equal "#FF0000" (car (first (first rows))))))))
    (testing "a broken file is an error, and leaves nothing behind"
      (let ((bad (merge-pathnames "bad.png" *folder*)))
        (with-open-file (out bad :direction :output :if-exists :supersede) (write-string "no" out))
        (ok (signals (lem-media::make-picture bad :image 1 32 32)))
        (ok (= 1 (length (uiop:directory-files *cache-directory*))))))))

(deftest showing
  (let ((lem-media::*async* nil) (*cache-directory* (merge-pathnames "cache/" *folder*)))
    (with-text (buffer "old text")
      (ok (show-media buffer (picture)))
      (lem:redraw-display)
      (ok (search "a red one.png  64 × 32" (content buffer)))
      (ok (search "▀" (content buffer)))
      (clear-media buffer)
      (ok (null (lem-media::buffer-media buffer)))
      (ok (null (show-media buffer "/etc/hosts"))))
    (testing "find-file opens a picture as a picture"
      (with-text (buffer "")
        (lem:find-file (picture))
        (ok (lem:mode-active-p (lem:current-buffer) 'media-mode))
        (lem:call-command 'media-next-page nil)
        (lem:call-command 'lem-media::media-quit nil)))))

(defun decode (sixel width height)
  "The colors of a sixel picture made by `encode-frame', to check it."
  (let ((pixels (make-array (* width height) :element-type '(unsigned-byte 8))) (x 0) (y 0) (color 0) (count 1)
        (i (+ (search "#255;2;100;100;100" sixel) (length "#255;2;100;100;100"))))
    (flet ((number () (multiple-value-bind (n end) (parse-integer sixel :start (1+ i) :junk-allowed t) (setf i end) n)))
      (loop :for char := (char sixel i)
            :until (char= char #\Esc)
            :do (case char
                  (#\# (setf color (number)))
                  (#\! (setf count (number)))
                  (#\$ (setf x 0) (incf i))
                  (#\- (setf x 0) (incf y 6) (incf i))
                  (t (loop :repeat count
                           :do (dotimes (bit 6)
                                 (when (logbitp bit (- (char-code char) 63)) (setf (aref pixels (+ x (* width (+ y bit)))) color)))
                               (incf x))
                     (setf count 1) (incf i)))))
    pixels))

(deftest sixel-of-a-frame
  (let* ((random (sb-ext:seed-random-state 1)) (width 50) (height 24) (encoder (lem-media::new-encoder width height)))
    (dolist (colors '(1 3 256))
      (let ((pixels (make-array (* width height) :element-type '(unsigned-byte 8))))
        (map-into pixels (lambda () (random colors random)))
        (ok (equalp pixels (decode (lem-media::encode-frame encoder pixels) width height)))))
    (ok (equal '(640 360) (lem-media::fit-size '(1920 1080) 640 900)))
    (ok (equal '(320 180) (lem-media::fit-size '(320 180) 640 900)))))

(deftest bitmap-for-the-window
  (let* ((*cache-directory* (merge-pathnames "cache/" *folder*)) (png (lem-media::make-picture (picture) :image 1 60 30))
         (bitmap (lem-media::png-bitmap png 60 30)))
    (ok (= (* 4 (lem-media::bitmap-width bitmap) (lem-media::bitmap-height bitmap)) (length (lem-media::bitmap-data bitmap))))
    (ok (equalp #(255 0 0 255) (subseq (lem-media::bitmap-data bitmap) 0 4)))
    (testing "a video keeps the size of its first picture"
      (let ((frame (lem-media::make-bitmap :width 8 :height 6)))
        (ok (equal (list frame (list (lem-media::bitmap-width bitmap) (lem-media::bitmap-height bitmap)))
                   (multiple-value-list (lem-media::window-picture (lem-media::make-media :sixel bitmap :frame frame)))))))))

(deftest speed-of-a-frame
  (let* ((width 640) (height 360) (encoder (lem-media::new-encoder width height)) (pixels (make-array (* width height) :element-type '(unsigned-byte 8))))
    (dotimes (i (length pixels)) (setf (aref pixels i) (logand 255 (floor (+ (mod i width) (random 20)) 12))))
    (let ((start (get-internal-run-time)))
      (dotimes (i 10) (lem-media::encode-frame encoder pixels))
      (let ((ms (/ (- (get-internal-run-time) start) 10 (/ internal-time-units-per-second 1000.0))))
        (format t "~&@frame ~,1F ms~%" ms)
        (ok (< ms 80))))))

(deftest cache-has-a-limit
  (let ((*cache-directory* (merge-pathnames "cache/" *folder*)) (*cache-megabytes* 0))
    (lem-media::trim-cache)
    (ok (null (uiop:directory-files *cache-directory*)))))
