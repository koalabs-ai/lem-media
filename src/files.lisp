(in-package :lem-media)

;;; What a file is, and how it becomes a picture of a given size.
;;; Programs get their arguments as a list, never through a shell.

(defvar *types*
  '((:image "png" "jpg" "jpeg" "gif" "webp" "bmp" "svg" "heic" "avif" "tif" "tiff" "ico" "ppm" "pgm" "jxl")
    (:pdf "pdf")
    (:video "mp4" "mov" "mkv" "webm" "avi" "m4v" "mpg" "mpeg" "ogv" "3gp")
    (:audio "mp3" "flac" "wav" "ogg" "opus" "m4a" "aac")))

(defvar *cache-directory* nil "Where finished pictures are kept.  NIL: lem-media in the cache folder of the user.")
(defvar *cache-megabytes* 200 "When the folder of pictures is bigger than this, the oldest go.")

(defun native (path) (if (pathnamep path) (uiop:native-namestring path) path))
(defun file-of (path) (if (pathnamep path) path (uiop:parse-native-namestring path)))

(defun media-kind (path)
  ":image, :pdf, :video, :audio, or NIL for any other file."
  (let* ((path (native path)) (dot (position #\. path :from-end t)) (slash (position #\/ path :from-end t)))
    (when (and dot (> dot (or slash -1)))
      (car (find-if (lambda (type) (member (subseq path (1+ dot)) (rest type) :test #'string-equal)) *types*)))))

(defun media-file-p (path) (and (media-kind path) t))

(defvar *programs* (make-hash-table :test 'equal))

(defun program-p (name)
  (multiple-value-bind (value known) (gethash name *programs*)
    (if known value
        (setf (gethash name *programs*)
              (loop :for folder :in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
                    :thereis (and (string/= "" folder)
                                  (uiop:file-exists-p (uiop:parse-native-namestring (concatenate 'string folder "/" name)))
                                  t))))))

(defun run (&rest command)
  "The output of COMMAND.  An error if it fails."
  (uiop:run-program command :output :string :error-output nil :input nil))

(defun succeeds (&rest command)
  (zerop (nth-value 2 (uiop:run-program command :output nil :error-output nil :input nil :ignore-error-status t))))

(defun pdf-pages (path)
  (or (ignore-errors
       (ppcre:register-groups-bind (n) ("(?m)^Pages:\\s+(\\d+)" (run "pdfinfo" (native path))) (parse-integer n)))
      1))

(defun duration-text (seconds)
  (multiple-value-bind (minutes s) (floor (round seconds) 60)
    (multiple-value-bind (hours m) (floor minutes 60)
      (if (plusp hours) (format nil "~D:~2,'0D:~2,'0D" hours m s) (format nil "~D:~2,'0D" m s)))))

(defun describe-media (path kind page)
  "One line about the file, for below the picture."
  (or (ignore-errors
       (ecase kind
         (:image (string-trim '(#\Newline) (run "magick" "identify" "-ping" "-format" "%w × %h  %m\\n" (format nil "~A[0]" (native path)))))
         (:pdf (format nil "page ~D of ~D" page (pdf-pages path)))
         ((:video :audio)
          (let ((lines (uiop:split-string
                        (string-trim '(#\Newline)
                                     (run "ffprobe" "-v" "error" "-show_entries" "stream=width,height:format=duration"
                                          "-of" "default=noprint_wrappers=1" (native path)))
                        :separator '(#\Newline))))
            (flet ((value (name)
                     (loop :for line :in lines
                           :for at := (position #\= line)
                           :when (and at (string= name (subseq line 0 at)))
                             :do (let ((text (subseq line (1+ at))))
                                   (when (and (string/= "" text) (digit-char-p (char text 0))) (return text))))))
              (format nil "~@[~A~]~@[ × ~A  ~]~@[~A~]" (value "width") (value "height")
                      (let ((d (value "duration"))) (and d (duration-text (parse-integer d :junk-allowed t))))))))))
      ""))

(defun cache-folder ()
  (let ((folder (or *cache-directory* (uiop:xdg-cache-home "lem-media/"))))
    (ensure-directories-exist (uiop:ensure-directory-pathname folder))))

(defun picture-file (type &rest key)
  "The file that keeps the picture for KEY."
  (merge-pathnames (format nil "~(~36R~36R~).~A" (sxhash (format nil "~S" key)) (sxhash (format nil "~S" (reverse key))) type)
                   (cache-folder)))

(defun trim-cache ()
  (let* ((files (mapcar (lambda (file) (list (or (ignore-errors (file-write-date file)) 0) file
                                             (or (ignore-errors (with-open-file (in file :element-type '(unsigned-byte 8)) (file-length in))) 0)))
                        (uiop:directory-files (cache-folder))))
         (total (reduce #'+ files :key #'third)) (limit (* *cache-megabytes* 1024 1024)))
    (loop :for (nil file size) :in (sort files #'< :key #'first)
          :while (> total limit)
          :do (ignore-errors (delete-file file)) (decf total size))))

(defvar *video-width* 800 "The most pixels of width for a video.  Fewer is faster.")
(defvar *window-video-width* 1280 "The same in the window of Lem, which is faster than a terminal.")

(defun thumbnail-size (path width height)
  "The longest side of the first picture of a video, so that it is as big as when it plays."
  (let ((size (ignore-errors (video-size path))))
    (if size (reduce #'max (fit-size size (min width (if (window-frontend-p) *window-video-width* *video-width*)) height)) (min width height))))

(defvar *made* 0)

(defun make-picture (path kind page width height)
  "A PNG of PATH that fits in WIDTH x HEIGHT pixels.  Returns its file; an error if it cannot be made."
  (let* ((name (native path)) (box (format nil "~Dx~D" width height))
         (file (picture-file "png" name (file-write-date (file-of path)) (if (eq kind :video) :as-it-plays page) width height)))
    (unless (uiop:file-exists-p file)
      (let* ((temporary (merge-pathnames (format nil "~36R-~36R.png" (random (expt 36 8) (make-random-state t)) (incf *made*)) (cache-folder)))
             (out (native temporary)))
        (unwind-protect
             (progn
               (ecase kind
                 (:image (run "magick" "-define" (format nil "jpeg:size=~A" box) (format nil "~A[0]" name)
                              "-auto-orient" "-thumbnail" (format nil "~A>" box) (format nil "png:~A" out)))
                 (:pdf (run "pdftoppm" "-f" (princ-to-string page) "-l" (princ-to-string page) "-singlefile" "-png"
                            "-scale-to-x" "-1" "-scale-to-y" (princ-to-string height)
                            name (subseq out 0 (- (length out) 4))))
                 (:video (run "ffmpegthumbnailer" "-i" name "-o" out "-s" (princ-to-string (thumbnail-size path width height)) "-t" "15" "-c" "png"))
                 (:audio (run "ffmpeg" "-v" "error" "-nostdin" "-i" name "-frames:v" "1" "-an"
                              "-vf" (format nil "scale=~D:~D:force_original_aspect_ratio=decrease" width height) "-y" out)))
               (rename-file temporary file))
          (when (uiop:file-exists-p temporary) (ignore-errors (delete-file temporary)))))
      (when (zerop (mod (incf *made*) 50)) (trim-cache)))
    file))

(defun png-size (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((head (make-array 24 :element-type '(unsigned-byte 8))))
      (read-sequence head in)
      (flet ((number (at) (loop :with n := 0 :for i :from at :below (+ at 4) :do (setf n (+ (* 256 n) (aref head i))) :finally (return n))))
        (values (number 16) (number 20))))))

(defun make-sixel (png width height)
  "PNG as text that the terminal draws, no bigger than WIDTH x HEIGHT."
  ;; sixel goes in bands of 6 rows.  An incomplete band, or an empty one after the last
  ;; (magick starts it with a -), leaves a black line below the picture.
  (multiple-value-bind (w h) (png-size png)
    (destructuring-bind (w h) (fit-size (list w h) width height)
      (let* ((sixel (run "magick" (native png) "-resize" (format nil "~Dx~D!" w h) "sixel:-"))
             (end (search (format nil "-~C\\" #\Esc) sixel :from-end t)))
        (if end (concatenate 'string (subseq sixel 0 end) (subseq sixel (1+ end))) sixel)))))

(defun fit-size (size width height)
  "SIZE made smaller, if it is needed, to be inside WIDTH x HEIGHT.  The height is a number of whole bands."
  (destructuring-bind (w h) size
    (let ((scale (min 1 (/ width w) (/ height h))))
      (list (max 2 (floor (* w scale))) (max 6 (* 6 (floor (* h scale) 6)))))))

(defun make-blocks (png columns rows)
  "PNG as ROWS lists of (UPPER . LOWER) colors, for terminals that only have letters."
  (let* ((text (run "magick" (native png) "-background" "black" "-flatten" "-resize" (format nil "~Dx~D>" columns (* 2 rows)) "-depth" "8" "txt:-"))
         (pixels (make-hash-table :test 'equal)) (width 0) (height 0))
    (ppcre:do-register-groups (x y color) ("(?m)^(\\d+),(\\d+):.*?(#[0-9A-Fa-f]{6})" text)
      (let ((x (parse-integer x)) (y (parse-integer y)))
        (setf (gethash (cons x y) pixels) color width (max width (1+ x)) height (max height (1+ y)))))
    (loop :for y :from 0 :below height :by 2
          :collect (loop :for x :from 0 :below width
                         :collect (cons (gethash (cons x y) pixels) (gethash (cons x (1+ y)) pixels))))))
