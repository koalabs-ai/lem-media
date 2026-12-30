(in-package :lem-media)

(define-major-mode media-mode ()
    (:name "Media" :keymap *media-mode-keymap*)
  (setf (buffer-read-only-p (current-buffer)) t
        (variable-value 'highlight-line :buffer (current-buffer)) nil))

(defun current-media () (or (buffer-media (current-buffer)) (editor-error "This is not a picture, a PDF or a video")))

(defun media-buffer-for (path)
  (let* ((path (native path)) (name (file-namestring (file-of path)))
         (open (find-if (lambda (buffer) (and (mode-active-p buffer 'media-mode)
                                              (let ((media (buffer-media buffer))) (and media (string= path (media-path media))))))
                        (buffer-list))))
    (or open
        (let ((buffer (make-buffer (if (get-buffer name) (unique-buffer-name name) name) :enable-undo-p nil)))
          (setf (buffer-directory buffer) (uiop:pathname-directory-pathname (file-of path)))
          (change-buffer-mode buffer 'media-mode)
          (setf (buffer-value buffer 'media) (make-media :path path :type (media-kind path) :buffer buffer))
          (write-caption (buffer-media buffer))
          buffer))))

(define-command media-open (path) ((prompt-for-file "Picture, PDF or video: " :directory (buffer-directory) :existing t))
  "Look at a picture, a PDF or a video in this window."
  (unless (media-file-p path) (editor-error "Not a picture, a PDF or a video"))
  (switch-to-buffer (media-buffer-for path)))

;; C-x C-f and everything that opens files
(defmethod execute-find-file :around (executor mode pathname)
  (if (and (media-file-p pathname) (uiop:file-exists-p pathname)
           (not (string-equal "svg" (pathname-type pathname)))) ; an svg is also text to edit
      (values (media-buffer-for pathname) nil)
      (call-next-method)))

(defun turn-page (media offset)
  (if (eq :pdf (media-type media))
      (go-to-page media (+ offset (media-page media)))
      (editor-error "This file has no pages")))

(defun go-to-page (media page)
  (let* ((pages (pdf-pages (media-path media))) (page (max 1 (min pages page))) (window (media-window media)))
    (if (= page (media-page media))
        (message (if (= page 1) "First page" "Last page"))
        (progn (setf (media-page media) page)
               (when window (request-picture media window))))))

(defun neighbor (media offset)
  "The next picture or video of the same folder."
  (let* ((path (media-path media)) (folder (uiop:pathname-directory-pathname (file-of path)))
         (files (sort (remove-if-not #'media-file-p (mapcar #'native (uiop:directory-files folder))) #'string-lessp))
         (at (position path files :test #'string=)))
    (and files (nth (mod (+ offset (or at 0)) (length files)) files))))

(defun move (offset)
  (let ((media (current-media)))
    (if (eq :pdf (media-type media))
        (go-to-page media (+ offset (media-page media)))
        (let ((path (neighbor media offset)))
          (when path
            (show-media (current-buffer) path)
            (let ((name (file-namestring (file-of path))))
              (unless (get-buffer name) (buffer-rename (current-buffer) name))))))))

(define-command media-next-page () () "Next page of a PDF, or next file of the folder." (move 1))
(define-command media-previous-page () () "Page or file before." (move -1))
(define-command media-first-page () () "First page." (go-to-page (current-media) 1))
(define-command media-last-page () ()
  "Last page." (let ((media (current-media))) (go-to-page media (pdf-pages (media-path media)))))
(define-command media-goto-page (page) ((prompt-for-integer "Page: ")) "Go to a page." (go-to-page (current-media) page))

(define-command media-external () ()
  "Open the file in the program that the system uses for it."
  (open-external-file (file-of (media-path (current-media)))))

(define-command media-text () ()
  "Show the text of a PDF, to search and copy."
  (let ((media (current-media)))
    (unless (eq :pdf (media-type media)) (editor-error "Only a PDF has text"))
    (let ((buffer (make-buffer (format nil "~A text" (file-namestring (file-of (media-path media)))))))
      (write-buffer buffer (lambda (point) (insert-string point (run "pdftotext" "-layout" (media-path media) "-"))))
      (switch-to-buffer buffer))))

(define-command media-quit () ()
  "Close it."
  (delete-buffer (current-buffer)))

(define-keys *media-mode-keymap*
  ("n" 'media-next-page) ("Space" 'media-next-page) ("Right" 'media-next-page) ("PageDown" 'media-next-page)
  ("p" 'media-previous-page) ("Backspace" 'media-previous-page) ("Left" 'media-previous-page) ("PageUp" 'media-previous-page)
  ("<" 'media-first-page) (">" 'media-last-page) ("g" 'media-goto-page)
  ("t" 'media-text) ("o" 'media-external) ("Return" 'media-play) ("q" 'media-quit))
