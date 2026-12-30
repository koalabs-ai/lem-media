(uiop:define-package :lem-media
  (:use :cl :lem)
  (:documentation "Look at pictures, PDF files and video without leaving Lem.")
  (:export #:*sixel-terminals* #:*method* #:*cache-directory* #:*cache-megabytes*
           #:*video-width* #:*video-fps* #:*window-video-width* #:*window-video-fps*
           #:media-kind #:media-file-p #:show-media #:clear-media #:media-caption
           #:media-open #:media-mode #:media-play #:media-next-page #:media-previous-page))
