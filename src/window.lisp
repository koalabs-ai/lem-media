(in-package :lem-media)

;;; The window of Lem (SDL2) can show a picture as it is, with all its colors.  Each buffer with
;;; a picture has one drawing, that Lem calls after the text of the buffer and before the lists
;;; that open on top.  SDL is called by name at run time: a Lem for the terminal does not have it.

(defstruct bitmap width height channels data) ; 3 channels: red, green, blue; 4: and how solid it is

(defstruct canvas texture width height channels shown) ; SHOWN: the bitmap that the texture has now

(defvar *old-textures* '() "Textures of closed buffers.  Only the drawing thread can free them.")

(defun window-frontend-p () (string-equal "SDL2" (type-of (implementation))))

(defun window-cell-size ()
  (let ((display (uiop:symbol-call :lem-sdl2/display :current-display)))
    (list (uiop:symbol-call :lem-sdl2/display :display-char-width display)
          (uiop:symbol-call :lem-sdl2/display :display-char-height display))))

(defmacro sdl (name &rest arguments)
  `(cffi:foreign-funcall-pointer (cffi:foreign-symbol-pointer ,name) () ,@arguments))

(defun free-texture (texture) (sdl "SDL_DestroyTexture" :pointer texture :void))

(defun free-canvas (canvas)
  (when (canvas-texture canvas) (free-texture (canvas-texture canvas)))
  (setf (canvas-texture canvas) nil (canvas-shown canvas) nil))

(defun fill-canvas (canvas renderer bitmap)
  "Put BITMAP in the texture of CANVAS.  Pictures of a video use the same texture again."
  (let ((width (bitmap-width bitmap)) (height (bitmap-height bitmap)) (channels (bitmap-channels bitmap)))
    (unless (and (canvas-texture canvas) (= width (canvas-width canvas)) (= height (canvas-height canvas))
                 (= channels (canvas-channels canvas)))
      (free-canvas canvas)
      (let ((texture (sdl "SDL_CreateTexture" :pointer renderer
                          :uint32 (if (= channels 4) #x16762004 #x17101803) ; ABGR8888, RGB24
                          :int 1 :int width :int height :pointer)))         ; 1: it changes often
        (when (cffi:null-pointer-p texture) (error "SDL made no texture"))
        (when (cffi:foreign-symbol-pointer "SDL_SetTextureScaleMode") ; smooth when it changes size
          (sdl "SDL_SetTextureScaleMode" :pointer texture :int 1 :int))
        (sdl "SDL_SetTextureBlendMode" :pointer texture :int (if (= channels 4) 1 0) :int)
        (setf (canvas-texture canvas) texture (canvas-width canvas) width (canvas-height canvas) height
              (canvas-channels canvas) channels)))
    (cffi:with-pointer-to-vector-data (data (bitmap-data bitmap))
      (sdl "SDL_UpdateTexture" :pointer (canvas-texture canvas) :pointer (cffi:null-pointer) :pointer data :int (* width channels) :int))
    (setf (canvas-shown canvas) bitmap)))

(defun draw-canvas (canvas bitmap size)
  "Runs in the drawing thread each time that Lem draws the buffer.  SIZE: width and height on the screen."
  (loop :while *old-textures* :do (free-texture (pop *old-textures*)))
  (if (null bitmap)
      (free-canvas canvas)
      (let ((renderer (uiop:symbol-call :autowrap :ptr (uiop:symbol-call :lem-sdl2 :current-renderer))))
        (unless (eq bitmap (canvas-shown canvas)) (fill-canvas canvas renderer bitmap))
        (cffi:with-foreign-object (place :int 4)
          (loop :for value :in (list* 0 (second (window-cell-size)) (or size (list (bitmap-width bitmap) (bitmap-height bitmap))))
                :for i :from 0 :do (setf (cffi:mem-aref place :int i) value))
          (sdl "SDL_RenderCopy" :pointer renderer :pointer (canvas-texture canvas) :pointer (cffi:null-pointer) :pointer place :int)))))

(defun ensure-canvas (buffer picture)
  "Make Lem draw in BUFFER what the function PICTURE returns: a bitmap or NIL, and the size if it is another."
  (unless (buffer-value buffer 'canvas)
    (let ((canvas (make-canvas)))
      (setf (buffer-value buffer 'canvas) canvas)
      (uiop:symbol-call :lem-sdl2/graphics :call-with-drawable buffer
                        (lambda ()
                          (handler-case (multiple-value-call #'draw-canvas canvas (funcall picture))
                            (error (e) (log:warn "lem-media: ~A" e))))))))

(defun forget-canvas (buffer)
  (let ((canvas (buffer-value buffer 'canvas)))
    (when (and canvas (canvas-texture canvas))
      (push (canvas-texture canvas) *old-textures*)
      (setf (canvas-texture canvas) nil (canvas-shown canvas) nil))))

(add-hook (variable-value 'kill-buffer-hook :global) 'forget-canvas)

(defun png-bitmap (png width height)
  "PNG as a bitmap no bigger than WIDTH x HEIGHT."
  (multiple-value-bind (w h) (png-size png)
    (destructuring-bind (w h) (fit-size (list w h) width height)
      (let ((data (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
        (uiop:run-program (list "magick" (native png) "-resize" (format nil "~Dx~D!" w h) "-depth" "8" "rgba:-")
                          :input nil :error-output nil :element-type '(unsigned-byte 8)
                          :output (lambda (in) (when (< (read-sequence data in) (length data)) (error "Incomplete picture"))))
        (make-bitmap :width w :height h :channels 4 :data data)))))
