(in-package :lem-media)

;;; Sixel is a way to send a picture to a terminal as text.  Lem does not know about it:
;;; the picture is written on top of an empty part of the screen, after Lem has drawn.

(defvar *sixel-terminals* '("foot" "foot-extra" "mlterm" "contour" "yaft-256color" "xterm-sixel")
  "Values of TERM for terminals that show sixel pictures.")

(defvar *method* :auto ":sixel, :blocks (colored letters), or :auto to find out.")

(defun terminal-frontend-p () (string-equal "NCURSES" (type-of (implementation))))

(defun sixel-p ()
  (and (terminal-frontend-p)
       (case *method*
         (:sixel t) (:blocks nil)
         (t (and (null (uiop:getenv "TMUX")) (null (uiop:getenv "STY"))
                 (member (uiop:getenv "TERM") *sixel-terminals* :test #'equal)
                 (program-p "magick")
                 (cell-size) t)))))

(defvar *tty* nil)

(defun tty ()
  (or (and *tty* (open-stream-p *tty*) *tty*)
      (setf *tty* (ignore-errors (open "/dev/tty" :direction :output :if-exists :append :external-format :latin-1)))))

(defun cell-size ()
  "Width and height of one letter in pixels, or NIL when the terminal does not say."
  (let ((tty (tty)))
    (when tty
      (cffi:with-foreign-object (size :unsigned-short 4)
        (when (zerop (cffi:foreign-funcall "ioctl" :int (sb-sys:fd-stream-fd tty) :unsigned-long 21523 :pointer size :int))
          (destructuring-bind (rows columns width height) (loop :for i :below 4 :collect (cffi:mem-aref size :unsigned-short i))
            (when (and (plusp rows) (plusp columns) (plusp width) (plusp height))
              (list (floor width columns) (floor height rows)))))))))

(defun write-at (x y text)
  "Write TEXT with its corner at column X and row Y, and leave the cursor where it was."
  (let ((tty (tty)))
    (when tty
      ;; [r: the lines that scroll are all of them.  A terminal that was small when Lem
      ;; started can still have the first 24, and then a tall picture moves the screen.
      (format tty "~C7~C[r~C[~D;~DH" #\Esc #\Esc #\Esc (1+ y) (1+ x))
      (write-string text tty)
      (format tty "~C8" #\Esc)
      (finish-output tty))))

(defun repaint-lines (y count)
  "Make ncurses write these lines again: it does not know that a picture is there."
  (let ((screen (cffi:foreign-symbol-pointer "curscr")))
    (when (and screen (plusp count))
      (let ((screen (cffi:mem-ref screen :pointer)))
        (unless (cffi:null-pointer-p screen)
          (cffi:foreign-funcall "wredrawln" :pointer screen :int y :int count :int)
          (cffi:foreign-funcall "doupdate" :int))))))
