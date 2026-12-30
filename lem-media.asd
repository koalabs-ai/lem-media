;; Compiled files hold expanded macros of one build of Lem and fail in another.
;; ASDF does not know that, so the date of the running build goes in their names.
(defclass file-for-this-lem (cl-source-file) ())

(defmethod output-files :around ((operation compile-op) (file file-for-this-lem))
  (let ((build (or (ignore-errors (file-write-date sb-ext:*core-pathname*)) 0)))
    (values (mapcar (lambda (path)
                      (make-pathname :name (format nil "~A-~36R" (pathname-name path) build)
                                     :defaults path))
                    (call-next-method))
            t)))

(defsystem "lem-media"
  :description "Pictures, PDF pages and video inside the Lem editor"
  :author "Miguel Valencia"
  :license "MIT"
  :version "0.1.0"
  ;; Inside a running Lem the system "lem" is already in the image; naming it
  ;; would make ASDF compile the editor again under itself.
  :depends-on #.(unless (find-package :lem) '("lem"))
  :default-component-class file-for-this-lem
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "files")
               (:file "terminal")
               (:file "sixel")
               (:file "window")
               (:file "view")
               (:file "modes")
               (:file "video"))
  :in-order-to ((test-op (test-op "lem-media/tests"))))

(defsystem "lem-media/tests"
  :depends-on ("lem-media" "lem" "lem-fake-interface" "rove")
  :pathname "tests"
  :components ((:file "main"))
  :perform (test-op (o c) (unless (symbol-call :rove :run-suite :lem-media/tests)
                      (error "Tests failed"))))
