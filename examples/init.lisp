;; Example for init.lisp
(in-package :lem-user)
(asdf:load-asd #p"/path/to/lem-media/lem-media.asd")
(asdf:load-system "lem-media")

;; find-file opens them; or:
(define-key *global-keymap* "C-c v" 'lem-media:media-open)
