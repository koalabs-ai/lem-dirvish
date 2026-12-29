;;;; An example of ~/.config/lem/init.lisp with lem-dirvish.
;;;; Copy what you like: everything after the installation is optional.

(in-package :lem-user)

;;; Install: use ONE of these two.

;; Lem 2.3.0, after: git clone https://github.com/koalabs-ai/lem-dirvish ~/.config/lem/lem-dirvish
(asdf:load-asd (merge-pathnames "lem-dirvish/lem-dirvish.asd" (lem-home)))
(asdf:load-system :lem-dirvish)

;; The development version of Lem downloads it by itself:
;; (lem-extension-manager:lem-use-package "lem-dirvish"
;;   :source (:type :git :url "https://github.com/koalabs-ai/lem-dirvish"))

;;; Keys. lem-dirvish does not take any key outside its own buffers.

(define-key *global-keymap* "C-x d" 'lem-dirvish:dirvish)
(define-key *global-keymap* "C-x C-d" 'lem-dirvish:dirvish-side)

;; Open every folder with it, also from find-file:
(lem-dirvish:dirvish-replace-directory-mode)

;;; Places for the key "a": key, folder and name.

(setf lem-dirvish:*quick-access* '(("h" "~/" "Home")
                                   ("p" "~/projects/" "Projects")
                                   ("d" "~/Downloads/" "Downloads")))

;;; What each file shows, in this order

(setf lem-dirvish:*attributes* '(:git :icon :message :time :size))
(setf lem-dirvish:*side-attributes* '(:git :icon)) ; in the tree

;; Without icons, if your font does not have them:
;; (setf lem-dirvish:*icons* nil)

;;; The columns: width of the parent folder and of the preview, as parts of the screen

(setf lem-dirvish:*layout* '(0.12 0.52))

;; Names that start with a dot stay hidden until you press "."
;; (setf lem-dirvish:*show-hidden* nil)

;; The newest files first. Also :name, :size and :type.
;; (setf lem-dirvish:*sort* :time)
