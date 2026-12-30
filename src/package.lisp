#-sbcl (error "lem-dirvish needs SBCL")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :sb-posix) (require :sb-posix)))

(uiop:define-package :lem-dirvish
  (:use :cl :lem)
  (:documentation "A file manager for Lem: folder listing, live preview, git state, side tree.")
  (:export
   ;; options
   #:*quick-access* #:*layout* #:*attributes* #:*side-attributes* #:*side-width*
   #:*show-hidden* #:*icons* #:*sort* #:*side-follow* #:*trash-command*
   #:*preview-max-bytes* #:*preview-max-lines* #:*preview-disabled-types*
   #:*git-log-limit* #:*preview-media* #:*file-colors*
   ;; commands
   #:dirvish #:dirvish-dwim #:dirvish-side #:dirvish-quit #:dirvish-quick-access
   #:dirvish-layout-toggle #:dirvish-play #:dirvish-next-page #:dirvish-previous-page
   #:dirvish-replace-directory-mode
   #:dirvish-mode #:*dirvish-mode-keymap*))
