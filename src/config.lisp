(in-package :lem-dirvish)

(defvar *quick-access* '(("h" "~/" "Home"))
  "Places offered by `dirvish-quick-access': lists of (KEY DIRECTORY LABEL).")

(defvar *layout* '(0.12 0.52)
  "Share of the screen width for the parent and preview columns.")

(defvar *attributes* '(:git :icon :message :time :size)
  "What a listing shows besides the name.")

(defvar *side-attributes* '(:git :icon)
  "What the side tree shows besides the name.")

(defvar *side-width* 35)
(defvar *side-follow* t "When true, the side tree moves to the file being edited.")
(defvar *show-hidden* t "When true, new listings show names that start with a dot.")
(defvar *icons* t)
(defvar *sort* :name "One of :name, :time, :size and :type.")

(defvar *trash-command* nil
  "Program and arguments that move the files added at the end to the trash.
NIL finds one: `gio trash', `trash-put' or `trash'.")

(defvar *preview-max-bytes* 65536)
(defvar *preview-max-lines* 300)
(defvar *preview-disabled-types* '("gpg" "age" "pem" "key" "p12" "pfx" "kdbx" "env")
  "Files of these types are never previewed, so secrets do not appear on screen.")

(defvar *git-log-limit* 400
  "How many commits to read for the last message of each file.")

(defvar *async* t
  "When NIL, background work runs at once.  For the tests.")

(define-attribute header-attribute (t :bold t))
(define-attribute dim-attribute (t :foreground :base03))
(define-attribute folder-attribute (t :foreground :base0D :bold t))
(define-attribute link-attribute (t :foreground :base0C))
(define-attribute broken-attribute (t :foreground :base08))
(define-attribute mark-attribute (t :foreground :base09 :bold t))
(define-attribute git-modified-attribute (t :foreground :base0A :bold t))
(define-attribute git-added-attribute (t :foreground :base0B :bold t))
(define-attribute git-conflict-attribute (t :foreground :base08 :bold t))

(defun in-background (work then)
  "Call WORK in a thread, then THEN with its value in the editor thread.
THEN gets a condition when WORK failed."
  (flet ((run () (handler-case (funcall work) (error (e) e))))
    (if *async*
        (bt2:make-thread (lambda ()
                           (let ((value (run)))
                             (send-event (lambda ()
                                           (funcall then value)
                                           (redraw-display)))))
                         :name "lem-dirvish")
        (funcall then (run)))))
