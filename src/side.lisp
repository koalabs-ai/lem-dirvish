(in-package :lem-dirvish)

(defvar *followed* nil "The file the side tree last moved to.")

(defun side-listing ()
  (let ((window (frame-leftside-window (current-frame))))
    (and window (buffer-listing (window-buffer window)))))

(defun project-root (directory)
  (as-path (pathname (or (ignore-errors
                          (lem-core/commands/project:find-root
                           (sb-ext:native-namestring (as-pathname directory :directory t))))
                         (as-pathname directory :directory t)))))

(defvar *side-window* nil "The window of the side tree.")

(defun close-empty-side ()
  "Close the side window when its tree was killed."
  (when (and *side-window*
             (eq *side-window* (frame-leftside-window (current-frame)))
             (null (side-listing)))
    (when (eq (current-window) *side-window*) (next-window))
    (delete-leftside-window)
    (setf *side-window* nil)))

(defun close-side ()
  (let ((window (frame-leftside-window (current-frame))))
    (when window
      (let ((buffer (window-buffer window)))
        (when (eq (current-window) window) (next-window))
        (delete-leftside-window)
        (delete-buffer buffer)))))

(defun reveal (listing path)
  "Unfold the folders above PATH and put the cursor on it."
  (let ((changed nil))
    (loop :for parent := (parent-path path) :then (parent-path parent)
          :while (and parent
                      (string/= parent (listing-directory listing))
                      (inside-p parent (listing-directory listing)))
          :do (unless (gethash parent (listing-expanded listing))
                (setf (gethash parent (listing-expanded listing)) t
                      changed t)))
    (when (or changed
              (not (find path (listing-entries listing) :key #'entry-path :test #'string=)))
      (refresh listing :git nil))
    (move-cursor listing path (line-number-at-point (listing-cursor listing)))))

(defun follow-side ()
  (let ((listing (and *side-follow* (side-listing)))
        (file (buffer-filename (current-buffer))))
    (when (and listing file (not (equal file *followed*)))
      (setf *followed* file)
      (let ((path (as-path (pathname file))))
        (unless (inside-p path (listing-directory listing))
          (visit-directory listing (project-root (parent-path path))))
        (when (path-exists-p path) (reveal listing path))))))

(define-command dirvish-side () ()
  "Open the project tree at the left. When it is open, go to it; from inside, close it."
  (cond ((active-session) (editor-error "Close the full view first, with q"))
        ((side-listing)
         (let ((window (frame-leftside-window (current-frame))))
           (if (eq (current-window) window)
               (close-side)
               (setf (current-window) window))))
        (t (when (frame-leftside-window (current-frame))
             (editor-error "Another side window is open"))
           (let ((buffer (make-listing-buffer (project-root (start-place)) :side-p t)))
             (make-leftside-window buffer :width *side-width*)
             (setf (not-switchable-buffer-p buffer) t
                   *followed* nil
                   *side-window* (frame-leftside-window (current-frame)))
             (draw (buffer-listing buffer))
             (follow-side)))))
