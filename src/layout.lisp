(in-package :lem-dirvish)

;;; The full view has a frame of its own.  The windows the user had stay in the
;;; old frame, untouched, and come back exactly as they were.

(defstruct session
  old-frame frame
  window                                ; the listing's
  listing parent-buffer preview-buffer
  size                                  ; of the display when it opened
  width                                 ; of the display that the columns are for
  shown timer)

(defvar *session* nil)

(defun active-session ()
  (and *session* (eq (current-frame) (session-frame *session*)) *session*))

(defun save-window-point ()
  (move-point (lem-core::%window-point (current-window))
              (buffer-point (window-buffer (current-window)))))

(defun show-frame (frame)
  (map-frame (implementation) frame)
  (notify-frame-redisplay-required frame))

(defun column-widths (width)
  "Widths of the parent, listing and preview columns; 0 leaves a column out."
  (let* ((parent (if (< width 100) 0 (max 14 (floor (* width (first *layout*))))))
         (preview (if (< width 70) 0 (floor (* width (second *layout*))))))
    (values parent (- width parent preview) preview)))

(defun show-in-window (window buffer)
  (with-current-window window (switch-to-buffer buffer nil nil)))

(defun make-columns (session)
  "Split the window of the list, the only one, into the columns that fit the display."
  (setf (session-width session) (display-width))
  (multiple-value-bind (parent list preview) (column-widths (display-width))
    (when (plusp parent)
      (split-window-horizontally (current-window) :width parent)
      (let ((left (current-window))
            (right (find (current-window) (window-list) :test-not #'eq)))
        (setf (session-parent-buffer session) (make-pane-buffer "*Dirvish parent*"))
        (show-in-window left (session-parent-buffer session))
        (setf (current-window) right)))
    (let ((window (current-window)))
      (setf (session-window session) window)
      (when (plusp preview)
        (let ((before (window-list)))
          (split-window-horizontally window :width list)
          (setf (session-preview-buffer session) (make-pane-buffer "*Dirvish preview*"))
          (show-in-window (first (set-difference (window-list) before))
                          (session-preview-buffer session))))
      (setf (current-window) window))))

(defun delete-panes (session)
  (dolist (buffer (list (session-parent-buffer session) (session-preview-buffer session)))
    (when (and buffer (not (deleted-buffer-p buffer))) (delete-buffer buffer)))
  (setf (session-parent-buffer session) nil
        (session-preview-buffer session) nil))

(defun fit-columns (session)
  "Make the columns again when the display has another width: one may fit now, or not any more."
  (unless (or (eql (session-width session) (display-width))
              (deleted-window-p (session-window session))
              (floating-window-p (current-window))) ; a question is open: after it
    (setf (current-window) (session-window session))
    (delete-other-windows)
    (delete-panes session)
    (make-columns session)
    (setf (session-shown session) nil)
    (draw (session-listing session))
    (update-panes session)))

(defun open-session (buffer)
  "Show the listing BUFFER in the full view."
  (when *session* (close-session))
  (let* ((old (current-frame))
         (session (make-session :old-frame old
                                :listing (buffer-listing buffer)
                                :size (cons (display-width) (display-height)))))
    (save-window-point)
    (let ((frame (make-frame old)))
      (setf (session-frame session) frame)
      (show-frame frame)
      (setup-frame frame buffer)
      (setf (current-buffer) buffer))
    (setf (session-window session) (current-window))
    (make-columns session)
    (setf *session* session)
    (draw (session-listing session))
    (update-panes session)))

(defun close-session ()
  "Bring back the windows that were there before.  Returns the listing's buffer."
  (let ((session (shiftf *session* nil)))
    (when session
      (when (session-timer session) (stop-timer (session-timer session)))
      (when (eq (current-frame) (session-frame session))
        (save-window-point)
        (show-frame (session-old-frame session))
        (setf (current-buffer) (window-buffer (current-window)))
        (move-point (buffer-point (current-buffer))
                    (lem-core::%window-point (current-window)))
        (unless (equal (session-size session) (cons (display-width) (display-height)))
          (update-on-display-resized)))
      (teardown-frame (session-frame session))
      (delete-panes session)
      (listing-buffer (session-listing session)))))

(defun update-panes (session)
  "Make the parent and preview columns match the cursor."
  (let* ((listing (session-listing session))
         (entry (current-entry listing))
         (hidden (listing-hidden listing))
         (shown (session-shown session))
         (now (list (listing-directory listing)
                    (and entry (entry-path entry))
                    (and entry (entry-mtime entry))
                    hidden)))
    (unless (equal shown now)
      (setf (session-shown session) now)
      (when (and (session-parent-buffer session)
                 (not (and (equal (first shown) (first now)) (equal (fourth shown) (fourth now)))))
        (show-parent (session-parent-buffer session) (listing-directory listing) :hidden hidden))
      (when (session-preview-buffer session)
        (show-preview (session-preview-buffer session) entry :hidden hidden)))))

(defun schedule-panes (session)
  "Update the panes once the keys stop, so that holding a key down stays fast."
  (if *async*
      (let ((timer (or (session-timer session)
                       (setf (session-timer session)
                             (make-idle-timer (lambda ()
                                                (when (active-session)
                                                  (update-panes (active-session))
                                                  (redraw-display)))
                                              :name "lem-dirvish preview")))))
        (stop-timer timer)
        (start-timer timer 40))
      (update-panes session)))

(defun stay-on-files ()
  "Keep the cursor off the title and the empty last line."
  (let ((listing (buffer-listing)))
    (when (and listing (listing-entries listing) (null (current-entry listing)))
      (move-cursor listing nil (max 2 (line-number-at-point (listing-cursor listing)))))))

(defun after-command ()
  (let ((session (active-session)))
    (stay-on-files)
    (cond ((null session)
           (close-empty-side)
           (follow-side))
          ;; the list was killed (C-x k) or its window deleted: that closes everything
          ((or (deleted-buffer-p (listing-buffer (session-listing session)))
               (deleted-window-p (session-window session)))
           (dirvish-quit))
          ;; something else was opened in the listing's window: go there for real
          ((and (eq (current-window) (session-window session))
                (null (buffer-listing (window-buffer (current-window)))))
           (let ((buffer (window-buffer (current-window)))
                 (listing (close-session)))
             (delete-buffer listing)
             (switch-to-buffer buffer)))
          ((eq (current-window) (session-window session))
           (setf (session-listing session) (buffer-listing (window-buffer (current-window))))
           (fit-columns session)
           (schedule-panes session)))))

;;; the display or a window has another size

(defun after-resize ()
  (let ((session (active-session)))
    (when session (fit-columns session)))
  (dolist (listing (all-listings))
    (when (and (listing-window listing)
               (not (eql (listing-drawn-width listing) (listing-width listing))))
      (draw listing))))

(defvar *resize-noted* nil)

(defun note-resize (window)
  "Lem is still moving its windows when it calls this: do the work after it ends."
  (when (and *async* (not *resize-noted*)
             (or (active-session) (buffer-listing (window-buffer window))))
    (setf *resize-noted* t)
    (send-event (lambda ()
                  (setf *resize-noted* nil)
                  (after-resize)
                  (redraw-display)))))

(add-hook *window-size-change-functions* 'note-resize)
