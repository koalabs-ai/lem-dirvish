(in-package :lem-dirvish)

(defun start-place ()
  "The folder of the current buffer, and the file to put the cursor on."
  (let ((file (buffer-filename (current-buffer))))
    (values (as-path (pathname (buffer-directory)))
            (and file (as-path (pathname file))))))

(define-command dirvish () ()
  "Open the file manager on the whole screen, at the current file.
When it is already open, go to its list; q closes it."
  (cond ((active-session) (setf (current-window) (session-window *session*)))
        (t (let ((listing (buffer-listing)))
             (if (and listing (not (listing-side-p listing)))
                 (open-session (current-buffer))
                 (multiple-value-bind (directory file) (start-place)
                   (when (typep (current-window) 'lem-core::side-window) (next-window))
                   (open-session (make-listing-buffer directory :select file))))))))

(define-command dirvish-dwim () ()
  "Open the file manager at the current file: on the whole screen when this is
the only window, and in this window only when there are more."
  (if (or (active-session)
          (and (one-window-p) (null (frame-leftside-window (current-frame)))))
      (dirvish)
      (multiple-value-bind (directory file) (start-place)
        (let ((buffer (directory-buffer directory)))
          (switch-to-buffer buffer)
          (draw (buffer-listing buffer))
          (move-cursor (buffer-listing buffer) file)))))

(define-command dirvish-layout-toggle () ()
  "Change between the full view and this window only."
  (let ((listing (current-listing)))
    (cond ((listing-side-p listing) (editor-error "The side tree has no full view"))
          ((active-session)
           (switch-to-buffer (close-session))
           (draw listing))
          (t (let ((buffer (current-buffer)))
               ;; leave the previous buffer in the window to come back to
               (switch-to-buffer (or (other-buffer) buffer))
               (open-session buffer))))))

(define-command dirvish-quit () ()
  "Close the file manager and bring back what was there."
  (let ((listing (buffer-listing)))
    (cond (*session*
           (let ((buffer (close-session)))
             (unless (or (deleted-buffer-p buffer) (get-buffer-windows buffer))
               (delete-buffer buffer))))
          ((null listing) (message "Dirvish is not open"))
          ((listing-side-p listing) (close-side))
          (t (quit-window (current-window) :kill-buffer t)))))

(defun ask-buffer-to-kill ()
  (let ((name (buffer-name (current-buffer))))
    (if (listing-side-p (current-listing))
        ;; Lem does not list the buffer of the tree, so its own prompt refuses it
        (prompt-for-string "Kill buffer: " :initial-value name)
        (prompt-for-buffer "Kill buffer: " :default name :existing t))))

(define-command dirvish-kill-buffer (&optional (name (ask-buffer-to-kill))) ()
  "Kill a buffer. When it is this file list, close the file manager."
  (if (equal name (buffer-name (current-buffer)))
      (dirvish-quit)
      (kill-buffer name)))

(defun visit-file (path)
  (let ((directory (parent-path path)))
    (if (find-if (lambda (char) (find char "[]*?\\")) directory)
        ;; `find-file' of Lem 2.3.0 escapes these folders twice and finds nothing.
        ;; The name of the file is the part that this version wants escaped.
        (switch-to-buffer
         (find-file-buffer
          (if (find-symbol "VIRTUAL-DIRECTORY-EXISTS-P" :lem/buffer/file-utils)
              path
              (join-path directory (file-namestring (as-pathname path))))))
        (find-file (as-pathname path)))))

(defun open-file (path)
  (cond ((active-session)
         (delete-buffer (close-session)))
        ((typep (current-window) 'lem-core::side-window)
         (next-window)))
  (visit-file path))

(defun entry-deepest-path (entry)
  (if (entry-collapsed entry)
      (join-path (entry-path entry) (entry-collapsed entry))
      (entry-path entry)))

(define-command dirvish-open () ()
  "Open the file, or go into the folder."
  (let ((listing (current-listing))
        (entry (required-entry)))
    (cond ((eq :broken (entry-type entry))
           (editor-error "The link points to nothing: ~A" (entry-link entry)))
          ((not (entry-directory-p entry)) (open-file (entry-path entry)))
          ((listing-side-p listing) (dirvish-subtree-toggle))
          (t (visit-directory listing (entry-deepest-path entry))))))

(define-command dirvish-open-other-window () ()
  "Open the file in another window."
  (let ((path (entry-path (required-entry))))
    (when (active-session)
      (delete-buffer (close-session)))
    (when (typep (current-window) 'lem-core::side-window) (next-window))
    (when (one-window-p) (split-window-sensibly (current-window)))
    (next-window)
    (visit-file path)))

(define-command dirvish-up () ()
  "Go to the folder that holds this one."
  (let* ((listing (current-listing))
         (directory (listing-directory listing))
         (parent (parent-path directory)))
    (if parent
        (visit-directory listing parent directory)
        (message "This is the top folder"))))

(define-command dirvish-refresh () ()
  "Read the folder again."
  (let ((session (active-session)))
    (when session (setf (session-shown session) nil)))
  (refresh (current-listing)))

(define-command dirvish-subtree-toggle () ()
  "Show or hide what a folder holds, in place."
  (let* ((listing (current-listing))
         (entry (required-entry))
         (path (entry-path entry))
         (expanded (listing-expanded listing)))
    (cond ((not (entry-directory-p entry))
           ;; on a file: close the folder it is in
           (let ((parent (parent-path path)))
             (when (and (plusp (entry-depth entry)) (gethash parent expanded))
               (remhash parent expanded)
               (refresh listing :git nil)
               (move-cursor listing parent))))
          (t (if (gethash path expanded)
                 (remhash path expanded)
                 (setf (gethash path expanded) t))
             (refresh listing :git nil)))))

(define-command dirvish-toggle-hidden () ()
  "Show or hide names that start with a dot."
  (let ((listing (current-listing)))
    (setf (listing-hidden listing) (not (listing-hidden listing)))
    (refresh listing :git nil)))

(define-command dirvish-sort () ()
  "Choose the order; the same order again reverses it."
  (let* ((listing (current-listing))
         (char (prompt-for-character "Sort by: [n]ame [t]ime [s]ize t[y]pe [r]everse "))
         (sort (cdr (assoc char '((#\n . :name) (#\t . :time) (#\s . :size) (#\y . :type))))))
    (cond ((eql char #\r)
           (setf (listing-reverse listing) (not (listing-reverse listing))))
          ((null sort) (editor-error "No order for that key"))
          ((eq sort (listing-sort listing))
           (setf (listing-reverse listing) (not (listing-reverse listing))))
          (t (setf (listing-sort listing) sort
                   (listing-reverse listing) nil)))
    (refresh listing :git nil)))

(defun narrow (listing text)
  (setf (listing-filter listing) text)
  (refresh listing :git nil))

(define-command dirvish-narrow () ()
  "Show only the names that contain every word typed.  Empty shows all."
  (let ((listing (current-listing)))
    (narrow listing (prompt-for-string "Only names with: "
                                       :initial-value (listing-filter listing)))))

(defun quick-access-prompt ()
  (format nil "Go to: ~{~A~^  ~} "
          (loop :for (key directory label) :in *quick-access*
                :collect (format nil "[~A] ~A" key (or label directory)))))

(define-command dirvish-quick-access () ()
  "Jump to one of the places in *quick-access*."
  (let* ((char (prompt-for-character (quick-access-prompt)))
         (place (find (string char) *quick-access* :key #'first :test #'string=)))
    (unless place (editor-error "No place for that key"))
    (let ((directory (as-path (second place)))
          (listing (buffer-listing)))
      (if listing
          (visit-directory listing directory)
          (switch-to-buffer (directory-buffer directory))))))

;;; marks

(defun set-mark-here (value)
  (let* ((listing (current-listing))
         (entry (current-entry listing)))
    (when entry
      (if value
          (setf (gethash (entry-path entry) (listing-marks listing)) t)
          (remhash (entry-path entry) (listing-marks listing)))
      (draw-mark listing))
    (line-offset (listing-cursor listing) 1)
    (stay-on-files)))

(define-command dirvish-mark () () "Mark this file." (set-mark-here t))
(define-command dirvish-unmark () () "Take the mark off this file." (set-mark-here nil))

(define-command dirvish-unmark-all () ()
  "Take every mark off."
  (clrhash (listing-marks (current-listing)))
  (draw (current-listing)))

(define-command dirvish-toggle-marks () ()
  "Mark what is not marked, and the other way round."
  (let ((listing (current-listing)))
    (dolist (entry (listing-entries listing))
      (when (zerop (entry-depth entry))
        (if (gethash (entry-path entry) (listing-marks listing))
            (remhash (entry-path entry) (listing-marks listing))
            (setf (gethash (entry-path entry) (listing-marks listing)) t))))
    (draw listing)))

(defun without-nested (paths)
  "PATHS without those inside another of them."
  (remove-if (lambda (path)
               (some (lambda (other) (and (string/= path other) (inside-p path other))) paths))
             paths))

(defun selected-paths (listing)
  "The marked files that are on screen, or the one under the cursor.
Marks left in other folders do not count: only `yank' reaches those."
  (let ((marked (loop :for entry :in (listing-entries listing)
                      :when (gethash (entry-path entry) (listing-marks listing))
                        :collect (entry-path entry))))
    (or (without-nested marked)
        (list (entry-path (required-entry))))))

(defun all-marked-paths ()
  (without-nested
   (remove-duplicates (mapcan #'marked-paths (all-listings)) :test #'string=)))

(defun describe-paths (paths)
  (if (rest paths)
      (format nil "~D files" (length paths))
      (base-name (first paths))))

;;; changes

(defun clear-marks (paths)
  (dolist (listing (all-listings))
    (dolist (path paths) (remhash path (listing-marks listing)))))

(defun run-operation (doing done function &optional then)
  "Call FUNCTION in the background and refresh every listing at the end."
  (message "~A…" doing)
  (in-background function
                 (lambda (value)
                   (when (and then (not (typep value 'error))) (funcall then))
                   (refresh-all)
                   (if (typep value 'error)
                       (message "Failed: ~A" value)
                       (message "~A" done)))))

(defun start-transfer (action pairs)
  (when pairs
    (loop :for (source . target) :in pairs
          :do (handler-case (check-transfer action source target)
                (operation-error (e) (editor-error "~A" e))))
    (let* ((sources (mapcar #'car pairs))
           (what (describe-paths sources)))
      (destructuring-bind (doing done)
          (ecase action
            (:copy '("Copying" "Copied"))
            (:move '("Moving" "Moved"))
            (:link '("Linking" "Linked")))
        (run-operation (format nil "~A ~A" doing what)
                       (format nil "~A ~A" done what)
                       (lambda () (transfer action pairs))
                       (lambda ()
                         (when (eq action :move)
                           (loop :for (source . target) :in pairs
                                 :do (follow-moved-buffers source target)))
                         (clear-marks sources)))))))

(defun resolve-target (paths answer)
  "Pairs for PATHS given ANSWER, a folder to put them in or, for one file, a new name."
  (let ((target (as-path answer)))
    (cond ((directory-path-p target) (plan-transfer paths target))
          ((rest paths) (editor-error "Not a folder: ~A" (short-path target)))
          ((not (directory-path-p (parent-path target)))
           (editor-error "No such folder: ~A" (short-path (parent-path target))))
          (t (list (cons (first paths) target))))))

(defun prompt-target (verb listing paths)
  (let ((answer (prompt-for-string
                 (format nil "~A ~A to: " verb (describe-paths paths))
                 :initial-value (if (rest paths)
                                    (join-path (listing-directory listing) "")
                                    (first paths)))))
    (if (alexandria:starts-with #\~ answer)
        answer
        (if (alexandria:starts-with #\/ answer)
            answer
            (join-path (listing-directory listing) answer)))))

(define-command dirvish-copy () ()
  "Copy the marked files, or this one, to a folder or a new name."
  (let* ((listing (current-listing)) (paths (selected-paths listing)))
    (start-transfer :copy (resolve-target paths (prompt-target "Copy" listing paths)))))

(define-command dirvish-rename () ()
  "Rename this file, or move the marked files to a folder."
  (let* ((listing (current-listing)) (paths (selected-paths listing)))
    (start-transfer :move (resolve-target paths (prompt-target "Move" listing paths)))))

(defun yank-here (action)
  (let ((paths (all-marked-paths))
        (directory (listing-directory (current-listing))))
    (unless paths (editor-error "Mark files first, with m"))
    (start-transfer action (plan-transfer paths directory))))

(define-command dirvish-yank () ()
  "Copy here the files marked in any folder." (yank-here :copy))
(define-command dirvish-yank-move () ()
  "Move here the files marked in any folder." (yank-here :move))
(define-command dirvish-yank-link () ()
  "Make links here to the files marked in any folder." (yank-here :link))

(define-command dirvish-delete () ()
  "Move the marked files, or this one, to the trash."
  (let ((paths (selected-paths (current-listing))))
    (when (prompt-for-y-or-n-p (format nil "Move ~A to the trash" (describe-paths paths)))
      (run-operation (format nil "Moving ~A to the trash" (describe-paths paths))
                     (format nil "~A is in the trash" (describe-paths paths))
                     (lambda () (trash paths))
                     (lambda () (clear-marks paths))))))

(define-command dirvish-make-directory () ()
  "Make a new folder here."
  (let* ((listing (current-listing))
         (name (string-trim " " (prompt-for-string "New folder: ")))
         (path (trim-slash (join-path (listing-directory listing) name))))
    (when (string= name "") (editor-error "A folder needs a name"))
    (when (path-exists-p path) (editor-error "~A already exists" name))
    (ensure-directories-exist (as-pathname path :directory t))
    (refresh listing)
    (move-cursor listing path)))

(define-command dirvish-copy-path () ()
  "Copy the full path of the marked files, or this one."
  (let ((text (format nil "~{~A~^~%~}" (selected-paths (current-listing)))))
    (copy-to-clipboard-with-killring text)
    (message "Copied: ~A" text)))

(defun preview-call (function &rest arguments)
  (let* ((session (or (active-session) (editor-error "Only in the full view")))
         (buffer (session-preview-buffer session)) (media (and buffer (media '#:buffer-media buffer))))
    (unless media (editor-error "Not a picture, a PDF or a video"))
    (apply #'media function media arguments)))

(define-command dirvish-play () ()
  "Play the video or the sound at the cursor in the preview; again, pause."
  (preview-call '#:toggle-play))

(define-command dirvish-next-page () () "Next page of the PDF in the preview." (preview-call '#:turn-page 1))
(define-command dirvish-previous-page () () "Page before, in the preview." (preview-call '#:turn-page -1))

(define-command dirvish-info () ()
  "Show the details of this file."
  (let* ((listing (current-listing))
         (entry (required-entry))
         (git (listing-git listing))
         (commit (and git (gethash (entry-path entry) (git-info-messages git)))))
    (message "~A~@[~%last commit: ~A~]" (entry-details entry) commit)))

(define-command dirvish-help () ()
  "Show the keys."
  (message "~{~A~^~%~}"
           '("Return open    o other window   ^ up          Tab unfold      q close"
             "m mark         u unmark         U unmark all  t invert marks  g refresh"
             "C copy         R rename/move    D trash       + new folder    w copy path"
             "y y copy marked here    y m move marked here    y l link marked here"
             "/ narrow       s sort           . hidden      a places        i details"
             "v play video   J K pages of a PDF               M-t full view or one window")))

(define-command dirvish-replace-directory-mode () ()
  "Open folders with Dirvish everywhere, also from find-file."
  (setf *find-directory-function* 'directory-buffer))
