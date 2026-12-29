(in-package :lem-dirvish)

(define-major-mode dirvish-mode ()
    (:name "Dirvish"
     :keymap *dirvish-mode-keymap*)
  (setf (variable-value 'line-wrap :buffer (current-buffer)) nil
        (variable-value 'highlight-line :buffer (current-buffer)) t
        ;; short: the columns are narrow, and the title already says the folder
        (variable-value 'modeline-format :buffer (current-buffer))
        '("  Dirvish" (modeline-posline nil :right))
        (buffer-read-only-p (current-buffer)) t))

(defstruct listing
  buffer directory
  side-p
  (attributes *attributes*)
  (hidden *show-hidden*)
  (sort *sort*)
  reverse
  (filter "")
  entries                               ; what is on screen, top to bottom
  (expanded (make-hash-table :test 'equal))
  (marks (make-hash-table :test 'equal))
  (last-seen (make-hash-table :test 'equal)) ; folder -> path the cursor was on
  git
  (generation 0))                       ; old background answers are dropped

(defun buffer-listing (&optional (buffer (current-buffer)))
  (buffer-value buffer 'listing))

(defun current-listing ()
  (or (buffer-listing) (editor-error "This is not a Dirvish buffer")))

(defun all-listings ()
  (loop :for buffer :in (buffer-list)
        :for listing := (buffer-listing buffer)
        :when listing :collect listing))

;;; which entries to show

(defun filter-words (listing)
  (remove "" (uiop:split-string (listing-filter listing) :separator " ") :test #'string=))

(defun collect-entries (listing)
  (let ((words (filter-words listing)))
    (labels ((matchp (entry)
               (every (lambda (w) (search w (entry-name entry) :test #'char-equal)) words))
             (walk (directory depth)
               (loop :for entry :in (read-directory directory
                                                    :hidden (listing-hidden listing)
                                                    :sort (listing-sort listing)
                                                    :reverse (listing-reverse listing)
                                                    :inside (not (listing-side-p listing)))
                     :for below := (when (and (entry-directory-p entry)
                                              (gethash (entry-path entry) (listing-expanded listing)))
                                     (walk (entry-path entry) (1+ depth)))
                     :do (setf (entry-depth entry) depth)
                     :when (or below (matchp entry))
                       :append (cons entry below))))
      (walk (listing-directory listing) 0))))

;;; drawing

(defun fit (string width)
  "STRING cut to WIDTH columns."
  (cond ((<= width 0) "")
        ((<= (string-width string) width) string)
        (t (loop :with used := 0
                 :for i :from 0 :below (length string)
                 :for w := (string-width (string (char string i)))
                 :while (<= (+ used w) (1- width))
                 :do (incf used w)
                 :finally (return (concatenate 'string (subseq string 0 i) "…"))))))

(defun printable (string)
  "STRING with control characters replaced, so that a name is always one line."
  (substitute-if #\? (lambda (c) (or (char< c #\Space) (char= c #\Rubout))) string))

(defun pad (width) (make-string (max 0 width) :initial-element #\Space))

(defun state-attribute (state)
  (case state
    (#\! 'git-conflict-attribute)
    ((#\? #\A) 'git-added-attribute)
    (t 'git-modified-attribute)))

(defun name-attribute (entry)
  (cond ((eq :broken (entry-type entry)) 'broken-attribute)
        ((entry-link entry) 'link-attribute)
        ((entry-directory-p entry) 'folder-attribute)))

(defun entry-icon (entry)
  (or (if (entry-directory-p entry)
          (icon-string "folder")
          (or (icon-string-by-ext (file-type-name (entry-name entry)))
              (icon-string-by-ext "txt")))
      ""))

(defun entry-size-text (entry)
  (cond ((entry-directory-p entry) (if (entry-count entry) (princ-to-string (entry-count entry)) ""))
        ((eq :file (entry-type entry)) (format-size (entry-size entry)))
        (t "-")))

(defun attributes-that-fit (listing width)
  "The name matters most: a narrow listing leaves out the size, then the age."
  (let ((attributes (listing-attributes listing)))
    (when (< width 40) (setf attributes (remove :size attributes)))
    (when (< width 30) (setf attributes (remove :time attributes)))
    attributes))

(defun insert-entry (point listing entry width)
  (with-point ((start point))
    (let* ((attributes (attributes-that-fit listing width))
           (state (and (member :git attributes) (git-state (listing-git listing) entry)))
           (marked (gethash (entry-path entry) (listing-marks listing)))
           (right (+ (if (member :time attributes) 6 0)
                     (if (member :size attributes) 7 0)))
           (body (- width right))
           (column 0))
      (flet ((put (string &optional attribute)
               (incf column (string-width string))
               (if attribute
                   (insert-string point string :attribute attribute)
                   (insert-string point string))))
        (put (if marked "*" " ") 'mark-attribute)
        (when (member :git attributes)
          (put (string (or state #\Space)) (state-attribute state)))
        (put (pad (* 2 (entry-depth entry))))
        (put (cond ((not (entry-directory-p entry)) "  ")
                   ((gethash (entry-path entry) (listing-expanded listing)) "▾ ")
                   (t "▸ "))
             'dim-attribute)
        (when (and *icons* (member :icon attributes))
          (put (entry-icon entry))
          (put " "))
        (put (fit (printable (concatenate 'string (entry-name entry)
                                          (if (entry-directory-p entry) "/" "")))
                  (- body column))
             (name-attribute entry))
        (when (entry-collapsed entry)
          (put (fit (printable (concatenate 'string (entry-collapsed entry) "/")) (- body column))
               'dim-attribute))
        (when (entry-link entry)
          (put (fit (printable (format nil " → ~A" (entry-link entry))) (- body column))
               'dim-attribute))
        (when (member :message attributes)
          (let ((message (and (listing-git listing)
                              (gethash (entry-path entry) (git-info-messages (listing-git listing)))))
                (from (max (+ column 2) (floor body 2))))
            (when (and message (< (+ from 12) body))
              (put (pad (- from column)))
              (put (fit (printable message) (- body from 1)) 'dim-attribute))))
        (when (plusp right)
          (put (pad (- body column)))
          (when (member :time attributes)
            (put (format nil "~5@A " (format-age (entry-mtime entry))) 'dim-attribute))
          (when (member :size attributes)
            (put (format nil "~6@A " (entry-size-text entry)))))))
    (insert-character point #\Newline)
    (put-text-property start point 'entry entry)))

(defun marked-paths (listing)
  (sort (alexandria:hash-table-keys (listing-marks listing)) #'string<))

(defun insert-header (point listing width)
  (let* ((git (listing-git listing))
         (marks (hash-table-count (listing-marks listing)))
         (details (format nil "~@[  on ~A~]~:[  by ~(~A~)~;~*~]~:[~;  reversed~]~@[  only \"~A\"~]~:[~;  ~:*~D marked~]"
                          (and git (git-info-branch git))
                          (eq :name (listing-sort listing)) (listing-sort listing)
                          (listing-reverse listing)
                          (and (string/= "" (listing-filter listing)) (listing-filter listing))
                          (and (plusp marks) marks)))
         (path (if (listing-side-p listing)
                   (base-name (listing-directory listing))
                   (short-path (listing-directory listing)))))
    (insert-string point (fit (printable path) width) :attribute 'header-attribute)
    (insert-string point (fit (printable details) (- width (string-width path)))
                   :attribute 'dim-attribute)
    (insert-character point #\Newline)))

(defun listing-width (listing)
  (let ((window (or (first (get-buffer-windows (listing-buffer listing)))
                    (let ((side (frame-leftside-window (current-frame))))
                      (and side (eq (window-buffer side) (listing-buffer listing)) side)))))
    (max 12 (1- (cond (window (window-width window))
                      ((listing-side-p listing) *side-width*)
                      (t (display-width)))))))

(defun listing-window (listing)
  (find-if (lambda (w) (and w (eq (window-buffer w) (listing-buffer listing))))
           (cons (frame-leftside-window (current-frame)) (window-list))))

(defun listing-cursor (listing)
  "The point the user sees in LISTING."
  (let ((window (listing-window listing)))
    (if window (window-point window) (buffer-point (listing-buffer listing)))))

(defun entry-at (point)
  (with-point ((p point))
    (text-property-at (line-start p) 'entry)))

(defun current-entry (&optional (listing (current-listing)))
  (entry-at (listing-cursor listing)))

(defun required-entry ()
  (or (current-entry) (editor-error "No file on this line")))

(defun move-cursor (listing path &optional (line 2))
  "Put the cursor on PATH, or on LINE when PATH is not shown.  True if it is shown."
  (let* ((index (and path (position path (listing-entries listing)
                                    :key #'entry-path :test #'string=)))
         (last (max 1 (1+ (length (listing-entries listing)))))
         (line (if index (+ 2 index) (max 1 (min line last))))
         (points (list (listing-cursor listing) (buffer-point (listing-buffer listing)))))
    (dolist (point points)
      (move-to-line point line)
      (line-start point))
    (let ((window (listing-window listing)))
      (when window (window-see window)))
    (and index t)))

(defun draw (listing)
  "Write the entries again, keeping the cursor on the same file."
  (let* ((buffer (listing-buffer listing))
         (cursor (listing-cursor listing))
         (old (entry-at cursor))
         (line (line-number-at-point cursor))
         (width (listing-width listing)))
    (with-buffer-read-only buffer nil
      (let ((*inhibit-read-only* t))
        (erase-buffer buffer)
        (with-point ((point (buffer-start-point buffer) :left-inserting))
          (insert-header point listing width)
          (dolist (entry (listing-entries listing))
            (insert-entry point listing entry width))
          (when (null (listing-entries listing))
            (insert-string point (if (string= "" (listing-filter listing))
                                     "  (empty)"
                                     "  (nothing matches)")
                           :attribute 'dim-attribute)))))
    (setf (buffer-read-only-p buffer) t)
    (buffer-unmark buffer)
    (move-cursor listing (and old (entry-path old)) line)))

(defun draw-mark (listing)
  "Show the mark of the current line and the count, without drawing the rest."
  (let* ((buffer (listing-buffer listing))
         (entry (current-entry listing))
         (marked (gethash (entry-path entry) (listing-marks listing))))
    (with-buffer-read-only buffer nil
      (let ((*inhibit-read-only* t))
        (with-point ((point (listing-cursor listing) :left-inserting))
          (line-start point)
          (delete-character point 1)
          (insert-string point (if marked "*" " ") :attribute 'mark-attribute 'entry entry))
        (with-point ((point (buffer-start-point buffer) :left-inserting)
                     (end (buffer-start-point buffer)))
          (line-offset end 1)
          (delete-between-points point end)
          (insert-header point listing (listing-width listing)))))
    (setf (buffer-read-only-p buffer) t)
    (buffer-unmark buffer)))

(defun forget-gone-marks (listing)
  (dolist (path (marked-paths listing))
    (unless (path-exists-p path) (remhash path (listing-marks listing)))))

(defun refresh-git (listing)
  (when (intersection '(:git :message) (listing-attributes listing))
    (let ((generation (incf (listing-generation listing)))
          (directory (listing-directory listing))
          (messages (and (member :message (listing-attributes listing)) t)))
      (in-background
       (lambda () (read-git directory :messages messages))
       (lambda (info)
         (when (and (= generation (listing-generation listing))
                    (not (deleted-buffer-p (listing-buffer listing))))
           (setf (listing-git listing) (if (git-info-p info) info nil))
           (draw listing)))))))

(defun refresh (listing &key (git t))
  "Read the folder again."
  (forget-gone-marks listing)
  (setf (listing-entries listing) (collect-entries listing))
  (draw listing)
  (when git (refresh-git listing)))

(defun refresh-all ()
  (dolist (listing (all-listings))
    (when (directory-path-p (listing-directory listing))
      (refresh listing))))

(defun listing-buffer-name (directory)
  ;; no "/" at the end: completions take such a name for a folder to go into
  (let ((name (string-right-trim "/" (short-path directory))))
    (if (string= name "") "/" name)))

(defun visit-directory (listing directory &optional select)
  "Show DIRECTORY in LISTING with the cursor on SELECT, or where it last was."
  (unless (directory-path-p directory)
    (editor-error "Not a folder: ~A" (short-path directory)))
  (let ((old (current-entry listing))
        (buffer (listing-buffer listing)))
    (when old
      (setf (gethash (listing-directory listing) (listing-last-seen listing)) (entry-path old)))
    (let ((git (listing-git listing)))
      (unless (and git (inside-p directory (git-info-root git)))
        (setf (listing-git listing) nil)))
    (setf (listing-directory listing) directory
          (listing-filter listing) ""
          (buffer-directory buffer) (sb-ext:native-namestring (as-pathname directory :directory t)))
    (unless (listing-side-p listing)
      (let ((name (listing-buffer-name directory)))
        (unless (string= name (buffer-name buffer))
          (buffer-rename buffer (if (get-buffer name) (unique-buffer-name name) name)))))
    (refresh listing)
    (move-cursor listing (or select (gethash directory (listing-last-seen listing))) 2)))

(defun make-listing-buffer (directory &key select side-p)
  (let* ((directory (as-path directory))
         (name (if side-p "*Dirvish side*" (listing-buffer-name directory)))
         (buffer (make-buffer (if (get-buffer name) (unique-buffer-name name) name)
                              :temporary side-p :enable-undo-p nil))
         (listing (make-listing :buffer buffer :directory directory :side-p side-p
                                :attributes (if side-p *side-attributes* *attributes*))))
    (setf (buffer-value buffer 'listing) listing)
    (change-buffer-mode buffer 'dirvish-mode)
    (visit-directory listing directory select)
    buffer))

(defun directory-buffer (directory)
  "A buffer that lists DIRECTORY: the open one, or a new one."
  (let* ((path (as-path (if (stringp directory) directory (pathname directory))))
         (open (find path (remove-if #'listing-side-p (all-listings))
                     :key #'listing-directory :test #'string=)))
    (cond ((not (directory-path-p path)) (editor-error "Not a folder: ~A" path))
          (open (refresh open) (listing-buffer open))
          (t (make-listing-buffer path)))))
