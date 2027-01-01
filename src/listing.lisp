(in-package :lem-dirvish)

(define-major-mode dirvish-mode ()
    (:name "Dirvish"
     :keymap *dirvish-mode-keymap*)
  (setf (variable-value 'line-wrap :buffer (current-buffer)) nil
        (variable-value 'highlight-line :buffer (current-buffer)) t
        ;; short: the columns are narrow, and the title already says the folder
        (variable-value 'modeline-format :buffer (current-buffer))
        '(info-line (count-line nil :right))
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
  drawn-width                           ; the lines were written for this many columns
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

(defvar *color-of-type* (make-hash-table :test 'equal) "*file-colors* turned around, for speed.")
(defvar *color-of-type-from* nil "The value of *file-colors* it was made from.")

(defun type-attribute (type)
  (unless (eq *color-of-type-from* *file-colors*)
    (clrhash *color-of-type*)
    (loop :for (attribute . types) :in *file-colors*
          :do (dolist (type types) (setf (gethash type *color-of-type*) attribute)))
    (setf *color-of-type-from* *file-colors*))
  (and type (gethash (string-downcase type) *color-of-type*)))

(defun name-attribute (entry)
  (cond ((eq :broken (entry-type entry)) 'broken-attribute)
        ((entry-link entry) 'link-attribute)
        ((entry-directory-p entry) 'folder-attribute)
        ((null *file-colors*) nil)
        ((type-attribute (file-type-name (entry-name entry))))
        ((and (eq :file (entry-type entry)) (logtest #o111 (entry-mode entry))) 'program-attribute)))

(defun time-attribute (entry)
  "What changed in the last day stands out."
  (if (< (- (unix-now) (entry-mtime entry)) 86400) 'recent-attribute 'dim-attribute))

(defvar *file-icons*
  '((#xf1c5 "png" "jpg" "jpeg" "gif" "webp" "bmp" "heic" "avif" "tif" "tiff" "ico" "psd" "xcf" "svg")
    (#xf1c8 "mp4" "mov" "mkv" "webm" "avi" "m4v")
    (#xf1c7 "mp3" "flac" "wav" "ogg" "opus" "m4a")
    (#xf1c1 "pdf")
    (#xf1c6 "zip" "tar" "gz" "tgz" "xz" "bz2" "zst" "7z" "rar" "deb" "rpm" "iso" "apk" "whl")
    (#xf1c2 "doc" "docx" "odt")
    (#xf1c3 "xls" "xlsx" "ods" "csv")
    (#xf1c4 "ppt" "pptx")
    (#xf15c "txt" "org" "tex" "rst" "epub" "log")
    (#xe73e "md")
    (#xe73c "py")
    (#xe74e "js" "mjs" "jsx")
    (#xe628 "ts" "tsx")
    (#xe736 "html")
    (#xe749 "css" "scss")
    (#xe7a8 "rs")
    (#xe627 "go")
    (#xf489 "sh" "bash" "zsh" "fish")
    (#xf1c0 "sql" "db" "sqlite")
    (#xe632 "el")
    (#xf121 "lisp" "asd" "scm" "clj" "c" "h" "cpp" "hpp" "java" "kt" "rb" "php" "lua" "swift" "zig" "hs" "ml" "ex" "exs" "nix" "svelte" "vue")
    (#xf013 "json" "yaml" "yml" "toml" "ini" "conf" "cfg" "xml" "service" "desktop")
    (#xf023 "lock" "pem" "key" "gpg" "age" "env"))
  "Icons of the Nerd Fonts, version 3, by the type of file: lists of (NUMBER TYPE...).")

(defvar *icon-of-type*
  (let ((table (make-hash-table :test 'equal)))
    (loop :for (number . types) :in *file-icons*
          :do (dolist (type types) (setf (gethash type table) (string (code-char number)))))
    table))

(defun entry-icon (entry)
  "The icon and the space after it, always three columns: some icons are two wide."
  (let ((icon (icon-of entry))) (concatenate 'string icon (pad (- 3 (string-width icon))))))

(defun icon-of (entry)
  (cond ((entry-link entry) (string (code-char #xf0c1)))
        ((entry-directory-p entry) (string (code-char (if (string= ".git" (entry-name entry)) #xf1d3 #xf07b))))
        ((gethash (string-downcase (or (file-type-name (entry-name entry)) "")) *icon-of-type*))
        ((logtest #o111 (entry-mode entry)) (string (code-char #xf085)))
        (t (string (code-char #xf15b)))))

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
          (put (entry-icon entry) (name-attribute entry)))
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
            (put (format nil "~5@A " (format-age (entry-mtime entry))) (time-attribute entry)))
          (when (member :size attributes)
            (put (format nil "~6@A " (entry-size-text entry)) (if (entry-directory-p entry) 'dim-attribute nil))))))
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
    ;; the folders before the last one are quiet
    (let* ((path (fit (printable path) width)) (end (max 0 (1- (length path))))
           (last (or (position #\/ path :end end :from-end t) -1)))
      (insert-string point (subseq path 0 (1+ last)) :attribute 'dim-attribute)
      (insert-string point (subseq path (1+ last)) :attribute 'header-attribute))
    (insert-string point (fit (printable details) (- width (string-width path)))
                   :attribute 'dim-attribute)
    (insert-character point #\Newline)))

(defun info-line (window)
  "For the bar below: permissions, size and date of the file at the cursor."
  (let* ((listing (buffer-listing (window-buffer window))) (entry (and listing (entry-at (window-point window)))))
    (cond ((null entry) "  ")
          ((listing-side-p listing) (format nil "  ~A" (entry-size-text entry)))
          (t (fit (format nil "  ~A  ~A  ~A~@[  → ~A~]" (format-mode (entry-mode entry))
                          (if (entry-directory-p entry)
                              (format nil "~@[~D items~]" (entry-count entry))
                              (entry-size-text entry))
                          (format-date (entry-mtime entry))
                          (and (entry-link entry) (printable (entry-link entry))))
                  (max 10 (- (window-width window) 22)))))))

(defun count-line (window)
  "For the bar below: which file of how many, and the size of the marked ones."
  (let ((listing (buffer-listing (window-buffer window))))
    (if (null listing) ""
        (let* ((entries (listing-entries listing)) (marks (listing-marks listing)))
          (if (plusp (hash-table-count marks))
              (format nil "~D marked, ~A  " (hash-table-count marks)
                      (format-size (loop :for entry :in entries
                                         :when (and (gethash (entry-path entry) marks) (eq :file (entry-type entry)))
                                           :sum (entry-size entry))))
              (format nil "~D of ~D  " (max 0 (min (length entries) (1- (line-number-at-point (window-point window))))) (length entries)))))))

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
    (setf (listing-drawn-width listing) width)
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
          (buffer-directory buffer) (as-pathname directory :directory t))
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
