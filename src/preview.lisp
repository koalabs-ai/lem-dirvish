(in-package :lem-dirvish)

(define-major-mode dirvish-preview-mode ()
    (:name "Preview"
     :keymap *dirvish-preview-mode-keymap*)
  (setf (variable-value 'line-wrap :buffer (current-buffer)) nil
        (variable-value 'highlight-line :buffer (current-buffer)) nil
        (variable-value 'modeline-format :buffer (current-buffer)) '(pane-title)))

(defun pane-title (window)
  (format nil "  ~@[~A~]" (buffer-value (window-buffer window) 'title)))

(defun media (function &rest arguments)
  "Call FUNCTION of lem-media, a package that may not be there."
  (let* ((package (and *preview-media* (find-package :lem-media))) (symbol (and package (find-symbol (string function) package))))
    (when (and symbol (fboundp symbol)) (apply symbol arguments))))

(defun make-pane-buffer (name)
  (let ((buffer (make-buffer name :temporary t :enable-undo-p nil)))
    (change-buffer-mode buffer 'dirvish-preview-mode)
    (setf (buffer-read-only-p buffer) t)
    buffer))

(defun read-head (path)
  "The first bytes of PATH as (values BYTES CUT-P)."
  (with-open-file (in (as-pathname path) :element-type '(unsigned-byte 8))
    (let* ((bytes (make-array *preview-max-bytes* :element-type '(unsigned-byte 8)))
           (end (read-sequence bytes in)))
      (values (subseq bytes 0 end) (< end (file-length in))))))

(defun preview-lines (path)
  "The first lines of the text file PATH, or NIL when it is not text."
  (let ((bytes (read-head path)))
    (unless (find 0 bytes)
      (let ((text (sb-ext:octets-to-string bytes :external-format '(:utf-8 :replacement #\?))))
        (with-input-from-string (in text)
          (or (loop :repeat *preview-max-lines*
                    :for line := (read-line in nil)
                    :while line
                    :collect (let ((line (string-right-trim '(#\Return) line)))
                               (subseq line 0 (min 400 (length line)))))
              (list "")))))))

(defun preview-disabled-p (path)
  (let ((name (string-downcase (base-name path))))
    (or (member (file-type-name name) *preview-disabled-types* :test #'string=)
        (alexandria:starts-with-subseq ".env" name))))

(defun entry-details (entry)
  (format nil "~A~%~%~A~@[~%link to ~A~]~%~A  ~A~%~A"
          (printable (entry-name entry))
          (ecase (entry-type entry)
            (:directory "folder") (:file "file") (:special "special file") (:broken "broken link"))
          (and (entry-link entry) (printable (entry-link entry)))
          (format-size (entry-size entry))
          (format-mode (entry-mode entry))
          (format-date (entry-mtime entry))))

(defun colour-as-file (buffer path)
  "Colour BUFFER with the syntax of PATH's mode, without starting that mode:
its hooks could start a language server for a file that is only being looked at."
  (let ((mode (ignore-errors (get-file-mode (as-pathname path)))))
    (when mode
      (ignore-errors
       (let ((table (mode-syntax-table (lem-core::ensure-mode-object mode))))
         (setf (buffer-syntax-table buffer) table
               (variable-value 'enable-syntax-highlight :buffer buffer) t)
         (syntax-scan-region (buffer-start-point buffer) (buffer-end-point buffer)))))))

(defun insert-names (point entries &optional current)
  (dolist (entry entries)
    (insert-string point (format nil "~:[ ~;›~]~@[~A~]~A~:[~;/~]~%"
                                 (equal current (entry-path entry))
                                 (and *icons* (entry-icon entry))
                                 (printable (entry-name entry))
                                 (entry-directory-p entry))
                   :attribute (if (equal current (entry-path entry))
                                  'mark-attribute
                                  (or (name-attribute entry) 'dim-attribute)))))

(defun call-with-pane (buffer function)
  (with-buffer-read-only buffer nil
    (let ((*inhibit-read-only* t))
      (setf (variable-value 'enable-syntax-highlight :buffer buffer) nil)
      (erase-buffer buffer)
      (with-point ((point (buffer-start-point buffer) :left-inserting))
        (funcall function point))))
  (setf (buffer-read-only-p buffer) t)
  (buffer-unmark buffer)
  (buffer-start (buffer-point buffer))
  (dolist (window (get-buffer-windows buffer))
    (buffer-start (window-point window))
    (buffer-start (window-view-point window))))

(defun show-preview (buffer entry &key (hidden t))
  "Fill BUFFER with a look at ENTRY."
  (media '#:clear-media buffer)
  (setf (buffer-value buffer 'title) (and entry (printable (entry-name entry))))
  (or (and entry (eq :file (entry-type entry)) (not (preview-disabled-p (entry-path entry)))
           (media '#:show-media buffer (entry-path entry)))
      (show-text-preview buffer entry hidden)))

(defun show-text-preview (buffer entry hidden)
  (call-with-pane
   buffer
   (lambda (point)
     (cond ((null entry))
           ((entry-directory-p entry)
            (let ((entries (read-directory (entry-path entry) :hidden hidden)))
              (if entries
                  (insert-names point (subseq entries 0 (min (length entries) *preview-max-lines*)))
                  (insert-string point "(empty)" :attribute 'dim-attribute))))
           ;; never open a pipe or a device
           ((not (eq :file (entry-type entry)))
            (insert-string point (entry-details entry)))
           ((preview-disabled-p (entry-path entry))
            (insert-string point (format nil "~A~%~%Not shown: it may hold secrets. Return opens it."
                                         (entry-details entry))))
           (t
            (let ((lines (handler-case (preview-lines (entry-path entry))
                           (error () (list "(cannot read this file)")))))
              (cond (lines (insert-string point (format nil "~{~A~%~}" lines))
                           (colour-as-file buffer (entry-path entry)))
                    (t (insert-string point (entry-details entry))))))))))

(defun show-parent (buffer directory &key (hidden t))
  "Fill BUFFER with the folder that holds DIRECTORY."
  (let ((parent (parent-path directory)))
    (call-with-pane
     buffer
     (lambda (point)
       (when parent
         (insert-names point (read-directory parent :hidden hidden) directory))))
    ;; keep DIRECTORY in view
    (when parent
      (let ((index (position directory (read-directory parent :hidden hidden)
                             :key #'entry-path :test #'string=)))
        (when index
          (move-to-line (buffer-point buffer) (1+ index))
          (dolist (window (get-buffer-windows buffer))
            (move-to-line (window-point window) (1+ index))
            (window-see window t)))))))
