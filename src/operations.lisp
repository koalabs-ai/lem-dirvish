(in-package :lem-dirvish)

;;; Changes to files.  Nothing here ever overwrites an existing file.

(define-condition operation-error (error)
  ((text :initarg :text :reader operation-error-text))
  (:report (lambda (c s) (write-string (operation-error-text c) s))))

(defun run-checked (program &rest args)
  (multiple-value-bind (out code err) (run-program-output program args)
    (declare (ignore out))
    (unless (eql 0 code)
      (error 'operation-error :text (string-trim '(#\Newline) (format nil "~A: ~A" program err))))))

(defun free-path (path &optional taken)
  "PATH, or PATH with a number before its type when that name is in use."
  (flet ((used (p) (or (path-exists-p p) (member p taken :test #'string=))))
    (if (not (used path))
        path
        (let* ((name (base-name path))
               (dot (position #\. name :from-end t))
               (dot (and dot (plusp dot) dot))
               (stem (subseq name 0 dot))
               (type (if dot (subseq name dot) "")))
          (loop :for n :from 2
                :for new := (join-path (parent-path path) (format nil "~A (~D)~A" stem n type))
                :unless (used new) :return new)))))

(defun plan-transfer (sources directory)
  "Pairs of (SOURCE . TARGET) to put SOURCES in DIRECTORY under free names."
  (let ((taken '()))
    (loop :for source :in sources
          :for target := (free-path (join-path directory (base-name source)) taken)
          :do (push target taken)
          :collect (cons source target))))

(defun check-transfer (action source target)
  (when (path-exists-p target)
    (error 'operation-error :text (format nil "~A already exists" (short-path target))))
  (when (and (member action '(:copy :move))
             (inside-p target source))
    (error 'operation-error
           :text (format nil "Cannot put ~A inside itself" (short-path source)))))

(defun transfer (action pairs)
  "Do ACTION, one of :copy, :move and :link, on each (SOURCE . TARGET)."
  (loop :for (source . target) :in pairs
        :do (check-transfer action source target))
  (loop :for (source . target) :in pairs
        :do (check-transfer action source target)
            (ecase action
              (:copy (run-checked "cp" "-a" "--" source target))
              (:move (run-checked "mv" "-n" "--" source target)
               (when (path-exists-p source)
                 (error 'operation-error :text (format nil "~A was not moved" (short-path source)))))
              (:link (run-checked "ln" "-s" "--" source target)))))

(defun find-program (name)
  (some (lambda (directory)
          (let ((path (join-path (trim-slash directory) name)))
            (and (path-exists-p path) path)))
        (remove "" (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":") :test #'string=)))

(defun trash-command ()
  (or *trash-command*
      (cond ((find-program "gio") '("gio" "trash" "--"))
            ((find-program "trash-put") '("trash-put" "--"))
            ((find-program "trash") '("trash")))
      (error 'operation-error
             :text "No trash program found (gio, trash-put or trash); nothing was deleted")))

(defun trash (paths)
  (let ((command (trash-command)))
    (dolist (path paths)
      (apply #'run-checked (first command) (append (rest command) (list path))))))

(defun follow-moved-buffers (source target)
  "Point the buffers that visit SOURCE, or files below it, at TARGET."
  (dolist (buffer (buffer-list))
    (let ((file (buffer-filename buffer)))
      (when file
        (let ((path (as-path (pathname file))))
          (when (inside-p path source)
            (let ((new (if (string= path source)
                           target
                           (join-path target (relative-path path source)))))
              (setf (buffer-filename buffer) (namestring (as-pathname new))))))))))
