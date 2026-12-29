(in-package :lem-dirvish)

;;; Paths are plain strings without a final slash (except "/").  Lisp pathnames
;;; give a meaning to names such as "a[1].txt" or "*".

(defstruct entry
  path name
  type                                  ; :directory :file :special :broken
  link                                  ; target, for a symbolic link
  (size 0) (mtime 0) (mode 0)
  count                                 ; how many names a folder holds
  collapsed                             ; "b/c" when a folder holds only b, and b only c
  (depth 0))

(defun entry-directory-p (entry) (eq :directory (entry-type entry)))

(defun trim-slash (path)
  (if (string= path "/")
      path
      (let ((trimmed (string-right-trim "/" path)))
        (if (string= trimmed "") "/" trimmed))))

(defun as-path (designator)
  "The path string for DESIGNATOR, a pathname or a string that may start with ~."
  (trim-slash
   (etypecase designator
     (pathname (sb-ext:native-namestring designator))
     (string (cond ((or (string= designator "~") (alexandria:starts-with-subseq "~/" designator))
                    (concatenate 'string
                                 (trim-slash (sb-ext:native-namestring (user-homedir-pathname)))
                                 (subseq designator 1)))
                   (t designator))))))

(defun as-pathname (path &key directory)
  (sb-ext:parse-native-namestring path nil *default-pathname-defaults* :as-directory directory))

(defun join-path (directory name)
  (if (string= directory "/")
      (concatenate 'string "/" name)
      (concatenate 'string directory "/" name)))

(defun base-name (path)
  (let ((slash (position #\/ path :from-end t)))
    (if (or (null slash) (string= path "/")) path (subseq path (1+ slash)))))

(defun parent-path (path)
  (let ((slash (position #\/ path :from-end t)))
    (cond ((or (null slash) (string= path "/")) nil)
          ((zerop slash) "/")
          (t (subseq path 0 slash)))))

(defun inside-p (path directory)
  "True when PATH is DIRECTORY or is below it."
  (or (string= path directory)
      (string= directory "/")
      (alexandria:starts-with-subseq (concatenate 'string directory "/") path)))

(defun relative-path (path directory)
  (cond ((string= path directory) "")
        ((string= directory "/") (subseq path 1))
        (t (subseq path (1+ (length directory))))))

(defun short-path (path)
  (let ((home (as-path "~")))
    (if (inside-p path home)
        (concatenate 'string "~" (subseq path (length home)))
        path)))

(defun file-type-name (name)
  "What follows the last dot; for .env and similar, the whole name after the dot."
  (let ((dot (position #\. name :from-end t)))
    (if dot (string-downcase (subseq name (1+ dot))) "")))

(defun read-names (directory)
  "Names in DIRECTORY, in no order, without . and ..; NIL if it cannot be read."
  (handler-case
      (let ((dir (sb-posix:opendir directory)))
        (unwind-protect
             (loop :for entry := (sb-posix:readdir dir)
                   :until (sb-alien:null-alien entry)
                   :for name := (sb-posix:dirent-name entry)
                   :unless (or (string= name ".") (string= name ".."))
                     :collect name)
          (sb-posix:closedir dir)))
    (error () nil)))

(defun stat-type (stat)
  (let ((format (logand (sb-posix:stat-mode stat) sb-posix:s-ifmt)))
    (cond ((= format sb-posix:s-ifdir) :directory)
          ((= format sb-posix:s-ifreg) :file)
          (t :special))))

(defun path-exists-p (path)
  "True also for a broken link."
  (handler-case (and (sb-posix:lstat path) t)
    (sb-posix:syscall-error () nil)))

(defun directory-path-p (path)
  (handler-case (eq :directory (stat-type (sb-posix:stat path)))
    (sb-posix:syscall-error () nil)))

(defun read-entry (path)
  "The entry for PATH, or NIL when it is gone."
  (handler-case
      (let* ((lstat (sb-posix:lstat path))
             (linkp (= sb-posix:s-iflnk (logand (sb-posix:stat-mode lstat) sb-posix:s-ifmt)))
             (stat (if linkp
                       (handler-case (sb-posix:stat path) (sb-posix:syscall-error () nil))
                       lstat)))
        (make-entry :path path
                    :name (base-name path)
                    :type (if stat (stat-type stat) :broken)
                    :link (and linkp (sb-posix:readlink path))
                    :size (sb-posix:stat-size (or stat lstat))
                    :mtime (sb-posix:stat-mtime (or stat lstat))
                    :mode (sb-posix:stat-mode (or stat lstat))))
    (error () nil)))

(defparameter *look-inside-limit* 400
  "Folders with more names than this do not count what each subfolder holds.")

(defun look-inside (entry)
  "Fill the count of a folder and its chain of only children."
  (let* ((path (entry-path entry))
         (names (read-names path))
         (chain '()))
    (setf (entry-count entry) (length names))
    (loop :repeat 8
          :while (and names (null (rest names)))
          :for next := (join-path path (first names))
          :while (let ((e (read-entry next)))
                   (and e (entry-directory-p e) (null (entry-link e))))
          :do (push (first names) chain)
              (setf path next
                    names (read-names next)))
    (when chain
      (setf (entry-collapsed entry) (format nil "~{~A~^/~}" (reverse chain))))))

(defun entry-before-p (a b sort)
  (let ((by-name (or (string-lessp (entry-name a) (entry-name b))
                     (and (string-equal (entry-name a) (entry-name b))
                          (string< (entry-name a) (entry-name b))))))
    (flet ((down (x y) (if (= x y) by-name (> x y))))
      (ecase sort
        (:name by-name)
        (:time (down (entry-mtime a) (entry-mtime b)))
        (:size (down (entry-size a) (entry-size b)))
        (:type (let ((x (file-type-name (entry-name a))) (y (file-type-name (entry-name b))))
                 (if (string= x y) by-name (string< x y))))))))

(defun read-directory (directory &key (hidden t) (sort :name) reverse inside)
  "Entries of DIRECTORY, folders first."
  (let* ((names (read-names directory))
         (names (if hidden names (remove-if (lambda (n) (char= #\. (char n 0))) names)))
         (entries (loop :for name :in names
                        :for entry := (read-entry (join-path directory name))
                        :when entry :collect entry))
         (entries (sort entries (lambda (a b) (entry-before-p a b sort)))))
    (when (and inside (<= (length names) *look-inside-limit*))
      (dolist (entry entries)
        (when (and (entry-directory-p entry) (null (entry-link entry)))
          (look-inside entry))))
    (when reverse (setf entries (nreverse entries)))
    (append (remove-if-not #'entry-directory-p entries)
            (remove-if #'entry-directory-p entries))))

;;; how sizes and dates look

(defun format-size (size)
  (if (< size 1024)
      (princ-to-string size)
      (loop :for unit :in '("K" "M" "G" "T" "P")
            :for value := (/ size 1024) :then (/ value 1024)
            :when (< value 1000)
              :return (if (< value 9.95)
                          (format nil "~,1F~A" value unit)
                          (format nil "~D~A" (round value) unit))
            :finally (return "huge"))))

(defconstant +unix-epoch+ 2208988800 "1970 in Lisp's universal time.")

(defun unix-now () (- (get-universal-time) +unix-epoch+))

(defun format-age (mtime &optional (now (unix-now)))
  "Time since MTIME in at most four characters."
  (let ((seconds (max 0 (- now mtime))))
    (cond ((< seconds 60) "now")
          ((< seconds 3600) (format nil "~Dm" (floor seconds 60)))
          ((< seconds 86400) (format nil "~Dh" (floor seconds 3600)))
          ((< seconds (* 60 86400)) (format nil "~Dd" (floor seconds 86400)))
          ((< seconds (* 730 86400)) (format nil "~Dmo" (floor seconds (* 30 86400))))
          (t (format nil "~Dy" (floor seconds (* 365 86400)))))))

(defun format-mode (mode)
  (with-output-to-string (out)
    (loop :for shift :in '(6 3 0)
          :for bits := (ldb (byte 3 shift) mode)
          :do (write-char (if (logtest 4 bits) #\r #\-) out)
              (write-char (if (logtest 2 bits) #\w #\-) out)
              (write-char (if (logtest 1 bits) #\x #\-) out))))

(defun format-date (mtime)
  (multiple-value-bind (s m h day month year)
      (decode-universal-time (+ mtime +unix-epoch+))
    (declare (ignore s))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" year month day h m)))
