(in-package :lem-dirvish)

;;; Git is read in the background and never takes a lock, so it cannot get in
;;; the way of another git command in the same repository.

(defstruct git-info
  root branch
  (states (make-hash-table :test 'equal))     ; path -> character
  (messages (make-hash-table :test 'equal)))  ; path -> last commit message

(defun run-program-output (program args &key directory)
  "Standard output of PROGRAM, exit code and error output."
  (let* ((err (make-string-output-stream))
         (out (make-string-output-stream))
         (process (sb-ext:run-program
                   program args
                   :search t :input nil :output out :error err
                   :external-format '(:utf-8 :replacement #\?)
                   :environment (list* "GIT_OPTIONAL_LOCKS=0" "LC_ALL=C.UTF-8"
                                       (remove-if (lambda (v)
                                                    (or (alexandria:starts-with-subseq "LC_ALL=" v)
                                                        (alexandria:starts-with-subseq "GIT_OPTIONAL_LOCKS=" v)))
                                                  (sb-ext:posix-environ)))
                   :directory (and directory (as-pathname directory :directory t)))))
    (values (get-output-stream-string out)
            (sb-ext:process-exit-code process)
            (get-output-stream-string err))))

(defun git-output (directory &rest args)
  "Output of git in DIRECTORY, or NIL when it failed."
  (multiple-value-bind (out code)
      (run-program-output "git" (list* "-c" "core.quotepath=off" args) :directory directory)
    (and (eql 0 code) out)))

(defun state-character (x y)
  (cond ((and (char= x #\?) (char= y #\?)) #\?)
        ((or (char= x #\U) (char= y #\U)
             (and (char= x #\A) (char= y #\A))
             (and (char= x #\D) (char= y #\D)))
         #\!)
        ((char/= y #\Space) y)
        (t x)))

(defun parse-status (output root)
  "The path -> state table in OUTPUT, from `git status --porcelain=v1 -z'."
  (let ((states (make-hash-table :test 'equal))
        (fields (uiop:split-string output :separator (list (code-char 0)))))
    (loop :while fields
          :for field := (pop fields)
          :when (< 3 (length field))
            :do (let* ((x (char field 0)) (y (char field 1))
                       (path (join-path root (trim-slash (subseq field 3)))))
                  (setf (gethash path states) (state-character x y))
                  ;; a rename is followed by the old name
                  (when (or (find x "RC") (find y "RC")) (pop fields))))
    states))

(defun parse-log (output directory)
  "The path -> message table in OUTPUT; the first message seen for a path is the newest."
  (let ((messages (make-hash-table :test 'equal))
        (message nil))
    (with-input-from-string (in output)
      (loop :for line := (read-line in nil)
            :while line
            :do (cond ((string= line ""))
                      ((char= #\Soh (char line 0)) (setf message (subseq line 1)))
                      (message
                       (loop :for path := (join-path directory line) :then (parent-path path)
                             :while (and path (string/= path directory))
                             :until (gethash path messages)
                             :do (setf (gethash path messages) message))))))
    messages))

(defun real-path (path)
  (handler-case (as-path (truename (as-pathname path :directory t)))
    (error () path)))

(defun read-git (directory &key messages)
  "The git-info of DIRECTORY, or NIL outside a repository."
  (let ((root (git-output directory "rev-parse" "--show-toplevel")))
    (when root
      (let* ((root (trim-slash (string-right-trim '(#\Newline) root)))
             (real (real-path directory))
             ;; git answers with real paths; the listing may go through a link
             (shown-root (if (and (inside-p real root)
                                  (alexandria:ends-with-subseq (relative-path real root) directory))
                             (let ((tail (relative-path real root)))
                               (trim-slash (subseq directory 0 (- (length directory) (length tail)))))
                             root))
             (branch (git-output directory "branch" "--show-current"))
             (status (git-output directory "status" "--porcelain=v1" "-z"
                                 "--untracked-files=normal" "--" ".")))
        (make-git-info
         :root shown-root
         :branch (let ((b (string-trim '(#\Newline #\Space) (or branch ""))))
                   (if (string= b "") "detached" b))
         :states (parse-status (or status "") shown-root)
         :messages (if messages
                       (parse-log (or (git-output directory "log" "-n" (princ-to-string *git-log-limit*)
                                                  (format nil "--format=~C%s" #\Soh)
                                                  "--name-only" "--relative" "--" ".")
                                      "")
                                  directory)
                       (make-hash-table :test 'equal)))))))

(defun git-state (info entry)
  "The character for ENTRY: its own state, its untracked parent's, or for a
folder the strongest state below it."
  (when info
    (let ((states (git-info-states info))
          (path (entry-path entry)))
      (or (gethash path states)
          (loop :for parent := (parent-path path) :then (parent-path parent)
                :while (and parent (inside-p parent (git-info-root info)))
                :when (eql #\? (gethash parent states)) :return #\?)
          (when (entry-directory-p entry)
            (let ((found nil))
              (loop :for changed :being :the :hash-keys :of states :using (:hash-value state)
                    :when (inside-p changed path)
                      :do (case state
                            (#\! (return-from git-state #\!))
                            (#\? (unless found (setf found #\?)))
                            (#\A (unless (eql found #\M) (setf found #\A)))
                            (t (setf found #\M))))
              found))))))
