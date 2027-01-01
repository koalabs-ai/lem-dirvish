(defpackage :lem-dirvish/tests
  (:use :cl :rove :lem-dirvish)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-dirvish/tests)

;; messages on screen start a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defun sh (directory command)
  (uiop:run-program (list "sh" "-c" (format nil "cd '~A' && ~A" directory command))
                    :output :string :error-output :output))

(defun call-with-folder (function)
  (let ((root (string-trim '(#\Newline) (uiop:run-program '("mktemp" "-d" "/tmp/lem-dirvish-test-XXXXXX")
                                                          :output :string)))
        (lem-dirvish::*async* nil))
    (unwind-protect (lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
                      (funcall function root))
      (assert (uiop:string-prefix-p "/tmp/lem-dirvish-test-" root))
      (uiop:run-program (list "rm" "-rf" "--" root)))))

;; Lem 2.3.0 keeps the current buffer of the previous fake screen
(defmacro with-screen (() &body body)
  `(with-fake-interface ()
     (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
     ,@body))

(defmacro with-folder ((root &optional setup) &body body)
  `(call-with-folder (lambda (,root) ,@(when setup `((sh ,root ,setup))) ,@body)))

(defmacro with-listing ((listing root &optional setup) &body body)
  `(with-folder (,root ,setup)
     (with-screen ()
       (lem:switch-to-buffer (lem-dirvish::make-listing-buffer ,root))
       (let ((,listing (lem-dirvish::buffer-listing)))
         (declare (ignorable ,listing))
         (unwind-protect (progn ,@body)
           (when lem-dirvish::*session* (lem-dirvish::close-session))
           (dolist (l (lem-dirvish::all-listings))
             (lem:delete-buffer (lem-dirvish::listing-buffer l))))))))

(defun names (listing)
  (mapcar #'lem-dirvish::entry-name (lem-dirvish::listing-entries listing)))

(defun select (listing name)
  (assert (lem-dirvish::move-cursor listing (lem-dirvish::join-path
                                             (lem-dirvish::listing-directory listing) name))))

(defun text (buffer) (lem:buffer-text buffer))
(defun selected () (lem-dirvish::entry-name (lem-dirvish::current-entry)))
(defun existsp (root name) (lem-dirvish::path-exists-p (lem-dirvish::join-path root name)))
(defun content (root name) (uiop:read-file-string
                            (lem-dirvish::as-pathname (lem-dirvish::join-path root name))))

(deftest paths
  (ok (equal "/" (lem-dirvish::as-path "/")))
  (ok (equal "/a/b" (lem-dirvish::as-path "/a/b/")))
  (ok (null (lem-dirvish::parent-path "/")))
  (ok (equal "/" (lem-dirvish::parent-path "/a")))
  (ok (lem-dirvish::inside-p "/a/b" "/a"))
  (ng (lem-dirvish::inside-p "/ab" "/a"))
  (ok (equal "env" (lem-dirvish::file-type-name ".env"))))

(deftest sizes-and-ages
  (ok (equal '("0" "1023" "1.0K" "10K" "1.0M")
             (mapcar #'lem-dirvish::format-size '(0 1023 1024 10240 1048576))))
  (ok (equal '("now" "5m" "2h" "3d")
             (mapcar (lambda (s) (lem-dirvish::format-age (- 1000000 s) 1000000))
                     '(1 300 7300 260000)))))

(deftest reads-folders
  (with-listing (l root "mkdir B a; touch z .hidden '[1]*?.txt' 'dos espacios' ñandú; ln -s nowhere bad; ln -s a good")
    (ok (equal '("a" "B" "good") (subseq (names l) 0 3)) "folders first")
    (ok (null (set-difference '(".hidden" "[1]*?.txt" "dos espacios" "ñandú" "bad" "z") (names l)
                              :test #'string=)))
    (lem-dirvish::dirvish-toggle-hidden)
    (ng (member ".hidden" (names l) :test #'string=))
    (lem-dirvish::narrow l "DOS esp")
    (ok (equal '("dos espacios") (names l)))))

(deftest opens-odd-names
  (with-listing (l root "printf hola > 'a[1]*.txt'")
    (select l "a[1]*.txt")
    (lem-dirvish::dirvish-open)
    (ok (equal "hola" (string-right-trim '(#\Newline) (text (lem:current-buffer)))))
    (lem:delete-buffer (lem:current-buffer))))

(deftest a-name-with-a-line-break-stays-on-one-line
  (with-listing (l root "touch \"$(printf 'a\\nb')\" c")
    (ok (= 4 (lem:buffer-nlines (lem:current-buffer))) "header, two files and the last line")))

(deftest moves-between-folders
  (with-listing (l root "mkdir -p one/two three; touch one/two/f one/g")
    (select l "one")
    (lem-dirvish::dirvish-open)
    (ok (equal '("two" "g") (names l)))
    (select l "g")
    (lem-dirvish::dirvish-up)
    (ok (equal "one" (selected)) "the cursor is on the folder we came from")
    (lem-dirvish::dirvish-open)
    (ok (equal "g" (selected)) "the cursor is where it was")))

(deftest unfolds-in-place
  (with-listing (l root "mkdir -p one/two; touch one/two/f one/g h")
    (select l "one")
    (lem-dirvish::dirvish-subtree-toggle)
    (ok (equal '("one" "two" "g" "h") (names l)))
    (ok (equal "one" (selected)))
    (select l "one/g")
    (lem-dirvish::dirvish-subtree-toggle)
    (ok (equal '("one" "h") (names l)))
    (ok (equal "one" (selected)))))

(deftest joins-lone-folders
  (with-listing (l root "mkdir -p src/main/java; touch src/main/java/A src/main/java/B")
    (ok (search "src/main/java/" (text (lem:current-buffer))))
    (lem-dirvish::dirvish-open)
    (ok (equal '("A" "B") (names l)))))

(deftest cursor-stays-on-files
  (with-listing (l root "touch a b")
    (lem:move-to-beginning-of-buffer)
    (lem-dirvish::after-command)
    (ok (equal "a" (selected)))
    (lem:move-to-end-of-buffer)
    (lem-dirvish::after-command)
    (ok (equal "b" (selected)))))

(deftest git-states
  (with-folder (root "git init -q . && git config user.email t@example.com && git config user.name t
mkdir -p d/e new; echo 1 > a; echo 1 > d/e/f; echo 1 > clean; echo 1 > 'con espacio'; git add . && git commit -qm 'first message'
echo 2 > a; echo 2 > d/e/f; echo 2 > 'con espacio'; echo x > new/x; git mv clean moved")
    (let* ((info (lem-dirvish::read-git root :messages t)))
      (flet ((state (name)
               (lem-dirvish::git-state
                info (lem-dirvish::read-entry (lem-dirvish::join-path root name)))))
        (ok (eql #\M (state "a")))
        (ok (eql #\M (state "d")) "a folder shows what changed below")
        (ok (eql #\M (state "con espacio")))
        (ok (eql #\? (state "new")))
        (ok (eql #\? (state "new/x")))
        (ok (eql #\R (state "moved")))
        (ok (equal "first message"
                   (gethash (lem-dirvish::join-path root "d")
                            (lem-dirvish::git-info-messages info)))))
      ;; seen from a folder inside, and through a link
      (sh root "ln -s d link")
      (let ((below (lem-dirvish::join-path root "d")))
        (ok (eql #\M (lem-dirvish::git-state
                      (lem-dirvish::read-git below)
                      (lem-dirvish::read-entry (lem-dirvish::join-path below "e"))))))))
  (with-folder (root) (ok (null (lem-dirvish::read-git root)))))

(deftest git-worktrees
  (with-folder (root "git init -q main && cd main && git config user.email t@example.com && git config user.name t
echo 1 > a; git add . && git commit -qm m && git worktree add -q ../tree && echo 2 > ../tree/a")
    (let ((tree (lem-dirvish::join-path root "tree")))
      (ok (eql #\M (lem-dirvish::git-state (lem-dirvish::read-git tree)
                                           (lem-dirvish::read-entry (lem-dirvish::join-path tree "a"))))))))

(deftest never-overwrites
  (with-folder (root "mkdir d; echo new > a.txt; echo old > d/a.txt")
    (let ((a (lem-dirvish::join-path root "a.txt")) (d (lem-dirvish::join-path root "d")))
      (lem-dirvish::transfer :copy (lem-dirvish::plan-transfer (list a) d))
      (ok (equal (format nil "old~%") (content root "d/a.txt")))
      (ok (equal (format nil "new~%") (content root "d/a (2).txt")))
      (ok (signals (lem-dirvish::transfer :move (list (cons a (lem-dirvish::join-path d "a.txt"))))
                   'lem-dirvish::operation-error))
      (ok (existsp root "a.txt"))
      (ok (signals (lem-dirvish::transfer :copy (lem-dirvish::plan-transfer (list d) d))
                   'lem-dirvish::operation-error)
          "a folder cannot go inside itself"))))

(deftest same-names-from-two-folders
  (with-folder (root "mkdir a b c; echo a > a/x; echo b > b/x")
    (flet ((path (name) (lem-dirvish::join-path root name)))
      (lem-dirvish::transfer :copy (lem-dirvish::plan-transfer (list (path "a/x") (path "b/x")) (path "c")))
      (ok (equal (format nil "a~%") (content root "c/x")))
      (ok (equal (format nil "b~%") (content root "c/x (2)"))))))

(deftest a-mark-draws-like-the-whole-list
  (with-listing (l root "touch a b c")
    (select l "b") (lem-dirvish::dirvish-mark)
    (let ((text (text (lem:current-buffer))))
      (ok (search "1 marked" text))
      (ok (equal "c" (selected)))
      (lem-dirvish::draw l)
      (ok (equal text (text (lem:current-buffer)))))
    (select l "b") (lem-dirvish::dirvish-unmark)
    (ng (search "marked" (text (lem:current-buffer))))
    (ok (equal '("a" "b" "c") (names l)))))

(deftest narrow-listings-keep-names
  (with-listing (l root "touch readable-name")
    (flet ((line (width)
             (let ((buffer (lem:make-buffer "*line*" :temporary t)))
               (lem-dirvish::insert-entry (lem:buffer-point buffer) l
                                          (first (lem-dirvish::listing-entries l)) width)
               (text buffer))))
      (ok (search "readable" (line 19)))
      (ok (search "now" (line 35)))
      (ok (<= (lem:string-width (string-right-trim '(#\Newline) (line 80))) 80)))))

(deftest marks-and-yank
  (with-listing (l root "mkdir to; echo 1 > a; echo 2 > b; echo 3 > c")
    (select l "a") (lem-dirvish::dirvish-mark)
    (ok (equal "b" (selected)) "the cursor goes to the next file")
    (lem-dirvish::dirvish-mark)
    (ok (= 2 (length (lem-dirvish::selected-paths l))))
    (select l "to")
    (lem-dirvish::dirvish-open)
    (ok (equal 0 (hash-table-count (lem-dirvish::listing-expanded l))))
    (ok (signals (lem-dirvish::selected-paths l)) "marks in another folder are not used here")
    (lem-dirvish::dirvish-yank-move)
    (ok (equal '("a" "b") (names l)))
    (ng (existsp root "a"))
    (ok (existsp root "c"))
    (ok (null (lem-dirvish::all-marked-paths)))))

(deftest trash-gets-exact-names
  (with-folder (root "mkdir bin out; touch -- 'a b' '-rf' keep
printf '#!/bin/sh\\nfor f in \"$@\"; do mv -- \"$f\" %s/out/; done\\n' \"$PWD\" > bin/t; chmod +x bin/t")
    (let ((*trash-command* (list (lem-dirvish::join-path root "bin/t"))))
      (lem-dirvish::trash (list (lem-dirvish::join-path root "a b") (lem-dirvish::join-path root "-rf"))))
    (ok (and (existsp root "out/a b") (existsp root "out/-rf") (existsp root "keep")))))

(deftest moved-files-keep-their-buffer
  (with-folder (root "mkdir d; echo 1 > d/f")
    (with-screen ()
      (let ((buffer (lem:find-file-buffer (lem-dirvish::as-pathname (lem-dirvish::join-path root "d/f")))))
        (sh root "mv d e")
        (lem-dirvish::follow-moved-buffers (lem-dirvish::join-path root "d") (lem-dirvish::join-path root "e"))
        (ok (equal (lem-dirvish::join-path root "e/f") (lem:buffer-filename buffer)))
        (lem:delete-buffer buffer)))))

(deftest previews
  (with-listing (l root "mkdir d; touch d/inside; printf 'one\\ntwo\\n' > t.txt; printf 'a\\0b' > bin; echo SECRET > .env; echo SECRET > prod.env; mkfifo pipe; : > empty")
    (let ((buffer (lem-dirvish::make-pane-buffer "*test preview*")))
      (flet ((shown (name)
               (lem-dirvish::show-preview buffer (lem-dirvish::read-entry (lem-dirvish::join-path root name)))
               (text buffer)))
        (ok (search "inside" (shown "d")))
        (ok (search "two" (shown "t.txt")))
        (ok (search "file" (shown "bin")))
        (ng (search "SECRET" (shown ".env")))
        (ng (search "SECRET" (shown "prod.env")))
        (ok (search "special" (shown "pipe")) "a pipe is never opened")
        (ok (shown "empty")))
      (lem:delete-buffer buffer))))

(deftest full-view-comes-and-goes
  (with-folder (root "mkdir d; echo hola > f; echo x > d/x")
    (with-screen ()
      (let ((origin (lem:current-buffer)))
        (lem:split-window-horizontally (lem:current-window))
        (let ((windows (lem:window-list)) (frame (lem:current-frame)))
          (setf (lem:buffer-directory origin) (format nil "~A/" root))
          (dirvish)
          (ng (eq frame (lem:current-frame)))
          (ok (= 2 (length (lem:window-list))) "80 columns: listing and preview")
          (dirvish-quit)
          (ok (eq frame (lem:current-frame)))
          (ok (equal windows (lem:window-list)) "the same windows are back")
          (ok (eq origin (lem:current-buffer)))
          (ok (null (lem-dirvish::all-listings)) "no buffer is left behind")
          ;; opening a file leaves the full view
          (dirvish)
          (select (lem-dirvish::buffer-listing) "f")
          (lem-dirvish::dirvish-open)
          (ok (eq frame (lem:current-frame)))
          (ok (search "hola" (text (lem:current-buffer))))
          (lem:delete-buffer (lem:current-buffer)))))))

(deftest column-widths
  (ok (equal '(0 60 0) (multiple-value-list (lem-dirvish::column-widths 60))) "a phone sees one column")
  (dolist (width '(80 120 200 400))
    (ok (= width (reduce #'+ (multiple-value-list (lem-dirvish::column-widths width)))))))

(deftest side-tree-follows
  (with-folder (root "git init -q .; mkdir -p a/b; echo 1 > a/b/deep; echo 2 > top")
    (with-screen ()
      (lem:find-file (lem-dirvish::as-pathname (lem-dirvish::join-path root "a/b/deep")))
      (dirvish-side)
      (let ((side (lem-dirvish::side-listing)))
        (ok side)
        (ok (equal "deep" (lem-dirvish::entry-name (lem-dirvish::current-entry side))))
        (lem:find-file (lem-dirvish::as-pathname (lem-dirvish::join-path root "top")))
        (lem-dirvish::after-command)
        (ok (equal "top" (lem-dirvish::entry-name (lem-dirvish::current-entry side)))))
      (dirvish-side) ; go to it
      (dirvish-side) ; close it
      (ok (null (lem-dirvish::side-listing))))))

(deftest every-way-of-closing
  (flet ((check (name close)
           (with-folder (root "echo hi > a; echo ho > b")
             (with-screen ()
               (let ((file (lem:find-file-buffer (lem-dirvish::as-pathname (lem-dirvish::join-path root "a")))))
                 (lem:switch-to-buffer file)
                 (lem:split-window-horizontally (lem:current-window))
                 (let ((frame (lem:current-frame)) (windows (lem:window-list)))
                   (dirvish)
                   (ok (lem-dirvish::active-session) name)
                   (funcall close)
                   (lem-dirvish::after-command)
                   (ok (null lem-dirvish::*session*) "it is closed")
                   (ok (eq frame (lem:current-frame)))
                   (ok (equal windows (lem:window-list)) "the windows are back")
                   (ok (every (lambda (window) (eq file (lem:window-buffer window))) windows))
                   (ok (eq file (lem:current-buffer)))
                   (ok (null (lem-dirvish::all-listings)) "no list is left"))
                 (lem:delete-other-windows)
                 (lem:switch-to-buffer (lem:make-buffer "dirvish-end"))
                 (lem:delete-buffer file)))))
         (go-to (buffer)
           (setf (lem:current-window) (first (lem:get-buffer-windows buffer)))))
    (check "q" #'dirvish-quit)
    (check "q in the preview"
           (lambda ()
             (go-to (lem-dirvish::session-preview-buffer lem-dirvish::*session*))
             (dirvish-quit)))
    (check "C-x k" (lambda ()
                     (lem-dirvish::dirvish-kill-buffer (lem:buffer-name (lem:current-buffer)))))
    (check "killing the list another way" (lambda () (lem:kill-buffer (lem:current-buffer))))
    (check "deleting the window of the list" (lambda () (lem:delete-window (lem:current-window))))))

(deftest dirvish-again-keeps-it-open
  (with-listing (l root "touch a")
    (dirvish)
    (let ((session lem-dirvish::*session*))
      (dirvish)
      (ok (and session (eq session lem-dirvish::*session*))))))

(deftest side-tree-opens-focuses-and-closes
  (with-folder (root "mkdir .git; echo hi > a")
    (with-screen ()
      (let ((file (lem:find-file-buffer (lem-dirvish::as-pathname (lem-dirvish::join-path root "a")))))
        (lem:switch-to-buffer file)
        (flet ((side () (lem:frame-leftside-window (lem:current-frame))))
          (dirvish-side)
          (ok (side))
          (ok (eq file (lem:current-buffer)) "the file keeps the cursor")
          (dirvish-side)
          (ok (eq (side) (lem:current-window)) "again: go to the tree")
          (dirvish-side)
          (ok (null (side)) "from inside: close it")
          (ok (eq file (lem:current-buffer)))
          (dirvish-side)
          (dirvish-side)
          (lem-dirvish::dirvish-kill-buffer (lem:buffer-name (lem:current-buffer)))
          (ok (null (side)) "killing the tree closes its window"))
        (lem:switch-to-buffer (lem:make-buffer "dirvish-end"))
        (lem:delete-buffer file)))))

(deftest names-with-brackets
  ;; folders such as [id] are common in web projects; Lisp pathnames read them as wildcards
  (with-listing (listing root "mkdir '[id]' .git; echo hi > '[id]/+page.svelte'; echo ho > '[id]/a[1].txt'")
    (lem-dirvish::move-cursor listing (lem-dirvish::join-path root "[id]"))
    (lem-dirvish::dirvish-open)
    (ok (equal '("+page.svelte" "a[1].txt") (names listing)))
    (dolist (name '("+page.svelte" "a[1].txt"))
      (let ((path (lem-dirvish::join-path (lem-dirvish::listing-directory listing) name)))
        (lem-dirvish::move-cursor listing path)
        (lem-dirvish::dirvish-open)
        (let ((buffer (lem:current-buffer)))
          (ok (equal path (lem-dirvish::as-path (pathname (lem:buffer-filename buffer)))) name)
          (ok (= 2 (length (string-trim '(#\Newline) (lem:buffer-text buffer)))) "with its text")
          (dirvish-side)
          (ok (equal path (lem-dirvish::entry-path (lem-dirvish::current-entry (lem-dirvish::side-listing))))
              "the side tree finds it")
          (lem-dirvish::close-side)
          (lem:switch-to-buffer (lem-dirvish::listing-buffer listing))
          (lem:delete-buffer buffer))))))

(deftest dwim-uses-the-whole-screen-when-there-is-one-window
  (with-folder (root "echo hi > a")
    (with-screen ()
      (let ((file (lem:find-file-buffer (lem-dirvish::as-pathname (lem-dirvish::join-path root "a")))))
        (lem:switch-to-buffer file)
        (dirvish-dwim)
        (ok (lem-dirvish::active-session) "one window: the full view")
        (ok (equal "a" (selected)) "at the file")
        (let ((session lem-dirvish::*session*))
          (dirvish-dwim)
          (ok (and session (eq session lem-dirvish::*session*)) "again: it stays open"))
        (dirvish-quit)
        (ok (eq file (lem:current-buffer)))
        (lem:split-window-horizontally (lem:current-window))
        (dirvish-dwim)
        (ok (null (lem-dirvish::active-session)) "two windows: only this one")
        (ok (= 2 (length (lem:window-list))))
        (ok (lem-dirvish::buffer-listing))
        (dirvish-quit)
        (lem:delete-other-windows)
        (lem:switch-to-buffer (lem:make-buffer "dirvish-end"))
        (lem:delete-buffer file)))))

(deftest columns-follow-the-size-of-the-screen
  (with-listing (l root "echo hello > a; echo ho > b")
    (let ((original #'lem-dirvish::column-widths) (width 60))
      (flet ((resize (new)
               (setf width new)
               ;; the fake screen has always 80 columns: say that the old layout was for another size
               (when lem-dirvish::*session* (setf (lem-dirvish::session-width lem-dirvish::*session*) 0))
               (lem-dirvish::after-resize))
             (columns () (length (lem:window-list)))
             (preview () (lem-dirvish::session-preview-buffer lem-dirvish::*session*)))
        (unwind-protect
             (progn
               (setf (fdefinition 'lem-dirvish::column-widths)
                     (lambda (real) (if (< width 70) (values 0 real 0) (funcall original real))))
               (dirvish)
               (select l "b")
               (ok (= 1 (columns)) "narrow: only the list")
               (resize 80)
               (ok (= 2 (columns)) "wider: the preview appears")
               (ok (search "ho" (text (preview))) "with the file at the cursor")
               (ok (equal "b" (selected)) "the cursor stays on its file")
               (resize 60)
               (ok (= 1 (columns)) "narrow again: it goes away")
               (ok (null (preview)))
               (ok (eq l (lem-dirvish::buffer-listing)) "the list has the cursor")
               (dirvish-quit)
               (ok (null lem-dirvish::*session*)))
          (setf (fdefinition 'lem-dirvish::column-widths) original))))))
