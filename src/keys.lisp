(in-package :lem-dirvish)

(loop :for (keys command)
        :in '(("Return" dirvish-open) ("o" dirvish-open-other-window)
              ("^" dirvish-up) ("Backspace" dirvish-up)
              ("Tab" dirvish-subtree-toggle) ("n" next-line) ("p" previous-line)
              ("g" dirvish-refresh) ("q" dirvish-quit) ("C-x k" dirvish-kill-buffer)
              ("M-t" dirvish-layout-toggle)
              ("m" dirvish-mark) ("u" dirvish-unmark) ("U" dirvish-unmark-all)
              ("t" dirvish-toggle-marks)
              ("C" dirvish-copy) ("R" dirvish-rename) ("D" dirvish-delete)
              ("y y" dirvish-yank) ("y m" dirvish-yank-move) ("y l" dirvish-yank-link)
              ("+" dirvish-make-directory) ("w" dirvish-copy-path)
              ("/" dirvish-narrow) ("N" dirvish-narrow) ("s" dirvish-sort)
              ("." dirvish-toggle-hidden) ("a" dirvish-quick-access)
              ("v" dirvish-play) ("J" dirvish-next-page) ("K" dirvish-previous-page)
              ("i" dirvish-info) ("?" dirvish-help))
      :do (define-key *dirvish-mode-keymap* keys command))

(define-key *dirvish-preview-mode-keymap* "q" 'dirvish-quit)

(add-hook *post-command-hook* 'after-command)

(defun after-theme ()
  "The names keep the colors they were written with: write them again."
  (dolist (listing (all-listings)) (draw listing))
  (let ((session (active-session)))
    (when session
      (setf (session-shown session) nil)
      (update-panes session))))

(add-hook *after-load-theme-hook* 'after-theme)
