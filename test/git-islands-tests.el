;;; git-islands-tests.el --- Tests of the Git tool windows -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Run with `make test'.  Each test makes a throwaway repository.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'git-islands-test-helpers)
(require 'git-islands-core)
(require 'git-islands-tree)
(require 'git-islands-commit-panel)
(require 'git-islands-branches)
(require 'git-islands-log)
(require 'git-islands-diff)
(require 'git-islands-annotate)
(require 'git-islands-merge)
(require 'git-islands-merge3)
(require 'git-islands-changelists)

(ert-deftest git-islands-headers-share-style-and-restore-remapping ()
  (dolist (mode '(git-islands-commit-mode git-islands-message-mode
                  git-islands-log-mode git-islands-details-mode git-islands-refs-mode))
    (with-temp-buffer
      (funcall mode)
      (should (member 'tool-islands-header (cdr (assq 'header-line face-remapping-alist))))))
  (with-temp-buffer
    (face-remap-add-relative 'header-line 'bold)
    (let ((before (copy-tree face-remapping-alist))
          (tool-islands-background-function (lambda () "#123456")))
      (tool-islands-header-style t)
      (let ((once (copy-tree face-remapping-alist)))
        (tool-islands-header-style t)
        (should (equal once face-remapping-alist))
        (should (member '(:inherit tool-islands-header :background "#123456")
                        (cdr (assq 'header-line face-remapping-alist)))))
      (tool-islands-header-style nil)
      (should (equal before face-remapping-alist)))))

(require 'git-islands-snapshot)

(ert-deftest git-islands-snapshot-narrow-revert-undo ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "old\nmiddle\nlast")
    (git-islands-test-git "commit" "-am" "baseline")
    (save-window-excursion
      (find-file "README")
      (erase-buffer) (insert "new\nmiddle\nend")
      (narrow-to-region 5 11)
      (let* ((source (current-buffer))
             (snap (git-islands-snapshot-capture source "HEAD" :writable t))
             (s (git-islands-diff-show-snapshot snap :line 3)))
        (unwind-protect
            (progn
              (should (eq (git-islands-diff-hunk-at) (cadr (git-islands-snapshot-hunks snap))))
              (should (eq (key-binding "r") #'git-islands-diff-revert-hunk))
              (should-error (git-islands-diff-stage-hunk) :type 'user-error)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (git-islands-diff-revert-hunk)
                (should (equal (git-islands-snapshot-text source) "new\nmiddle\nlast"))
                (should (= (length (git-islands-diff-session-hunks s)) 1))
                (git-islands-diff-revert-hunk))
              (should-not (frame-parameter nil 'git-islands-diff))
              (should (eq source (window-buffer)))
              (with-current-buffer source
                (should (buffer-narrowed-p))
                (widen)
                (should (equal (buffer-string) "old\nmiddle\nlast"))
                (undo)
                (should (equal (buffer-string) "new\nmiddle\nlast")))
              (should (equal (git-islands-string root "show" ":README") "old\nmiddle\nlast")))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-snapshot-ambiguous-and-stale ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "new\n")
    (let* ((file (find-file-noselect "README"))
           (snap (git-islands-snapshot-capture file "HEAD" :writable t))
           (h (car (git-islands-snapshot-hunks snap))))
      (unwind-protect
          (progn
            (should-error (git-islands-diff-show-snapshot snap :line 2 :hunk h) :type 'user-error)
            (git-islands-diff-show-snapshot snap :line 2)
            (should-not (eq (key-binding "r") #'git-islands-diff-revert-hunk))
            (should-error (git-islands-diff-revert-hunk h) :type 'user-error)
            (git-islands-diff-quit)
            (git-islands-diff-show-snapshot snap :line 1)
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (&rest _) (with-current-buffer file (insert "later ")) t)))
              (should-error (git-islands-diff-revert-hunk h) :type 'user-error))
            (should (equal (git-islands-snapshot-text file) "later new\n")))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-snapshot-checks-head-and-index ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (let* ((source (find-file-noselect "README"))
           (snap (git-islands-snapshot-capture source "HEAD" :writable t))
           (idx (git-islands-snapshot-capture source "" :writable t)))
      (git-islands-test-git "add" "README")
      (should-error (git-islands-snapshot-check idx) :type 'user-error)
      (git-islands-test-git "commit" "-m" "move")
      (should-error (git-islands-snapshot-check snap) :type 'user-error))))

(ert-deftest git-islands-snapshot-revert-eof-and-empty-file ()
  (dolist (pair '(("start\n" "start\nadded\n") ("start\nremoved\n" "start\n")
                  ("start" "start\n") ("" "text") ("text" "") ("start\n中文" "start\nword")))
    (git-islands-test-with-repo
      (git-islands-test-write "README" (car pair))
      (git-islands-test-git "commit" "-am" "base")
      (let ((file (find-file-noselect "README")))
        (with-current-buffer file (erase-buffer) (insert (cadr pair)))
        (let* ((snap (git-islands-snapshot-capture file "HEAD" :writable t))
               (hunk (car (git-islands-snapshot-hunks snap))))
          (unwind-protect
              (progn
                (git-islands-diff-show-snapshot snap :hunk hunk)
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (git-islands-diff-revert-hunk))
                (should-not (frame-parameter nil 'git-islands-diff))
                (should (equal (git-islands-snapshot-text file) (car pair))))
            (git-islands-diff-quit)))))))

(ert-deftest git-islands-snapshot-restore-after-foreign-kill ()
  (git-islands-test-with-repo
    (save-window-excursion
      (git-islands-test-write "README" "first\nmiddle\nlast\n")
      (find-file "README")
      (goto-char 4)
      (let* ((file (current-buffer))
             (other (split-window-right))
             (snap (git-islands-snapshot-capture file "HEAD" :writable t))
             (original (window-list))
             (widths (mapcar #'window-total-width original)))
        (dotimes (i 20)
          (let* ((s (git-islands-diff-show-snapshot snap :line 1))
                 (left (git-islands-diff-session-left s))
                 (right (git-islands-diff-session-right s))
                 (view (git-islands-diff-session-unified s)))
            (unwind-protect
                (progn
                  (should-error (git-islands-diff-show-snapshot snap :line 1) :type 'user-error)
                  (dolist (pane (delq nil (list left right view)))
                    (with-current-buffer pane
                      (should buffer-read-only)
                      (should (eq (key-binding "q") #'git-islands-diff-quit))))
                  (kill-buffer (if (zerop (% i 2)) left (or view right)))
                  (should-not (frame-parameter nil 'git-islands-diff))
                  (should-not (seq-some #'buffer-live-p (list left right view)))
                  (should (eq file (window-buffer)))
                  (should (window-live-p other))
                  (should (equal original (window-list)))
                  (should (equal widths (mapcar #'window-total-width original)))
                  (should (= 4 (window-point))))
              (git-islands-diff-quit))))))))

(ert-deftest git-islands-snapshot-repeated-lines ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "}\n\n\n\n\n\nB\n}\nB\n")
    (git-islands-test-git "commit" "-am" "base")
    (git-islands-test-write "README" "}\n\n\nC\n\n\nB\nB\nB\n")
    (let ((snap (git-islands-snapshot-capture (find-file-noselect "README") "HEAD" :writable t)))
      (should (git-islands-snapshot-match snap 4))
      (should-not (git-islands-snapshot-match snap 7))
      (should (git-islands-snapshot-match snap 8)))))

(ert-deftest git-islands-snapshot-new-and-renamed-files ()
  (git-islands-test-with-repo
    (git-islands-test-git "mv" "README" "other name")
    (git-islands-test-write "added" "new content")
    (git-islands-test-git "add" "added")
    (dolist (pair '(("added" "") ("other name" "hello\n")))
      (let ((snap (git-islands-snapshot-capture (find-file-noselect (car pair)) "HEAD")))
        (should (equal (git-islands-snapshot-left snap) (cadr pair)))))))

(ert-deftest git-islands-snapshot-rejects-replaced-file-and-edited-pane ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (let* ((file (find-file-noselect "README"))
           (snap (git-islands-snapshot-capture file "HEAD" :writable t))
           (h (car (git-islands-snapshot-hunks snap)))
           (s (git-islands-diff-show-snapshot snap :hunk h)))
      (unwind-protect
          (progn
            (with-current-buffer file
              (let ((buffer-file-name (expand-file-name "different")))
                (should-error (git-islands-snapshot-check snap h) :type 'user-error)))
            (with-current-buffer (git-islands-diff-session-left s)
              (let ((inhibit-read-only t)) (insert "changed")))
            (should-error (git-islands-diff-revert-hunk h) :type 'user-error)
            (should (equal (git-islands-snapshot-text file) "changed\n")))
        (git-islands-diff-quit)))))

;;;; Editor integration

(ert-deftest git-islands-mode-lines-default-and-overrides ()
  ;; Cover every consumer, including the writable commit message mode.
  (dolist (mode '(git-islands-commit-mode git-islands-message-mode
                  git-islands-log-mode git-islands-details-mode
                  git-islands-refs-mode))
    (dolist (setting '(default none nil (" custom ")
                      (:eval (concat "personal" " status"))))
      (with-temp-buffer
        (let ((git-islands-mode-line-format setting)
              (inherited (default-value 'mode-line-format)))
          (funcall mode)
          (pcase setting
            ('default
             (setq default-directory "/tmp/parent/project/")
             (should (equal mode-line-format
                            '(:eval (git-islands-default-mode-line))))
             (should (string-match-p "project" (git-islands-default-mode-line))))
            ('none (should-not mode-line-format))
            ('nil (should (equal mode-line-format inherited)))
            (_ (should (equal mode-line-format setting)))))))))

(ert-deftest git-islands-mode-lines-update-existing-buffer ()
  (with-temp-buffer
    (let ((git-islands-mode-line-format 'none))
      (git-islands-log-mode)
      (should-not mode-line-format)
      (setq git-islands-mode-line-format '(:eval (concat "personal" " status")))
      (git-islands-set-mode-line)
      (should (equal mode-line-format git-islands-mode-line-format))
      (setq git-islands-mode-line-format nil)
      (git-islands-set-mode-line)
      (should (equal mode-line-format '(:eval (concat "personal" " status"))))
      (setq git-islands-mode-line-format 'default)
      (git-islands-set-mode-line)
      (should (equal mode-line-format '(:eval (git-islands-default-mode-line)))))))

(ert-deftest git-islands-mode-line-fits-each-window ()
  (save-window-excursion
    (delete-other-windows)
    (let ((buffer (generate-new-buffer " *mode-line-test*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buffer)
            (with-current-buffer buffer
              (special-mode)
              (setq mode-name "Git Log"
                    default-directory "/tmp/parent/repository-name/"))
            (let ((narrow (split-window-right 24)))
              (set-window-buffer narrow buffer)
              (with-current-buffer buffer
                (let ((small (git-islands-default-mode-line)))
                  (should (equal small " Git Log"))
                  (should (equal (get-text-property 0 'help-echo small)
                                 default-directory)))
                (with-selected-window narrow
                  (should (string-match-p "repository-name"
                                          (git-islands-default-mode-line)))))))
        (kill-buffer buffer)))))

(ert-deftest git-islands-message-wraps-in-narrow-side-window ()
  (save-window-excursion
    (delete-other-windows)
    (let ((window (split-window nil -24 'left))
          (truncate-partial-width-windows 50)
          (message-text "Wrap a long subject at word boundaries in a narrow commit pane"))
      (with-temp-buffer
        (git-islands-message-mode)
        (git-islands-message-set message-text)
        (set-window-buffer window (current-buffer))
        (with-selected-window window
          (should-not (truncated-partial-width-window-p))
          (should word-wrap)
          (should (> (count-screen-lines) 1))
          (should (equal (git-islands-message-text) message-text)))))))

(ert-deftest git-islands-message-initial-height-and-manual-resize ()
  (git-islands-test-with-repo
    (save-window-excursion
      (delete-other-windows)
      (let ((git-islands-message-window-height 8))
        (git-islands-commit-show root)
        (let ((message-window (git-islands-message-window)))
          (should (= (window-total-height message-window) 8))
          (window-resize message-window 2)
          (let ((height (window-total-height message-window)))
            (git-islands-commit-show root)
            (should (= (window-total-height message-window) height))))))))

(ert-deftest git-islands-message-minimum-body-survives-layout ()
  (git-islands-test-with-repo
    (save-window-excursion
      (delete-other-windows)
      (git-islands-commit-show root)
      (let ((window (git-islands-message-window))
            (git-islands-message-min-body-lines 4))
        (window-preserve-size window nil nil)
        (window-resize window (- 3 (window-total-height window)) nil t)
        (git-islands-message-ensure-height)
        (should (>= (window-body-height window t) (* 4 (frame-char-height))))))))

(ert-deftest git-islands-diff-restores-soft-wrapping ()
  (dolist (local '(nil t))
    (with-temp-buffer
      (let ((truncate-lines t) (truncate-partial-width-windows t))
        (when local
          (setq-local truncate-lines t truncate-partial-width-windows t))
        (git-islands-diff-mode 1)
        (git-islands-diff-mode 1)
        (should-not truncate-lines)
        (should-not truncate-partial-width-windows)
        (git-islands-diff-mode -1)
        (should truncate-lines)
        (should truncate-partial-width-windows)
        (should (eq (local-variable-p 'truncate-lines) local))
        (should (eq (local-variable-p 'truncate-partial-width-windows) local))))))

(ert-deftest git-islands-diff-wheel-leading-fillers-follow-scroll-and-resize ()
  (skip-unless (display-graphic-p))
  (require 'pixel-scroll)
  (let ((precision (bound-and-true-p pixel-scroll-precision-mode))
        (pixel-scroll-precision-interpolate-mice nil)
        (frame (make-frame '((width . 120) (height . 42))))
        (git-islands-diff-viewer 'side-by-side))
    (unwind-protect
        (with-selected-frame frame
          (unless precision (pixel-scroll-precision-mode 1))
          (redisplay t)
          (git-islands-test-with-repo
            (let ((common (apply #'concat (make-list 80 "common\n"))))
              (git-islands-test-write "sample" common)
              (git-islands-test-git "add" "sample")
              ;; Start with filler taller than the wheel's visual anchor.
              ;; A tiling compositor can grant less than the requested width.
              (git-islands-test-write "sample" (concat (make-string (window-body-width) ?x) "\n"
                                                       (apply #'concat (make-list 14 "extra\n"))
                                                       common)))
            (let* ((session (git-islands-diff-show root "sample" :left-rev ""))
                   (windows (git-islands-diff-session-windows session))
                   (a (car windows)) (b (cadr windows))
                   (step (window-default-line-height b)))
              (unwind-protect
                  (cl-flet ((common-y ()
                              (redisplay t)
                              (let ((ys (cl-loop for w in windows for line in '(5 20)
                                                 collect (with-current-buffer (window-buffer w)
                                                           (cadr (pos-visible-in-window-p
                                                                  (git-islands-diff-line-position line)
                                                                  w t))))))
                                (should (cl-every #'numberp ys))
                                (should (= (car ys) (cadr ys)))
                                (car ys))))
                    (select-window b)
                    (let ((initial (common-y))
                          (shrink (/ (window-body-width b) 3)))
                      (shrink-window-horizontally shrink)
                      (should (> (common-y) initial))
                      (enlarge-window-horizontally shrink)
                      (should (= (common-y) initial))
                      ;; Cross the leading run in both directions, alternating drivers.
                      (let ((y initial))
                        (dolist (delta (list (- step) step))
                          (dotimes (i 19)
                            (let ((driver (if (zerop (% i 2)) a b)))
                              (select-window driver)
                              (execute-kbd-macro
                               (vector (list (if (< delta 0) 'wheel-down 'wheel-up)
                                             (posn-at-x-y 40 40 driver) 1 nil
                                             (cons 0.0 (float delta)))))
                              (cl-incf y delta)
                              (should (= (common-y) y))))))))
                (git-islands-diff-quit)))))
      (unless precision (pixel-scroll-precision-mode -1))
      (delete-frame frame))))

(ert-deftest git-islands-diff-wraps-long-lines-in-split-panes ()
  (save-window-excursion
    (delete-other-windows)
    (let ((peer (split-window-right)))
      (dolist (window (list (selected-window) peer))
        (with-temp-buffer
          (set-window-buffer window (current-buffer))
          (insert (make-string (* 3 (window-body-width window)) ?x) "\nnext")
          (git-islands-diff-mode 1)
          (goto-char (point-min))
          (should (= (vertical-motion 1 window) 1))
          (should (> (point) (point-min)))
          (should (= (line-number-at-pos) 1))
          (git-islands-diff-mode -1))))))

(ert-deftest git-islands-diff-header-fit-keeps-tooltip ()
  (cl-letf (((symbol-function 'string-pixel-width) #'string-width))
    (let ((text (git-islands-diff-header-fit "HEAD very/long/path.el" 10)))
      (should (<= (string-width text) 10))
      (should (string-suffix-p "…" text))
      (should (equal (get-text-property 0 'help-echo text) "HEAD very/long/path.el")))))

(ert-deftest git-islands-diff-overlays-keep-personal-line-metrics ()
  (with-temp-buffer
    (insert "a\nb\n")
    (let ((default-text-properties '(line-height 1.2 line-spacing 0.2)))
      (git-islands-diff-mark (point-min) (point-max) 'git-islands-diff-modified)
      (git-islands-diff-fill 2 2)
      (git-islands-diff-preserve-spacing (current-buffer))
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (should (= (overlay-get overlay 'line-height) 1.2))
        (should (= (overlay-get overlay 'line-spacing) 0.2))
        (when-let* ((string (overlay-get overlay 'display)))
          (should (= (get-text-property 0 'line-height string) 1.2))
          (should (= (get-text-property 0 'line-spacing string) 0.2)))))))

(ert-deftest git-islands-diff-fill-follows-the-line-before ()
  ;; Filler rows replace the previous line's newline, so line numbers stay
  ;; on the lines' own rows.
  (with-temp-buffer
    (insert "a\nb\n")
    (git-islands-diff-fill 2 2 'git-islands-diff-modified)
    (let* ((overlay (car (overlays-in (point-min) (point-max))))
           (string (overlay-get overlay 'display)))
      (should (equal (list (overlay-start overlay) (overlay-end overlay)) '(2 3)))
      (should (equal (substring-no-properties string) " \n\n\n"))
      ;; The cursor at the line's end stays on its row.
      (should (get-text-property 0 'cursor string))
      (should (eq (get-text-property 1 'face string) 'git-islands-diff-modified))
      (should (eq (get-text-property 2 'face string) 'git-islands-diff-filler))
      ;; Text typed at the end of the line before stays visible.
      (goto-char 2)
      (insert "x")
      (should (= (overlay-start overlay) 3))))
  ;; Before the first line there is no line before.
  (with-temp-buffer
    (insert "a\n")
    (git-islands-diff-fill 1 2)
    (let ((overlay (car (overlays-in (point-min) (point-max)))))
      (should (equal (substring-no-properties (overlay-get overlay 'before-string)) "\n\n")))))

(ert-deftest git-islands-diff-blob-buffer-is-never-saved ()
  ;; A mode hook that saves the buffer, as lsp-bridge does for a file that
  ;; does not exist, must not write the old version anywhere.
  (let* ((root (file-name-as-directory (make-temp-file "git-islands-blob-" t)))
         (default-directory temporary-file-directory)
         (auto-mode-alist (cons '("\\.blob\\'" . git-islands-test-saving-mode) auto-mode-alist))
         (hook-ran nil))
    (unwind-protect
        (progn
          (define-derived-mode git-islands-test-saving-mode text-mode "Saving")
          (add-hook 'git-islands-test-saving-mode-hook
                    (lambda ()
                      (setq hook-ran t)
                      (when buffer-file-name (save-buffer))))
          (let ((buffer (git-islands-diff-blob-buffer "HEAD" root "gone.blob" "old\n")))
            (unwind-protect
                (with-current-buffer buffer
                  (should (eq major-mode 'git-islands-test-saving-mode))
                  (should-not buffer-file-name)
                  (should buffer-read-only)
                  (should (equal (buffer-string) "old\n")))
              (kill-buffer buffer)))
          (should hook-ran)
          (should-not (file-exists-p (expand-file-name "gone.blob" root)))
          (should-not (file-exists-p (expand-file-name "gone.blob" temporary-file-directory))))
      (delete-directory root t))))

;;;; Parsing

(ert-deftest git-islands-status-parse-porcelain-v2 ()
  (let* ((output (concat "# branch.oid 1234567890abcdef\0"
                         "# branch.head main\0"
                         "# branch.upstream origin/main\0"
                         "# branch.ab +2 -1\0"
                         "1 .M N... 100644 100644 100644 aaa aaa lisp/a b.el\0"
                         "1 A. N... 000000 100644 100644 000 bbb new.el\0"
                         "2 R. N... 100644 100644 100644 ccc ccc R100 to.el\0from.el\0"
                         "u UU N... 100644 100644 100644 100644 d e f both.el\0"
                         "? notes/todo.txt\0"))
         (status (git-islands-status-parse output))
         (entries (git-islands-status-entries status)))
    (should (equal (git-islands-status-branch status) "main"))
    (should (equal (git-islands-status-upstream status) "origin/main"))
    (should (= (git-islands-status-ahead status) 2))
    (should (= (git-islands-status-behind status) 1))
    (should (equal (mapcar #'git-islands-entry-path entries)
                   '("lisp/a b.el" "new.el" "to.el" "both.el" "notes/todo.txt")))
    (should (equal (mapcar #'git-islands-entry-change entries)
                   '(modified added renamed conflict untracked)))
    (should (equal (git-islands-entry-orig (nth 2 entries)) "from.el"))
    (should (equal (mapcar #'git-islands-entry-checkbox-state entries)
                   '(off on on off off)))))

(ert-deftest git-islands-status-parse-initial-and-detached ()
  (let ((status (git-islands-status-parse "# branch.oid (initial)\0# branch.head (detached)\0")))
    (should-not (git-islands-status-head status))
    (should-not (git-islands-status-branch status))
    (should-not (git-islands-status-entries status))))

(ert-deftest git-islands-tree-compacts-single-folders ()
  (let* ((entries (mapcar (lambda (path) (git-islands-entry-create :path path :index ?M
                                                              :worktree ?. :kind 'changed))
                          '("src/a/b/x.el" "src/a/b/y.el" "src/c.el" "top.el")))
         (tree (git-islands-tree-build entries)))
    (should (equal (mapcar #'car (nth 1 tree)) '("src")))
    (should (equal (mapcar #'car (nth 1 (car (nth 1 tree)))) '("a/b")))
    (should (equal (mapcar #'git-islands-entry-path (nth 2 tree)) '("top.el")))
    (should (= (length (git-islands-tree-entries tree)) 4))))

;;;; Against a repository

(ert-deftest git-islands-status-reads-repository ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "hello again\n")
    (git-islands-test-write "new/file.txt" "new\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-write "README" "hello once more\n")
    (let ((status (git-islands-test-fetch root)))
      (should (equal (git-islands-status-branch status) "main"))
      (should (eq (git-islands-entry-checkbox-state (git-islands-test-entry status "README")) 'partial))
      (should (eq (git-islands-entry-change (git-islands-test-entry status "new/file.txt")) 'untracked)))))

(ert-deftest git-islands-commit-heading-checkbox-clicks ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-write "src/a/b/deep.el" "changed too\n")
    (git-islands-test-fetch root)
    (save-window-excursion
      (switch-to-buffer (git-islands-commit-buffer root))
      (cl-labels
          ((click (label expected)
             (let* ((pos (save-excursion
                           (goto-char (point-min))
                           (search-forward label)
                           (pos-bol)))
                    (action (key-binding [mouse-1] nil nil pos)))
               (should (commandp action))
               (should-not (eq action #'ignore))
               (should-not (eq action (key-binding [mouse-1] nil nil (1+ pos))))
               ;; A chevron drawn before the first glyph has the same POS.
               (let ((before (git-islands-entries-checkbox-state
                              (get-text-property pos 'git-islands-entries))))
                 (funcall action (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0 '("▾" . 0))))
                 (should (eq (git-islands-entries-checkbox-state (git-islands-commit-entries))
                             before)))
               (funcall action (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0)))
               (git-islands-test-fetch root)
               (should (equal (git-islands-test-git "diff" "--cached" "--name-only")
                              expected)))))
        (click "src/a/b" "src/a/b/deep.el")
        (click "Changes" "README\nsrc/a/b/deep.el")
        (click "src/a/b" "README")
        (click "Changes" "README\nsrc/a/b/deep.el")
        (click "Changes" "")))))

(ert-deftest git-islands-commit-panel-stages-and-commits ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-write "src/a/b/deep.el" "changed too\n")
    (git-islands-test-write "extra.txt" "untracked\n")
    (git-islands-test-fetch root)
    (let ((panel (git-islands-commit-buffer root)))
      (with-current-buffer panel
        (git-islands-commit-render)
        (let ((text (buffer-string)))
          (should (string-match-p "Changes" text))
          (should (string-match-p "Unversioned Files" text))
          (should (string-match-p "src/a/b" text))
          (should (string-match-p "README" text)))
        ;; Check the README row: it is staged.
        (goto-char (point-min))
        (search-forward "README")
        (git-islands-commit-include)
        (git-islands-test-fetch root)
        (should (eq (git-islands-entry-checkbox-state
                     (git-islands-test-entry (git-islands-status root) "README"))
                    'on))
        ;; The panel was drawn again from the new snapshot, point kept on README.
        (should (equal (git-islands-entry-path (git-islands-commit-entry)) "README"))
        ;; Unchecking unstages it again.
        (git-islands-commit-include)
        (git-islands-test-fetch root)
        (should (eq (git-islands-entry-checkbox-state
                     (git-islands-test-entry (git-islands-status root) "README"))
                    'off))
        ;; The Changes group checks every changed file.
        (goto-char (point-min))
        (search-forward "Changes")
        (git-islands-commit-include)
        (git-islands-test-fetch root)
        (should (eq (git-islands-entries-checkbox-state
                     (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'changed))
                                 (git-islands-status-entries (git-islands-status root))))
                    'on)))
      (with-current-buffer (git-islands-message-buffer root)
        (should-error (git-islands-message-commit) :type 'user-error)
        (insert "Change two files\n\nWith a body.")
        (let ((done nil))
          (cl-letf* ((original (symbol-function 'git-islands-commit))
                     ((symbol-function 'git-islands-commit)
                      (lambda (root text amend then)
                        (funcall original root text amend
                                 (lambda (code) (funcall then code) (setq done t))))))
            (git-islands-message-commit))
          (with-timeout (15 (error "Commit timed out"))
            (while (not done) (accept-process-output nil 0.05))))
        (should (string-empty-p (buffer-string)))
        (should (equal (car git-islands-message-history) "Change two files\n\nWith a body.")))
      (should (equal (git-islands-test-git "log" "-1" "--format=%s") "Change two files"))
      (should (equal (git-islands-test-git "status" "--porcelain") "?? extra.txt")))))

(ert-deftest git-islands-commit-amend-fills-last-message ()
  (git-islands-test-with-repo
    (with-current-buffer (git-islands-message-buffer root)
      (insert "draft")
      (git-islands-message-toggle-amend)
      (should (equal (buffer-string) "draft"))
      (git-islands-message-toggle-amend)
      (erase-buffer)
      (git-islands-message-toggle-amend)
      (should (equal (buffer-string) "Initial"))
      (git-islands-message-toggle-amend)
      (should (equal (buffer-string) "")))))

(ert-deftest git-islands-commit-tool-window-replaces-sidebar ()
  (git-islands-test-with-repo
    (delete-other-windows)
    (let ((window (git-islands-commit-show root)))
      (should (eq (git-islands-commit-window) window))
      (should (window-parameter window 'window-side))
      (should (git-islands-message-window))
      ;; Both headers draw; batch frames do not format header lines.
      (with-selected-window window
        (should (string-match-p "Commit" (git-islands-commit-header))))
      (with-selected-window (git-islands-message-window)
        (should (string-match-p "Amend" (git-islands-message-header))))
      ;; The sidebar taking the slot back closes the message too.
      (display-buffer-in-side-window (get-buffer-create "*other*")
                                     '((side . left) (slot . -1)))
      (git-islands-commit-sync (selected-frame))
      (should-not (git-islands-commit-window))
      (should-not (git-islands-message-window))
      (kill-buffer "*other*"))
    (git-islands-commit-show root)
    (git-islands-commit-hide)
    (should-not (git-islands-commit-window))))

(ert-deftest git-islands-rollback-restores-files ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-write "added.el" "new\n")
    (git-islands-test-git "add" "added.el")
    (let* ((status (git-islands-test-fetch root))
           (delete-by-moving-to-trash nil))
      (git-islands-rollback root (git-islands-status-entries status))
      (should (equal (git-islands-test-git "status" "--porcelain") "?? added.el"))
      (should (file-exists-p (expand-file-name "added.el" root)))
      (with-temp-buffer
        (insert-file-contents (expand-file-name "README" root))
        (should (equal (buffer-string) "hello\n"))))))

;;;; Branches

(defun git-islands-test-wait-process (process)
  "Wait for PROCESS, a Git command started through Magit, to finish."
  (with-timeout (15 (error "Git timed out"))
    (while (process-live-p process) (accept-process-output nil 0.05)))
  ;; Let the sentinel and its callbacks run.
  (accept-process-output nil 0.1))

(ert-deftest git-islands-branches-read-and-recent ()
  (git-islands-test-with-repo
    (git-islands-test-git "branch" "feature")
    (git-islands-test-git "branch" "old")
    (git-islands-test-git "checkout" "-q" "old")
    (git-islands-test-git "checkout" "-q" "feature")
    (git-islands-test-write "f.txt" "f\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Feature work")
    (git-islands-test-git "branch" "--set-upstream-to=main" "feature")
    (git-islands-test-git "checkout" "-q" "main")
    (let* ((branches (git-islands-branches root))
           (feature (seq-find (lambda (b) (equal (git-islands-branch-name b) "feature")) branches))
           (main (seq-find (lambda (b) (equal (git-islands-branch-name b) "main")) branches)))
      (should (equal (mapcar #'git-islands-branch-name branches) '("feature" "main" "old")))
      (should (git-islands-branch-current main))
      (should (equal (git-islands-branch-upstream feature) "main"))
      (should (= (git-islands-branch-ahead feature) 1))
      (should (= (git-islands-branch-behind feature) 0))
      (should (equal (mapcar #'git-islands-branch-name (git-islands-recent-branches root branches))
                     '("feature" "old")))
      (should (string-match-p "↑1" (git-islands-branch-annotation feature)))
      (let ((candidates (git-islands-popup-candidates root)))
        (should (equal (delete-dups (mapcar (lambda (c) (get-text-property 0 'git-islands-group c))
                                            candidates))
                       '("Actions" "Recent" "Local")))
        ;; A recent branch is not listed again among the local ones.
        (should (= 1 (seq-count (lambda (c) (equal c "feature")) candidates)))))))

(ert-deftest git-islands-branch-actions-change-repository ()
  (git-islands-test-with-repo
    (let ((branch (lambda (name) (seq-find (lambda (b) (equal (git-islands-branch-name b) name))
                                           (git-islands-branches root)))))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "topic")))
        (git-islands-test-wait-process (git-islands-branch-new-from root (funcall branch "main"))))
      (should (equal (git-islands-test-git "symbolic-ref" "--short" "HEAD") "topic"))
      (git-islands-test-wait-process (git-islands-branch-checkout root (funcall branch "main")))
      (should (equal (git-islands-test-git "symbolic-ref" "--short" "HEAD") "main"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "renamed")))
        (git-islands-test-wait-process (git-islands-branch-rename root (funcall branch "topic"))))
      (should (equal (git-islands-test-git "branch" "--format=%(refname:short)") "main\nrenamed"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (git-islands-test-wait-process (git-islands-branch-delete root (funcall branch "renamed"))))
      (should (equal (git-islands-test-git "branch" "--format=%(refname:short)") "main"))
      (should (equal (mapcar #'car (git-islands-branch-actions (funcall branch "main") "main"))
                     '("New Branch from 'main'…" "Update" "Push…" "Rename…"))))))

(ert-deftest git-islands-widget-shows-branch ()
  (git-islands-test-with-repo
    (with-temp-buffer
      (setq default-directory root)
      (should-not (git-islands-widget-current))
      (git-islands-test-fetch root)
      (let ((current (git-islands-widget-current)))
        (should (equal (car current) root))
        (should (equal (git-islands-widget-label (cdr current)) "⎇ main"))))))

;;;; Log

(defun git-islands-test-graph (commits)
  "Return the rows COMMITS, a list of (HASH . PARENTS), get in a graph."
  (let ((graph (git-islands-graph-create)))
    (mapcar (lambda (commit) (git-islands-graph-step graph (car commit) (cdr commit))) commits)))

(ert-deftest git-islands-graph-linear-history ()
  (let ((rows (git-islands-test-graph '(("c" "b") ("b" "a") ("a")))))
    (should (equal (mapcar #'git-islands-graph-row-node rows) '(0 0 0)))
    (should (equal (mapcar #'git-islands-graph-row-width rows) '(1 1 1)))
    ;; Only the root has no line below its dot.
    (should (equal (git-islands-graph-row-segments (nth 2 rows)) '((0 0 0 1 0))))))

(ert-deftest git-islands-graph-branch-and-merge ()
  (let* ((rows (git-islands-test-graph '(("m" "a" "b") ("b" "c") ("a" "c") ("c"))))
         (merge (nth 0 rows)) (side (nth 1 rows)) (main (nth 2 rows)) (base (nth 3 rows)))
    (should (equal (mapcar #'git-islands-graph-row-node rows) '(0 1 0 1)))
    ;; The merge opens a second lane for its second parent.
    (should (member '(0 1 1 2) (mapcar #'butlast (git-islands-graph-row-segments merge))))
    (should (= (git-islands-graph-row-width merge) 2))
    ;; The side branch passes lane 0 and continues its own.
    (should (member '(0 0 0 2) (mapcar #'butlast (git-islands-graph-row-segments side))))
    ;; The first parent's lane joins the lane already waiting for c.
    (should (member '(0 1 1 2) (mapcar #'butlast (git-islands-graph-row-segments main))))
    (should (= (git-islands-graph-row-width base) 2))
    ;; Lanes keep their colors: c's dot has b's lane's color.
    (should (= (git-islands-graph-row-color base) (git-islands-graph-row-color side)))))

(ert-deftest git-islands-log-parse-and-format ()
  (let ((commit (git-islands-log-parse-record
                 (concat "\nabc\x1f\ p1 p2\x1f\ Ada\x1f\ ada@example.invalid\x1f\ 1700000000\x1f\ "
                         "HEAD -> refs/heads/main, refs/remotes/origin/main, tag: refs/tags/v1"
                         "\x1f\ Fix a\x1f\ b"))))
    (should (equal (git-islands-commit-hash commit) "abc"))
    (should (equal (git-islands-commit-parents commit) '("p1" "p2")))
    (should (equal (git-islands-commit-refs commit)
                   '("HEAD -> refs/heads/main" "refs/remotes/origin/main" "tag: refs/tags/v1")))
    (should (equal (git-islands-commit-subject commit) "Fix a\x1f\ b")))
  ;; A branch takes in its remote at the same commit; tags share one label;
  ;; a local branch with a slash stays local; remotes' HEAD is left out.
  (should (equal (git-islands-log-refs-parse
                  '("HEAD -> refs/heads/main" "refs/remotes/origin/main" "refs/remotes/origin/HEAD"
                    "refs/heads/feature/x" "refs/remotes/upstream/dev" "tag: refs/tags/v1"
                    "tag: refs/tags/v2"))
                 '((head "origin & main" (git-islands-ref-remote git-islands-ref-head))
                   (local "feature/x" (git-islands-ref-local))
                   (remote "upstream/dev" (git-islands-ref-remote))
                   (tag "v1, v2" (git-islands-ref-tag)))))
  (should (equal (git-islands-log-refs-parse '("HEAD" "refs/heads/main"))
                 '((head "HEAD" (git-islands-ref-head)) (local "main" (git-islands-ref-local)))))
  ;; In a row, tags show only their icon; in full their names too.
  (let ((row (git-islands-log-ref-labels '("refs/heads/main" "tag: refs/tags/v1")))
        (full (git-islands-log-ref-labels '("refs/heads/main" "tag: refs/tags/v1") t)))
    (should (string-match-p "main" row))
    (should-not (string-match-p "v1" (substring-no-properties row)))
    (should (string-match-p "v1" (substring-no-properties full))))
  ;; Past the limit, branches are counted.
  (let ((git-islands-log-ref-limit 1))
    (should (string-match-p "+1" (git-islands-log-ref-labels '("refs/heads/a" "refs/heads/b")))))
  (should (string-prefix-p "Today " (git-islands-log-date (float-time))))
  (should (string-prefix-p "Yesterday " (git-islands-log-date (- (float-time) 86400))))
  (should (equal (git-islands-log-date 0) (format-time-string "%Y/%m/%d %H:%M" 0))))

(ert-deftest git-islands-log-args-follow-filters ()
  (with-temp-buffer
    (setq git-islands-log-filters '(:branch "dev" :user "Ada" :path "src"))
    (let ((args (git-islands-log-args 1000)))
      (should (member "--author=Ada" args))
      (should (equal (last args 3) '("dev" "--" "src")))
      (should (member "--parents" args))
      (should (equal (cadr (member "--skip" args)) "1000")))
    (should-not (git-islands-log-graph-p))
    (setq git-islands-log-filters nil)
    (should (equal (last (git-islands-log-args 0) 4) '("--branches" "--remotes" "--tags" "HEAD")))
    (should (git-islands-log-graph-p))))

(defun git-islands-test-log-wait ()
  "Wait for the current log buffer to finish reading."
  (with-timeout (15 (error "Log timed out"))
    (while git-islands-log-process (accept-process-output nil 0.05))))

(defun git-islands-test-details-wait ()
  "Wait for the current details pane to finish reading."
  (with-timeout (10 (error "Commit details timed out"))
    (while git-islands-details-process (accept-process-output nil 0.05))))

(ert-deftest git-islands-log-lists-and-filters-commits ()
  (git-islands-test-with-repo
    (git-islands-test-git "checkout" "-q" "-b" "side")
    (git-islands-test-write "side.txt" "s\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Side work")
    (git-islands-test-git "checkout" "-q" "main")
    (git-islands-test-write "README" "main change\n")
    (git-islands-test-git "commit" "-q" "-am" "Main work")
    (git-islands-test-git "merge" "-q" "--no-edit" "--no-ff" "side")
    ;; The test's environment sets the author, so name another explicitly.
    (git-islands-test-git "commit" "-q" "--allow-empty" "-m" "By someone else"
                     "--author=Other Person <other@example.invalid>")
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 5))
      (should git-islands-log-done)
      (should (= git-islands-log-columns 2))
      (goto-char (point-min))
      (should (equal (git-islands-commit-subject (git-islands-log-commit)) "By someone else"))
      (should (string-match-p "main" (buffer-substring (pos-bol) (pos-eol))))
      ;; Rows are drawn where they are shown.
      (git-islands-log-fontify (point-min) (point-max))
      ;; An image, or a dot in a frame without images, as in batch runs.
      (should (get-text-property (point-min) 'display))
      ;; The details pane follows the selection.
      (let ((details (git-islands-details-buffer root)))
        (git-islands-log-before-command)
        (forward-line 4)
        (git-islands-log-after-command)
        (should (equal (git-islands-commit-subject git-islands-log-shown) "Initial"))
        ;; The pane updates once moving stops: run that idle timer now.
        (timer-event-handler git-islands-log-details-timer)
        (with-current-buffer details
          (git-islands-test-details-wait)
          (should (string-match-p "README" (buffer-string)))
          (should (string-match-p "deep.el" (buffer-string)))
          (should (string-match-p "src/a/b" (buffer-string)))))
      ;; Filters.
      (git-islands-log-set-filter :user "Other Person")
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 1))
      (git-islands-log-set-filter :user nil)
      (git-islands-log-set-filter :path "side.txt")
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 1))
      (git-islands-log-clear-filters)
      (git-islands-log-set-filter :text "nothing matches this")
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 0))
      (should (string-match-p "No commits" (buffer-string)))
      (git-islands-log-clear-filters)
      (git-islands-test-log-wait)
      ;; Selecting a commit by hash.
      (let ((hash (git-islands-test-git "rev-parse" "HEAD~1")))
        (goto-char (git-islands-log-position (substring hash 0 7)))
        (should (search-forward (concat (substring hash 0 8) "  "
                                        (git-islands-commit-subject (git-islands-log-commit)))
                                (line-end-position) t))
        (should (equal (git-islands-commit-hash (git-islands-log-commit)) hash))))))

(defun git-islands-test-working-kinds ()
  "Return the groups selected in the working tree row."
  (mapcar #'git-islands-local-kind (git-islands-working-tree-groups git-islands-log-shown)))

(ert-deftest git-islands-log-local-diffs-use-the-index ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "staged\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-write "README" "working\n")
    (git-islands-test-write "new file" "untracked\n")
    (git-islands-test-fetch root)
    (let ((log (git-islands-log-buffer root))
          (details (git-islands-details-buffer root)))
      (with-current-buffer log
        (git-islands-test-log-wait)
        (should (= git-islands-log-count 1))
        (should (equal (mapcar #'git-islands-local-kind git-islands-log-locals)
                       '(unstaged staged untracked)))
        (goto-char (git-islands-log-position (git-islands-head root)))
        (should (= (line-number-at-pos) 2))
        (should (memq 'fixed-pitch (get-text-property (1+ (point)) 'face)))
        (should (eq 'above (git-islands-log-working-link (git-islands-log-commit))))
        (let ((this-command 'tool-islands-mouse-select))
          (git-islands-log-after-command)
          (goto-char (point-min))
          (git-islands-log-after-command))
        (should (looking-at " Working Tree Unstaged  1 Staged  1 Untracked  1$"))
        (should (eq 'below (git-islands-log-working-link nil)))
        (should-not (git-islands-log-hash))
        (should-error (git-islands-log-copy-hash) :type 'user-error))
      (with-current-buffer details
        (should (string-match-p "Changes  Working Tree" (git-islands-details-header)))
        (should (length= git-islands-details-entries 3)))
      (cl-loop for (kind left right) in '((unstaged "staged\n" "working\n")
                                          (staged "hello\n" "staged\n")
                                          (untracked "" "untracked\n"))
               do
               (with-current-buffer details
                 (goto-char (text-property-any (point-min) (point-max) 'git-islands-local-kind kind))
                 (should (get-text-property (point) 'git-islands-entries))
                 (forward-line 1)
                 (should (get-text-property (point) 'git-islands-entry))
                 (let ((session (git-islands-details-show-file)))
                   (unwind-protect
                       (progn
                         (should (equal left (with-current-buffer (git-islands-diff-session-left session)
                                               (buffer-string))))
                         (should (equal right (with-current-buffer (git-islands-diff-session-right session)
                                                (buffer-string))))
                         ;; A single-file group has no sibling, even when
                         ;; the same path also appears in another group.
                         (should-not (funcall (git-islands-diff-session-step session) t))
                         (should-not (funcall (git-islands-diff-session-step session) nil)))
                     (git-islands-diff-quit))))))))

(ert-deftest git-islands-log-local-rows-follow-status-and-filters ()
  (git-islands-test-with-repo
    (git-islands-test-git "commit" "-qm" "Second" "--allow-empty")
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (let ((initial (git-islands-test-git "rev-parse" "HEAD~"))
            (generation git-islands-log-generation)
            (this-command 'next-line))
        (goto-char (git-islands-log-position initial))
        (git-islands-log-after-command)
        (git-islands-test-git "mv" "README" "renamed")
        (git-islands-test-write "renamed" "edited\n")
        (delete-file "src/a/b/deep.el")
        (git-islands-test-fetch root)
        (should (equal (git-islands-log-hash) initial))
        (should (= git-islands-log-row (git-islands-log-position initial)))
        (should (= generation git-islands-log-generation))
        (should (string-match-p "Unstaged  2" (buffer-string)))
        (should (string-match-p "Staged  1" (buffer-string)))
        (let ((work (git-islands-local-entries (car git-islands-log-locals)))
              (index (git-islands-local-entries (cadr git-islands-log-locals))))
          (should (equal (mapcar #'git-islands-entry-change work) '(modified deleted)))
          (should-not (git-islands-entry-orig (car work)))
          (should (equal (git-islands-entry-orig (car index)) "README")))
        (git-islands-log-set-filter :path "src/")
        (git-islands-test-log-wait)
        (should (equal (mapcar #'git-islands-local-kind git-islands-log-locals) '(unstaged)))
        (should (string-match-p "Unstaged  1" (buffer-string)))
        ;; HEAD was empty, so this path's history starts at the prior commit.
        (goto-char (point-min))
        (should-not (git-islands-log-working-link nil))
        (forward-line 1)
        (should (equal initial (git-islands-log-hash)))
        (should-not (git-islands-log-working-link (git-islands-log-commit)))
        (git-islands-log-set-filter :text "Initial")
        (git-islands-test-log-wait)
        (should-not git-islands-log-locals)
        (git-islands-log-clear-filters)
        (git-islands-test-log-wait)
        (git-islands-test-git "add" "-A")
        (git-islands-test-fetch root)
        (should (equal (git-islands-test-working-kinds) '(staged)))
        (git-islands-test-git "commit" "-qm" "All changes")
        (git-islands-test-fetch root)
        (git-islands-test-log-wait)
        (should-not git-islands-log-locals)
        (should (equal (git-islands-log-hash) (git-islands-head root)))))))

(ert-deftest git-islands-log-local-rows-keep-background-window-point ()
  (git-islands-test-with-repo
    (git-islands-test-git "commit" "-qm" "Second" "--allow-empty")
    (save-window-excursion
      (let* ((log (git-islands-log-buffer root))
             (first (split-window-below))
             (other (split-window-right)))
        (with-current-buffer log
          (git-islands-test-log-wait)
          (let ((head (git-islands-head root))
                (prior (git-islands-test-git "rev-parse" "HEAD~")))
            (set-window-buffer first log)
            (set-window-buffer other log)
            (set-window-point first (git-islands-log-position head))
            (set-window-point other (git-islands-log-position prior))
            (dolist (text '("edit\n" "hello\n"))
              (git-islands-test-write "README" text)
              (git-islands-test-fetch root)
              (should (= git-islands-log-row (git-islands-log-position head)))
              (should (= (window-point first) git-islands-log-row))
              (should (= (window-point other) (git-islands-log-position prior))))))))))

(ert-deftest git-islands-log-background-windows-follow-local-groups ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "staged\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-write "new" "untracked\n")
    (git-islands-test-fetch root)
    (save-window-excursion
      (let ((log (git-islands-log-buffer root))
            (local (split-window-below))
            (history (split-window-right)))
        (with-current-buffer log
          (git-islands-test-log-wait)
          (goto-char (point-min))
          (setq git-islands-log-row (point))
          (set-window-buffer local log)
          (set-window-buffer history log)
          (set-window-point local (point-min))
          (set-window-point history (line-beginning-position 2))
          (git-islands-test-write "README" "working\n")
          (git-islands-test-fetch root)
          (should (equal (git-islands-test-working-kinds) '(unstaged staged untracked)))
          (should (= (window-point local) (point) git-islands-log-row (point-min)))
          (should (= (window-point history) (git-islands-log-position git-islands-log-head)))
          (delete-file "new")
          (git-islands-test-fetch root)
          (should (equal (git-islands-test-working-kinds) '(unstaged staged)))
          (should (= (window-point local) (point) git-islands-log-row (point-min)))
          (should (= (window-point history) (git-islands-log-position git-islands-log-head))))))))

(ert-deftest git-islands-log-selected-window-keeps-history-point ()
  (git-islands-test-with-repo
    (git-islands-test-git "commit" "-qm" "Second" "--allow-empty")
    (git-islands-test-write "README" "staged\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-fetch root)
    (save-window-excursion
      (switch-to-buffer (git-islands-log-buffer root))
      (git-islands-test-log-wait)
      (goto-char (point-min))
      (let ((this-command 'beginning-of-buffer))
        (git-islands-log-after-command))
      (let ((prior (git-islands-test-git "rev-parse" "HEAD~"))
            (peer (split-window-below))
            (this-command 'pixel-scroll-precision))
        ;; Redisplay moved point, but the selection still drives Details.
        (git-islands-log-before-command)
        (goto-char (1+ (git-islands-log-position prior)))
        (set-window-point peer (git-islands-log-position prior))
        (git-islands-log-after-command)
        (dolist (text '("working\n" "staged\n"))
          (git-islands-test-write "README" text)
          (git-islands-test-fetch root)
          (should (= (window-point) (1+ (git-islands-log-position prior))))
          (should (= (window-point peer) (git-islands-log-position prior)))
          (should (eq (get-text-property git-islands-log-row 'git-islands-local)
                      git-islands-log-shown))
          (should (equal (git-islands-test-working-kinds)
                         (if (equal text "working\n") '(unstaged staged) '(staged)))))))))

(ert-deftest git-islands-log-local-before-first-commit ()
  (git-islands-test-with-repo
    (git-islands-test-git "checkout" "-q" "--orphan" "empty")
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (git-islands-test-fetch root)
      (should (zerop git-islands-log-count))
      (should-not (git-islands-log-working-link nil))
      (should (string-match-p "Staged  2" (buffer-string)))
      (should-not (string-match-p "No commits" (buffer-string)))
      (should (equal (git-islands-test-working-kinds) '(staged))))))

(ert-deftest git-islands-log-local-refresh-and-empty-filter ()
  (git-islands-test-with-repo
    (let ((details (git-islands-details-buffer root)))
      (with-current-buffer (git-islands-log-buffer root)
        (git-islands-test-log-wait)
        (git-islands-test-fetch root)
        (git-islands-test-write "later.txt" "new\n")
        (call-interactively (key-binding (kbd "g")))
        (git-islands-test-log-wait)
        (with-timeout (5 (error "Status refresh timed out"))
          (while (gethash root git-islands-status-processes)
            (accept-process-output nil 0.05)))
        (goto-char (point-min))
        (let ((this-command 'tool-islands-mouse-select))
          (git-islands-log-after-command))
        (should (string-match-p "later.txt" (with-current-buffer details (buffer-string))))
        (git-islands-log-set-filter :text "no such message")
        (git-islands-test-log-wait)
        (should-not git-islands-log-locals)
        (should-not (buffer-local-value 'git-islands-details-commit details))
        (should-not (string-match-p "later.txt" (with-current-buffer details (buffer-string))))))))

(ert-deftest git-islands-log-reads-pages ()
  (git-islands-test-with-repo
    (dotimes (i 7)
      (git-islands-test-git "commit" "-q" "--allow-empty" "-m" (format "Commit %d" i)))
    (with-current-buffer (git-islands-log-buffer root)
      (let ((git-islands-log-page 3))
        (git-islands-log-reload)
        (git-islands-test-log-wait)
        (should (= git-islands-log-count 3))
        (should-not git-islands-log-done)
        (git-islands-log-more)
        (git-islands-test-log-wait)
        (git-islands-log-more)
        (git-islands-test-log-wait)
        (should (= git-islands-log-count 8))
        (should git-islands-log-done)
        ;; One connected line through every page.
        (goto-char (point-max))
        (forward-line -1)
        (should (equal (git-islands-commit-subject (git-islands-log-commit)) "Initial"))
        (should (= (git-islands-graph-row-node (git-islands-commit-row (git-islands-log-commit))) 0))))))

(ert-deftest git-islands-log-selects-several-commits ()
  (git-islands-test-with-repo
    (git-islands-test-write "one.txt" "1\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Add one")
    (git-islands-test-write "two.txt" "2\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Add two")
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (goto-char (point-min))
      (setq this-command 'next-line)
      (git-islands-log-after-command)
      ;; Shift-down extends the selection from the row it started on.
      (setq this-command 'git-islands-log-extend-down)
      (git-islands-log-extend-down)
      (git-islands-log-after-command)
      (should (equal (mapcar #'git-islands-commit-subject (git-islands-log-selected))
                     '("Add two" "Add one")))
      (should (= (length tool-islands-hl) 2))
      (should (equal (mapcar #'git-islands-commit-subject git-islands-log-shown)
                     '("Add two" "Add one")))
      (with-current-buffer (git-islands-details-buffer root)
        (git-islands-details-render (with-current-buffer (git-islands-log-buffer root) git-islands-log-shown))
        (should (string-match-p "one.txt" (buffer-string)))
        (should (string-match-p "two.txt" (buffer-string)))
        (should (string-match-p "2 commits" (buffer-string))))
      (should (assoc "Compare Versions"
                     (git-islands-log-commits-actions root (git-islands-log-selected))))
      ;; A plain move selects one row again.
      (setq this-command 'next-line)
      (forward-line 1)
      (git-islands-log-after-command)
      (should-not git-islands-log-marked)
      (should (equal (mapcar #'git-islands-commit-subject (git-islands-log-selected)) '("Initial"))))))

(ert-deftest git-islands-log-click-replaces-pending-details ()
  (git-islands-test-with-repo
    (git-islands-test-write "new.txt" "new\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "Second" "-m" "Body of second")
    (let ((details (git-islands-details-buffer root)))
      (with-current-buffer (git-islands-log-buffer root)
        (git-islands-test-log-wait)
        ;; A click from another window can arrive without this buffer's
        ;; pre-command hook, or land on point after scrolling.
        (let ((this-command (key-binding [down-mouse-1])))
          (should (eq this-command 'tool-islands-mouse-select))
          (goto-char (point-min))
          (forward-line 1)
          (git-islands-log-after-command)
          (should-not git-islands-log-details-timer)
          (let ((first (buffer-local-value 'git-islands-details-process details)))
            (should (processp first))
            (goto-char (point-min))
            (git-islands-log-after-command)
            (should-not (process-live-p first))
            (with-current-buffer details
              (should (equal (git-islands-commit-subject git-islands-details-commit) "Second"))
              (git-islands-test-details-wait)
              (should (string-match-p "new.txt" (buffer-string)))
              (should (string-match-p "Body of second" (buffer-string)))
              (should-not (string-match-p "README" (buffer-string))))))))))

(ert-deftest git-islands-log-interrupted-tree-follows-selection ()
  (with-temp-buffer
    (git-islands-details-mode)
    (setq git-islands-details-commit
          (git-islands-commit-create :hash "01234567" :subject "Large change"
                                     :author "Test" :email "test@example.invalid" :time 1)
          git-islands-details-text "Large change"
          git-islands-details-entries
          (cl-loop for i below 101 collect
                   (git-islands-entry-create :path (format "file-%d" i) :index ?M :worktree ?.)))
    (cl-letf (((symbol-function 'git-islands-tree-insert-entries)
               (lambda (&rest _)
                 (insert "Partial tree")
                 (throw throw-on-input t))))
      (git-islands-details-draw-when-ready))
    (should-not (string-match-p "Partial tree" (buffer-string)))
    (should (timerp git-islands-details-draw-timer))
    (timer-event-handler git-islands-details-draw-timer)
    (should-not git-islands-details-draw-timer)
    (should (string-match-p "file-100" (buffer-string)))
    (let ((unread-command-events '(?n)))
      (git-islands-details-draw-when-ready)
      (should git-islands-details-draw-timer)
      (git-islands-details-render nil)
      (should-not git-islands-details-draw-timer)
      (should (string-match-p "Select a commit" (buffer-string))))))

(ert-deftest git-islands-log-scroll-preserves-selection ()
  (git-islands-test-with-repo
    (dotimes (i 3)
      (git-islands-test-write "one.txt" (number-to-string i))
      (git-islands-test-git "add" ".")
      (git-islands-test-git "commit" "-q" "-m" (format "Commit %s" i)))
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (goto-char (point-min))
      (let ((this-command 'mouse-set-point))
        (git-islands-log-after-command))
      (let ((selected (git-islands-log-selected))
            (row git-islands-log-row))
        (dolist (command '(mwheel-scroll pixel-scroll-precision
                          scroll-up-command scroll-down-command
                          scroll-bar-toolkit-scroll))
          (let ((this-command command))
            (git-islands-log-before-command)
            ;; Emacs relocates point when the selected row scrolls out.
            (goto-char (point-min))
            (forward-line 2)
            (git-islands-log-after-command))
          (should (equal selected (git-islands-log-selected)))
          (should (= row (overlay-start (car tool-islands-hl))))
          (should (equal (car selected) git-islands-log-shown)))
        ;; A later command that doesn't move point must still use selection.
        (let ((this-command 'git-islands-log-copy-hash))
          (git-islands-log-before-command)
          (git-islands-log-after-command))
        (should (equal selected (git-islands-log-selected)))
        ;; Clicking the row already containing the relocated point selects it.
        (let ((this-command (key-binding [down-mouse-1])))
          (git-islands-log-before-command)
          (git-islands-log-after-command))
        (should-not (equal selected (git-islands-log-selected))))
      (let ((this-command 'git-islands-log-extend-up))
        (git-islands-log-before-command)
        (git-islands-log-extend-up)
        (git-islands-log-after-command))
      (let ((selected (git-islands-log-selected)))
        (should (= 2 (length selected)))
        (let ((this-command 'scroll-up-command))
          (git-islands-log-before-command)
          (forward-line 2)
          (git-islands-log-after-command))
        (should (equal selected (git-islands-log-selected)))
        (let ((this-command 'previous-line))
          (git-islands-log-before-command)
          (forward-line -1)
          (git-islands-log-after-command))
        (should (= 1 (length (git-islands-log-selected)))))
      ;; Exercise Emacs's actual point relocation in the selected window.
      (let ((rows (buffer-substring (point-min) (point-max)))
            (inhibit-read-only t))
        (goto-char (point-max))
        (dotimes (_ 30) (insert rows)))
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (goto-char (point-min))
        (set-window-start (selected-window) (point-min))
        (let ((this-command 'mouse-set-point))
          (git-islands-log-after-command))
        (let ((selected (git-islands-log-selected)))
          (let ((this-command 'scroll-up-command))
            (git-islands-log-before-command)
            (scroll-up 10)
            (git-islands-log-after-command))
          (should (> (window-start) (point-min)))
          (should (> (point) (point-min)))
          (should (= git-islands-log-row (point-min)))
          (should (equal selected (git-islands-log-selected)))
          ;; Entering the window after redisplay must not select its point.
          (let ((this-command 'other-window))
            (git-islands-log-after-command))
          (should (equal selected (git-islands-log-selected))))))))

(ert-deftest git-islands-commit-files-reads-renames ()
  (git-islands-test-with-repo
    (git-islands-test-git "mv" "README" "README.md")
    (git-islands-test-write "new.el" "n\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Rename")
    (let ((entries (git-islands-commit-files root "HEAD")))
      (should (equal (mapcar #'git-islands-entry-path entries) '("README.md" "new.el")))
      (should (equal (git-islands-entry-orig (car entries)) "README"))
      (should (equal (mapcar #'git-islands-entry-change entries) '(renamed added))))))

(ert-deftest git-islands-commits-files-added-then-renamed ()
  (git-islands-test-with-repo
    (let ((initial (git-islands-test-git "rev-parse" "HEAD")))
      (git-islands-test-git "mv" "README" "README.md")
      (git-islands-test-git "commit" "-qm" "Rename")
      (let* ((commits (list (git-islands-commit-create :hash "HEAD" :parents (list initial))
                            (git-islands-commit-create :hash initial)))
             (entries (git-islands-commits-files root commits)))
        (should (equal (mapcar #'git-islands-entry-path entries) '("README.md" "src/a/b/deep.el")))
        (should (equal (mapcar #'git-islands-entry-change entries) '(added added)))))))

(ert-deftest git-islands-log-default-layout-leaves-room-for-author ()
  ;; Include the documented 180-column GUI demo and a smaller frame.
  ;; Reserve room for native scroll bars, fringes and divider rounding.
  (dolist (pixels '(1200 1297 1600 1920))
    (cl-letf (((symbol-function 'frame-pixel-width) (lambda (&optional _) pixels)))
      (let ((table (- pixels 32
                      (git-islands-log-pane-pixels git-islands-log-refs-width)
                      (git-islands-log-pane-pixels git-islands-log-details-width))))
        (should (memq 'author (git-islands-log-columns-shown table))))))
  ;; Existing user widths still take priority, even if they hide the author.
  (let ((git-islands-log-refs-width '(0.15 180 . 400))
        (git-islands-log-details-width '(0.28 280 . 720)))
    (cl-letf (((symbol-function 'frame-pixel-width) (lambda (&optional _) 1297)))
      (should (= (git-islands-log-pane-pixels git-islands-log-refs-width) 195))
      (should (= (git-islands-log-pane-pixels git-islands-log-details-width) 363))))
  (should (equal (git-islands-log-columns-shown 600) '(date)))
  (should-not (git-islands-log-columns-shown 400)))

(ert-deftest git-islands-log-tool-window-layout ()
  (git-islands-test-with-repo
    (delete-other-windows)
    (let ((window (git-islands-log-show root)))
      (should (eq (window-parameter window 'window-side) 'bottom))
      (should (= (length (git-islands-log-windows)) 3))
      (with-current-buffer (git-islands-refs-buffer root)
        (should (string-match-p "All branches" (buffer-string)))
        (goto-char (point-min))
        (search-forward "HEAD (Current")
        (git-islands-refs-filter))
      (with-current-buffer (git-islands-log-buffer root)
        (should (equal (plist-get git-islands-log-filters :branch) "HEAD"))
        (should (string-match-p "Branch: HEAD" (substring-no-properties (git-islands-log-header)))))
      (git-islands-log-hide)
      (should-not (git-islands-log-windows)))))

;;;; Side-by-side diff

(ert-deftest git-islands-diff-line-numbers-restore-settings ()
  (dolist (enabled '(t nil))
    (dolist (value '(nil t relative visual))
      (dolist (local '(nil t))
        (with-temp-buffer
          (let ((git-islands-diff-line-numbers enabled)
                (display-line-numbers value))
            (when local (setq-local display-line-numbers value))
            (let ((was-local (local-variable-p 'display-line-numbers)))
              (git-islands-diff-mode 1)
              (should (eq display-line-numbers (if enabled (or value t) value)))
              ;; Repeated activation must not overwrite the saved state.
              (git-islands-diff-mode 1)
              (git-islands-diff-mode -1)
              (should (eq display-line-numbers value))
              (should (eq (local-variable-p 'display-line-numbers) was-local)))))))))

(ert-deftest git-islands-diff-parses-and-maps-lines ()
  (let ((hunks (git-islands-diff-parse (concat "@@ -2 +2 @@\n-b\n+B\n"
                                          "@@ -4,0 +5,2 @@\n+x\n+y\n"
                                          "@@ -7,2 +8,0 @@\n-g\n-h\n"))))
    (should (equal (mapcar #'git-islands-hunk-kind hunks) '(modified added deleted)))
    (should (equal (mapcar #'git-islands-hunk-right-count hunks) '(1 2 0)))
    ;; Left line 1 is before every change; line 5 is after the insertion.
    (should (= (git-islands-diff-map-line hunks 1 t) 1))
    (should (= (git-islands-diff-map-line hunks 2 t) 2))
    (should (= (git-islands-diff-map-line hunks 5 t) 7))
    (should (= (git-islands-diff-map-line hunks 9 t) 9))
    ;; The right side's inserted lines face the line after the insertion point.
    (should (= (git-islands-diff-map-line hunks 6 nil) 5))
    (should (= (git-islands-diff-map-line hunks 7 nil) 5))))

;; Captured from GoLand 2026.1.3 (261.25134.147), ByWordRt.compare
;; with ComparisonPolicy.DEFAULT.  Convert each Java offset with
;; text.codePointCount(0, offset) before comparing with Emacs.
(ert-deftest git-islands-diff-word-reference ()
  (cl-letf (((symbol-function 'call-process) (lambda (&rest _) (ert-fail "Unexpected process"))))
    (pcase-dolist
        (`(,old ,new . ,ranges)
         '(("func Refresh(ctx)" "func Redresh(ctx)" (5 12 5 12))
           ("1.0.123 1.0.155" "1.0.123 1.0.134 1.0.155" (7 7 7 15))
           ("x(x) + x(y)" "x(y)" (0 7 0 0))
           ("f(x, x, z)" "f(x, y, x, z)" (4 4 4 7))
           ("foo(a, b)" "foo(a,b,c)" (6 7 6 6) (8 8 7 9))
           ("x(a.z)" "x.(z)" (1 1 1 2) (2 4 3 3))
           ("call(x, y)" "call(x,\n    y)" (7 7 7 11))
           ("a b\nc" "a\nb c" (1 3 1 1) (4 4 2 4))
           ("a := old(x)\nb := keep(y)\n" "b := keep(y)\nc := new(z)\n"
            (0 12 0 0) (25 25 13 25))
           ("  keep\n  ans\n" "    keep\n  new\n" (0 0 0 2) (9 12 11 14))
           ("αβγ(x)" "αδγ(x)" (0 3 0 3))
           ("你好，世界" "你好，朋友" (3 5 3 5))
           ("a😀foo(1)" "a😀foo(2)" (6 7 6 7))
           ("a\r\n" "a\n" (0 2 0 1))
           ("  \t" "  " (2 3 2 2))
           ("x\n" "x" (1 2 1 1))
           ("" "x" (0 0 0 1)) ("x" "" (0 1 0 0)) ("" "") ("a" "a")))
      (let ((i 0) (j 0) actual)
        (pcase-dolist (`((,x . ,u) (,y . ,v) ,face) (git-islands-diff-spans old new nil))
          (should (<= i x u (length old)))
          (should (<= j y v (length new)))
          (should (equal (substring old i x) (substring new j y)))
          (should-not (equal (substring old x u) (substring new y v)))
          (should (eq face (cond ((= x u) 'git-islands-diff-inserted-word)
                                 ((= y v) 'git-islands-diff-removed-word)
                                 (t 'git-islands-diff-word))))
          (push (list x u y v) actual)
          (setq i u j v))
        (should (equal (substring old i) (substring new j)))
        (should (equal (nreverse actual) ranges))))))

(ert-deftest git-islands-diff-ordered-lines ()
  ;; Repeated braces on either side of an anchor cannot displace it.
  (should (equal (git-islands-diff-spacing-matches
                  "}\n}\nlongCall()\n}\n}\n" "  longCall()\n  }\n  }\n")
                 '((0 . "  longCall()") (1 . "  }") (2 . "  }"))))
  (should (equal (git-islands-diff-spacing-matches "repeat\nrepeat\n" " repeat\n\trepeat\n")
                 '((0 . " repeat") (1 . "\trepeat"))))
  (should (= 1 (length (git-islands-diff-spacing-matches
                        "first()\nsecond()\n" " second()\n first()\n"))))
  (should-not (git-islands-diff-spacing-matches "a b\n" "ab\n"))
  (let ((blocks (git-islands-diff-compare "}\n}\nlongCall()\n" "  longCall()\n }\n }\n"
                                          nil 'words 'exact)))
    (should (equal (mapcar #'git-islands-diff-block-left-lines blocks) '(2 1 0)))
    (should (equal (mapcar #'git-islands-diff-block-right-lines blocks) '(0 1 2)))))

(ert-deftest git-islands-diff-ignore-keeps-word-boundaries ()
  (dolist (mode '(words split))
    (dolist (policy '(ignore ignore-blank))
      (pcase-dolist
          (`(,old ,new ,left ,right)
           '(("foo bar" "foo baz" (4 . 7) (4 . 7))
             ("if x == 1\n" "if  y == 1\n" (3 . 4) (4 . 5))
             ("keep\n  return \told  \n" "keep\n return\tnew\t\n" (15 . 18) (13 . 16))))
        (let* ((blocks (git-islands-diff-compare old new nil mode policy))
               (block (car (last blocks))))
          (should (git-islands-diff-block-inline-p block))
          (should (equal (git-islands-diff-block-spans block)
                         (list (list left right 'git-islands-diff-word))))))
      (should (git-islands-diff-block-ignored
               (car (git-islands-diff-compare "foo bar" "foobar" nil mode policy)))))))

(ert-deftest git-islands-diff-ignore-keeps-call-anchors ()
  (dolist (policy '(ignore ignore-blank))
    (pcase-dolist
        (`(,lang ,old ,new ,left ,right)
         '((call "return\tread(x)\n" "read(y)\nlog(x)\n" (12 . 13) (5 . 6))
           (lisp "(read-file\ta)\n" "(read-file b)\n(log-file a)\n" (11 . 12) (11 . 12))))
      (let ((blocks (git-islands-diff-compare old new (eq lang 'lisp) 'split policy lang)))
        (should (equal (mapcar #'git-islands-diff-block-left-lines blocks) '(1 0)))
        (should (equal (mapcar #'git-islands-diff-block-right-lines blocks) '(1 1)))
        (should (equal (car (last (git-islands-diff-block-spans (car blocks))))
                       (list left right 'git-islands-diff-word)))))))

(ert-deftest git-islands-diff-call-separates-final-newline ()
  (let ((inserted '(((5 . 6) (5 . 6) git-islands-diff-word)
                    ((7 . 7) (7 . 8) git-islands-diff-inserted-word)))
        (removed '(((5 . 6) (5 . 6) git-islands-diff-word)
                   ((7 . 8) (7 . 7) git-islands-diff-removed-word))))
    (should (equal (git-islands-diff-compare "read(x)\n" "read(y)" nil 'preview 'exact 'call)
                   removed))
    (should (equal (git-islands-diff-compare "read(x)" "read(y)\n" nil 'preview 'exact 'call)
                   inserted))
    (dolist (policy '(exact trim ignore ignore-blank))
      (dolist (new '("read(y)\n" "read(y)\nlog(x)"))
        (let ((blocks (git-islands-diff-compare "read(x)" new nil 'words policy 'call)))
          (should (equal (git-islands-diff-block-spans (car blocks)) inserted)))))))

(ert-deftest git-islands-diff-repeated-calls-keep-final-separator ()
  (pcase-dolist (`(,language ,old ,new)
                 '((call "read(a)\nread(x)\n" "read(b)\nread(y)")
                   (lisp "(read-file a)\n(read-file x)\n" "(read-file b)\n(read-file y)")))
    (dolist (mode '(words split preview))
      (dolist (reverse '(nil t))
        (let* ((a (if reverse new old)) (b (if reverse old new))
               (result (git-islands-diff-compare a b (eq language 'lisp) mode 'exact language))
               (spans (if (eq mode 'preview) result
                        (should (= 2 (length result)))
                        (mapcan #'git-islands-diff-block-spans result))))
          (should (equal (mapcar (lambda (s)
                                   (list (substring a (caar s) (cdar s))
                                         (substring b (caadr s) (cdadr s))))
                                 spans)
                         (if reverse '(("b" "a") ("y" "x") ("" "\n"))
                           '(("a" "b") ("x" "y") ("\n" ""))))))))))

(ert-deftest git-islands-diff-repeated-calls-with-extra-lines ()
  (pcase-dolist
      (`(,language ,old ,new ,changed ,extra ,separator)
       '((call "read(a)" "read(b)\nread(c)\n" (("a" "b")) "\nread(c)\n" t)
         (lisp "(read-file a)" "(read-file b)\n(read-file c)\n"
               (("a" "b")) "\n(read-file c)\n" t)
         (call "read(a)\nread(b)\n" "read(c)\nread(d)\n\n" (("a" "c") ("b" "d")) "\n" nil)
         (call "read(a)\nread(b)\n\n" "read(c)\nread(d)\n\n\n" (("a" "c") ("b" "d")) "\n" nil)))
    (dolist (mode '(words split preview))
      (dolist (reverse '(nil t))
        (let* ((a (if reverse new old)) (b (if reverse old new))
               (result (git-islands-diff-compare a b (eq language 'lisp) mode 'exact language))
               (preview (eq mode 'preview))
               (spans (if preview result
                        ;; The full viewer paints an extra row as a line block.
                        (should (seq-some
                                 (lambda (block)
                                   (and (= (git-islands-diff-block-left-lines block)
                                           (if reverse 1 0))
                                        (= (git-islands-diff-block-right-lines block)
                                           (if reverse 0 1))))
                                 result))
                        (mapcan #'git-islands-diff-block-spans result)))
               (expected (append changed (cond (preview (list (list "" extra)))
                                               (separator '(("" "\n")))))))
          (should (equal (mapcar (lambda (s)
                                   (list (substring a (caar s) (cdar s))
                                         (substring b (caadr s) (cdadr s))))
                                 spans)
                         (if reverse (mapcar #'reverse expected) expected))))))))

(ert-deftest git-islands-diff-repeated-calls-after-unmatched-prefix ()
  (pcase-dolist
      (`(,language ,old ,new ,extra-blank)
       '((call "read(a)\nread(b)" "foo()\nread(c)\nread(d)\n" nil)
         (lisp "(read-file a)\n(read-file b)" "(foo)\n(read-file c)\n(read-file d)\n" nil)
         (call "foo(1)\nread(a)\nread(b)\n" "bar(1)\nread(c)\nread(d)\n\n" t)
         (call "bar(1)\nbaz(2)\nread(a)\nread(b)" "foo(1)\nread(c)\nread(d)\n" nil)
         (call "\nread(a)\nread(b)" "read(c)\nread(d)\n" nil)))
    (dolist (mode '(words split preview))
      (dolist (reverse '(nil t))
        (let* ((a (if reverse new old)) (b (if reverse old new))
               (result (git-islands-diff-compare a b (eq language 'lisp) mode 'exact language))
               (spans (if (eq mode 'preview) result
                        (mapcan #'git-islands-diff-block-spans result)))
               (expected (append '(("a" "c") ("b" "d"))
                                 (when (or (eq mode 'preview) (not extra-blank))
                                   '(("" "\n"))))))
          (should (equal (mapcar (lambda (s)
                                   (list (substring a (caar s) (cdar s))
                                         (substring b (caadr s) (cdadr s))))
                                 (last spans (length expected)))
                         (if reverse (mapcar #'reverse expected) expected))))))))

(ert-deftest git-islands-diff-policy-offsets ()
  (let ((old "x = \"a b\"\n\tif α🌍好\n") (new "  x = \"ab\"  \n   if α🌍大\n"))
    (let ((blocks (git-islands-diff-compare old new nil 'characters 'ignore)))
      (should (git-islands-diff-block-ignored (car blocks)))
      (pcase-let ((`((,a . ,b) (,c . ,d) ,face)
                   (car (git-islands-diff-block-spans (cadr blocks)))))
        (should (eq face 'git-islands-diff-word))
        (should (equal (substring old a b) "好"))
        (should (equal (substring new c d) "大"))))
    (should-not (git-islands-diff-block-ignored
                 (car (git-islands-diff-compare old new nil 'characters 'trim)))))
  (dolist (mode '(words split characters lines))
    (should (git-islands-diff-block-ignored
             (car (git-islands-diff-compare "  keep\t\n" "keep\n" nil mode 'trim))))
    (should-not (git-islands-diff-block-ignored
                 (car (git-islands-diff-compare "foo\n" "foo" nil mode 'ignore)))))
  (let ((git-islands-word--span-limit 1))
    (dolist (mode '(words characters))
      (should-not (git-islands-diff-compare "a(x)\nb(x)\n" "a(y)\nb(y)\n" nil mode 'exact))))
  (should-not (git-islands-diff-compare (make-string 5000 ?字) "x" nil 'characters 'exact)))

(ert-deftest git-islands-diff-display-settings-both-viewers ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "start\ncall(foo1)\ncall(bar1)\nend\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "start\ncall(foo2)\ncall(bar2)\nend\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "sample" :left-rev "HEAD"))
           (h (car (git-islands-diff-session-hunks s)))
           (right (git-islands-diff-session-right s))
           (text (buffer-string)))
      (unwind-protect
          (progn
            (should (eq (key-binding (kbd "C-c C-h")) #'git-islands-diff-settings))
            (should (equal (git-islands-diff-starts) '(2)))
            (cl-letf (((symbol-function 'git-islands-diff-texts) (lambda (&rest _) (ert-fail "Git")))
                      ((symbol-function 'git-islands-diff-compare) (lambda (&rest _) (ert-fail "cache"))))
              (git-islands-diff-settings 'split))
            (should (equal (git-islands-diff-starts) '(2 3)))
            (git-islands-diff-next)
            (should (= 3 (line-number-at-pos)))
            (should (eq h (git-islands-diff-hunk-at)))
            (git-islands-diff-settings 'characters)
            (should (eq (get-char-property 15 'face) 'git-islands-diff-word))
            (should-not (get-char-property 14 'git-islands-inline))
            (should (equal text (buffer-string)))
            (git-islands-diff-settings 'lines)
            (should-not (get-char-property 15 'git-islands-inline))
            (should-error (git-islands-diff-settings 'refine) :type 'user-error)
            (git-islands-diff-settings 'split)
            (git-islands-diff-toggle-viewer)
            (dolist (buf (list (git-islands-diff-session-left s) right))
              (with-current-buffer buf
                (should (equal (git-islands-diff-starts) '(2 3)))))
            (with-current-buffer right
              (goto-char (git-islands-diff-line-position 3))
              (git-islands-diff-stage-hunk)
              (should (equal (git-islands-diff-bytes root 0 "show" ":sample")
                             "start\ncall(foo2)\ncall(bar2)\nend\n"))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-no-bar-past-final-newline ()
  (let ((short "foo(y) a\n") (long "foo(x) a\n;\n"))
    (dolist (left '(nil t))
      (with-temp-buffer
        (insert short "keep()\n")
        (git-islands-diff-paint-blocks
         (current-buffer) (cons 1 (1+ (length short)))
         (git-islands-diff-blocks (if left short long) (if left long short) nil) left)
        (should (get-char-property 5 'git-islands-inline))
        (should-not (seq-some (lambda (o) (overlay-get o 'git-islands-inline))
                              (overlays-in (1+ (length short)) (point-max))))))))

(ert-deftest git-islands-diff-ignored-empty-tail-keeps-synthetic-eof-background ()
  (let ((old "foo(a)\nkeep") (new "foo(b)\n  keep\n\n"))
    (dolist (left '(nil t))
      (with-temp-buffer
        (insert old "\n")
        (let ((blocks (git-islands-diff-compare (if left old new) (if left new old)
                                                nil 'words 'ignore-blank)))
          (should (git-islands-diff-block-ignored (car (last blocks))))
          (git-islands-diff-background (cons 1 (point-max)) 'highlight blocks left)
          (should (eq (get-char-property (1- (point-max)) 'face) 'highlight)))))))

(ert-deftest git-islands-diff-isearch-temporary-fold-hides-summary ()
  (with-temp-buffer
    (insert (make-string 12 ?\n))
    (let* ((git-islands-diff-context-lines 2)
           (session (git-islands-diff-session-create :hunks (list (git-islands-hunk-create))))
           (git-islands-diff-current session))
      (git-islands-diff-fold-region session 1 (point-max) 1 12)
      (let* ((fold (car git-islands-diff--folds))
             (summary (overlay-get fold 'before-string)))
        (should summary)
        (isearch-open-overlay-temporary fold)
        (should-not (overlay-get fold 'before-string))
        (should-not (overlay-get fold 'invisible))
        (isearch-open-necessary-overlays fold)
        (should (overlay-get fold 'invisible))
        (should (equal summary (overlay-get fold 'before-string)))
        (should (zerop (hash-table-count (git-islands-diff-session-fold-state session))))))))

(ert-deftest git-islands-diff-fold-click-rejects-incomplete-display ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert (make-string 12 ?\n))
      (let* ((git-islands-diff-context-lines 2)
             (session (git-islands-diff-session-create :hunks (list (git-islands-hunk-create))))
             (git-islands-diff-current session))
        (git-islands-diff-fold-region session 1 (point-max) 1 12)
        (let* ((fold (car git-islands-diff--folds))
               (map (get-text-property 0 'keymap (overlay-get fold 'before-string)))
               (click (lookup-key map [mouse-1]))
               (event (list 'mouse-1 (list (selected-window) (overlay-start fold) '(0 . 0) 0))))
          (setf (git-islands-diff-session-display-invalid session) t)
          (should-error (funcall click event) :type 'user-error)
          (should (overlay-get fold 'invisible))
          (should (zerop (hash-table-count (git-islands-diff-session-fold-state session))))
          (setf (git-islands-diff-session-display-invalid session) nil)
          (funcall click event)
          (should-not (overlay-get fold 'invisible)))))))

(ert-deftest git-islands-diff-ignore-preserves-operations ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "keep\ncall(foo)\ncontext\nlast\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "  keep\ncall(bar)\ncontext\n  last\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "sample" :left-rev "HEAD"))
           (h (car (git-islands-diff-session-hunks s))))
      (unwind-protect
          (progn
            (git-islands-diff-settings 'trim)
            (git-islands-diff-settings 'split)
            (should (equal (git-islands-diff-starts) '(2)))
            (goto-char 1)
            (should-not (get-char-property 1 'face))
            (should (eq h (git-islands-diff-hunk-at)))
            (should (eq (get-char-property 6 'face) 'git-islands-diff-deleted))
            (git-islands-diff-settings 'exact)
            (should (equal (git-islands-diff-starts) '(1 2 6)))
            (git-islands-diff-settings 'trim)
            (goto-char 6)
            (git-islands-diff-revert-hunk)
            (should (equal (with-current-buffer (git-islands-diff-session-right s) (buffer-string))
                           "keep\ncall(foo)\ncontext\n  last\n")))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-toggle-interrupted-setup-keeps-panes ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "working\n")
    (dolist (phase '(snapshot mode render))
      (let* ((git-islands-diff-viewer 'side-by-side)
             (s (git-islands-diff-show root "README" :left-rev "HEAD"))
             (windows (git-islands-diff-session-windows s))
             (buffers (mapcar #'window-buffer windows))
             (h (car (git-islands-diff-session-hunks s)))
             temporary)
        (unwind-protect
            (progn
              (let ((git-islands-diff-snapshot-setup-hook
                     (list (lambda ()
                             (setq temporary (current-buffer))
                             (when (eq phase 'snapshot) (signal 'quit nil)))))
                    (git-islands-diff-mode-hook
                     (list (lambda () (when (eq phase 'mode) (error "setup failed"))))))
                (if (eq phase 'render)
                    (cl-letf (((symbol-function 'git-islands-diff-unified-render)
                               (lambda (_) (error "render failed"))))
                      (should-error (git-islands-diff-toggle-viewer)))
                  (should (eq (condition-case err (git-islands-diff-toggle-viewer)
                                 ((error quit) (car err)))
                               (if (eq phase 'snapshot) 'quit 'error)))))
              (should temporary)
              (should (cl-every #'window-live-p windows))
              (should (equal buffers (mapcar #'window-buffer windows)))
              (should (git-islands-diff-session-display-invalid s))
              (should-error (git-islands-diff-stage-hunk h) :type 'user-error)
              (should-error (git-islands-diff-revert-hunk h) :type 'user-error))
          (git-islands-diff-quit))
        (should-not (buffer-live-p temporary))
        (should-not (frame-parameter nil 'git-islands-diff))))))

(ert-deftest git-islands-diff-toggle-pending-edit ()
  (git-islands-test-with-repo
    (let ((base "head\nread(foo)\nlog(bar)\ntail\n"))
      (git-islands-test-write "sample" base)
      (git-islands-test-git "add" ".")
      (git-islands-test-git "commit" "-qm" "base")
      (git-islands-test-write "sample" "head\nread(foo2)\nlog(bar2)\ntail\n")
      (let* ((git-islands-diff-viewer 'side-by-side)
             (s (git-islands-diff-show root "sample" :left-rev "HEAD"))
             (right (git-islands-diff-session-right s)))
        (unwind-protect
            (progn
              (should (eq (current-buffer) right))
              (erase-buffer)
              (should (timerp (git-islands-diff-session-timer s)))
              ;; A stale span at EOF must fail the test instead of looping.
              (cl-letf (((symbol-function 'git-islands-diff-inline-mark)
                         (lambda (&rest _) (ert-fail "Unexpected inline mark"))))
                (should-not (git-islands-diff-inline-marks 1 '(0 . 1) 'shadow))
                (git-islands-diff-toggle-viewer))
              (should-not (git-islands-diff-session-timer s))
              (should (equal (buffer-string) base))
              (should (eq 'deleted (git-islands-hunk-kind (git-islands-diff-hunk-at-point))))
              (git-islands-diff-toggle-viewer)
              ;; Simulate a change whose refresh did not complete.
              (with-current-buffer right
                (let ((inhibit-modification-hooks t)) (insert "before\n")))
              (should-error (git-islands-diff-toggle-viewer) :type 'user-error)
              (should-not (git-islands-diff-session-unified s))
              (should (= 2 (length (git-islands-diff-session-windows s)))))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-toggle-keeps-display-block ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample.go" "keep\nread(x)\nlog(a)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample.go" "  keep\nread(y)\nlog(b)\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "sample.go" :left-rev "HEAD"))
           (h (car (git-islands-diff-session-hunks s))))
      (unwind-protect
          (progn
            (git-islands-diff-settings 'trim)
            (git-islands-diff-settings 'split)
            (goto-char 1)
            (dolist (line '(2 3))
              (git-islands-diff-next)
              (should (= line (line-number-at-pos)))
              (dotimes (_ 2)
                (git-islands-diff-toggle-viewer)
                (should (= line (line-number-at-pos)))
                (should (eq h (git-islands-diff-hunk-at-point))))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-toggle-asymmetric-blocks ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample.go" "foo(a)\nread(x)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample.go" "read(y)\nlog(x)\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "sample.go" :left-rev "HEAD")))
      (unwind-protect
          (progn
            (git-islands-diff-settings 'split)
            (should (equal (git-islands-diff-starts) '(1 2 4)))
            ;; A deletion can only be visited on the left.  The paired call
            ;; and the insertion should each map to their own working row.
            (pcase-dolist (`(,line ,left ,row) '((1 t 1) (2 nil 1) (4 nil 2)))
              (goto-char (git-islands-diff-line-position line))
              (git-islands-diff-toggle-viewer)
              (should (eq left (git-islands-diff-left-p)))
              (should (= row (line-number-at-pos)))
              (git-islands-diff-toggle-viewer)
              (should (eq (current-buffer) (git-islands-diff-session-unified s)))
              (should (= line (line-number-at-pos)))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-settings-interrupted-paint ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "f(a)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "f(b)\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "sample" :left-rev "HEAD"))
           (render (symbol-function 'git-islands-diff-unified-render))
           (interrupt t))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'git-islands-diff-unified-render)
                       (lambda (session)
                         (when interrupt
                           (setq interrupt nil)
                           (git-islands-diff-clear (git-islands-diff-session-unified session))
                           (signal 'quit nil))
                         (funcall render session))))
              (should (eq 'interrupted
                          (condition-case nil (git-islands-diff-settings 'lines)
                            (quit 'interrupted)))))
            (should (eq 'words (git-islands-diff-session-highlight s)))
            (dolist (buffer (list (git-islands-diff-session-left s)
                                  (git-islands-diff-session-right s)
                                  (git-islands-diff-session-unified s)))
              (should (get-char-property 3 'git-islands-inline buffer))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-settings-failed-recovery ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "hello world\n")
    (dolist (failure '(error quit))
      (let* ((git-islands-diff-viewer 'unified)
             (s (git-islands-diff-show root "README" :left-rev "HEAD"))
             (h (car (git-islands-diff-session-hunks s)))
             (background (symbol-function 'git-islands-diff-background))
             (calls 0))
        (unwind-protect
            (progn
              ;; Interrupt after the viewer clears its properties.  The text
              ;; tick alone cannot distinguish this from a complete display.
              (cl-letf (((symbol-function 'git-islands-diff-background)
                         (lambda (&rest args)
                           (if (eq (current-buffer) (git-islands-diff-session-unified s))
                               (if (= 1 (cl-incf calls)) (signal 'quit '(first))
                                 (signal failure '("second")))
                             (apply background args)))))
                (should (equal (condition-case err (git-islands-diff-settings 'lines)
                                 (quit err))
                               '(quit first))))
              (should (= calls 2))
              (should (eq (git-islands-diff-session-highlight s) 'words))
              (should-error (git-islands-diff-validate-display s) :type 'user-error)
              (should-error (git-islands-diff-validate s h) :type 'user-error)
              (should-error (git-islands-diff-toggle-viewer) :type 'user-error)
              (should-error (git-islands-diff-stage-hunk h) :type 'user-error)
              (should-error (git-islands-diff-revert-hunk h) :type 'user-error))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-interrupted-refresh-blocks-actions ()
  (pcase-dolist (`(,viewer ,failure) '((side-by-side quit) (unified error)))
    (git-islands-test-with-repo
      (git-islands-test-write "README" "hello changed\n")
      (let* ((git-islands-diff-viewer viewer)
             (s (git-islands-diff-show root "README" :left-rev "HEAD"))
             (unified (git-islands-diff-session-unified s))
             (background (symbol-function 'git-islands-diff-background)))
        (unwind-protect
            (progn
              ;; Interrupt after clearing decorations.  Stage changes the
              ;; index but leaves the unified text and its tick untouched.
              (cl-letf (((symbol-function 'git-islands-diff-background)
                         (lambda (&rest args)
                           (if (or (null unified) (eq (current-buffer) unified))
                               (signal failure '("during redraw"))
                             (apply background args)))))
                (should
                 (equal (condition-case err
                            (if unified
                                (git-islands-diff-stage-hunk
                                 (car (git-islands-diff-session-hunks s)))
                              (with-current-buffer (git-islands-diff-session-right s)
                                (goto-char (point-min))
                                (insert "more\n"))
                              (git-islands-diff-refresh s))
                          ((error quit) err))
                        (list failure "during redraw"))))
              (let ((h (car (git-islands-diff-session-hunks s))))
                (should h)
                (should-error (git-islands-diff-validate-display s) :type 'user-error)
                (should-error (git-islands-diff-refresh s) :type 'user-error)
                (should-error (git-islands-diff-stage-hunk h) :type 'user-error)
                (should-error (git-islands-diff-revert-hunk h) :type 'user-error))
              (should (equal (git-islands-test-git "show" ":README")
                             (if unified "hello changed" "hello"))))
          (git-islands-diff-quit))
        (let ((fresh (git-islands-diff-show root "README" :left-rev "HEAD")))
          (unwind-protect (git-islands-diff-validate-display fresh)
            (git-islands-diff-quit)))))))

(ert-deftest git-islands-diff-settings-stale-comparison ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "f(a)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "f(b)\n")
    (let* ((s (git-islands-diff-show root "sample" :left-rev "HEAD"))
           (cache (git-islands-diff-session-cache s))
           (blocks (git-islands-diff-session-refinements s)))
      (unwind-protect
          (cl-letf (((symbol-function 'git-islands-diff-compare)
                     (lambda (&rest _)
                       (with-current-buffer (git-islands-diff-session-right s)
                         (insert "another edit\n")) nil)))
            (should-error (git-islands-diff-settings 'ignore) :type 'user-error)
            (should (eq 'exact (git-islands-diff-session-whitespace s)))
            (should (eq cache (git-islands-diff-session-cache s)))
            (should (eq blocks (git-islands-diff-session-refinements s))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-reuses-moved-blocks-and-discards-stale-refresh ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "f(a)\ncontext\ng(x)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "f(b)\ncontext\ng(y)\n")
    (let* ((s (git-islands-diff-show root "sample" :left-rev ""))
           (right (git-islands-diff-session-right s))
           (before (git-islands-diff-session-hunks s))
           (block (gethash (cadr before) (git-islands-diff-session-refinements s)))
           (compare (symbol-function 'git-islands-diff-compare))
           (texts (symbol-function 'git-islands-diff-texts)) calls)
      (unwind-protect
          (with-current-buffer right
            (goto-char 1) (insert "log()\n")
            (let ((timer (git-islands-diff-session-timer s)))
              (insert "more()\n")
              (funcall (timer--function timer))
              (should (eq before (git-islands-diff-session-hunks s))))
            (cl-letf (((symbol-function 'git-islands-diff-texts)
                       (lambda (a b) (prog1 (funcall texts a b)
                                       (with-current-buffer b (insert "again()\n"))))))
              (should-error (git-islands-diff-refresh s) :type 'user-error)
              (should (eq before (git-islands-diff-session-hunks s)))
              (should (timerp (git-islands-diff-session-timer s))))
            (cl-letf (((symbol-function 'git-islands-diff-compare)
                       (lambda (&rest args) (push (cadr args) calls) (apply compare args))))
              (git-islands-diff-refresh s))
            (should (equal calls '("log()\nmore()\nagain()\nf(b)\n")))
            (let ((h (cadr (git-islands-diff-session-hunks s))))
              (should (= (git-islands-hunk-right-start h) 6))
              (should (eq block (gethash h (git-islands-diff-session-refinements s))))
              (should (get-char-property (+ 2 (git-islands-diff-line-position 6))
                                         'git-islands-inline))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-target-retry-and-blank-lines ()
  (git-islands-test-with-repo
    (git-islands-test-write "sample" "one(a)\nkeep\nother\nlast(x)\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "sample" "one(b)\nkeep\n\t\nother\nlast(y)\n")
    (let* ((git-islands-diff-viewer 'unified)
           (compare (symbol-function 'git-islands-diff-compare))
           (s (cl-letf (((symbol-function 'git-islands-diff-compare) #'ignore))
                (git-islands-diff-show root "sample" :left-rev "HEAD")))
           (hunks (git-islands-diff-session-hunks s))
           (last (car (last hunks))) calls)
      (unwind-protect
          (progn
            (should (eq last (car (git-islands-diff-priorities s last))))
            (should (zerop (hash-table-count (git-islands-diff-session-refinements s))))
            (goto-char (git-islands-diff-line-position 6))
            (should (eq last (git-islands-diff-hunk-at)))
            (cl-letf (((symbol-function 'git-islands-diff-compare)
                       (lambda (&rest args) (push (car args) calls) (apply compare args))))
              (git-islands-diff-settings 'refine))
            (should (equal calls '("last(x)\n")))
            (should (gethash last (git-islands-diff-session-refinements s)))
            (let ((blocks (gethash last (git-islands-diff-session-refinements s))))
              (cl-letf (((symbol-function 'git-islands-diff-compare) #'ignore))
                (git-islands-diff-settings 'split))
              (should (eq blocks (gethash last (git-islands-diff-session-refinements s)))))
            (git-islands-diff-settings 'ignore)
            (should (equal (git-islands-diff-starts) '(1 4 6)))
            (git-islands-diff-settings 'ignore-blank)
            (should (equal (git-islands-diff-starts) '(1 6)))
            (goto-char (git-islands-diff-line-position 4))
            (should-not (get-char-property (point) 'face))
            (should (eq (cadr hunks) (git-islands-diff-hunk-at)))
            (git-islands-diff-settings 'exact)
            (should (eq (get-char-property (point) 'face) 'git-islands-diff-added)))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-display-blocks ()
  ;; GoLand 2026.1.3, DEFAULT.  Each block starts with its bounds, followed
  ;; by its raw inner changes in the same hunk-relative coordinate system.
  (pcase-dolist
      (`(,old ,new . ,expected)
       '(("call(a)\nfoo(x)\n" "call(b)\nfoo(y)\n"
          ((0 8 0 8) (5 6 5 6)) ((8 15 8 15) (12 13 12 13)))
         ("\treturn err\n" "\tlog(err)\n\treturn nil\n"
          ((0 12 0 10) (1 8 1 5) (11 11 8 9)) ((12 12 10 22) (12 12 10 22)))
         ("  remove()\nwork()\n" "  work()\nnext()\n"
          ((0 11 0 0) (0 11 0 0)) ((11 18 0 9) (11 11 0 2))
          ((18 18 9 16) (18 18 9 16)))
         ("prepare()\n\nrun()\nfinish()" "    prepare()\n    run()\n\n    finish()"
          ((0 25 0 37) (0 0 0 4) (10 11 14 18) (16 16 23 24) (17 17 25 29)))
         ("read(x)" "read(y)\nlog(x)" ((0 7 0 14) (5 5 5 12)))
         ("a\n🌍好" "a\n}\n}\nlog(err)\n🌍好\nb\n\n中文正常\n"
          ((0 2 0 2)) ((2 2 2 15) (2 2 2 15)) ((2 4 15 26) (4 4 17 26)))))
    (let (actual)
      (dolist (block (git-islands-diff-blocks old new nil))
        (push (mapcar (lambda (pair)
                        (list (caar pair) (cdar pair) (caadr pair) (cdadr pair)))
                      (cons (list (git-islands-diff-block-left block)
                                  (git-islands-diff-block-right block))
                            (git-islands-diff-block-spans block)))
              actual))
      (should (equal (nreverse actual) expected)))))

(ert-deftest git-islands-diff-suppress-only-redundant-inline-color ()
  (pcase-dolist (`(,old ,new ,inline)
                 '(("foo" "bar" nil) ("a-b" "a-c\n" nil)
                   ("two\n" "TWO\n" t) (" " "\t" t)))
    (let ((blocks (git-islands-diff-blocks old new t)))
      (should (git-islands-diff-block-spans (car blocks)))
      (with-temp-buffer
        (insert old)
        (git-islands-diff-paint-blocks (current-buffer) (cons 1 (point-max)) blocks t)
        (should (eq inline (get-char-property 1 'git-islands-inline)))))))

(ert-deftest git-islands-diff-block-unified-eof ()
  (with-temp-buffer
    ;; The unified display adds a newline after the final "baz".
    (insert "foo(x)\nbar(x)\nbaz\n")
    (git-islands-diff-refine (current-buffer) '(1 . 8) (current-buffer) '(8 . 19)
                             (git-islands-diff-blocks "foo(x)\n" "bar(x)\nbaz" nil))
    (should (eq (get-char-property 18 'face) 'git-islands-diff-added))
    (should-not (get-char-property 15 'git-islands-inline))
    (should-not (seq-some (lambda (o) (and (overlay-get o 'git-islands-inline)
                                           (= (overlay-start o) (overlay-end o))))
                          (overlays-in 1 (point-max))))))

(ert-deftest git-islands-diff-blocks-share-one-git-hunk ()
  (git-islands-test-with-repo
    (git-islands-test-write "example" "lead\n  remove()\nwork()\nend\n")
    (git-islands-test-git "add" "example")
    (git-islands-test-git "commit" "-qm" "base")
    (git-islands-test-write "example" "lead\n  work()\nnext()\nend\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "example" :left-rev "HEAD"))
           (h (car (git-islands-diff-session-hunks s))))
      (unwind-protect
          (progn
            (should (length= (git-islands-diff-session-hunks s) 1))
            (should (length= (gethash h (git-islands-diff-session-refinements s)) 3))
            (with-current-buffer (git-islands-diff-session-left s)
              (should (eq (get-char-property 6 'face) 'git-islands-diff-deleted)))
            (with-current-buffer (git-islands-diff-session-right s)
              (should (eq (get-char-property 6 'face) 'git-islands-diff-inserted-word))
              (should (eq (get-char-property 15 'face) 'git-islands-diff-added)))
            (with-current-buffer (git-islands-diff-session-unified s)
              (dolist (line '(1 6 2 3 4 5))
                (goto-char (git-islands-diff-line-position line))
                (should (eq (git-islands-diff-hunk-at) (and (<= 2 line 5) h))))
              ;; Stage from the last display block.  The entire change belongs
              ;; in the index, including the deletion and the indentation.
              (git-islands-diff-stage-hunk)
              (should (equal (git-islands-diff-bytes root 0 "show" ":example")
                             "lead\n  work()\nnext()\nend\n"))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-word-budget ()
  (let ((git-islands-diff-refine-deadline 0))
    (should-not (git-islands-diff-spans "old" "new" nil))
    (should-not (git-islands-diff-blocks "old" "new" nil)))
  (should-not (git-islands-diff-spans (make-string 400 ?\n) "x" nil))
  (should-not (git-islands-diff-spans (make-string 5000 ?好) "x" nil))
  (should-not (git-islands-diff-spans (make-string 5000 ?.) "x" nil))
  (let ((git-islands-word--span-limit 1))
    ;; Even if the first span is ready, never return partial highlights.
    (should-not (git-islands-diff-spans "old.call(x)" "new.call(y)" nil))
    (should-not (git-islands-diff-blocks "call(a)\nfoo(x)\n" "call(b)\nfoo(y)\n" nil)))
  ;; Many plausible matches, with an edit distance beyond the work limit.
  (dolist (pair '((?好 ?了) (?+ ?.)))
    (let ((a (make-string 500 (car pair))) (b (make-string 500 (cadr pair))))
      (should-not (git-islands-diff-spans (concat a b) (concat b a) nil)))))

(ert-deftest git-islands-diff-promoted-line-clears-empty-marker ()
  (with-temp-buffer
    (insert "new\nkeep\n")
    (let ((bar (git-islands-diff-inline-mark 1 '(0 . 0) 'git-islands-diff-removed-word))
          (other (git-islands-diff-inline-mark 1 '(0 . 0) 'git-islands-diff-removed-word))
          (body (git-islands-diff-inline-mark 1 '(0 . 3) 'git-islands-diff-inserted-word))
          (next (git-islands-diff-inline-mark 1 '(4 . 4) 'git-islands-diff-removed-word)))
      (git-islands-diff-whole-lines 1 5 'git-islands-diff-added 1 (list bar body))
      (should-not (overlay-buffer bar))
      (should-not (overlay-buffer body))
      (should (overlay-buffer other))
      (should (overlay-buffer next))
      (should (eq (get-char-property 1 'face) 'git-islands-diff-added)))))

(ert-deftest git-islands-diff-reuses-original-blocks ()
  (git-islands-test-with-repo
    (git-islands-test-write "code.el" "a-b var")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Original")
    (git-islands-test-write "code.el" "a-c var\n")
    (let ((git-islands-diff-viewer 'unified)
          (compute (symbol-function 'git-islands-diff-blocks)) calls)
      (cl-letf (((symbol-function 'git-islands-diff-blocks)
                 (lambda (old new hyphen)
                   (push (list old new) calls)
                   (funcall compute old new hyphen))))
        (unwind-protect
            (let* ((s (git-islands-diff-show root "code.el" :left-rev "HEAD"))
                   (buffer (git-islands-diff-session-unified s)))
              (git-islands-diff-unified-render s)
              (should (equal calls '(("a-b var" "a-c var\n"))))
              (with-current-buffer buffer
                (should (equal (buffer-string) "a-b var\na-c var\n"))
                (should (eq (get-char-property 1 'face) 'git-islands-diff-word))))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-language-call-anchors ()
  (let ((old "read(x)") (new "read(y)\nlog(x)"))
    (should (equal (git-islands-diff-compare old new nil 'preview 'exact 'call)
                   '(((5 . 6) (5 . 6) git-islands-diff-word)
                     ((7 . 7) (7 . 14) git-islands-diff-inserted-word))))
    (should (equal (git-islands-diff-compare new old nil 'preview 'exact 'call)
                   '(((5 . 6) (5 . 6) git-islands-diff-word)
                     ((7 . 14) (7 . 7) git-islands-diff-removed-word))))
    (should (equal (git-islands-diff-compare old new nil 'preview 'exact)
                   (git-islands-diff-spans old new nil)))
    (let ((blocks (git-islands-diff-compare (concat old "\n") (concat new "\n")
                                            nil 'words 'exact 'call)))
      (should (equal (mapcar #'git-islands-diff-block-left-lines blocks) '(1 0)))
      (should (equal (git-islands-diff-block-spans (car blocks))
                     '(((5 . 6) (5 . 6) git-islands-diff-word))))))
  (should (eq (git-islands-diff-language "api.go") 'call))
  (should (eq (git-islands-diff-language "core.el") 'lisp))
  (should (equal (git-islands-diff-call-name "(read-file arg)" 'lisp) "read-file"))
  (should (equal (git-islands-diff-call-name "return svc.get(x);" 'call) "svc.get"))
  (should-not (git-islands-diff-call-name "return svc.get(" 'call))
  (should-not (git-islands-diff-call-name "if (ready)" 'call))
  (dolist (pair '(("read(x)" "read(y)\nread(x2)")
                  ("read(x)\nlog(y)" "log(x)\nread(y)")
                  ("fmt.Errorf(x, arg)" "fmt.Errorf(y,\n arg)")))
    (should (equal (git-islands-diff-compare (car pair) (cadr pair) nil 'preview 'exact 'call)
                   (git-islands-diff-spans (car pair) (cadr pair) nil)))))

(ert-deftest git-islands-diff-folds-remember-base-runs ()
  (git-islands-test-with-repo
    (let ((context (mapconcat (lambda (n) (format "context %d\n" n)) (number-sequence 1 25) ""))
          (git-islands-diff-viewer 'unified)
          (git-islands-diff-context-lines 3))
      (git-islands-test-write "example" (concat context "old\n" context "old2\n" context))
      (git-islands-test-git "add" "example")
      (git-islands-test-git "commit" "-qm" "base")
      (git-islands-test-write "example" (concat context "new\n" context "new2\n" context))
      (let* ((s (git-islands-diff-show root "example" :left-rev "HEAD"))
             (right (git-islands-diff-session-right s))
             (text (buffer-string))
             (tick (buffer-chars-modified-tick)))
        (unwind-protect
            (progn
              (should (length= git-islands-diff--folds 3))
              (dolist (o git-islands-diff--folds)
                (should (string-match-p "19 unchanged lines" (overlay-get o 'before-string)))
                (should (invisible-p (overlay-start o))))
              (should (equal (git-islands-diff-starts) '(26 53)))
              (goto-char (git-islands-diff-line-position 31))
              (call-interactively (key-binding (kbd "TAB")))
              (should-not (invisible-p (point)))
              (git-islands-diff-settings 'lines)
              (should-not (invisible-p (git-islands-diff-line-position 31)))
              (should (invisible-p (git-islands-diff-line-position 4)))
              (should (= tick (buffer-chars-modified-tick)))
              (should (equal (buffer-string) text))
              (goto-char (git-islands-diff-line-position 26))
              (git-islands-diff-toggle-viewer)
              (should-not git-islands-diff--folds)
              (should-not (invisible-p (git-islands-diff-line-position 4)))
              (with-current-buffer right
                (goto-char (git-islands-diff-line-position 26))
                (insert "extra\n"))
              (git-islands-diff-refresh s)
              (git-islands-diff-toggle-viewer)
              (should-not (invisible-p (git-islands-diff-line-position 32)))
              (should (invisible-p (git-islands-diff-line-position 4)))
              (let ((first (car (last git-islands-diff--folds))))
                (funcall (overlay-get first 'isearch-open-invisible) first)
                (should-not (invisible-p (overlay-start first))))
              (git-islands-diff-expand-all)
              (should-not (seq-some (lambda (o) (overlay-get o 'invisible)) git-islands-diff--folds))
              (git-islands-diff-collapse-all)
              (should (seq-every-p (lambda (o) (overlay-get o 'invisible)) git-islands-diff--folds))
              (goto-char (git-islands-diff-line-position 26))
              (git-islands-diff-stage-hunk)
              (should (equal (git-islands-diff-bytes root 0 "show" ":example")
                             (concat context "extra\nnew\n" context "old2\n" context))))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-wheel-crosses-wrap-without-reversing ()
  (skip-unless (display-graphic-p))
  (require 'pixel-scroll)
  (let ((precision (bound-and-true-p pixel-scroll-precision-mode))
        (frame (make-frame '((width . 120) (height . 42))))
        (left (generate-new-buffer " *diff wraps left*"))
        (right (generate-new-buffer " *diff wraps right*")))
    (unwind-protect
        (with-selected-frame frame
          (unless precision (pixel-scroll-precision-mode 1))
          (redisplay t)
          (let* ((a (selected-window)) (b (split-window-right))
                 (pixel-scroll-precision-interpolate-mice nil)
                 (session (git-islands-diff-session-create
                           :left left :right right :windows (list a b)))
                 (height (window-default-line-height b))
                 (row (+ 3 (/ (window-body-height b t) 3 height)))
                 last-y other-y)
            (cl-loop for buffer in (list left right) for window in (list a b) do
                     (set-window-buffer window buffer)
                     (with-current-buffer buffer
                       (setq-local truncate-lines nil truncate-partial-width-windows nil)
                       (dotimes (i 80)
                         (cond ((and (= i row) (eq buffer right))
                                (insert (make-string (* 4 (window-body-width b)) ?x) "\n"))
                               ((and (= i (+ row 2)) (eq buffer right))
                                (insert (propertize "tall\n" 'line-height (list 1 (* 2 height)))))
                               (t (insert (format "common %d\n" i)))))
                       (setq-local git-islands-diff-current session)
                       (set-window-point window 1)
                       (set-window-start window 1)))
            (setf (git-islands-diff-session-hunks session) (git-islands-diff-texts left right))
            (select-window b)
            (redisplay t)
            ;; The panes advance proportionally over the wrap and tall row.
            ;; Require exact alignment once the first following common row
            ;; reaches the visual anchor, regardless of the frame height.
            (let ((depth (/ (window-body-height b t) 3)) (steps 0) crossed)
              (while (and (< steps 48) (or (null other-y) (> other-y depth)))
                (cl-incf steps)
                (execute-kbd-macro
                 (vector (list 'wheel-down (posn-at-x-y 40 40 b) 1 nil
                               (cons 0.0 (- (/ height 2.0))))))
                (redisplay t)
                (let ((ys (cl-loop for w in (list a b) collect
                                   (with-current-buffer (window-buffer w)
                                     (cadr (pos-visible-in-window-p
                                            (git-islands-diff-line-position (+ row 4)) w t))))))
                  (should (cl-every #'numberp ys))
                  (when last-y (should (<= (car ys) last-y)))
                  (when other-y (should (< (cadr ys) other-y)))
                  (setq last-y (car ys) other-y (cadr ys))
                  ;; The right row is twice as tall. Its remaining distance
                  ;; below the anchor must be halved on the left.
                  (when (< 0 (- other-y depth) (* 2 height))
                    (setq crossed t)
                    (should (<= (abs (- (* 2 (- last-y depth)) (- other-y depth))) 1)))))
              (should crossed)
              (should (<= other-y depth))
              (should (= last-y other-y)))))
      (unless precision (pixel-scroll-precision-mode -1))
      (delete-frame frame)
      (kill-buffer left)
      (kill-buffer right))))

(ert-deftest git-islands-diff-wheel-keeps-facing-rows-aligned ()
  (skip-unless (display-graphic-p))
  (require 'pixel-scroll)
  (let ((precision (bound-and-true-p pixel-scroll-precision-mode))
        (frame (make-frame '((width . 100) (height . 38))))
        (left (generate-new-buffer " *diff scroll left*"))
        (right (generate-new-buffer " *diff scroll right*")))
    (unwind-protect
        (with-selected-frame frame
          (unless precision (pixel-scroll-precision-mode 1))
          (let* ((a (selected-window))
                 (pixel-scroll-precision-interpolate-mice nil)
                 (b (split-window-right))
                 (session (git-islands-diff-session-create
                           :left left :right right :windows (list a b))))
            (cl-loop for buffer in (list left right) for window in (list a b) do
                     (set-window-buffer window buffer)
                     (with-current-buffer buffer
                       (dotimes (i 55)
                         (when (and (= i 8) (eq buffer right))
                           (insert (propertize "one\ntwo\nthree\nfour\nfive\nsix\n"
                                               'line-height '(1 36))))
                         (insert (format "Common line %d\n" i)))
                       (setq-local git-islands-diff-current session)
                       (set-window-point window 1)
                       (set-window-start window 1)))
            (setf (git-islands-diff-session-hunks session)
                  (git-islands-diff-texts left right))
            (with-current-buffer left (git-islands-diff-fill 9 6 nil nil 9))
            (git-islands-diff-size-fillers session)
            (redisplay t)
            ;; A pane can already have a partial-line offset when it joins.
            (set-window-vscroll b 6 t)
            (let (previous-y)
              (cl-loop for delta in '(-65 -70 -84 45 51 -72 37 24)
                     for i from 0
                     for driver = (if (zerop (% i 2)) a b) do
                     (select-window driver)
                     (execute-kbd-macro
                      (vector (list (if (< delta 0) 'wheel-down 'wheel-up)
                                    (posn-at-x-y 40 40 driver) 1 nil
                                    (cons 0.0 (float delta)))))
                     (redisplay t)
                     ;; These independently known buffer lines have identical text.
                     (let ((ys (cl-loop for window in (list a b)
                                        for line in '(17 23) collect
                                        (with-current-buffer (window-buffer window)
                                          (cadr (pos-visible-in-window-p
                                                 (git-islands-diff-line-position line)
                                                 window t))))))
                       (should (cl-every #'numberp ys))
                       (should (= (car ys) (cadr ys)))
                       (when previous-y
                         (should (= (- (car ys) previous-y) delta)))
                       (setq previous-y (car ys))
                       (should (> (window-start a) 1)))))))
      (unless precision (pixel-scroll-precision-mode -1))
      (delete-frame frame)
      (kill-buffer left)
      (kill-buffer right))))

(ert-deftest git-islands-diff-compares-buffers ()
  (with-temp-buffer
    (insert "a\nb\nc\nd\n")
    (let ((left (current-buffer)))
      (with-temp-buffer
        (insert "a\nB\nc\nd\ne\n")
        (let ((hunks (git-islands-diff-texts left (current-buffer))))
          (should (= (length hunks) 2))
          (should (equal (mapcar #'git-islands-hunk-kind hunks) '(modified added))))))))

(ert-deftest git-islands-diff-owner-frame-survives-foreign-kill ()
  (skip-unless (display-graphic-p))
  (git-islands-test-with-repo
    (let ((other (make-frame '((width . 100) (height . 38))))
          (owner (selected-frame))
          (a (git-islands-diff-show root "README" :left-rev "HEAD")))
      (unwind-protect
          (with-selected-frame other
            (should-error (git-islands-diff-show root "README" :left-rev "HEAD")
                          :type 'user-error)
            (let ((b (git-islands-diff-show root "src/a/b/deep.el" :left-rev "HEAD")))
              (kill-buffer (git-islands-diff-session-left a))
              (should (eq other (selected-frame)))
              (should-not (frame-parameter owner 'git-islands-diff))
              (should (eq b (frame-parameter other 'git-islands-diff)))
              (delete-frame other)
              (should-not (buffer-live-p (git-islands-diff-session-left b)))
              (should-not (buffer-local-value 'git-islands-diff-mode
                                              (git-islands-diff-session-right b)))))
        (when (frame-live-p other) (delete-frame other))
        (git-islands-diff-quit owner)))))

(ert-deftest git-islands-diff-rejects-clean-filters ()
  (git-islands-test-with-repo
    (dolist (attr '("filter=custom" "ident" "working-tree-encoding=UTF-16"))
      (git-islands-test-write ".gitattributes" (concat "README " attr "\n"))
      (should-error (git-islands-diff-apply-index root "README"
                                                (git-islands-diff-index root "README" 'utf-8)
                                                "replacement")
                    :type 'user-error))
    (should (equal (git-islands-string root "show" ":README") "hello\n"))))

(ert-deftest git-islands-diff-unified-retains-prefix-and-marks-eof ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "one\ntwo\nthree")
    (git-islands-test-git "commit" "-am" "base")
    (git-islands-test-write "README" "one\nTWO\nthree\n")
    (let* ((git-islands-diff-viewer 'unified)
           (session (git-islands-diff-show root "README" :left-rev "HEAD"))
           (right (git-islands-diff-session-right session))
           (view (git-islands-diff-session-unified session)))
      (unwind-protect
          (with-current-buffer view
            (should (equal (buffer-string) "one\ntwo\nthree\nTWO\nthree\n"))
            (should (seq-some (lambda (o) (equal (overlay-get o 'after-string) "  ∅"))
                              (overlays-in (point-min) (point-max))))
            (let ((mark (copy-marker 3)))
              (with-current-buffer right
                (goto-char (point-max)) (insert "four\n"))
              (git-islands-diff-refresh session)
              (should (= (marker-position mark) 3))
              (should (equal (buffer-string) "one\ntwo\nthree\nTWO\nthree\nfour\n"))
              (let ((width left-margin-width))
                (with-current-buffer right
                  (goto-char (point-max)) (insert (make-string 10 ?\n)))
                (git-islands-diff-refresh session)
                (should (= git-islands-diff--unified-digits 1))
                (should (= width left-margin-width)))
              (with-current-buffer right
                (erase-buffer) (insert "one\ntwo\n"))
              (git-islands-diff-refresh session)
              (should (equal (buffer-string) "one\ntwo\nthree\n"))
              (should (= (marker-position mark) 3))))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-quit-restores-current-buffer-despite-hook-errors ()
  (git-islands-test-with-repo
    ;; ERT runs the test inside an undisplayed buffer.  Start like a
    ;; user opening a comparison from the selected editor window.
    (set-buffer (window-buffer))
    (let* ((editor (window-buffer))
           (s (git-islands-diff-show root "README" :left-rev "HEAD"))
           (right (git-islands-diff-session-right s))
           (git-islands-diff-mode-hook (list (lambda () (error "Host cleanup failed")))))
      (git-islands-diff-quit)
      (should (eq (window-buffer) editor))
      (should (eq (current-buffer) editor))
      (should-not (frame-parameter nil 'git-islands-diff))
      (should-not (buffer-live-p (git-islands-diff-session-left s)))
      (should-not (buffer-local-value 'git-islands-diff-mode right))
      (should-not (buffer-local-value 'git-islands-diff-current right)))))

(ert-deftest git-islands-diff-failed-setup-releases-editor ()
  (git-islands-test-with-repo
    (let ((file (find-file-noselect "README"))
          (before (current-window-configuration)))
      (with-current-buffer file (narrow-to-region 2 4))
      (let ((git-islands-diff-mode-hook
             (list (lambda () (when git-islands-diff-mode (error "Mode setup failed"))))))
        (should-error (git-islands-diff-show root "README" :left-rev "HEAD"))
        (should (equal "el" (with-current-buffer file (buffer-string)))))
      (cl-letf (((symbol-function 'git-islands-diff-layout)
                 (lambda (&rest _) (error "Layout failed"))))
        (should-error (git-islands-diff-show root "README" :left-rev "HEAD")))
      (should-not (frame-parameter nil 'git-islands-diff))
      (should-not (buffer-local-value 'git-islands-diff-current file))
      (should-not (buffer-local-value 'git-islands-diff-mode file))
      (should (compare-window-configurations before (current-window-configuration))))))

(ert-deftest git-islands-diff-empty-index-roundtrip ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "")
    (git-islands-test-git "add" "README")
    (dolist (text '("data" ""))
      (git-islands-diff-apply-index root "README" (git-islands-diff-index root "README" 'utf-8)
                                    text)
      (should (equal text (git-islands-string root "show" ":README"))))))

(ert-deftest git-islands-diff-rejects-racing-index-write ()
  (git-islands-test-with-repo
    (let ((entry (git-islands-diff-index root "README" 'utf-8))
          (read (symbol-function 'git-islands-diff-bytes))
          raced)
      ;; Simulate a second writer *after* the last check but before Git
      ;; takes its lock.  A textual patch could still match the first line.
      (cl-letf (((symbol-function 'git-islands-diff-bytes)
                 (lambda (dir status &rest args)
                   (when (equal (car args) "apply")
                     (setq raced t)
                     (git-islands-test-write "README" "hello\nconcurrent\n")
                     (git-islands-test-git "add" "README"))
                   (apply read dir status args))))
        (should-error (git-islands-diff-apply-index root "README" entry "new\n")
                      :type 'user-error))
      (should raced)
      (should (equal (git-islands-string root "show" ":README") "hello\nconcurrent\n")))))

(ert-deftest git-islands-diff-index-encoding-and-mode ()
  (git-islands-test-with-repo
    (dolist (codec '(utf-8-dos chinese-gbk-unix))
      (let ((old (encode-coding-string "原文\n" codec))
            (new (encode-coding-string "修改\n第二行" codec)))
        (git-islands-diff-write-bytes (expand-file-name "README" root) old)
        (git-islands-test-git "add" "README")
        (git-islands-test-git "update-index" "--chmod=+x" "README")
        (git-islands-diff-apply-index root "README" (git-islands-diff-index root "README" codec)
                                      "修改\n第二行")
        (let ((changed (git-islands-diff-index root "README" codec)))
          (should (equal (git-islands-index-entry-bytes changed) new))
          (should (equal (git-islands-index-entry-mode changed) "100755")))))
    (should-error (git-islands-diff-decode "A\r\nB\n" 'utf-8) :type 'user-error)
    (should-error (git-islands-diff-decode "A\0B" 'utf-8) :type 'user-error)))

(ert-deftest git-islands-diff-review-independent-hunks ()
  (git-islands-test-with-repo
    (git-islands-test-write "config" "[diff]\ninterHunkContext = 2\n")
    (setenv "GIT_CONFIG_GLOBAL" (expand-file-name "config"))
    (git-islands-test-write "README" "a\nb\nc\nd\n")
    (git-islands-test-git "commit" "-am" "base")
    (git-islands-test-write "README" "A\nb\nC\nd\n")
    (let* ((s (git-islands-diff-show root "README" :left-rev "HEAD"))
           (hunks (git-islands-diff-session-hunks s)))
      (unwind-protect
          (with-current-buffer (git-islands-diff-session-right s)
            (should (equal (mapcar #'git-islands-hunk-left-start hunks) '(1 3)))
            (git-islands-diff-stage-hunk (car hunks))
            (should (equal (git-islands-string root "show" ":README") "A\nb\nc\nd\n")))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-colon-index-path ()
  (git-islands-test-with-repo
    (git-islands-test-write "2:foo" "stage zero\n")
    (git-islands-test-git "add" "--" "2:foo")
    (should (equal (git-islands-diff-blob root "" "2:foo") "stage zero\n"))))

(ert-deftest git-islands-diff-commands-outside-comparison ()
  (with-temp-buffer
    (dolist (command '(git-islands-diff-next git-islands-diff-previous-file
                       git-islands-diff-stage-hunk git-islands-diff-revert-hunk
                       git-islands-diff-magit git-islands-diff-toggle-viewer))
      (should-error (funcall command) :type 'user-error))))

(ert-deftest git-islands-diff-review-linked-root ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "new\n")
    (let ((link (concat (directory-file-name root) "-alias"))
          (find-file-visit-truename t))
      (make-symbolic-link root link)
      (unwind-protect
          (let ((s (git-islands-diff-show (file-name-as-directory link) "README" :left-rev "HEAD")))
            (with-current-buffer (git-islands-diff-session-right s)
              (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
              (should (equal (git-islands-string root "show" ":README") "new\n"))
              (let ((buffer-file-name (expand-file-name "renamed" root)))
                (should-error (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
                              :type 'user-error))
              (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
              (should (equal (buffer-string) "hello\n"))))
        (git-islands-diff-quit)
        (delete-file link)))))

(ert-deftest git-islands-diff-review-narrow-window ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "README" :left-rev "HEAD"))
           (buffer (git-islands-diff-session-unified s)))
      (unwind-protect
          (with-current-buffer buffer
            (let ((window-min-width (window-total-width)))
              (should-error (git-islands-diff-toggle-viewer) :type 'user-error))
            (should (eq (window-buffer) buffer))
            (should (eq git-islands-diff-viewer 'unified))
            (should (eq (git-islands-diff-session-unified s) buffer))
            (git-islands-diff-toggle-viewer)
            (should (eq git-islands-diff-viewer 'side-by-side)))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-review-first-line-ending ()
  (git-islands-test-with-repo
    (dolist (old '("" "one"))
      (git-islands-test-write "README" old)
      (git-islands-test-git "add" "README")
      (let ((entry (git-islands-diff-index root "README" 'undecided-dos)))
        (git-islands-diff-apply-index root "README" entry "one\ntwo\n")
        (should (equal (git-islands-diff-bytes root 0 "show" ":README") "one\r\ntwo\r\n"))))))

(ert-deftest git-islands-diff-review-no-index ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-git "rm" "--cached" "README")
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD")))
      (unwind-protect
          (with-current-buffer (git-islands-diff-session-right s)
            (should-not (git-islands-diff-session-index s))
            (should-error (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
                          :type 'user-error)
            (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
            (should (equal (buffer-string) "hello\n")))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-review-display-encoding ()
  (git-islands-test-with-repo
    (git-islands-diff-write-bytes (expand-file-name "README") "first\r\nsecond\n")
    (git-islands-test-git "commit" "-am" "mixed")
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD^" :right-rev "HEAD")))
      (unwind-protect
          (should (equal (with-current-buffer (git-islands-diff-session-right s) (buffer-string))
                         "first\nsecond\n"))
        (git-islands-diff-quit)))
    (git-islands-test-write "README" "plain\n")
    (git-islands-test-git "commit" "-am" "plain")
    (git-islands-diff-write-bytes (expand-file-name "README") (encode-coding-string "changed\n" 'utf-8-with-signature-unix))
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD")))
      (unwind-protect
          (with-current-buffer (git-islands-diff-session-right s)
            (should (equal (with-current-buffer (git-islands-diff-session-left s) (buffer-string))
                           "plain\n"))
            (should-error (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
                          :type 'user-error)
            (should-error (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
                          :type 'user-error))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-review-adjacent-deletion ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "a\nb\nc\n")
    (git-islands-test-git "commit" "-am" "base")
    (git-islands-test-write "README" "a\nB\nc\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-write "README" "a\nB\n")
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD")))
      (unwind-protect
          (should-not (git-islands-diff-session-staged s))
        (git-islands-diff-quit)))))

(ert-deftest git-islands-diff-partial-index-never-replaces-neighbours ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "one\ntwo\nthree\nfour\n")
    (git-islands-test-git "commit" "-am" "base")
    (git-islands-test-write "README" "ONE\ntwo\nthree\nfour\n")
    (git-islands-test-git "add" "README")
    (git-islands-test-write "README" "changed\ntwo\nthree\nFOUR\n")
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD")))
      (with-current-buffer (git-islands-diff-session-right s)
        (unwind-protect
            (progn
              (should-error (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
                            :type 'user-error)
              (git-islands-diff-stage-hunk (cadr (git-islands-diff-session-hunks s)))
              (should (equal (git-islands-string root "show" ":README") "ONE\ntwo\nthree\nFOUR\n"))
              (git-islands-test-git "commit" "--allow-empty" "-m" "move HEAD")
              (should-error (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
                            :type 'user-error))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-restores-narrowing-and-side-windows ()
  (git-islands-test-with-repo
    (save-window-excursion
      (git-islands-test-write "README" "first\nsecond\n")
      (let ((file (find-file-noselect "README"))
            (side (display-buffer-in-side-window (get-buffer-create " *islands-test-side*")
                                                '((side . bottom)))))
        (unwind-protect
            (progn
              (with-current-buffer file (narrow-to-region 7 14))
              (let ((s (git-islands-diff-show root "README" :left-rev "HEAD")))
                (should (window-live-p side))
                (should-not (with-current-buffer file (buffer-narrowed-p)))
                (with-current-buffer file
                  (narrow-to-region 1 7)
                  (should-error (git-islands-diff-refresh s) :type 'user-error)
                  (should-error (git-islands-diff-revert-hunk
                                 (car (git-islands-diff-session-hunks s))) :type 'user-error))
                (kill-buffer (git-islands-diff-session-left s))
                (should-not (frame-parameter nil 'git-islands-diff))
                (should (equal (with-current-buffer file (buffer-string)) "second\n"))
                (git-islands-diff-close s)))
          (git-islands-diff-quit)
          (kill-buffer " *islands-test-side*"))))))

(ert-deftest git-islands-diff-history-is-never-editable-through-actions ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-git "commit" "-am" "new")
    (let ((s (git-islands-diff-show root "README" :left-rev "HEAD^" :right-rev "HEAD")))
      (with-current-buffer (git-islands-diff-session-right s)
        (unwind-protect
            (progn
              (setq buffer-read-only nil)
              (insert "unlock")
              (should-not (git-islands-diff-session-timer s))
              (should-error (git-islands-diff-revert-hunk (car (git-islands-diff-session-hunks s)))
                            :type 'user-error)
              (should-error (git-islands-diff-refresh s) :type 'user-error))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-map-coexists-with-local-overrides ()
  (with-temp-buffer
    (let ((entry (cons 'other-mode (make-sparse-keymap))))
      (setq-local minor-mode-overriding-map-alist (list entry))
      (setq buffer-read-only t)
      (git-islands-diff-mode 1)
      (should (memq entry minor-mode-overriding-map-alist))
      (git-islands-diff-mode -1)
      (should (equal minor-mode-overriding-map-alist (list entry))))))

(ert-deftest git-islands-diff-refresh-does-not-write-layout ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "world\n")
    (let* ((git-islands-diff-viewer 'unified)
           (s (git-islands-diff-show root "README" :left-rev "HEAD"))
           (buf (git-islands-diff-session-unified s))
           (tick (buffer-chars-modified-tick buf)))
      (unwind-protect
          (cl-letf (((symbol-function 'set-window-margins)
                     (lambda (&rest _) (ert-fail "resized during refresh"))))
            (git-islands-diff-refresh s)
            (should (= tick (buffer-chars-modified-tick buf)))
            (with-current-buffer (git-islands-diff-session-right s)
              (goto-char (point-max)) (insert "line\n"))
            (git-islands-diff-refresh s)
            (should (string-match-p "line" (with-current-buffer buf (buffer-string)))))
        (with-current-buffer buf (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-refuses-old-actions ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (let* ((s (git-islands-diff-show root "README" :left-rev "HEAD"))
           (h (car (git-islands-diff-session-hunks s))))
      (with-current-buffer (git-islands-diff-session-right s)
        (unwind-protect
            (progn
              (goto-char 1) (insert "new\n")
              (should-error (git-islands-diff-revert-hunk h) :type 'user-error)
              (should-error (git-islands-diff-stage-hunk h) :type 'user-error)
              (git-islands-diff-refresh s)
              (should-error (git-islands-diff-revert-hunk h) :type 'user-error)
              (should (equal (buffer-string) "new\nchanged\n")))
          (git-islands-diff-quit))))))

(ert-deftest git-islands-diff-stages-exact-bytes ()
  (git-islands-test-with-repo
    (let ((path "src/中文 \"file\".txt"))
      (git-islands-test-write path "start\n")
      (git-islands-test-git "add" path)
      (git-islands-test-git "commit" "-qm" "base")
      (git-islands-test-write path "start\nadded")
      (let ((s (git-islands-diff-show root path :left-rev "HEAD")))
        (with-current-buffer (git-islands-diff-session-right s)
          (unwind-protect
              (progn
                (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
                (should (equal (git-islands-string root "show" (concat ":" path)) "start\nadded"))
                (git-islands-diff-stage-hunk (car (git-islands-diff-session-hunks s)))
                (should (equal (git-islands-string root "show" (concat ":" path)) "start\n")))
            (git-islands-diff-quit)))))))

(ert-deftest git-islands-diff-rejects-missing-revision ()
  (git-islands-test-with-repo
    (should-error (git-islands-diff-show root "README" :left-rev "missing") :type 'user-error)
    (should-not (frame-parameter nil 'git-islands-diff))))

(ert-deftest git-islands-diff-shows-reverts-and-stages ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "hello\n")
    (git-islands-test-write "code.el" "one\ntwo\nthree\nfour\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Code")
    (git-islands-test-write "code.el" "one\nTWO\nthree\nfour\nfive\nsix\n")
    (delete-other-windows)
    (let* ((before (length (window-list)))
           (session (git-islands-diff-show root "code.el" :left-rev "HEAD" :left-label "HEAD"))
           (left (git-islands-diff-session-left session))
           (right (git-islands-diff-session-right session)))
      (should (= (length (window-list)) (1+ before)))
      ;; Scrolling one side scrolls the other to the facing line.  Batch
      ;; frames do not redisplay, so call the scroll hook directly.
      (let ((left-window (car (git-islands-diff-session-windows session)))
            (right-window (cadr (git-islands-diff-session-windows session))))
        (with-current-buffer right
          (git-islands-diff-scrolled right-window (git-islands-diff-line-position 6)))
        (with-current-buffer left
          (if (display-graphic-p)
              (progn
                (should (= (line-number-at-pos (window-start left-window)) 4))
                (should (> (window-vscroll left-window t) 0)))
            (should (= (line-number-at-pos (window-start left-window)) 5)))
          ;; A delayed notification from the shorter side cannot map a
          ;; filler back to the exact source row.  Leave the driver alone.
          (let ((start (window-start right-window))
                (point (window-point right-window)))
            (git-islands-diff-scrolled left-window (window-start left-window))
            (should (= start (window-start right-window)))
            (should (= point (window-point right-window)))))
        (with-current-buffer right
          (git-islands-diff-scrolled right-window (git-islands-diff-line-position 2)))
        (with-current-buffer left
          (should (= (line-number-at-pos (window-start left-window)) 2))))
      (should (equal (buffer-file-name right) (expand-file-name "code.el" root)))
      (should (= (length (git-islands-diff-session-hunks session)) 2))
      (with-current-buffer left
        (should display-line-numbers)
        (should buffer-read-only)
        (should (equal (buffer-string) "one\ntwo\nthree\nfour\n"))
        ;; Two filler lines face the right side's two new lines.
        (should (seq-some (lambda (overlay)
                            (equal (substring-no-properties
                                    (or (overlay-get overlay 'display) ""))
                                   " \n\n\n"))
                          (overlays-in (point-min) (point-max))))
        (should (eq (key-binding (kbd "q")) #'git-islands-diff-quit)))
      (with-current-buffer right
        (should display-line-numbers)
        (should (seq-some (lambda (overlay) (eq (overlay-get overlay 'face) 'git-islands-diff-modified))
                          (overlays-in (point-min) (point-max))))
        ;; Changed words are marked inside the modified line.
        (should (seq-some (lambda (overlay) (eq (overlay-get overlay 'face) 'git-islands-diff-word))
                          (overlays-in (point-min) (point-max))))
        ;; Stage the added lines, then revert the modified one.
        (goto-char (git-islands-diff-line-position 5))
        (git-islands-diff-stage-hunk)
        (should (equal (git-islands-test-git "diff" "--cached" "--numstat") "2\t0\tcode.el"))
        (goto-char (git-islands-diff-line-position 2))
        (git-islands-diff-revert-hunk)
        (should (equal (buffer-string) "one\ntwo\nthree\nfour\nfive\nsix\n"))
        (should (= (length (git-islands-diff-session-hunks session)) 1))
        (git-islands-diff-quit)
        (should-not (overlays-in (point-min) (point-max)))
        (should-not git-islands-diff-mode)
        (should-not display-line-numbers))
      (should-not (buffer-live-p left))
      (should (= (length (window-list)) before))
      (kill-buffer right))))

(ert-deftest git-islands-diff-new-and-deleted-files ()
  (git-islands-test-with-repo
    (delete-file (expand-file-name "README" root))
    (let ((session (git-islands-diff-show root "README" :left-rev "HEAD")))
      (should (git-islands-diff-session-owns-right session))
      (should (equal (git-islands-diff-session-right-label session) "Deleted"))
      (should (equal (mapcar #'git-islands-hunk-kind (git-islands-diff-session-hunks session)) '(deleted)))
      (with-current-buffer (git-islands-diff-session-left session) (git-islands-diff-quit)))
    (let ((session (git-islands-diff-show root "src/a/b/deep.el" :left-rev nil)))
      (should (equal (git-islands-diff-session-left-label session) "New file"))
      (should (equal (mapcar #'git-islands-hunk-kind (git-islands-diff-session-hunks session)) '(added)))
      (with-current-buffer (git-islands-diff-session-left session) (git-islands-diff-quit)))))

;; Before IntelliJ's viewers: lines new as a whole, the gutter's actions,
;; the unified viewer and stepping through a list of files.
(ert-deftest git-islands-diff-colors-lines-and-acts-from-the-gutter ()
  (git-islands-test-with-repo
    (git-islands-test-write "code.el" "one\ntwo\nthree\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Code")
    (git-islands-test-write "code.el" "zero\none\nTWO 2\nbrand new line\nthree\n")
    (delete-other-windows)
    (let* ((git-islands-diff-viewer 'side-by-side)
           (session (git-islands-diff-show root "code.el" :left-rev "HEAD"))
           (left (git-islands-diff-session-left session))
           (right (git-islands-diff-session-right session))
           (faces (lambda (buffer line)
                    (with-current-buffer buffer
                      (let ((position (git-islands-diff-line-position line)))
                        (mapcar (lambda (overlay) (overlay-get overlay 'face))
                                (overlays-at position))))))
           (gutter (lambda (buffer)
                     (with-current-buffer buffer
                       (seq-filter (lambda (overlay)
                                     (eq (car-safe (car-safe (get-text-property
                                                              0 'display
                                                              (or (overlay-get overlay 'before-string) ""))))
                                         'margin))
                                   (overlays-in (point-min) (point-max)))))))
      (should (equal (mapcar #'git-islands-hunk-kind (git-islands-diff-session-hunks session))
                     '(added modified)))
      ;; The changed line keeps its marked word; the line new as a whole is green.
      (should (memq 'git-islands-diff-word (funcall faces right 3)))
      (should (memq 'git-islands-diff-added (funcall faces right 4)))
      (should-not (memq 'git-islands-diff-word (funcall faces right 4)))
      ;; Filler for an added line takes the added tint.
      (with-current-buffer left
        (should (seq-some (lambda (overlay)
                            (when-let* ((string (or (overlay-get overlay 'display)
                                                    (overlay-get overlay 'before-string))))
                              (eq (get-text-property (1- (length string)) 'face string)
                                  'git-islands-diff-filler-added)))
                          (overlays-in (point-min) (point-max)))))
      ;; One arrow and one checkbox per hunk, in the gutter between the sides.
      (should (= (length (funcall gutter left)) 2))
      (should (= (length (funcall gutter right)) 2))
      (should (equal (window-margins (car (git-islands-diff-session-windows session))) '(nil . 2)))
      ;; The checkbox stages the hunk, then unstages it.
      (with-current-buffer right
        (let ((hunk (car (git-islands-diff-session-hunks session))))
          (git-islands-diff-stage-hunk hunk)
          (should (equal (git-islands-test-git "diff" "--cached" "--numstat") "1\t0\tcode.el"))
          (should (= (length (git-islands-diff-session-staged session)) 1))
          (git-islands-diff-stage-hunk (car (git-islands-diff-session-staged session)))
          (should (equal (git-islands-test-git "diff" "--cached" "--numstat") ""))
          (should-not (git-islands-diff-session-staged session))))
      ;; The unified viewer: old lines above new ones, numbered on both sides.
      (with-current-buffer right
        (goto-char (git-islands-diff-line-position 3))
        ;; A mode hook turning on line numbers must not add a third column.
        (let ((prog-mode-hook '(display-line-numbers-mode)))
          (git-islands-diff-toggle-viewer)))
      (should (eq git-islands-diff-viewer 'unified))
      (let ((unified (git-islands-diff-session-unified session)))
        (should (eq (window-buffer) unified))
        (should (= (length (window-list)) 1))
        (with-current-buffer unified
          (should (equal (buffer-string) "zero\none\ntwo\nTWO 2\nbrand new line\nthree\n"))
          (should (equal git-islands-diff--unified-starts '(1 3)))
          (should-not display-line-numbers)
          ;; Point stayed on the hunk it was on.
          (should (= (line-number-at-pos) 3))
          (should (eq (git-islands-diff-hunk-at-point) (cadr (git-islands-diff-session-hunks session))))
          (should (memq 'git-islands-diff-deleted (funcall faces unified 3)))
          (should (memq 'git-islands-diff-added (funcall faces unified 5)))
          (let ((numbers (mapcar (lambda (line)
                                   (let* ((overlay (seq-find (lambda (o) (overlay-get o 'before-string))
                                                             (overlays-in (git-islands-diff-line-position line)
                                                                          (git-islands-diff-line-position line))))
                                          (display (get-text-property 0 'display (overlay-get overlay 'before-string))))
                                     (string-trim (substring-no-properties (cadr display)))))
                                 '(1 2 3 4 6))))
            (should (equal numbers '("1" "1 2" "2" "3" "3 5"))))
          ;; Reverting from the unified viewer edits the right side.
          (git-islands-diff-revert-hunk)
          (should (equal (with-current-buffer right (buffer-string)) "zero\none\ntwo\nthree\n"))
          (should (equal (buffer-string) "zero\none\ntwo\nthree\n"))
          (git-islands-diff-toggle-viewer)))
      (should-not (git-islands-diff-session-unified session))
      (should (= (length (window-list)) 2))
      (with-current-buffer right
        (git-islands-diff-quit)
        (should-not (local-variable-p 'left-margin-width))
        (should-not (local-variable-p 'tab-line-tabs-function)))
      (should (= (length (window-list)) 1))
      (kill-buffer right))))

(ert-deftest git-islands-diff-steps-through-a-list ()
  (let ((list (generate-new-buffer " *changes*"))
        shown)
    (unwind-protect
        (progn
          (with-current-buffer list
            (dolist (path '("a.el" "b.el" "c.el" "d.el"))
              (insert (propertize path 'git-islands-entry
                                  (git-islands-entry-create :path path :kind (if (equal path "c.el")
                                                                                 'untracked
                                                                               'changed)))
                      "\n")))
          (let ((show (lambda ()
                        (push (git-islands-entry-path (get-text-property (point) 'git-islands-entry))
                              shown)))
                (skip (lambda (entry) (eq (git-islands-entry-kind entry) 'untracked))))
            (should (git-islands-diff-sibling list "b.el" t show skip))
            (should (equal shown '("d.el")))
            (should (git-islands-diff-sibling list "b.el" nil show skip))
            (should (equal shown '("a.el" "d.el")))
            (should-not (git-islands-diff-sibling list "d.el" t show skip))
            (should-not (git-islands-diff-sibling list "a.el" nil show skip))
            (with-current-buffer list
              (should (equal (buffer-substring (point) (line-end-position)) "a.el")))))
      (kill-buffer list))))

;;;; Annotate

(ert-deftest git-islands-annotate-parses-porcelain ()
  (let* ((a (make-string 40 ?a)) (z (make-string 40 ?0))
         (lines (git-islands-annotate-parse
                 (concat a " 1 1 2\nauthor Ada\nauthor-time 1700000000\nsummary First\n"
                         "filename f\n\tone\n"
                         a " 2 2\n\ttwo\n"
                         z " 3 3 1\nauthor Not Committed Yet\nauthor-time 1800000000\n"
                         "summary Version of f from f\nfilename f\n\tthree\n"))))
    (should (= (length lines) 3))
    (should (eq (aref lines 0) (aref lines 1)))
    (should (equal (git-islands-blame-author (aref lines 0)) "Ada"))
    (should (equal (git-islands-blame-summary (aref lines 1)) "First"))
    (should (git-islands-annotate-uncommitted-p (aref lines 2)))
    (should (equal (git-islands-annotate-text (aref lines 2)) "Not Committed Yet"))
    (should (string-prefix-p (format-time-string "%Y/%m/%d " 1700000000)
                             (git-islands-annotate-text (aref lines 0))))))

(ert-deftest git-islands-annotate-margins-buffer ()
  (git-islands-test-with-repo
    (git-islands-test-write "code.el" "one\ntwo\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Code")
    (with-current-buffer (find-file-noselect (expand-file-name "code.el" root))
      (goto-char (point-max))
      (insert "three\n")
      (git-islands-annotate)
      (with-timeout (10 (error "Blame timed out"))
        (while (process-live-p git-islands-annotate-process) (accept-process-output nil 0.05)))
      (accept-process-output nil 0.05)
      (should (= left-margin-width git-islands-annotate-width))
      (should (= (length git-islands-annotate-lines) 3))
      (should (equal (git-islands-blame-summary (aref git-islands-annotate-lines 0)) "Code"))
      ;; The unsaved line is annotated as not committed.
      (should (git-islands-annotate-uncommitted-p (aref git-islands-annotate-lines 2)))
      (should (= (length (seq-filter (lambda (o) (overlay-get o 'git-islands-annotate))
                                     (overlays-in (point-min) (point-max))))
                 3))
      (git-islands-annotate)
      (should-not git-islands-annotate-mode)
      (should-not (seq-filter (lambda (o) (overlay-get o 'git-islands-annotate))
                              (overlays-in (point-min) (point-max))))
      (should (eql left-margin-width 0))
      (set-buffer-modified-p nil)
      (kill-buffer))))

;;;; Conflicts

(defun git-islands-test-conflict ()
  "Make the current repository stop in a merge with conflicts."
  (git-islands-test-git "checkout" "-q" "-b" "theirs")
  (git-islands-test-write "README" "theirs\n")
  (git-islands-test-write "gone.txt" "theirs edit\n")
  (git-islands-test-git "add" ".")
  (git-islands-test-git "commit" "-q" "-m" "Theirs")
  (git-islands-test-git "checkout" "-q" "main")
  (git-islands-test-write "README" "ours\n")
  (git-islands-test-git "add" ".")
  (git-islands-test-git "commit" "-q" "-m" "Ours")
  (with-temp-buffer
    (call-process "git" nil t nil "merge" "theirs")))

(ert-deftest git-islands-log-local-conflict-opens-resolver ()
  (git-islands-test-with-repo
    (git-islands-test-conflict)
    (git-islands-test-fetch root)
    (let ((details (git-islands-details-buffer root)))
      (with-current-buffer (git-islands-log-buffer root)
        (git-islands-test-log-wait)
        (should (equal (mapcar #'git-islands-local-kind git-islands-log-locals)
                       '(conflicts staged))))
      (with-current-buffer details
        (should (string-match-p "README" (buffer-string)))
        (goto-char (point-min))
        (forward-line 1)
        (should (eq (get-text-property (point) 'git-islands-local-kind) 'conflicts))
        (cl-letf (((symbol-function 'git-islands-conflicts) #'identity))
          (should (equal root (git-islands-details-show-file))))))))

(ert-deftest git-islands-conflicts-resolve-merge ()
  (git-islands-test-with-repo
    (git-islands-test-conflict)
    (let ((status (git-islands-test-fetch root)))
      (should (eq (git-islands-status-state status) 'merge))
      (should (equal (mapcar #'git-islands-entry-path (git-islands-conflict-entries root)) '("README"))))
    (with-current-buffer (git-islands-conflicts-buffer root)
      (git-islands-conflicts-render)
      (should (string-match-p "Merging: 1 file in conflict" (buffer-string)))
      (should (string-match-p "Yours: Modified   Theirs: Modified" (buffer-string)))
      (should (string-match-p "Accept Theirs" (substring-no-properties (git-islands-conflicts-header))))
      (goto-char (point-min))
      (search-forward "README")
      (git-islands-conflicts-accept-theirs)
      (git-islands-test-fetch root)
      (should (string-match-p "All conflicts are resolved" (buffer-string)))
      (should (string-match-p "Commit" (buffer-string))))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "README" root))
      (should (equal (buffer-string) "theirs\n")))
    (should (equal (git-islands-test-git "diff" "--cached" "--name-only") "README\ngone.txt"))))

(ert-deftest git-islands-conflicts-open-after-failed-merge ()
  (git-islands-test-with-repo
    (git-islands-test-git "checkout" "-q" "-b" "theirs")
    (git-islands-test-write "README" "theirs\n")
    (git-islands-test-git "commit" "-q" "-am" "Theirs")
    (git-islands-test-git "checkout" "-q" "main")
    (git-islands-test-write "README" "ours\n")
    (git-islands-test-git "commit" "-q" "-am" "Ours")
    (let ((branch (seq-find (lambda (b) (equal (git-islands-branch-name b) "theirs"))
                            (git-islands-branches root)))
          shown)
      (cl-letf (((symbol-function 'git-islands-in-editor)
                 (lambda (_function buffer) (setq shown buffer))))
        (git-islands-test-wait-process (git-islands-branch-merge root branch))
        (with-timeout (10 (error "No dialog"))
          (while (not shown) (accept-process-output nil 0.05))))
      (should (with-current-buffer shown (derived-mode-p 'git-islands-conflicts-mode)))
      ;; The Commit panel names the merge and offers to finish it.
      (with-current-buffer (git-islands-commit-buffer root)
        (git-islands-commit-render)
        (should (string-match-p "Merging…" (buffer-string)))
        (should (string-match-p "Abort" (buffer-string)))
        (should (string-match-p "Merge Conflicts" (buffer-string)))))))

;;;; Changelists

(ert-deftest git-islands-changelists-group-move-and-persist ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-write "src/a/b/deep.el" "changed\n")
    (let* ((entries (git-islands-status-entries (git-islands-test-fetch root)))
           (names (lambda () (mapcar (lambda (group) (cons (car group)
                                                           (mapcar #'git-islands-entry-path (cdr group))))
                                     (git-islands-changelists-group root entries)))))
      (should (equal (funcall names) '(("Changes" "README" "src/a/b/deep.el"))))
      (git-islands-changelist-move root '("README") "Docs")
      (should (equal (funcall names) '(("Changes" "src/a/b/deep.el") ("Docs" "README"))))
      ;; Kept in the Git directory across sessions.
      (clrhash git-islands-changelists-cache)
      (should (equal (funcall names) '(("Changes" "src/a/b/deep.el") ("Docs" "README"))))
      ;; New changes land in the active list.
      (git-islands-changelist-set-active root "Docs" entries)
      (git-islands-test-write "new.el" "n\n")
      (git-islands-test-git "add" "new.el")
      (let ((entries (git-islands-status-entries (git-islands-test-fetch root))))
        (should (equal (cdr (assoc "Docs" (mapcar (lambda (group)
                                                     (cons (car group)
                                                           (mapcar #'git-islands-entry-path (cdr group))))
                                                   (git-islands-changelists-group root entries))))
                       '("README" "new.el"))))
      (git-islands-changelist-rename root "Docs" "Documentation")
      (should (equal (git-islands-changelists-active (git-islands-changelists root)) "Documentation"))
      (should-error (git-islands-changelist-delete root "Documentation") :type 'user-error)
      (git-islands-changelist-set-active root "Changes" entries)
      (git-islands-changelist-delete root "Documentation")
      (should (equal (git-islands-changelists-names (git-islands-changelists root)) '("Changes")))
      ;; A file committed since is forgotten.
      (git-islands-changelist-move root '("src/a/b/deep.el") "Later")
      (git-islands-test-git "commit" "-q" "-am" "Commit all")
      (git-islands-changelists-group root (git-islands-status-entries (git-islands-test-fetch root)))
      (should-not (git-islands-changelists-files (git-islands-changelists root))))))

(ert-deftest git-islands-commit-panel-shows-changelists ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-write "src/a/b/deep.el" "changed\n")
    (git-islands-test-fetch root)
    (with-current-buffer (git-islands-commit-buffer root)
      (git-islands-commit-render)
      (goto-char (point-min))
      (search-forward "README")
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Docs")))
        (git-islands-commit-move-to-changelist))
      (should (string-match-p "Docs" (buffer-string)))
      (goto-char (point-min))
      (search-forward "README")
      (should (equal (git-islands-commit-changelist-here) "Docs"))
      ;; A changelist's checkbox stages only its files.
      (goto-char (point-min))
      (search-forward "Docs")
      (git-islands-commit-include)
      (git-islands-test-fetch root)
      (should (equal (git-islands-test-git "diff" "--cached" "--name-only") "README")))))

;;;; Three-pane merge

(ert-deftest git-islands-merge3-resolves-conflicts ()
  (git-islands-test-with-repo
    ;; Git joins conflicts a few lines apart, so keep these far enough.
    (git-islands-test-write "code.el" "one\ntwo\n3\n4\n5\n6\n7\n8\nnine\n")
    (git-islands-test-git "add" ".")
    (git-islands-test-git "commit" "-q" "-m" "Code")
    (git-islands-test-git "checkout" "-q" "-b" "theirs")
    (git-islands-test-write "code.el" "one\nTWO theirs\n3\n4\n5\n6\n7\n8\nNINE theirs\n")
    (git-islands-test-git "commit" "-q" "-am" "Theirs")
    (git-islands-test-git "checkout" "-q" "main")
    (git-islands-test-write "code.el" "one\nTWO ours\n3\n4\n5\n6\n7\n8\nNINE ours\n")
    (git-islands-test-git "commit" "-q" "-am" "Ours")
    (with-temp-buffer (call-process "git" nil t nil "merge" "theirs"))
    (git-islands-test-fetch root)
    (delete-other-windows)
    (let* ((merge (git-islands-merge3 root "code.el"))
           (result (git-islands-merge-result merge)))
      (should (= (length (git-islands-merge-windows merge)) 3))
      (with-current-buffer (git-islands-merge-ours merge)
        (should (equal (buffer-string) "one\nTWO ours\n3\n4\n5\n6\n7\n8\nNINE ours\n"))
        (should (= 2 (seq-count (lambda (o) (overlay-get o 'git-islands-merge))
                                (overlays-in (point-min) (point-max))))))
      (with-current-buffer result
        (should (= (length (git-islands-merge-conflicts)) 2))
        (should (string-match-p "2 conflicts left" (substring-no-properties
                                                    (git-islands-merge-header 'result))))
        (goto-char (point-min))
        (git-islands-merge-accept-left)
        (should (= (length (git-islands-merge-conflicts)) 1))
        (goto-char (point-max))
        (git-islands-merge-accept-both)
        (should-not (git-islands-merge-conflicts))
        (should (equal (buffer-string)
                       "one\nTWO ours\n3\n4\n5\n6\n7\n8\nNINE ours\nNINE theirs\n"))
        (git-islands-merge-apply))
      (should-not (buffer-live-p (git-islands-merge-ours merge)))
      (should (= (length (window-list)) 1))
      (should (equal (git-islands-test-git "diff" "--cached" "--name-only") "code.el"))
      (should (equal (git-islands-test-git "status" "--porcelain") "M  code.el"))
      (kill-buffer result))))

;;;; Review fixes

(ert-deftest git-islands-log-reads-each-page-once ()
  (git-islands-test-with-repo
    (dotimes (i 3) (git-islands-test-git "commit" "-q" "--allow-empty" "-m" (format "C%d" i)))
    (with-current-buffer (git-islands-log-buffer root)
      ;; Asking for more while a page is still coming in reads nothing twice.
      (dotimes (_ 20)
        (git-islands-log-more)
        (accept-process-output nil 0.01))
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 4))
      (should (= (count-lines (point-min) (point-max)) 4)))))

(ert-deftest git-islands-rollback-moves-renamed-files-back ()
  (git-islands-test-with-repo
    (git-islands-test-git "mv" "README" "README.md")
    (let ((status (git-islands-test-fetch root))
          (trashed (expand-file-name ".git/test-trash" root)))
      (should (eq (git-islands-entry-change (car (git-islands-status-entries status))) 'renamed))
      ;; Exercise the real rollback without touching the user's system trash.
      (cl-letf (((symbol-function 'move-file-to-trash)
                 (lambda (file) (rename-file file trashed))))
        (git-islands-rollback root (git-islands-status-entries status)))
      (should (equal (git-islands-test-git "status" "--porcelain") ""))
      (should (file-exists-p (expand-file-name "README" root)))
      (should-not (file-exists-p (expand-file-name "README.md" root)))
      (with-temp-buffer
        (insert-file-contents trashed)
        (should (equal (buffer-string) "hello\n"))))))

(ert-deftest git-islands-commit-keeps-hash-lines-and-paragraphs ()
  (git-islands-test-with-repo
    (git-islands-test-write "README" "changed\n")
    (git-islands-test-git "add" ".")
    (let ((done nil))
      (git-islands-commit root "Fix crash\n\n#123 was reported twice.\n\nSecond paragraph." nil
                     (lambda (_) (setq done t)))
      (with-timeout (15 (error "Commit timed out"))
        (while (not done) (accept-process-output nil 0.05))))
    (should (equal (string-trim (git-islands-head-message root))
                   "Fix crash\n\n#123 was reported twice.\n\nSecond paragraph."))))

(ert-deftest git-islands-log-reloads-when-head-moves ()
  (git-islands-test-with-repo
    (with-current-buffer (git-islands-log-buffer root)
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 1))
      (git-islands-test-git "commit" "-q" "--allow-empty" "-m" "Later")
      (git-islands-test-fetch root)
      (git-islands-test-log-wait)
      (should (= git-islands-log-count 2))
      ;; The commit selected before stays selected.
      (should (equal (git-islands-commit-subject (git-islands-log-commit)) "Initial")))))


;;; git-islands-tests.el ends here
