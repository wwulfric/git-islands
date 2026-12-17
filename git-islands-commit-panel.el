;;; git-islands-commit-panel.el --- IntelliJ's Commit tool window -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; The Commit tool window takes the frame's left side: changed
;; files above, grouped as Changes and Unversioned Files, and the commit
;; message below, with Amend and the commit buttons in its header.
;;
;; A file's checkbox is the index, as in IntelliJ with the staging area
;; enabled: checking a file stages it, unchecking unstages it, and a file
;; staged only in part shows a partial check.  So Magit, diff-hl and a
;; terminal all see what the panel shows.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'face-remap)
(require 'svg)
(require 'magit-section)
(require 'git-islands-core)
(require 'git-islands-tree)
(require 'git-islands-diff)
(require 'git-islands-merge)
(require 'git-islands-changelists)
(require 'git-islands-branches)

(declare-function magit-process-buffer "magit-process" (&optional nodisplay))

(defvar git-islands-commit-group-by-directory t
  "Non-nil groups changed files by folder; nil lists them flat.")

;;;; Panel buffer

(defvar-local git-islands-commit-root nil "Repository root the panel shows.")

(defvar git-islands-commit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'git-islands-commit-toggle-section)
    (define-key map (kbd "<tab>") #'git-islands-commit-toggle-section)
    (define-key map (kbd "SPC") #'git-islands-commit-include)
    (define-key map (kbd "RET") #'git-islands-commit-show-diff)
    (define-key map (kbd "<double-mouse-1>") #'git-islands-commit-show-diff)
    (define-key map (kbd "o") #'git-islands-commit-visit)
    (define-key map (kbd "<f4>") #'git-islands-commit-visit)
    (define-key map (kbd "g") #'git-islands-commit-refresh)
    (define-key map (kbd "R") #'git-islands-commit-rollback)
    (define-key map (kbd "s-M-z") #'git-islands-commit-rollback)
    (define-key map (kbd "c") #'git-islands-message-focus)
    (define-key map (kbd "s-k") #'git-islands-message-focus)
    (define-key map (kbd "t") #'git-islands-commit-toggle-grouping)
    (define-key map (kbd "M") #'git-islands-commit-magit)
    (define-key map (kbd "m") #'git-islands-commit-move-to-changelist)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "q") #'git-islands-commit-hide)
    map)
  "Keys of the Commit tool window.")

(define-derived-mode git-islands-commit-mode magit-section-mode "Commit"
  "Changed files of a repository, with checkboxes that stage them."
  :interactive nil
  (setq-local magit-section-highlight-current nil
              magit-section-highlight-selection nil
              magit-section-visibility-indicators nil
              revert-buffer-function (lambda (&rest _) (git-islands-commit-refresh)))
  (tool-islands-view-setup)
  (setq-local header-line-format '(:eval (tool-islands-header-line (git-islands-commit-header))))
  (git-islands-set-mode-line)
  (add-hook 'kill-buffer-hook (lambda () (git-islands-unwatch git-islands-commit-root)) nil t))

(defun git-islands-commit-buffer (root)
  "Return the Commit panel of ROOT, creating it if needed."
  (let ((name (format " *commit: %s*" (abbreviate-file-name root))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory root)
          (git-islands-commit-mode)
          (setq git-islands-commit-root root)
          (git-islands-watch root)
          (git-islands-commit-render)
          (current-buffer)))))

(defun git-islands-commit-buffers (&optional root)
  "Return the live Commit panels, of ROOT only if non-nil."
  (seq-filter (lambda (buffer)
                (with-current-buffer buffer
                  (and (derived-mode-p 'git-islands-commit-mode)
                       (or (null root) (equal git-islands-commit-root root)))))
              (buffer-list)))

;;;; Rows

(defun git-islands-entry-checkbox-state (entry)
  "Return the checkbox state of ENTRY: `on', `off' or `partial'."
  (let ((staged (git-islands-entry-staged-p entry))
        (unstaged (git-islands-entry-unstaged-p entry)))
    (cond ((and staged unstaged) 'partial)
          (staged 'on)
          (t 'off))))

(defun git-islands-entries-checkbox-state (entries)
  "Return the checkbox state of ENTRIES taken together."
  (let ((states (delete-dups (mapcar #'git-islands-entry-checkbox-state entries))))
    (if (cdr states) 'partial (or (car states) 'off))))

(defun git-islands-commit-checkbox (entries)
  "Return a checkbox showing whether ENTRIES are staged, toggling them."
  (tool-islands-checkbox (git-islands-entries-checkbox-state entries)
                        #'git-islands-commit-click-checkbox
                        "Include in commit"))

(defun git-islands-commit-click-checkbox (event)
  "Toggle the checkbox at EVENT, ignoring clicks on the row prefix."
  (interactive "e")
  (mouse-set-point event)
  ;; The chevron's before-string shares the checkbox's buffer position.
  ;; The checkbox itself is an image or a display string on terminals.
  (let ((string (car (posn-string (event-start event)))))
    (when (or (null string) (equal string (get-text-property (pos-bol) 'display)))
      (git-islands-commit-include))))

(defun git-islands-commit-entry-checkbox (entries)
  "Return the checkbox of a row listing ENTRIES, or nil for conflicts."
  (when (seq-every-p (lambda (entry) (memq (git-islands-entry-kind entry) '(changed untracked)))
                     entries)
    (git-islands-commit-checkbox entries)))

(defun git-islands-commit-insert-group (type title entries checkbox &optional empty)
  "Insert group TYPE named TITLE listing ENTRIES.
CHECKBOX non-nil gives rows checkboxes; EMPTY is shown when there are no
entries, and without it the group is left out."
  (when (or entries empty)
    (git-islands-tree-insert-group type title entries git-islands-commit-group-by-directory
                                   (and checkbox #'git-islands-commit-entry-checkbox) empty)))

(defun git-islands-commit-insert-changelists (entries)
  "Insert a group per changelist, listing its ENTRIES."
  (let ((active (git-islands-changelists-active (git-islands-changelists git-islands-commit-root))))
    (pcase-dolist (`(,name . ,members) (git-islands-changelists-group git-islands-commit-root entries))
      (git-islands-tree-insert-group
       (cons 'changelist name)
       (if (equal name active) name (propertize name 'face '(:inherit git-islands-group :weight normal)))
       members git-islands-commit-group-by-directory #'git-islands-commit-entry-checkbox
       (if (equal name git-islands-default-changelist) "no changed files" "no files")))))

(defun git-islands-commit-render ()
  "Draw the panel from its repository's latest snapshot."
  (let* ((status (git-islands-status git-islands-commit-root))
         (section (magit-current-section))
         (ident (and section (magit-section-ident section)))
         (line (line-number-at-pos))
         (inhibit-read-only t))
    (erase-buffer)
    (setq magit-root-section nil)
    (magit-insert-section (git-islands-root)
                          (if (not status)
                              (tool-islands-row 0 (propertize "Loading…" 'face 'tool-islands-dim))
                            (let ((entries (git-islands-status-entries status)))
                              (when-let* ((state (git-islands-status-state status)))
                                (tool-islands-row 0 (git-islands-operation-banner git-islands-commit-root state)))
                              (git-islands-commit-insert-group
                               'conflicts "Merge Conflicts"
                               (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'unmerged)) entries)
                               nil)
                              (git-islands-commit-insert-changelists
                               (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'changed)) entries))
                              (git-islands-commit-insert-group
                               'untracked "Unversioned Files"
                               (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'untracked)) entries)
                               t))))
    (tool-islands-draw-chevrons)
    (if-let* ((section (and ident (magit-get-section ident))))
        (goto-char (oref section start))
      (goto-char (point-min))
      (forward-line (1- line)))
    (tool-islands-fit-rows)
    (tool-islands-highlight)))

(defun git-islands-commit-on-status (root)
  "Draw ROOT's panels again after its snapshot changed."
  (dolist (buffer (git-islands-commit-buffers root))
    (with-current-buffer buffer
      (let ((windows (get-buffer-window-list buffer nil t)))
        (git-islands-commit-render)
        ;; Keep each window's point on the row it was on.
        (dolist (window windows)
          (set-window-point window (point))))))
  (dolist (buffer (git-islands-message-buffers root))
    (with-current-buffer buffer
      (force-mode-line-update))))

(add-hook 'git-islands-status-functions #'git-islands-commit-on-status)

;;;; Commands on rows

(defun git-islands-commit-entries ()
  "Return the entries of the row at point, or nil."
  (get-text-property (pos-bol) 'git-islands-entries))

(defun git-islands-commit-entry ()
  "Return the file entry of the row at point, or signal an error."
  (or (get-text-property (pos-bol) 'git-islands-entry)
      (user-error "No file on this row")))

(defalias 'git-islands-commit-toggle-section #'tool-islands-toggle-section)

(defun git-islands-commit-include ()
  "Check or uncheck the row at point, staging or unstaging its files."
  (interactive)
  (let* ((entries (seq-filter (lambda (entry)
                                (memq (git-islands-entry-kind entry) '(changed untracked)))
                              (git-islands-commit-entries)))
         (root git-islands-commit-root))
    (unless entries (user-error "Nothing to include here"))
    (if (eq (git-islands-entries-checkbox-state entries) 'on)
        (progn
          (git-islands-unstage root (mapcan (lambda (entry)
                                              (delq nil (list (git-islands-entry-path entry)
                                                              (git-islands-entry-orig entry))))
                                            entries))
          (mapc #'git-islands-entry-assume-unstaged entries))
      (git-islands-stage root (mapcar #'git-islands-entry-path entries))
      (mapc #'git-islands-entry-assume-staged entries))
    ;; Show the new state now; the status read after Git is done confirms it.
    (git-islands-commit-on-status root)))

(defun git-islands-entry-assume-staged (entry)
  "Change ENTRY as staging all its changes will."
  (if (eq (git-islands-entry-kind entry) 'untracked)
      (setf (git-islands-entry-kind entry) 'changed
            (git-islands-entry-index entry) ?A)
    (when (eq (git-islands-entry-index entry) ?.)
      (setf (git-islands-entry-index entry) (git-islands-entry-worktree entry))))
  (setf (git-islands-entry-worktree entry) ?.))

(defun git-islands-entry-assume-unstaged (entry)
  "Change ENTRY as unstaging all its changes will."
  (if (eq (git-islands-entry-index entry) ?A)
      (setf (git-islands-entry-kind entry) 'untracked
            (git-islands-entry-worktree entry) ??)
    (when (eq (git-islands-entry-worktree entry) ?.)
      (setf (git-islands-entry-worktree entry) (git-islands-entry-index entry))))
  (setf (git-islands-entry-index entry) ?.))

(defun git-islands-commit-visit ()
  "Open the file at point in the editor."
  (interactive)
  (let ((file (expand-file-name (git-islands-entry-path (git-islands-commit-entry))
                                git-islands-commit-root)))
    (if (file-exists-p file)
        (git-islands-in-editor #'find-file file)
      (user-error "%s was deleted" (file-name-nondirectory file)))))

(defvar git-islands-message-resizing nil)

(defun git-islands-message-ensure-height (&optional frame)
  "Keep FRAME's commit message body usable after layout changes."
  (unless git-islands-message-resizing
    (when-let* ((window (git-islands-message-window frame)))
      (let* ((git-islands-message-resizing t)
             (line-height (frame-char-height (window-frame window)))
             (minimum (* git-islands-message-min-body-lines line-height))
             ;; Size preservation can round a sub-line adjustment back down.
             (delta (* line-height (ceiling (- minimum (window-body-height window t))
                                            line-height))))
        (when (> delta 0)
          ;; Take space from the adjacent Commit list, when available.
          (let ((available (window-resizable window delta nil 'preserved t)))
            (when (> available 0)
              (window-resize window available nil 'preserved t)
              (window-preserve-size window nil t))))))))

(add-hook 'window-size-change-functions #'git-islands-message-ensure-height)

(defun git-islands-commit-diff-step (buffer path)
  "Return a diff's step to the file before or after PATH in Commit BUFFER.
Untracked files and conflicts, which open no diff, are passed over."
  (lambda (forward)
    (git-islands-diff-sibling buffer path forward #'git-islands-commit-show-diff
                              (lambda (entry)
                                (memq (git-islands-entry-kind entry) '(untracked unmerged))))))

(defun git-islands-commit-show-diff ()
  "Show the file at point side by side with HEAD, or fold the row at point."
  (interactive)
  (if-let* ((entry (get-text-property (pos-bol) 'git-islands-entry)))
      (pcase (git-islands-entry-kind entry)
        ('untracked (git-islands-commit-visit))
        ('unmerged (git-islands-conflicts git-islands-commit-root))
        (_ (git-islands-diff-show git-islands-commit-root (git-islands-entry-path entry)
                                  :left-rev (and (git-islands-head git-islands-commit-root)
                                                 (not (eq (git-islands-entry-change entry) 'added))
                                                 "HEAD")
                                  :left-path (git-islands-entry-orig entry)
                                  :left-label "HEAD"
                                  :step (git-islands-commit-diff-step
                                         (current-buffer) (git-islands-entry-path entry)))))
    (git-islands-commit-toggle-section)))

(defun git-islands-commit-rollback ()
  "Discard the changes of the row at point, after confirmation."
  (interactive)
  (let ((entries (seq-remove (lambda (entry) (eq (git-islands-entry-kind entry) 'unmerged))
                             (git-islands-commit-entries))))
    (unless entries (user-error "Nothing to roll back here"))
    (when (yes-or-no-p (if (cdr entries)
                           (format "Roll back changes in %d files? " (length entries))
                         (format "Roll back changes in %s? "
                                 (git-islands-entry-path (car entries)))))
      (git-islands-rollback git-islands-commit-root entries))))

(defun git-islands-commit-changelist-here ()
  "Return the changelist of the group the row at point is in, or nil."
  (let ((section (magit-current-section)))
    (while (and section (not (eq (car-safe (oref section value)) 'changelist)))
      (setq section (oref section parent)))
    (and section (cdr (oref section value)))))

(defun git-islands-commit-redraw ()
  "Draw the repository's panels again, after its changelists changed."
  (dolist (buffer (git-islands-commit-buffers git-islands-commit-root))
    (with-current-buffer buffer (git-islands-commit-render))))

(defun git-islands-commit-read-changelist (prompt &optional require)
  "Read a changelist name with PROMPT; with REQUIRE, an existing one."
  (let ((name (string-trim (completing-read
                            prompt (git-islands-changelists-names (git-islands-changelists git-islands-commit-root))
                            nil require))))
    (when (string-empty-p name) (user-error "Specify a changelist"))
    name))

(defun git-islands-commit-move-to-changelist ()
  "Move the changed files of the row at point to another changelist."
  (interactive)
  (let ((paths (mapcar #'git-islands-entry-path
                       (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'changed))
                                   (git-islands-commit-entries)))))
    (unless paths (user-error "No changed files here"))
    (git-islands-changelist-move git-islands-commit-root paths
                                 (git-islands-commit-read-changelist
                                  (format "Move %s to changelist: "
                                          (if (cdr paths) (format "%d files" (length paths))
                                            (car paths)))))
    (git-islands-commit-redraw)))

(defun git-islands-commit-new-changelist ()
  "Add an empty changelist."
  (interactive)
  (git-islands-changelist-add git-islands-commit-root (git-islands-commit-read-changelist "New changelist: "))
  (git-islands-commit-redraw))

(defun git-islands-commit-set-active-changelist ()
  "Make another changelist the one new changes land in."
  (interactive)
  (let ((status (git-islands-status git-islands-commit-root)))
    (git-islands-changelist-set-active
     git-islands-commit-root
     (git-islands-commit-read-changelist "Active changelist: " t)
     (seq-filter (lambda (entry) (eq (git-islands-entry-kind entry) 'changed))
                 (and status (git-islands-status-entries status)))))
  (git-islands-commit-redraw))

(defun git-islands-commit-rename-changelist ()
  "Rename the changelist at point."
  (interactive)
  (let ((old (or (git-islands-commit-changelist-here)
                 (git-islands-commit-read-changelist "Rename changelist: " t))))
    (git-islands-changelist-rename git-islands-commit-root old
                                   (git-islands-commit-read-changelist (format "Rename %s to: " old))))
  (git-islands-commit-redraw))

(defun git-islands-commit-delete-changelist ()
  "Delete the changelist at point; its files join the active one."
  (interactive)
  (let ((name (or (git-islands-commit-changelist-here)
                  (git-islands-commit-read-changelist "Delete changelist: " t))))
    (when (yes-or-no-p (format "Delete changelist %s? " name))
      (git-islands-changelist-delete git-islands-commit-root name)
      (git-islands-commit-redraw))))

(defun git-islands-commit-refresh ()
  "Read the repository's status again."
  (interactive)
  (git-islands-status-fetch git-islands-commit-root))

(defun git-islands-commit-toggle-grouping ()
  "Switch between files grouped by folder and a flat list."
  (interactive)
  (setq git-islands-commit-group-by-directory (not git-islands-commit-group-by-directory))
  (dolist (buffer (git-islands-commit-buffers))
    (with-current-buffer buffer (git-islands-commit-render))))

(defalias 'git-islands-commit-expand-all #'tool-islands-expand-all)

(defalias 'git-islands-commit-collapse-all #'tool-islands-collapse-all)

(defun git-islands-commit-magit ()
  "Open the repository in Magit's status buffer."
  (interactive)
  (git-islands-in-editor #'git-islands-open-magit git-islands-commit-root))

;;;; Header

(defvar git-islands-commit-buttons
  '(("vcs/revert" git-islands-commit-rollback "Rollback (R)")
    ("general/showAsTree" git-islands-commit-toggle-grouping "Group by Directory (t)")
    ("general/moreVertical" git-islands-commit-options-menu "Options"))
  "Commit tool window buttons as (ICON ACTION HELP).
ACTION is a command, or a function called with the click event.")

(defun git-islands-commit-options-menu (event)
  "Pop up the Commit tool window's other commands at EVENT."
  (popup-menu '("Commit"
                ["Expand All" git-islands-commit-expand-all]
                ["Collapse All" git-islands-commit-collapse-all]
                ["Group by Directory" git-islands-commit-toggle-grouping
                 :style toggle :selected git-islands-commit-group-by-directory]
                "---"
                ["Move to Another Changelist…" git-islands-commit-move-to-changelist]
                ["New Changelist…" git-islands-commit-new-changelist]
                ["Set Active Changelist…" git-islands-commit-set-active-changelist]
                ["Rename Changelist…" git-islands-commit-rename-changelist]
                ["Delete Changelist…" git-islands-commit-delete-changelist]
                "---"
                ["Open in Magit" git-islands-commit-magit])
              event))

(defun git-islands-commit-branch-label (status)
  "Return STATUS's branch with its distance from upstream, dimmed."
  (when status
    (propertize
     (concat "  "
             (or (git-islands-status-branch status)
                 (concat "detached " (substring (or (git-islands-status-head status) "") 0
                                                (min 7 (length (git-islands-status-head status))))))
             (git-islands-commit-distance "general/up" (git-islands-status-ahead status))
             (git-islands-commit-distance "general/down" (git-islands-status-behind status)))
     'face 'tool-islands-dim)))

(defun git-islands-commit-distance (icon count)
  "Return COUNT commits after a small ICON arrow, or nothing for none."
  (when (> count 0)
    (concat (tool-islands-space 4)
            (expui-icons-icon icon :face 'tool-islands-dim :height 12)
            (number-to-string count))))

(defun git-islands-commit-header ()
  "Return the Commit tool window's title, and its toolbar while focused."
  (let* ((toolbar (when (mode-line-window-selected-p)
                    (tool-islands-toolbar git-islands-commit-buttons)))
         (room (- (window-body-width nil t)
                  (if toolbar (string-pixel-width toolbar) 0)
                  8 (tool-islands-line-end-inset)))
         (title (concat (propertize " Commit" 'face 'tool-islands-title)
                        (git-islands-commit-branch-label (git-islands-status git-islands-commit-root)))))
    (concat (propertize " " 'face 'header-line 'display (tool-islands-header-space 0))
            (truncate-string-pixelwise title room (current-buffer) "…")
            (when toolbar (tool-islands-at-right toolbar (tool-islands-line-end))))))

;;;; Commit message

(defvar git-islands-message-history nil "Messages of past commits, newest first.")
(defvar savehist-additional-variables)
(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'git-islands-message-history))

(defvar-local git-islands-message-root nil "Repository root the message commits to.")
(defvar-local git-islands-message-amend nil "Non-nil amends the last commit.")
(defvar-local git-islands-message-draft nil "Message typed before Amend filled it.")
(defvar-local git-islands-message-history-index -1)
(defvar-local git-islands-message-placeholder nil)
(defvar-local git-islands-message-footer-cookies nil
  "Face remapping cookies styling the commit message footer mode line.")

(defvar git-islands-message-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'git-islands-message-commit)
    (define-key map (kbd "s-<return>") #'git-islands-message-commit)
    (define-key map (kbd "C-c C-p") #'git-islands-message-commit-and-push)
    (define-key map (kbd "s-M-k") #'git-islands-message-commit-and-push)
    (define-key map (kbd "C-c C-a") #'git-islands-message-toggle-amend)
    (define-key map (kbd "C-c C-r") #'git-islands-message-choose-history)
    (define-key map (kbd "M-p") #'git-islands-message-previous)
    (define-key map (kbd "M-n") #'git-islands-message-next)
    (define-key map (kbd "s-0") #'git-islands-commit-toggle)
    map)
  "Keys of the commit message.")

(defun git-islands-message-footer-style (enable)
  "Style the current buffer's mode line as the commit footer when ENABLE."
  (dolist (cookie git-islands-message-footer-cookies)
    (face-remap-remove-relative cookie))
  (setq git-islands-message-footer-cookies nil)
  (when enable
    (let* ((background (and tool-islands-background-function
                            (funcall tool-islands-background-function)))
           (rule (face-foreground 'git-islands-message-rule nil t))
           (spec `(:inherit git-islands-message-footer
                   ,@(when background (list :background background))
                   ,@(when (and (stringp rule)
                                (not (string-prefix-p "unspecified" rule)))
                       (list :overline rule)))))
      (dolist (face '(mode-line mode-line-active mode-line-inactive))
        (push (face-remap-add-relative face spec)
              git-islands-message-footer-cookies)))))

(defun git-islands-message-apply-mode-line ()
  "Apply the mode line for `git-islands-message-layout' in this buffer."
  (if (eq git-islands-message-layout 'footer)
      (progn
        (git-islands-message-footer-style t)
        (setq-local mode-line-format '(:eval (git-islands-message-footer-line))))
    (git-islands-message-footer-style nil)
    (git-islands-set-mode-line)))

(define-derived-mode git-islands-message-mode text-mode "Commit Message"
  "The message of the next commit, below the Commit panel."
  :interactive nil
  (let ((inset (if (display-graphic-p)
                   (tool-islands-space tool-islands-row-inset)
                 " ")))
    (setq-local tab-line-exclude t
                fill-column 72
                ;; Keep the text off the window's edge, as the rows above are.
                line-prefix inset
                wrap-prefix inset
                word-wrap t
                truncate-lines nil
                truncate-partial-width-windows nil
                header-line-format '(:eval (tool-islands-header-line (git-islands-message-header)))))
  (git-islands-message-apply-mode-line)
  ;; Commit messages are edited in monospace so subject/body widths align.
  (face-remap-add-relative 'default 'git-islands-message-text)
  (tool-islands-header-style t)
  (setq-local line-spacing 0.25)
  (add-hook 'after-change-functions #'git-islands-message-update-placeholder nil t)
  ;; Air between the header's rule and the first line in GUI frames.
  (when (display-graphic-p)
    (let ((top (make-overlay 1 1 nil nil t)))
      (overlay-put top 'before-string (propertize "\n" 'line-height 0.5))))
  (git-islands-message-update-placeholder))

(defun git-islands-message-buffer (root)
  "Return ROOT's commit message buffer, creating it if needed."
  (let ((name (format " *commit message: %s*" (abbreviate-file-name root))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory root)
          (git-islands-message-mode)
          (setq git-islands-message-root root)
          (current-buffer)))))

(defun git-islands-message-buffers (&optional root)
  "Return the live commit message buffers, of ROOT only if non-nil."
  (seq-filter (lambda (buffer)
                (with-current-buffer buffer
                  (and (derived-mode-p 'git-islands-message-mode)
                       (or (null root) (equal git-islands-message-root root)))))
              (buffer-list)))

(defun git-islands-message-update-placeholder (&rest _)
  "Show \"Commit Message\" in the empty message, as IntelliJ does."
  (unless (overlayp git-islands-message-placeholder)
    (setq git-islands-message-placeholder (make-overlay 1 1 nil t nil)))
  (overlay-put git-islands-message-placeholder 'before-string
               (when (= (buffer-size) 0)
                 (propertize "Commit Message"
                             'face 'git-islands-message-placeholder
                             'cursor t))))

(defun git-islands-message--space (pixels &optional tty-cols)
  "Return horizontal space of PIXELS in GUI or TTY-COLS columns in TTY."
  (if (display-graphic-p)
      (tool-islands-space pixels)
    (make-string (or tty-cols (if (> pixels 0) 1 0)) ?\s)))

(defun git-islands-message--header-actions ()
  "Return header icon actions: history followed by registered extra actions."
  (cons '("general/history"
          git-islands-message-choose-history
          "Commit Message History (C-c C-r)")
        (seq-filter #'consp git-islands-message-extra-actions)))

(defun git-islands-message--tty-action-label (icon help &optional compact)
  "Return a readable TTY label for an action with ICON and HELP.
COMPACT non-nil returns a shorter form for narrow windows."
  (let* ((word (cond
                ((equal icon "general/history") "History")
                ((equal icon "vcs/push") (if compact "P" "Push…"))
                ((equal icon "vcs/commit") "Commit")
                ((and (stringp help)
                      (string-match "\\`[[:space:]]*\\([^[:space:]()]+\\)" help))
                 (match-string 1 help))
                ((stringp icon) (file-name-base icon))
                (t "Action")))
         (text (if (and compact (> (length word) 1))
                   (upcase (substring word 0 1))
                 word)))
    (concat "[" text "]")))

(defun git-islands-message--action-glyph (icon help &optional compact)
  "Render ICON for a message header action, with a TTY fallback using HELP.
COMPACT non-nil requests a shorter TTY label."
  (cond
   ((and (stringp icon) (get-text-property 0 'display icon))
    icon)
   ((expui-icons-svg-p)
    (expui-icons-icon icon :face 'tool-islands-neutral-icon))
   (t
    (let ((fallback (and (stringp icon)
                         (expui-icons-icon icon :face 'tool-islands-neutral-icon))))
      (if (and (stringp fallback) (not (string-empty-p fallback)))
          fallback
        (propertize (git-islands-message--tty-action-label icon help compact)
                    'face 'tool-islands-neutral-icon))))))

(defun git-islands-message--action-button (entry &optional compact)
  "Return a clickable header button for ENTRY (ICON COMMAND HELP)."
  (pcase-let* ((`(,icon ,command ,help) entry)
               (resolved-icon (if (functionp icon) (funcall icon) icon))
               (resolved-help (if (functionp help) (funcall help) help))
               (pad (if (display-graphic-p)
                        (tool-islands-space tool-islands-toolbar-padding)
                      ""))
               (glyph (git-islands-message--action-glyph
                       resolved-icon resolved-help compact)))
    (when (and command glyph (not (string-empty-p glyph)))
      (tool-islands-header-button command resolved-help pad glyph pad))))

(defun git-islands-message--actions-bar (&optional compact actions)
  "Return the right-aligned action icons for the commit message header.
COMPACT uses shorter TTY labels.  ACTIONS overrides the action list."
  (let* ((buttons (delq nil (mapcar (lambda (entry)
                                      (git-islands-message--action-button entry compact))
                                    (or actions (git-islands-message--header-actions)))))
         (sep (if (display-graphic-p) "" " "))
         (margin (if (display-graphic-p)
                     (tool-islands-space tool-islands-toolbar-margin)
                   " ")))
    (concat (string-join buttons sep) margin)))

(defun git-islands-message--amend-button (label)
  "Return the Amend header control showing LABEL, or checkbox alone if nil."
  (let ((checkbox (tool-islands-checkbox (if git-islands-message-amend 'on 'off))))
    (apply #'tool-islands-header-button
           #'git-islands-message-toggle-amend
           "Amend the last commit (C-c C-a)"
           (if label
               (list checkbox (git-islands-message--space 6 1) label)
             (list checkbox)))))

(defun git-islands-message--at-right (left right)
  "Return LEFT followed by right-aligned RIGHT."
  (if (display-graphic-p)
      (concat left (tool-islands-at-right right (tool-islands-line-end)))
    (let* ((total (window-body-width nil t))
           (gap (max 1 (- total (string-pixel-width left) (string-pixel-width right)))))
      (concat left (make-string gap ?\s) right))))

(defun git-islands-message-header-three-layer ()
  "Return the three-layer commit message header.
Left: Amend last commit (collapsing to Amend or checkbox on narrow panes).
Right: history and registered `git-islands-message-extra-actions'."
  (let* ((graphic (display-graphic-p))
         (lead-px (if (> (tool-islands-line-end-inset) 0)
                      (max 0 (- tool-islands-row-inset 8))
                    tool-islands-row-inset))
         (prefix (if graphic
                     (concat (propertize " " 'face 'header-line
                                         'display (tool-islands-header-space 0))
                             (tool-islands-space lead-px))
                   " "))
         (room (max 0 (- (window-body-width nil t)
                         (if graphic (+ lead-px (tool-islands-line-end-inset) 8 12) 3))))
         (full-amend (git-islands-message--amend-button "Amend last commit"))
         (short-amend (git-islands-message--amend-button "Amend"))
         (bare-amend (git-islands-message--amend-button nil))
         (full-actions (git-islands-message--actions-bar nil))
         (compact-actions (if graphic full-actions
                            (git-islands-message--actions-bar t)))
         (pair
          (cond
           ((<= (+ (string-pixel-width full-amend)
                   (string-pixel-width full-actions))
                room)
            (cons full-amend full-actions))
           ((<= (+ (string-pixel-width short-amend)
                   (string-pixel-width full-actions))
                room)
            (cons short-amend full-actions))
           ((<= (+ (string-pixel-width short-amend)
                   (string-pixel-width compact-actions))
                room)
            (cons short-amend compact-actions))
           (t
            (cons bare-amend compact-actions)))))
    (git-islands-message--at-right (concat prefix (car pair)) (cdr pair))))

(defun git-islands-message-header-compact ()
  "Return the compact message header: Amend, optional extra actions, and buttons.
Commit and Push keeps its label while there is room, as in IntelliJ."
  (let* ((graphic (display-graphic-p))
         (primary (tool-islands-button "Commit" #'git-islands-message-commit "Commit (s-RET)" t))
         (push-label (tool-islands-button "Commit and Push…" #'git-islands-message-commit-and-push
                                          "Commit and Push (s-M-k)"))
         (amend (git-islands-message--amend-button "Amend"))
         (gap (git-islands-message--space 6 1))
         (extras (delq nil (mapcar (lambda (entry)
                                     (git-islands-message--action-button entry (not graphic)))
                                   (seq-filter #'consp git-islands-message-extra-actions))))
         (extra-bar (when extras
                      (concat (string-join extras (if graphic "" " ")) gap)))
         (room (- (window-body-width nil t)
                  (if graphic (+ tool-islands-row-inset (tool-islands-line-end-inset) 24) 4)
                  (string-pixel-width amend)
                  (if extra-bar (string-pixel-width extra-bar) 0)))
         (push (if (> room (+ (string-pixel-width primary) (string-pixel-width push-label)
                              (if graphic 6 1)))
                   push-label
                 (tool-islands-header-button
                  #'git-islands-message-commit-and-push "Commit and Push (s-M-k)"
                  (git-islands-message--action-glyph "vcs/push" "Push…" (not graphic)))))
         (buttons (concat extra-bar primary gap push
                          (if graphic (tool-islands-space tool-islands-toolbar-margin) " ")))
         (prefix (if graphic
                     (concat (propertize " " 'face 'header-line
                                         'display (tool-islands-header-space 0))
                             (tool-islands-space (- tool-islands-row-inset 2)))
                   " ")))
    (git-islands-message--at-right (concat prefix amend) buttons)))

(defun git-islands-message-header ()
  "Return the commit message header for the active `git-islands-message-layout'."
  (if (eq git-islands-message-layout 'footer)
      (git-islands-message-header-three-layer)
    (git-islands-message-header-compact)))

(defvar git-islands-message-button-cache (make-hash-table :test #'equal)
  "Cached SVG images for outlined commit message footer buttons.")

(defun git-islands-message-footer-height ()
  "Return the pixel height of the commit message footer mode line."
  (max (+ (tool-islands-button-height) 10)
       (ceiling (* 1.9 (frame-char-height)))))

(defun git-islands-message--footer-ascent (height bar-height)
  "Return `:ascent' percentage centering HEIGHT in a BAR-HEIGHT row (ascent 75)."
  (max 0 (min 100 (round (* 100.0 (/ (+ (* 0.25 bar-height) (* 0.5 height))
                                     (max 1.0 height)))))))

(defun git-islands-message--button-border (face)
  "Return the SVG border color of FACE as #RRGGBB."
  (let* ((box (face-attribute face :box nil t))
         (color (cond ((stringp box) box)
                      ((listp box) (plist-get box :color))))
         (fallback (if (eq (frame-parameter nil 'background-mode) 'dark)
                       "#5A5D63" "#C7CBD1")))
    (if (and (stringp color) (color-values color))
        (tool-islands-svg-color color)
      fallback)))

(defun git-islands-message-button-image (label primary)
  "Return an outlined rounded-rectangle SVG image for LABEL.
PRIMARY selects `git-islands-message-primary-button' vs
`git-islands-message-button'."
  (let* ((face (if primary 'git-islands-message-primary-button
                 'git-islands-message-button))
         (background (tool-islands-face-color face :background
                                              (tool-islands-card-color)))
         (foreground (tool-islands-face-color face :foreground "#333333"))
         (border (git-islands-message--button-border face))
         (font (face-font 'tool-islands-text))
         (size (if font (aref (font-info font) 2) 13))
         (family (let ((family (face-attribute 'tool-islands-font :family nil t)))
                   (if (stringp family) family "sans-serif")))
         (height (tool-islands-button-height))
         (bar-height (git-islands-message-footer-height))
         (ascent (git-islands-message--footer-ascent height bar-height))
         (radius (min (/ height 2.0) 6))
         (padding tool-islands-button-padding)
         (key (list label background foreground border family size
                    height bar-height radius padding)))
    (or (gethash key git-islands-message-button-cache)
        (puthash
         key
         (let* ((width (+ (string-pixel-width
                           (propertize label 'face 'tool-islands-text))
                          (* 2 padding)))
                (svg (svg-create width height)))
           (svg-rectangle svg 0.5 0.5 (- width 1) (- height 1)
                          :rx radius :ry radius
                          :fill background :stroke border :stroke-width 1)
           (svg-text svg label :x (/ width 2.0) :y (/ height 2.0)
                     :text-anchor "middle" :dominant-baseline "central"
                     :font-family family :font-size size :fill foreground)
           (svg-image svg :ascent ascent :scale 1))
         git-islands-message-button-cache))))

(defun git-islands-message-mode-line-button (action help &rest strings)
  "Return STRINGS as a mode-line button running ACTION, with tooltip HELP.
ACTION is a command, or a function called with the click event; it runs
in the clicked window."
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1]
                (lambda (event)
                  (interactive "e")
                  (when-let* ((window (posn-window (event-start event))))
                    (when (window-live-p window)
                      (select-window window)))
                  (if (commandp action)
                      (call-interactively (setq this-command action))
                    (funcall action event))))
    (define-key map [mode-line mouse-1] #'ignore)
    (propertize (apply #'concat strings)
                'local-map map 'help-echo help 'pointer 'hand
                'mouse-face 'tool-islands-toolbar-hover)))

(defun git-islands-message-footer-button (label action help &optional primary)
  "Return an outlined footer button LABEL running ACTION, with tooltip HELP.
PRIMARY selects `git-islands-message-primary-button'."
  (let ((body (if (expui-icons-svg-p)
                  (propertize label 'display
                              (git-islands-message-button-image label primary))
                (propertize (concat "[" label "]")
                            'face (if primary 'git-islands-message-primary-button
                                    'git-islands-message-button)))))
    (git-islands-message-mode-line-button action help body)))

(defun git-islands-message-footer-icon-button (icon tty-label action help)
  "Return a compact footer icon button for ICON, with TTY-LABEL fallback."
  (let* ((bar-height (git-islands-message-footer-height))
         (icon-ascent (git-islands-message--footer-ascent expui-icons-height bar-height))
         (body (if (expui-icons-svg-p)
                   (concat (tool-islands-space tool-islands-toolbar-padding)
                           (expui-icons-icon icon
                                             :face 'tool-islands-neutral-icon
                                             :ascent icon-ascent)
                           (tool-islands-space tool-islands-toolbar-padding))
                 (propertize (concat "[" tty-label "]")
                             'face 'git-islands-message-button))))
    (git-islands-message-mode-line-button action help body)))

(defun git-islands-message-footer ()
  "Return the commit message footer: outlined Commit and Commit and Push buttons.
Collapses gracefully on narrow windows in both GUI and TTY frames."
  (let* ((graphic (display-graphic-p))
         (bar-height (and graphic (git-islands-message-footer-height)))
         (rule-inset (if graphic 8 0))
         (lead-after (if graphic (max 0 (- tool-islands-row-inset rule-inset)) 1))
         (prefix
          (if graphic
              (concat (propertize " " 'face '(:box nil :overline nil :underline nil)
                                  'display `(space :width (,rule-inset)
                                                   :height (,bar-height)
                                                   :ascent 75))
                      (when (> lead-after 0) (tool-islands-space lead-after)))
            " "))
         (gap (git-islands-message--space 8 1))
         (room (max 0 (- (window-body-width nil t)
                         (if graphic
                             (+ tool-islands-row-inset (tool-islands-line-end-inset)
                                tool-islands-toolbar-margin)
                           2))))
         (commit-full (git-islands-message-footer-button
                       "Commit" #'git-islands-message-commit
                       "Commit (C-c C-c / s-RET)" t))
         (push-full (git-islands-message-footer-button
                     "Commit and Push…" #'git-islands-message-commit-and-push
                     "Commit and Push (C-c C-p / s-M-k)"))
         (push-short (unless graphic
                       (git-islands-message-footer-button
                        "Push…" #'git-islands-message-commit-and-push
                        "Commit and Push (C-c C-p / s-M-k)")))
         (push-compact (git-islands-message-footer-icon-button
                        "vcs/push" "Push"
                        #'git-islands-message-commit-and-push
                        "Commit and Push (C-c C-p / s-M-k)"))
         (commit-compact (git-islands-message-footer-icon-button
                          "vcs/commit" "C"
                          #'git-islands-message-commit
                          "Commit (C-c C-c / s-RET)"))
         (push-tiny (git-islands-message-footer-icon-button
                     "vcs/push" "P"
                     #'git-islands-message-commit-and-push
                     "Commit and Push (C-c C-p / s-M-k)"))
         (pair
          (cond
           ((<= (+ (string-pixel-width commit-full)
                   (string-pixel-width gap)
                   (string-pixel-width push-full))
                room)
            (cons commit-full push-full))
           ((and push-short
                 (<= (+ (string-pixel-width commit-full)
                        (string-pixel-width gap)
                        (string-pixel-width push-short))
                     room))
            (cons commit-full push-short))
           ((<= (+ (string-pixel-width commit-full)
                   (string-pixel-width gap)
                   (string-pixel-width push-compact))
                room)
            (cons commit-full push-compact))
           (t
            (cons commit-compact push-tiny)))))
    (concat prefix (car pair) gap (cdr pair))))

(defun git-islands-message-footer-line ()
  "Return the commit message footer via `git-islands-message-footer-function'."
  (funcall git-islands-message-footer-function (git-islands-message-footer)))

(defun git-islands-message--refresh-appearance (&rest _)
  "Clear cached footer button images and reapply footer face remappings."
  (clrhash git-islands-message-button-cache)
  (dolist (buffer (git-islands-message-buffers))
    (with-current-buffer buffer
      (when (eq git-islands-message-layout 'footer)
        (git-islands-message-footer-style t)))))

(add-hook 'enable-theme-functions #'git-islands-message--refresh-appearance)
(add-hook 'after-setting-font-hook #'git-islands-message--refresh-appearance)

(defun git-islands-message-text ()
  "Return the message without surrounding blank lines."
  (string-trim (buffer-substring-no-properties (point-min) (point-max))))

(defun git-islands-message-set (text)
  "Replace the message with TEXT."
  (erase-buffer)
  (insert (or text ""))
  (goto-char (point-min)))

(defun git-islands-message-toggle-amend ()
  "Amend the last commit, or stop amending it.
Turning Amend on fills an empty message with the last commit's; turning
it off brings back what was typed before."
  (interactive)
  (setq git-islands-message-amend (not git-islands-message-amend))
  (if git-islands-message-amend
      (progn
        (setq git-islands-message-draft (git-islands-message-text))
        (when (string-empty-p git-islands-message-draft)
          (git-islands-message-set (string-trim (or (git-islands-head-message git-islands-message-root) "")))))
    (git-islands-message-set git-islands-message-draft))
  (force-mode-line-update))

(defun git-islands-message-history-step (step)
  "Replace the message with the one STEP places along the history."
  (let ((index (+ git-islands-message-history-index step)))
    (cond ((< index -1) (user-error "End of history"))
          ((>= index (length git-islands-message-history)) (user-error "Beginning of history"))
          (t (setq git-islands-message-history-index index)
             (git-islands-message-set (if (< index 0) "" (nth index git-islands-message-history)))))))

(defun git-islands-message-previous ()
  "Replace the message with an earlier commit's message."
  (interactive)
  (git-islands-message-history-step 1))

(defun git-islands-message-next ()
  "Replace the message with a later commit's message."
  (interactive)
  (git-islands-message-history-step -1))

(defun git-islands-message--history-entries ()
  "Return `git-islands-message-history' as an alist of (LABEL . MESSAGE)."
  (let ((counts (make-hash-table :test #'equal))
        entries)
    (dolist (message git-islands-message-history)
      (let* ((lines (split-string message "\n"))
             (subject (string-trim (or (car lines) "")))
             (base (concat (if (string-empty-p subject) "(empty)" subject)
                           (when (cdr lines) " …")))
             (seen (1+ (gethash base counts 0)))
             (label (if (= seen 1) base (format "%s (%d)" base seen))))
        (puthash base seen counts)
        (push (cons label message) entries)))
    (nreverse entries)))

(defun git-islands-message-choose-history ()
  "Choose a previous commit message from `git-islands-message-history'."
  (interactive)
  (unless git-islands-message-history
    (user-error "No commit message history"))
  (let* ((entries (git-islands-message--history-entries))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action entries string pred))))
         (choice (completing-read "Commit message history: " table nil t))
         (message (cdr (assoc choice entries))))
    (when message
      (setq git-islands-message-history-index
            (or (cl-position message git-islands-message-history :test #'equal) -1))
      (git-islands-message-set message))))

(defun git-islands-message-commit (&optional push)
  "Commit the checked files with this message; then push if PUSH."
  (interactive)
  (let* ((buffer (current-buffer))
         (root git-islands-message-root)
         (text (git-islands-message-text))
         (amend git-islands-message-amend)
         (status (git-islands-status root)))
    (when (string-empty-p text)
      (user-error "Specify commit message"))
    (unless (or amend (seq-some #'git-islands-entry-staged-p (and status (git-islands-status-entries status))))
      (user-error "No changes selected for commit"))
    (message "Committing…")
    (git-islands-commit
     root text amend
     (lambda (code)
       (if (not (zerop code))
           (message "Commit failed; see %s" (buffer-name (magit-process-buffer t)))
         (setq git-islands-message-history
               (cons text (delete text git-islands-message-history)))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq git-islands-message-amend nil
                   git-islands-message-draft nil
                   git-islands-message-history-index -1)
             (git-islands-message-set "")))
         (message "Committed: %s" (car (split-string text "\n")))
         ;; Sets the upstream on a branch's first push.
         (when push (git-islands-push-current root)))
       (git-islands-refresh root)))))

(defun git-islands-message-commit-and-push ()
  "Commit the checked files with this message, then push."
  (interactive)
  (git-islands-message-commit t))

;;;; Tool window

(defun git-islands-commit-window (&optional frame)
  "Return FRAME's window showing a Commit panel, or nil."
  (seq-find (lambda (window)
              (with-current-buffer (window-buffer window)
                (derived-mode-p 'git-islands-commit-mode)))
            (window-list frame 'no-minibuffer)))

(defun git-islands-message-window (&optional frame)
  "Return FRAME's window showing a commit message, or nil."
  (seq-find (lambda (window)
              (with-current-buffer (window-buffer window)
                (derived-mode-p 'git-islands-message-mode)))
            (window-list frame 'no-minibuffer)))

(defun git-islands-commit-show (root)
  "Show ROOT's Commit tool window on the frame's left; return its window."
  (let ((panel (git-islands-commit-buffer root))
        (message (git-islands-message-buffer root)))
    (run-hooks 'git-islands-side-window-hook)
    (let ((window (display-buffer-in-side-window
                   panel `((side . left) (slot . -1) (dedicated . t)
                           (window-width . ,(git-islands-side-width))
                           (window-parameters (no-other-window . t)
                                              (no-delete-other-windows . t))))))
      (display-buffer-in-side-window
       message `((side . left) (slot . 1) (dedicated . t)
                 ,@(unless (get-buffer-window message (selected-frame))
                     `((window-height . ,git-islands-message-window-height)))
                 (window-parameters (no-delete-other-windows . t))))
      ;; One card with the message: the line between them is the divider,
      ;; and the message's status line holds the card's bottom corners.
      (set-window-parameter window 'mode-line-format 'none)
      ;; The echo area growing and shrinking around a popup takes its
      ;; lines from the editor, not from the message.
      (when-let* ((message-window (get-buffer-window message)))
        (window-preserve-size message-window nil t))
      ;; As wide as asked, whatever the frame's width does later.
      (tool-islands-pane-keep window (lambda () (* (git-islands-side-width) (frame-char-width))))
      (git-islands-refresh root)
      (git-islands-message-ensure-height)
      window)))

(defun git-islands-commit-hide (&optional frame)
  "Hide FRAME's Commit tool window."
  (interactive)
  (dolist (window (list (git-islands-message-window frame) (git-islands-commit-window frame)))
    (when (window-live-p window)
      (delete-window window))))

(defun git-islands-commit-sync (frame)
  "Close FRAME's commit message when another window took its panel's place."
  (when (and (git-islands-message-window frame) (not (git-islands-commit-window frame)))
    (delete-window (git-islands-message-window frame))))

;; Also when the panel's window is deleted, which changes no window's buffer.
(add-hook 'window-state-change-functions #'git-islands-commit-sync)

;;;###autoload
(defun git-islands-commit-toggle ()
  "Focus the Commit tool window; hide it when already focused."
  (interactive)
  (if-let* ((window (git-islands-commit-window)))
      (if (memq (selected-window) (list window (git-islands-message-window)))
          (git-islands-commit-hide)
        (select-window window))
    (select-window (git-islands-commit-show (git-islands-popup-root)))))

;;;###autoload
(defun git-islands-message-focus ()
  "Show the Commit tool window and put point in the commit message."
  (interactive)
  (unless (git-islands-message-window)
    (git-islands-commit-show (git-islands-popup-root)))
  (select-window (git-islands-message-window)))

(provide 'git-islands-commit-panel)
;;; git-islands-commit-panel.el ends here
