;;; git-islands-hunk-commit.el --- Commit a single working change -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Build a private index from the captured HEAD.  Only after a successful
;; commit of the expected tree, advance the one real index entry using
;; the same full-preimage check as Stage.  Never rewrite the worktree.

;;; Code:

(require 'git-islands-snapshot)

(declare-function diff-hl-update "diff-hl")
(defvar diff-hl-reference-revision)
(defvar magit-git-environment)
(defvar git-islands-message-history nil)
(defvar git-islands-hunk-committing (make-hash-table :test #'equal)
  "Roots with an outstanding isolated commit.")

(defun git-islands-hunk-proposal (snap h)
  "Apply only H from SNAP to the base text for staging or committing."
  (with-temp-buffer
    (insert (git-islands-snapshot-left snap))
    (pcase-let ((`(,beg . ,end) (git-islands-snapshot-range h t)))
      (delete-region beg end)
      (goto-char beg)
      (insert (git-islands-snapshot-part snap h nil))
      (buffer-string))))

(defun git-islands-hunk-commit-check (snap h)
  "Validate SNAP and H and return the unmodified real index entry."
  (git-islands-snapshot-check snap h)
  (let* ((root (git-islands-snapshot-root snap))
         (path (git-islands-snapshot-path snap))
         (head (git-islands-snapshot-head snap))
         (dir (git-islands-snapshot-gitdir snap)))
    (unless (and head (member (git-islands-snapshot-base snap) '("HEAD" ""))
                 (not (git-islands-snapshot-target snap))
                 (not (getenv "GIT_INDEX_FILE")))
      (user-error "Commit a working change against HEAD or the regular index"))
    (with-current-buffer (git-islands-snapshot-source snap)
      (when (bound-and-true-p diff-hl-reference-revision)
        (user-error "Cannot commit against a custom reference"))
      (when (or (buffer-modified-p) (not (verify-visited-file-modtime (current-buffer)))
                (not (file-regular-p buffer-file-name)) (file-symlink-p buffer-file-name))
        (user-error "Save or reload the file before committing a change")))
    (when (or (git-islands-state root) (file-exists-p (expand-file-name "sequencer" dir))
              (file-exists-p (expand-file-name "index.lock" dir))
              (git-islands-index-busy-p root) (gethash root git-islands-hunk-committing)
              (not (string-empty-p (git-islands-diff-bytes root 0 "ls-files" "-u" "-z"))))
      (user-error "Finish the pending Git operation first"))
    (let* ((entry (git-islands-diff-index root path (git-islands-snapshot-coding snap)))
           (tree (git-islands-diff-bytes root 0 "--literal-pathspecs" "ls-tree" "-z" head "--" path)))
      (unless (and (string-prefix-p (concat (git-islands-index-entry-mode entry) " blob "
                                             (git-islands-index-entry-oid entry) "\t") tree)
                   (equal (git-islands-snapshot-left snap) (git-islands-index-entry-text entry)))
        (user-error "File already staged or renamed. Use the Commit panel"))
      entry)))

(defun git-islands-hunk-commit-sync (snap entry text tree)
  "Advance ENTRY to TEXT only after verifying SNAP's parent and committed TREE."
  (let* ((root (git-islands-snapshot-root snap))
         (head (git-islands-head root))
         (path (git-islands-snapshot-path snap)))
    (condition-case err
        (progn
          (unless (and head tree
                       (equal (git-islands-lines root "show" "-s" "--no-show-signature"
                                                "--format=%P%n%T" head)
                              (list (git-islands-snapshot-head snap) tree)))
            (user-error "HEAD or the commit contents changed"))
          (git-islands-diff-apply-index root path entry text)
          (message "Committed change in %s (%s)" path (substring head 0 8)))
      (error
       ;; A hook or external index writer may have intervened.  Never
       ;; roll back HEAD or discard someone else's newly staged content.
       (display-warning
        'git-islands
        (format "Commit succeeded (HEAD %s). Index sync failed for %s: %s. Inspect git diff --cached before staging again."
                head path (error-message-string err)) :error)))))

(defun git-islands-hunk-commit-start (snap h message)
  "Commit H in SNAP asynchronously with MESSAGE and an isolated index."
  (when (string-blank-p message) (user-error "Enter a commit message"))
  (git-islands-magit)
  (let* ((entry (git-islands-hunk-commit-check snap h))
         (root (git-islands-snapshot-root snap))
         (text (git-islands-hunk-proposal snap h))
         (dir (make-temp-file "git-islands-commit-" t))
         (index (expand-file-name "index" dir))
         (file (expand-file-name "message" dir))
         (env (copy-sequence process-environment))
         tree started)
    (unwind-protect
        (progn
          (git-islands-diff-write-bytes file (encode-coding-string message 'utf-8-unix))
          (with-environment-variables (("GIT_INDEX_FILE" index))
            (git-islands-diff-bytes root 0 "read-tree" (git-islands-snapshot-head snap))
            (git-islands-diff-apply-index root (git-islands-snapshot-path snap) entry text)
            (setq tree (string-trim (git-islands-diff-bytes root 0 "write-tree"))))
          (unless (equal entry (git-islands-hunk-commit-check snap h))
            (user-error "Index changed, reopen the preview"))
          (puthash root dir git-islands-hunk-committing)
          (let ((magit-git-environment (cons (concat "GIT_INDEX_FILE=" index) magit-git-environment)))
            (setq started
                  (git-islands-run-async
                   root (list "commit" "--cleanup=whitespace" "--file" file)
                   (lambda (status)
                     (let ((process-environment env))
                       (unwind-protect
                           (if (zerop status)
                               (progn
                                 (git-islands-hunk-commit-sync snap entry text tree)
                                 (add-to-history 'git-islands-message-history message))
                             (message "Change commit failed. See the Magit process buffer"))
                         (remhash root git-islands-hunk-committing)
                         (delete-directory dir t)
                         (when (buffer-live-p (git-islands-snapshot-source snap))
                           (with-current-buffer (git-islands-snapshot-source snap)
                             (when (bound-and-true-p diff-hl-mode) (diff-hl-update))))
                         (git-islands-refresh root))))))))
      (unless started
        (when (equal dir (gethash root git-islands-hunk-committing))
          (remhash root git-islands-hunk-committing))
        (delete-directory dir t)))))

(provide 'git-islands-hunk-commit)
;;; git-islands-hunk-commit.el ends here
