;;; git-islands-snapshot.el --- Frozen Git comparisons -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; A preview and its full viewer share one pair of texts and the very
;; same hunk objects.  Only an explicitly authorized working copy can
;; receive a confirmed edit.  No diff-hl or child frame dependencies.

;;; Code:

(require 'git-islands-diff)

(defvar git-islands-snapshot-after-revert-hook nil
  "Hook run in the original buffer after reverting a viewer change.")

(defun git-islands-snapshot-revision (root revision)
  "Resolve REVISION to an immutable commit in ROOT."
  (when (and revision (not (equal revision "")))
    (string-trim (git-islands-diff-bytes root 0 "rev-parse" "--verify" "--end-of-options"
                                         (concat revision "^{commit}")))))

(defun git-islands-snapshot-text (buffer)
  "Return the complete text of BUFFER without display properties."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun git-islands-snapshot-compare (left right)
  "Compute the hunks between strings LEFT and RIGHT."
  (with-temp-buffer
    (insert left)
    (let ((a (current-buffer)))
      (with-temp-buffer
        (insert right)
        (git-islands-diff-texts a (current-buffer))))))

(defun git-islands-snapshot-old-path (root path)
  "Find a confirmed rename or addition of PATH when HEAD has no such file."
  (let ((rows (split-string
               (decode-coding-string
                (git-islands-diff-bytes root 0 "status" "--porcelain=v1" "-z" "-uno" "--renames")
                'utf-8-unix) "\0" t)))
    (catch 'found
      (while rows
        (let* ((row (pop rows))
               (kind (aref row 0))
               (old (and (or (memq kind '(?R ?C)) (memq (aref row 1) '(?R ?C))) (pop rows))))
          (when (equal path (substring row 3))
            (cond (old (throw 'found old))
                  ((eq kind ?A) (throw 'found nil))))))
      (user-error "Cannot determine original path for %s" path))))

(defun git-islands-snapshot-label (rev)
  "Display name of REV."
  (cond ((null rev) "Working copy") ((equal rev "") "Index") (t rev)))

(cl-defun git-islands-snapshot-capture (buffer base &key target writable stage origin)
  "Compare BASE to BUFFER, or to TARGET for a reference layer.
An empty revision denotes the index.  WRITABLE and STAGE are upper
bounds on working-copy actions.  ORIGIN identifies the owning integration."
  (unless (and (buffer-live-p buffer) (stringp base))
    (user-error "Expected a live file buffer and a Git revision"))
  (let* ((source (or (buffer-base-buffer buffer) buffer))
         (file (or (buffer-file-name source) (user-error "No file to compare")))
         (root (and (not (file-remote-p file)) (git-islands-root (file-name-directory file))))
         (path (if root (file-relative-name file root) (user-error "Expected a local Git file")))
         (tick (buffer-chars-modified-tick source))
         (coding (buffer-local-value 'buffer-file-coding-system source))
         (head (git-islands-head root))
         (rev (if (equal base "HEAD") head (git-islands-snapshot-revision root base)))
         (end (git-islands-snapshot-revision root target))
         (index (when (or (equal base "") (equal target ""))
                  (git-islands-diff-index root path coding)))
         (version
          (cond ((equal base "") (cons (git-islands-index-entry-text index)
                                       (git-islands-index-entry-coding index)))
                ((and (equal base "HEAD")
                      (or (not head)
                          (string-empty-p (git-islands-diff-bytes
                                           root 0 "--literal-pathspecs" "ls-tree" "-z" head "--" path))))
                 (let ((old (git-islands-snapshot-old-path root path)))
                   (git-islands-diff-read-version root (and old head) old coding)))
                (t (git-islands-diff-read-version root rev path coding))))
         (right (cond (end (car (git-islands-diff-read-version root end path coding)))
                      (target (git-islands-index-entry-text index))
                      (t (git-islands-snapshot-text source))))
         (write (and writable (not target) (cdr version)
                     (not (buffer-local-value 'buffer-read-only source))
                     (not (buffer-local-value 'buffer-read-only buffer))))
         (snapshot (git-islands-snapshot-create
                    :root root :path path :file (file-truename file)
                    :gitdir (git-islands-gitdir root) :source source :tick tick :coding coding
                    :base base :rev rev :head head :target target :end end :index index
                    :left (car version) :right right :writable write :origin origin
                    :stage (and write stage (equal base ""))
                    :hunks (git-islands-snapshot-compare (car version) right))))
    (git-islands-snapshot-check snapshot)
    snapshot))

(defun git-islands-snapshot-check (snapshot &optional hunk)
  "Reject stale SNAPSHOT data or unauthorized edits of HUNK."
  (let* ((root (git-islands-snapshot-root snapshot))
         (path (git-islands-snapshot-path snapshot))
         (source (git-islands-snapshot-source snapshot))
         (base (git-islands-snapshot-base snapshot))
         (index (git-islands-snapshot-index snapshot)))
    (unless (and (buffer-live-p source) (buffer-file-name source)
                 (or (not (git-islands-snapshot-valid-p snapshot))
                     (funcall (git-islands-snapshot-valid-p snapshot)))
                 (equal (file-truename (buffer-file-name source)) (git-islands-snapshot-file snapshot))
                 (equal (file-truename (expand-file-name path root)) (git-islands-snapshot-file snapshot))
                 (equal (git-islands-snapshot-gitdir snapshot) (git-islands-gitdir root))
                 (equal (git-islands-snapshot-head snapshot) (git-islands-head root))
                 (or (equal base "HEAD")
                     (equal (git-islands-snapshot-rev snapshot) (git-islands-snapshot-revision root base)))
                 (equal (git-islands-snapshot-end snapshot)
                        (git-islands-snapshot-revision root (git-islands-snapshot-target snapshot)))
                 (eq (buffer-local-value 'buffer-file-coding-system source)
                     (git-islands-snapshot-coding snapshot))
                 (if index
                     (equal index (git-islands-diff-index root path (git-islands-snapshot-coding snapshot)))
                   (string-empty-p (git-islands-diff-bytes root 0 "--literal-pathspecs" "ls-files"
                                                           "-u" "-z" "--" path)))
                 (= (buffer-chars-modified-tick source) (git-islands-snapshot-tick snapshot)))
      (user-error "Source or Git base changed. Reopen the comparison"))
    (when hunk
      (unless (and (git-islands-snapshot-writable snapshot)
                   (memq hunk (git-islands-snapshot-hunks snapshot)))
        (user-error "This change is read-only or stale"))
      (with-current-buffer source (barf-if-buffer-read-only)))))

(defun git-islands-snapshot-match (snapshot line)
  "Return the unique Git hunk at absolute right-side LINE, including deletions."
  (let ((hits (seq-filter (lambda (h)
                            (let ((span (git-islands-diff-side-lines h nil)))
                              (<= (car span) line (cdr span))))
                          (git-islands-snapshot-hunks snapshot))))
    (and (length= hits 1) (car hits))))

(defun git-islands-snapshot-range (hunk left)
  "Return the character range of HUNK in the current buffer."
  (let* ((line (if left (git-islands-hunk-left-start hunk) (git-islands-hunk-right-start hunk)))
         (count (if left (git-islands-hunk-left-count hunk) (git-islands-hunk-right-count hunk)))
         (start (git-islands-diff-line-position (if (zerop count) (1+ line) line))))
    (cons start (if (zerop count) start (git-islands-diff-line-position (+ line count))))))

(defun git-islands-snapshot-ranges (text hunks left)
  "Index TEXT once so preview navigation only copies requested lines."
  (let ((ranges (make-hash-table :test #'eq)) (line 1))
    (with-temp-buffer
      (insert text)
      (goto-char 1)
      (dolist (h hunks)
        (let ((first (car (git-islands-diff-side-lines h left)))
              (count (if left (git-islands-hunk-left-count h) (git-islands-hunk-right-count h))))
          (forward-line (- first line))
          (let ((start (1- (point))))
            (forward-line count)
            (puthash h (cons start (1- (point))) ranges))
          (setq line (+ first count)))))
    ranges))

(defun git-islands-snapshot-part (snapshot hunk left)
  "Extract HUNK from the LEFT or right text of SNAPSHOT, preserving EOF."
  (let* ((text (if left (git-islands-snapshot-left snapshot) (git-islands-snapshot-right snapshot)))
         (ranges (if left (git-islands-snapshot-left-ranges snapshot)
                   (git-islands-snapshot-right-ranges snapshot))))
    (unless ranges
      (setq ranges (git-islands-snapshot-ranges text (git-islands-snapshot-hunks snapshot) left))
      (if left (setf (git-islands-snapshot-left-ranges snapshot) ranges)
        (setf (git-islands-snapshot-right-ranges snapshot) ranges)))
    (let ((bounds (or (gethash hunk ranges) (user-error "Stale change"))))
      (substring text (car bounds) (cdr bounds)))))

(defun git-islands-snapshot-revert (snapshot hunk guard)
  "Confirm and undo HUNK in SNAPSHOT's source.  Recheck GUARD before editing."
  (git-islands-snapshot-check snapshot hunk)
  (let ((use-dialog-box nil)
        (before (git-islands-snapshot-part snapshot hunk t))
        (after (git-islands-snapshot-part snapshot hunk nil)))
    (when (y-or-n-p (format "Revert change %d in %s to %s? "
                            (1+ (seq-position (git-islands-snapshot-hunks snapshot) hunk #'eq))
                            (git-islands-snapshot-path snapshot)
                            (git-islands-snapshot-label (git-islands-snapshot-base snapshot))))
      (git-islands-snapshot-check snapshot hunk)
      (funcall guard)
      (with-current-buffer (git-islands-snapshot-source snapshot)
        (save-restriction
          (widen)
          (pcase-let ((`(,start . ,end) (git-islands-snapshot-range hunk nil)))
            (unless (equal after (buffer-substring-no-properties start end))
              (user-error "Source no longer matches this change"))
            (undo-boundary)
            (save-excursion
              (atomic-change-group
                (goto-char start)
                (delete-region start end)
                (insert before)))
            (undo-boundary))))
      t)))

(defun git-islands-snapshot-revert-view (session hunk)
  "Revert HUNK and refresh the private panes of SESSION."
  (let* ((snapshot (git-islands-diff-session-snapshot session))
         (source (git-islands-snapshot-source snapshot))
         (range (git-islands-diff-session-range session))
         (original (if range (git-islands-range-original range) hunk))
         (ordinal (seq-position (git-islands-snapshot-hunks snapshot) hunk #'eq)))
    (when (git-islands-snapshot-revert snapshot original
                                      (lambda () (git-islands-diff-validate session hunk)))
      (let (done)
        (unwind-protect
            (progn
              (with-current-buffer source
                (run-hooks 'git-islands-snapshot-after-revert-hook))
              (if range
                  (git-islands-diff-close session)
                (setf (git-islands-snapshot-tick snapshot) (buffer-chars-modified-tick source)
                      (git-islands-snapshot-right snapshot) (git-islands-snapshot-text source))
                (with-current-buffer (git-islands-diff-session-right session)
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert (git-islands-snapshot-right snapshot))
                    (set-buffer-modified-p nil)))
                (setf (git-islands-snapshot-left-ranges snapshot) nil
                      (git-islands-snapshot-right-ranges snapshot) nil
                      (git-islands-diff-session-left-tick session) nil
                      (git-islands-snapshot-hunks snapshot)
                      (git-islands-snapshot-compare (git-islands-snapshot-left snapshot)
                                                    (git-islands-snapshot-right snapshot)))
                (if-let* ((hunks (git-islands-snapshot-hunks snapshot)))
                    (progn
                      (git-islands-diff-refresh session)
                      (git-islands-diff-focus session (or (nth ordinal hunks) (car (last hunks))) nil))
                  (git-islands-diff-close session)))
              (setq done t))
          (unless done
            (git-islands-diff-close session)
            (message "Change reverted. Refresh failed, undo in the source buffer")))))))

(defun git-islands-snapshot-excerpt (text hunk left offset)
  "Cut TEXT around HUNK on side LEFT, skipping OFFSET lines."
  (with-temp-buffer
    (insert text)
    (let ((start (git-islands-diff-line-position (1+ offset))))
      (goto-char (cdr (git-islands-snapshot-range hunk left)))
      (forward-line 1)
      (buffer-substring-no-properties start (point)))))

(defun git-islands-snapshot-focus (hunk)
  "Translate HUNK to excerpt coordinates with one leading context line."
  (let* ((local (copy-git-islands-hunk hunk))
         (lo (max 0 (- (car (git-islands-diff-side-lines hunk t)) 2)))
         (ro (max 0 (- (car (git-islands-diff-side-lines hunk nil)) 2))))
    (cl-decf (git-islands-hunk-left-start local) lo)
    (cl-decf (git-islands-hunk-right-start local) ro)
    (make-git-islands-range :original hunk :local local :left-offset lo :right-offset ro)))

;;;###autoload
(cl-defun git-islands-diff-show-snapshot (snapshot &key line hunk overview range)
  "Open SNAPSHOT at HUNK or absolute LINE.
OVERVIEW skips selection and disables writes.
RANGE limits a unique selection to one change and one line of context."
  (when (or (frame-parent) (window-dedicated-p) (window-parameter nil 'window-side)
            (frame-parameter nil 'git-islands-merge) (frame-parameter nil 'git-islands-diff))
    (user-error "Close any comparison or merge and use an editor window"))
  (git-islands-snapshot-check snapshot)
  (let* ((copy (copy-git-islands-snapshot snapshot))
         (hunks (git-islands-snapshot-hunks copy))
         (match (and line (git-islands-snapshot-match copy line)))
         (chosen (unless overview (or hunk match)))
         (focus (and range chosen (git-islands-snapshot-focus chosen)))
         (left (git-islands-snapshot-left copy))
         (right (git-islands-snapshot-right copy)))
    (unless hunks (user-error "No differences"))
    (when (and hunk (or (not (memq hunk hunks)) (and line (not (eq hunk match)))))
      (user-error "Change does not belong to this comparison"))
    (unless chosen (setf (git-islands-snapshot-writable copy) nil))
    (git-islands-diff-open
     (git-islands-snapshot-root copy) (git-islands-snapshot-path copy) nil
     (git-islands-snapshot-label (git-islands-snapshot-base copy)) nil
     (git-islands-snapshot-label (git-islands-snapshot-target copy)) nil
     (cons (if focus (git-islands-snapshot-excerpt left chosen t (git-islands-range-left-offset focus))
             left) t)
     (if focus (git-islands-snapshot-excerpt right chosen nil (git-islands-range-right-offset focus))
       right)
     nil nil nil copy (if focus (git-islands-range-local focus) chosen) (unless focus line) focus)))

(provide 'git-islands-snapshot)
;;; git-islands-snapshot.el ends here
