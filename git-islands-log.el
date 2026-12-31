;;; git-islands-log.el --- IntelliJ's Git Log tool window -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; The Git tool window along the frame's bottom: branches on the
;; left, the commit table with its graph in the middle and the selected
;; commit's changed files and message on the right.  The header holds
;; IntelliJ's filters: branch, user, date, path and text.
;;
;; Commits are read a page at a time with `git log --date-order' and drawn
;; as they arrive; scrolling near the end reads the next page.  Rows are
;; plain text with their graph image and the fitted subject added only
;; where they are shown, so long histories stay cheap.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'jit-lock)
(require 'magit-section)
(require 'git-islands-core)
(require 'git-islands-faces)
(require 'git-islands-tree)
(require 'git-islands-log-graph)
(require 'git-islands-branches)
(require 'git-islands-diff)
(require 'git-islands-merge)

(declare-function magit-show-commit "magit-diff" (rev &optional args files module))
(declare-function magit-diff-range "magit-diff" (rev-or-range &optional args files))
(declare-function magit-rebase-interactive "magit-sequence" (commit args))
(declare-function magit-rebase-reword-commit "magit-sequence" (commit args))
(declare-function magit-commit-reword "magit-commit" (&optional args override-date))

;;;; Commits

(cl-defstruct (git-islands-commit (:constructor git-islands-commit-create))
  "A commit as the log lists it."
  hash parents author email time refs subject row)

(defconst git-islands-log-format "%H%x1f%P%x1f%an%x1f%ae%x1f%at%x1f%D%x1f%s%x1e"
  "Fields of a commit, separated by US, each commit ended by RS.")

(defun git-islands-log-parse-record (record)
  "Return the commit RECORD describes, or nil if it is blank."
  (let ((fields (split-string (string-trim-left record "\n") "\x1f")))
    (when (>= (length fields) 7)
      (pcase-let ((`(,hash ,parents ,author ,email ,time ,refs . ,subject) fields))
        (git-islands-commit-create
         :hash hash :parents (split-string parents " " t)
         :author author :email email :time (string-to-number time)
         :refs (unless (string-empty-p refs) (split-string refs ", " t))
         ;; A subject may itself hold a US character.
         :subject (string-join subject "\x1f"))))))

(defun git-islands-log-date (time)
  "Return TIME as IntelliJ's log shows it: Today, Yesterday or the date."
  (let* ((day (lambda (time) (format-time-string "%Y%m%d" time)))
         (now (current-time)))
    (cond ((equal (funcall day time) (funcall day now))
           (format-time-string "Today %H:%M" time))
          ((equal (funcall day time) (funcall day (time-subtract now 86400)))
           (format-time-string "Yesterday %H:%M" time))
          (t (format-time-string "%Y/%m/%d %H:%M" time)))))

;;;; Faces

(defface git-islands-ref-label '((t :inherit tool-islands-dim :height 0.9))
  "Names of the branches and tags at a commit: quiet, a size below the subject."
  :group 'git-islands)

(defface git-islands-ref-head
  '((((background dark)) :foreground "#E5A33F") (t :foreground "#B87A00"))
  "Icon of the checked-out branch."
  :group 'git-islands)

(defface git-islands-ref-local
  '((((background dark)) :foreground "#73BD79") (t :foreground "#1F7A35"))
  "Icon of local branches."
  :group 'git-islands)

(defface git-islands-ref-remote
  '((((background dark)) :foreground "#B08FDB") (t :foreground "#7A4FB8"))
  "Icon of remote branches."
  :group 'git-islands)

(defface git-islands-ref-tag
  '((((background dark)) :foreground "#868A91") (t :foreground "#6C707E"))
  "Icon of tags."
  :group 'git-islands)

(defconst git-islands-log-ref-gap 16
  "Pixels between a row's labels and the author's column.")

(defvar git-islands-log-ref-limit 3
  "Most branch labels a row shows; the rest are counted, as +N.")

(defvar git-islands-log-ref-width 32
  "Most characters of a row's branch label; a longer one ends in an ellipsis.")

(defun git-islands-log-refs-parse (refs)
  "Return REFS, full names as `git log --decorate=full' lists them, as labels.
Each label is (KIND TEXT FACES).  KIND is `head', `local', `remote' or
`tag'.  As in IntelliJ, a local branch takes in the remote branches of
its name at the same commit, as \"origin & main\", and FACES color its
icon, the remotes' first; every tag is in one label; remotes' HEAD is
left out."
  (let (head detached locals remotes tags)
    (dolist (ref refs)
      (cond ((string-prefix-p "HEAD -> refs/heads/" ref)
             (setq head (substring ref 19)))
            ((equal ref "HEAD") (setq detached t))
            ((string-prefix-p "tag: refs/tags/" ref) (push (substring ref 15) tags))
            ((string-prefix-p "refs/heads/" ref) (push (substring ref 11) locals))
            ((string-match "\\`refs/remotes/\\([^/]+\\)/\\(.+\\)\\'" ref)
             (unless (equal (match-string 2 ref) "HEAD")
               (push (cons (match-string 2 ref) (match-string 1 ref)) remotes)))))
    (setq remotes (nreverse remotes))
    (append
     (when detached (list (list 'head "HEAD" '(git-islands-ref-head))))
     (mapcar (lambda (local)
               (let ((own (seq-filter (lambda (remote) (equal (car remote) local)) remotes)))
                 (setq remotes (seq-difference remotes own))
                 (list (if (equal local head) 'head 'local)
                       (mapconcat #'identity (append (mapcar #'cdr own) (list local)) " & ")
                       (append (make-list (length own) 'git-islands-ref-remote)
                               (list (if (equal local head) 'git-islands-ref-head
                                       'git-islands-ref-local))))))
             (append (and head (list head)) (nreverse locals)))
     (mapcar (lambda (remote)
               (list 'remote (concat (cdr remote) "/" (car remote)) '(git-islands-ref-remote)))
             remotes)
     (when tags
       (list (list 'tag (string-join (nreverse tags) ", ") '(git-islands-ref-tag)))))))

(defvar git-islands-log-ref-icons (make-hash-table :test #'equal)
  "Label icons by their colors and height.")

(defconst git-islands-log-tag-path
  "M13.4495 7.5001L7.01028 13.9394C6.81502 14.1347 6.49843 14.1347 6.30317 13.9394\
L2.06053 9.69679C1.86527 9.50152 1.86527 9.18494 2.06053 8.98968L8.49978 2.55035\
C8.61106 2.43907 8.76824 2.38667 8.92404 2.40893L12.6363 2.93926\
C12.8563 2.97069 13.0292 3.14354 13.0606 3.36352L13.5909 7.07584\
C13.6132 7.23163 13.5608 7.38882 13.4495 7.5001Z"
  "Outline of a label in a 16-unit square, as IntelliJ's TagPainter draws it.")

(defun git-islands-log-ref-icon (faces)
  "Return the label icon in FACES' colors, the last one in front.
As IntelliJ's log draws it: one price tag per color, each shifted right
of the one behind and cut out of it by a thin gap; the front one has a
dot.  A branch with its remote is two tags, as \"origin & main\"."
  (let* ((colors (mapcar (lambda (face) (tool-islands-face-color face :foreground "#6C707E"))
                         faces))
         (size (min 16 (frame-char-height)))
         (key (list colors size)))
    (or (gethash key git-islands-log-ref-icons)
        (puthash
         key
         (let* ((count (length colors))
                (scale (/ size 16.0))
                ;; IntelliJ's label unit: a tag is 6.25 of them wide.
                (unit (/ size 6.25))
                (width (round (* (+ 6.25 (* 2 (1- count))) unit)))
                (tag (lambda (offset attributes)
                       (format "<path transform='translate(%.2f 0) scale(%.4f)' d='%s' %s/>"
                               offset scale git-islands-log-tag-path attributes))))
           (tool-islands-image-string
            (concat
             (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>"
                     width size)
             ;; Each tag but the front one is cut where the next one lies,
             ;; and a little to its left for the gap.
             (mapconcat
              (lambda (index)
                (let ((offset (* 2 index unit)))
                  (concat
                   (when (< index (1- count))
                     (format "<mask id='m%d'><rect width='%d' height='%d' fill='white'/>%s%s</mask>"
                             index width size
                             (funcall tag (- (* 2 (1+ index) unit) (sqrt 2))
                                      "fill='black' stroke='black' stroke-width='1'")
                             (funcall tag (* 2 (1+ index) unit)
                                      "fill='black' stroke='black' stroke-width='1'")))
                   (funcall tag offset
                            (format "fill='none' stroke='%s' stroke-width='1' stroke-linejoin='round' %s"
                                    (nth index colors)
                                    (if (< index (1- count)) (format "mask='url(#m%d)'" index) "")))
                   (when (= index (1- count))
                     (format "<circle cx='%.2f' cy='%.2f' r='%.2f' fill='%s'/>"
                             (+ offset (* 10.5 scale)) (* 5.5 scale) scale (nth index colors))))))
              (number-sequence 0 (1- count)) "")
             "</svg>")))
         git-islands-log-ref-icons))))

(defun git-islands-log-ref-labels (refs &optional full)
  "Return REFS, as `git log --decorate=full' lists them, as labels to show.
In a row, tags show their icon alone and long or many branches are cut
short; with FULL every name shows in full, as the details pane does."
  (let* ((labels (git-islands-log-refs-parse refs))
         (branches (seq-remove (lambda (label) (eq (car label) 'tag)) labels))
         (tags (seq-filter (lambda (label) (eq (car label) 'tag)) labels))
         (shown (if full branches (seq-take branches git-islands-log-ref-limit)))
         (hidden (- (length branches) (length shown)))
         (gap (tool-islands-space 10)))
    (mapconcat
     #'identity
     (append
      (mapcar (pcase-lambda (`(,_ ,text ,faces))
                (propertize
                 (concat (git-islands-log-ref-icon faces)
                         (tool-islands-space 4)
                         (propertize (if full text
                                       (truncate-string-to-width text git-islands-log-ref-width
                                                                 nil nil "…"))
                                     'face 'git-islands-ref-label))
                 'help-echo text))
              shown)
      (when (> hidden 0)
        (list (propertize (format "+%d" hidden) 'face 'git-islands-ref-label
                          'help-echo (mapconcat #'cadr (nthcdr (length shown) branches) "\n"))))
      (mapcar (pcase-lambda (`(,_ ,text ,faces))
                (concat (propertize (git-islands-log-ref-icon faces) 'help-echo text)
                        (when full
                          (concat (tool-islands-space 4)
                                  (propertize text 'face 'git-islands-ref-label)))))
              tags))
     gap)))

;;;; Local changes

;; Keep the working tree out of pagination, range selection and hash commands.
(cl-defstruct (git-islands-working-tree (:constructor git-islands-working-tree-create))
  groups)

(cl-defstruct (git-islands-local (:constructor git-islands-local-create))
  kind label face entries)

(defface git-islands-log-unstaged
  '((((background dark)) :foreground "#91AFD5")
    (t :foreground "#466A95"))
  "Unstaged count in the working tree row."
  :group 'git-islands)

(defface git-islands-log-staged
  '((((background dark)) :foreground "#91BF9C")
    (t :foreground "#42765A"))
  "Staged count in the working tree row."
  :group 'git-islands)

;;;; Table buffer

(defvar git-islands-log-page 1000 "Commits read at a time.")
(defvar git-islands-log-author-width 150 "Pixel width of the author column.")
(defvar git-islands-log-date-width 130 "Pixel width of the date column.")

(defvar-local git-islands-log-root nil "Repository the log lists.")
(defvar-local git-islands-log-filters nil
  "The log's filters, a plist of :branch, :user, :since, :path and :text.")
(defvar-local git-islands-log-locals nil "Local change groups above the history.")
(defvar-local git-islands-log-graph nil "Lanes after the commits listed so far.")
(defvar-local git-islands-log-count 0 "Commits listed so far.")
(defvar-local git-islands-log-columns 1 "Lanes the graph column is wide.")
(defvar-local git-islands-log-process nil
  "Process reading the next page, until its sentinel has run, or nil.
A process can exit before Emacs has read all its output, so whether it
is live does not tell whether the page is in.")
(defvar-local git-islands-log-partial "" "Output of the last record not read whole.")
(defvar-local git-islands-log-done nil "Non-nil once every commit is listed.")
(defvar-local git-islands-log-head nil "The checked-out commit.")
(defvar-local git-islands-log-select nil "Commit to select once it is listed.")
(defvar-local git-islands-log-shown nil
  "Working tree, commit or list of commits selected for the details pane.")
(defvar-local git-islands-log-marked nil
  "Hashes of the selected commits when several are, or nil.
Nil selects the commit at `git-islands-log-row' alone.")
(defvar-local git-islands-log-anchor nil "Hash a range selection extends from.")
(defvar-local git-islands-log-row nil "Start of the last explicitly selected row.")
(defvar-local git-islands-log-command-row nil
  "Row at the start of a command, before it can move point.")
(defvar-local git-islands-log-details-timer nil "Pending update of the details pane.")
(defvar-local git-islands-log-generation 0
  "Bumped by every reload, so output of an older process is ignored.")

(defvar git-islands-log-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'git-islands-log-show-commit)
    (define-key map (kbd "<double-mouse-1>") #'git-islands-log-show-commit)
    (define-key map (kbd "<mouse-3>") #'git-islands-log-actions-menu)
    (define-key map (kbd "S-<down>") #'git-islands-log-extend-down)
    (define-key map (kbd "S-<up>") #'git-islands-log-extend-up)
    ;; Not the default font menu or region: the release selects.
    (define-key map (kbd "s-<down-mouse-1>") #'ignore)
    (define-key map (kbd "S-<down-mouse-1>") #'ignore)
    (define-key map (kbd "s-<mouse-1>") #'git-islands-log-mouse-toggle)
    (define-key map (kbd "S-<mouse-1>") #'git-islands-log-mouse-extend)
    (define-key map (kbd "x") #'git-islands-log-actions)
    (define-key map (kbd "w") #'git-islands-log-copy-hash)
    (define-key map (kbd "b") #'git-islands-log-filter-branch)
    (define-key map (kbd "u") #'git-islands-log-filter-user)
    (define-key map (kbd "d") #'git-islands-log-filter-date)
    (define-key map (kbd "P") #'git-islands-log-filter-path)
    (define-key map (kbd "/") #'git-islands-log-filter-text)
    (define-key map (kbd "C") #'git-islands-log-clear-filters)
    (define-key map (kbd "g") #'git-islands-log-reload)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "TAB") #'git-islands-log-focus-details)
    (define-key map (kbd "q") #'git-islands-log-hide)
    map)
  "Keys of the commit table.")

(define-derived-mode git-islands-log-mode special-mode "Git Log"
  "The commits of a repository, with their graph."
  :interactive nil
  (tool-islands-view-setup)
  (setq-local buffer-undo-list t
              line-prefix (tool-islands-row-prefix 0)
              header-line-format '(:eval (tool-islands-header-line (git-islands-log-header)))
              tool-islands-selected-rows-function #'git-islands-log-selected-rows)
  (git-islands-set-mode-line)
  ;; Rows fit their subjects themselves, where they are shown.
  (remove-hook 'window-size-change-functions #'tool-islands-fit-rows t)
  (remove-hook 'window-buffer-change-functions #'tool-islands-fit-rows t)
  (jit-lock-register #'git-islands-log-fontify)
  (setq-local tool-islands-refit-function #'git-islands-log-resized)
  (add-hook 'window-size-change-functions #'git-islands-log-resized nil t)
  (add-hook 'window-scroll-functions #'git-islands-log-scrolled nil t)
  (add-hook 'pre-command-hook #'git-islands-log-before-command nil t)
  (add-hook 'post-command-hook #'git-islands-log-after-command nil t)
  (add-hook 'kill-buffer-hook #'git-islands-log-stop nil t)
  (add-hook 'kill-buffer-hook (lambda () (git-islands-unwatch git-islands-log-root)) nil t))

(defun git-islands-log-buffer (root)
  "Return the log of ROOT, creating it if needed."
  (let ((name (format " *git log: %s*" (abbreviate-file-name root))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory root)
          (git-islands-log-mode)
          (setq git-islands-log-root root
                ;; The current branch, as the branches pane first selects.
                git-islands-log-filters (list :branch "HEAD"))
          (git-islands-watch root)
          (git-islands-log-reload t)
          (current-buffer)))))

(defun git-islands-log-graph-p ()
  "Return non-nil if the log draws its graph.
Filtering by user or text leaves gaps the graph cannot join."
  (not (or (plist-get git-islands-log-filters :user) (plist-get git-islands-log-filters :text))))

(defun git-islands-log-args (skip)
  "Return the arguments of `git log' reading a page after SKIP commits."
  (let ((filters git-islands-log-filters))
    (append
     ;; By date, as IntelliJ's log, so branches made lately show near the
     ;; top; children still come before their parents.  Full ref names
     ;; tell local branches from remote ones.
     (list "log" "--date-order" "--decorate=full" (concat "--format=" git-islands-log-format)
           "-n" (number-to-string git-islands-log-page) "--skip" (number-to-string skip))
     (when-let* ((user (plist-get filters :user))) (list (concat "--author=" user)))
     (when-let* ((text (plist-get filters :text)))
       (list "--regexp-ignore-case" "--fixed-strings" (concat "--grep=" text)))
     (when-let* ((since (plist-get filters :since))) (list (concat "--since=" since)))
     ;; Rewrite parents through the commits a path leaves out.
     (when (plist-get filters :path) (list "--parents"))
     (if-let* ((branch (plist-get filters :branch)))
         (list branch)
       (list "--branches" "--remotes" "--tags" "HEAD"))
     (when-let* ((path (plist-get filters :path))) (list "--" path)))))

(defun git-islands-log-cancel-details ()
  "Cancel a delayed or in-flight read for the previous selection."
  (when git-islands-log-details-timer
    (cancel-timer git-islands-log-details-timer)
    (setq git-islands-log-details-timer nil))
  (when-let* ((root git-islands-log-root)
              (details (get-buffer (git-islands-log-details-name root))))
    (with-current-buffer details (git-islands-details-stop))))

(defun git-islands-log-local-groups (status)
  "Group STATUS by the two sides of the index, respecting the log filters."
  (let ((branch (plist-get git-islands-log-filters :branch))
        (path (plist-get git-islands-log-filters :path))
        conflicts unstaged staged untracked)
    (when (and status
               (or (null branch) (equal branch "HEAD")
                   (equal branch (git-islands-status-branch status)))
               (not (or (plist-get git-islands-log-filters :user)
                        (plist-get git-islands-log-filters :since)
                        (plist-get git-islands-log-filters :text))))
      ;; The Commit panel updates the shared status entries optimistically.
      ;; Keep each side's status independent until Git confirms the change.
      (dolist (entry (git-islands-status-entries status))
        (when (or (member path '(nil "." "./"))
                  (equal path (git-islands-entry-path entry))
                  (string-prefix-p (file-name-as-directory path) (git-islands-entry-path entry)))
          (pcase (git-islands-entry-kind entry)
            ('unmerged (push (copy-git-islands-entry entry) conflicts))
            ('untracked (push (copy-git-islands-entry entry) untracked))
            ('changed
             (when (git-islands-entry-staged-p entry)
               (let ((index (copy-git-islands-entry entry)))
                 (setf (git-islands-entry-worktree index) ?.)
                 (push index staged)))
             (when (git-islands-entry-unstaged-p entry)
               ;; A staged rename or addition can have further edits at
               ;; its new path.  Compare those against that index path.
               (let ((work (copy-git-islands-entry entry)))
                 (setf (git-islands-entry-index work) ?.)
                 (unless (memq (git-islands-entry-worktree work) '(?R ?C))
                   (setf (git-islands-entry-orig work) nil))
                 (push work unstaged)))))))
      (cl-flet ((group (kind label face entries)
                  (when entries
                    (git-islands-local-create :kind kind :label label :face face
                                              :entries (nreverse entries)))))
        (delq nil (list (group 'conflicts "Conflicts" 'git-islands-conflict conflicts)
                        (group 'unstaged "Unstaged" 'git-islands-log-unstaged unstaged)
                        (group 'staged "Staged" 'git-islands-log-staged staged)
                        (group 'untracked "Untracked" 'tool-islands-dim untracked)))))))

(defun git-islands-log-insert-locals (groups)
  "Summarize nonempty local GROUPS in one working tree row."
  (setq git-islands-log-locals groups)
  (when groups
    (let ((start (point)))
      (insert (propertize " " 'git-islands-graph t) "Working Tree")
      (dolist (group groups)
        (insert (tool-islands-space 16)
                (propertize (format "%s  %d" (git-islands-local-label group)
                                    (length (git-islands-local-entries group)))
                            'face (git-islands-local-face group))))
      (insert "\n")
      (put-text-property start (point) 'git-islands-local
                         (git-islands-working-tree-create :groups groups)))))

(defun git-islands-log-update-locals (status)
  "Replace only the working tree row, keeping the selection in the loaded history."
  (let ((groups (git-islands-log-local-groups status)))
    (unless (equal groups git-islands-log-locals)
      (let* ((inhibit-read-only t)
             (row (or git-islands-log-row (pos-bol)))
             (old-start (if (zerop git-islands-log-count) (point-max)
                          (if git-islands-log-locals
                              (save-excursion (goto-char (point-min)) (line-beginning-position 2))
                            (point-min))))
             (old-point (point))
             ;; Deletion collapses points within the working tree row.  A point
             ;; exactly at the first commit also stays before inserted text.
             ;; Later commits move with their window markers automatically.
             (anchors
              (cl-loop for w in (get-buffer-window-list (current-buffer) nil t)
                       for pos = (window-point w)
                       when (< pos old-start)
                       collect (cons w 'local)
                       else when (and (= pos old-start) (> git-islands-log-count 0))
                       collect (cons w 'first-commit))))
        (delete-region (point-min) old-start)
        (goto-char (point-min))
        (git-islands-log-insert-locals groups)
        ;; The top commit gains or loses its half of the dashed edge.
        (jit-lock-refontify (point-min) (line-end-position))
        (let ((new-start (point)) (delta (- (point) old-start)))
          ;; Scrolling can move point into history while a local row stays
          ;; selected.  Restore each by its own position, just as for peers.
          (setq git-islands-log-row
                (if (and (> git-islands-log-count 0) (>= row old-start))
                    (+ row delta)
                  (point-min)))
          (goto-char (if (and (> git-islands-log-count 0) (>= old-point old-start))
                         (+ old-point delta)
                       (point-min)))
          (pcase-dolist (`(,window . ,anchor) anchors)
            (let ((pos (if (eq anchor 'first-commit) new-start (point-min))))
              (unless (= (window-point window) pos)
                (set-window-point window pos)))))
        (when (and (zerop (buffer-size)) git-islands-log-done)
          (git-islands-log-insert-empty))
        (tool-islands-highlight)
        (git-islands-log-update-details)))))

(defun git-islands-log-stop ()
  "Stop reading commits and their details."
  (git-islands-log-cancel-details)
  (when (process-live-p git-islands-log-process)
    (set-process-sentinel git-islands-log-process #'ignore)
    (delete-process git-islands-log-process))
  (setq git-islands-log-process nil))

(defun git-islands-log-reload (&optional keep-status)
  "Read history and local changes again, reusing status when KEEP-STATUS."
  (interactive)
  (git-islands-log-stop)
  (unless keep-status
    (git-islands-status-fetch git-islands-log-root))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (git-islands-log-insert-locals
     (git-islands-log-local-groups (git-islands-status git-islands-log-root)))
    (goto-char (point-min)))
  (cl-incf git-islands-log-generation)
  (setq git-islands-log-graph (git-islands-graph-create)
        git-islands-log-count 0
        git-islands-log-columns 1
        git-islands-log-partial ""
        git-islands-log-done nil
        git-islands-log-shown nil
        git-islands-log-row nil
        git-islands-log-marked nil
        git-islands-log-anchor nil
        git-islands-log-head (git-islands-head git-islands-log-root))
  (git-islands-log-more))

(defun git-islands-log-more ()
  "Read the next page of commits in the background."
  (unless (or git-islands-log-done git-islands-log-process)
    (let* ((buffer (current-buffer))
           (generation git-islands-log-generation)
           (default-directory git-islands-log-root)
           (start git-islands-log-count))
      (setq git-islands-log-process
            (make-process
             :name "git-islands-log" :noquery t :connection-type 'pipe
             :coding 'utf-8-unix :file-handler t
             :command (apply #'git-islands-command (git-islands-log-args start))
             :filter (lambda (_process output)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (when (= generation git-islands-log-generation)
                             (git-islands-log-receive output)))))
             :sentinel (lambda (process _event)
                         (when (and (memq (process-status process) '(exit signal))
                                    (buffer-live-p buffer))
                           (with-current-buffer buffer
                             (when (= generation git-islands-log-generation)
                               (setq git-islands-log-process nil)
                               (when (< (- git-islands-log-count start) git-islands-log-page)
                                 (setq git-islands-log-done t))
                               (when (and (zerop git-islands-log-count) (null git-islands-log-locals))
                                 (git-islands-log-insert-empty))
                               (git-islands-log-after-batch))))))))))

(defun git-islands-log-receive (output)
  "List the commits in OUTPUT, keeping a last partial record for later."
  (let* ((records (split-string (concat git-islands-log-partial output) "\x1e"))
         (graph (git-islands-log-graph-p))
         (inhibit-read-only t))
    (setq git-islands-log-partial (car (last records)))
    (save-excursion
      (goto-char (point-max))
      (dolist (record (butlast records))
        (when-let* ((commit (git-islands-log-parse-record record)))
          (when graph
            (let ((row (git-islands-graph-step git-islands-log-graph (git-islands-commit-hash commit)
                                               (git-islands-commit-parents commit))))
              (setf (git-islands-commit-row commit) row)
              (when (> (git-islands-graph-row-width row) git-islands-log-columns)
                (setq git-islands-log-columns (git-islands-graph-row-width row))
                ;; Rows already drawn get the wider column.
                (jit-lock-refontify))))
          (git-islands-log-insert-row commit)
          (when (and git-islands-log-locals (zerop git-islands-log-count))
            (jit-lock-refontify (point-min) (point)))
          (cl-incf git-islands-log-count))))
    (git-islands-log-after-batch)))

(defun git-islands-log-insert-row (commit)
  "Insert COMMIT's row at point."
  (let ((start (point)))
    (insert (if (git-islands-commit-row commit) (propertize " " 'git-islands-graph t) "")
            (propertize (substring (git-islands-commit-hash commit) 0 8)
                        'face '(fixed-pitch tool-islands-dim))
            "  "
            (propertize (git-islands-commit-subject commit) 'git-islands-subject t)
            ;; Branches and tags at the subject column's end, as in IntelliJ:
            ;; a space placed where they start, then the labels.
            (if-let* ((refs (git-islands-commit-refs commit)))
                (concat (propertize " " 'git-islands-refs-align t)
                        (propertize (git-islands-log-ref-labels refs) 'git-islands-refs t))
              "")
            (git-islands-log-column
             'author (+ git-islands-log-author-width git-islands-log-date-width)
             (truncate-string-to-width (git-islands-commit-author commit) 18 nil nil "…"))
            (git-islands-log-column 'date git-islands-log-date-width
                                    (git-islands-log-date (git-islands-commit-time commit)))
            "\n")
    (put-text-property start (point) 'git-islands-commit commit)))

(defun git-islands-log-column (column from-right text)
  "Return TEXT as COLUMN of a row, starting FROM-RIGHT pixels from its end.
A window too narrow for the column hides it; see
`git-islands-log-columns-shown'."
  (let ((align `(space :align-to (- right (,from-right)))))
    (concat (propertize " " 'display align 'git-islands-align align 'git-islands-column column)
            (propertize text 'face 'tool-islands-dim 'git-islands-column column))))

(defun git-islands-log-columns-shown (width)
  "Return the columns a table WIDTH pixels wide has room for."
  (cond ((>= width 720) '(author date))
        ((>= width 460) '(date))))

(defun git-islands-log-insert-empty ()
  "Say that no commit matches the filters."
  (setq git-islands-log-shown nil)
  (git-islands-log-show-details (current-buffer))
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-max))
      (insert (propertize "No commits matching filters" 'face 'tool-islands-dim) "\n"))))

(defun git-islands-log-after-batch ()
  "Select a commit that has just been listed, and keep the selection drawn."
  (when git-islands-log-select
    (if-let* ((position (git-islands-log-position git-islands-log-select)))
        (progn
          (setq git-islands-log-select nil)
          (goto-char position)
          (setq git-islands-log-row position)
          (dolist (window (get-buffer-window-list (current-buffer) nil t))
            (set-window-point window position)
            (with-selected-window window (recenter)))
          (git-islands-log-after-command))
      (if git-islands-log-done
          (progn (message "Commit %s is not in the log" git-islands-log-select)
                 (setq git-islands-log-select nil))
        (git-islands-log-more))))
  (unless git-islands-log-shown
    (git-islands-log-after-command)))

(defun git-islands-log-position (hash)
  "Return the position of the row listing the commit HASH starts with."
  (save-excursion
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (let ((commit (get-text-property (point) 'git-islands-commit)))
          (when (and commit (string-prefix-p hash (git-islands-commit-hash commit)))
            (throw 'found (point))))
        (forward-line 1)))))

;;;; Drawing rows where they are shown

(defconst git-islands-log-working-row
  (git-islands-graph-row-create :node 0 :color 0 :width 1)
  "Working tree node, independent of the paginated commit lanes.")

(defun git-islands-log-working-link (commit)
  "Return the half-edge at point joining the working tree to adjacent HEAD.
A path filter or another branch can put a different commit at the top."
  (when git-islands-log-locals
    (if commit
        (when (and (equal (git-islands-commit-hash commit) git-islands-log-head)
                   (get-text-property (1- (point)) 'git-islands-local))
          'above)
      (when-let* ((next (get-text-property (line-beginning-position 2) 'git-islands-commit))
                  ((equal (git-islands-commit-hash next) git-islands-log-head)))
        'below))))

(defun git-islands-log-fontify (start end)
  "Add graph images and fit subjects on the rows between START and END."
  (let ((window (get-buffer-window (current-buffer)))
        (height (tool-islands-row-pixels))
        (background (tool-islands-face-color 'default :background "#FFFFFF"))
        (inhibit-read-only t))
    (with-silent-modifications
      (save-excursion
        (goto-char start)
        (beginning-of-line)
        (while (< (point) end)
          (let ((commit (get-text-property (point) 'git-islands-commit)))
            (when (get-text-property (point) 'git-islands-graph)
              (let ((row (if commit (git-islands-commit-row commit) git-islands-log-working-row))
                    (hollow (or (null commit)
                                (equal (git-islands-commit-hash commit) git-islands-log-head))))
                (put-text-property
                 (point) (1+ (point)) 'display
                 (if (display-images-p)
                     (git-islands-graph-image row height git-islands-log-columns background
                                              hollow (git-islands-log-working-link commit))
                   (if hollow "○" "•")))))
            (when (and window commit)
              (git-islands-log-fit-subject (point) (pos-eol) window)))
          (forward-line 1))))))

(defun git-islands-log-fit-subject (start end window)
  "Show the columns WINDOW has room for on the row from START to END,
and shorten its subject to fit before them."
  (let* ((width (window-body-width window t))
         (shown (git-islands-log-columns-shown width))
         (position start))
    ;; Hide or show the author and date.
    (while (setq position (text-property-not-all position end 'git-islands-column nil))
      (let* ((column (get-text-property position 'git-islands-column))
             (stop (or (next-single-property-change position 'git-islands-column nil end) end)))
        (put-text-property position stop 'invisible (not (memq column shown)))
        (setq position stop)))
    (when-let* ((subject-start (text-property-any start end 'git-islands-subject t)))
      (let* ((subject-end (or (text-property-not-all subject-start end 'git-islands-subject t) end))
             (subject (buffer-substring-no-properties subject-start subject-end))
             (graphp (get-text-property start 'git-islands-graph))
             (graph (if graphp (+ (* git-islands-log-columns git-islands-graph-lane-width)
                                  git-islands-graph-padding)
                      0))
             (hash-width (string-pixel-width
                          (buffer-substring (if graphp (1+ start) start) subject-start)
                          (current-buffer)))
             (columns (cond ((memq 'author shown) (+ git-islands-log-author-width git-islands-log-date-width))
                            ((memq 'date shown) git-islands-log-date-width)
                            (t 0)))
             (align (text-property-any subject-end end 'git-islands-refs-align t))
             (refs-end (and align (or (next-single-property-change (1+ align) 'git-islands-refs nil end)
                                      end)))
             ;; The labels, measured with their icons and faces, end a gap
             ;; before the author's column, and the subject a gap before them.
             (labels (if align (string-pixel-width (buffer-substring (1+ align) refs-end)
                                                   (current-buffer))
                       0))
             (refs (if align (+ labels git-islands-log-ref-gap) 0))
             (room (- width tool-islands-row-inset graph hash-width columns refs 16)))
        (when align
          (put-text-property align (1+ align) 'display
                             `(space :align-to (- right (,(+ columns refs))))))
        (remove-text-properties subject-start subject-end '(display nil))
        (when (> (string-pixel-width subject (current-buffer)) room)
          (put-text-property subject-start subject-end 'display
                             (truncate-string-pixelwise subject (max 0 room)
                                                        (current-buffer) "…")))))))

(defun git-islands-log-resized (window)
  "Refit the visible rows of WINDOW before the next paint.
Rows outside the viewport are fitted on demand when scrolled into view."
  (with-selected-window window
    (jit-lock-refontify)
    ;; During a side-window switch the previous glyphs may still be on
    ;; screen.  Marking them for JIT alone can leave a clipped first frame.
    ;; Count rows instead of asking redisplay for a new window-end here.
    (let ((start (window-start window)))
      (save-excursion
        (goto-char start)
        (forward-line (1+ (window-body-height window)))
        (jit-lock-fontify-now start (point))))
    (force-window-update window)))

(defun git-islands-log-scrolled (window _start)
  "Read more commits when WINDOW nears the end of those listed."
  (with-current-buffer (window-buffer window)
    (git-islands-log-maybe-more window)))

(defun git-islands-log-maybe-more (window)
  "Read the next page if WINDOW shows the last few hundred rows."
  (when (and (not git-islands-log-done) (not git-islands-log-process)
             (> (+ (line-number-at-pos (window-end window)) 200) git-islands-log-count))
    (git-islands-log-more)))

;;;; Selection

(defun git-islands-log-commit ()
  "Return the commit on the row at point, or signal an error."
  (or (get-text-property (pos-bol) 'git-islands-commit)
      (user-error "No commit on this row")))

(defvar git-islands-log-selecting-commands
  '(git-islands-log-extend-down git-islands-log-extend-up
                                git-islands-log-mouse-toggle git-islands-log-mouse-extend git-islands-log-actions-menu)
  "Commands that move point without dropping the other selected commits.")

(defun git-islands-log-hash ()
  "Return the hash of the commit on the row at point, or nil."
  (when-let* ((commit (get-text-property (pos-bol) 'git-islands-commit)))
    (git-islands-commit-hash commit)))

(defun git-islands-log-selected-rows ()
  "Return the starts of the selected rows, in order."
  (if (not git-islands-log-marked)
      (list (or git-islands-log-row (pos-bol)))
    (let ((marked (make-hash-table :test #'equal))
          rows)
      (dolist (hash git-islands-log-marked) (puthash hash t marked))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (let ((commit (get-text-property (point) 'git-islands-commit)))
            (when (and commit (gethash (git-islands-commit-hash commit) marked))
              (push (point) rows)))
          (forward-line 1)))
      (nreverse rows))))

(defun git-islands-log-selected ()
  "Return the selected commits, newest first, or signal an error."
  (or (delq nil (mapcar (lambda (row) (get-text-property row 'git-islands-commit))
                        (git-islands-log-selected-rows)))
      (user-error "No commit on this row")))

(defun git-islands-log-select-range (from)
  "Select the rows from the one listing FROM to the row at point."
  (let ((start (or (git-islands-log-position from) (pos-bol)))
        (end (pos-bol))
        hashes)
    (save-excursion
      (goto-char (min start end))
      (while (and (not (eobp)) (<= (point) (max start end)))
        (when-let* ((hash (git-islands-log-hash))) (push hash hashes))
        (forward-line 1)))
    (setq git-islands-log-marked (nreverse hashes))))

(defun git-islands-log-extend (lines)
  "Move LINES rows, extending the selection from its anchor."
  (unless git-islands-log-marked
    (setq git-islands-log-anchor (git-islands-log-hash)))
  (let ((start (point)))
    (forward-line lines)
    (unless (get-text-property (pos-bol) 'git-islands-commit)
      (goto-char start)))
  (when git-islands-log-anchor
    (git-islands-log-select-range git-islands-log-anchor)))

(defun git-islands-log-extend-down ()
  "Add the next row to the selection."
  (interactive)
  (git-islands-log-extend 1))

(defun git-islands-log-extend-up ()
  "Add the previous row to the selection."
  (interactive)
  (git-islands-log-extend -1))

(defun git-islands-log-toggle-mark ()
  "Add the row at point to the selection, or take it out."
  (when-let* ((hash (git-islands-log-hash)))
    (let ((marked (or git-islands-log-marked
                      ;; The row selected so far stays selected.
                      (and git-islands-log-row
                           (when-let* ((commit (get-text-property git-islands-log-row
                                                                  'git-islands-commit)))
                             (list (git-islands-commit-hash commit)))))))
      (setq git-islands-log-marked (if (member hash marked)
                                       (remove hash marked)
                                     (append marked (list hash)))
            git-islands-log-anchor hash)
      ;; Taking out the last row selects the row at point again.
      (unless git-islands-log-marked
        (setq git-islands-log-anchor nil)))))

(defun git-islands-log-mouse-toggle (event)
  "Add the row clicked at EVENT to the selection, or take it out."
  (interactive "e")
  (mouse-set-point event)
  (git-islands-log-toggle-mark))

(defun git-islands-log-mouse-extend (event)
  "Select the rows from the anchor to the one clicked at EVENT."
  (interactive "e")
  (let ((anchor (or (and git-islands-log-marked git-islands-log-anchor)
                    (and git-islands-log-row
                         (when-let* ((commit (get-text-property git-islands-log-row 'git-islands-commit)))
                           (git-islands-commit-hash commit))))))
    (mouse-set-point event)
    (when anchor
      (setq git-islands-log-anchor anchor)
      (git-islands-log-select-range anchor))))

(defun git-islands-log-show-key (shown)
  "Return what tells SHOWN, a commit or a list of them, apart."
  (if (listp shown) (mapcar #'git-islands-commit-hash shown) shown))

(defun git-islands-log-scroll-command-p ()
  "Whether the current command scrolls without selecting a commit."
  (or (get this-command 'scroll-command)
      (memq this-command
            '(mwheel-scroll pixel-scroll-precision
              pixel-scroll-interpolate-down pixel-scroll-interpolate-up
              scroll-up scroll-down scroll-up-command scroll-down-command
              scroll-bar-toolkit-scroll scroll-bar-drag))))

(defun git-islands-log-before-command ()
  "Remember point before a command, independently of redisplay moves."
  ;; Keyboard navigation continues from the selection even if scrolling
  ;; has pushed it off screen and relocated the window's point.
  (when (and git-islands-log-row
             (memq this-command '(next-line previous-line
                                  git-islands-log-extend-down
                                  git-islands-log-extend-up)))
    (goto-char git-islands-log-row))
  (setq git-islands-log-command-row (pos-bol)))

(defun git-islands-log-click-p ()
  "Whether this command explicitly selects a row with the mouse."
  (memq this-command '(tool-islands-mouse-select mouse-set-point mouse-drag-region)))

(defun git-islands-log-show-details (log)
  "Load the current selection of LOG in its details pane."
  (when (buffer-live-p log)
    (with-current-buffer log
      (setq git-islands-log-details-timer nil)
      (when-let* ((root git-islands-log-root)
                  (details (get-buffer (git-islands-log-details-name root))))
        (let ((shown git-islands-log-shown))
          (with-current-buffer details (git-islands-details-render shown)))))))

(defun git-islands-log-after-command ()
  "Highlight the selected rows and show their commits in the details pane."
  ;; Scrolling and redisplay may move point into the viewport.  Neither
  ;; should change the selection, including after a later nonmoving command.
  (when (or (null git-islands-log-row)
            (and (not (git-islands-log-scroll-command-p))
                 (or (and git-islands-log-command-row
                          (/= (pos-bol) git-islands-log-command-row))
                     (git-islands-log-click-p)
                     (memq this-command '(next-line previous-line
                                          beginning-of-buffer end-of-buffer))
                     (memq this-command git-islands-log-selecting-commands))))
    (when (or (get-text-property (pos-bol) 'git-islands-local)
              (and (not (memq this-command git-islands-log-selecting-commands))
                   (or (git-islands-log-click-p) (not (eql (pos-bol) git-islands-log-row)))))
      (setq git-islands-log-marked nil
            git-islands-log-anchor nil))
    (setq git-islands-log-row (pos-bol)))
  (setq git-islands-log-command-row nil)
  (tool-islands-highlight)
  (when-let* ((window (get-buffer-window (current-buffer))))
    (git-islands-log-maybe-more window))
  (git-islands-log-update-details))

(defun git-islands-log-update-details ()
  "Show the selected working tree or commits without changing the selection."
  (let* ((commits (delq nil (mapcar (lambda (row) (get-text-property row 'git-islands-commit))
                                    (git-islands-log-selected-rows))))
         (shown (or (if (cdr commits) commits (car commits))
                    (get-text-property (or git-islands-log-row (pos-bol)) 'git-islands-local))))
    (when (or (and git-islands-log-details-timer (git-islands-log-click-p))
              (not (equal (git-islands-log-show-key shown)
                          (git-islands-log-show-key git-islands-log-shown))))
      (setq git-islands-log-shown shown)
      (git-islands-log-cancel-details)
      ;; A click is an explicit choice.  Coalesce keyboard navigation.
      (if (or (null shown) (git-islands-working-tree-p shown) (git-islands-log-click-p))
          (git-islands-log-show-details (current-buffer))
        (setq git-islands-log-details-timer
              (run-with-idle-timer 0.05 nil #'git-islands-log-show-details (current-buffer)))))))

(defun git-islands-log-on-status (root)
  "Update ROOT's working tree row.  Reload history only when HEAD moves."
  (when-let* ((status (git-islands-status root)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'git-islands-log-mode) (equal git-islands-log-root root))
          (if (equal (git-islands-status-head status) git-islands-log-head)
              (git-islands-log-update-locals status)
            (when-let* ((commit (get-text-property (or git-islands-log-row (pos-bol))
                                                   'git-islands-commit)))
              (setq git-islands-log-select (git-islands-commit-hash commit)))
            (git-islands-log-reload t)))))))

(add-hook 'git-islands-status-functions #'git-islands-log-on-status)

;;;; Filters


(defvar git-islands-log-filter-open nil
  "Filter whose popup is open, as its chip's label, or nil.")

(defun git-islands-log-chip-anchor (label)
  "Return the frame pixel position under the chip LABEL of the log's header."
  (when-let* ((window (seq-find (lambda (window)
                                  (with-current-buffer (window-buffer window)
                                    (derived-mode-p 'git-islands-log-mode)))
                                (window-list))))
    (let* ((header (with-selected-window window
                     (format-mode-line header-line-format nil window (window-buffer window))))
           (start (or (string-match (concat " " (regexp-quote label) "\\(?:: \\| ▾\\)") header)
                      0))
           (x (with-current-buffer (window-buffer window)
                (string-pixel-width (substring header 0 start) (current-buffer))))
           (edges (window-pixel-edges window)))
      (list (+ (nth 0 edges) x)
            (+ (nth 1 edges) (window-tab-line-height window) (window-header-line-height window))
            0))))

(defmacro git-islands-log-with-chip (label command &rest body)
  "Run BODY, which reads a filter, in a panel dropped down from chip LABEL.
COMMAND is the filter's command.  A filter's popup replaces one already
open, and the open filter's own chip closes it, so popups never stack."
  (declare (indent 2))
  `(let ((command ,command))
     (when (> (minibuffer-depth) 0)
       (let ((same (equal git-islands-log-filter-open ,label))
             (window (selected-window)))
         (unless same
           (run-at-time 0 nil (lambda ()
                                (when (window-live-p window)
                                  (with-selected-window window
                                    (call-interactively command))))))
         (abort-recursive-edit)))
     (let ((git-islands-log-filter-open ,label))
       (funcall git-islands-with-anchor-function
                ;; Asked when the popup shows: the windows move as it opens.
                (lambda () (git-islands-log-chip-anchor ,label))
                (lambda () ,@body)))))

(defun git-islands-log-set-filter (key value)
  "Set filter KEY to VALUE, nil for all, and read the commits again."
  (setq git-islands-log-filters (plist-put git-islands-log-filters key
                                           (unless (and (stringp value) (string-empty-p value))
                                             value)))
  (git-islands-log-reload t)
  (git-islands-refs-follow git-islands-log-root)
  (force-mode-line-update))

(defun git-islands-log-filter-branch (&optional branch)
  "Show the commits of BRANCH only, or of all branches."
  (interactive)
  (let ((branch (or branch
                    (git-islands-log-with-chip "Branch" #'git-islands-log-filter-branch
                                               (completing-read "Branch (empty for all): "
                                                                (cons "HEAD" (mapcar #'git-islands-branch-name
                                                                                     (git-islands-branches git-islands-log-root)))
                                                                nil nil)))))
    (git-islands-log-set-filter :branch branch)))

(defun git-islands-log-filter-user ()
  "Show the commits of one author only."
  (interactive)
  (let* ((authors (mapcar (lambda (line) (string-trim (replace-regexp-in-string
                                                       "\\`\\s-*[0-9]+\\s-+" "" line)))
                          (git-islands-lines git-islands-log-root "shortlog" "-sne" "--all")))
         (user (git-islands-log-with-chip "User" #'git-islands-log-filter-user
                                          (completing-read "User (empty for all): "
                                                           (cons (string-trim (car (git-islands-lines git-islands-log-root
                                                                                                      "config" "user.name")))
                                                                 authors)))))
    ;; An author is matched by name; shortlog lists "Name <email>".
    (git-islands-log-set-filter :user (replace-regexp-in-string " <.*>\\'" "" user))))

(defun git-islands-log-filter-date ()
  "Show the commits made since a date only."
  (interactive)
  (let ((since (git-islands-log-with-chip "Date" #'git-islands-log-filter-date
                                          (completing-read "Since (empty for all, or a date such as 2026-01-31): "
                                                           '("1 day ago" "1 week ago" "1 month ago" "1 year ago")))))
    (git-islands-log-set-filter :since since)))

(defun git-islands-log-filter-path ()
  "Show the commits changing a file or folder only."
  (interactive)
  (let* ((default-directory git-islands-log-root)
         (path (git-islands-log-with-chip "Paths" #'git-islands-log-filter-path
                                          (read-file-name "Path (empty for all): " git-islands-log-root "" nil))))
    (git-islands-log-set-filter :path (unless (string-empty-p path)
                                        (file-relative-name path git-islands-log-root)))))

(defun git-islands-log-filter-text ()
  "Show the commits whose message contains a text only."
  (interactive)
  (git-islands-log-set-filter :text (git-islands-log-with-chip "Text" #'git-islands-log-filter-text
                                                               (read-string "Text (empty for all): "
                                                                            (plist-get git-islands-log-filters :text)))))

(defun git-islands-log-clear-filters ()
  "Show every commit of every branch again."
  (interactive)
  (setq git-islands-log-filters nil)
  (git-islands-log-reload t)
  (git-islands-refs-follow git-islands-log-root)
  (force-mode-line-update))

(defun git-islands-log-chip (label value action)
  "Return a filter chip LABEL showing VALUE, running ACTION when clicked.
As in IntelliJ, a chip names its value only once one is set."
  (apply #'tool-islands-header-button action (format "Filter by %s" (downcase label))
         (append (if value
                     (list (propertize (concat " " label ": ") 'face 'tool-islands-dim)
                           (propertize value 'face 'git-islands-modified))
                   (list (propertize (concat " " label) 'face 'default)))
                 (list (propertize " ▾ " 'face 'tool-islands-dim)))))

(defun git-islands-log-header ()
  "Return the table's header: its filters."
  (let ((filters git-islands-log-filters))
    (concat (propertize " " 'face 'header-line 'display (tool-islands-header-space 0))
            (propertize " Log " 'face 'tool-islands-title)
            (git-islands-log-chip "Branch" (plist-get filters :branch) #'git-islands-log-filter-branch)
            (git-islands-log-chip "User" (plist-get filters :user) #'git-islands-log-filter-user)
            (git-islands-log-chip "Date" (plist-get filters :since) #'git-islands-log-filter-date)
            (git-islands-log-chip "Paths" (plist-get filters :path) #'git-islands-log-filter-path)
            (git-islands-log-chip "Text" (plist-get filters :text) #'git-islands-log-filter-text))))

;;;; Commands on commits

(defun git-islands-log-show-commit ()
  "Focus the local files or show the selected commits' changes in the editor."
  (interactive)
  (if (git-islands-working-tree-p git-islands-log-shown)
      (git-islands-log-focus-details)
    (let ((commits (git-islands-log-selected)))
      (if (cdr commits)
          (git-islands-log-show-range git-islands-log-root commits)
        (let ((default-directory git-islands-log-root))
          (git-islands-magit)
          (git-islands-in-editor #'magit-show-commit (git-islands-commit-hash (car commits))))))))

(defun git-islands-log-show-range (root commits)
  "Show the changes of COMMITS of ROOT, newest first, as one diff."
  (let* ((oldest (car (last commits)))
         (newest (git-islands-commit-hash (car commits)))
         (default-directory root))
    (git-islands-magit)
    (git-islands-in-editor #'magit-diff-range
                           (if (git-islands-commit-parents oldest)
                               (concat (git-islands-commit-hash oldest) "^.." newest)
                             ;; From the empty tree, before a root commit.
                             (concat (car (git-islands-lines root "hash-object" "-t" "tree" "/dev/null"))
                                     ".." newest)))))

(defun git-islands-log-copy-hashes (commits)
  "Copy the hashes of COMMITS, newest first."
  (let ((hashes (mapconcat #'git-islands-commit-hash commits " ")))
    (kill-new hashes)
    (message "Copied %s" hashes)))

(defun git-islands-log-copy-hash ()
  "Copy the selected commits' hashes."
  (interactive)
  (git-islands-log-copy-hashes (git-islands-log-selected)))

(defun git-islands-log-run (root args &optional success)
  "Run Git with ARGS in ROOT, then call SUCCESS and read the log again."
  (git-islands-run-then-refresh root args
                                (lambda ()
                                  (when success (funcall success))
                                  (dolist (buffer (buffer-list))
                                    (with-current-buffer buffer
                                      (when (and (derived-mode-p 'git-islands-log-mode)
                                                 (equal git-islands-log-root root))
                                        (git-islands-log-reload)))))))

(defun git-islands-log-commits-actions (root commits)
  "Return what can be done with COMMITS of ROOT, newest first.
Each is (LABEL . FUNCTION); one commit has more, as IntelliJ's log."
  (if (not (cdr commits))
      (git-islands-log-commit-actions root (car commits))
    (let ((hashes (mapcar #'git-islands-commit-hash commits)))
      (delq nil
            `(("Copy Revision Numbers" . ,(lambda () (git-islands-log-copy-hashes commits)))
              ("Show Diff" . ,(lambda () (git-islands-log-show-range root commits)))
              ,(when (= (length commits) 2)
                 `("Compare Versions"
                   . ,(lambda () (let ((default-directory root))
                                   (git-islands-magit)
                                   (git-islands-in-editor
                                    #'magit-diff-range
                                    (concat (cadr hashes) ".." (car hashes)))))))
              ;; The oldest first, so each applies on the one before.
              ("Cherry-Pick" . ,(lambda ()
                                  (git-islands-log-run root (cons "cherry-pick" (reverse hashes)))))
              ("Revert Commits" . ,(lambda ()
                                     (git-islands-log-run root (append '("revert" "--no-edit")
                                                                       hashes))))
              ("Interactively Rebase from Here…"
               . ,(lambda () (let ((default-directory root))
                               (git-islands-magit)
                               (magit-rebase-interactive (concat (car (last hashes)) "^")
                                                         nil)))))))))

(defun git-islands-log-commit-actions (root commit)
  "Return what can be done with COMMIT of ROOT, as (LABEL . FUNCTION)."
  (let* ((hash (git-islands-commit-hash commit))
         (short (substring hash 0 8))
         (head (equal hash (git-islands-head root))))
    (delq nil
          `(("Copy Revision Number" . ,(lambda () (kill-new hash) (message "Copied %s" hash)))
            ("Checkout Revision" . ,(lambda () (git-islands-log-run root (list "checkout" "--detach" hash))))
            ("Show Diff" . ,(lambda () (let ((default-directory root))
                                         (git-islands-magit)
                                         (git-islands-in-editor #'magit-show-commit hash))))
            ("Compare with Local" . ,(lambda () (let ((default-directory root))
                                                  (git-islands-magit)
                                                  (git-islands-in-editor #'magit-diff-range hash))))
            ("Cherry-Pick" . ,(lambda () (git-islands-log-run root (list "cherry-pick" hash))))
            ("Revert Commit" . ,(lambda () (git-islands-log-run root (list "revert" "--no-edit" hash))))
            ,(when head
               `("Undo Commit" . ,(lambda ()
                                    (git-islands-log-run root '("reset" "--soft" "HEAD~1")))))
            ("Reset Current Branch to Here…" . ,(lambda () (git-islands-log-reset root hash)))
            ("Edit Commit Message…" . ,(lambda ()
                                         (let ((default-directory root))
                                           (git-islands-magit)
                                           (if head (magit-commit-reword)
                                             (magit-rebase-reword-commit hash nil)))))
            ("Interactively Rebase from Here…"
             . ,(lambda () (let ((default-directory root))
                             (git-islands-magit)
                             (magit-rebase-interactive (concat hash "^") nil))))
            ("New Branch…" . ,(lambda ()
                                (let ((name (git-islands-read-new-branch
                                             (format "New branch at %s: " short))))
                                  (git-islands-log-run root (list "checkout" "-b" name hash)))))
            ("New Tag…" . ,(lambda ()
                             (let ((name (git-islands-read-new-branch
                                          (format "New tag at %s: " short))))
                               (git-islands-log-run root (list "tag" name hash)))))))))

(defun git-islands-log-reset (root hash)
  "Reset the current branch of ROOT to HASH, asking how."
  (let* ((modes '(("Soft: keep changes staged" . "--soft")
                  ("Mixed: keep changes unstaged" . "--mixed")
                  ("Hard: discard changes" . "--hard")
                  ("Keep: keep local changes" . "--keep")))
         (mode (cdr (assoc (completing-read "Reset mode: " modes nil t nil nil
                                            (caar (cdr modes)))
                           modes))))
    (when (or (not (equal mode "--hard"))
              (yes-or-no-p "Discard every uncommitted change? "))
      (git-islands-log-run root (list "reset" mode hash)))))

(defun git-islands-log-actions ()
  "Choose what to do with the selected commits."
  (interactive)
  (let* ((root git-islands-log-root)
         (commits (git-islands-log-selected))
         (actions (git-islands-log-commits-actions root commits))
         (choice (git-islands-read-candidate
                  (if (cdr commits) (format "%d commits: " (length commits)) "Commit: ")
                  (mapcar (lambda (action)
                            (propertize (car action) 'git-islands-value (cdr action)))
                          actions))))
    (funcall (get-text-property 0 'git-islands-value choice))))

(defun git-islands-log-actions-menu (event)
  "Pop up what can be done with the commits selected, or clicked at EVENT."
  (interactive "e")
  (mouse-set-point event)
  ;; A click outside the selection selects its row alone.
  (unless (member (git-islands-log-hash) git-islands-log-marked)
    (setq git-islands-log-marked nil
          git-islands-log-anchor nil))
  (git-islands-log-after-command)
  (let* ((commits (git-islands-log-selected))
         (actions (git-islands-log-commits-actions git-islands-log-root commits))
         (choice (x-popup-menu event
                               (list (if (cdr commits) "Commits" "Commit")
                                     (cons "" (mapcar (lambda (action)
                                                        (cons (car action) (cdr action)))
                                                      actions))))))
    (when choice (funcall choice))))

;;;; Details pane

(defun git-islands-log-details-name (root)
  "Return the name of ROOT's details pane."
  (format " *git commit details: %s*" (abbreviate-file-name root)))

(defvar-local git-islands-details-root nil)
(defvar-local git-islands-details-commit nil
  "Working tree, commit or list of commits shown in the pane.")
(defvar-local git-islands-details-width nil "Pane width the message was broken for.")
(defvar-local git-islands-details-process nil "Git process reading the current selection.")
(defvar-local git-islands-details-draw-timer nil "Retry an interrupted file tree draw.")
(defvar-local git-islands-details-entries nil "File entries for the current selection.")
(defvar-local git-islands-details-text nil "Formatted message for the current commit.")

(defvar git-islands-details-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'git-islands-details-show-file)
    (define-key map (kbd "<double-mouse-1>") #'git-islands-details-show-file)
    (define-key map (kbd "TAB") #'git-islands-details-toggle)
    (define-key map (kbd "o") #'git-islands-details-visit)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "q") #'git-islands-log-hide)
    map)
  "Keys of the commit details pane.")

(define-derived-mode git-islands-details-mode magit-section-mode "Commit Details"
  "The changed files and message of the commit selected in the log."
  :interactive nil
  (setq-local magit-section-highlight-current nil
              magit-section-highlight-selection nil
              magit-section-visibility-indicators nil)
  ;; File rows fit; the message is broken into rows as wide as the pane.
  (tool-islands-view-setup)
  (add-hook 'kill-buffer-hook #'git-islands-details-stop nil t)
  (add-hook 'window-size-change-functions #'git-islands-details-resized nil t)
  (setq-local tool-islands-refit-function #'git-islands-details-resized)
  (setq-local header-line-format '(:eval (tool-islands-header-line (git-islands-details-header))))
  (git-islands-set-mode-line))

(defun git-islands-details-buffer (root)
  "Return ROOT's details pane, creating it if needed."
  (let ((name (git-islands-log-details-name root)))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory root)
          (git-islands-details-mode)
          (setq git-islands-details-root root)
          (current-buffer)))))

(defun git-islands-commit-files-args (hash &optional base)
  "Return the diff-tree arguments for HASH, optionally relative to BASE."
  (append '("diff-tree" "--no-commit-id" "-r" "-z" "-M" "--name-status")
          (if base (list base hash) (list "--root" "-m" "--first-parent" hash))))

(defun git-islands-commit-files (root hash &optional base)
  "Return the files COMMIT HASH of ROOT changed, as entries.
When BASE is given, compare its tree directly with HASH."
  (git-islands-parse-commit-files
   (or (apply #'git-islands-string root (git-islands-commit-files-args hash base)) "")))

(defun git-islands-parse-commit-files (output)
  "Return file entries from NUL-delimited diff-tree OUTPUT."
  (let ((items (split-string output "\0" t))
        entries)
    (while items
      (let* ((status (pop items))
             (letter (aref status 0)))
        (if (memq letter '(?R ?C))
            (let ((orig (pop items)) (path (pop items)))
              (push (git-islands-entry-create :path path :orig orig :index letter
                                              :worktree ?. :kind 'changed)
                    entries))
          (push (git-islands-entry-create :path (pop items) :index letter
                                          :worktree ?. :kind 'changed)
                entries))))
    (nreverse entries)))

(defun git-islands-commits-files (root commits)
  "Return the files COMMITS of ROOT, newest first, changed, as entries.
For a continuous first-parent selection, return the net tree changes."
  (if (and commits
           (cl-every (lambda (newer older)
                       (equal (car (git-islands-commit-parents newer))
                              (git-islands-commit-hash older)))
                     commits (cdr commits)))
      (let* ((oldest (car (last commits)))
             (base (or (car (git-islands-commit-parents oldest))
                       (car (git-islands-lines root "hash-object" "-t" "tree" "/dev/null")))))
        (git-islands-commit-files root (git-islands-commit-hash (car commits)) base))
    (git-islands-log-disjoint-files root commits)))

(defun git-islands-log-disjoint-files (root commits)
  "Collect files touched by disjoint COMMITS without including skipped commits."
  (let ((files (make-hash-table :test #'equal))
        order)
    (dolist (commit (reverse commits))
      (dolist (entry (git-islands-commit-files root (git-islands-commit-hash commit)))
        (let* ((path (git-islands-entry-path entry))
               (first (gethash path files)))
          (unless first (push path order))
          (puthash path
                   (if (and first (not (eq (git-islands-entry-index entry) ?D)))
                       first
                     entry)
                   files))))
    (mapcar (lambda (path) (gethash path files)) (nreverse order))))

(defun git-islands-details-message (text)
  "Format commit message TEXT with its subject in the titles' weight."
  (let* ((message (string-trim-right text))
         ;; Lines broken for 72 columns join again, so the pane, narrower or
         ;; wider, breaks them for itself; blank lines and list items stay.
         (message (replace-regexp-in-string
                   "\\([^\n]\\)\n[ \t]*\\([^-*\n[:space:]]\\)" "\\1 \\2" message))
         ;; The subject is the first paragraph, as Git takes it.
         (end (or (string-search "\n\n" message) (length message))))
    (concat (propertize (substring message 0 end) 'face 'git-islands-group)
            (substring message end))))

(defun git-islands-details-render-several (commits)
  "Show the count and subjects of COMMITS, newest first."
  (tool-islands-row 0 "")
  (tool-islands-row 0 (propertize (format "%d commits" (length commits)) 'face 'tool-islands-dim))
  (dolist (commit commits)
    (tool-islands-row 0 (propertize (substring (git-islands-commit-hash commit) 0 8)
                                        'face 'tool-islands-dim)
                          "  " (git-islands-commit-subject commit))))

(defun git-islands-details-stop ()
  "Discard any pending read, including a queued exit notification."
  (when git-islands-details-draw-timer
    (cancel-timer git-islands-details-draw-timer)
    (setq git-islands-details-draw-timer nil))
  (when git-islands-details-process
    (set-process-sentinel git-islands-details-process #'ignore)
    (delete-process git-islands-details-process)
    (setq git-islands-details-process nil)))

(defun git-islands-details-read (args then)
  "Read Git ARGS in the background and pass the output to THEN in this pane."
  (let ((pane (current-buffer))
        (default-directory git-islands-details-root)
        chunks)
    (setq git-islands-details-process
          (make-process
           :name "git-islands-details" :noquery t :connection-type 'pipe
           :coding 'utf-8-unix :file-handler t
           :command (apply #'git-islands-command args)
           :filter (lambda (_process output) (push output chunks))
           :sentinel
           (lambda (process _event)
             (when (and (memq (process-status process) '(exit signal))
                        (buffer-live-p pane))
               (with-current-buffer pane
                 (when (eq process git-islands-details-process)
                   (setq git-islands-details-process nil)
                   (if (zerop (process-exit-status process))
                       (funcall then (apply #'concat (nreverse chunks)))
                     (git-islands-details-redraw "Could not read commit"))))))))))

(defun git-islands-details-render (commit)
  "Load details for COMMIT, the working tree or a list of selected commits."
  (git-islands-details-stop)
  (setq git-islands-details-commit commit
        git-islands-details-entries nil
        git-islands-details-text nil)
  (cond
   ((null commit) (git-islands-details-redraw "Select a commit"))
   ((git-islands-working-tree-p commit)
    (setq git-islands-details-entries
          (apply #'append (mapcar #'git-islands-local-entries
                                  (git-islands-working-tree-groups commit))))
    (git-islands-details-draw-when-ready))
   ((consp commit)
    (setq git-islands-details-entries (git-islands-commits-files git-islands-details-root commit))
    (git-islands-details-redraw))
   (t
    (git-islands-details-redraw (git-islands-commit-subject commit))
    (let ((hash (git-islands-commit-hash commit)))
      (git-islands-details-read
       (git-islands-commit-files-args hash)
       (lambda (files)
         (git-islands-details-read
          (list "log" "-1" "--format=%B" hash)
          (lambda (text)
            (setq git-islands-details-entries (git-islands-parse-commit-files files)
                  git-islands-details-text (git-islands-details-message text))
            (git-islands-details-draw-when-ready)))))))))

(defun git-islands-details-draw-when-ready ()
  "Let new input interrupt building a large file tree."
  (setq git-islands-details-draw-timer nil)
  (if (length< git-islands-details-entries 100)
      (git-islands-details-redraw)
    (unless (eq (while-no-input (git-islands-details-redraw) 'done) 'done)
      ;; Never leave a partial Magit section tree available to file actions.
      (git-islands-details-redraw
       (if (git-islands-working-tree-p git-islands-details-commit)
           "Working Tree"
         (git-islands-commit-subject git-islands-details-commit)))
      (let ((pane (current-buffer)))
        (setq git-islands-details-draw-timer
              (run-with-idle-timer
               0.05 nil
               (lambda ()
                 (when (buffer-live-p pane)
                   (with-current-buffer pane (git-islands-details-draw-when-ready))))))))))

(defun git-islands-details-redraw (&optional notice)
  "Draw the loaded selection or a temporary NOTICE without running Git."
  (let ((inhibit-read-only t)
        (commit git-islands-details-commit)
        (window (get-buffer-window (current-buffer))))
    (setq git-islands-details-width (and window (window-body-width window t)))
    (erase-buffer)
    (setq magit-root-section nil)
    (magit-insert-section (git-islands-details)
      (cond
       (notice (tool-islands-row 0 (propertize notice 'face 'tool-islands-dim)))
       ((git-islands-working-tree-p commit)
        (dolist (group (git-islands-working-tree-groups commit))
          (let ((start (point)) (kind (git-islands-local-kind group)))
            (git-islands-tree-insert-group kind (git-islands-local-label group)
                                           (git-islands-local-entries group) t nil)
            (put-text-property start (point) 'git-islands-local-kind kind))))
       (git-islands-details-entries
        (git-islands-tree-insert-entries git-islands-details-entries 0 t nil))
       (t (tool-islands-row 0 (propertize "No changed files" 'face 'tool-islands-dim))))
      (unless (or notice (git-islands-working-tree-p commit))
        (if (consp commit)
            (git-islands-details-render-several commit)
          (tool-islands-row 0 "")
          (dolist (line (tool-islands-wrap git-islands-details-text
                                           (- (or git-islands-details-width 320)
                                              tool-islands-row-inset (tool-islands-fit-margin))))
            (tool-islands-row 0 line))
          (tool-islands-row 0 "")
          (tool-islands-row 0 (propertize (git-islands-commit-author commit) 'face 'tool-islands-dim)
                            (propertize (concat "  <" (git-islands-commit-email commit) ">")
                                        'face 'tool-islands-dim))
          (tool-islands-row 0 (propertize (format-time-string "%Y/%m/%d %H:%M"
                                                            (git-islands-commit-time commit))
                                        'face 'tool-islands-dim)
                            "  "
                            (propertize (substring (git-islands-commit-hash commit) 0 8)
                                        'face 'tool-islands-dim))
          (when (git-islands-commit-refs commit)
            (tool-islands-row 0 (git-islands-log-ref-labels (git-islands-commit-refs commit) t))))))
    (tool-islands-draw-chevrons)
    (goto-char (point-min))
    (tool-islands-fit-rows)
    (tool-islands-highlight)))

(defun git-islands-details-resized (window)
  "Break the message again when WINDOW, showing the pane, changed width."
  (with-current-buffer (window-buffer window)
    (when (and git-islands-details-text
               (not git-islands-details-draw-timer)
               (not (eql (window-body-width window t) git-islands-details-width)))
      (git-islands-details-redraw))))

(defun git-islands-details-header ()
  "Return the details pane's header."
  (concat (propertize " " 'face 'header-line 'display (tool-islands-header-space 0))
          (propertize " Changes" 'face 'tool-islands-title)
          (when-let* ((commit git-islands-details-commit))
            (propertize (concat "  " (cond
                                      ((git-islands-working-tree-p commit) "Working Tree")
                                      ((consp commit) (format "%d commits" (length commit)))
                                      (t (substring (git-islands-commit-hash commit) 0 8))))
                        'face 'tool-islands-dim))))

(defalias 'git-islands-details-toggle #'tool-islands-toggle-section)

(defun git-islands-details-show-file ()
  "Compare the selected file across the revisions or local versions shown."
  (interactive)
  (if-let* ((entry (get-text-property (pos-bol) 'git-islands-entry)))
      (let* ((selection git-islands-details-commit)
             (kind (get-text-property (pos-bol) 'git-islands-local-kind))
             (path (git-islands-entry-path entry))
             (buffer (current-buffer))
             (change (git-islands-entry-change entry))
             (deleted (eq change 'deleted))
             (commits (unless kind (ensure-list selection)))
             (before (pcase kind
                       ('staged "HEAD")
                       ('unstaged "")
                       ('nil (car (git-islands-commit-parents (car (last commits)))))))
             (after (pcase kind
                      ('staged "")
                      ('nil (git-islands-commit-hash (car commits))))))
        (if (eq kind 'conflicts)
            (git-islands-conflicts git-islands-details-root)
          (git-islands-diff-show
           git-islands-details-root path
           :left-rev (unless (eq change 'added) before)
           :left-path (git-islands-entry-orig entry)
           :left-label (when (and commits before) (substring before 0 8))
           :right-rev (unless deleted after)
           :right-empty deleted
           :right-label (when (and (eq kind 'staged) (not deleted)) "Index")
           :step (lambda (forward)
                   ;; The same path can occur on both sides of the index.
                   (git-islands-diff-sibling
                    buffer path forward #'git-islands-details-show-file
                    (lambda (_) (not (eq kind (get-text-property (point) 'git-islands-local-kind)))))))))
    (git-islands-details-toggle)))

(defun git-islands-details-visit ()
  "Open the file at point as it is now."
  (interactive)
  (when-let* ((entry (get-text-property (pos-bol) 'git-islands-entry)))
    (let ((file (expand-file-name (git-islands-entry-path entry) git-islands-details-root)))
      (if (file-exists-p file)
          (git-islands-in-editor #'find-file file)
        (user-error "%s no longer exists" (git-islands-entry-path entry))))))

;;;; Branches pane

(defvar-local git-islands-refs-root nil)

(defvar git-islands-refs-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'git-islands-refs-filter)
    (define-key map (kbd "<mouse-1>") #'git-islands-refs-click)
    (define-key map (kbd "TAB") #'git-islands-details-toggle)
    (define-key map (kbd "g") #'git-islands-refs-render)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "q") #'git-islands-log-hide)
    map)
  "Keys of the branches pane.")

(define-derived-mode git-islands-refs-mode magit-section-mode "Branches"
  "The branches the log can be filtered to."
  :interactive nil
  (setq-local magit-section-highlight-current nil
              magit-section-highlight-selection nil
              magit-section-visibility-indicators nil)
  (tool-islands-view-setup)
  (setq-local header-line-format
              '(:eval (tool-islands-header-line
                       (concat (propertize " " 'face 'header-line
                                           'display (tool-islands-header-space 0))
                               (propertize " Branches" 'face 'tool-islands-title)))))
  (git-islands-set-mode-line))

(defun git-islands-refs-buffer (root)
  "Return ROOT's branches pane, creating it if needed."
  (let ((name (format " *git branches: %s*" (abbreviate-file-name root))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory root)
          (git-islands-refs-mode)
          (setq git-islands-refs-root root)
          (git-islands-refs-render)
          (current-buffer)))))

(defun git-islands-refs-row (depth label value &optional face icon)
  "Insert a branch row DEPTH deep showing LABEL, filtering the log to VALUE."
  (tool-islands-row depth
                        (propertize (concat (when icon (concat (tool-islands-icon icon) (tool-islands-gap)))
                                            (tool-islands-fit (propertize label 'face face)))
                                    'git-islands-ref (or value 'all))))

(defun git-islands-refs-render ()
  "List the repository's branches."
  (interactive)
  (let ((inhibit-read-only t)
        (branches (git-islands-branches git-islands-refs-root)))
    (erase-buffer)
    (setq magit-root-section nil)
    (magit-insert-section (git-islands-refs)
                          (git-islands-refs-row 0 "All branches" nil)
                          (git-islands-refs-row 0 "HEAD (Current Branch)" "HEAD")
                          (dolist (group `(("Local" . ,(seq-remove #'git-islands-branch-remote branches))
                                           ("Remote" . ,(seq-filter #'git-islands-branch-remote branches))))
                            (when (cdr group)
                              (magit-insert-section (git-islands-group (car group))
                                                    (tool-islands-row 0 (propertize (car group) 'face 'git-islands-group))
                                                    (magit-insert-heading)
                                                    (dolist (branch (cdr group))
                                                      (magit-insert-section (git-islands-ref (git-islands-branch-name branch))
                                                                            (git-islands-refs-row 1 (git-islands-branch-name branch) (git-islands-branch-name branch)
                                                                                                  (when (git-islands-branch-current branch) 'git-islands-ref-head))))))))
    (tool-islands-draw-chevrons)
    (tool-islands-fit-rows)
    (git-islands-refs-select)))

(defun git-islands-refs-select ()
  "Select the row of the branch the log is filtered to, or All branches."
  (let* ((log (get-buffer (format " *git log: %s*" (abbreviate-file-name git-islands-refs-root))))
         (branch (if log
                     (plist-get (buffer-local-value 'git-islands-log-filters log) :branch)
                   "HEAD"))
         (want (or branch 'all))
         (position (or (save-excursion
                         (goto-char (point-min))
                         (catch 'found
                           (while (not (eobp))
                             (when (equal (get-text-property (pos-bol) 'git-islands-ref) want)
                               (throw 'found (point)))
                             (forward-line 1))))
                       (point-min))))
    (goto-char position)
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (set-window-point window position))
    (tool-islands-highlight)))

(defun git-islands-refs-follow (root)
  "Select in ROOT's branches pane the branch its log is now filtered to."
  (when-let* ((refs (get-buffer (format " *git branches: %s*" (abbreviate-file-name root)))))
    (with-current-buffer refs
      (git-islands-refs-select))))

(defun git-islands-refs-filter ()
  "Filter the log to the branch at point."
  (interactive)
  (let ((ref (get-text-property (pos-bol) 'git-islands-ref))
        (root git-islands-refs-root))
    (if (not ref)
        (git-islands-details-toggle)
      (with-current-buffer (git-islands-log-buffer root)
        (git-islands-log-set-filter :branch (unless (eq ref 'all) ref))))))

(defun git-islands-refs-click (event)
  "Filter the log to the branch clicked at EVENT."
  (interactive "e")
  (mouse-set-point event)
  (tool-islands-highlight)
  (git-islands-refs-filter))

;;;; Tool window

(defun git-islands-log-windows (&optional frame)
  "Return FRAME's windows showing the Git tool window's buffers."
  (seq-filter (lambda (window)
                (with-current-buffer (window-buffer window)
                  (derived-mode-p 'git-islands-log-mode 'git-islands-details-mode 'git-islands-refs-mode)))
              (window-list frame 'no-minibuffer)))

(defun git-islands-log-window (&optional frame)
  "Return FRAME's window showing a commit table, or nil."
  (seq-find (lambda (window)
              (with-current-buffer (window-buffer window) (derived-mode-p 'git-islands-log-mode)))
            (window-list frame 'no-minibuffer)))

(defvar git-islands-log-refs-width '(0.15 180 . 400)
  "Width of the branches pane: (FRACTION MIN . MAX), FRACTION of the frame's
width in pixels, kept between MIN and MAX pixels.
Set before opening the log; explicit widths are used without adjustment.")

(defvar git-islands-log-details-width '(0.22 240 . 600)
  "Width of the details pane, as `git-islands-log-refs-width' gives it.
The compact default leaves room for the commit table's author column.")

(defun git-islands-log-pane-pixels (width)
  "Return the pixels of a pane WIDTH, a (FRACTION MIN . MAX), wide."
  (pcase-let ((`(,fraction ,min . ,max) width))
    (round (max min (min max (* fraction (frame-pixel-width)))))))

(defun git-islands-log-pane-columns (width)
  "Return the columns of a pane WIDTH, a (FRACTION MIN . MAX), wide."
  (max 10 (round (git-islands-log-pane-pixels width) (frame-char-width))))

(defun git-islands-log-show (root)
  "Show ROOT's Git tool window along the frame's bottom; return the table's window."
  (let* ((log (git-islands-log-buffer root))
         (window (display-buffer-in-side-window
                  log '((side . bottom) (slot . 0) (window-height . 0.38) (dedicated . t)
                        (window-parameters (no-delete-other-windows . t))))))
    (let ((refs (display-buffer-in-side-window
                 (git-islands-refs-buffer root)
                 `((side . bottom) (slot . -1) (dedicated . t)
                   (window-width . ,(git-islands-log-pane-columns git-islands-log-refs-width))
                   (window-parameters (no-other-window . t) (no-delete-other-windows . t)))))
          (details (display-buffer-in-side-window
                    (git-islands-details-buffer root)
                    `((side . bottom) (slot . 1) (dedicated . t)
                      (window-width . ,(git-islands-log-pane-columns git-islands-log-details-width))
                      (window-parameters (no-delete-other-windows . t))))))
      (tool-islands-pane-keep refs (lambda ()
                                    (git-islands-log-pane-pixels git-islands-log-refs-width)))
      (tool-islands-pane-keep details (lambda ()
                                       (git-islands-log-pane-pixels git-islands-log-details-width))))
    ;; A pixel of right fringe: without one
    ;; a selected row, which fills the window, would count as cut.
    (dolist (pane (git-islands-log-windows))
      (set-window-fringes pane 0 1))
    (unless (gethash root git-islands-status-processes)
      (git-islands-status-fetch root))
    (with-current-buffer log
      (setq git-islands-log-shown nil)
      (git-islands-log-after-command))
    window))

(defun git-islands-log-hide (&optional frame)
  "Hide FRAME's Git tool window."
  (interactive)
  (mapc #'delete-window (git-islands-log-windows frame)))

(defun git-islands-log-sync (frame)
  "Close FRAME's branches and details panes once its table is gone."
  (unless (git-islands-log-window frame)
    (mapc #'delete-window (git-islands-log-windows frame))))

;; Also when the table's window is deleted, which changes no window's buffer.
(add-hook 'window-state-change-functions #'git-islands-log-sync)

;;;###autoload
(defun git-islands-log-toggle ()
  "Focus the Git tool window; hide it when already focused."
  (interactive)
  (if-let* ((window (git-islands-log-window)))
      (if (memq (selected-window) (git-islands-log-windows))
          (git-islands-log-hide)
        (select-window window))
    (select-window (git-islands-log-show (git-islands-popup-root)))))

(defun git-islands-log-focus-details ()
  "Move to the details pane."
  (interactive)
  (when-let* ((window (seq-find (lambda (window)
                                  (with-current-buffer (window-buffer window)
                                    (derived-mode-p 'git-islands-details-mode)))
                                (window-list))))
    (select-window window)))

;;;###autoload
(defun git-islands-log-select (root hash)
  "Show ROOT's log with the commit HASH selected."
  (let ((window (git-islands-log-show root)))
    (select-window window)
    (with-current-buffer (window-buffer window)
      (if-let* ((position (git-islands-log-position hash)))
          (progn
            (goto-char position)
            (setq git-islands-log-row position git-islands-log-marked nil git-islands-log-anchor nil)
            (recenter)
            (git-islands-log-after-command))
        (setq git-islands-log-select hash)
        (when git-islands-log-done
          ;; It may be filtered out: look in every branch.
          (setq git-islands-log-filters nil)
          (git-islands-log-reload))))))

;;;###autoload
(defun git-islands-log-file (&optional file)
  "Show the history of FILE, the current buffer's file by default."
  (interactive)
  (let* ((file (or file buffer-file-name (user-error "Buffer has no file")))
         (root (or (git-islands-root (file-name-directory file))
                   (user-error "Not inside a Git repository")))
         (window (git-islands-log-show root)))
    (select-window window)
    (with-current-buffer (window-buffer window)
      (setq git-islands-log-filters (list :path (file-relative-name file root)))
      (git-islands-log-reload))))

(provide 'git-islands-log)
;;; git-islands-log.el ends here
