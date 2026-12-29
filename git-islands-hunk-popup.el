;;; git-islands-hunk-popup.el --- A single Git change in the text column -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; A non-focusing child frame owns the preview.  Keep the source window
;; and its point untouched and validate every mouse release against the
;; particular rendering on which the button was pressed.

;;; Code:

(require 'git-islands-snapshot)
(require 'diff-mode)
(require 'face-remap)
(require 'tool-islands)
(declare-function posframe-show "posframe")
(declare-function posframe-delete "posframe")
(declare-function diff-hl-update "diff-hl")
(defvar posframe-mouse-banish-function)

(cl-defstruct git-islands-preview snapshot hunk window buffer anchor popup child exit token)
(defvar git-islands-hunk-current nil)
(defvar git-islands-hunk-pressed nil)
(defvar git-islands-hunk-busy nil)

(defun git-islands-hunk-active ()
  "Return the live preview."
  (let ((p git-islands-hunk-current))
    (unless (and p (window-live-p (git-islands-preview-window p))
                 (eq (window-buffer (git-islands-preview-window p)) (git-islands-preview-buffer p)))
      (user-error "Preview is no longer active"))
    p))

(defun git-islands-hunk-button (command)
  "Return a release-only binding for COMMAND tied to this rendering."
  (let ((map (make-sparse-keymap))
        (token (git-islands-preview-token (git-islands-hunk-active))))
    (define-key map [header-line down-mouse-1]
                (lambda () (interactive)
                  (setq git-islands-hunk-pressed (unless git-islands-hunk-busy map))))
    (define-key map [header-line drag-mouse-1]
                (lambda () (interactive) (setq git-islands-hunk-pressed nil)))
    (define-key map [header-line mouse-1]
                (lambda ()
                  (interactive)
                  (let ((pressed git-islands-hunk-pressed))
                    (setq git-islands-hunk-pressed nil)
                    (when (and (not git-islands-hunk-busy) (eq pressed map) git-islands-hunk-current
                               (eq token (git-islands-preview-token git-islands-hunk-current)))
                      (select-window (git-islands-preview-window (git-islands-hunk-active)))
                      (call-interactively command)))))
    map))

(defun git-islands-hunk-buttons (buttons)
  "Draw BUTTONS as in the tool windows, but act only on release.
A press must not move or dismiss the popup under the pointer, and
dragging away must cancel an action such as Revert."
  (let ((pad (tool-islands-space 7)))
    (concat
     (mapconcat
      (pcase-lambda (`(,icon ,command ,help))
        (let ((map (git-islands-hunk-button command)))
          (propertize (concat pad (expui-icons-icon icon :face 'tool-islands-neutral-icon) pad)
                      'local-map map 'help-echo help 'pointer 'hand
                      'mouse-face 'tool-islands-toolbar-hover)))
      buttons "")
     (tool-islands-space tool-islands-toolbar-margin))))

(defun git-islands-hunk-toolbar (width line added removed)
  "Build the preview toolbar for WIDTH pixels, LINE and ADDED/REMOVED counts."
  (let* ((snap (git-islands-preview-snapshot (git-islands-hunk-active)))
         (nav (git-islands-hunk-buttons
               '(("general/up" git-islands-hunk-previous "Previous change (p)")
                 ("general/down" git-islands-hunk-next "Next change (n)"))))
         (actions
          (git-islands-hunk-buttons
           (append
            (when (> removed 0)
              '(("general/copy" git-islands-hunk-copy "Copy original (c)")))
            '(("vcs/diff" git-islands-hunk-expand "Compare changes (e)"))
            (when (git-islands-snapshot-writable snap)
              '(("vcs/revert" git-islands-hunk-revert "Revert change (r)")))
            (when (git-islands-snapshot-stage snap)
              '(("general/add" git-islands-hunk-stage "Stage change (S)"))))))
         (close (git-islands-hunk-buttons '(("general/close" git-islands-hunk-close "Close (q)"))))
         (label (propertize (format "  %s  ·  Line %d   " (git-islands-snapshot-label (git-islands-snapshot-base snap)) line)
                            'face '(:inherit (tool-islands-font shadow) :height 0.92)))
         (counts (concat
                  (when (> added 0)
                    (propertize (format "+%d" added) 'face '(:inherit success :height 0.92)))
                  (when (and (> added 0) (> removed 0)) "  ")
                  (when (> removed 0)
                    (propertize (format "−%d" removed) 'face '(:inherit error :height 0.92)))))
         (right (string-pixel-width (concat actions close)))
         (room (- width right (string-pixel-width nav) 16)))
    ;; Drop the line label first, then the counts.  Keep Close reachable
    ;; even when a split is too narrow for a full set of controls.
    (concat
     (propertize " " 'display '(space :width (6) :height 1.55 :ascent 70))
     (when (>= room 0) nav)
     (when (>= room (string-pixel-width (concat label counts))) label)
     (when (>= room (string-pixel-width counts)) counts)
     (if (> width (+ right 10))
         (concat (propertize " " 'display `(space :align-to (- right (,right)))) actions)
       (propertize " " 'display `(space :align-to (- right (,(string-pixel-width close))))))
     close)))

(defun git-islands-hunk-style (columns line)
  "Style the preview for source LINE and return its width up to COLUMNS.
Keep the underlying patch intact for selection and Copy original."
  (setq-local face-remapping-alist nil)
  (face-remap-add-relative 'default :height 0.9)
  (face-remap-add-relative 'header-line :underline
                           (face-attribute 'tool-islands-header :underline nil t))
  ;; Keep the buffer read-only, but let the popup own p/n, r and q.
  (setq-local diff-mode-read-only nil
              line-spacing 0.15
              word-wrap t
              word-wrap-by-category t
              truncate-partial-width-windows nil
              buffer-quit-function #'git-islands-hunk-close)

  (let ((added 0) (removed 0) (width (min 54 columns))
        (ink (face-foreground 'default nil t)))
    (save-excursion
      (with-silent-modifications
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((start (point))
                 (kind (pcase (char-after)
                         (?+ (cl-incf added) 'diff-added)
                         (?- (cl-incf removed) 'diff-removed))))
            ;; Allow for the wider sign gutter and two columns at the right.
            ;; Stop measuring once the preview reaches the wrapping limit.
            (when (< width columns)
              (end-of-line)
              (setq width (min columns (max width (+ 5 (current-column))))))
            (forward-line 1)
            ;; Prefixes are outside the text Emacs considers for word wrap.
            (put-text-property start (point) 'wrap-prefix (propertize "    " 'face kind))
            (put-text-property start (point) 'line-prefix
                               (propertize (pcase kind
                                             ('diff-added " +  ")
                                             ('diff-removed " −  ")
                                             (_ "    "))
                                           'face kind))
            (put-text-property start (point) 'face
                               (if kind `(:inherit ,kind :foreground ,ink :extend t) 'shadow))
            (when kind (put-text-property start (1+ start) 'display ""))))))
    (setq-local header-line-format
                (git-islands-hunk-toolbar (* width (frame-char-width)) line added removed))
    width))

(defun git-islands-hunk-popup-height (info)
  "Account for the rendered toolbar before positioning the child in INFO.
On its first fit Emacs estimates the header using the default font.
Fit the wrapped text once on opening, bounded by the source window."
  (let* ((frame (plist-get info :posframe))
         (window (frame-root-window frame))
         (available (max 1 (- (window-body-height (plist-get info :parent-window) t) 2)))
         (header (cdr (window-text-pixel-size window 1 1 nil nil t t)))
         (row (window-default-line-height window))
         ;; Y-LIMIT bounds just the body.  Let Emacs stop at a row boundary
         ;; and return the total including the toolbar, even on a short split.
         (body (min (max 1 (- available header))
                    (max (* 3 row) (- (plist-get info :height-limit) header))))
         ;; Measure one row past the limit first.  A tight Y-LIMIT can
         ;; drop the descent of a taller final line in mixed CJK text.
         (text (cdr (window-text-pixel-size window nil nil nil (+ body row) t)))
         (target (if (<= text (+ body header)) text
                   (min available (cdr (window-text-pixel-size window nil nil nil body t))))))
    (unless (= target (frame-text-height frame))
      (set-frame-height frame target nil t))
    (frame-pixel-height frame)))

(defun git-islands-hunk-position (info)
  "Anchor the popup inside the source text column described by INFO."
  (let* ((window (plist-get info :parent-window))
         (edges (window-inside-pixel-edges window))
         (top (nth 1 edges))
         (bottom (nth 3 edges))
         (height (git-islands-hunk-popup-height info))
         (pos (posn-at-point (plist-get info :position) window))
         (y (+ top (or (cdr (posn-x-y pos)) 0)))
         (below (+ y (max (or (cdr (posn-object-width-height pos)) 0)
                          (window-default-line-height window)) 5)))
    (cons (car edges)
          (max top (if (<= (+ below height) bottom) below (- y height 5))))))

(defun git-islands-hunk-insert (text prefix)
  "Show TEXT, including a missing final newline, with PREFIX."
  (unless (string-empty-p text)
    (let ((start (point)))
      (insert text)
      (unless (bolp) (insert "\n"))
      (save-excursion
        (goto-char start)
        (while (not (eobp)) (insert prefix) (forward-line 1))))
    (unless (string-suffix-p "\n" text) (insert "  ∅ No final newline\n"))))

(defvar git-islands-hunk-body-map
  (let ((map (make-sparse-keymap)))
    (dolist (event '([down-mouse-1] [mouse-1] [drag-mouse-1]
                     [header-line down-mouse-1] [header-line mouse-1] [header-line drag-mouse-1]))
      (define-key map event #'ignore))
    map)
  "Keep clicks on empty areas from selecting a non-focusing child frame.")

(defun git-islands-hunk-render (p)
  "Render P from its source window, even on a child frame event."
  (with-selected-window (git-islands-preview-window p)
    (git-islands-hunk-show-child p)))

(defun git-islands-hunk-show-child (p)
  "Fit P to the selected editor."
  (let* ((snap (git-islands-preview-snapshot p))
         (h (git-islands-preview-hunk p))
         (line (car (git-islands-diff-side-lines h nil)))
         (buffer (git-islands-preview-popup p))
         (columns (max 1 (min 96 (/ (- (window-body-width nil t) 2) (frame-char-width)))))
         (rows (max 2 (min 18 (/ (window-body-height nil t) (* 2 (frame-char-height))))))
         (posframe-mouse-banish-function #'ignore)
         (width (with-current-buffer buffer
                  (let ((inhibit-read-only t))
                    (use-local-map git-islands-hunk-body-map)
                    (setf (git-islands-preview-token p) (gensym))
                    (erase-buffer)
                    (git-islands-hunk-insert (git-islands-snapshot-part snap h t) "-")
                    (git-islands-hunk-insert (git-islands-snapshot-part snap h nil) "+")
                    (goto-char (point-min))
                    (setq buffer-read-only t)
                    (set-buffer-modified-p nil)
                    (git-islands-hunk-style columns line)))))
    (setf (git-islands-preview-child p)
          (posframe-show
           buffer :position (git-islands-preview-anchor p) :poshandler #'git-islands-hunk-position
           :poshandler-extra-info (list :height-limit (* rows (frame-char-height)))
           :window-point 1 :accept-focus nil :cursor nil :lines-truncate nil
           :min-width width :max-width columns :max-height rows
           :internal-border-width 1 :respect-header-line t
           :override-parameters '((height . 4) (width . 54))))))

(defun git-islands-hunk-close (&optional deleting-child)
  "Dismiss this preview without moving point in the editor."
  (interactive)
  (when-let* ((p git-islands-hunk-current))
    (setq git-islands-hunk-current nil git-islands-hunk-pressed nil)
    (remove-hook 'delete-frame-functions #'git-islands-hunk-frame-deleted)
    (remove-hook 'window-selection-change-functions #'git-islands-hunk-selection)
    (remove-function after-focus-change-function #'git-islands-hunk-focus)
    (dolist (buffer (list (git-islands-preview-buffer p)
                          (git-islands-snapshot-source (git-islands-preview-snapshot p))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (remove-hook 'kill-buffer-hook #'git-islands-hunk-close t))))
    (when-let* ((exit (git-islands-preview-exit p))) (funcall exit))
    (when (buffer-live-p (git-islands-preview-popup p))
      (if deleting-child
          (kill-buffer (git-islands-preview-popup p))
        (posframe-delete (git-islands-preview-popup p))))))

(defun git-islands-hunk-frame-deleted (frame)
  "Dismiss the preview when its owner FRAME is deleted."
  (when-let* ((p git-islands-hunk-current)
              (w (git-islands-preview-window p)))
    (cond ((eq frame (git-islands-preview-child p)) (git-islands-hunk-close t))
          ((or (not (window-live-p w)) (eq frame (window-frame w)))
           (git-islands-hunk-close)))))

(defun git-islands-hunk-focus ()
  "Ignore uncertain focus reports from window managers."
  (when-let* ((p git-islands-hunk-current)
              ((not git-islands-hunk-busy))
              (w (git-islands-preview-window p))
              ((or (not (window-live-p w)) (null (frame-focus-state (window-frame w))))))
    (git-islands-hunk-close)))

(defun git-islands-hunk-selection (_frame)
  "Close when leaving the source editor."
  (when-let* ((p git-islands-hunk-current)
              ((not git-islands-hunk-busy))
              ((not (active-minibuffer-window)))
              ((not (eq (selected-frame) (git-islands-preview-child p))))
              ((or (not (eq (selected-window) (git-islands-preview-window p)))
                   (not (eq (window-buffer) (git-islands-preview-buffer p))))))
    (git-islands-hunk-close)))

(defun git-islands-hunk-move (delta)
  "Move DELTA changes within the same preview data."
  (let* ((p (git-islands-hunk-active))
         (hunks (git-islands-snapshot-hunks (git-islands-preview-snapshot p)))
         (index (+ delta (seq-position hunks (git-islands-preview-hunk p) #'eq))))
    (unless (<= 0 index (1- (length hunks))) (user-error "No more changes"))
    (setf (git-islands-preview-hunk p) (nth index hunks))
    (git-islands-hunk-render p)))

(defun git-islands-hunk-next ()
  "Preview the next change."
  (interactive) (git-islands-hunk-move 1))
(defun git-islands-hunk-previous ()
  "Preview the previous change."
  (interactive) (git-islands-hunk-move -1))

(defun git-islands-hunk-copy ()
  "Copy the exact original text, preserving the last newline."
  (interactive)
  (let* ((p (git-islands-hunk-active))
         (text (git-islands-snapshot-part (git-islands-preview-snapshot p)
                                          (git-islands-preview-hunk p) t)))
    (when (string-empty-p text) (user-error "No original lines"))
    (kill-new text)))

(defun git-islands-hunk-expand ()
  "Open this same change in the Git Islands viewer."
  (interactive)
  (let ((p (git-islands-hunk-active)))
    (git-islands-hunk-close)
    (select-window (git-islands-preview-window p))
    (git-islands-diff-show-snapshot (git-islands-preview-snapshot p)
                                   :hunk (git-islands-preview-hunk p))))

(defun git-islands-hunk-finish (p)
  "Close P and refresh the source's fringe."
  (git-islands-hunk-close)
  (when (buffer-live-p (git-islands-preview-buffer p))
    (with-current-buffer (git-islands-preview-buffer p)
      (when (bound-and-true-p diff-hl-mode) (diff-hl-update)))))

(defvar git-islands-hunk-map)
(defun git-islands-hunk-bind (p)
  "Install temporary keys until P is dismissed or suspended."
  (setf (git-islands-preview-exit p)
        (set-transient-map
         git-islands-hunk-map #'git-islands-hunk-keep
         (lambda ()
           (setf (git-islands-preview-exit p) nil)
           (when (and (eq p git-islands-hunk-current) (not git-islands-hunk-busy))
             (git-islands-hunk-close))))))

(defun git-islands-hunk-revert ()
  "Confirm a single working-copy edit."
  (interactive)
  (let* ((p (git-islands-hunk-active))
         (token (git-islands-preview-token p))
         (git-islands-hunk-busy t))
    (select-window (git-islands-preview-window p))
    ;; In a minibuffer confirmation, n must mean no, not next change.
    (when-let* ((exit (git-islands-preview-exit p))) (funcall exit))
    (unwind-protect
        (when (git-islands-snapshot-revert
               (git-islands-preview-snapshot p) (git-islands-preview-hunk p)
               (lambda ()
                 (unless (and (eq p (git-islands-hunk-active))
                              (eq token (git-islands-preview-token p))
                              (eq (selected-window) (git-islands-preview-window p)))
                   (user-error "Preview changed"))))
          (git-islands-hunk-finish p))
      (when (eq p git-islands-hunk-current) (git-islands-hunk-bind p)))))

(defun git-islands-hunk-stage ()
  "Stage the displayed index-to-working change."
  (interactive)
  (let* ((p (git-islands-hunk-active))
         (snap (git-islands-preview-snapshot p))
         (h (git-islands-preview-hunk p))
         (root (git-islands-snapshot-root snap)))
    (unless (git-islands-snapshot-stage snap) (user-error "Stage from the Commit window"))
    (git-islands-snapshot-check snap h)
    (with-temp-buffer
      (insert (git-islands-snapshot-left snap))
      (pcase-let ((`(,beg . ,end) (git-islands-snapshot-range h t)))
        (delete-region beg end)
        (goto-char beg)
        (insert (git-islands-snapshot-part snap h nil))
        (git-islands-diff-apply-index root (git-islands-snapshot-path snap)
                                      (git-islands-snapshot-index snap) (buffer-string))))
    (git-islands-hunk-finish p)
    (git-islands-refresh root)))

(defvar git-islands-hunk-map
  (let ((map (make-sparse-keymap)))
    (dolist (k '("p" "[" "{")) (define-key map k #'git-islands-hunk-previous))
    (dolist (k '("n" "]" "}")) (define-key map k #'git-islands-hunk-next))
    (dolist (k '("q" [escape] "\C-g")) (define-key map k #'git-islands-hunk-close))
    (define-key map "c" #'git-islands-hunk-copy)
    (define-key map "e" #'git-islands-hunk-expand)
    (define-key map "r" #'git-islands-hunk-revert)
    (define-key map "S" #'git-islands-hunk-stage)
    map)
  "Keys while a Git Islands preview is visible.")

(defun git-islands-hunk-keep ()
  "Keep the transient bindings for preview commands and popup mouse events."
  (or git-islands-hunk-busy
      (and git-islands-hunk-current
           (or (memq this-command '(git-islands-hunk-next git-islands-hunk-previous
                                    git-islands-hunk-copy git-islands-hunk-expand
                                    git-islands-hunk-revert git-islands-hunk-stage
                                    git-islands-hunk-close))
               (when-let* ((child (git-islands-preview-child git-islands-hunk-current))
                           ((frame-live-p child))
                           ((consp last-input-event))
                           (start (event-start last-input-event))
                           ((posnp start)))
                 (eq (posn-window start) (frame-root-window child)))))))

(defun git-islands-hunk-popup (snapshot hunk window position)
  "Preview HUNK of SNAPSHOT at POSITION in WINDOW."
  (git-islands-hunk-close)
  (let ((p (make-git-islands-preview :snapshot snapshot :hunk hunk :window window
                                     :buffer (window-buffer window) :anchor position
                                     :popup (generate-new-buffer " *Git change*")))
        opened)
    (setq git-islands-hunk-current p)
    (unwind-protect
        (progn
          (git-islands-hunk-render p)
          (dolist (buffer (list (git-islands-preview-buffer p) (git-islands-snapshot-source snapshot)))
            (with-current-buffer buffer (add-hook 'kill-buffer-hook #'git-islands-hunk-close nil t)))
          (add-hook 'delete-frame-functions #'git-islands-hunk-frame-deleted)
          (add-hook 'window-selection-change-functions #'git-islands-hunk-selection)
          (add-function :after after-focus-change-function #'git-islands-hunk-focus)
          (git-islands-hunk-bind p)
          (setq opened t))
      (unless opened (git-islands-hunk-close)))))

(provide 'git-islands-hunk-popup)
;;; git-islands-hunk-popup.el ends here
