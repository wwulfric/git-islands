;;; git-islands-hunk-popup.el --- A single Git change in the text column -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; A non-focusing child frame owns the preview.  Keep the source window
;; and its point untouched and validate every mouse release against the
;; particular rendering on which the button was pressed.

;;; Code:

(require 'git-islands-hunk-commit)
(require 'face-remap)
(require 'tool-islands)
(declare-function posframe-show "posframe")
(declare-function posframe-hide "posframe")
(declare-function posframe-delete "posframe")
(declare-function diff-hl-update "diff-hl")
(defvar posframe-mouse-banish-function)
(defvar posframe-text-scale-factor-function)
(defvar expui-icons-style)
(defvar diff-hl-reference-revision)

(defface git-islands-hunk-disabled
  '((((background dark)) :foreground "#60646B")
    (t :foreground "#B8BBC2"))
  "Inactive change navigation."
  :group 'git-islands)

(cl-defstruct git-islands-preview snapshot hunk window buffer anchor popup child exit token marks cache
  max-scroll bar-buffer bar-frame bar-position)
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
    (dolist (event '(down-mouse-1 mouse-1 drag-mouse-1))
      (define-key map (vector event) (lookup-key map (vector 'header-line event))))
    map))

(defface git-islands-hunk-original
  '((((background dark)) :background "#252F40" :extend t)
    (t :background "#F5F8FE" :extend t))
  "Background behind the original version."
  :group 'git-islands)

(defface git-islands-hunk-toolbar
  '((((background dark)) :background "#303238" :underline "#45474C")
    (t :background "#F7F8F9" :underline "#DFE1E5"))
  "Compact change toolbar."
  :group 'git-islands)

(defun git-islands-hunk-buttons (buttons)
  "Draw BUTTONS, leaving disabled controls without an action."
  (let ((pad (tool-islands-space 6)))
    (mapconcat
     (pcase-lambda (`(,icon ,command ,help))
       (let ((button (concat pad (if command
                                     (expui-icons-icon icon :face 'tool-islands-neutral-icon)
                                   (let ((expui-icons-style 'mono))
                                     (expui-icons-icon icon :face 'git-islands-hunk-disabled)))
                             pad)))
         (if command
             (propertize button 'local-map (git-islands-hunk-button command)
                         'help-echo help 'pointer 'hand 'mouse-face 'tool-islands-toolbar-hover)
           button)))
     buttons "")))

(defun git-islands-hunk-neighbor (p delta)
  "Find the previous or next visible change in P according to the sign of DELTA."
  (let* ((snap (git-islands-preview-snapshot p))
         (project (git-islands-snapshot-source-line-function snap))
         (all (git-islands-snapshot-hunks snap))
         (ordered (if (< delta 0) (reverse all) all))
         (rest (cdr (memq (git-islands-preview-hunk p) ordered))))
    (if project (seq-find project rest) (car rest))))

(defun git-islands-hunk-toolbar (width)
  "Build controls fitting WIDTH pixels, keeping Close reachable."
  (let* ((p (git-islands-hunk-active))
         (snap (git-islands-preview-snapshot p))
         (nav (git-islands-hunk-buttons
               `(("general/up" ,(and (git-islands-hunk-neighbor p -1) 'git-islands-hunk-previous)
                  "Previous change (p)")
                 ("general/down" ,(and (git-islands-hunk-neighbor p 1) 'git-islands-hunk-next)
                  "Next change (n)"))))
         (compare (git-islands-hunk-buttons '(("vcs/diff" git-islands-hunk-expand "Diff for Range (e)"))))
         (copy (when (> (git-islands-hunk-left-count (git-islands-preview-hunk p)) 0)
                 (git-islands-hunk-buttons '(("general/copy" git-islands-hunk-copy "Copy original (c)")))))
         (edit (git-islands-hunk-buttons
                (append (when (git-islands-snapshot-writable snap)
                          '(("vcs/revert" git-islands-hunk-revert "Revert change (r)")))
                        (when (git-islands-snapshot-stage snap)
                          '(("general/add" git-islands-hunk-stage "Stage change (S)"))))))
         (commit (when (and (git-islands-snapshot-writable snap)
                            (member (git-islands-snapshot-base snap) '("HEAD" ""))
                            (git-islands-snapshot-head snap)
                            (not (buffer-local-value 'diff-hl-reference-revision
                                                     (git-islands-preview-buffer p))))
                   (let ((button (git-islands-hunk-buttons
                                  '(("vcs/commit" git-islands-hunk-commit "Commit this change (C)")))))
                     (if (< width 400) button
                       (let ((label (tool-islands-ui-text "Commit this change  " 'shadow)))
                         (dolist (key '(local-map help-echo pointer mouse-face))
                           (put-text-property 0 (length label) key (get-text-property 0 key button) label))
                         (concat button label))))))
         (close (git-islands-hunk-buttons '(("general/close" git-islands-hunk-close "Close (q)"))))
         (gap (tool-islands-space 6))
         (bar close))
    (dolist (group (list commit compare copy (concat edit gap) nav))
      (when (<= (+ 12 (string-pixel-width (concat group bar))) width)
        (setq bar (concat group bar))))
    (concat (propertize " " 'display '(space :width (4) :height 1.55 :ascent 70)) bar gap)))

(defun git-islands-hunk-original (p start text)
  "Copy only syntax faces from P's original file at START onto TEXT."
  (when (and (< (length text) git-islands-diff-refine-limit) (not (string-empty-p text)))
    (let* ((snap (git-islands-preview-snapshot p))
           (cache (or (git-islands-preview-cache p)
                      (setf (git-islands-preview-cache p) (generate-new-buffer " *Git original*")))))
      (with-current-buffer cache
        (when (zerop (buffer-size))
          (insert (git-islands-snapshot-left snap))
          ;; Keep syntax context, without visiting a file or starting user services.
          (delay-mode-hooks (funcall (buffer-local-value 'major-mode (git-islands-preview-buffer p)))))
        (let ((end (+ start (length text))))
          (font-lock-ensure start end)
          (let ((i start))
            (while (< i end)
              (let ((next (next-single-property-change i 'face nil end)))
                (when-let* ((face (get-text-property i 'face)))
                  (put-text-property (- i start) (- next start) 'face face text))
                (setq i next))))))))
  text)

(defun git-islands-hunk-clear (p)
  "Remove only the temporary marks owned by P."
  (mapc #'delete-overlay (git-islands-preview-marks p))
  (setf (git-islands-preview-marks p) nil))

(defun git-islands-hunk-track (p overlay)
  "Keep OVERLAY local to P's window and preserve its line metrics."
  (push overlay (git-islands-preview-marks p))
  (overlay-put overlay 'git-islands-hunk-preview t)
  (when (eq (overlay-buffer overlay) (git-islands-preview-buffer p))
    (overlay-put overlay 'window (git-islands-preview-window p)))
  (dolist (prop '(line-spacing line-height))
    (overlay-put overlay prop (plist-get default-text-properties prop)))
  overlay)

(defun git-islands-hunk-paint (p start end old new)
  "Mark P's source from START to END, comparing OLD and NEW."
  (let ((kind (git-islands-hunk-kind (git-islands-preview-hunk p))))
    ;; At a deletion the popup's upper border marks the gap.  Even an
    ;; overline on the following character can increase the line height.
    (unless (eq kind 'deleted)
      (let ((line (git-islands-hunk-track p (make-overlay start end))))
        (overlay-put line 'priority 1)
        (overlay-put line 'face (if (eq kind 'added) 'git-islands-diff-added
                                  'git-islands-diff-modified))))
    (when (eq kind 'modified)
      ;; Compare through the last line's content.  Keep the snapshot, the
      ;; original display and any one-sided EOF newline intact.
      (when (and (< (+ (length old) (length new)) git-islands-diff-refine-limit)
                 (string-suffix-p "\n" old) (string-suffix-p "\n" new))
        (setq old (substring old 0 -1) new (substring new 0 -1)))
      (pcase-dolist (`(,lo ,ro ,face)
                     (git-islands-diff-preview-spans old new (eq (char-syntax ?-) ?_)))
        (dolist (o (git-islands-diff-inline-marks start ro face))
          (overlay-put (git-islands-hunk-track p o) 'priority 2))
        (with-current-buffer (git-islands-preview-popup p)
          (dolist (o (git-islands-diff-inline-marks 1 lo face))
            (git-islands-hunk-track p o)))))))

(defun git-islands-hunk-bounds (width origin right)
  "Fit WIDTH between the parent frame's left edge and RIGHT.
Start at ORIGIN unless the preview needs to borrow space on the left."
  (let* ((left (min 5 origin))
         (fit (max 1 (min width (- right left 2)))))
    (cons (max left (min origin (- right fit 2))) fit)))

(defun git-islands-hunk-placement (row edges height)
  "Fit HEIGHT beside ROW inside EDGES.  Return (TOP . AVAILABLE)."
  (let ((above (- (car row) (nth 1 edges)))
        (below (- (nth 3 edges) (cdr row))))
    (if (or (>= below height) (and (< above height) (>= below above)))
        (cons (cdr row) below)
      (cons (- (car row) (min above height)) above))))

(defun git-islands-hunk-seek (event)
  "Pan the original horizontally by clicking or dragging its scroll track."
  (interactive "e")
  (let* ((p (git-islands-hunk-active))
         (window (frame-root-window (git-islands-preview-child p)))
         (limit (git-islands-preview-max-scroll p))
         (width (max 1 (- (window-body-width window t) 2)))
         (thumb (git-islands-hunk-thumb-width width limit))
         (travel (max 1 (- width thumb)))
         (origin (car (posn-x-y (event-start event))))
         (left (/ (* travel (window-hscroll window)) limit))
         (offset (if (<= left origin (+ left thumb)) (- origin left) (/ thumb 2))))
    (track-mouse
      (while (and (window-live-p window) (eq p git-islands-hunk-current)
                  (or (eq (car-safe event) 'down-mouse-1) (mouse-movement-p event)))
        (let* ((pos (event-start event))
               (x (car (posn-x-y pos))))
          (when (and (numberp x) (eq window (posn-window pos)))
            (set-window-hscroll window (max 0 (min limit (round (* (- x offset) limit) travel))))))
        (setq event (read-event))))))

(defun git-islands-hunk-thumb-width (width limit)
  "Return the thumb width for WIDTH pixels with LIMIT columns of overflow."
  (min width (max 16 (/ (* width width) (+ width (* limit (frame-char-width)))))))

(defvar git-islands-hunk-body-map)
(defun git-islands-hunk-track-bar (window)
  "Draw the original text's horizontal scroll position in WINDOW."
  (when-let* ((p git-islands-hunk-current)
              (limit (git-islands-preview-max-scroll p))
              ((> limit 0)))
    (let* ((width (max 1 (- (window-body-width window t) 2)))
           (thumb (git-islands-hunk-thumb-width width limit))
           (x (/ (* (- width thumb) (min limit (window-hscroll window))) limit)))
      (propertize
       (concat (when (> x 0) (tool-islands-space x))
               (propertize (tool-islands-space thumb)
                           'face (list :background (face-foreground 'shadow nil t)))
               (tool-islands-space (- width x thumb)))
       'local-map git-islands-hunk-body-map 'pointer 'hand))))

(defun git-islands-hunk-position (info)
  "Measure the unwrapped body once and place the two children as a unit."
  (let* ((p (plist-get info :preview))
         (frame (plist-get info :posframe))
         (w (frame-root-window frame))
         (bar (plist-get info :bar))
         (bar-height (plist-get info :bar-height))
         (bar-width (plist-get info :bar-width))
         (edges (plist-get info :edges))
         (origin (plist-get info :origin))
         (row (plist-get info :row))
         (size (unless bar
                 (window-text-pixel-size w nil nil t nil nil
                                         (with-current-buffer (window-buffer w)
                                           (eq (char-before (point-max)) ?\n)))))
         (text (or (car size) 0))
         (bounds (git-islands-hunk-bounds
                  (if bar bar-width (max bar-width (+ text (frame-char-width frame))))
                  origin (nth 2 edges)))
         (width (cdr bounds))
         (x (car bounds))
         (scroll (if (or bar (< x origin)) 0 (plist-get info :scroll)))
         (limit (max scroll (ceiling (- (+ text (frame-char-width frame)) width)
                                     (frame-char-width frame))))
         (track (if (or bar (zerop limit)) 0
                  (with-current-buffer (window-buffer w)
                    (setq-local mode-line-format
                                '(:eval (git-islands-hunk-track-bar (selected-window)))))
                  (cdr (window-text-pixel-size w 1 1 nil nil 'mode-line t))))
         (body-height (if bar 0 (min (+ (cdr size) track 2) (plist-get info :height-limit))))
         (place (git-islands-hunk-placement row edges (+ bar-height body-height)))
         (height (if bar (- bar-height 2)
                   (max 1 (- (min body-height (- (cdr place) bar-height)) 2)))))
    (unless bar
      (setf (git-islands-preview-max-scroll p) limit
            (git-islands-preview-bar-position p) (cons x (car place)))
      ;; A height cap must fall between rows even with scaled source text.
      (when (< height (+ (cdr size) track))
        (let ((fit (cdr (window-text-pixel-size w nil nil nil (max 1 (- height track)) nil t))))
          (when (> fit 0) (setq height (+ fit track)))))
      (set-window-start w 1 t)
      (unless (= scroll (window-hscroll w)) (set-window-hscroll w scroll)))
    (unless (and (= width (frame-text-width frame)) (= height (frame-text-height frame)))
      (set-frame-size frame width height t))
    (if bar (or (git-islands-preview-bar-position p) (cons x (car place)))
      (cons x (+ (car place) bar-height)))))

(defun git-islands-hunk-row (window pos gap)
  "Return the pixel edges of the visual row at POS in WINDOW, or its deletion GAP."
  ;; POS-VISIBLE-IN-WINDOW-P counts the header and tab lines.  Glyph
  ;; height alone misses extra spacing between visual rows.
  (let* ((top (cadr (window-inside-pixel-edges window)))
         (visible (pos-visible-in-window-p pos window t))
         (at (posn-at-point pos window))
         (row (and at (cdr (posn-actual-col-row at))))
         (y (if visible (max top (+ (cadr (window-pixel-edges window)) (cadr visible))) top))
         (h (or (nth 4 visible)
                (and row (car (window-line-height row window)))
                (and at (cdr (posn-object-width-height at)))
                (window-default-line-height window))))
    (cons y (if gap y (+ y h)))))

(defun git-islands-hunk-scroll ()
  "Scroll only the original version.  Stop quietly at the edges."
  (interactive)
  (let* ((p (git-islands-hunk-active))
         (frame (git-islands-preview-child p))
         (key (event-basic-type last-command-event)))
    (when (and frame (frame-live-p frame) (frame-visible-p frame))
      (let ((w (frame-root-window frame)))
        (with-current-buffer (window-buffer w)
          (if (memq key '(left right wheel-left wheel-right))
              (set-window-hscroll w (max 0 (min (or (git-islands-preview-max-scroll p) 0)
                                                (+ (window-hscroll w)
                                                   (if (memq key '(left wheel-left)) -6 6)))))
            (save-excursion
              (goto-char (window-start w))
              (let* ((rows (max 1 (window-body-height w)))
                     (step (pcase key ((or 'prior 'next) (max 1 (1- rows)))
                                  ((or 'wheel-up 'wheel-down) 3) (_ 1)))
                     (bottom (save-excursion (goto-char (point-max))
                                             (forward-line (- (if (bolp) rows (1- rows))))
                                             (point))))
                (forward-line (if (memq key '(up prior wheel-up)) (- step) step))
                (let ((start (min bottom (point))))
                  (set-window-point w start)
                  (set-window-start w start t))))))))))

(defvar git-islands-hunk-body-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line down-mouse-1] #'git-islands-hunk-seek)
    (define-key map [mode-line mouse-1] #'ignore)
    (dolist (event '([wheel-up] [wheel-down] [wheel-left] [wheel-right]))
      (define-key map event #'git-islands-hunk-scroll))
    (dolist (event '([down-mouse-1] [mouse-1] [drag-mouse-1]
                     [header-line down-mouse-1] [header-line mouse-1] [header-line drag-mouse-1]))
      (define-key map event #'ignore))
    map)
  "Keep clicks on empty areas from selecting a non-focusing child frame.")

(defun git-islands-hunk-render (p)
  "Render P from its source window, even on a child frame event."
  (with-selected-window (git-islands-preview-window p)
    (git-islands-hunk-show-child p)))

(defun git-islands-hunk-prepare (p old width)
  "Prepare P's original text OLD and a separate toolbar within WIDTH pixels."
  (let ((source (git-islands-preview-buffer p)))
    (with-current-buffer (git-islands-preview-popup p)
      (let ((inhibit-read-only t))
        (git-islands-diff-clear (current-buffer))
        (erase-buffer)
        (use-local-map git-islands-hunk-body-map)
        (dolist (var '(tab-width line-spacing default-text-properties))
          (set (make-local-variable var) (buffer-local-value var source)))
        (setq-local auto-hscroll-mode nil truncate-lines t word-wrap nil
                    mode-line-format nil
                    face-remapping-alist (copy-tree (buffer-local-value 'face-remapping-alist source))
                    buffer-quit-function #'git-islands-hunk-close)
        (face-remap-add-relative 'default 'git-islands-hunk-original)
        (dolist (face '(mode-line mode-line-inactive))
          (face-remap-add-relative face 'git-islands-hunk-original :height 55 :box nil))
        (insert old)
        (unless (bolp) (git-islands-diff-mark-eof (point-max)))
        (goto-char 1)
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)))
    (with-current-buffer (git-islands-preview-bar-buffer p)
      (let ((inhibit-read-only t)
            (bar (git-islands-hunk-toolbar width)))
        (erase-buffer)
        (use-local-map git-islands-hunk-body-map)
        (setq-local face-remapping-alist nil truncate-lines t mode-line-format nil)
        (face-remap-add-relative 'default 'git-islands-hunk-toolbar :underline nil)
        (insert bar)
        (goto-char 1)
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)
        (+ 4 (string-pixel-width bar))))))

(defun git-islands-hunk-display (p info bar)
  "Show the BAR or original text of P using their common geometry INFO."
  (posframe-show
   (if bar (git-islands-preview-bar-buffer p) (git-islands-preview-popup p))
   :position (git-islands-preview-anchor p) :poshandler #'git-islands-hunk-position
   :poshandler-extra-info (append (list :bar bar) info)
   :window-point 1 :accept-focus nil :cursor nil :lines-truncate t
   :max-height (if bar 2 18) :left-fringe 0 :right-fringe 0
   :internal-border-width 1 :respect-mode-line t
   :internal-border-color (face-attribute 'git-islands-hunk-toolbar :underline)
   :override-parameters '((height . 2) (width . 30))))

(defun git-islands-hunk-show-child (p)
  "Show P beside its trigger row, or the new change after navigation."
  (git-islands-hunk-clear p)
  (let* ((snap (git-islands-preview-snapshot p))
         (h (git-islands-preview-hunk p))
         (old (git-islands-snapshot-part snap h t))
         (new (git-islands-snapshot-part snap h nil))
         (project (git-islands-snapshot-source-line-function snap))
         (start (if project
                    (save-restriction
                      (widen)
                      (git-islands-diff-line-position
                       (or (funcall project h) (user-error "Reference no longer matches"))))
                  (1+ (car (gethash h (git-islands-snapshot-right-ranges snap))))))
         (end (+ start (length new)))
         (gutter (line-number-display-width t))
         (width (max 1 (- (window-body-width nil t) gutter 2)))
         (rows (max 2 (min 18 (/ (window-body-height nil t) (* 2 (frame-char-height))))))
         (posframe-mouse-banish-function #'ignore)
         ;; The copied default face already includes the source's text scale.
         (posframe-text-scale-factor-function (lambda (_) 0))
         (bar nil))
    (unless (and (<= (point-min) start end (point-max))
                 (equal new (buffer-substring-no-properties start end)))
      (user-error "Change outside the current view or stale"))
    (setf (git-islands-preview-token p) (gensym))
    (when (and (display-graphic-p) (not (pos-visible-in-window-p start)) (git-islands-preview-bar-frame p))
      (goto-char start)
      (recenter)
      (redisplay t))
    (when (git-islands-preview-bar-frame p) (setf (git-islands-preview-anchor p) start))
    (with-demoted-errors "Original syntax highlighting: %S"
      (git-islands-hunk-original p (1+ (car (gethash h (git-islands-snapshot-left-ranges snap)))) old))
    (setq bar (git-islands-hunk-prepare p old width))
    (let* ((edges (window-inside-pixel-edges))
           (info (list :preview p :height-limit (* rows (frame-char-height))
                       :origin (max 0 (+ (car edges) gutter -1)) :edges edges
                       :bar-width bar :bar-height (+ 4 (ceiling (* 1.55 (frame-char-height))))
                       :row (git-islands-hunk-row (selected-window) (git-islands-preview-anchor p)
                                                  (string-empty-p new))
                       :scroll (window-hscroll))))
      (git-islands-hunk-paint p start end old new)
      (setf (git-islands-preview-bar-position p) nil)
      (if (string-empty-p old)
          (when (git-islands-preview-child p) (posframe-hide (git-islands-preview-popup p)))
        (setf (git-islands-preview-child p) (git-islands-hunk-display p info nil)))
      (setf (git-islands-preview-bar-frame p) (git-islands-hunk-display p info t)))))

(defun git-islands-hunk-child-p (p frame)
  "Whether FRAME belongs to P."
  (and frame (or (eq frame (git-islands-preview-child p))
                 (eq frame (git-islands-preview-bar-frame p)))))

(defun git-islands-hunk-close (&optional deleting-child)
  "Dismiss this preview without moving point in the editor."
  (interactive)
  (when-let* ((p git-islands-hunk-current))
    (setq git-islands-hunk-current nil git-islands-hunk-pressed nil)
    (git-islands-hunk-clear p)
    (when (buffer-live-p (git-islands-preview-cache p))
      (kill-buffer (git-islands-preview-cache p)))
    (remove-hook 'delete-frame-functions #'git-islands-hunk-frame-deleted)
    (remove-hook 'window-selection-change-functions #'git-islands-hunk-selection)
    (remove-function after-focus-change-function #'git-islands-hunk-focus)
    (dolist (buffer (list (git-islands-preview-buffer p)
                          (git-islands-snapshot-source (git-islands-preview-snapshot p))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (remove-hook 'before-change-functions #'git-islands-hunk-changing t)
          (remove-hook 'kill-buffer-hook #'git-islands-hunk-close t))))
    (when-let* ((exit (git-islands-preview-exit p))) (funcall exit))
    (dolist (pair (list (cons (git-islands-preview-popup p) (git-islands-preview-child p))
                        (cons (git-islands-preview-bar-buffer p) (git-islands-preview-bar-frame p))))
      (when (buffer-live-p (car pair))
        (if (and deleting-child (eq deleting-child (cdr pair)))
            (kill-buffer (car pair))
          (posframe-delete (car pair)))))))

(defun git-islands-hunk-frame-deleted (frame)
  "Dismiss the preview when its owner FRAME is deleted."
  (when-let* ((p git-islands-hunk-current)
              (w (git-islands-preview-window p)))
    (cond ((git-islands-hunk-child-p p frame) (git-islands-hunk-close frame))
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
              ((not (git-islands-hunk-child-p p (selected-frame))))
              ((or (not (eq (selected-window) (git-islands-preview-window p)))
                   (not (eq (window-buffer) (git-islands-preview-buffer p))))))
    (git-islands-hunk-close)))

(defun git-islands-hunk-move (delta)
  "Move DELTA changes within the same preview data."
  (let* ((p (git-islands-hunk-active))
         (next (git-islands-hunk-neighbor p delta)))
    (when next
      (setf (git-islands-preview-hunk p) next)
      (condition-case err
          (git-islands-hunk-render p)
        ((error quit) (git-islands-hunk-close) (signal (car err) (cdr err)))))))

(defun git-islands-hunk-changing (&rest _)
  "Dismiss stale marks before editing the source."
  (unless git-islands-hunk-busy (git-islands-hunk-close)))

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
                                   :hunk (git-islands-preview-hunk p) :range t)))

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

(defun git-islands-hunk-commit ()
  "Read a message and confirm a commit of just the displayed working change."
  (interactive)
  (let* ((p (git-islands-hunk-active))
         (token (git-islands-preview-token p))
         (snap (git-islands-preview-snapshot p))
         (h (git-islands-preview-hunk p))
         (git-islands-hunk-busy t)
         (use-dialog-box nil))
    (select-window (git-islands-preview-window p))
    (git-islands-hunk-commit-check snap h)
    (when-let* ((exit (git-islands-preview-exit p))) (funcall exit))
    (unwind-protect
        (let* ((history-add-new-input nil)
               (msg (string-trim (read-string "Commit this change: " nil 'git-islands-message-history))))
          (when (string-empty-p msg) (user-error "Enter a commit message"))
          (when (y-or-n-p
                 (format "Commit only %s at line %d (+%d/−%d) with message %S? "
                         (git-islands-snapshot-path snap) (car (git-islands-diff-side-lines h nil))
                         (git-islands-hunk-right-count h) (git-islands-hunk-left-count h) msg))
            (unless (and (eq p (git-islands-hunk-active)) (eq token (git-islands-preview-token p))
                         (eq (selected-window) (git-islands-preview-window p)))
              (user-error "Preview changed"))
            (git-islands-hunk-commit-start snap h msg)
            (git-islands-hunk-close)))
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
    (git-islands-diff-apply-index root (git-islands-snapshot-path snap)
                                  (git-islands-snapshot-index snap) (git-islands-hunk-proposal snap h))
    (git-islands-hunk-finish p)
    (git-islands-refresh root)))

(defvar git-islands-hunk-map
  (let ((map (make-sparse-keymap)))
    (dolist (k '("p" "[" "{")) (define-key map k #'git-islands-hunk-previous))
    (dolist (k '("n" "]" "}")) (define-key map k #'git-islands-hunk-next))
    (dolist (k '("q" [escape] "\C-g")) (define-key map k #'git-islands-hunk-close))
    (dolist (k '([up] [down] [left] [right] [prior] [next]))
      (define-key map k #'git-islands-hunk-scroll))
    (define-key map "c" #'git-islands-hunk-copy)
    (define-key map "e" #'git-islands-hunk-expand)
    (define-key map "r" #'git-islands-hunk-revert)
    (define-key map "C" #'git-islands-hunk-commit)
    (define-key map "S" #'git-islands-hunk-stage)
    map)
  "Keys while a Git Islands preview is visible.")

(defun git-islands-hunk-keep ()
  "Keep the transient bindings for preview commands and popup mouse events."
  (or git-islands-hunk-busy
      (and git-islands-hunk-current
           (or (memq this-command '(git-islands-hunk-next git-islands-hunk-previous
                                    git-islands-hunk-copy git-islands-hunk-expand
                                    git-islands-hunk-revert git-islands-hunk-stage git-islands-hunk-commit
                                    git-islands-hunk-scroll git-islands-hunk-close))
               (when-let* (((consp last-input-event))
                           (start (event-start last-input-event))
                           ((posnp start))
                           (window (posn-window start))
                           ((window-live-p window)))
                 (git-islands-hunk-child-p git-islands-hunk-current (window-frame window)))))))

(defun git-islands-hunk-popup (snapshot hunk window position)
  "Preview HUNK of SNAPSHOT at POSITION in WINDOW."
  (git-islands-hunk-close)
  (let ((p (make-git-islands-preview :snapshot snapshot :hunk hunk :window window
                                     :buffer (window-buffer window) :anchor position
                                     :bar-buffer (generate-new-buffer " *Git controls*")
                                     :popup (generate-new-buffer " *Git change*")))
        opened)
    (setq git-islands-hunk-current p)
    (unwind-protect
        (progn
          (git-islands-hunk-render p)
          (dolist (buffer (list (git-islands-preview-buffer p) (git-islands-snapshot-source snapshot)))
            (with-current-buffer buffer
              (add-hook 'before-change-functions #'git-islands-hunk-changing nil t)
              (add-hook 'kill-buffer-hook #'git-islands-hunk-close nil t)))
          (add-hook 'delete-frame-functions #'git-islands-hunk-frame-deleted)
          (add-hook 'window-selection-change-functions #'git-islands-hunk-selection)
          (add-function :after after-focus-change-function #'git-islands-hunk-focus)
          (git-islands-hunk-bind p)
          (setq opened t))
      (unless opened (git-islands-hunk-close)))))

(provide 'git-islands-hunk-popup)
;;; git-islands-hunk-popup.el ends here
