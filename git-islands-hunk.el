;;; git-islands-hunk.el --- Optional diff-hl integration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; diff-hl owns the markers.  Treat them as hints about a layer, never
;; as coordinates for an edit.  Only a fresh Git comparison supplies those.

;;; Code:

(require 'git-islands-snapshot)
(require 'git-islands-hunk-popup)

(defvar diff-hl-mode)
(defvar diff-hl-side)
(defvar diff-hl-reference-revision)
(defvar diff-hl-show-staged-changes)
(defvar diff-hl-highlight-reference-function)
(defvar diff-hl-show-hunk-function)
(defvar diff-hl-show-hunk--hide-function)
(declare-function diff-hl-show-hunk-hide "diff-hl-show-hunk")
(declare-function diff-hl-update "diff-hl")
(declare-function posframe-workable-p "posframe")

(defface git-islands-hunk-whitespace
  '((((background dark)) :inherit fringe :foreground "#896944")
    (t :inherit fringe :foreground "#F6DFC4"))
  "Working lines whose only change is horizontal whitespace."
  :group 'git-islands)

(defvar git-islands-hunk-spacing (make-hash-table :test #'eq :weakness 'key)
  "Whitespace-only lines keyed by diff-hl's actual change objects.
Their identities survive the async handoff, unlike the diff buffer.")

(defun git-islands-hunk-read-spacing (original buffer)
  "Record whitespace-only edits while ORIGINAL's patch is still in BUFFER."
  (let ((changes (funcall original buffer)))
    (when changes
      (with-current-buffer buffer
        (save-excursion
          (save-match-data
            (goto-char (point-min))
            (cl-loop for change in changes
                     while (re-search-forward "^@@ -[0-9,]+ [+][0-9,]+ @@" nil t)
                     when (and (eq (nth 3 change) 'change)
                               (< (+ (nth 1 change) (nth 2 change)) 400))
                     do
                     (forward-line 1)
                     (let (removed added (size 0))
                       (while (and (< size git-islands-diff-refine-limit)
                                   (looking-at "^[-+\\\\]"))
                         (let ((end (pos-eol)))
                           (cl-incf size (- end (point)))
                           (when (< size git-islands-diff-refine-limit)
                             (let ((text (buffer-substring-no-properties (1+ (point)) end)))
                               (pcase (char-after)
                                 (?- (push (concat text "\n") removed))
                                 (?+ (push (concat text "\n") added))))))
                         (forward-line 1))
                       (when-let* (((< size git-islands-diff-refine-limit))
                                   (matches (git-islands-diff-spacing-matches
                                             (apply #'concat (nreverse removed))
                                             (apply #'concat (nreverse added)))))
                         (puthash change matches git-islands-hunk-spacing))))))))
    changes))

(defun git-islands-hunk-color-spacing (original changes reuse)
  "Tint only matching working markers returned by ORIGINAL for CHANGES and REUSE."
  (let ((markers (funcall original changes reuse)))
    (when (and (display-graphic-p) (> (hash-table-count git-islands-hunk-spacing) 0))
      (save-restriction
        (widen)
        (save-excursion
          (let ((remaining markers))
            (dolist (change changes)
              (dolist (match (gethash change git-islands-hunk-spacing))
                (when-let* ((o (nth (car match) remaining))
                            (s (overlay-get o 'before-string))
                            ((> (length s) 0))
                            (display (get-text-property 0 'display s))
                            ((consp (car-safe display)))
                            ((eq (nth 2 (car display)) 'diff-hl-change)))
                  (goto-char (overlay-start o))
                  (when (equal (cdr match) (buffer-substring-no-properties (point) (pos-eol)))
                    ;; Both the string and the display list are shared by diff-hl.
                    (let ((copy (copy-sequence s))
                          (spec (copy-tree display)))
                      (setf (nth 2 (car spec)) 'git-islands-hunk-whitespace)
                      (put-text-property 0 1 'display spec copy)
                      (overlay-put o 'before-string copy)))))
              (setq remaining (nthcdr (max 1 (nth 1 change)) remaining)))))))
    markers))

(defun git-islands-hunk-margin-layer (string)
  "Identify the diff-hl layer of a margin glyph STRING, if any."
  (when (and (stringp string) (> (length string) 0))
    (pcase (get-text-property 0 'face string)
      ((or 'diff-hl-margin-reference-change 'diff-hl-margin-reference-insert
           'diff-hl-margin-reference-delete) 'reference)
      ((or 'diff-hl-margin-change 'diff-hl-margin-insert 'diff-hl-margin-delete)
       'working))))

(defun git-islands-hunk-marker-layer (display)
  "Read the layer from diff-hl's fringe or margin DISPLAY spec."
  (pcase display
    (`((margin ,_) ,glyph) (git-islands-hunk-margin-layer glyph))
    (`((,(or 'left-fringe 'right-fringe) ,_ ,face))
     (cond ((memq face '(diff-hl-reference-change diff-hl-reference-insert
                         diff-hl-reference-delete)) 'reference)
           ((memq face '(diff-hl-change diff-hl-insert diff-hl-delete
                         git-islands-hunk-whitespace)) 'working)))))

(defun git-islands-hunk-marker (position)
  "Return the diff-hl layer on the line of POSITION, or nil on blank lines."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char position)
      (let* ((bol (pos-bol)) (end (min (point-max) (1+ (pos-eol))))
             (overlays (overlays-in bol end))
             marked working reference)
        (dolist (o overlays)
          (when (overlay-get o 'diff-hl)
            (when (and (overlay-get o 'diff-hl-hunk)
                       (if (= (overlay-start o) (overlay-end o))
                           (= bol (overlay-start o))
                         (and (< (overlay-start o) end) (< bol (overlay-end o)))))
              (setq marked t))
            (when-let* (((= bol (overlay-start o)))
                        (prefix (overlay-get o 'before-string))
                        ((> (length prefix) 0))
                        (display (get-text-property 0 'display prefix))
                        (layer (git-islands-hunk-marker-layer display)))
              (if (eq layer 'reference) (setq reference t) (setq working t)))))
        (when marked
          (cond ((eq working reference) 'unknown)
                (reference 'reference)
                (t 'working)))))))

(defun git-islands-hunk-overlap (item change)
  "Check if working CHANGE affects reference ITEM on the shared revision."
  (let ((range (git-islands-diff-side-lines item nil))
        (start (git-islands-hunk-left-start change))
        (count (git-islands-hunk-left-count change)))
    (if (zerop count)
        ;; Inserting immediately before the range only shifts it.
        (if (zerop (git-islands-hunk-right-count item))
            (= (car range) (1+ start))
          (and (<= (car range) start) (< start (cdr range))))
      (and (< (car range) (+ start count)) (<= start (cdr range))))))

(defun git-islands-hunk-resolve (buffer line layer)
  "Return (SNAPSHOT HUNK LINE) for BUFFER's absolute LINE and marker LAYER."
  (with-current-buffer buffer
    (let* ((rev diff-hl-reference-revision)
           (hide (not diff-hl-show-staged-changes))
           (dual (and diff-hl-highlight-reference-function (or hide rev)))
           (middle (if hide "" "HEAD"))
           (base (if dual middle (or rev middle)))
           (work (git-islands-snapshot-capture
                  buffer base :writable (or (eq layer 'working)
                                            (and (eq layer 'unknown) (not dual)))
                  :stage (and hide (not rev)) :origin 'diff-hl))
           (changes (git-islands-snapshot-hunks work))
           (hit (git-islands-snapshot-match work line))
           (reference
            (or (eq layer 'reference)
                (and dual (eq layer 'unknown)
                     (equal (completing-read "Read-only comparison: "
                                             '("Working changes" "Reference changes") nil t)
                            "Reference changes")))))
      ;; A revision or layer switch can leave both the file tick and HEAD
      ;; unchanged.  Never let the previous marker's actions survive it.
      (setf (git-islands-snapshot-valid-p work)
            (lambda ()
              (and (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (and (equal rev diff-hl-reference-revision)
                          (eq hide (not diff-hl-show-staged-changes))
                          (equal dual (and diff-hl-highlight-reference-function (or hide rev))))))))
      (if (not reference)
          (list work hit line)
        (unless dual (user-error "Reference changed. Refresh the markers"))
        (let* ((mapped (git-islands-diff-map-line changes line nil))
               (ref (git-islands-snapshot-capture buffer (or rev "HEAD")
                                                  :target middle :origin 'diff-hl))
               (item (git-islands-snapshot-match ref mapped)))
          (git-islands-snapshot-check work)
          (setf (git-islands-snapshot-valid-p ref) (git-islands-snapshot-valid-p work))
          (unless (equal (git-islands-snapshot-left work) (git-islands-snapshot-right ref))
            (user-error "Reference changed during comparison"))
          ;; Reference coordinates belong to the index or HEAD.  Project
          ;; only unambiguous ranges onto the working buffer for p/n.
          (setf (git-islands-snapshot-source-line-function ref)
                (lambda (h)
                  (let* ((first (car (git-islands-diff-side-lines h nil)))
                         (live (git-islands-diff-map-line changes first t)))
                    (unless (or (git-islands-snapshot-match work live)
                                (seq-some (lambda (change) (git-islands-hunk-overlap h change)) changes))
                      live))))
          (list ref
                (and item (not hit)
                     (= line (git-islands-diff-map-line changes mapped t))
                     (funcall (git-islands-snapshot-source-line-function ref) item)
                     item)
                mapped))))))

(defun git-islands-hunk-supported-p ()
  "Whether this buffer uses the supported local Git GUI workflow."
  (and (bound-and-true-p diff-hl-mode)
       (display-graphic-p)
       (not (frame-parent))
       (memq diff-hl-show-hunk-function '(diff-hl-show-hunk-inline diff-hl-show-hunk-posframe))
       (let ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
         (and file (not (file-remote-p file)) (eq 'Git (vc-backend file))))
       (require 'posframe nil t) (posframe-workable-p)))

(defun git-islands-hunk-open (window pos layer compare)
  "Preview or COMPARE a confirmed marker at POS in WINDOW."
  (git-islands-hunk-close)
  (when (bound-and-true-p diff-hl-show-hunk--hide-function) (diff-hl-show-hunk-hide))
  (select-window window)
  (let ((line (line-number-at-pos pos t)))
    (pcase-let ((`(,snapshot ,hunk ,mapped)
                 (git-islands-hunk-resolve (current-buffer) line layer)))
      (if (or compare (not hunk))
          (progn
            (unless hunk (message "No unique change here. Showing a read-only overview"))
            (git-islands-diff-show-snapshot snapshot :line mapped :hunk hunk :overview (not hunk) :range t))
        (git-islands-hunk-popup snapshot hunk window pos)))))

(defvar git-islands-hunk-fringe-strings (make-hash-table :test #'eq :weakness 'key)
  "Decorated copies of diff-hl's shared fringe strings.")

(defun git-islands-hunk-fringe (original &rest args)
  "Add a pointer and hover hint to ORIGINAL's marker for ARGS."
  (let ((s (apply original args)))
    (if (not (and (display-graphic-p) (stringp s) (> (length s) 0))) s
      (or (gethash s git-islands-hunk-fringe-strings)
          (puthash s (propertize s 'git-islands-marker t 'mouse-face 'highlight
                                 'pointer 'hand 'help-echo "Preview this Git change")
                   git-islands-hunk-fringe-strings)))))

(defun git-islands-hunk-eof-hit-p (pos window y)
  "Return non-nil when body coordinate Y hits the marker row of POS."
  (when-let* (((integerp y))
              ;; Right-side clicks can report EOB on a nonempty final line.
              ;; Its marker stays at BOL even if an after-string wraps.
              (bol (with-current-buffer (window-buffer window)
                     (save-excursion (goto-char pos) (pos-bol))))
              (at (posn-at-point bol window)))
    (let* ((row (cdr (posn-actual-col-row at)))
           (line (and row (window-line-height row window)))
           (top (if line
                    (- (nth 2 line) (window-header-line-height window)
                       (window-tab-line-height window))
                  (cdr (posn-x-y at))))
           (height (or (car line) (cdr (posn-object-width-height at)))))
      ;; Clip only the top hit boundary, not the origin of the row.
      (and top height (<= (max 0 top) y) (< y (+ top height))))))

(defun git-islands-hunk-click-position (start window)
  "Resolve START in WINDOW across the full marker lane.
Never claim an explicit image or another tool's clickable string.
Some GUI ports report only a row in the fringe, without a buffer point."
  (let* ((object (posn-object start))
         (glyph (car-safe object))
         (pos (posn-point start)))
    (when (and (or (not object)
                   (and (stringp glyph) (> (length glyph) 0)
                        (or (get-text-property 0 'git-islands-marker glyph)
                            (and (memq (posn-area start) '(left-margin right-margin))
                                 (or (git-islands-hunk-margin-layer glyph)
                                     (git-islands-hunk-marker-layer
                                      (get-text-property 0 'display glyph)))))))
               (memq (posn-area start)
                     (if (eq (buffer-local-value 'diff-hl-side (window-buffer window)) 'right)
                         '(right-fringe right-margin) '(left-fringe left-margin))))
      (let ((y (cdr (posn-x-y start))))
        (unless (integer-or-marker-p pos)
          ;; Mouse events use body coordinates.  posn-at-x-y counts headers.
          (when (and (integerp y) (<= 0 y) (< y (window-body-height window t)))
            (setq pos (posn-point
                       (posn-at-x-y 1 (+ y (window-header-line-height window)
                                         (window-tab-line-height window)) window)))))
        ;; Both a fringe event and the row lookup can report point-max
        ;; throughout the blank area below the last displayed line.
        (when (and (integer-or-marker-p pos)
                   (or (/= pos (with-current-buffer (window-buffer window) (point-max)))
                       (not (display-graphic-p (window-frame window)))
                       (git-islands-hunk-eof-hit-p pos window y)))
          pos)))))

(defun git-islands-hunk-click (original event)
  "Handle fringe EVENT before ORIGINAL can move point to another line."
  (let* ((start (event-start event))
         (window (posn-window start)))
    (if (not (and (window-live-p window)
                  (with-selected-window window (git-islands-hunk-supported-p))))
        (funcall original event)
      (when-let* ((pos (git-islands-hunk-click-position start window))
                  (layer (with-current-buffer (window-buffer window)
                           (git-islands-hunk-marker pos))))
        (git-islands-hunk-open window pos layer nil)))))

(defun git-islands-hunk-command (compare original)
  "Use ORIGINAL outside the supported workflow.  COMPARE skips the popup."
  (if (not (git-islands-hunk-supported-p))
      (funcall original)
    (let ((layer (git-islands-hunk-marker (point))))
      (unless layer (user-error "No change marker on this line"))
      (git-islands-hunk-open (selected-window) (point) layer compare))))

(defun git-islands-hunk-preview (original)
  "Preview a change or call ORIGINAL."
  (git-islands-hunk-command nil original))

(defun git-islands-hunk-compare (original)
  "Compare a change or call ORIGINAL."
  (git-islands-hunk-command t original))

(defconst git-islands-hunk-adapters
  '((diff-hl-changes-from-buffer . git-islands-hunk-read-spacing)
    (diff-hl--update-overlays . git-islands-hunk-color-spacing)
    (diff-hl-fringe-spec . git-islands-hunk-fringe)
    (diff-hl-show-hunk--click . git-islands-hunk-click)
    (diff-hl-show-hunk . git-islands-hunk-preview)
    (diff-hl-ediff-current-hunk . git-islands-hunk-compare)))

(defun git-islands-hunk-update ()
  "Refresh the source markers after an edit from the viewer."
  (when (bound-and-true-p diff-hl-mode) (diff-hl-update)))

;;;###autoload
(define-minor-mode git-islands-hunk-mode
  "Use Git Islands for local GUI diff-hl markers."
  :global t :group 'git-islands
  (if git-islands-hunk-mode
      (progn
        (unless (and (require 'diff-hl nil t) (require 'diff-hl-show-hunk nil t)
                     (boundp 'diff-hl-highlight-reference-function)
                     (boundp 'diff-hl-show-staged-changes)
                     (cl-every (lambda (pair) (fboundp (car pair))) git-islands-hunk-adapters))
          (setq git-islands-hunk-mode nil)
          (user-error "Install a compatible diff-hl with show-hunk support"))
        (add-hook 'git-islands-snapshot-after-revert-hook #'git-islands-hunk-update)
        (dolist (pair git-islands-hunk-adapters)
          (unless (advice-member-p (cdr pair) (car pair))
            (advice-add (car pair) :around (cdr pair)))))
    (git-islands-hunk-close)
    (remove-hook 'git-islands-snapshot-after-revert-hook #'git-islands-hunk-update)
    (dolist (pair git-islands-hunk-adapters)
      (advice-remove (car pair) (cdr pair)))
    (dolist (frame (frame-list))
      (when-let* ((s (frame-parameter frame 'git-islands-diff))
                  (snapshot (git-islands-diff-session-snapshot s))
                  ((eq (git-islands-snapshot-origin snapshot) 'diff-hl)))
        (git-islands-diff-quit frame)))))

(provide 'git-islands-hunk)
;;; git-islands-hunk.el ends here
