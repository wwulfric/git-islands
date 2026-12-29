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
                        ((consp (car-safe display)))
                        (face (nth 2 (car display))))
              (cond ((memq face '(diff-hl-reference-change diff-hl-reference-insert
                                   diff-hl-reference-delete)) (setq reference t))
                    ((memq face '(diff-hl-change diff-hl-insert diff-hl-delete)) (setq working t))))))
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
          (list ref
                (and item (not hit)
                     (= line (git-islands-diff-map-line changes mapped t))
                     (not (seq-some (lambda (change) (git-islands-hunk-overlap item change))
                                    changes))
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
            (git-islands-diff-show-snapshot snapshot :line mapped :hunk hunk :overview (not hunk)))
        (git-islands-hunk-popup snapshot hunk window pos)))))

(defun git-islands-hunk-click (original event)
  "Handle fringe EVENT before ORIGINAL can move point to another line."
  (let* ((start (event-start event))
         (window (posn-window start))
         (pos (posn-point start)))
    (if (not (and (window-live-p window)
                  (with-selected-window window (git-islands-hunk-supported-p))))
        (funcall original event)
      (git-islands-hunk-close)
      (when (and (integer-or-marker-p pos)
                 (memq (posn-area start)
                       (if (eq (buffer-local-value 'diff-hl-side (window-buffer window)) 'right)
                           '(right-fringe right-margin) '(left-fringe left-margin))))
        (when-let* ((layer (with-current-buffer (window-buffer window)
                             (git-islands-hunk-marker pos))))
          (git-islands-hunk-open window pos layer nil))))))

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
  '((diff-hl-show-hunk--click . git-islands-hunk-click)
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
