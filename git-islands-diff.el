;;; git-islands-diff.el --- IntelliJ's side-by-side diff viewer -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Two versions of a file next to each other in the editor area: the older
;; one read-only on the left, the newer one on the right, which is the
;; file's own buffer when it is the working tree, so it stays editable.
;; Blank filler lines keep both sides aligned, changed lines are colored as
;; in IntelliJ (blue modified, green added, gray deleted) with the changed
;; words marked, and the windows scroll together.  The unified viewer
;; shows the same differences in one window, old lines above new ones.
;;
;; Differences are computed by `git diff --no-index' on both buffers'
;; text, again shortly after the right side is edited.  The right side's
;; hunk at point can be reverted to the left side, with the arrow in the
;; gutter between the sides, or staged with the checkbox beside it when
;; the left side is HEAD or the index.  Opened from a list of changes, a
;; diff steps to the list's next or previous file.  `q' (or C-c C-k)
;; restores the windows.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'git-islands-core)
(require 'git-islands-diff-source)
(require 'git-islands-diff-policy)
(require 'git-islands-faces)
(require 'git-islands-tree)

(declare-function magit-diff-range "magit-diff" (rev-or-range &optional args files))
(declare-function expui-icons-icon "expui-icons" (name &rest props))
(declare-function expui-icons-image "expui-icons" (name &rest props))

(defcustom git-islands-diff-line-numbers t
  "Whether Diff supplies absolute line numbers when a buffer has none.
Only the two diff buffers are affected.  Existing line number styles,
including relative and visual numbering, are preserved.  Nil leaves all
line number settings alone.  Changes apply when entering Diff.
On exit, buffers whose settings Diff changed regain their previous value
and buffer-local status.  This does not enable a global line number mode."
  :type 'boolean
  :group 'git-islands)

(defcustom git-islands-diff-viewer 'side-by-side
  "How a diff shows its two versions: `side-by-side' or `unified'.
Switching a diff's viewer sets this for the diffs after it, as IntelliJ
remembers the viewer last chosen."
  :type '(choice (const :tag "Side by side" side-by-side)
                 (const :tag "Unified" unified))
  :group 'git-islands)

(defvar-local git-islands-diff--saved-line-numbers nil
  "Saved (LOCAL VALUE) for line numbers temporarily enabled by Diff.")

(defvar-local git-islands-diff--saved-wrapping nil
  "Previous localness and values of settings Diff changes while active.")

;;;; Faces

(defface git-islands-diff-modified
  '((((background dark)) :background "#29344A" :extend t)
    (t :background "#E7EFFA" :extend t))
  "Lines changed between the two sides."
  :group 'git-islands)

(defface git-islands-diff-added
  '((((background dark)) :background "#2B3D2E" :extend t)
    (t :background "#E1F2E3" :extend t))
  "Lines only the right side has."
  :group 'git-islands)

(defface git-islands-diff-deleted
  '((((background dark)) :background "#3A3B3E" :extend t)
    (t :background "#EBECF0" :extend t))
  "Lines only the left side has."
  :group 'git-islands)

(defface git-islands-diff-word
  '((((background dark)) :background "#3D5A8C")
    (t :background "#C2D8F2"))
  "Words changed within a modified line."
  :group 'git-islands)

(defface git-islands-diff-filler
  '((((background dark)) :background "#26282B" :extend t)
    (t :background "#F5F6F8" :extend t))
  "Blank lines standing for lines the other side no longer has."
  :group 'git-islands)

;; Fillers take a paler tint of their change's color, as IntelliJ's aligned
;; viewer paints the gap, so that a gap reads as the other side's lines.
(defface git-islands-diff-filler-added
  '((((background dark)) :background "#242E27" :extend t)
    (t :background "#F0F8F1" :extend t))
  "Blank lines standing for the other side's added lines."
  :group 'git-islands)

(defface git-islands-diff-filler-modified
  '((((background dark)) :background "#242A36" :extend t)
    (t :background "#F1F5FD" :extend t))
  "Blank lines standing for the other side's extra changed lines."
  :group 'git-islands)

;;;; Hunks

(cl-defstruct (git-islands-hunk (:constructor git-islands-hunk-create))
  "A difference: LEFT-COUNT lines from LEFT-START became RIGHT-COUNT lines.
A count of zero means the lines were inserted after, or deleted after,
the start line on that side."
  left-start left-count right-start right-count)

(defun git-islands-hunk-kind (hunk)
  "Return whether HUNK `added', `deleted' or `modified' lines."
  (cond ((zerop (git-islands-hunk-left-count hunk)) 'added)
        ((zerop (git-islands-hunk-right-count hunk)) 'deleted)
        (t 'modified)))

(defun git-islands-diff-parse (output)
  "Return the hunks of OUTPUT, a unified diff with no context."
  (let (hunks)
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (while (re-search-forward
              "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
              nil t)
        (push (git-islands-hunk-create
               :left-start (string-to-number (match-string 1))
               :left-count (if (match-string 2) (string-to-number (match-string 2)) 1)
               :right-start (string-to-number (match-string 3))
               :right-count (if (match-string 4) (string-to-number (match-string 4)) 1))
              hunks)))
    (nreverse hunks)))

(defun git-islands-diff-texts (left right)
  "Return the hunks turning buffer LEFT's text into buffer RIGHT's."
  (let* ((directory (make-temp-file "emacs-diff-" t))
         (a (expand-file-name "a" directory))
         (b (expand-file-name "b" directory)))
    (unwind-protect
        (progn
          (dolist (pair (list (cons left a) (cons right b)))
            (with-current-buffer (car pair)
              (save-restriction
                (widen)
                (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                  (when (string-search "\0" text) (user-error "Binary file"))
                  (git-islands-diff-write-bytes (cdr pair) (encode-coding-string text 'utf-8-unix))))))
          (let ((default-directory directory)
                (command (git-islands-command "diff" "--no-index" "--no-ext-diff" "--no-textconv" "--no-color"
                                              "--minimal" "-U0" "--inter-hunk-context=0" "a" "b")))
            (with-temp-buffer
              (pcase (apply #'call-process (car command) nil '(t nil) nil (cdr command))
                (0 nil)
                (1 (or (git-islands-diff-parse (buffer-string))
                       (user-error "Cannot compare binary or unsupported data")))
                (_ (user-error "Git diff failed"))))))
      (delete-directory directory t))))

(defun git-islands-diff-map-line (hunks line from-left)
  "Return the line on the other side facing LINE.
LINE is on the left side if FROM-LEFT, else on the right side."
  (let ((offset 0) result)
    (catch 'done
      (dolist (hunk hunks)
        (let* ((start (if from-left (git-islands-hunk-left-start hunk) (git-islands-hunk-right-start hunk)))
               (count (if from-left (git-islands-hunk-left-count hunk) (git-islands-hunk-right-count hunk)))
               (other-start (if from-left (git-islands-hunk-right-start hunk) (git-islands-hunk-left-start hunk)))
               (other-count (if from-left (git-islands-hunk-right-count hunk) (git-islands-hunk-left-count hunk)))
               ;; An empty side's start is the line before the change.
               (first (if (zerop count) (1+ start) start))
               (other-first (if (zerop other-count) (1+ other-start) other-start)))
          (cond ((< line first) (throw 'done nil))
                ((< line (+ first count))
                 (setq result (+ other-first (min (- line first) (max 0 (1- other-count)))))
                 (throw 'done nil))
                (t (setq offset (- (+ other-first other-count) (+ first count))))))))
    (max 1 (or result (+ line offset)))))

;;;; Sessions

(cl-defstruct (git-islands-snapshot (:constructor git-islands-snapshot-create))
  root path gitdir file source tick coding base rev head target end index
  left right hunks writable stage origin valid-p left-ranges right-ranges source-line-function)

(declare-function git-islands-snapshot-revert-view "git-islands-snapshot" (session hunk))
(defvar git-islands-diff-snapshot-setup-hook nil
  "Hook for styling private comparison buffers without changing their text.")


(cl-defstruct git-islands-range
  "ORIGINAL belongs to the full snapshot.  LOCAL indexes only the two excerpts."
  original local left-offset right-offset)

(cl-defstruct (git-islands-diff-session (:constructor git-islands-diff-session-create))
  "A diff shown side by side, or unified."
  root path left right left-label right-label
  stage                 ; non-nil when the right side's hunks can be staged
  staged                ; the hunks the index already has
  owns-right            ; non-nil when the right buffer was made for the diff
  snapshot range frame closing head original-file display-only left-tick right-tick unified-tick restriction index
  hunks windows configuration timer
  unified               ; the unified viewer's buffer, while it is shown
  step                  ; function showing the next file's diff, or nil
  (fold-state (make-hash-table :test #'equal)) fold-base-tick expand-all
  (highlight 'words) (whitespace 'exact)
  cache                 ; exact inputs -> relative blocks, one generation only
  refinements           ; hunk -> display blocks for this revision
  saved-header          ; (LOCAL . VALUE) of the right buffer's header line
  display-invalid)      ; a failed repaint can leave text ticks unchanged

(defvar git-islands-diff-before-open-hook nil
  "Functions called with the owner frame before a diff or three-way merge.")

(defvar git-islands-diff-temporary-buffer nil
  "Non-nil during major mode initialization of a private diff buffer.")

(defvar-local git-islands-diff--override nil)
(defvar-local git-islands-diff--had-local-map nil)

(defvar-local git-islands-diff-current nil "The diff session this buffer belongs to.")

(defmacro git-islands-diff-with-display-update (session &rest body)
  "Block actions on SESSION until BODY finishes installing a complete display.
On a nonlocal exit leave the display invalid.  The text ticks can already
match even when the overlays and hunk properties are only partly drawn."
  (declare (indent 1) (debug (form body)))
  (let ((s (make-symbol "session")))
    `(let ((,s ,session))
       (setf (git-islands-diff-session-display-invalid ,s) t)
       (prog1 (progn ,@body)
         (setf (git-islands-diff-session-display-invalid ,s) nil)))))

(defun git-islands-diff-check-display (session)
  "Reject commands on SESSION after an interrupted display update."
  (when (git-islands-diff-session-display-invalid session)
    (user-error "Incomplete diff display. Close and reopen the comparison"))
  session)

(defun git-islands-diff-active ()
  "Return the current buffer's comparison or explain how to invoke a command."
  (git-islands-diff-check-display
   (or git-islands-diff-current (user-error "Run this command in a Git Islands comparison"))))

(defvar-local git-islands-diff--header-cache nil
  "Last header inputs and rendered toolbar for this diff buffer.")

(defvar git-islands-diff-syncing nil "Non-nil while one side scrolls the other.")

(defvar git-islands-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<f7>") #'git-islands-diff-next)
    (define-key map (kbd "S-<f7>") #'git-islands-diff-previous)
    (define-key map (kbd "C-c C-n") #'git-islands-diff-next)
    (define-key map (kbd "C-c C-p") #'git-islands-diff-previous)
    (define-key map (kbd "C-c C-r") #'git-islands-diff-revert-hunk)
    (define-key map (kbd "C-c C-s") #'git-islands-diff-stage-hunk)
    (define-key map (kbd "C-c C-h") #'git-islands-diff-settings)
    (define-key map (kbd "C-c C-u") #'git-islands-diff-toggle-viewer)
    (define-key map (kbd "C-c C-f") #'git-islands-diff-next-file)
    (define-key map (kbd "C-c C-b") #'git-islands-diff-previous-file)
    (define-key map [escape] #'git-islands-diff-quit)
    (define-key map (kbd "C-c C-k") #'git-islands-diff-quit)
    map)
  "Keys of both sides of a diff.")

(defvar git-islands-diff-read-only-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map git-islands-diff-mode-map)
    (define-key map (kbd "q") #'git-islands-diff-quit)
    (define-key map (kbd "n") #'git-islands-diff-next)
    (define-key map (kbd "p") #'git-islands-diff-previous)
    map)
  "Keys of a read-only side of a diff.")

(defun git-islands-diff-pane-map (session)
  "Keep editing bindings out of read-only history and reference panes."
  (if (not (and session (git-islands-diff-session-owns-right session)))
      git-islands-diff-read-only-map
    (let ((map (copy-keymap git-islands-diff-read-only-map))
          (parent (copy-keymap git-islands-diff-mode-map))
          (snapshot (git-islands-diff-session-snapshot session)))
      (set-keymap-parent map parent)
      (define-key parent (kbd "C-c C-s") nil)
      (if (and snapshot (git-islands-snapshot-writable snapshot))
          (define-key map "r" #'git-islands-diff-revert-hunk)
        (define-key parent (kbd "C-c C-r") nil))
      map)))

(defun git-islands-diff-tabs ()
  "Return the tabs of a diff's window: its own buffer only.
A diff is one editor tab, as in IntelliJ, not the editor's whole strip."
  (list (current-buffer)))

(define-minor-mode git-islands-diff-mode
  "A buffer shown as one side of a side-by-side diff, or as a unified one."
  :keymap git-islands-diff-mode-map
  (if git-islands-diff-mode
      (progn
        (unless git-islands-diff--saved-wrapping
          (setq git-islands-diff--saved-wrapping
                (mapcar (lambda (symbol)
                          (list symbol (local-variable-p symbol)
                                ;; tab-line may not be loaded.
                                (and (boundp symbol) (symbol-value symbol))))
                        '(truncate-lines truncate-partial-width-windows
                          left-margin-width right-margin-width tab-line-tabs-function)))
          (setq-local truncate-lines nil
                      truncate-partial-width-windows nil
                      tab-line-tabs-function #'git-islands-diff-tabs))
        (when (and git-islands-diff-line-numbers
                   (null display-line-numbers)
                   (null git-islands-diff--saved-line-numbers))
          (setq git-islands-diff--saved-line-numbers
                (list (local-variable-p 'display-line-numbers)
                      display-line-numbers))
          (setq-local display-line-numbers t))
        (add-hook 'window-scroll-functions #'git-islands-diff-scrolled nil t)
        (add-hook 'window-size-change-functions #'git-islands-diff-resized nil t)
        (add-hook 'after-change-functions #'git-islands-diff-changed nil t)
        (add-hook 'kill-buffer-hook #'git-islands-diff-killed nil t)
        (tool-islands-header-style t)
        (when (and buffer-read-only (not git-islands-diff--override))
          (setq git-islands-diff--had-local-map
                (local-variable-p 'minor-mode-overriding-map-alist)
                git-islands-diff--override
                (cons 'git-islands-diff-mode (git-islands-diff-pane-map git-islands-diff-current)))
          (setq-local minor-mode-overriding-map-alist
                      (cons git-islands-diff--override minor-mode-overriding-map-alist))))
    (when git-islands-diff--saved-wrapping
      (dolist (setting git-islands-diff--saved-wrapping)
        (pcase-let ((`(,symbol ,local ,value) setting))
          (if local (set (make-local-variable symbol) value)
            (kill-local-variable symbol))))
      (setq git-islands-diff--saved-wrapping nil))
    (when git-islands-diff--saved-line-numbers
      (pcase-let ((`(,local ,value) git-islands-diff--saved-line-numbers))
        (if local
            (setq-local display-line-numbers value)
          (kill-local-variable 'display-line-numbers)))
      (setq git-islands-diff--saved-line-numbers nil))
    (remove-hook 'window-scroll-functions #'git-islands-diff-scrolled t)
    (remove-hook 'window-size-change-functions #'git-islands-diff-resized t)
    (remove-hook 'after-change-functions #'git-islands-diff-changed t)
    (remove-hook 'kill-buffer-hook #'git-islands-diff-killed t)
    (setq git-islands-diff--header-cache nil)
    (tool-islands-header-style nil)
    (when git-islands-diff--override
      (setq-local minor-mode-overriding-map-alist
                  (remq git-islands-diff--override minor-mode-overriding-map-alist))
      (setq git-islands-diff--override nil)
      (when (and (not git-islands-diff--had-local-map)
                 (equal minor-mode-overriding-map-alist
                        (default-value 'minor-mode-overriding-map-alist)))
        (kill-local-variable 'minor-mode-overriding-map-alist)))))

(defun git-islands-diff-killed ()
  "Close the owning session without killing the dying buffer again."
  (when git-islands-diff-current
    (git-islands-diff-close git-islands-diff-current (current-buffer))))

(defun git-islands-diff-blob (root rev path &optional coding)
  "Read PATH at REV in ROOT using CODING, nil REV denotes an empty side."
  (cond
   ((not rev) "")
   ;; Modify/delete conflicts can legitimately lack a merge stage.
   ((member rev '(":2" ":3")) (or (git-islands-string root "show" (concat rev ":" path)) ""))
   (t (car (git-islands-diff-read-version root rev path coding)))))

(defun git-islands-diff-blob-buffer (label root path text)
  "Return a read-only buffer named after LABEL holding TEXT, PATH's version.
PATH is relative to ROOT."
  (let ((buffer (generate-new-buffer (format "%s (%s)" (file-name-nondirectory path) label)))
        ready)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert text)
            ;; Choose the major mode as for the file itself, but run its hooks
            ;; only once the buffer no longer seems to visit the file: a hook
            ;; could save it there, as lsp-bridge does when the file is missing.
            (let ((buffer-file-name (expand-file-name path root)))
              (delay-mode-hooks (ignore-errors (set-auto-mode))))
            (let ((git-islands-diff-temporary-buffer t))
              (ignore-errors (run-mode-hooks))
              (with-demoted-errors "Diff snapshot styling: %S"
                (run-hooks 'git-islands-diff-snapshot-setup-hook)))
            (unless (equal text (buffer-substring-no-properties (point-min) (point-max)))
              (fundamental-mode)
              (erase-buffer)
              (insert text))
            (setq buffer-read-only t)
            (set-buffer-modified-p nil)
            (goto-char (point-min)))
          (setq ready buffer))
      (unless ready (kill-buffer buffer)))))

(defun git-islands-diff-line-position (line)
  "Return the start of LINE in the current buffer, or its end past the last."
  (save-excursion
    (goto-char (point-min))
    (if (zerop (forward-line (1- line))) (point) (point-max))))

(defvar-local git-islands-diff--fillers nil
  "Filler strings and the source lines they represent in the opposite pane.")

(defvar-local git-islands-diff--source-width nil
  "Pixel width of the opposite pane when the filler heights were measured.")

(defvar-local git-islands-diff--leading-height 0
  "Height of the filler before the first buffer character, in pixels.")

(defun git-islands-diff-clear (buffer)
  "Remove the diff's marks from BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (setq git-islands-diff--fillers nil
              git-islands-diff--source-width nil
              git-islands-diff--leading-height 0)
        (remove-overlays (point-min) (point-max) 'git-islands-diff t)))))

(defun git-islands-diff-mark-eof (end)
  "Mark a missing final newline at END without changing the source text."
  (let ((overlay (make-overlay (1- end) end)))
    (overlay-put overlay 'git-islands-diff t)
    (overlay-put overlay 'after-string
                 (propertize "  ∅" 'face 'shadow 'help-echo "No newline at end of file"))))

(defun git-islands-diff-mark (start end face)
  "Color lines START to END with FACE."
  (let ((overlay (make-overlay start end nil t nil)))
    (overlay-put overlay 'face face)
    (overlay-put overlay 'git-islands-diff t)
    (overlay-put overlay 'priority -10)
    overlay))

(defun git-islands-diff-fill (line count &optional face filler source-line)
  "Show COUNT blank lines before LINE of the current buffer.
FACE is the one the line before LINE is colored with, if any.  FILLER
is the blank lines' face, `git-islands-diff-filler' by default."
  (let* ((position (git-islands-diff-line-position line))
         (newline (and (> line 1) (eq (char-before position) ?\n)))
         ;; Text typed at the end of the previous line stays out of it.
         (overlay (if newline (make-overlay (1- position) position nil t nil)
                    (make-overlay position position)))
         (rows (propertize (make-string count ?\n)
                           'face (or filler 'git-islands-diff-filler))))
    (cond
     ;; The rows come after the previous line rather than before LINE: a
     ;; line number goes on a line's first row, which would be filler.
     ;; They replace that line's newline; a newline in FACE still ends its
     ;; row.  A newline has no glyph to hold the cursor at the line's end,
     ;; so a space before it does.
     (newline
      (overlay-put overlay 'display (concat (propertize " " 'face face 'cursor t)
                                            (propertize "\n" 'face face) rows)))
     ((= line 1) (overlay-put overlay 'before-string rows))
     ;; Past a last line with no newline.
     (t (overlay-put overlay 'after-string (concat "\n" rows))))
    (when source-line
      (let ((string (or (overlay-get overlay 'display) (overlay-get overlay 'before-string)
                        (overlay-get overlay 'after-string))))
        (push (list string count source-line (= line 1)) git-islands-diff--fillers)))
    (overlay-put overlay 'git-islands-diff t)))

(defun git-islands-diff-row-height (window from to &optional include-last)
  "Measure FROM to TO including all display rows, independent of WINDOW's scroll."
  ;; window-text-pixel-size skips the before-string at its starting
  ;; position.  Count the leading filler with the first real line.
  (+ (if (= from (point-min)) git-islands-diff--leading-height 0)
     (window-vscroll window t)
     (cdr (window-text-pixel-size window from to nil nil nil (not include-last)))))

(defun git-islands-diff-size-run (source first count string)
  "Fit STRING to COUNT lines starting at FIRST in SOURCE and return their height."
  (with-current-buffer (window-buffer source)
    (save-excursion
      (goto-char (git-islands-diff-line-position first))
      (let ((total 0))
        (dotimes (i count)
          (let* ((index (+ (- (length string) count) i))
                 (start (point))
                 (end (progn (forward-line 1) (point)))
                 (height (max 1 (git-islands-diff-row-height
                                 source start end (and (eobp) (not (bolp)))))))
            (put-text-property index (1+ index) 'line-height (list 1 height) string)
            (cl-incf total height)))
        total))))

(defun git-islands-diff-fit-fillers (window source)
  "Set WINDOW's filler heights from the corresponding rows in SOURCE."
  (with-current-buffer (window-buffer window)
    (let ((width (window-body-width source t)))
      (when (and git-islands-diff--fillers (not (eql width git-islands-diff--source-width)))
        (pcase-dolist (`(,string ,count ,first ,leading) git-islands-diff--fillers)
          (let ((total (git-islands-diff-size-run source first count string)))
            (when leading (setq git-islands-diff--leading-height total))))
        (setq git-islands-diff--source-width width)
        (force-window-update window)))))

(defun git-islands-diff-resized (window)
  "Reflow the opposite pane's fillers if WINDOW's wrapping width changed."
  (when-let* ((session git-islands-diff-current)
              ((not (frame-parent (window-frame window))))
              ((display-graphic-p (window-frame window)))
              (peer (git-islands-diff-peer session window)))
    (git-islands-diff-fit-fillers peer window)))

(defun git-islands-diff-size-fillers (session)
  "Give each filler row the measured height of its facing source line."
  (dolist (window (git-islands-diff-session-windows session))
    (when-let* (((window-live-p window))
                ((display-graphic-p (window-frame window)))
                (peer (git-islands-diff-peer session window)))
      (git-islands-diff-fit-fillers window peer))))

(defun git-islands-diff-filler-face (kind)
  "Return the face of blank lines standing for a hunk of KIND."
  (pcase kind
    ('added 'git-islands-diff-filler-added)
    ('modified 'git-islands-diff-filler-modified)
    (_ 'git-islands-diff-filler)))

(defface git-islands-diff-inserted-word
  '((((background dark)) :background "#365F40")
    (t :background "#BEE9C4"))
  "Text inserted within a changed line."
  :group 'git-islands)

(defface git-islands-diff-removed-word
  '((((background dark)) :background "#55575C")
    (t :background "#D5D8DF"))
  "Text removed within a changed line."
  :group 'git-islands)

(defun git-islands-diff-inline-mark (base span face)
  "Mark SPAN relative to BASE using FACE, returning the overlay.
On the empty side draw a one-pixel bar without inserting buffer text."
  (let* ((start (+ base (car span)))
         (end (+ base (cdr span)))
         (overlay (make-overlay start end)))
    (overlay-put overlay 'git-islands-inline t)
    (overlay-put overlay 'priority -5)
    (if (< start end)
        (overlay-put overlay 'face (if (eq (char-after start) ?\n)
                                       `(:inherit ,face :extend t) face))
      (when (display-graphic-p)
        (overlay-put overlay 'before-string
                     (propertize " " 'display '(space :width (1)) 'face face))))
    overlay))

(defun git-islands-diff-inline-marks (base span face)
  "Separate changed words and newlines in SPAN relative to BASE.
Only the newline's FACE should extend past the end of its line."
  (let ((start (+ base (car span)))
        (end (+ base (cdr span)))
        marks)
    ;; A stale span beyond EOF would make skip-chars-forward stall forever.
    (when (<= (point-min) start end (point-max))
      (if (= start end)
          (list (git-islands-diff-inline-mark base span face))
        (save-excursion
          (goto-char start)
          (while (< (point) end)
            (let ((from (point)))
              (if (eq (char-after) ?\n) (forward-char) (skip-chars-forward "^\n" end))
              (push (git-islands-diff-inline-mark 0 (cons from (point)) face) marks))))
        (nreverse marks)))))

(defun git-islands-diff-region-text (buffer region)
  "Return the plain text of REGION in BUFFER, including any narrowed lines."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (buffer-substring-no-properties (car region) (cdr region)))))

(defun git-islands-diff-block-inline-p (block)
  "Whether the two-sided BLOCK benefits from inline marks.
Keep whitespace edits visible, even when they cover an entire block."
  (let ((spans (git-islands-diff-block-spans block)))
    (or (git-islands-diff-block-whitespace-only block)
        (not (and (length= spans 1)
                  (equal (caar spans) (git-islands-diff-block-left block))
                  (equal (cadar spans) (git-islands-diff-block-right block)))))))

(defun git-islands-diff-paint-blocks (buffer region blocks left)
  "Paint one side of BLOCKS in BUFFER's REGION, the old side if LEFT.
Only whole-line backgrounds may extend over a synthetic unified EOF newline."
  (let* ((side (if left 0 1))
         (bounds (if left #'git-islands-diff-block-left #'git-islands-diff-block-right))
         (length-side (cdr (funcall bounds (car (last blocks)))))
         (base (car region))
         (face (if left 'git-islands-diff-deleted 'git-islands-diff-added)))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (dolist (block blocks)
          (let* ((range (funcall bounds block))
                 (start (+ base (car range)))
                 (end (if (= (cdr range) length-side) (cdr region) (+ base (cdr range))))
                 (lc (git-islands-diff-block-left-lines block))
                 (rc (git-islands-diff-block-right-lines block))
                 (extra (if left (- lc rc) (- rc lc))))
            (cond
             ((git-islands-diff-block-ignored block))
             ;; A one-sided block is a run of whole lines.  A bar on the
             ;; empty side would land in the next block or even the other side.
             ((or (zerop lc) (zerop rc))
              (when (> extra 0)
                (overlay-put (git-islands-diff-mark start end face) 'priority -8)))
             ((git-islands-diff-block-inline-p block)
              (let (marks)
                (dolist (entry (git-islands-diff-block-spans block))
                  (let ((span (nth side entry)))
                    ;; Punctuation-only lines can share a two-sided block.
                    ;; A bar after its last newline belongs to the next row.
                    (unless (and (= (car span) (cdr span) (cdr range))
                                 (eq (char-before (+ base (cdr span))) ?\n))
                      (dolist (o (git-islands-diff-inline-marks base span (nth 2 entry)))
                        (overlay-put o 'git-islands-diff t)
                        (push o marks)))))
                (when (and marks (> extra 0))
                  (git-islands-diff-whole-lines start end face extra marks)))))))))))

(defun git-islands-diff-refine (left removed right added blocks)
  "Paint BLOCKS relative to REMOVED in LEFT and ADDED in RIGHT."
  (git-islands-diff-paint-blocks left removed blocks t)
  (git-islands-diff-paint-blocks right added blocks nil))

(defun git-islands-diff-whole-lines (start end face extra marks)
  "Color up to EXTRA lines from START to END that changed as a whole with FACE.
Only examine MARKS created on this side of this display block.
Within a modified block, the side with EXTRA lines more than the other
has lines with no counterpart: one all of whose words changed is new, or
gone, as a whole, and IntelliJ colors it as added or deleted rather than
marking every word.  New lines tend to follow the changed ones they
come with, so lines are taken from the end.  Keep whitespace changes."
  ;; Group the freshly created marks once.  A buffer-wide overlay scan
  ;; would also find adjacent zero-width bars in the unified buffer.
  (let ((by-line (make-hash-table :test #'eql)) lines)
    (save-excursion
      (dolist (mark marks)
        (when (< (overlay-start mark) end)
          (goto-char (overlay-start mark))
          (push mark (gethash (pos-bol) by-line))))
      (goto-char start)
      (while (< (point) end)
        (push (point) lines)
        (forward-line 1))
      (dolist (bol lines)
        (goto-char bol)
        (let ((eol (line-end-position)) (words (gethash bol by-line)))
          ;; Empty-side bars follow a promoted line, but never promote it alone.
          (when (and (> extra 0) (seq-some (lambda (o) (overlay-get o 'face)) words)
                     (save-excursion
                       (catch 'unchanged
                         (while (re-search-forward "[^ \t]" eol t)
                           (let ((char (match-beginning 0)))
                             (unless (seq-some (lambda (overlay)
                                                 (and (<= (overlay-start overlay) char)
                                                      (< char (overlay-end overlay))))
                                               words)
                               (throw 'unchanged nil))))
                         t)))
            (mapc #'delete-overlay words)
            (overlay-put (git-islands-diff-mark bol (min end (1+ eol)) face)
                         'priority -8)
            (setq extra (1- extra))))))))

(defun git-islands-diff-gutter-icon (margin icon help action)
  "Return a string showing ICON in MARGIN, with tooltip HELP.
MARGIN is `left-margin' or `right-margin'.  Clicking the icon calls
ACTION with no arguments, in the clicked window.  The image is the
margin spec's own value: a display property nested in a margin's
string would not be drawn."
  (let ((map (make-sparse-keymap)))
    (define-key map (vector margin 'mouse-1)
                (lambda (event)
                  (interactive "e")
                  (select-window (posn-window (event-start event)))
                  (funcall action)))
    (propertize " " 'display `((margin ,margin)
                               ,(or (expui-icons-image icon :ascent 'center) "•"))
                'face 'tool-islands-neutral-icon
                'local-map map 'help-echo help 'pointer 'hand)))

(defun git-islands-diff-gutter (line margin icon help action)
  "Show ICON in MARGIN beside LINE of the current buffer.
HELP and ACTION are as for `git-islands-diff-gutter-icon'."
  (let ((overlay (make-overlay (git-islands-diff-line-position line)
                               (git-islands-diff-line-position line))))
    (overlay-put overlay 'before-string
                 (git-islands-diff-gutter-icon margin icon help action))
    (overlay-put overlay 'git-islands-diff t)
    overlay))

(defun git-islands-diff-can-revert (session)
  "Whether to offer a revert action for SESSION."
  (if-let* ((snapshot (git-islands-diff-session-snapshot session)))
      (git-islands-snapshot-writable snapshot)
    (not (or (git-islands-diff-session-owns-right session)
             (git-islands-diff-session-display-only session)
             (buffer-local-value 'buffer-read-only (git-islands-diff-session-right session))))))

(defun git-islands-diff-actions (session hunk)
  "Put HUNK's actions of SESSION in the gutter between the sides.
As in IntelliJ: an arrow on the left side replaces the right side's
lines with the left's, and a checkbox on the right side stages them, or
unstages them when the index already has them."
  (let ((line (lambda (left)
                (let ((start (if left (git-islands-hunk-left-start hunk)
                               (git-islands-hunk-right-start hunk))))
                  ;; An empty side's hunk sits after its start line.
                  (max 1 start)))))
    (when (git-islands-diff-can-revert session)
      (with-current-buffer (git-islands-diff-session-left session)
        (git-islands-diff-gutter (funcall line t) 'right-margin "diff/arrowRight@14x14"
                                 "Revert entire hunk (C-c C-r)"
                                 (lambda () (git-islands-diff-revert-hunk hunk)))))
    (when (git-islands-diff-session-index session)
      (let ((staged (memq hunk (git-islands-diff-session-staged session))))
        (with-current-buffer (git-islands-diff-session-right session)
          (git-islands-diff-gutter (funcall line nil) 'left-margin
                                   (if staged "diff/gutterCheckBoxSelected@14x14"
                                     "diff/gutterCheckBox@14x14")
                                   (if staged "Unstage entire hunk (C-c C-s)"
                                     "Stage entire hunk (C-c C-s)")
                                   (lambda () (git-islands-diff-stage-hunk hunk))))))))

(defun git-islands-diff-background (region face blocks left)
  "Paint REGION with FACE, omitting ignored BLOCKS on side LEFT."
  (if (not (seq-some #'git-islands-diff-block-ignored blocks))
      (git-islands-diff-mark (car region) (cdr region) face)
    (let ((start (car region)) last-visible)
      (dolist (block blocks)
        (let ((bounds (if left (git-islands-diff-block-left block)
                        (git-islands-diff-block-right block))))
          ;; A synthetic EOF separator belongs to the last nonempty block
          ;; on this side, even when more blocks follow on the other side.
          (when (< (car bounds) (cdr bounds))
            (setq last-visible (not (git-islands-diff-block-ignored block)))
            (unless last-visible
              (let ((end (+ (car region) (car bounds))))
                (when (< start end) (git-islands-diff-mark start end face))
                (setq start (+ (car region) (cdr bounds))))))))
      (when (and last-visible (< start (cdr region)))
        (git-islands-diff-mark start (cdr region) face)))))

(defun git-islands-diff-priorities (session target)
  "Order SESSION's hunks by TARGET, then viewport, then remaining hunks.
TARGET may be a hunk or a working-copy line supplied before layout."
  (let* ((windows (git-islands-diff-session-windows session))
         (win (if (memq (selected-window) windows) (selected-window) (car (last windows))))
         (buf (and (window-live-p win) (window-buffer win)))
         (unified (and buf (eq buf (git-islands-diff-session-unified session))))
         (left (eq buf (git-islands-diff-session-left session)))
         (line (cond ((integerp target) target)
                     ((git-islands-hunk-p target) (car (git-islands-diff-side-lines target left)))
                     (buf (with-current-buffer buf (line-number-at-pos (window-point win) t)))
                     (t 1)))
         (top (if buf (with-current-buffer buf (line-number-at-pos (window-start win) t)) line))
         (bottom (if buf (with-current-buffer buf
                           (line-number-at-pos (or (window-end win) (window-start win)) t))
                   (+ line (window-body-height))))
         (offset 0) first visible rest)
    (dolist (h (git-islands-diff-session-hunks session))
      (let* ((range (git-islands-diff-side-lines h left))
             (start (+ offset (car range))))
        (when unified (cl-incf offset (git-islands-hunk-left-count h)))
        (let ((end (+ offset (cdr range))))
          (cond ((or (eq h target) (and (not (git-islands-hunk-p target)) (<= start line end)))
                 (push h first))
                ((and (<= start bottom) (>= end top)) (push h visible))
                (t (push h rest))))))
    (nconc (nreverse first) (nreverse visible) (nreverse rest))))

(defun git-islands-diff-compute (session regions target &optional only)
  "Compare SESSION's paired REGIONS, prioritizing TARGET and reusing exact hits.
With ONLY, retry just TARGET within this same revision and display policy."
  (let* ((mode (git-islands-diff-session-highlight session))
         (policy (git-islands-diff-session-whitespace session))
         (algorithm (if (eq mode 'split) 'words mode))
         (left (git-islands-diff-session-left session))
         (right (git-islands-diff-session-right session))
         (language (with-current-buffer left
                     (git-islands-diff-language (git-islands-diff-session-path session))))
         (hyphen (with-current-buffer left (eq (char-syntax ?-) ?_)))
         (previous (git-islands-diff-session-cache session))
         (old-tick (buffer-chars-modified-tick left))
         (new-tick (buffer-chars-modified-tick right))
         (cache (make-hash-table :test #'equal))
         (results (if only (copy-hash-table (git-islands-diff-session-refinements session))
                    (make-hash-table :test #'eq)))
         (space 1048576)
         (git-islands-diff-refine-deadline (+ (float-time) 0.15)))
    (cl-flet ((remember (key blocks)
                (let ((size (+ (length (nth 4 key)) (length (nth 5 key)))))
                  (when (and (< (hash-table-count cache) 512)
                             (not (gethash key cache)) (>= space size))
                    (cl-decf space size)
                    (puthash key blocks cache)))))
      (unless (and (eq mode 'lines) (eq policy 'exact))
        (dolist (h (if only (list target) (git-islands-diff-priorities session target)))
          (when-let* ((pair (gethash h regions))
                      (old (git-islands-diff-region-text left (car pair)))
                      (new (git-islands-diff-region-text right (cdr pair)))
                      (key (list algorithm policy hyphen language old new))
                      (blocks (or (gethash key cache)
                                  (and previous (gethash key previous))
                                  (and (< (float-time) git-islands-diff-refine-deadline)
                                       (git-islands-diff-compare old new hyphen mode policy language)))))
            (puthash h blocks results)
            (remember key blocks))))
      ;; Reserve room for a manual retry before carrying over other hits.
      (when (and only previous) (maphash #'remember previous)))
    (unless (and (not (git-islands-diff-session-closing session))
                 (buffer-live-p left) (buffer-live-p right)
                 (= old-tick (buffer-chars-modified-tick left))
                 (= new-tick (buffer-chars-modified-tick right)))
      (user-error "Comparison changed during highlighting"))
    (setf (git-islands-diff-session-cache session) cache
          (git-islands-diff-session-refinements session) results)))

(defun git-islands-diff-regions (session)
  "Return the paired buffer ranges eligible for refinement in SESSION."
  (let ((left (git-islands-diff-session-left session))
        (right (git-islands-diff-session-right session))
        (regions (make-hash-table :test #'eq)))
    (dolist (h (git-islands-diff-session-hunks session))
      (let ((lc (git-islands-hunk-left-count h)) (rc (git-islands-hunk-right-count h)))
        (when (and (or (and (> lc 0) (> rc 0))
                       (eq (git-islands-diff-session-whitespace session) 'ignore-blank))
                   (< (+ lc rc) 400))
          (let* ((ls (git-islands-hunk-left-start h)) (rs (git-islands-hunk-right-start h))
                 (l (if (zerop lc) '(1 . 1)
                      (with-current-buffer left
                        (cons (git-islands-diff-line-position ls)
                              (git-islands-diff-line-position (+ ls lc))))))
                 (r (if (zerop rc) '(1 . 1)
                      (with-current-buffer right
                        (cons (git-islands-diff-line-position rs)
                              (git-islands-diff-line-position (+ rs rc)))))))
            (when (< (+ (- (cdr l) (car l)) (- (cdr r) (car r))) git-islands-diff-refine-limit)
              (puthash h (cons l r) regions))))))
    regions))

(defun git-islands-diff-decorate (session regions)
  "Mark SESSION's differences on both sides and align the paired REGIONS."
  (let ((left (git-islands-diff-session-left session))
        (right (git-islands-diff-session-right session)))
    (git-islands-diff-clear left)
    (git-islands-diff-clear right)
    (dolist (hunk (git-islands-diff-session-hunks session))
      (let* ((kind (git-islands-hunk-kind hunk))
             (face (pcase kind ('added 'git-islands-diff-added) ('deleted 'git-islands-diff-deleted)
                          (_ 'git-islands-diff-modified)))
             (filler (git-islands-diff-filler-face kind))
             (ls (git-islands-hunk-left-start hunk)) (lc (git-islands-hunk-left-count hunk))
             (rs (git-islands-hunk-right-start hunk)) (rc (git-islands-hunk-right-count hunk))
             (blocks (gethash hunk (git-islands-diff-session-refinements session)))
             (pair (gethash hunk regions)))
        (with-current-buffer left
          (when (> lc 0)
            (git-islands-diff-background
             (or (car pair) (cons (git-islands-diff-line-position ls)
                                  (git-islands-diff-line-position (+ ls lc)))) face blocks t))
          (when (> rc lc)
            (git-islands-diff-fill (if (> lc 0) (+ ls lc) (1+ ls)) (- rc lc)
                                   (and (> lc 0) face) filler (+ rs lc))))
        (with-current-buffer right
          (when (> rc 0)
            (git-islands-diff-background
             (or (cdr pair) (cons (git-islands-diff-line-position rs)
                                  (git-islands-diff-line-position (+ rs rc)))) face blocks nil))
          (when (> lc rc)
            (git-islands-diff-fill (if (> rc 0) (+ rs rc) (1+ rs)) (- lc rc)
                                   (and (> rc 0) face) filler (+ ls rc))))
        (when blocks (git-islands-diff-refine left (car pair) right (cdr pair) blocks))
        (git-islands-diff-actions session hunk)))))

(defun git-islands-diff-preserve-spacing (buffer)
  "Keep BUFFER's default line metrics on diff overlays and filler strings.
An overlay face can otherwise suppress default text properties, making
highlighted lines shorter than surrounding code in personal configurations."
  (with-current-buffer buffer
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (when (overlay-get overlay 'git-islands-diff)
        (dolist (property '(line-height line-spacing))
          (let ((value (plist-get default-text-properties property)))
            (overlay-put overlay property value)
            (dolist (side '(before-string after-string display))
              (when-let* ((string (overlay-get overlay side)))
                (put-text-property 0 (length string) property value string)))))))))

(defun git-islands-diff-validate (session &optional hunk)
  "Reject stale actions on SESSION and its optional HUNK."
  (unless (and session
               (eq session (frame-parameter (git-islands-diff-session-frame session) 'git-islands-diff))
               (not (git-islands-diff-session-closing session))
               (or (not hunk) (memq hunk (git-islands-diff-session-hunks session))))
    (user-error "This comparison is no longer current"))
  (git-islands-diff-check-display session)
  (let ((left (git-islands-diff-session-left session))
        (right (git-islands-diff-session-right session))
        (unified (git-islands-diff-session-unified session)))
    (dolist (buffer (list left right unified))
      (when (and (buffer-live-p buffer)
                 (with-current-buffer buffer (buffer-narrowed-p)))
        (user-error "Comparison narrowed, widen the panes before continuing")))
    (when (and hunk (git-islands-diff-session-snapshot session))
      (unless (and (eq (selected-frame) (git-islands-diff-session-frame session))
                   (git-islands-snapshot-writable (git-islands-diff-session-snapshot session)))
        (user-error "Read-only comparison")))
    (when (and hunk (not (git-islands-diff-session-snapshot session)))
      (when (git-islands-diff-session-display-only session)
        (user-error "This revision could only be decoded for display"))
      (unless (and (eq (selected-frame) (git-islands-diff-session-frame session))
                   (not (git-islands-diff-session-owns-right session))
                   (buffer-file-name right)
                   (equal (file-truename (buffer-file-name right))
                          (git-islands-diff-session-original-file session))
                   (equal (file-truename (expand-file-name (git-islands-diff-session-path session)
                                                           (git-islands-diff-session-root session)))
                          (git-islands-diff-session-original-file session)))
        (user-error "Not the original working file"))
      (when-let* ((head (git-islands-diff-session-head session)))
        (unless (equal head (git-islands-head (git-islands-diff-session-root session)))
          (user-error "HEAD changed, reopen the comparison")))
      (when (equal (git-islands-diff-session-stage session) "")
        (unless (equal (git-islands-diff-session-index session)
                       (git-islands-diff-index (git-islands-diff-session-root session)
                                              (git-islands-diff-session-path session)
                                              (buffer-local-value 'buffer-file-coding-system right)))
          (user-error "Index changed, reopen the comparison"))))
    (when (or (not (eql (buffer-chars-modified-tick left)
                        (git-islands-diff-session-left-tick session)))
              (and (or hunk (git-islands-diff-session-owns-right session))
                   (not (eql (buffer-chars-modified-tick right)
                             (git-islands-diff-session-right-tick session))))
              (and (buffer-live-p unified)
                   (not (eql (buffer-chars-modified-tick unified)
                             (git-islands-diff-session-unified-tick session)))))
      (user-error "Comparison changed, refresh or reopen it"))))

(defun git-islands-diff-paint (session regions)
  "Paint SESSION's existing refinements in REGIONS without comparing again."
  (let ((left (git-islands-diff-session-left session))
        (right (git-islands-diff-session-right session)))
    (git-islands-diff-decorate session regions)
    (dolist (buffer (list left right))
      (with-current-buffer buffer
        (when (and (> (point-max) (point-min)) (not (eq (char-before (point-max)) ?\n)))
          (git-islands-diff-mark-eof (point-max))))
      (git-islands-diff-preserve-spacing buffer))
    (git-islands-diff-size-fillers session)
    (when (buffer-live-p (git-islands-diff-session-unified session))
      (git-islands-diff-unified-render session))
    (force-mode-line-update t)))

(defun git-islands-diff-redraw (session &optional target only)
  "Repaint SESSION from current Git ranges, optionally refining ONLY TARGET."
  (let ((regions (git-islands-diff-regions session)))
    (git-islands-diff-compute session regions target only)
    (git-islands-diff-paint session regions)))

(defun git-islands-diff-refresh (session &optional target)
  "Recompute SESSION only when its inputs changed, prioritizing TARGET."
  (unless (git-islands-diff-session-closing session)
    (when-let* ((timer (git-islands-diff-session-timer session)))
      (cancel-timer timer)
      (setf (git-islands-diff-session-timer session) nil))
    (let* ((left (git-islands-diff-session-left session))
           (right (git-islands-diff-session-right session))
           (tick (buffer-chars-modified-tick right))
           (stage (git-islands-diff-session-stage session))
           ;; HEAD comparisons still work after e.g. git rm --cached.
           ;; An index comparison requires the index as its actual base.
           (index (when stage
                    (condition-case err
                        (git-islands-diff-index (git-islands-diff-session-root session)
                                                (git-islands-diff-session-path session)
                                                (buffer-local-value 'buffer-file-coding-system right))
                      (user-error (unless (equal stage "HEAD")
                                    (signal (car err) (cdr err))))))))
      (when (git-islands-diff-session-left-tick session)
        (git-islands-diff-validate session))
      (unless (and (eql tick (git-islands-diff-session-right-tick session))
                   (equal index (git-islands-diff-session-index session)))
        ;; Git subprocesses may run process filters.  Keep new ranges private
        ;; until both the comparison and the staging check are still current.
        (let* ((trial (copy-git-islands-diff-session session))
               (left-tick (buffer-chars-modified-tick left))
               (replacement (and (equal stage "")
                                 (not (equal index (git-islands-diff-session-index session)))
                                 (git-islands-index-entry-text index)))
               (hunks (if-let* ((snapshot (git-islands-diff-session-snapshot session)))
                          (if-let* ((range (git-islands-diff-session-range session)))
                              (list (git-islands-range-local range))
                            (git-islands-snapshot-hunks snapshot))
                        (if replacement
                            (with-temp-buffer
                              (insert replacement)
                              (git-islands-diff-texts (current-buffer) right))
                          (git-islands-diff-texts left right)))))
          (setf (git-islands-diff-session-index trial) index
                (git-islands-diff-session-hunks trial) hunks)
          (let ((staged (git-islands-diff-staged trial)))
            (unless (and (not (git-islands-diff-session-closing session))
                         (buffer-live-p left) (buffer-live-p right)
                         (= left-tick (buffer-chars-modified-tick left))
                         (= tick (buffer-chars-modified-tick right)))
              (user-error "Comparison changed during refresh"))
            (git-islands-diff-with-display-update session
              (when replacement
                (with-current-buffer left
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert replacement)
                    (set-buffer-modified-p nil)
                    (setq left-tick (buffer-chars-modified-tick)))))
              (setf (git-islands-diff-session-hunks session) hunks
                    (git-islands-diff-session-index session) index
                    (git-islands-diff-session-staged session) staged
                    (git-islands-diff-session-left-tick session) left-tick
                    (git-islands-diff-session-right-tick session) tick)
              (git-islands-diff-redraw session target))))))))

(defun git-islands-diff-hunk-key (hunk staged)
  "Identify HUNK by its shape and its shared HEAD or worktree coordinate."
  (list (if staged (git-islands-hunk-left-start hunk) (git-islands-hunk-right-start hunk))
        (git-islands-hunk-left-count hunk) (git-islands-hunk-right-count hunk)))

(defun git-islands-diff-staged (session)
  "Return only whole hunks of SESSION that match the HEAD-to-index edit."
  (when (and (git-islands-diff-session-index session)
             (equal (git-islands-diff-session-stage session) "HEAD"))
    (let ((left (git-islands-diff-session-left session))
          (right (git-islands-diff-session-right session))
          (matches (make-hash-table :test #'equal)))
      (with-temp-buffer
        (insert (git-islands-index-entry-text (git-islands-diff-session-index session)))
        (dolist (item (git-islands-diff-texts left (current-buffer)))
          (puthash (git-islands-diff-hunk-key item t) item matches))
        (seq-filter
         (lambda (hunk)
           (when-let* ((item (gethash (git-islands-diff-hunk-key hunk t) matches))
                       (count (git-islands-hunk-right-count hunk)))
             (equal (git-islands-diff-hunk-text right (git-islands-hunk-right-start hunk) count)
                    (git-islands-diff-hunk-text (current-buffer) (git-islands-hunk-right-start item) count))))
         (git-islands-diff-session-hunks session))))))

(defun git-islands-diff-changed (&rest _)
  "Compute the differences again once editing of the right side pauses.
The unified viewer's own rendering is no edit."
  (when-let* ((session git-islands-diff-current)
              ((not (git-islands-diff-session-owns-right session)))
              ((eq (current-buffer) (git-islands-diff-session-right session))))
    (when (timerp (git-islands-diff-session-timer session))
      (cancel-timer (git-islands-diff-session-timer session)))
    (let ((right (current-buffer)) (tick (buffer-chars-modified-tick)) timer)
      (setq timer
            (run-with-idle-timer
             0.4 nil
             (lambda ()
               (when (and (eq timer (git-islands-diff-session-timer session))
                          (not (git-islands-diff-session-closing session))
                          (buffer-live-p right) (= tick (buffer-chars-modified-tick right)))
                 (setf (git-islands-diff-session-timer session) nil)
                 (condition-case err (git-islands-diff-refresh session)
                   (user-error (message "Diff: %s" (error-message-string err))))))))
      (setf (git-islands-diff-session-timer session) timer))))

;;;; Scrolling together

(defun git-islands-diff-peer (session window)
  "Return the live window showing the other side of SESSION from WINDOW."
  (pcase (git-islands-diff-session-windows session)
    (`(,left ,right)
     (when (and (window-live-p left) (window-live-p right)
                (eq (window-buffer left) (git-islands-diff-session-left session))
                (eq (window-buffer right) (git-islands-diff-session-right session)))
       (cond ((eq window left) right) ((eq window right) left))))))

(defun git-islands-diff-scroll-anchors (session line left)
  "Return facing logical lines at or before LINE on the LEFT or right side.
Inside an unpaired run, both anchors precede its real and filler rows."
  (let ((shift 0))
    (catch 'anchors
      (dolist (hunk (git-islands-diff-session-hunks session))
        (let* ((count (if left (git-islands-hunk-left-count hunk)
                        (git-islands-hunk-right-count hunk)))
               (other (if left (git-islands-hunk-right-count hunk)
                        (git-islands-hunk-left-count hunk)))
               (first (+ (if left (git-islands-hunk-left-start hunk)
                           (git-islands-hunk-right-start hunk))
                         (if (zerop count) 1 0))))
          ;; A leading insertion shares the first real line with its
          ;; before-string.  Measure both sides from the buffer start there.
          (when (and (= first 1) (zerop (min count other)) (<= line (1+ count)))
            (throw 'anchors (cons 1 1)))
          (when (< line (+ first count))
            (let ((anchor (min line (+ first other -1))))
              (throw 'anchors (cons (max 1 anchor) (max 1 (+ anchor shift))))))
          (setq shift (+ shift other (- count)))))
      (cons line (+ line shift)))))

(defun git-islands-diff-place-view (start offset)
  "Display the selected pane OFFSET pixels from logical line start START."
  (save-excursion
    (goto-char start)
    (while (and (< offset 0) (> start (point-min)))
      (forward-line -1)
      (cl-incf offset (git-islands-diff-row-height nil (point) start))
      (setq start (point)))
    (catch 'inside-line
      (while (< start (point-max))
        (forward-line 1)
        (when (and (eobp) (not (bolp))) (throw 'inside-line nil))
        (let ((height (git-islands-diff-row-height nil start (point))))
          (when (< offset height) (throw 'inside-line nil))
          (setq offset (- offset height) start (point))))))
  ;; The final logical line can own filler even in an empty buffer.
  (when (>= start (save-excursion (goto-char (point-max)) (pos-bol)))
    (let ((height (git-islands-diff-row-height nil start (point-max) t)))
      (setq offset (min offset (- height (window-default-line-height))))))
  (setq offset (max 0 offset))
  (unless (= start (window-start)) (set-window-start nil start t))
  (unless (= offset (window-vscroll nil t)) (set-window-vscroll nil offset t t))
  (unless (pos-visible-in-window-p (point))
    (goto-char start)
    (when (and (> offset 0) (< start (point-max)))
      (let ((next (line-beginning-position 2)))
        (when (pos-visible-in-window-p next nil t) (goto-char next))))))

(defun git-islands-diff-wheel (scroll delta direction)
  "Move both panes to one aligned row and pixel offset for this wheel step.
DIRECTION is 1 toward the end or -1 toward the start.  Use SCROLL elsewhere."
  (let* ((session git-islands-diff-current)
         (peer (and session (git-islands-diff-peer session (selected-window)))))
    (if (not peer)
        (funcall scroll delta)
      (let ((git-islands-diff-syncing t)
            (start (save-excursion (goto-char (window-start)) (pos-bol)))
            (offset (+ (window-vscroll nil t) (* direction delta))))
        ;; Advance the driver once.  Project its *result*, including any
        ;; clamping at buffer limits, so the follower's history is irrelevant.
        (git-islands-diff-place-view start offset)
        (set-window-parameter nil 'git-islands-diff-synced-start (window-start))
        (git-islands-diff-project-view session (window-start) peer t)))))

(defun git-islands-diff-visual-anchor (start offset)
  "Find the logical row about a third of a viewport below START plus OFFSET.
Measure the new view directly.  Wheel events can precede redisplay, so
positions from the last screen image would lag one event behind."
  (let* ((depth (/ (window-body-height nil t) 3))
         (distance (- (+ offset depth) (if (= start (point-min)) git-islands-diff--leading-height 0)))
         (pos (and (> distance 0)
                   (nth 2 (window-text-pixel-size nil (cons start distance) nil nil 1)))))
    (if (and pos (> pos start) (< pos (point-max)))
        (save-excursion (goto-char pos) (max start (pos-bol)))
      start)))

(defun git-islands-diff-anchor-height (position)
  "Return the height of one logical row at POSITION, excluding filler runs.
A replacement display on the newline already aligns the unpaired rows."
  (save-excursion
    (goto-char position)
    (let ((end (pos-eol)))
      (unless (or (eobp) (get-char-property end 'display)
                  (and (= position (point-min)) (> git-islands-diff--leading-height 0)))
        (git-islands-diff-row-height nil position (min (point-max) (1+ end)) (= end (point-max)))))))

(defun git-islands-diff-project-view (session start peer &optional wheel)
  "Project START and the driver's pixel offset onto PEER in SESSION.
For a WHEEL step, align a visible row inside the viewport, compensating
for wraps and different line heights above it.  Explicit navigation
keeps its original top anchor."
  (let* ((offset (window-vscroll nil t))
         (pivot (if wheel (git-islands-diff-visual-anchor start offset) start))
         (line (line-number-at-pos pivot t))
         (anchors (git-islands-diff-scroll-anchors session line (git-islands-diff-left-p)))
         (from (if (= line (car anchors)) pivot
                 (git-islands-diff-line-position (car anchors)))))
    (cond ((< from start) (cl-incf offset (git-islands-diff-row-height nil from start)))
          ((> from start) (cl-decf offset (git-islands-diff-row-height nil start from))))
    ;; When one row wraps and the facing row does not, preserving an
    ;; absolute pixel offset would jump backwards at the next boundary.
    ;; Map progress through that row proportionally instead.
    (let* ((depth (/ (window-body-height nil t) 3))
           (height (and wheel (= pivot from) (git-islands-diff-anchor-height from))))
      (with-selected-window peer
        (let ((other (git-islands-diff-line-position (cdr anchors))))
          (when-let* ((height) ((> height 0)) ((<= 0 (+ offset depth) height))
                      (peer-height (git-islands-diff-anchor-height other))
                      ((/= height peer-height)))
            (setq offset (- (round (* (+ offset depth) peer-height) height) depth)))
          (git-islands-diff-place-view other offset)
          (set-window-parameter nil 'git-islands-diff-synced-start (window-start)))))))

(defun git-islands-diff-pixel-scroll (scroll delta)
  "Scroll a paired diff toward the beginning by DELTA pixels."
  (git-islands-diff-wheel scroll delta -1))

(defun git-islands-diff-pixel-scroll-down (scroll delta)
  "Scroll a paired diff toward the end by DELTA pixels."
  (git-islands-diff-wheel scroll delta 1))

(with-eval-after-load 'pixel-scroll
  (advice-add 'pixel-scroll-precision-scroll-up :around #'git-islands-diff-pixel-scroll)
  (advice-add 'pixel-scroll-precision-scroll-down :around #'git-islands-diff-pixel-scroll-down))

(defun git-islands-diff-scrolled (window start)
  "Scroll the other side of WINDOW's diff to face START."
  (when-let* ((session git-islands-diff-current)
              ((not git-islands-diff-syncing))
              ((not (equal start (window-parameter window 'git-islands-diff-synced-start))))
              (other (git-islands-diff-peer session window)))
    (set-window-parameter window 'git-islands-diff-synced-start nil)
    (let ((git-islands-diff-syncing t))
      (if (display-graphic-p (window-frame window))
          (with-selected-window window
            (git-islands-diff-project-view session start other))
        ;; A terminal has no pixel viewport.  Keep its logical-line sync.
        (let* ((from-left (eq (current-buffer) (git-islands-diff-session-left session)))
               (target (git-islands-diff-map-line (git-islands-diff-session-hunks session)
                                                  (line-number-at-pos start t) from-left)))
          (with-current-buffer (window-buffer other)
            (let ((position (git-islands-diff-line-position target)))
              (unless (= position (window-start other))
                (set-window-parameter other 'git-islands-diff-synced-start position)
                (set-window-start other position t)
                (set-window-point other position)))))))))

;;;; Navigation and actions

(defun git-islands-diff-side-lines (hunk left)
  "Return HUNK's (FIRST . LAST) lines on the LEFT side or the right."
  (let ((start (if left (git-islands-hunk-left-start hunk) (git-islands-hunk-right-start hunk)))
        (count (if left (git-islands-hunk-left-count hunk) (git-islands-hunk-right-count hunk))))
    (if (zerop count)
        (cons (1+ start) (1+ start))
      (cons start (+ start count -1)))))

(defun git-islands-diff-left-p ()
  "Return non-nil if the current buffer is its diff's left side."
  (eq (current-buffer) (git-islands-diff-session-left git-islands-diff-current)))

(defun git-islands-diff-hunk-at (&optional session)
  "Return the hunk of SESSION at point, or nil.
SESSION defaults to the current buffer's."
  (let ((session (or session (git-islands-diff-active))))
    (if (eq (current-buffer) (git-islands-diff-session-unified session))
        (get-text-property (pos-bol) 'git-islands-diff-hunk)
      (let ((line (line-number-at-pos))
            (left (eq (current-buffer) (git-islands-diff-session-left session))))
        (seq-find (lambda (hunk)
                    (let ((lines (git-islands-diff-side-lines hunk left)))
                      (<= (car lines) line (cdr lines))))
                  (git-islands-diff-session-hunks session))))))

(defun git-islands-diff-hunk-at-point ()
  "Return the hunk at point, or signal an error."
  (or (git-islands-diff-hunk-at) (user-error "No difference at point")))

(defvar-local git-islands-diff--unified-starts nil
  "The first lines of the unified viewer's hunks, in order.")

(defvar-local git-islands-diff--unified-digits nil
  "Line number columns allocated when this viewer was first shown.")

(defun git-islands-diff-starts ()
  "Return navigation stops for this pane, always owned by the original hunk."
  (let* ((session (git-islands-diff-active))
         (unified (eq (current-buffer) (git-islands-diff-session-unified session)))
         (left (git-islands-diff-left-p))
         (split (eq (git-islands-diff-session-highlight session) 'split))
         (starts (and unified git-islands-diff--unified-starts))
         stops)
    (dolist (h (git-islands-diff-session-hunks session))
      (let* ((start (if unified (pop starts) (car (git-islands-diff-side-lines h left))))
             (blocks (gethash h (git-islands-diff-session-refinements session)))
             (old start) (new (if unified (+ start (git-islands-hunk-left-count h)) start)))
        (cond
         ((and blocks (seq-every-p #'git-islands-diff-block-ignored blocks)))
         ((not blocks)
          (push start stops))
         (t
          (let (local)
            (dolist (block blocks)
              (let ((lc (git-islands-diff-block-left-lines block))
                    (rc (git-islands-diff-block-right-lines block)))
                (unless (git-islands-diff-block-ignored block)
                  (cond ((and (or unified left) (> lc 0)) (push old local))
                        ((and (not left) (> rc 0)) (push new local))))
                (cl-incf old lc)
                (cl-incf new rc)))
            (cond ((not local) (push start stops))
                  (split (setq stops (nconc local stops)))
                  (t (push (apply #'min local) stops))))))))
    (if unified (sort stops #'<) (nreverse stops))))

(defconst git-islands-diff-settings-options
  '(("Highlight · Words" . words) ("Highlight · Split changes" . split)
    ("Highlight · Characters" . characters) ("Highlight · Lines" . lines)
    ("Whitespace · Show all" . exact) ("Whitespace · Ignore leading and trailing" . trim)
    ("Whitespace · Ignore spaces and tabs" . ignore)
    ("Whitespace · Ignore spaces, tabs and blank lines" . ignore-blank)
    ("Refine current change" . refine)))

(defun git-islands-diff-validate-display (session)
  "Check SESSION's display coordinates, including the writable side."
  (git-islands-diff-validate session)
  (unless (eql (git-islands-diff-session-right-tick session)
               (buffer-chars-modified-tick (git-islands-diff-session-right session)))
    (user-error "Comparison changed, refresh or reopen it")))

(defun git-islands-diff-current-display ()
  "Return a validated session whose ranges still match the displayed text.
An edit can be waiting for the idle timer.  If a previous refresh failed,
the timer may already be gone, so check the working buffer as well."
  (let ((session (git-islands-diff-active)))
    (when (git-islands-diff-session-timer session) (git-islands-diff-refresh session))
    (git-islands-diff-validate-display session)
    session))

(defun git-islands-diff-settings (option)
  "Apply display OPTION to this session.  Keep the original Git actions."
  (interactive
   (let* ((s (git-islands-diff-active))
          (prompt (format "Diff (%s, %s): " (git-islands-diff-session-highlight s)
                          (git-islands-diff-session-whitespace s))))
     (list (cdr (assoc (completing-read prompt git-islands-diff-settings-options nil t)
                       git-islands-diff-settings-options)))))
  (let* ((session (git-islands-diff-current-display))
         (target (git-islands-diff-hunk-at session))
         (highlight (git-islands-diff-session-highlight session))
         (whitespace (git-islands-diff-session-whitespace session))
         (cache (git-islands-diff-session-cache session))
         (blocks (git-islands-diff-session-refinements session))
         done)
    (unwind-protect
        (progn
          (pcase option
            ((or 'words 'split 'characters 'lines)
             (setf (git-islands-diff-session-highlight session) option))
            ((or 'exact 'trim 'ignore 'ignore-blank)
             (setf (git-islands-diff-session-whitespace session) option))
            ('refine
             (unless target (user-error "No difference at point"))
             (when (eq highlight 'lines)
               (user-error "Select an inline highlight mode first")))
            (_ (user-error "Unknown display option")))
          (git-islands-diff-redraw session target (eq option 'refine))
          (setq done t))
      (unless done
        (setf (git-islands-diff-session-highlight session) highlight
              (git-islands-diff-session-whitespace session) whitespace
              (git-islands-diff-session-cache session) cache)
        ;; Only a completed comparison could have started replacing overlays.
        ;; Restore them from the old blocks without masking the original exit.
        (unless (eq blocks (git-islands-diff-session-refinements session))
          (setf (git-islands-diff-session-refinements session) blocks)
          (condition-case err
              (progn
                (git-islands-diff-validate-display session)
                (git-islands-diff-with-display-update session
                  (git-islands-diff-paint session (git-islands-diff-regions session))))
            ((error quit)
             (setf (git-islands-diff-session-display-invalid session) t)
             (message "Cannot restore diff display (%s). Close and reopen the comparison"
                      (error-message-string err)))))))
    (when (and (eq option 'refine)
               (not (gethash target (git-islands-diff-session-refinements session))))
      (message "Keeping line colors for this change"))))

(defvar git-islands-diff--step-offered nil
  "The command that last offered to go on to another file.")

(defun git-islands-diff-goto (forward)
  "Move to the next difference, or the previous unless FORWARD.
Past the last one, as in IntelliJ, the same key pressed again goes on to
the next file of the list the diff was opened from."
  (let* ((line (line-number-at-pos))
         (starts (git-islands-diff-starts))
         (target (if forward
                     (seq-find (lambda (start) (> start line)) starts)
                   (seq-find (lambda (start) (< start line)) (reverse starts)))))
    (cond
     (target
      (setq git-islands-diff--step-offered nil)
      (goto-char (git-islands-diff-line-position target))
      (recenter))
     ((not (git-islands-diff-session-step git-islands-diff-current))
      (user-error (if forward "No next difference" "No previous difference")))
     ((and (eq last-command this-command) (eq git-islands-diff--step-offered this-command))
      (setq git-islands-diff--step-offered nil)
      (git-islands-diff-step forward (not forward)))
     (t
      (setq git-islands-diff--step-offered this-command)
      (message "Press %s again to go to the %s file"
               (substitute-command-keys (format "\\[%s]" this-command))
               (if forward "next" "previous"))))))

(defun git-islands-diff-next ()
  "Move to the next difference."
  (interactive)
  (git-islands-diff-goto t))

(defun git-islands-diff-previous ()
  "Move to the previous difference."
  (interactive)
  (git-islands-diff-goto nil))

(defun git-islands-diff-step (forward &optional last)
  "Show the diff of the next file of the list, or the previous unless FORWARD.
Point goes to the new diff's last difference if LAST, else its first."
  (let ((step (git-islands-diff-session-step (git-islands-diff-active))))
    (unless (and step (funcall step forward))
      (user-error (if forward "No next file" "No previous file")))
    ;; The new diff is in the selected window; this buffer may be gone.
    (set-buffer (window-buffer))
    (when-let* ((last)
                (session (frame-parameter nil 'git-islands-diff))
                ((eq git-islands-diff-current session))
                (start (car (last (git-islands-diff-starts)))))
      (goto-char (git-islands-diff-line-position start))
      (recenter))))

(defun git-islands-diff-next-file ()
  "Show the diff of the next file of the list the diff was opened from."
  (interactive)
  (git-islands-diff-step t))

(defun git-islands-diff-previous-file ()
  "Show the diff of the previous file of the list the diff was opened from."
  (interactive)
  (git-islands-diff-step nil))

(defun git-islands-diff-sibling (buffer path forward show &optional skip)
  "In list BUFFER, call SHOW on the file row after PATH's.
The row before it, unless FORWARD.  Rows are those with a
`git-islands-entry' property; SKIP, if non-nil, is a predicate on
entries to pass over.  Point moves to the row, in BUFFER's window too.
Return non-nil if there was such a row."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let (rows)
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (when-let* ((entry (get-text-property (point) 'git-islands-entry)))
              (unless (and skip (funcall skip entry))
                (push (cons (point) entry) rows)))
            (forward-line 1)))
        (setq rows (nreverse rows))
        (unless forward (setq rows (reverse rows)))
        (when-let* ((row (cadr (seq-drop-while
                                (lambda (row) (not (equal (git-islands-entry-path (cdr row)) path)))
                                rows))))
          (goto-char (car row))
          (when-let* ((window (get-buffer-window buffer t)))
            (set-window-point window (car row)))
          (funcall show)
          t)))))

(defun git-islands-diff-hunk-text (buffer start count)
  "Return COUNT lines of BUFFER from line START."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (if (zerop count) ""
        (buffer-substring-no-properties (git-islands-diff-line-position start)
                                        (git-islands-diff-line-position (+ start count)))))))

(defun git-islands-diff-revert-hunk (&optional hunk)
  "Replace the right side's lines of HUNK with the left's.
HUNK defaults to the difference at point."
  (interactive)
  (let* ((session (git-islands-diff-active))
         (hunk (or hunk (git-islands-diff-hunk-at-point)))
         (right (git-islands-diff-session-right session)))
    (git-islands-diff-validate session hunk)
    (if (git-islands-diff-session-snapshot session)
        (git-islands-snapshot-revert-view session hunk)
      (git-islands-diff-revert-working session hunk right))))

(defun git-islands-diff-revert-working (session hunk right)
  "Apply HUNK of SESSION to the working buffer RIGHT."
  (with-current-buffer right (barf-if-buffer-read-only))
  (let ((text (git-islands-diff-hunk-text (git-islands-diff-session-left session)
                                          (git-islands-hunk-left-start hunk)
                                          (git-islands-hunk-left-count hunk))))
    (with-current-buffer right
      (save-restriction
        (widen)
        (let* ((rs (git-islands-hunk-right-start hunk))
               (rc (git-islands-hunk-right-count hunk))
               (start (git-islands-diff-line-position (if (zerop rc) (1+ rs) rs)))
               (end (if (zerop rc) start (git-islands-diff-line-position (+ rs rc)))))
          (save-excursion
            (atomic-change-group
              (delete-region start end)
              (goto-char start)
              (insert text)))))))
  (git-islands-diff-refresh session))

(defun git-islands-diff-index-text (session hunk staged)
  "Return the exact new index text for HUNK, undoing it when STAGED.
Require an entire matching HEAD-to-index or index-to-buffer hunk.
Use the shared side for coordinates, and check the other side by text."
  (let* ((left (git-islands-diff-session-left session))
         (right (git-islands-diff-session-right session))
         (ls (git-islands-hunk-left-start hunk))
         (lc (git-islands-hunk-left-count hunk))
         (rs (git-islands-hunk-right-start hunk))
         (rc (git-islands-hunk-right-count hunk))
         (old (git-islands-diff-hunk-text left ls lc))
         (new (git-islands-diff-hunk-text right rs rc))
         (index (git-islands-diff-session-index session)))
    (with-temp-buffer
      (insert (git-islands-index-entry-text index))
      (let* ((changes (if staged (git-islands-diff-texts left (current-buffer))
                        (git-islands-diff-texts (current-buffer) right)))
             (key (git-islands-diff-hunk-key hunk staged))
             (match (seq-filter (lambda (item)
                                  (equal key (git-islands-diff-hunk-key item staged)))
                                changes)))
        (unless (length= match 1)
          (user-error "This hunk overlaps a partially staged change"))
        (let* ((line (if staged (git-islands-hunk-right-start (car match))
                       (git-islands-hunk-left-start (car match))))
               (count (if staged rc lc))
               (start (git-islands-diff-line-position (if (zerop count) (1+ line) line))))
          (unless (equal (git-islands-diff-hunk-text (current-buffer) line count)
                         (if staged new old))
            (user-error "Index does not match this hunk"))
          (goto-char start)
          (delete-region start (if (zerop count) start
                                 (git-islands-diff-line-position (+ line count))))
          (insert (if staged old new))
          (buffer-string))))))

(defun git-islands-diff-stage-hunk (&optional hunk)
  "Stage HUNK at point, or unstage it when the index already has it."
  (interactive)
  (let* ((session (git-islands-diff-active))
         (hunk (or hunk (git-islands-diff-hunk-at-point)))
         (staged (memq hunk (git-islands-diff-session-staged session)))
         (root (git-islands-diff-session-root session))
         (path (git-islands-diff-session-path session)))
    (git-islands-diff-validate session hunk)
    (unless (git-islands-diff-session-index session)
      (user-error "Staging requires a regular, losslessly decoded index entry"))
    (git-islands-diff-apply-index root path (git-islands-diff-session-index session)
                                  (git-islands-diff-index-text session hunk staged))
    (git-islands-refresh root)
    (git-islands-diff-refresh session)))

(defun git-islands-diff-magit ()
  "Show the same file's changes in Magit's unified diff, to stage by line."
  (interactive)
  (let ((session (git-islands-diff-active)))
    (git-islands-diff-quit)
    (git-islands-magit)
    (let ((default-directory (git-islands-diff-session-root session)))
      (magit-diff-range "HEAD" nil (list (git-islands-diff-session-path session))))))

(define-obsolete-function-alias 'git-islands-diff-unified #'git-islands-diff-magit "0.1.0")

;;;; Unchanged context in the private unified buffer

(defcustom git-islands-diff-context-lines 3
  "Lines to retain at each edge of long unchanged runs in unified diffs.
Nil disables folding.  Range previews and editable panes always stay open."
  :type '(choice (const :tag "Show all" nil) (integer :tag "Context lines"))
  :group 'git-islands)

(defvar-local git-islands-diff--folds nil
  "Overlays for foldable runs of unchanged text in this unified viewer.")

(defun git-islands-diff-fold-display (fold open)
  "Show FOLD's source when OPEN, or one clickable summary otherwise."
  (overlay-put fold 'invisible (unless open 'git-islands-context))
  (overlay-put fold 'before-string (unless open (overlay-get fold 'git-islands-summary))))

(defun git-islands-diff-open-fold (fold)
  "Expose FOLD for search or a direct jump, remembering it in this session."
  (when-let* ((buffer (overlay-buffer fold)))
    (with-current-buffer buffer
      (puthash (overlay-get fold 'git-islands-context) t
               (git-islands-diff-session-fold-state git-islands-diff-current))
      (git-islands-diff-fold-display fold t))))

(defun git-islands-diff-toggle-fold ()
  "Toggle the unchanged section containing point."
  (interactive)
  (git-islands-diff-active)
  (let ((fold (seq-find (lambda (o) (<= (overlay-start o) (point) (overlay-end o)))
                        git-islands-diff--folds)))
    (unless fold (user-error "No foldable context here"))
    (if (overlay-get fold 'invisible)
        (git-islands-diff-open-fold fold)
      (puthash (overlay-get fold 'git-islands-context) nil
               (git-islands-diff-session-fold-state git-islands-diff-current))
      (goto-char (overlay-start fold))
      (git-islands-diff-fold-display fold nil))))

(defun git-islands-diff-set-folds (open)
  "Open every unchanged run if OPEN, otherwise collapse all runs."
  (let ((session (git-islands-diff-active)))
    (unless git-islands-diff--folds (user-error "No foldable context here"))
    (setf (git-islands-diff-session-expand-all session) open)
    (clrhash (git-islands-diff-session-fold-state session))
    (dolist (o git-islands-diff--folds)
      (when (and (not open) (<= (overlay-start o) (point) (overlay-end o)))
        (goto-char (overlay-start o)))
      (git-islands-diff-fold-display o open))))

(defun git-islands-diff-expand-all ()
  "Show all unchanged lines in this unified comparison."
  (interactive)
  (git-islands-diff-set-folds t))

(defun git-islands-diff-collapse-all ()
  "Collapse all long unchanged sections in this unified comparison."
  (interactive)
  (git-islands-diff-set-folds nil))

(defun git-islands-diff-fold-region (session from end line count)
  "Fold unchanged text FROM to END, starting at base LINE for COUNT rows.
Key local overrides by immutable base coordinates, independent of inserted
lines on the working side.  Keep the last newline outside the overlay."
  (let ((keep git-islands-diff-context-lines))
    (when (and keep (>= keep 0) (>= (- count (* 2 keep)) 5)
               (git-islands-diff-session-hunks session)
               (not (git-islands-diff-session-range session)))
      (save-excursion
        (goto-char from)
        (forward-line keep)
        (let* ((start (point))
               (stop (progn (goto-char end) (forward-line (- keep)) (1- (point))))
               (key (cons line count))
               (o (make-overlay start stop))
               (map (make-sparse-keymap))
               (text (concat "  " (expui-icons-icon "general/chevronRight"
                                                    :face 'tool-islands-neutral-icon)
                             (format "  %d unchanged lines  " (- count (* 2 keep))))))
          (define-key map [mouse-1]
                      (lambda (event)
                        (interactive "e")
                        (when (overlay-buffer o)
                          (git-islands-diff-check-display session)
                          (select-window (posn-window (event-start event)))
                          (git-islands-diff-open-fold o)
                          (goto-char (overlay-start o)))))
          (overlay-put o 'git-islands-diff t)
          (overlay-put o 'git-islands-context key)
          (overlay-put o 'isearch-open-invisible #'git-islands-diff-open-fold)
          (overlay-put o 'isearch-open-invisible-temporary
                       (lambda (fold hide) (git-islands-diff-fold-display fold (not hide))))
          (overlay-put o 'git-islands-summary
                       (propertize text 'face 'tool-islands-dim 'mouse-face 'highlight
                                   'keymap map 'pointer 'hand 'help-echo "Expand unchanged lines (TAB)"))
          (push o git-islands-diff--folds)
          (git-islands-diff-fold-display
           o (gethash key (git-islands-diff-session-fold-state session)
                      (git-islands-diff-session-expand-all session))))))))

;;;; Unified viewer

(defun git-islands-diff-update-text (source)
  "Keep the viewer's common prefix with SOURCE, updating only the rest."
  (let* ((case-fold-search nil)
         ;; A nonzero result counts the common characters plus one.
         (from (abs (compare-buffer-substrings nil nil nil source nil nil))))
    (unless (zerop from)
      (with-current-buffer source (narrow-to-region from (point-max)))
      (cond
       ((= from (point-max))
        (save-excursion (goto-char from) (insert-buffer-substring source)))
       ((and (>= emacs-major-version 31) (fboundp 'replace-region-contents))
        (replace-region-contents from (point-max) source 0.01))
       (t
        (save-restriction
          (narrow-to-region from (point-max))
          (with-suppressed-warnings ((obsolete replace-buffer-contents))
            (replace-buffer-contents source 0.01))))))))

(defun git-islands-diff-unified-text (session)
  "Update the unified text of SESSION, leaving unchanged rows in place.
Insert the old rows into a private copy, from the end so that line
numbers still refer to the right side.  Keep live window and point
markers anchored by replacing only the differences."
  (let ((viewer (current-buffer))
        (left (git-islands-diff-session-left session))
        (right (git-islands-diff-session-right session)))
    (with-temp-buffer
      (insert (with-current-buffer right (buffer-substring-no-properties (point-min) (point-max))))
      (unless (bolp) (insert "\n"))
      (dolist (hunk (reverse (git-islands-diff-session-hunks session)))
        (when (> (git-islands-hunk-left-count hunk) 0)
          (goto-char (git-islands-diff-line-position
                      (+ (git-islands-hunk-right-start hunk)
                         (if (zerop (git-islands-hunk-right-count hunk)) 1 0))))
          (insert (git-islands-diff-hunk-text left (git-islands-hunk-left-start hunk)
                                             (git-islands-hunk-left-count hunk)))
          (unless (bolp) (insert "\n"))))
      (let ((source (current-buffer)))
        (with-current-buffer viewer (git-islands-diff-update-text source))))))

(defun git-islands-diff-unified-render (session)
  "Fill SESSION's unified viewer: the right side with the left's old lines.
Each hunk shows its old lines, then its new ones, colored as on the two
sides; the margin numbers lines on both sides, as IntelliJ's gutter does."
  (let* ((buffer (git-islands-diff-session-unified session))
         (left (git-islands-diff-session-left session))
         (right (git-islands-diff-session-right session))
         (range (git-islands-diff-session-range session))
         (lo (if range (git-islands-range-left-offset range) 0))
         (ro (if range (git-islands-range-right-offset range) 0))
         (total (max (+ lo (with-current-buffer left (line-number-at-pos (point-max) t)))
                     (+ ro (with-current-buffer right (line-number-at-pos (point-max) t)))))
         (digits (or (buffer-local-value 'git-islands-diff--unified-digits buffer)
                     (length (number-to-string total))))
         (number-format (format "%%%ds" digits))
         (stage (git-islands-diff-session-stage session))
         (revert (git-islands-diff-can-revert session))
         ;; The actions follow the numbers, in columns as wide as the icons.
         (actions (+ (if revert 1 0) (if stage 1 0)))
         (icon-columns (if (display-graphic-p)
                           (ceiling (* actions 18) (frame-char-width))
                         actions))
         (old 1) (new 1) starts)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (git-islands-diff-clear buffer)
        (setq git-islands-diff--folds nil)
        (unless (eql (git-islands-diff-session-fold-base-tick session)
                     (git-islands-diff-session-left-tick session))
          (clrhash (git-islands-diff-session-fold-state session))
          (setf (git-islands-diff-session-fold-base-tick session)
                (git-islands-diff-session-left-tick session)))
        (git-islands-diff-unified-text session)
        (save-excursion
          (goto-char (point-min))
          (with-silent-modifications
            (remove-text-properties (point-min) (point-max) '(git-islands-diff-hunk nil))
            (cl-flet* ((number (n)
                         (let ((label (format number-format (or n ""))))
                           (if (> (length label) digits)
                               (propertize (make-string digits ?#) 'help-echo label)
                             label)))
                       (mark-lines (source start count old-step new-step face hunk)
                         ;; COUNT lines of SOURCE from START, numbered on the
                         ;; sides that have them.
                         (let ((text (git-islands-diff-hunk-text source start count))
                               (from (point)))
                           (forward-char (length text))
                           (unless (or (string-empty-p text) (string-suffix-p "\n" text))
                             (git-islands-diff-mark-eof (point))
                             (forward-char 1))
                           (let ((end (point)))
                             (unless hunk
                               (git-islands-diff-fold-region session from end old (count-lines from end)))
                             (goto-char from)
                             (while (< (point) end)
                               (let ((overlay (make-overlay (point) (point))))
                                 (overlay-put overlay 'before-string
                                              (propertize " " 'display
                                                          `((margin left-margin)
                                                            ,(propertize
                                                              (concat " " (number (and old-step (+ lo old))) " "
                                                                      (number (and new-step (+ ro new))) " ")
                                                              'face 'line-number))))
                                 (overlay-put overlay 'git-islands-diff t))
                               (when old-step (setq old (1+ old)))
                               (when new-step (setq new (1+ new)))
                               (forward-line 1))
                             (goto-char end))
                           (when (> (point) from)
                             (when face
                               (git-islands-diff-background
                                (cons from (point)) face
                                (gethash hunk (git-islands-diff-session-refinements session))
                                old-step))
                             (when hunk
                               (put-text-property from (point) 'git-islands-diff-hunk hunk)))
                           (cons from (point)))))
              (dolist (hunk (git-islands-diff-session-hunks session))
                (let* ((kind (git-islands-hunk-kind hunk))
                       (lc (git-islands-hunk-left-count hunk))
                       (rs (git-islands-hunk-right-start hunk))
                       (rc (git-islands-hunk-right-count hunk))
                       (first (if (zerop rc) (1+ rs) rs)))
                  (mark-lines right new (- first new) t t nil nil)
                  (push (line-number-at-pos) starts)
                  (let* ((hunk-start (point))
                         (removed (mark-lines left old lc t nil 'git-islands-diff-deleted hunk))
                         (added (mark-lines right new rc nil t
                                              (if (eq kind 'added) 'git-islands-diff-added
                                                'git-islands-diff-modified)
                                              hunk)))
                    ;; Reuse the blocks computed before adding any EOF newline.
                    (when-let* ((blocks (gethash hunk (git-islands-diff-session-refinements session))))
                      (git-islands-diff-refine buffer removed buffer added blocks))
                    ;; The hunk's actions take the actions' column of its first line.
                    (let ((icons (concat
                                  (when revert
                                    (git-islands-diff-gutter-icon
                                     'left-margin "diff/revert@14x14" "Revert entire hunk (C-c C-r)"
                                     (lambda () (git-islands-diff-revert-hunk hunk))))
                                  (when (git-islands-diff-session-index session)
                                    (let ((staged (memq hunk (git-islands-diff-session-staged session))))
                                      (git-islands-diff-gutter-icon
                                       'left-margin
                                       (if staged "diff/gutterCheckBoxSelected@14x14"
                                         "diff/gutterCheckBox@14x14")
                                       (if staged "Unstage entire hunk (C-c C-s)"
                                         "Stage entire hunk (C-c C-s)")
                                       (lambda () (git-islands-diff-stage-hunk hunk))))))))
                      (when-let* ((overlay (seq-find
                                            (lambda (o)
                                              (and (overlay-get o 'before-string)
                                                   (not (overlay-get o 'git-islands-inline))))
                                            (overlays-in hunk-start hunk-start))))
                        (overlay-put overlay 'before-string
                                     (concat (overlay-get overlay 'before-string) icons)))))))
              (mark-lines right new (- (with-current-buffer right (line-number-at-pos (point-max) t))
                                         new -1)
                            t t nil nil))))
        (setq git-islands-diff--unified-starts (nreverse starts))
        ;; The margin is allocated once, before this buffer is displayed.
        (unless (git-islands-diff-session-unified-tick session)
          (setq-local git-islands-diff--unified-digits digits
                      left-margin-width (+ 3 (* 2 digits) icon-columns)))
        (set-buffer-modified-p nil)))
    (git-islands-diff-preserve-spacing buffer)
    (setf (git-islands-diff-session-unified-tick session)
          (buffer-chars-modified-tick buffer))))

(defun git-islands-diff-unified-buffer (session)
  "Return a new unified viewer for SESSION, in the file's major mode."
  (let ((buffer (git-islands-diff-blob-buffer "Unified" (git-islands-diff-session-root session)
                                              (git-islands-diff-session-path session) "")))
    ;; Register the buffer before running mode hooks so closing the
    ;; comparison can release it even if a hook aborts setup.
    (setf (git-islands-diff-session-unified session) buffer)
    (with-current-buffer buffer
      (setq git-islands-diff-current session)
      ;; The margin numbers both sides' lines, so turn off the buffer's
      ;; own numbers, even those a mode hook such as `prog-mode-hook' set.
      (setq-local display-line-numbers nil)
      (let ((git-islands-diff-line-numbers nil))
        (git-islands-diff-mode 1))
      (add-to-invisibility-spec 'git-islands-context)
      (let ((map (copy-keymap (cdr git-islands-diff--override))))
        (define-key map (kbd "TAB") #'git-islands-diff-toggle-fold)
        (define-key map (kbd "<backtab>") #'git-islands-diff-expand-all)
        (define-key map (kbd "C-c TAB") #'git-islands-diff-collapse-all)
        (setcdr git-islands-diff--override map))
      (setq-local header-line-format '(:eval (git-islands-diff-header 'unified))))
    buffer))

(defun git-islands-diff-kill-unified (session)
  "Kill SESSION's unified viewer, if any, without closing the diff."
  (when-let* ((buffer (git-islands-diff-session-unified session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (git-islands-diff-mode -1)
        (setq git-islands-diff-current nil))
      (kill-buffer buffer))
    (setf (git-islands-diff-session-unified session) nil
          (git-islands-diff-session-unified-tick session) nil)))

(defun git-islands-diff-focus (session hunk line &optional position)
  "Center SESSION at HUNK or right LINE.
POSITION is an optional (LEFT . ROW) within the destination hunk."
  (let* ((hunks (git-islands-diff-session-hunks session))
         (unified (git-islands-diff-session-unified session))
         (windows (git-islands-diff-session-windows session))
         (window (if (car position) (car windows) (car (last windows))))
         (target (or hunk (and (not line) (car hunks)))))
    (when (and (window-live-p window) (or line target))
      (with-selected-window window
        (goto-char
         (git-islands-diff-line-position
          (cond (target
                 (+ (or (cdr position) 0)
                    (if unified
                        (nth (seq-position hunks target #'eq) git-islands-diff--unified-starts)
                      (car (git-islands-diff-side-lines target (car position))))))
                (unified
                 (+ line (cl-loop for item in hunks
                                  when (<= (car (git-islands-diff-side-lines item nil)) line)
                                  sum (git-islands-hunk-left-count item))))
                (t line))))
        (when (and unified (not target) line)
          (dolist (o git-islands-diff--folds)
            (when (<= (overlay-start o) (point) (overlay-end o))
              (git-islands-diff-open-fold o))))
        (recenter)))))

(defun git-islands-diff-single-window ()
  "Keep only the selected editor window, leaving side windows intact."
  (let ((main (window-main-window)))
    (unless (window-live-p main)
      (delete-other-windows-internal (selected-window) main))))

(defun git-islands-diff-layout (session viewer &optional hunk line position)
  "Show SESSION in VIEWER, `side-by-side' or `unified', in the selected window.
Point goes to POSITION within HUNK, LINE, or the first difference."
  (if (eq viewer 'unified)
      (git-islands-diff-with-display-update session
        ;; Finish setup and rendering before removing either split pane.
        (unless (buffer-live-p (git-islands-diff-session-unified session))
          (git-islands-diff-unified-buffer session))
        (git-islands-diff-unified-render session)
        (git-islands-diff-single-window)
        (let ((buffer (git-islands-diff-session-unified session)))
          (set-window-buffer (selected-window) buffer)
          (set-buffer buffer))
        (unless (equal (window-margins) (cons left-margin-width right-margin-width))
          (set-window-margins nil left-margin-width right-margin-width))
        (setf (git-islands-diff-session-windows session) (list (selected-window)))
        (git-islands-diff-focus session hunk line position))
    (git-islands-diff-single-window)
    ;; A refused split leaves a unified viewer intact and usable.
    (let ((left-window (selected-window))
          (right-window (condition-case err (split-window-right)
                          (error (user-error "%s" (error-message-string err))))))
      (git-islands-diff-with-display-update session
        (set-window-buffer left-window (git-islands-diff-session-left session))
        (set-window-buffer right-window (git-islands-diff-session-right session))
        (git-islands-diff-kill-unified session)
        (setf (git-islands-diff-session-windows session) (list left-window right-window))
        (dolist (window (list left-window right-window))
          (set-window-parameter window 'git-islands-diff-synced-start nil)
          (with-current-buffer (window-buffer window)
            (unless (equal (window-margins window) (cons left-margin-width right-margin-width))
              (set-window-margins window left-margin-width right-margin-width))))
        (git-islands-diff-size-fillers session)
        (select-window (if (car position) left-window right-window))
        (git-islands-diff-focus session hunk line position)))))

(defun git-islands-diff-right-line (session)
  "Map an unchanged row of SESSION to its working-copy line."
  (let ((line (line-number-at-pos))
        (hunks (git-islands-diff-session-hunks session)))
    (cond ((eq (current-buffer) (git-islands-diff-session-unified session))
           (- line (cl-loop for start in git-islands-diff--unified-starts
                            for item in hunks while (< start line)
                            sum (git-islands-hunk-left-count item))))
          ((git-islands-diff-left-p) (git-islands-diff-map-line hunks line t))
          (t line))))

(defun git-islands-diff-block-position (session hunk)
  "Map the current row in HUNK to (LEFT . ROW) in the other viewer.
Follow the same block as navigation, even across unequal line counts.
Unified stops prefer the old text.  In a split view prefer the working
copy unless the block exists only on the left."
  (let* ((unified (eq (current-buffer) (git-islands-diff-session-unified session)))
         (count (git-islands-hunk-left-count hunk))
         (start (if unified
                    (nth (seq-position (git-islands-diff-session-hunks session) hunk #'eq)
                         git-islands-diff--unified-starts)
                  (car (git-islands-diff-side-lines hunk (git-islands-diff-left-p)))))
         (row (- (line-number-at-pos) start))
         (left (if unified (< row count) (git-islands-diff-left-p)))
         (old 0) (new 0))
    (when (and unified (not left)) (cl-decf row count))
    (catch 'found
      (dolist (block (gethash hunk (git-islands-diff-session-refinements session)))
        (let* ((lc (git-islands-diff-block-left-lines block))
               (rc (git-islands-diff-block-right-lines block))
               (within (- row (if left old new))))
          (when (< within (if left lc rc))
            (throw 'found
                   (cond ((and unified (zerop rc)) (cons t (+ old within)))
                         (unified (cons nil (+ new (min within (1- rc)))))
                         ((zerop lc) (cons nil (+ count new within)))
                         (t (cons nil (+ old (min within (1- lc))))))))
          (cl-incf old lc)
          (cl-incf new rc))))))

(defun git-islands-diff-toggle-viewer ()
  "Switch the diff between the side-by-side and the unified viewer."
  (interactive)
  (let* ((session (git-islands-diff-current-display))
         (viewer (if (buffer-live-p (git-islands-diff-session-unified session))
                     'side-by-side 'unified))
         (hunk (git-islands-diff-hunk-at session)))
    (git-islands-diff-layout session viewer hunk
                             (and (not hunk) (git-islands-diff-right-line session))
                             (and hunk (git-islands-diff-block-position session hunk)))
    (unless (git-islands-diff-session-snapshot session)
      (setq git-islands-diff-viewer viewer))))

(defun git-islands-diff-quit (&optional frame)
  "Close the diff in FRAME, defaulting to the selected frame."
  (interactive)
  (when-let* ((session (frame-parameter frame 'git-islands-diff)))
    (git-islands-diff-close session)))

(defun git-islands-diff-delete-frame (frame)
  "Dispose of FRAME's session without reapplying its layout."
  (when-let* ((session (frame-parameter frame 'git-islands-diff)))
    (git-islands-diff-close session nil t)))

(add-hook 'delete-frame-functions #'git-islands-diff-delete-frame)

(defun git-islands-diff-close (session &optional dying deleting)
  "Release SESSION once, skipping DYING buffer and DELETING frame."
  (unless (git-islands-diff-session-closing session)
    (setf (git-islands-diff-session-closing session) t)
    (let* ((frame (git-islands-diff-session-frame session))
           (right (git-islands-diff-session-right session))
           (config (git-islands-diff-session-configuration session))
           (timer (git-islands-diff-session-timer session)))
      (when (timerp timer) (cancel-timer timer))
      (dolist (window (git-islands-diff-session-windows session))
        (when (window-live-p window)
          (set-window-parameter window 'git-islands-diff-synced-start nil)))
      (dolist (buffer (list (git-islands-diff-session-unified session)
                            (git-islands-diff-session-left session) right))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq git-islands-diff-current session)
              (git-islands-diff-clear buffer)
              ;; A host's mode hook must not strand the other panes or
              ;; leave the frame permanently registered as closing.
              (with-demoted-errors "Diff mode cleanup: %S"
                (git-islands-diff-mode -1))
              (setq git-islands-diff-current nil)
              (when (eq buffer right)
                (pcase-let ((`(,local . ,value) (git-islands-diff-session-saved-header session)))
                  (if local (setq-local header-line-format value)
                    (kill-local-variable 'header-line-format)))
                (when-let* ((bounds (git-islands-diff-session-restriction session)))
                  (narrow-to-region (car bounds) (cdr bounds))
                  (set-marker (car bounds) nil)
                  (set-marker (cdr bounds) nil)
                  (setf (git-islands-diff-session-restriction session) nil)))))
          (unless (or (eq buffer dying)
                      (and (eq buffer right) (not (git-islands-diff-session-owns-right session))))
            (with-demoted-errors "Diff buffer cleanup: %S"
              (kill-buffer buffer)))))
      (when (and (frame-live-p frame) (eq session (frame-parameter frame 'git-islands-diff)))
        (unwind-protect
            (when (and (not deleting) (window-configuration-p config))
              (set-window-configuration config (not (eq frame (selected-frame)))))
          (unless deleting (set-frame-parameter frame 'git-islands-diff nil)))))))

;;;; Headers

(defun git-islands-diff-header-fit (text pixels)
  "Fit TEXT into PIXELS, keeping properties and the full text as a tooltip."
  (let ((result text))
    (when (> (string-pixel-width result) pixels)
      (let ((length (length text)))
        (while (and (> length 0)
                    (> (string-pixel-width
                        (concat (substring text 0 length) "…")) pixels))
          (setq length (1- length)))
        (setq result (if (> pixels (string-pixel-width "…"))
                         (concat (substring text 0 length) "…") ""))))
    (propertize result 'help-echo (substring-no-properties text))))

(defun git-islands-diff-position (session)
  "Return where SESSION's differences stand, as its header says it.
That is \"2 of 8\" when point, in the window last selected, is in a
difference, else how many differences there are."
  (let* ((count (length (git-islands-diff-session-hunks session)))
         (window (old-selected-window))
         (hunk (and (window-live-p window)
                    (with-current-buffer (window-buffer window)
                      (and (eq git-islands-diff-current session)
                           (save-excursion
                             (goto-char (window-point window))
                             (git-islands-diff-hunk-at session))))))
         (index (and hunk (seq-position (git-islands-diff-session-hunks session) hunk #'eq))))
    (cond ((or (eq (git-islands-diff-session-highlight session) 'split)
               (not (eq (git-islands-diff-session-whitespace session) 'exact)))
           ;; Display stops can differ across panes.  Keep the total explicit
           ;; and avoid walking all display blocks on every pixel scroll.
           (format "%d Git %s · %s%s" count (if (= count 1) "hunk" "hunks")
                   (git-islands-diff-session-highlight session)
                   (if (eq (git-islands-diff-session-whitespace session) 'exact) ""
                     (format " · %s" (git-islands-diff-session-whitespace session)))))
          ((git-islands-diff-session-range session) "1 difference")
          (index (format "%d of %d" (1+ index) count))
          ((zerop count) "No differences")
          ((= count 1) "1 difference")
          (t (format "%d differences" count)))))

(defun git-islands-diff-buttons (buttons)
  "Return header BUTTONS, each (ICON COMMAND HELP), with gaps between them."
  (mapconcat (pcase-lambda (`(,icon ,action ,help))
               (tool-islands-header-button action help
                                          (expui-icons-icon icon :face 'tool-islands-neutral-icon)))
             buttons (tool-islands-space 6)))

(defun git-islands-diff-header (side)
  "Return a width-aware header for SIDE of the diff.
SIDE is `unified', or non-nil for the left side, nil for the right.
Together the headers make IntelliJ's diff toolbar: the left side moves
between differences, the right side switches the viewer, the file and
closes; the unified viewer's header has all of these."
  (let* ((session git-islands-diff-current)
         (inset (tool-islands-line-end-inset))
         (width (max 0 (- (window-body-width nil t) 24 inset)))
         (position (and side (>= width 260) (git-islands-diff-position session)))
         (spacer (tool-islands-header-space '(12)))
         ;; Pixel scrolling evaluates both headers several times per event.
         ;; Reuse their measured strings and button keymaps while inputs match.
         (key (list side width inset position spacer (and git-islands-diff--folds t)
                    (git-islands-diff-session-highlight session)
                    (git-islands-diff-session-whitespace session)
                    (git-islands-diff-session-path session)
                    (git-islands-diff-session-left-label session)
                    (git-islands-diff-session-right-label session)
                    (and (git-islands-diff-session-step session) t) buffer-read-only
                    (selected-frame) (frame-parameter nil 'font)
                    (frame-parameter nil 'background-mode) custom-enabled-themes
                    face-remapping-alist expui-icons-style expui-icons-background
                    expui-icons-height expui-icons-text-fallback)))
    (unless (equal key (car git-islands-diff--header-cache))
      (setq git-islands-diff--header-cache
            (cons key (git-islands-diff-render-header session side width position spacer))))
    (cdr git-islands-diff--header-cache)))

(defun git-islands-diff-render-header (session side width position spacer)
  "Build SESSION's header for SIDE at WIDTH, with POSITION text and SPACER."
  (let* ((unified (eq side 'unified))
         (left (and side (not unified)))
         (label (cond (unified (concat (git-islands-diff-session-left-label session) " → "
                                       (git-islands-diff-session-right-label session)))
                      (left (git-islands-diff-session-left-label session))
                      (t (git-islands-diff-session-right-label session))))
         (range (git-islands-diff-session-range session))
         (title (concat (when (and range (or left unified))
                          (tool-islands-ui-text "Diff for Range   " 'tool-islands-dim))
                        (propertize label 'face 'tool-islands-title)
                        (tool-islands-ui-text (concat "  " (git-islands-diff-session-path session))
                                        'tool-islands-dim)
                        ;; Read-only sides carry IntelliJ's lock.
                        (when (and (not unified) buffer-read-only (>= width 160))
                          (concat (tool-islands-space 6)
                                  (expui-icons-icon "general/locked" :face 'tool-islands-neutral-icon)))))
         (moves (when (or left unified)
                  (concat
                   (when (and (or (not range) (eq (git-islands-diff-session-highlight session) 'split))
                              (>= width 100))
                     (git-islands-diff-buttons
                      '(("general/up" git-islands-diff-previous "Previous Difference (S-F7)")
                        ("general/down" git-islands-diff-next "Next Difference (F7)"))))
                   (when (>= width 260)
                     (concat (tool-islands-space 10)
                             (tool-islands-ui-text position 'tool-islands-dim))))))
         (others (when (or unified (not left))
                   (git-islands-diff-buttons
                    (append
                     (when (>= width 160)
                       (if unified
                           '(("diff/sideBySide" git-islands-diff-toggle-viewer
                              "Side-by-side Viewer (C-c C-u)"))
                         '(("diff/unified" git-islands-diff-toggle-viewer
                            "Unified Viewer (C-c C-u)"))))
                     (when (and unified git-islands-diff--folds (>= width 420))
                       '(("general/expandAll" git-islands-diff-expand-all "Expand All (S-TAB)")
                         ("general/collapseAll" git-islands-diff-collapse-all "Collapse All (C-c TAB)")))
                     (when (>= width 240)
                       (list (list "general/settings" #'git-islands-diff-settings
                                   (format "Diff Settings (C-c C-h) · %s · %s"
                                           (git-islands-diff-session-highlight session)
                                           (git-islands-diff-session-whitespace session)))))
                     (when (and (git-islands-diff-session-step session) (>= width 200))
                       '(("general/left" git-islands-diff-previous-file
                          "Compare Previous File (C-c C-b)")
                         ("general/right" git-islands-diff-next-file
                          "Compare Next File (C-c C-f)")))
                     '(("general/close" git-islands-diff-quit "Close (C-c C-k)"))))))
         (actions (concat moves (and moves others (tool-islands-space 16)) others))
         (room (max 0 (- width (string-pixel-width actions) 12))))
    (concat (propertize " " 'display spacer)
            (git-islands-diff-header-fit title room)
            (tool-islands-at-right actions (tool-islands-line-end)))))

;;;; Entry point

(cl-defun git-islands-diff-show (root path &key left-rev left-path right-rev right-empty
                                      left-label right-label step)
  "Show PATH of ROOT side by side: LEFT-REV's version against the newer one.
LEFT-REV is a revision, \"\" for the index, or nil when the file is new.
LEFT-PATH is PATH's name at LEFT-REV, if it was renamed.  The right side
is RIGHT-REV's version, or the working tree's when RIGHT-REV is nil;
RIGHT-EMPTY shows the file as deleted instead.  STEP, if non-nil, is a
function of one argument, FORWARD, showing the diff of the next file of
the list this one comes from, or the previous unless FORWARD; it returns
nil when there is none.  `git-islands-diff-viewer' chooses the viewer."
  (when (frame-parameter nil 'git-islands-merge)
    (user-error "Close the three-way merge first"))
  (let* ((file (expand-file-name path root))
         (after (and right-rev (not right-empty) (git-islands-diff-blob root right-rev path)))
         (owns-right (or right-rev right-empty (not (file-exists-p file))))
         (source (unless owns-right (find-file-noselect file)))
         (head (and (equal left-rev "HEAD")
                    (or (git-islands-head root) (user-error "No HEAD in %s" root))))
         (before (git-islands-diff-read-version
                  root (or head left-rev) (or left-path path)
                  (and source (buffer-local-value 'buffer-file-coding-system source))))
         (owner (and source (buffer-local-value 'git-islands-diff-current source))))
    (when (and source
               (or (and owner (not (eq owner (frame-parameter nil 'git-islands-diff))))
                   (seq-some (lambda (w) (not (eq (window-frame w) (selected-frame))))
                             (get-buffer-window-list source nil t))))
      (user-error "File in use in another frame"))
    (git-islands-diff-quit)
    (git-islands-diff-open root path left-rev left-label right-rev right-label step
                           before after source left-path head)))

(defun git-islands-diff-open (root path left-rev left-label right-rev right-label step
                                  before after source left-path head &optional snapshot hunk line range)
  "Start a prepared comparison, unwinding partially installed sessions."
  (let* ((owns-right (not source))
         (left (git-islands-diff-blob-buffer (or left-label left-rev "empty") root path
                                             (car before)))
         (right (or source (git-islands-diff-blob-buffer (or right-label right-rev "deleted")
                                                        root path (or after ""))))
         (session (git-islands-diff-session-create
                   :frame (selected-frame) :head head :root root :path path :left left :right right :step step
                   :left-label (or left-label
                                   (pcase left-rev ('nil "New file") ("" "Index")
                                          (_ (if (> (length left-rev) 12)
                                                 (substring left-rev 0 8)
                                               left-rev))))
                   :right-label (or right-label
                                    (cond (right-rev (if (> (length right-rev) 12)
                                                         (substring right-rev 0 8)
                                                       right-rev))
                                          (owns-right "Deleted")
                                          (t "Your version")))
                   ;; The left side's revision, when the right side's hunks can be staged.
                   :stage (and source (cdr before) (not left-path) (car (member left-rev '("HEAD" ""))))
                   :display-only (not (cdr before))
                   :original-file (and source (file-truename (expand-file-name path root)))
                   :snapshot snapshot :range range :owns-right owns-right
                   :saved-header (with-current-buffer right
                                   (cons (local-variable-p 'header-line-format)
                                         header-line-format)))))
    (let (opened)
      (unwind-protect
          (progn
            (run-hook-with-args 'git-islands-diff-before-open-hook (selected-frame))
            (setf (git-islands-diff-session-configuration session) (current-window-configuration))
            (set-frame-parameter nil 'git-islands-diff session)
            (git-islands-in-editor
             (lambda ()
               (interactive)
               (when (or (window-dedicated-p) (window-parameter nil 'window-side))
                 (user-error "No editor window available"))
               (dolist (buffer (list left right))
                 (with-current-buffer buffer
                   (setq git-islands-diff-current session)
                   (when (and (eq buffer right) (buffer-narrowed-p))
                     (setf (git-islands-diff-session-restriction session)
                           (cons (copy-marker (point-min)) (copy-marker (point-max) t)))
                     (widen))
                   (git-islands-diff-mode 1)
                   (when range
                     (setq-local display-line-numbers-offset
                                 (if (eq buffer left) (git-islands-range-left-offset range)
                                   (git-islands-range-right-offset range)))
                     (when display-line-numbers (setq-local display-line-numbers t)))
                   (setq-local header-line-format
                               `(:eval (git-islands-diff-header ,(eq buffer left))))))
               ;; The gutter between the sides holds the hunks' actions.
               (when (or (not owns-right) (git-islands-diff-can-revert session))
                 (with-current-buffer left (setq-local right-margin-width 2)))
               (when (git-islands-diff-session-stage session)
                 (with-current-buffer right (setq-local left-margin-width 2)))
               (git-islands-diff-refresh session (or hunk line))
               (let ((viewer (cond
                              (snapshot (if (>= (window-total-width (window-main-window)) 94)
                                            'side-by-side 'unified))
                              (t git-islands-diff-viewer))))
                 (condition-case err
                     (git-islands-diff-layout session viewer hunk line)
                   (user-error
                    (if (eq viewer 'side-by-side)
                        (git-islands-diff-layout session 'unified hunk line)
                      (signal (car err) (cdr err))))))))
            (setq opened t)
            session)
        (unless opened (git-islands-diff-close session))))))

(provide 'git-islands-diff)
;;; git-islands-diff.el ends here
