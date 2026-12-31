;;; git-islands-diff-policy.el --- Bounded line and inline comparison -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Match informative lines first, then fill the gaps, following the
;; approach of IntelliJ's ByLineRt.  Never realign across a Git hunk.
;; All display coordinates remain relative to the unmodified input.

;;; Code:

(require 'git-islands-diff-word)
(require 'subr-x)

(defun git-islands-diff-line-key (line)
  "Normalize horizontal spacing in LINE without joining words."
  (string-trim (replace-regexp-in-string "[ \t]+" " " line) " " " "))

(defun git-islands-diff-lines (text)
  "Index TEXT by normalized line content, preserving call-name boundaries."
  (let ((i 0) lines)
    (while (< i (length text))
      (let* ((nl (string-match "\n" text i))
             (end (if nl (1+ nl) (length text))))
        (push (git-islands-word--make (git-islands-diff-line-key (substring text i nl))
                                      i end) lines)
        (setq i end)))
    (vconcat (nreverse lines))))

(defun git-islands-diff-line-pairs (a b &optional policy)
  "Return ordered pairs of line indices in A and B under whitespace POLICY."
  (cl-labels
      ((compact (lines)
         ;; Only line equality may join words.  Keep the caller's keys
         ;; intact for parsing e.g. 'return read(x)' and '(read-file a)'.
         (vconcat (cl-loop for line across lines collect
                           (git-islands-word--make
                            (string-replace " " "" (git-islands-word-key line)) 0 0))))
       (strong (lines)
         (vconcat (cl-loop for line across lines for i from 0
                           when (> (length (string-replace " " "" (git-islands-word-key line))) 3)
                           collect i)))
       (select (lines ids) (vconcat (mapcar (lambda (i) (aref lines i)) ids))))
    (let* ((ignore (memq policy '(ignore ignore-blank)))
           (a (if ignore (compact a) a)) (b (if ignore (compact b) b))
           (ia (strong a)) (ib (strong b))
           (anchors (git-islands-word--matches (select a ia) (select b ib)))
           (x 0) (y 0) result)
      (dolist (anchor (nconc anchors (list nil)))
        (git-islands-word--check)
        (let ((u (if anchor (aref ia (car anchor)) (length a)))
              (v (if anchor (aref ib (cdr anchor)) (length b))))
          (when (and (< x u) (< y v))
            (dolist (pair (git-islands-word--matches (substring a x u) (substring b y v)))
              (push (cons (+ x (car pair)) (+ y (cdr pair))) result)))
          (when anchor (push (cons u v) result))
          (setq x (1+ u) y (1+ v))))
      (nreverse result))))

(defun git-islands-diff-spacing-matches (old new)
  "Match patch lines OLD and NEW, each terminated by LF, yielding (INDEX . TEXT)."
  (when (< (+ (length old) (length new)) git-islands-diff-refine-limit)
    (let ((git-islands-word--remaining git-islands-word--work-limit)
          (git-islands-diff-refine-deadline (+ (float-time) 0.02)))
      (catch 'git-islands-word-limit
        (let ((a (git-islands-diff-lines old)) (b (git-islands-diff-lines new)) matches)
          (dolist (pair (git-islands-diff-line-pairs a b))
            (let* ((l (aref a (car pair))) (r (aref b (cdr pair)))
                   (before (substring old (git-islands-word-start l) (1- (git-islands-word-end l))))
                   (after (substring new (git-islands-word-start r) (1- (git-islands-word-end r)))))
              (unless (equal before after) (push (cons (cdr pair) after) matches))))
          (nreverse matches))))))

(defun git-islands-diff-project (text policy)
  "Return (TEXT . OFFSETS) after filtering whitespace per POLICY.
OFFSETS maps retained characters back to TEXT, including line separators."
  (if (eq policy 'exact) (cons text nil)
    (let ((regexp (if (eq policy 'ignore-blank) "^[ \t]*\n\\|[ \t]+" "[ \t]+"))
          (from 0) (i 0) (n 0) (positions (make-vector (length text) 0)) pieces)
      ;; Test each maximal run once.  Searching for a trailing run with
      ;; [ \t]+$ can backtrack quadratically on a deep indentation.
      (while (string-match regexp text from)
        (let ((start (match-beginning 0)) (end (match-end 0)))
          (when (or (memq policy '(ignore ignore-blank))
                    (zerop start) (= (aref text (1- start)) ?\n)
                    (= end (length text)) (= (aref text end) ?\n))
            (push (substring text i start) pieces)
            (while (< i start) (aset positions n i) (cl-incf n) (cl-incf i))
            (setq i end))
          (setq from end)))
      (push (substring text i) pieces)
      (while (< i (length text)) (aset positions n i) (cl-incf n) (cl-incf i))
      (cons (apply #'concat (nreverse pieces)) positions))))

(defun git-islands-diff-character-spans (old new)
  "Return changed character runs in OLD and NEW, using Emacs character indices."
  (when (> (max (length old) (length new)) git-islands-word--token-limit)
    (throw 'git-islands-word-limit nil))
  (let* ((tokens (lambda (s) (vconcat (mapcar (lambda (c) (git-islands-word--make c 0 0)) s))))
         (pairs (git-islands-word--matches (funcall tokens old) (funcall tokens new)))
         (x 0) (y 0) spans)
    (dolist (pair (nconc pairs (list (cons (length old) (length new)))))
      (let ((u (car pair)) (v (cdr pair)))
        (when (or (< x u) (< y v))
          (push (list (cons x u) (cons y v)
                      (cond ((= x u) 'git-islands-diff-inserted-word)
                            ((= y v) 'git-islands-diff-removed-word)
                            (t 'git-islands-diff-word))) spans))
        (setq x (1+ u) y (1+ v))))
    (nreverse spans)))

(defun git-islands-diff-source-span (range projection base)
  "Map RANGE in PROJECTION to original characters relative to BASE."
  (let* ((x (car range)) (u (cdr range)) (map (cdr projection))
         (start (cond ((not map) x)
                      ((< x (length (car projection))) (aref map x))
                      ((zerop x) 0)
                      (t (1+ (aref map (1- x)))))))
    (cons (+ base start)
          (+ base (cond ((= x u) start) (map (1+ (aref map (1- u)))) (t u))))))

(defun git-islands-diff-project-spans (block a b)
  "Filter BLOCK's original word spans through whitespace projections A and B.
The spans are ordered, so each side's offset map is traversed just once.
Scanning the projected text again would join identifiers across spaces."
  (let ((x (car (git-islands-diff-block-left block)))
        (y (car (git-islands-diff-block-right block)))
        (i 0) (j 0) spans)
    (cl-labels ((advance (projection index limit)
                  (while (and (< index (length (car projection)))
                              (< (aref (cdr projection) index) limit))
                    (cl-incf index))
                  index))
      (pcase-dolist (`((,l . ,u) (,r . ,v) ,_) (git-islands-diff-block-spans block))
        (let ((start (advance a i (- l x))) (other (advance b j (- r y))))
          (setq i (advance a start (- u x)) j (advance b other (- v y)))
          (unless (equal (substring (car a) start i) (substring (car b) other j))
            (push (list (cons start i) (cons other j)
                        (cond ((= start i) 'git-islands-diff-inserted-word)
                              ((= other j) 'git-islands-diff-removed-word)
                              (t 'git-islands-diff-word))) spans)))))
    (nreverse spans)))

(defun git-islands-diff-adjust-block (block old new mode policy)
  "Apply MODE and whitespace POLICY to BLOCK in OLD and NEW."
  (let* ((l (git-islands-diff-block-left block)) (r (git-islands-diff-block-right block))
         (a (git-islands-diff-project (substring old (car l) (cdr l)) policy))
         (b (git-islands-diff-project (substring new (car r) (cdr r)) policy))
         (x (car a)) (y (car b))
         (equal-text (equal x y)))
    (setf (git-islands-diff-block-ignored block) equal-text
          (git-islands-diff-block-spans block)
          (unless (or equal-text (eq mode 'lines) (= (car l) (cdr l)) (= (car r) (cdr r)))
            (mapcar (lambda (span)
                      (list (git-islands-diff-source-span (car span) a (car l))
                            (git-islands-diff-source-span (cadr span) b (car r))
                            (nth 2 span)))
                    (if (eq mode 'characters)
                        (git-islands-diff-character-spans x y)
                      (git-islands-diff-project-spans block a b)))))))

(defun git-islands-diff-line-block (old new x u y v)
  "Build a display block for OLD[X,U) and NEW[Y,V)."
  (make-git-islands-diff-block
   :left (cons x u) :right (cons y v)
   :left-lines (git-islands-word--lines old x u)
   :right-lines (git-islands-word--lines new y v)
   :whitespace-only (git-islands-word--same-content old x u new y v)))

(defun git-islands-diff-shift-block (block x y)
  "Translate a freshly computed BLOCK to hunk offsets X and Y."
  (cl-flet ((shift (range n) (cl-incf (car range) n) (cl-incf (cdr range) n)))
    (shift (git-islands-diff-block-left block) x)
    (shift (git-islands-diff-block-right block) y)
    (dolist (span (git-islands-diff-block-spans block))
      (shift (car span) x)
      (shift (cadr span) y)))
  block)

(defun git-islands-diff-single-line-p (text)
  "Whether TEXT has at most one line, with or without its final LF."
  (let ((pos (string-search "\n" text)))
    (or (not pos) (= (1+ pos) (length text)))))

(defun git-islands-diff-language (&optional path)
  "Recognize call syntax from the current mode or file PATH."
  (let ((ext (file-name-extension (or path buffer-file-name ""))))
    (cond ((or (derived-mode-p 'emacs-lisp-mode 'lisp-mode 'scheme-mode 'clojure-mode)
               (member ext '("el" "lisp" "clj" "scm"))) 'lisp)
          ((or (derived-mode-p 'go-mode 'go-ts-mode 'js-mode 'js-ts-mode
                               'typescript-mode 'typescript-ts-mode 'tsx-ts-mode
                               'python-mode 'python-ts-mode 'java-mode 'java-ts-mode
                               'c-mode 'c++-mode 'rust-mode 'rust-ts-mode)
               (member ext '("go" "js" "jsx" "ts" "tsx" "py" "java" "c" "cpp" "rs")))
           'call))))

(defun git-islands-diff-call-name (text language)
  "Return a conservative single-line call key for TEXT in LANGUAGE.
Incomplete and nested calls stay with the cross-line word matcher."
  (let ((case-fold-search nil))
    (pcase language
      ('call
       (when (and (string-match
                   "^\\(?:return \\)?\\([[:alpha:]_$][[:alnum:]_$]*\\(?:\\.[[:alpha:]_$][[:alnum:]_$]*\\)*\\) ?([^()]*)[;]?$"
                   text)
                  (not (member (match-string 1 text) '("if" "while" "for" "switch" "catch" "return"))))
         (match-string 1 text)))
      ('lisp
       (when (string-match "^(\\([[:alpha:]_][[:alnum:]_!?*/:+-]*\\)\\(?: [^()]*\\)?)$" text)
         (match-string 1 text))))))

(defun git-islands-diff-call-index (lines from to language)
  "Index unique calls in LINES between FROM and TO using LANGUAGE."
  (let ((table (make-hash-table :test #'equal)))
    (cl-loop for i from from below to
             for name = (git-islands-diff-call-name (git-islands-word-key (aref lines i)) language)
             when name do (puthash name (if (gethash name table) 'repeated i) table))
    table))

(defun git-islands-diff-align-calls (a b pairs language)
  "Add unique call anchors to gaps between exact PAIRS in A and B.
Discard ambiguous rearrangements.  Never cross an existing match."
  (let ((x 0) (y 0) result)
    (dolist (anchor (append pairs '(nil)))
      (let ((u (if anchor (car anchor) (length a)))
            (v (if anchor (cdr anchor) (length b))))
        (when (and (< x u) (< y v) (or (> (- u x) 1) (> (- v y) 1)))
          (git-islands-word--check)
          (let ((old (git-islands-diff-call-index a x u language))
                (new (git-islands-diff-call-index b y v language))
                (last -1) candidates)
            (catch 'crossed
              (cl-loop for i from x below u
                       for key = (git-islands-diff-call-name (git-islands-word-key (aref a i)) language)
                       for j = (gethash key new)
                       when (and (eql i (gethash key old)) (integerp j)) do
                       (when (<= j last) (throw 'crossed nil))
                       (setq last j)
                       (push (cons i j) candidates))
              (setq result (nconc candidates result)))))
        (when anchor (push anchor result))
        (setq x (1+ u) y (1+ v))))
    (nreverse result)))

(defun git-islands-diff-preview-spans (old new hyphen)
  "Compare OLD and NEW using HYPHEN and source-language call anchors."
  (let ((language (git-islands-diff-language)))
    (if (and language (or (string-search "\n" old) (string-search "\n" new)))
        (git-islands-diff-compare old new hyphen 'preview 'exact language)
      (git-islands-diff-spans old new hyphen))))

(defun git-islands-diff-same-call-p (a b language)
  "Whether normalized lines A and B call the same function in LANGUAGE."
  (let ((name (git-islands-diff-call-name a language)))
    (and name (equal name (git-islands-diff-call-name b language)))))

(defun git-islands-diff-call-separator-p (l r language)
  "Whether L and R are paired single-line LANGUAGE calls with one final LF."
  (and language
       (not (eq (string-suffix-p "\n" l) (string-suffix-p "\n" r)))
       (git-islands-diff-single-line-p l) (git-islands-diff-single-line-p r)
       (save-match-data
         (git-islands-diff-same-call-p
          (git-islands-diff-line-key (string-remove-suffix "\n" l))
          (git-islands-diff-line-key (string-remove-suffix "\n" r)) language))))

(defun git-islands-diff-call-tail (a b aligned language one-lf)
  "Pair a run of same-name calls before unequal line endings in A and B.
Keep ALIGNED matches, including trailing blank lines.  With ONE-LF only
one side ends in a newline.  Extra calls stay on their own side."
  (cl-labels ((end (lines)
                (let ((i (length lines)))
                  (while (and (> i 0) (string-empty-p (git-islands-word-key (aref lines (1- i)))))
                    (cl-decf i))
                  i))
              (name (lines i)
                (git-islands-diff-call-name (git-islands-word-key (aref lines i)) language))
              (run-start (lines lo hi key)
                (while (and (> hi lo) (equal key (name lines (1- hi))))
                  (cl-decf hi))
                hi))
    (let ((u (end a)) (v (end b)) (x 0) (y 0) prefix)
      (when (or one-lf (/= (- (length a) u) (- (length b) v)))
        ;; Stop before any matched trailing blanks.  Never reuse a line
        ;; already claimed by a shifted exact match or a unique call.
        (while (and aligned (or (< (caar aligned) u) (< (cdar aligned) v)))
          (setq x (1+ (caar aligned)) y (1+ (cdar aligned)))
          (push (pop aligned) prefix))
        (when (and (< x u) (< y v) (or (> (- u x) 1) (> (- v y) 1)))
          ;; A different call or a blank line before the run belongs to
          ;; the preceding gap.  Pair only the shared trailing call name.
          (when-let* ((key (name a (1- u)))
                      ((equal key (name b (1- v))))
                      (i (run-start a x u key))
                      (j (run-start b y v key))
                      ((or (> (- u i) 1) (> (- v j) 1))))
            (nconc (nreverse prefix)
                   (cl-loop for l from i below u for r from j below v collect (cons l r))
                   aligned)))))))

(defun git-islands-diff-anchors (a b policy language mode one-lf)
  "Choose line anchors for A and B under POLICY, LANGUAGE and MODE.
When ONE-LF marks a missing final newline, align repeated calls in
order.  For mixed suffixes only pair final calls at equal offsets."
  (let* ((pairs (git-islands-diff-line-pairs a b policy))
         (aligned (if language (git-islands-diff-align-calls a b pairs language) pairs))
         (i (1- (length a))) (j (1- (length b)))
         (calls (and language (memq mode '(words split preview)))))
    (cond
     ((and calls (git-islands-diff-call-tail a b aligned language one-lf)))
     ((and calls one-lf (>= i 0) (>= j 0)
           (git-islands-diff-same-call-p (git-islands-word-key (aref a i))
                                         (git-islands-word-key (aref b j)) language))
      (let* ((last (car (last aligned)))
             (x (if last (car last) -1)) (y (if last (cdr last) -1)))
        (if (and (> i x) (= (- i x) (- j y)))
            (nconc aligned (list (cons i j)))
          aligned)))
     ;; Keep the popup flat unless call alignment added a boundary.
     ((and (eq mode 'preview) (equal pairs aligned)) nil)
     (t aligned))))

(defun git-islands-diff-word-parts (l r hyphen preview language)
  "Compare L and R using HYPHEN, returning local display blocks.
Keep PREVIEW gaps flat.  For paired LANGUAGE calls with one missing final LF,
compare the arguments and closing delimiters before the line separator."
  (let* ((nl (git-islands-diff-call-separator-p l r language))
         (a (if nl (string-remove-suffix "\n" l) l))
         (b (if nl (string-remove-suffix "\n" r) r))
         (split (not (or preview nl)))
         (parts (git-islands-word--refine a b (git-islands-word--scan a hyphen)
                                         (git-islands-word--scan b hyphen) split)))
    (if split parts
      (let ((block (git-islands-diff-line-block l r 0 (length l) 0 (length r))))
        (when nl
          (setq parts (nconc parts (list (list (cons (length a) (length l))
                                               (cons (length b) (length r))
                                               (if (= (length a) (length l)) 'git-islands-diff-inserted-word
                                                 'git-islands-diff-removed-word))))))
        (setf (git-islands-diff-block-spans block) parts)
        (list block)))))

(defun git-islands-diff-compare (old new hyphen mode policy &optional language)
  "Compare OLD and NEW for MODE and POLICY using HYPHEN for Lisp words.
Use LANGUAGE for call anchors.  One budget covers all matching passes."
  (when (and (< (+ (length old) (length new)) git-islands-diff-refine-limit)
             (not (and (eq mode 'lines) (eq policy 'exact))))
    (if (and (memq mode '(words split)) (eq policy 'exact)
             (git-islands-diff-single-line-p old) (git-islands-diff-single-line-p new)
             (not (git-islands-diff-call-separator-p old new language)))
        (git-islands-diff-blocks old new hyphen)
      (let ((git-islands-word--remaining git-islands-word--work-limit)
            (git-islands-diff-refine-deadline
             (min (+ (float-time) 0.05) (or git-islands-diff-refine-deadline most-positive-fixnum))))
        (catch 'git-islands-word-limit
          (save-match-data
            (git-islands-word--check)
            (let ((a (git-islands-diff-lines old)) (b (git-islands-diff-lines new))
                  (x 0) (y 0) (count 0) blocks)
              (when (>= (+ (length a) (length b)) 400) (throw 'git-islands-word-limit nil))
              (cl-labels
                  ((emit (block)
                     (git-islands-word--check)
                     (when (or (not (eq policy 'exact)) (eq mode 'characters))
                       (git-islands-diff-adjust-block block old new mode policy))
                     (when (> (cl-incf count (length (git-islands-diff-block-spans block)))
                              git-islands-word--span-limit)
                       (throw 'git-islands-word-limit nil))
                     (push block blocks))
                   (gap (u v)
                     (when (or (< x u) (< y v))
                       (if (or (eq mode 'preview)
                               (and (< x u) (< y v) (memq mode '(words split))))
                           (dolist (part (git-islands-diff-word-parts
                                          (substring old x u) (substring new y v)
                                          hyphen (eq mode 'preview) language))
                             (emit (git-islands-diff-shift-block part x y)))
                         (emit (git-islands-diff-line-block old new x u y v))))
                     (setq x u y v)))
                (dolist (pair (git-islands-diff-anchors
                               a b policy language mode
                               (not (eq (string-suffix-p "\n" old) (string-suffix-p "\n" new)))))
                  (let ((l (aref a (car pair))) (r (aref b (cdr pair))))
                    (gap (git-islands-word-start l) (git-islands-word-start r))
                    (let ((u (git-islands-word-end l)) (v (git-islands-word-end r)))
                      ;; In a flat popup an extra line owns its separator.
                      ;; Keep the closing parens paired even when one side
                      ;; has no LF after its final call.
                      (when (eq mode 'preview)
                        (cond ((and (< u (length old)) (= v (length new))
                                    (/= (aref new (1- v)) ?\n))
                               (cl-decf u))
                              ((and (< v (length new)) (= u (length old))
                                    (/= (aref old (1- u)) ?\n))
                               (cl-decf v))))
                      (gap u v))))
                (gap (length old) (length new)))
              (git-islands-word--check)
              (if (eq mode 'preview)
                  (mapcan #'git-islands-diff-block-spans (nreverse blocks))
                (nreverse blocks)))))))))

(provide 'git-islands-diff-policy)
;;; git-islands-diff-policy.el ends here
