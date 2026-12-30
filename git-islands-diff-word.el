;;; git-islands-diff-word.el --- Word differences within a hunk -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Emacs Lisp adaptation of the two-way DEFAULT comparison in JetBrains'
;; intellij-community, platform/util/diff (ByWordRt, ChunkOptimizer,
;; TrimUtil, LineFragmentSplitter and MyersLCS, revision
;; 16581f570fd5d5301e8c0347f1a628ecfbaa6e83).
;; Copyright JetBrains s.r.o. and contributors, Apache License 2.0.
;; Here all offsets count Emacs characters.  Bound work in both the word
;; and punctuation passes and leave the line colors alone on exhaustion.

;;; Code:

(require 'cl-lib)

(defconst git-islands-diff-refine-limit 24000
  "Character budget for refining a single change.")

(defvar git-islands-diff-refine-deadline nil
  "Latest time in seconds for refining the current batch of hunks.")

;; These are independent of the character cap used by syntax highlighting.
;; Limit token vectors, diagonal search and the number of overlay pairs.
(defconst git-islands-word--token-limit 4096)
(defconst git-islands-word--work-limit 32000)
(defconst git-islands-word--span-limit 512)
(defvar git-islands-word--remaining nil)

(defun git-islands-word--check (&optional cost)
  "Charge COST units to this hunk, abandoning the whole result if too large."
  (when (or (< (cl-decf git-islands-word--remaining (or cost 1)) 0)
            (> (float-time) git-islands-diff-refine-deadline))
    (throw 'git-islands-word-limit nil)))

(cl-defstruct (git-islands-word (:constructor git-islands-word--make (key start end)))
  key start end)

(defun git-islands-word--letter-p (c)
  "Whether C belongs to a run of identifier characters."
  (if (< c 128)
      (or (<= ?a c ?z) (<= ?A c ?Z) (<= ?0 c ?9) (= c ?_)
          (and (< c 32) (/= c ?\n) (/= c ?\t)) (= c 127))
    (let ((category (get-char-code-property c 'general-category)))
      (or (eq category 'Nd)
          (and (< c #x10000)
               (not (memq (aref char-script-table c) '(han kana thai javanese)))
               (memq category '(Ll Lu Lt Lm Lo)))))))

(defun git-islands-word--scan (text hyphen)
  "Collect words and newlines of TEXT, skipping horizontal space and punctuation.
HYPHEN joins identifier parts in Lisp, leaving standalone operators alone."
  (let ((i 0) (n (length text)) (count 0) words)
    (while (< i n)
      (let ((start i) (c (aref text i)))
        (cl-incf i)
        (cond
         ((git-islands-word--letter-p c)
          (while (and (< i n)
                      (or (git-islands-word--letter-p (aref text i))
                          (and hyphen (= (aref text i) ?-) (< (1+ i) n)
                               (git-islands-word--letter-p (aref text (1+ i))))))
            (cl-incf i)))
         ((and (< c 128) (/= c ?\n)) (setq start nil)))
        ;; Charge punctuation here too, before collecting delimiter vectors.
        (unless (memq c '(?\s ?\t))
          (when (> (cl-incf count) git-islands-word--token-limit)
            (throw 'git-islands-word-limit nil)))
        (when start
          (push (git-islands-word--make (substring-no-properties text start i) start i)
                words))))
    (vconcat (nreverse words))))

;;;; Linear-space Myers search.  The two frontiers are reused across splits.

(defun git-islands-word--middle (a b x0 x1 y0 y1 forward backward)
  "Find the middle of an edit path in A[X0,X1) and B[Y0,Y1).
FORWARD and BACKWARD hold the furthest x reached on each diagonal.
Return nil for zero or one edit, which can be matched greedily."
  (let* ((n (- x1 x0)) (m (- y1 y0)) (delta (- n m))
         (odd (cl-oddp delta)) (base (1+ m)) (d 0))
    (aset forward (1+ base) 0)
    (aset backward (1+ base) 0)
    (catch 'middle
      (while t
        (git-islands-word--check (+ 2 (* 2 d)))
        ;; Only diagonals with the parity of D are reachable.  For odd
        ;; edit distances the forward search meets the previous backward
        ;; frontier, for even distances the backward search meets this one.
        (let ((low (max (- d) (+ (- m) (logand 1 (+ d m)))))
              (high (min d (- n (logand 1 (+ d n))))))
          (dotimes (direction 2)
            (let* ((back (= direction 1)) (v (if back backward forward))
                   (other (if back forward backward))
                   (radius (if back d (1- d))))
              (cl-loop for k from low to high by 2
                       for p = (+ base k)
                       for x = (if (or (= k low)
                                       (and (< k high) (< (aref v (1- p)) (aref v (1+ p)))))
                                   (aref v (1+ p)) (1+ (aref v (1- p))))
                       for y = (- x k) do
                       (while (and (< x n) (< y m)
                                   (equal (car (aref a (if back (- x1 x 1) (+ x0 x))))
                                          (car (aref b (if back (- y1 y 1) (+ y0 y))))))
                         (cl-incf x) (cl-incf y))
                       (aset v p x)
                       (when (and (if odd (not back) back)
                                  (<= (abs (- delta k)) radius)
                                  (>= (+ x (aref other (+ base (- delta k)))) n))
                         (throw 'middle
                                (when (> (+ d radius) 1)
                                  (if back (cons (- x1 x) (- y1 y))
                                    (cons (+ x0 x) (+ y0 y))))))))))
        (cl-incf d)))))

(defun git-islands-word--common (words start end keys)
  "Index WORDS between START and END whose values occur in KEYS."
  (vconcat (cl-loop for i from start below end
                    for key = (git-islands-word-key (aref words i))
                    when (gethash key keys) collect (cons key i))))

(defun git-islands-word--lcs (a b matches)
  "Prepend the common subsequence of indexed A and B to MATCHES.
Visit later regions first so pushing indices produces source order."
  (let* ((size (+ (length a) (length b) 3))
         (f (make-vector size 0)) (r (make-vector size 0)))
    (cl-labels
        ((walk (i end j stop)
           (when (and (< i end) (< j stop))
             (let ((mid (git-islands-word--middle a b i end j stop f r)))
               (if mid
                   (progn (walk (car mid) end (cdr mid) stop)
                          (walk i (car mid) j (cdr mid)))
                 ;; Greedy forward matching breaks ties on repeated tokens.
                 (let (run)
                   (while (and (< i end) (< j stop))
                     (cond ((equal (car (aref a i)) (car (aref b j)))
                            (push (cons (cdr (aref a i)) (cdr (aref b j))) run)
                            (cl-incf i) (cl-incf j))
                           ((> (- end i) (- stop j)) (cl-incf i))
                           (t (cl-incf j))))
                   (setq matches (nconc (nreverse run) matches))))))))
      (walk 0 (length a) 0 (length b))))
  matches)

(defun git-islands-word--matches (a b)
  "Return increasing pairs of matching token indices in A and B."
  (let ((start 0) (n (length a)) (m (length b)) matches)
    (while (and (< start n) (< start m)
                (equal (git-islands-word-key (aref a start))
                       (git-islands-word-key (aref b start))))
      (cl-incf start))
    (while (and (< start n) (< start m)
                (equal (git-islands-word-key (aref a (1- n)))
                       (git-islands-word-key (aref b (1- m)))))
      (push (cons (cl-decf n) (cl-decf m)) matches))
    ;; Discard values absent from the other side before exploring diagonals.
    (when (and (< start n) (< start m))
      (let ((ak (make-hash-table :test #'equal)) (bk (make-hash-table :test #'equal)))
        (cl-loop for i from start below n do (puthash (git-islands-word-key (aref a i)) t ak))
        (cl-loop for j from start below m do (puthash (git-islands-word-key (aref b j)) t bk))
        (setq matches
              (git-islands-word--lcs (git-islands-word--common a start n bk)
                                     (git-islands-word--common b start m ak)
                                     matches))))
    (while (> start 0)
      (cl-decf start)
      (push (cons start start) matches))
    matches))

;;;; Repeated words can put a break in the middle of an expression.

(defun git-islands-word--boundary-p (text words i)
  "Whether WORDS in TEXT are separated by whitespace at index I."
  (let ((a (aref words (1- i))) (b (aref words i)))
    (or (equal (git-islands-word-key a) "\n")
        (equal (git-islands-word-key b) "\n")
        (string-match-p "[ \t]" (substring text (git-islands-word-end a)
                                          (git-islands-word-start b))))))

(defun git-islands-word--shift (old new a b left right)
  "Move the gap between matching runs LEFT and RIGHT in A and B.
Prefer joining runs completely, then a word boundary in OLD or NEW.
Each run holds the two start indices and a common length."
  (pcase-let* ((`(,i ,j ,n) left) (`(,x ,y ,m) right)
               (u (+ i n)) (v (+ j n)) (first (= u x)))
    (if (not (or first (= v y))) 0
      (let ((words (if first a b)) (text (if first old new))
            (at (if first x y)) (f 0) (r 0))
        (while (and (< f m) (equal (git-islands-word-key (aref a (+ u f)))
                                    (git-islands-word-key (aref b (+ v f)))))
          (cl-incf f))
        (while (and (< r n) (equal (git-islands-word-key (aref a (- x r 1)))
                                    (git-islands-word-key (aref b (- y r 1)))))
          (cl-incf r))
        (cond ((= f m) m)
              ((= r n) (- n))
              ((or (= 0 f r) (git-islands-word--boundary-p text words at)) 0)
              (t (or (cl-loop for k from 1 to f
                              when (git-islands-word--boundary-p text words (+ at k)) return k)
                     (cl-loop for k from 1 to r
                              when (git-islands-word--boundary-p text words (- at k)) return (- k))
                     0)))))))

(defun git-islands-word--runs (old new a b)
  "Coalesce matching words of OLD and NEW in token vectors A and B."
  (let ((pairs (git-islands-word--matches a b)) runs)
    (while pairs
      (let* ((pair (pop pairs)) (i (car pair)) (j (cdr pair)) (n 1))
        (while (and pairs (= (+ i n) (caar pairs)) (= (+ j n) (cdar pairs)))
          (pop pairs) (cl-incf n))
        ;; Joining two runs may expose another possible join to the left.
        (let ((joining t))
          (while (and joining runs)
            (pcase-let* ((`(,x ,y ,m) (car runs))
                         (shift (git-islands-word--shift old new a b (car runs) (list i j n))))
              (cond ((= shift n)
                     (pop runs) (setq i x j y) (cl-incf n m))
                    ((= shift (- m))
                     (pop runs) (cl-decf i m) (cl-decf j m) (cl-incf n m))
                    (t (setq joining nil)
                       (setcar runs (list x y (+ m shift)))
                       (cl-incf i shift) (cl-incf j shift) (cl-decf n shift))))))
        (push (list i j n) runs)))
    (nreverse runs)))

;;;; Match punctuation only at the edges of unmatched words.

(defun git-islands-word--punctuation (text start end)
  "Collect punctuation between START and END in a word-free gap of TEXT."
  (let (marks)
    (cl-loop for i from start below end for c = (aref text i)
             unless (memq c '(?\s ?\t))
             do (push (git-islands-word--make c i (1+ i)) marks))
    (nreverse marks)))

(defun git-islands-word--edges (text words from to start end)
  "Collect delimiters around unmatched WORDS[FROM,TO) in TEXT[START,END).
Use explicit character bounds so a leading delimiter in the next block
cannot match one in the previous block."
  (if (= from to)
      (list (git-islands-word--punctuation text start end))
    (list (git-islands-word--punctuation text start (git-islands-word-start (aref words from)))
          (git-islands-word--punctuation text (git-islands-word-end (aref words (1- to))) end))))

(defun git-islands-word--delimiters (left right emit)
  "Call EMIT for matching delimiters on the LEFT and RIGHT edges.
With unmatched words on only one side compare both its edges together."
  ;; In an asymmetric gap, put the contiguous side first so ambiguous
  ;; punctuation is resolved the same way for deletions and insertions.
  (let ((flip (and (cdr left) (not (cdr right)))))
    (when flip (cl-rotatef left right))
    (if (cdr left)
        (progn
          (git-islands-word--delimiters (list (car left)) (list (car right)) emit)
          (git-islands-word--delimiters (cdr left) (cdr right) emit))
      (when (and (car left) (or (car right) (cadr right)))
        (let ((a (vconcat (car left))) (b (vconcat (car right) (cadr right))))
          (dolist (pair (git-islands-word--matches a b))
            (let ((x (aref a (car pair))) (y (aref b (cdr pair))))
              (if flip (funcall emit y x) (funcall emit x y)))))))))

;;;; Display blocks within a single Git hunk

(cl-defstruct git-islands-diff-block
  "Paired half-open character ranges and raw SPANS, all relative to the hunk."
  left right spans left-lines right-lines whitespace-only ignored)

(defun git-islands-word--same-content (old x u new y v)
  "Compare OLD[X,U) and NEW[Y,V) ignoring spaces, tabs and newlines."
  (catch 'result
    (while t
      (while (and (< x u) (memq (aref old x) '(?\s ?\t ?\n))) (cl-incf x))
      (while (and (< y v) (memq (aref new y) '(?\s ?\t ?\n))) (cl-incf y))
      (when (or (= x u) (= y v)) (throw 'result (and (= x u) (= y v))))
      (unless (= (aref old x) (aref new y)) (throw 'result nil))
      (cl-incf x) (cl-incf y))))

(defun git-islands-word--newline-p (words i)
  "Whether token I of WORDS is a newline."
  (equal (git-islands-word-key (aref words i)) "\n"))

(defun git-islands-word--split (old new a b runs)
  "Return exclusive token and character ends of display blocks in OLD and NEW.
A and B are their tokens.  Split matching RUNS at shared line boundaries,
then coalesce weak matches as in IntelliJ's LineFragmentSplitter."
  (let ((i 0) (j 0) (x 0) (y 0) matched ends
        pending-match pending-words pending-space)
    (cl-labels
        ((bol (tokens k) (or (zerop k) (git-islands-word--newline-p tokens (1- k))))
         (offset (tokens k) (if (zerop k) 0 (git-islands-word-end (aref tokens (1- k)))))
         (words-p (tokens start end)
           (cl-loop for k from start below end
                    thereis (not (git-islands-word--newline-p tokens k))))
         (cut (u v end1 end2)
           (when (or (/= x end1) (/= y end2))
             (git-islands-word--check)
             (let ((words (or (words-p a i u) (words-p b j v)))
                   (space (git-islands-word--same-content old x end1 new y end2)))
               ;; The pending block is always the head of ENDS.
               (when (and ends (or (not (or pending-match matched))
                                   (and pending-space space)
                                   (not (and pending-words words))))
                 (pop ends)
                 (setq matched (or pending-match matched)
                       words (or pending-words words)
                       space (and pending-space space)))
               (push (list u v end1 end2) ends)
               (setq pending-match matched pending-words words pending-space space
                     i u j v x end1 y end2)))
           (setq matched nil)))
      (pcase-dolist (`(,start1 ,start2 ,n) runs)
        (git-islands-word--check)
        (dotimes (k n)
          (let ((u (+ start1 k)) (v (+ start2 k)))
            (if (git-islands-word--newline-p a u)
                (cut (1+ u) (1+ v) (offset a (1+ u)) (offset b (1+ v)))
              (when (and (bol a u) (bol b v))
                (cut u v (offset a u) (offset b v)))
              (setq matched t)))))
      (cut (length a) (length b) (length old) (length new)))
    (nreverse ends)))

(defun git-islands-word--lines (text start end)
  "Count lines in TEXT from START to END, including an unterminated line."
  (+ (cl-count ?\n text :start start :end end)
     (if (and (< start end) (/= (aref text (1- end)) ?\n)) 1 0)))

(defun git-islands-word--refine (old new a b split)
  "Compute OLD and NEW differences from token vectors A and B.
With SPLIT, return blocks with hunk-relative spans.  Otherwise return
flat popup spans.  Both paths consume one match sequence and budget."
  (let* ((runs (git-islands-word--runs old new a b))
         (ends (when split (git-islands-word--split old new a b runs)))
         (i 0) (j 0) (x 0) (y 0) (count 0) spans blocks)
    (cl-labels
        ((gap (u v)
           ;; DEFAULT aligns the shared suffix first, including indentation.
           (while (and (< x u) (< y v) (memq (aref old (1- u)) '(?\s ?\t ?\n))
                       (= (aref old (1- u)) (aref new (1- v))))
             (cl-decf u) (cl-decf v))
           (while (and (< x u) (< y v) (memq (aref old x) '(?\s ?\t ?\n))
                       (= (aref old x) (aref new y)))
             (cl-incf x) (cl-incf y))
           (when (or (< x u) (< y v))
             (when (> (cl-incf count) git-islands-word--span-limit)
               (throw 'git-islands-word-limit nil))
             (push (list (cons x u) (cons y v)
                         (cond ((= x u) 'git-islands-diff-inserted-word)
                               ((= y v) 'git-islands-diff-removed-word)
                               (t 'git-islands-diff-word))) spans)))
         (equal-token (l r)
           (gap (git-islands-word-start l) (git-islands-word-start r))
           (setq x (git-islands-word-end l) y (git-islands-word-end r)))
         (between (u v end1 end2)
           (git-islands-word--delimiters (git-islands-word--edges old a i u x end1)
                                         (git-islands-word--edges new b j v y end2) #'equal-token))
         (finish (u v end1 end2)
           (between u v end1 end2)
           (gap end1 end2)
           (when split
             (let ((l (if blocks (cdr (git-islands-diff-block-left (car blocks))) 0))
                   (r (if blocks (cdr (git-islands-diff-block-right (car blocks))) 0)))
               (push (make-git-islands-diff-block
                      :left (cons l end1) :right (cons r end2) :spans (nreverse spans)
                      :left-lines (git-islands-word--lines old l end1)
                      :right-lines (git-islands-word--lines new r end2)
                      :whitespace-only (git-islands-word--same-content old l end1 new r end2))
                     blocks))
             (setq spans nil i u j v x end1 y end2))))
      (pcase-dolist (`(,u ,v ,n) runs)
        (git-islands-word--check n)
        (dotimes (k n)
          ;; A single run can contain both a newline and the next first word.
          (while (and ends (<= (caar ends) (+ u k)) (<= (cadar ends) (+ v k)))
            (apply #'finish (pop ends)))
          (let ((l (aref a (+ u k))) (r (aref b (+ v k))))
            (between (+ u k) (+ v k) (git-islands-word-start l) (git-islands-word-start r))
            (equal-token l r))
          (setq i (+ u k 1) j (+ v k 1))))
      (if split
          (progn
            (dolist (end ends) (apply #'finish end))
            (nreverse blocks))
        (finish (length a) (length b) (length old) (length new))
        (nreverse spans)))))

(defun git-islands-word--compare (old new hyphen split)
  "Compare OLD to NEW with HYPHEN handling and optional display block SPLIT."
  (when (and (< (+ (length old) (length new)) git-islands-diff-refine-limit)
             (not (equal old new)))
    (let ((git-islands-word--remaining git-islands-word--work-limit)
          (git-islands-diff-refine-deadline
           (min (+ (float-time) 0.05) (or git-islands-diff-refine-deadline most-positive-fixnum))))
      (catch 'git-islands-word-limit
        (git-islands-word--check)
        (when (< (+ (cl-count ?\n old) (cl-count ?\n new)) 400)
          (save-match-data
            (let ((a (git-islands-word--scan old hyphen))
                  (b (git-islands-word--scan new hyphen)))
              (git-islands-word--check)
              (prog1 (git-islands-word--refine old new a b split)
                (git-islands-word--check)))))))))

(defun git-islands-diff-spans (old new hyphen)
  "Return (OLD-SPAN NEW-SPAN FACE) entries for a whole OLD to NEW hunk.
Each span is a zero-based half-open character range.  HYPHEN permits
Lisp symbols.  Return nil on exhaustion before installing any overlays."
  (git-islands-word--compare old new hyphen nil))

(defun git-islands-diff-blocks (old new hyphen)
  "Return display blocks within one OLD to NEW hunk, or nil on exhaustion.
HYPHEN permits embedded hyphens in Lisp symbols."
  (git-islands-word--compare old new hyphen t))

(provide 'git-islands-diff-word)
;;; git-islands-diff-word.el ends here
