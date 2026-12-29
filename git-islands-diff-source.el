;;; git-islands-diff-source.el --- Byte-preserving diff inputs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; Keep Git object bytes separate from the editor's decoded text.  To change
;; one hunk, generate a Git binary patch between the exact index blob and
;; the proposed blob.  Even for text, this makes Git check the complete
;; preimage under its own index lock, including both ends of the file.

;;; Code:

(require 'git-islands-core)
(require 'cl-lib)
(require 'subr-x)

(cl-defstruct git-islands-index-entry mode oid bytes text coding)

(defun git-islands-diff-bytes (root status &rest args)
  "Run Git ARGS in ROOT, returning bytes only on expected exit STATUS."
  (let ((default-directory root)
        (coding-system-for-read 'no-conversion)
        (coding-system-for-write 'utf-8-unix)
        (cmd (apply #'git-islands-command args)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (unless (equal status (apply #'process-file (car cmd) nil '(t nil) nil (cdr cmd)))
        (user-error "Git failed to %s in %s" (car args) root))
      (buffer-string))))

(defun git-islands-diff-decode (bytes &optional coding)
  "Return (TEXT . CODING) for losslessly decoded BYTES."
  (when (string-search "\0" bytes)
    (user-error "Binary files are not supported in the text viewer"))
  (let* ((base (if (or (not coding) (memq (coding-system-base coding)
                                           '(undecided no-conversion raw-text)))
                   (detect-coding-string bytes t)
                 coding))
         (codec (coding-system-change-eol-conversion
                 (if (memq (coding-system-base base) '(undecided raw-text no-conversion))
                     'utf-8 base)
                 (cond ((string-search "\r\n" bytes) 'dos)
                       ((string-search "\n" bytes) 'unix)
                       ;; No separator yet.  Use the working file's EOL.
                       ((and coding (eq (coding-system-eol-type coding) 1)) 'dos)
                       (t 'unix))))
         (text (decode-coding-string bytes codec)))
    (when (or (string-search "\r" text)
              (string-match-p "[\x3fff80-\x3fffff]" text)
              (not (equal bytes (encode-coding-string text codec))))
      (user-error "Unsupported encoding or mixed line endings"))
    (cons text codec)))

(defun git-islands-diff-read-version (root rev path coding)
  "Return (TEXT . CODING) for PATH at REV, using nil coding for display only."
  (if (not rev) (cons "" 'utf-8-unix)
    (let* ((object (concat (if (equal rev "") ":0" rev) ":" path))
           (bytes (git-islands-diff-bytes root 0 "cat-file" "blob" object)))
      (condition-case nil
          (git-islands-diff-decode bytes coding)
        (user-error
         ;; A past revision need not use the worktree's encoding.  Never
         ;; use a best-effort rendering as input to a write operation.
         (when (string-search "\0" bytes)
           (user-error "Binary files are not supported in the text viewer"))
         (cons (string-replace "\r\n" "\n" (decode-coding-string bytes 'undecided-unix))
               nil))))))

(defun git-islands-diff-index (root path coding)
  "Read the single regular stage-zero entry for PATH in ROOT using CODING."
  (let ((entry (git-islands-diff-bytes root 0 "--literal-pathspecs" "ls-files"
                                      "--stage" "-z" "--" path)))
    (unless (string-match "\\`\\(100644\\|100755\\) \\([0-9a-f]+\\) 0\t[^\0]+\0\\'" entry)
      (user-error "No unique regular index entry for %s" path))
    (let* ((mode (match-string 1 entry))
           (oid (match-string 2 entry))
           (bytes (git-islands-diff-bytes root 0 "cat-file" "blob" oid))
           (decoded (git-islands-diff-decode bytes coding)))
      (make-git-islands-index-entry :mode mode :oid oid :bytes bytes
                                    :text (car decoded) :coding (cdr decoded)))))

(defun git-islands-diff-write-bytes (file bytes)
  "Write literal BYTES to a private temporary FILE."
  (let ((coding-system-for-write 'no-conversion)
        (file-name-handler-alist nil)
        (write-region-annotate-functions nil))
    (make-directory (file-name-directory file) t)
    (write-region bytes nil file nil 'silent)))

(defun git-islands-diff-apply-index (root path entry text)
  "Apply TEXT only to the exact index ENTRY for PATH in ROOT."
  (when (or (file-name-absolute-p path)
            (member ".." (split-string path "/"))
            (member "." (split-string path "/"))
            (file-remote-p root))
    (user-error "Expected a local repository-relative path"))
  ;; Never bypass a repository's clean filter or encode a working-tree
  ;; representation as if it were the canonical blob.
  (let ((attrs (split-string (git-islands-diff-bytes
                              root 0 "--literal-pathspecs" "check-attr" "-z"
                              "filter" "working-tree-encoding" "ident" "--" path) "\0" t)))
    (unless (and (length= attrs 9)
                 (cl-every (lambda (i) (member (nth i attrs) '("unspecified" "unset")))
                           '(2 5 8)))
      (user-error "Use Git to stage files with custom content conversions")))
  (let* ((coding (git-islands-index-entry-coding entry))
         (bytes (encode-coding-string text coding))
         (dir (file-name-as-directory (make-temp-file "islands-index-" t)))
         (attributes (expand-file-name "attributes" dir))
         (patch (expand-file-name "change.patch" dir))
         (old (concat "a/" path))
         (new (concat "b/" path)))
    (unwind-protect
        (progn
          (unless (equal text (car (git-islands-diff-decode bytes coding)))
            (user-error "Cannot represent this change with %s" coding))
          (git-islands-diff-write-bytes attributes "* -diff\n")
          (git-islands-diff-write-bytes (expand-file-name old dir)
                                        (git-islands-index-entry-bytes entry))
          (git-islands-diff-write-bytes (expand-file-name new dir) bytes)
          (let ((delta (git-islands-diff-bytes
                        dir 1 "-c" (concat "core.attributesFile=" attributes)
                        "-c" "core.quotePath=true" "-c" "core.autocrlf=false"
                        "diff" "--no-index" "--binary" "--no-ext-diff" "--no-textconv"
                        "--no-color" "--no-renames" "--no-prefix" "--" old new)))
            (unless (and (string-search "\nGIT binary patch\n" delta)
                         (string-search (concat "\nindex " (git-islands-index-entry-oid entry)
                                                "..") delta))
              (user-error "Cannot verify the index patch for %s" path))
            (git-islands-diff-write-bytes patch delta))
          (unless (equal entry (git-islands-diff-index root path coding))
            (user-error "Index changed, reopen the comparison"))
          (git-islands-diff-bytes root 0 "apply" "--cached" "--whitespace=nowarn" "-p1" patch)
          (let ((actual (git-islands-diff-index root path coding)))
            (unless (and (equal bytes (git-islands-index-entry-bytes actual))
                         (equal (git-islands-index-entry-mode entry)
                                (git-islands-index-entry-mode actual)))
              (user-error "Index changed after applying, inspect %s before retrying" path))))
      (delete-directory dir t))))

(provide 'git-islands-diff-source)
;;; git-islands-diff-source.el ends here
