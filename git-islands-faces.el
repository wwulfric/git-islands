;;; git-islands-faces.el --- Colors of changed files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 haidao
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:
;; How IntelliJ colors a file by its change, shared by the project sidebar
;; and the Git tool windows.

;;; Code:

(defgroup git-islands nil
  "IntelliJ-style Git tool windows."
  :group 'tools)

(defface git-islands-modified
  '((((background dark)) :foreground "#6F9FFF")
    (t :foreground "#2F6BD8"))
  "Files modified since HEAD, as in IntelliJ's Changes view."
  :group 'git-islands)

(defface git-islands-added
  '((((background dark)) :foreground "#73BD79")
    (t :foreground "#1F7A35"))
  "Files new in the index."
  :group 'git-islands)

(defface git-islands-deleted
  '((((background dark)) :foreground "#868A91")
    (t :foreground "#6C707E"))
  "Files deleted since HEAD."
  :group 'git-islands)

(defface git-islands-untracked
  '((((background dark)) :foreground "#D5756C")
    (t :foreground "#B8423A"))
  "Files Git does not track."
  :group 'git-islands)

(defface git-islands-conflict
  '((((background dark)) :foreground "#F75464")
    (t :foreground "#D21A1A"))
  "Files with unresolved merge conflicts."
  :group 'git-islands)

(defface git-islands-message-text
  '((t :inherit fixed-pitch))
  "Monospace text of the commit message editor."
  :group 'git-islands)

(defface git-islands-message-placeholder
  '((t :inherit (shadow git-islands-message-text)))
  "Placeholder text in an empty commit message editor."
  :group 'git-islands)

(defface git-islands-message-rule
  '((((background dark)) :foreground "#393B40")
    (t :foreground "#E4E7EB"))
  "Subtle divider rule around the commit message editor."
  :group 'git-islands)

(defface git-islands-message-footer
  '((((background dark))
     :inherit tool-islands-font :height 1.0 :weight normal
     :overline "#393B40" :underline nil :box nil :inverse-video nil)
    (t
     :inherit tool-islands-font :height 1.0 :weight normal
     :overline "#E4E7EB" :underline nil :box nil :inverse-video nil))
  "Mode-line bar holding the commit message panel's action buttons."
  :group 'git-islands)

(defface git-islands-message-button
  '((((background dark))
     :inherit tool-islands-text :foreground "#DFE1E5" :background "#2B2D30"
     :box (:line-width 1 :color "#5A5D63"))
    (t
     :inherit tool-islands-text :foreground "#333333" :background "#FFFFFF"
     :box (:line-width 1 :color "#C7CBD1")))
  "Outlined action button in the commit message footer."
  :group 'git-islands)

(defface git-islands-message-primary-button
  '((t :inherit git-islands-message-button))
  "Primary outlined action button in the commit message footer."
  :group 'git-islands)

(defun git-islands-change-face (change)
  "Return the face of a file that changed as CHANGE."
  (pcase change
    ('added 'git-islands-added)
    ('deleted 'git-islands-deleted)
    ('untracked 'git-islands-untracked)
    ('conflict 'git-islands-conflict)
    (_ 'git-islands-modified)))

(provide 'git-islands-faces)
;;; git-islands-faces.el ends here
