;;; lispm-writtingwell-ui.el --- WritingWell UI built on lispm-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (lispm-ui "0.14.5"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; User interface layer for `lispm-writtingwell', composed from `lispm-ui':
;; - `lispm-ui-split' (with `top' and `right' panes) for the 3-pane layout.
;; - `lispm-ui-annotate' for red (`danger') lexical overlays and yellow
;;   (`warning') syntax overlays with priority-ordered hit-testing.
;; - `lispm-ui-view-mode', `lispm-ui-badge', `lispm-ui-banner',
;;   `lispm-ui-empty-state', `lispm-ui-spinner-frame', and
;;   `lispm-ui-insert-button' for the top-left AI suggestions pane.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-view)
(require 'lispm-ui-layout)
(require 'lispm-ui-feedback)
(require 'lispm-ui-controls-extra)
(require 'lispm-ui-annotate)
(require 'lispm-writtingwell-model)

(defcustom lispm-writtingwell-suggestions-height-ratio 0.33
  "Fraction of the left column height used by the top-left suggestions pane."
  :type 'float
  :group 'lispm-writtingwell)

(defcustom lispm-writtingwell-preview-width-ratio 0.48
  "Fraction of the frame width used by the right-hand preview pane."
  :type 'float
  :group 'lispm-writtingwell)

(define-derived-mode lispm-writtingwell-suggestions-mode lispm-ui-view-mode "WW-AI"
  "Major mode for the top-left WritingWell AI suggestions pane."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

;;; Overlay management via `lispm-ui-annotate'

(defun lispm-writtingwell-ui--issue-tone (issue)
  "Return semantic `lispm-ui-annotate' tone for ISSUE."
  (if (lispm-writtingwell-word-issue-p issue) 'danger 'warning))

(defun lispm-writtingwell-ui--issue-tooltip (issue)
  "Return hover tooltip text for ISSUE."
  (let ((label (if (lispm-writtingwell-word-issue-p issue) "Word" "Syntax"))
        (fixes (string-join (lispm-writtingwell-issue-fixes issue) " / "))
        (gloss (lispm-writtingwell-issue-gloss issue)))
    (string-trim
     (format "[%s] %s%s"
             label
             (if (string-empty-p fixes) "" (format "-> %s  " fixes))
             gloss))))

(defun lispm-writtingwell-ui-clear-overlays (editor-buf &optional sentence-hash)
  "Remove WritingWell annotations in EDITOR-BUF (or only SENTENCE-HASH)."
  (lispm-ui-annotate-clear editor-buf sentence-hash))

(defun lispm-writtingwell-ui-prune-overlays (editor-buf active-hashes)
  "Remove stale annotations in EDITOR-BUF not present in ACTIVE-HASHES."
  (lispm-ui-annotate-prune-groups editor-buf active-hashes))

(defun lispm-writtingwell-ui-apply-sentence-issues (editor-buf sentence-hash issues)
  "Replace annotations for SENTENCE-HASH in EDITOR-BUF with ISSUES."
  (lispm-ui-annotate-set-group
   editor-buf sentence-hash
   (mapcar
    (lambda (issue)
      (list :start (lispm-writtingwell-issue-start issue)
            :end (lispm-writtingwell-issue-end issue)
            :tone (lispm-writtingwell-ui--issue-tone issue)
            :priority (if (lispm-writtingwell-word-issue-p issue) 20 10)
            :tooltip (lispm-writtingwell-ui--issue-tooltip issue)
            :data issue))
    issues)))

(defun lispm-writtingwell-ui--annotation-to-issue (editor-buf ann)
  "Extract a live-bounded `lispm-writtingwell-issue' from ANN in EDITOR-BUF."
  (when (and (lispm-ui-annotation-p ann)
             (lispm-writtingwell-issue-p (lispm-ui-annotation-data ann)))
    (let ((issue (lispm-ui-annotation-data ann))
          (beg (lispm-ui-annotation-start ann))
          (end (lispm-ui-annotation-end ann)))
      (lispm-writtingwell-issue-create
       :kind (lispm-writtingwell-issue-kind issue)
       :span (with-current-buffer editor-buf
               (buffer-substring-no-properties beg end))
       :fixes (lispm-writtingwell-issue-fixes issue)
       :gloss (lispm-writtingwell-issue-gloss issue)
       :start beg
       :end end))))

(defun lispm-writtingwell-ui-issue-at (editor-buf pos)
  "Return the highest-priority `lispm-writtingwell-issue' at POS in EDITOR-BUF."
  (when-let* ((ann (lispm-ui-annotate-at editor-buf pos)))
    (lispm-writtingwell-ui--annotation-to-issue editor-buf ann)))

(defun lispm-writtingwell-ui-all-issues (editor-buf)
  "Return all live issues in EDITOR-BUF sorted by buffer start position."
  (seq-keep (lambda (ann) (lispm-writtingwell-ui--annotation-to-issue editor-buf ann))
            (lispm-ui-annotate-all editor-buf)))

(defun lispm-writtingwell-ui-replace-span (editor-buf start end replacement)
  "Replace region [START, END) in EDITOR-BUF with REPLACEMENT."
  (lispm-ui-annotate-replace editor-buf start end replacement))

;;; Suggestions pane rendering via `lispm-ui' primitives

(defun lispm-writtingwell-ui--insert-action-btn (label variant editor-buf start end replacement on-apply)
  "Insert a VARIANT `lispm-ui' button LABEL replacing [START, END) in EDITOR-BUF.
Replaces the span with REPLACEMENT and calls ON-APPLY when pressed."
  (lispm-ui-insert-button
   label
   (lambda ()
     (lispm-writtingwell-ui-replace-span editor-buf start end replacement)
     (when (functionp on-apply)
       (funcall on-apply)))
   :variant variant))

(defun lispm-writtingwell-ui--render-issue-selection (sel editor-buf on-apply)
  "Render selected issue SEL for EDITOR-BUF, invoking ON-APPLY after fixes."
  (let* ((issue (lispm-writtingwell-selection-issue sel))
         (word-p (lispm-writtingwell-word-issue-p issue))
         (badge (lispm-ui-badge (if word-p "WORD ERROR" "SYNTAX")
                                :tone (if word-p 'danger 'warning) :dot t))
         (fixes (lispm-writtingwell-issue-fixes issue))
         (gloss (lispm-writtingwell-issue-gloss issue))
         (beg (lispm-writtingwell-issue-start issue))
         (end (lispm-writtingwell-issue-end issue)))
    (insert badge "  "
            (propertize (format "\"%s\"" (lispm-writtingwell-issue-span issue))
                        'face 'lispm-ui-h3)
            "\n")
    (when fixes
      (insert (if word-p "  Correct: " "  Fix: "))
      (let ((first t))
        (dolist (fix fixes)
          (unless first (insert " "))
          (lispm-writtingwell-ui--insert-action-btn
           fix (if first 'primary 'secondary) editor-buf beg end fix on-apply)
          (setq first nil)))
      (insert "\n"))
    (unless (string-empty-p gloss)
      (insert (if word-p "  Gloss:   " "  Note:  ")
              (propertize gloss 'face 'lispm-ui-muted)
              "\n"))))

(defun lispm-writtingwell-ui--render-word-selection (sel editor-buf on-apply)
  "Render synonym selection SEL for EDITOR-BUF, invoking ON-APPLY on replace."
  (let ((word (lispm-writtingwell-selection-word sel))
        (beg (lispm-writtingwell-selection-start sel))
        (end (lispm-writtingwell-selection-end sel))
        (syns (lispm-writtingwell-selection-synonyms sel)))
    (insert (lispm-ui-badge "SYNONYMS" :tone 'info :dot t) "  "
            (propertize (format "\"%s\"" (or word "")) 'face 'lispm-ui-h3)
            "\n")
    (cond
     ((lispm-writtingwell-selection-loading-p sel)
      (insert "  " (lispm-ui-spinner-frame 0 "Looking up synonyms..." 'info) "\n"))
     ((lispm-writtingwell-selection-error-message sel)
      (insert (lispm-ui-banner (lispm-writtingwell-selection-error-message sel)
                               :tone 'danger) "\n"))
     ((null syns)
      (insert "  " (propertize "No synonyms found." 'face 'lispm-ui-muted) "\n"))
     (t
      (dolist (syn syns)
        (let ((w (lispm-writtingwell-synonym-word syn))
              (g (lispm-writtingwell-synonym-gloss syn)))
          (insert "  ")
          (lispm-writtingwell-ui--insert-action-btn
           w 'secondary editor-buf beg end w on-apply)
          (unless (string-empty-p g)
            (insert "  " (propertize g 'face 'lispm-ui-muted)))
          (insert "\n")))))))

(defun lispm-writtingwell-ui--render-issue-list (issues editor-buf on-select)
  "Render summary list of ISSUES in EDITOR-BUF, invoking ON-SELECT on click."
  (insert "\n" (lispm-ui-divider :width 48) "\n"
          (propertize (format "Document Issues (%d)" (length issues))
                      'face 'lispm-ui-h4)
          "\n")
  (if (null issues)
      (insert "  " (propertize "No issues detected. Click any word for synonyms."
                               'face 'lispm-ui-muted)
              "\n")
    (dolist (issue issues)
      (let ((badge (lispm-ui-badge (if (lispm-writtingwell-word-issue-p issue) "RED" "YLW")
                                   :tone (lispm-writtingwell-ui--issue-tone issue)))
            (fix (car (lispm-writtingwell-issue-fixes issue)))
            (beg (lispm-writtingwell-issue-start issue)))
        (insert "  " badge " ")
        (lispm-ui-insert-button
         (lispm-writtingwell-issue-span issue)
         (lambda ()
           (when (and (buffer-live-p editor-buf) (integerp beg))
             (when-let* ((win (get-buffer-window editor-buf t)))
               (set-window-point win beg))
             (when (functionp on-select)
               (funcall on-select issue))))
         :variant 'ghost)
        (when fix
          (insert " -> " (propertize fix 'face 'bold)))
        (insert "\n")))))

(defun lispm-writtingwell-ui-render-suggestions (sug-buf editor-buf plist)
  "Render the top-left suggestions pane SUG-BUF for EDITOR-BUF.
PLIST keys: `:format', `:provider', `:pending-count', `:selection',
`:status-error', `:on-apply', `:on-select'."
  (when (buffer-live-p sug-buf)
    (let ((format (plist-get plist :format))
          (provider (plist-get plist :provider))
          (pending (or (plist-get plist :pending-count) 0))
          (sel (plist-get plist :selection))
          (status-err (plist-get plist :status-error))
          (on-apply (plist-get plist :on-apply))
          (on-select (plist-get plist :on-select))
          (issues (lispm-writtingwell-ui-all-issues editor-buf)))
      (with-current-buffer sug-buf
        (unless (derived-mode-p 'lispm-writtingwell-suggestions-mode)
          (lispm-writtingwell-suggestions-mode))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (setq-local header-line-format
                      (format " WritingWell AI [%s | %s]%s"
                              (or format 'markdown)
                              (or provider 'local)
                              (if (> pending 0)
                                  (format "  analyzing (%d)..." pending)
                                "")))
          (when status-err
            (insert (lispm-ui-banner status-err :tone 'warning) "\n\n"))
          (pcase (and sel (lispm-writtingwell-selection-kind sel))
            ('issue
             (lispm-writtingwell-ui--render-issue-selection sel editor-buf on-apply))
            ('word
             (lispm-writtingwell-ui--render-word-selection sel editor-buf on-apply))
            (_
             (insert (propertize "Click a red word for correction & definition, "
                                 'face 'lispm-ui-muted)
                     (propertize "a yellow phrase for grammar fix, "
                                 'face 'lispm-ui-muted)
                     (propertize "or any word for synonyms.\n"
                                 'face 'lispm-ui-muted))))
          (lispm-writtingwell-ui--render-issue-list issues editor-buf on-select)
          (goto-char (point-min)))))))

;;; 3-pane window layout via `lispm-ui-split'

(defun lispm-writtingwell-ui-setup-layout (editor-buf sug-buf preview-buf)
  "Arrange the 3-pane WritingWell layout via `lispm-ui-split'.
Left column: SUG-BUF (`top') above EDITOR-BUF (`main').
Right column: PREVIEW-BUF (`right').  Returns the `lispm-ui-split' controller."
  (delete-other-windows)
  (let* ((main-win (selected-window))
         (total-w (window-total-width main-win))
         (total-h (window-total-height main-win))
         (right-w (max 20 (round (* total-w lispm-writtingwell-preview-width-ratio))))
         (top-h (max 6 (round (* total-h lispm-writtingwell-suggestions-height-ratio))))
         (split (lispm-ui-split-create
                 :main-window main-win
                 :right-width right-w
                 :top-height top-h
                 :min-main-width 20)))
    (set-window-buffer main-win editor-buf)
    (lispm-ui-split-open split 'right preview-buf right-w)
    (lispm-ui-split-open split 'top sug-buf top-h)
    (select-window main-win)
    split))

(provide 'lispm-writtingwell-ui)
;;; lispm-writtingwell-ui.el ends here
