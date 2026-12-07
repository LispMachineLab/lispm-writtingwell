;;; lispm-writtingwell.el --- Real-time AI writing studio for Org, Markdown, and LaTeX -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (lispm-ui "0.14.5"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; WritingWell (`lispm-writtingwell') is a 3-pane Emacs writing environment:
;;
;;   +-------------------------+---------------------------+
;;   | AI Suggestions (top-L)  |                           |
;;   +-------------------------+   Live Preview (right)    |
;;   | Writing Editor (bot-L)  |   Org / Markdown / LaTeX  |
;;   +-------------------------+---------------------------+
;;
;; - Automatically detects and switches syntax mode between Org, Markdown,
;;   and LaTeX as you write.
;; - Asynchronously analyzes each completed sentence using deterministic
;;   S-expression AI responses to minimize token usage.
;; - Marks lexical/word errors in red (click to see correct words and
;;   definitions in the top-left pane), syntax/grammar errors in yellow
;;   (click to see grammar notes and rewrites), and allows clicking any
;;   unmarked word to inspect context-aware synonyms.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'thingatpt)
(require 'lispm-writtingwell-model)
(require 'lispm-writtingwell-ai)
(require 'lispm-writtingwell-render)
(require 'lispm-writtingwell-ui)

(defgroup lispm-writtingwell nil
  "Real-time AI writing studio for Org, Markdown, and LaTeX."
  :group 'wp
  :prefix "lispm-writtingwell-")

(defcustom lispm-writtingwell-render-delay 0.35
  "Debounce seconds before updating the right-hand live preview."
  :type 'number)

(defcustom lispm-writtingwell-analyze-idle-delay 1.0
  "Idle debounce seconds before re-analyzing modified completed sentences."
  :type 'number)

(defcustom lispm-writtingwell-auto-switch-mode t
  "When non-nil, automatically switch syntax mode based on document content."
  :type 'boolean)

(cl-defstruct (lispm-writtingwell-session
               (:constructor lispm-writtingwell-session-create))
  "Runtime state for one WritingWell editing session."
  (editor-buffer nil)
  (suggestions-buffer nil)
  (preview-buffer nil)
  (split nil)
  (format 'markdown :type symbol)
  (format-locked-p nil :type boolean)
  (analysis-cache (make-hash-table :test #'equal))
  (synonym-cache (make-hash-table :test #'equal))
  (inflight-analyses (make-hash-table :test #'equal))
  (inflight-synonym nil)
  (selection (lispm-writtingwell-selection-create :kind 'none))
  (status-error nil)
  (render-timer nil)
  (analyze-timer nil))

(defvar-local lispm-writtingwell--session nil
  "Active `lispm-writtingwell-session' for the current editor buffer.")

(defvar lispm-writtingwell--switching-mode nil
  "Non-nil while switching major modes inside a WritingWell session.")

(defconst lispm-writtingwell--markdown-font-lock
  '(("^#\\{1,6\\}[ \t]+.*$" . font-lock-function-name-face)
    ("\\*\\*[^*\n]+\\*\\*" . bold)
    ("`[^`\n]+`" . font-lock-constant-face)
    ("^```.*$" . font-lock-comment-face))
  "Lightweight Markdown font-lock rules when `markdown-mode' is not installed.")

;;; Session helpers

(defun lispm-writtingwell--session-live-p (session)
  "Return non-nil if SESSION and its editor buffer are still live."
  (and (lispm-writtingwell-session-p session)
       (buffer-live-p (lispm-writtingwell-session-editor-buffer session))))

(defun lispm-writtingwell--refresh-suggestions (session)
  "Re-render the top-left suggestions buffer for SESSION."
  (when (lispm-writtingwell--session-live-p session)
    (let ((editor-buf (lispm-writtingwell-session-editor-buffer session))
          (sug-buf (lispm-writtingwell-session-suggestions-buffer session)))
      (lispm-writtingwell-ui-render-suggestions
       sug-buf editor-buf
       (list :format (lispm-writtingwell-session-format session)
             :provider (if (functionp lispm-writtingwell-request-function)
                           'custom
                         (lispm-writtingwell-ai-active-provider))
             :pending-count (hash-table-count
                             (lispm-writtingwell-session-inflight-analyses session))
             :selection (lispm-writtingwell-session-selection session)
             :status-error (lispm-writtingwell-session-status-error session)
             :on-apply (lambda ()
                         (when (lispm-writtingwell--session-live-p session)
                           (setf (lispm-writtingwell-session-selection session)
                                 (lispm-writtingwell-selection-create :kind 'none))
                           (lispm-writtingwell--refresh-suggestions session)
                           (lispm-writtingwell--schedule-render session 0.05)))
             :on-select (lambda (issue)
                          (when (lispm-writtingwell--session-live-p session)
                            (setf (lispm-writtingwell-session-selection session)
                                  (lispm-writtingwell-selection-create
                                   :kind 'issue :issue issue))
                            (lispm-writtingwell--refresh-suggestions session))))))))

(defun lispm-writtingwell--apply-major-mode (session format)
  "Switch the editor buffer of SESSION to the major mode for FORMAT."
  (let ((editor-buf (lispm-writtingwell-session-editor-buffer session)))
    (when (buffer-live-p editor-buf)
      (with-current-buffer editor-buf
        (let ((lispm-writtingwell--switching-mode t)
              (pos (point)))
          (pcase format
            ('org (unless (derived-mode-p 'org-mode) (org-mode)))
            ('latex (unless (derived-mode-p 'latex-mode) (latex-mode)))
            ('markdown
             (cond
              ((fboundp 'markdown-mode)
               (unless (derived-mode-p 'markdown-mode)
                 (funcall #'markdown-mode)))
              (t
               (unless (derived-mode-p 'text-mode) (text-mode))
               (font-lock-add-keywords nil lispm-writtingwell--markdown-font-lock)
               (font-lock-flush)))))
          (setq-local lispm-writtingwell--session session)
          (lispm-writtingwell-edit-mode 1)
          (goto-char (min pos (point-max))))))))

(defun lispm-writtingwell--sync-format (session &optional force-mode)
  "Detect document syntax for SESSION and switch mode if changed.
When FORCE-MODE is non-nil, ensure the major mode matches even if unchanged."
  (when (lispm-writtingwell--session-live-p session)
    (with-current-buffer (lispm-writtingwell-session-editor-buffer session)
      (let* ((current (lispm-writtingwell-session-format session))
             (detected (if (or (lispm-writtingwell-session-format-locked-p session)
                               (not lispm-writtingwell-auto-switch-mode))
                           current
                         (lispm-writtingwell-detect-format
                          (buffer-string) (buffer-file-name) current))))
        (when (or force-mode (not (eq detected current)))
          (setf (lispm-writtingwell-session-format session) detected)
          (lispm-writtingwell--apply-major-mode session detected)
          (lispm-writtingwell--refresh-suggestions session))))))

;;; Async sentence analysis pipeline

(defun lispm-writtingwell--prune-stale-overlays (editor-buf active-hashes)
  "Remove overlays in EDITOR-BUF whose sentence hash is not in ACTIVE-HASHES."
  (lispm-writtingwell-ui-prune-overlays editor-buf active-hashes))

(defun lispm-writtingwell--reapply-cached-issues (editor-buf sentence raw-issues)
  "Locate RAW-ISSUES inside SENTENCE and apply overlays in EDITOR-BUF."
  (let ((located (lispm-writtingwell-locate-issues sentence raw-issues)))
    (lispm-writtingwell-ui-apply-sentence-issues
     editor-buf (lispm-writtingwell-sentence-hash sentence) located)))

(defun lispm-writtingwell--analyze-sentence-async (session sentence)
  "Dispatch async AI analysis for SENTENCE in SESSION."
  (let* ((hash (lispm-writtingwell-sentence-hash sentence))
         (inflight (lispm-writtingwell-session-inflight-analyses session))
         (cache (lispm-writtingwell-session-analysis-cache session))
         (editor-buf (lispm-writtingwell-session-editor-buffer session))
         (format (lispm-writtingwell-session-format session)))
    (unless (gethash hash inflight)
      (let ((handle
             (lispm-writtingwell-ai-analyze-sentence
              sentence format
              (lambda (status result)
                (remhash hash inflight)
                (when (lispm-writtingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash hash result cache)
                        (setf (lispm-writtingwell-session-status-error session) nil)
                        (with-current-buffer editor-buf
                          (let ((current-s
                                 (seq-find
                                  (lambda (s)
                                    (equal (lispm-writtingwell-sentence-hash s) hash))
                                  (lispm-writtingwell-split-sentences (buffer-string)))))
                            (when current-s
                              (lispm-writtingwell--reapply-cached-issues
                               editor-buf current-s result)))))
                    (setf (lispm-writtingwell-session-status-error session) result))
                  (lispm-writtingwell--refresh-suggestions session))))))
        (when handle
          (puthash hash handle inflight))
        (lispm-writtingwell--refresh-suggestions session)))))

(defun lispm-writtingwell--analyze-sentences (session &optional include-incomplete)
  "Analyze sentences in SESSION's editor buffer.
By default analyzes only completed sentences; when INCLUDE-INCOMPLETE
is non-nil, analyzes every sentence."
  (when (lispm-writtingwell--session-live-p session)
    (let* ((editor-buf (lispm-writtingwell-session-editor-buffer session))
           (text (with-current-buffer editor-buf (buffer-string)))
           (sentences (lispm-writtingwell-split-sentences text))
           (active-hashes (mapcar #'lispm-writtingwell-sentence-hash sentences))
           (cache (lispm-writtingwell-session-analysis-cache session)))
      (lispm-writtingwell--prune-stale-overlays editor-buf active-hashes)
      (dolist (sentence sentences)
        (when (or include-incomplete
                  (lispm-writtingwell-sentence-complete-p sentence))
          (let* ((hash (lispm-writtingwell-sentence-hash sentence))
                 (cached (gethash hash cache :miss)))
            (if (not (eq cached :miss))
                (lispm-writtingwell--reapply-cached-issues editor-buf sentence cached)
              (lispm-writtingwell--analyze-sentence-async session sentence)))))
      (lispm-writtingwell--refresh-suggestions session))))

;;; Debounced schedulers and edit hooks

(defun lispm-writtingwell--schedule-render (session delay)
  "Schedule preview render for SESSION after DELAY seconds."
  (when-let* ((old (lispm-writtingwell-session-render-timer session)))
    (cancel-timer old))
  (setf (lispm-writtingwell-session-render-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writtingwell--session-live-p session)
             (setf (lispm-writtingwell-session-render-timer session) nil)
             (lispm-writtingwell--sync-format session)
             (let ((text (with-current-buffer
                             (lispm-writtingwell-session-editor-buffer session)
                           (buffer-string))))
               (lispm-writtingwell-render-update
                (lispm-writtingwell-session-preview-buffer session)
                text
                (lispm-writtingwell-session-format session))))))))

(defun lispm-writtingwell--schedule-analyze (session delay)
  "Schedule completed-sentence analysis for SESSION after DELAY seconds."
  (when-let* ((old (lispm-writtingwell-session-analyze-timer session)))
    (cancel-timer old))
  (setf (lispm-writtingwell-session-analyze-timer session)
        (run-with-timer
         delay nil
         (lambda ()
           (when (lispm-writtingwell--session-live-p session)
             (setf (lispm-writtingwell-session-analyze-timer session) nil)
             (lispm-writtingwell--analyze-sentences session nil))))))

(defun lispm-writtingwell--sentence-terminator-p (str)
  "Return non-nil if STR contains sentence-ending punctuation or newline."
  (and (stringp str)
       (string-match-p "[.!?。！？\n]" str)))

(defun lispm-writtingwell--after-change (beg end _old-len)
  "Handle buffer edits between BEG and END in a WritingWell editor buffer."
  (when (and (not lispm-writtingwell--switching-mode)
             (lispm-writtingwell--session-live-p lispm-writtingwell--session))
    (let ((session lispm-writtingwell--session)
          (inserted (if (< beg end)
                        (buffer-substring-no-properties beg end)
                      "")))
      (lispm-writtingwell--schedule-render session lispm-writtingwell-render-delay)
      (lispm-writtingwell--schedule-analyze
       session
       (if (lispm-writtingwell--sentence-terminator-p inserted)
           0.05
         lispm-writtingwell-analyze-idle-delay)))))

;;; Word & issue inspection (click or keyboard)

(defun lispm-writtingwell--inspect-word (session word beg end context)
  "Show synonyms for unmarked WORD at [BEG, END) in SESSION."
  (let* ((key (downcase word))
         (cache (lispm-writtingwell-session-synonym-cache session))
         (cached (gethash key cache :miss)))
    (when-let* ((old (lispm-writtingwell-session-inflight-synonym session)))
      (lispm-writtingwell-ai-cancel old)
      (setf (lispm-writtingwell-session-inflight-synonym session) nil))
    (if (not (eq cached :miss))
        (progn
          (setf (lispm-writtingwell-session-selection session)
                (lispm-writtingwell-selection-create
                 :kind 'word :word word :start beg :end end :synonyms cached))
          (lispm-writtingwell--refresh-suggestions session))
      (setf (lispm-writtingwell-session-selection session)
            (lispm-writtingwell-selection-create
             :kind 'word :word word :start beg :end end :loading-p t))
      (lispm-writtingwell--refresh-suggestions session)
      (let ((handle
             (lispm-writtingwell-ai-fetch-synonyms
              word context
              (lambda (status result)
                (setf (lispm-writtingwell-session-inflight-synonym session) nil)
                (when (lispm-writtingwell--session-live-p session)
                  (if (eq status :ok)
                      (progn
                        (puthash key result cache)
                        (setf (lispm-writtingwell-session-selection session)
                              (lispm-writtingwell-selection-create
                               :kind 'word :word word :start beg :end end
                               :synonyms result)))
                    (setf (lispm-writtingwell-session-selection session)
                          (lispm-writtingwell-selection-create
                           :kind 'word :word word :start beg :end end
                           :error-message result)))
                  (lispm-writtingwell--refresh-suggestions session))))))
        (setf (lispm-writtingwell-session-inflight-synonym session) handle)))))

(defun lispm-writtingwell-inspect-at-point ()
  "Inspect the issue or unmarked word at point in the suggestions pane.
On a red word error, shows correct words and definition.
On a yellow syntax error, shows grammar note and rewrite.
On an unmarked word, shows synonyms."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let* ((session lispm-writtingwell--session)
         (editor-buf (lispm-writtingwell-session-editor-buffer session))
         (issue (lispm-writtingwell-ui-issue-at editor-buf (point))))
    (if issue
        (progn
          (setf (lispm-writtingwell-session-selection session)
                (lispm-writtingwell-selection-create :kind 'issue :issue issue))
          (lispm-writtingwell--refresh-suggestions session))
      (when-let* ((bounds (bounds-of-thing-at-point 'word)))
        (let* ((beg (car bounds))
               (end (cdr bounds))
               (word (buffer-substring-no-properties beg end))
               (context (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))))
          (lispm-writtingwell--inspect-word session word beg end context))))))

(defun lispm-writtingwell-mouse-inspect (event)
  "Move point to clicked EVENT position and inspect the word or issue there."
  (interactive "e")
  (mouse-set-point event)
  (lispm-writtingwell-inspect-at-point))

;;; Interactive commands & minor mode

(defun lispm-writtingwell-analyze-all ()
  "Analyze all sentences in the current WritingWell buffer."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (lispm-writtingwell--analyze-sentences lispm-writtingwell--session t))

(defun lispm-writtingwell-refresh-preview ()
  "Force an immediate re-render of the right-hand preview pane."
  (interactive)
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writtingwell--session))
    (lispm-writtingwell--sync-format session)
    (lispm-writtingwell-render-update
     (lispm-writtingwell-session-preview-buffer session)
     (buffer-string)
     (lispm-writtingwell-session-format session))))

(defun lispm-writtingwell-set-format (format)
  "Set document FORMAT to `org', `markdown', `latex', or `auto'."
  (interactive
   (list (intern (completing-read "Format: " '("auto" "org" "markdown" "latex") nil t))))
  (unless (lispm-writtingwell--session-live-p lispm-writtingwell--session)
    (user-error "Not in an active WritingWell buffer"))
  (let ((session lispm-writtingwell--session))
    (if (eq format 'auto)
        (progn
          (setf (lispm-writtingwell-session-format-locked-p session) nil)
          (lispm-writtingwell--sync-format session t))
      (unless (lispm-writtingwell-valid-format-p format)
        (user-error "Unsupported format: %S" format))
      (setf (lispm-writtingwell-session-format-locked-p session) t)
      (setf (lispm-writtingwell-session-format session) format)
      (lispm-writtingwell--apply-major-mode session format)
      (lispm-writtingwell--refresh-suggestions session))
    (lispm-writtingwell-refresh-preview)))

(defun lispm-writtingwell--teardown-session (session &optional kill-aux-buffers)
  "Cancel all timers and processes owned by SESSION.
When KILL-AUX-BUFFERS is non-nil, kill the suggestions and preview buffers."
  (when (lispm-writtingwell-session-p session)
    (when-let* ((t1 (lispm-writtingwell-session-render-timer session)))
      (cancel-timer t1)
      (setf (lispm-writtingwell-session-render-timer session) nil))
    (when-let* ((t2 (lispm-writtingwell-session-analyze-timer session)))
      (cancel-timer t2)
      (setf (lispm-writtingwell-session-analyze-timer session) nil))
    (maphash (lambda (_k handle) (lispm-writtingwell-ai-cancel handle))
             (lispm-writtingwell-session-inflight-analyses session))
    (clrhash (lispm-writtingwell-session-inflight-analyses session))
    (when-let* ((syn (lispm-writtingwell-session-inflight-synonym session)))
      (lispm-writtingwell-ai-cancel syn)
      (setf (lispm-writtingwell-session-inflight-synonym session) nil))
    (lispm-writtingwell-render-cancel
     (lispm-writtingwell-session-preview-buffer session))
    (lispm-writtingwell-ui-clear-overlays
     (lispm-writtingwell-session-editor-buffer session))
    (when kill-aux-buffers
      (when-let* ((split (lispm-writtingwell-session-split session)))
        (lispm-ui-split-dispose split)
        (setf (lispm-writtingwell-session-split session) nil))
      (dolist (buf (list (lispm-writtingwell-session-suggestions-buffer session)
                         (lispm-writtingwell-session-preview-buffer session)))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(defun lispm-writtingwell--on-editor-kill ()
  "Clean up session resources when the editor buffer is killed."
  (when (and (not lispm-writtingwell--switching-mode)
             (lispm-writtingwell-session-p lispm-writtingwell--session))
    (lispm-writtingwell--teardown-session lispm-writtingwell--session nil)))

(defun lispm-writtingwell-quit ()
  "Quit the active WritingWell session and clean up auxiliary buffers."
  (interactive)
  (when (lispm-writtingwell-session-p lispm-writtingwell--session)
    (let ((session lispm-writtingwell--session))
      (lispm-writtingwell-edit-mode -1)
      (lispm-writtingwell--teardown-session session t)
      (setq-local lispm-writtingwell--session nil))))

(defvar-keymap lispm-writtingwell-edit-mode-map
  :doc "Keymap for `lispm-writtingwell-edit-mode'."
  "<mouse-1>" #'lispm-writtingwell-mouse-inspect
  "C-c w i" #'lispm-writtingwell-inspect-at-point
  "C-c w a" #'lispm-writtingwell-analyze-all
  "C-c w m" #'lispm-writtingwell-set-format
  "C-c w r" #'lispm-writtingwell-refresh-preview
  "C-c w q" #'lispm-writtingwell-quit)

(define-minor-mode lispm-writtingwell-edit-mode
  "Minor mode enabling real-time AI suggestions and preview in WritingWell."
  :lighter " WritingWell"
  :keymap lispm-writtingwell-edit-mode-map
  (if lispm-writtingwell-edit-mode
      (progn
        (add-hook 'after-change-functions #'lispm-writtingwell--after-change nil t)
        (add-hook 'kill-buffer-hook #'lispm-writtingwell--on-editor-kill nil t))
    (remove-hook 'after-change-functions #'lispm-writtingwell--after-change t)
    (remove-hook 'kill-buffer-hook #'lispm-writtingwell--on-editor-kill t)))

;;;###autoload
(defun lispm-writtingwell (&optional file)
  "Open WritingWell 3-pane writing studio, optionally visiting FILE.
Arranges top-left AI suggestions, bottom-left editor, and right preview."
  (interactive)
  (let* ((editor-buf
          (cond
           ((and (stringp file) (not (string-empty-p file)))
            (find-file-noselect file))
           ((and (buffer-file-name)
                 (lispm-writtingwell-detect-format "" (buffer-file-name)))
            (current-buffer))
           (t
            (get-buffer-create "*WritingWell*"))))
         (sug-buf (get-buffer-create "*WritingWell Suggestions*"))
         (preview-buf (get-buffer-create "*WritingWell Preview*"))
         (session (with-current-buffer editor-buf
                    (if (lispm-writtingwell--session-live-p lispm-writtingwell--session)
                        lispm-writtingwell--session
                      (lispm-writtingwell-session-create
                       :editor-buffer editor-buf
                       :suggestions-buffer sug-buf
                       :preview-buffer preview-buf)))))
    (setf (lispm-writtingwell-session-suggestions-buffer session) sug-buf)
    (setf (lispm-writtingwell-session-preview-buffer session) preview-buf)
    (with-current-buffer editor-buf
      (setq-local lispm-writtingwell--session session))
    (lispm-writtingwell--sync-format session t)
    (setf (lispm-writtingwell-session-split session)
          (lispm-writtingwell-ui-setup-layout editor-buf sug-buf preview-buf))
    (with-current-buffer editor-buf
      (lispm-writtingwell-refresh-preview)
      (lispm-writtingwell--analyze-sentences session nil))
    session))

;;;###autoload
(defun lispm-writtingwell-open-file (file)
  "Open FILE in the WritingWell 3-pane writing studio."
  (interactive "fOpen file in WritingWell: ")
  (lispm-writtingwell file))

(provide 'lispm-writtingwell)
;;; lispm-writtingwell.el ends here
