;;; lispm-writtingwell-test.el --- Tests for lispm-writtingwell -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; ERT test suite for `lispm-writtingwell'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-writtingwell)

;;; Format auto-detection

(ert-deftest lispm-writtingwell-detect-format-from-extensions ()
  (should (eq 'org (lispm-writtingwell-detect-format "" "notes.org")))
  (should (eq 'markdown (lispm-writtingwell-detect-format "" "draft.md")))
  (should (eq 'markdown (lispm-writtingwell-detect-format "" "draft.mkd")))
  (should (eq 'latex (lispm-writtingwell-detect-format "" "paper.tex"))))

(ert-deftest lispm-writtingwell-detect-format-from-content ()
  (should (eq 'org (lispm-writtingwell-detect-format "#+TITLE: Demo\n* Intro\nHello.")))
  (should (eq 'markdown (lispm-writtingwell-detect-format "# Heading\n\n```lisp\n(+ 1 2)\n```")))
  (should (eq 'latex (lispm-writtingwell-detect-format
                      "\\documentclass{article}\n\\begin{document}\n\\section{Intro}\n\\end{document}"))))

;;; Sentence segmentation

(ert-deftest lispm-writtingwell-split-sentences-english-and-cjk ()
  (let* ((text "Hello world. Second sentence! 你好世界。Trailing draft")
         (sentences (lispm-writtingwell-split-sentences text)))
    (should (= 4 (length sentences)))
    (should (equal "Hello world." (lispm-writtingwell-sentence-text (nth 0 sentences))))
    (should (lispm-writtingwell-sentence-complete-p (nth 0 sentences)))
    (should (= 1 (lispm-writtingwell-sentence-start (nth 0 sentences))))
    (should (equal "Second sentence!" (lispm-writtingwell-sentence-text (nth 1 sentences))))
    (should (lispm-writtingwell-sentence-complete-p (nth 1 sentences)))
    (should (equal "你好世界。" (lispm-writtingwell-sentence-text (nth 2 sentences))))
    (should (lispm-writtingwell-sentence-complete-p (nth 2 sentences)))
    (should (equal "Trailing draft" (lispm-writtingwell-sentence-text (nth 3 sentences))))
    (should-not (lispm-writtingwell-sentence-complete-p (nth 3 sentences)))))

(ert-deftest lispm-writtingwell-split-sentences-skips-code-blocks ()
  (let* ((text "Intro sentence.\n```elisp\n(message \"not prose.\")\n```\nClosing sentence.")
         (sentences (lispm-writtingwell-split-sentences text)))
    (should (= 2 (length sentences)))
    (should (equal "Intro sentence." (lispm-writtingwell-sentence-text (nth 0 sentences))))
    (should (equal "Closing sentence." (lispm-writtingwell-sentence-text (nth 1 sentences))))))

;;; Deterministic S-exp parser

(ert-deftest lispm-writtingwell-parse-analysis-ok-and-issues ()
  (should (null (lispm-writtingwell-parse-analysis "(ok)")))
  (let ((issues (lispm-writtingwell-parse-analysis
                 "```lisp\n(analysis (word :span \"recieve\" :fix (\"receive\") :gloss \"to be given\") (syntax :span \"He go\" :fix \"He goes\" :note \"3rd-person singular\"))\n```")))
    (should (= 2 (length issues)))
    (should (lispm-writtingwell-word-issue-p (nth 0 issues)))
    (should (equal "recieve" (lispm-writtingwell-issue-span (nth 0 issues))))
    (should (equal '("receive") (lispm-writtingwell-issue-fixes (nth 0 issues))))
    (should (equal "to be given" (lispm-writtingwell-issue-gloss (nth 0 issues))))
    (should (lispm-writtingwell-syntax-issue-p (nth 1 issues)))
    (should (equal "He go" (lispm-writtingwell-issue-span (nth 1 issues))))
    (should (equal '("He goes") (lispm-writtingwell-issue-fixes (nth 1 issues))))))

(ert-deftest lispm-writtingwell-parse-synonyms-valid ()
  (let ((res (lispm-writtingwell-parse-synonyms
              "(synonyms :word \"fast\" :items ((\"rapid\" \"quick\") (\"swift\" \"speedy\")))")))
    (should (equal "fast" (car res)))
    (should (= 2 (length (cdr res))))
    (should (equal "rapid" (lispm-writtingwell-synonym-word (car (cdr res)))))
    (should (equal "quick" (lispm-writtingwell-synonym-gloss (car (cdr res)))))))

(ert-deftest lispm-writtingwell-parse-errors-are-structured ()
  (should-error (lispm-writtingwell-parse-analysis "(unterminated")
                :type 'lispm-writtingwell-parse-error)
  (should-error (lispm-writtingwell-parse-analysis "(unexpected 123)")
                :type 'lispm-writtingwell-schema-error)
  (should-error (lispm-writtingwell-parse-synonyms "(ok)")
                :type 'lispm-writtingwell-schema-error))

;;; Local fallback round-trip

(ert-deftest lispm-writtingwell-local-fallback-emits-valid-sexp ()
  (let* ((raw (lispm-writtingwell-ai-local-analyze "He go to recieve a apple."))
         (issues (lispm-writtingwell-parse-analysis raw)))
    (should (seq-some #'lispm-writtingwell-word-issue-p issues))
    (should (seq-some #'lispm-writtingwell-syntax-issue-p issues)))
  (let* ((syn-raw (lispm-writtingwell-ai-local-synonyms "fast"))
         (parsed (lispm-writtingwell-parse-synonyms syn-raw)))
    (should (equal "fast" (car parsed)))
    (should (> (length (cdr parsed)) 1))))

;;; Renderers (Org, Markdown, LaTeX)

(ert-deftest lispm-writtingwell-render-formats-into-preview ()
  (let ((lispm-writtingwell-prefer-pandoc nil)
        (buf (generate-new-buffer " *ww-test-preview*")))
    (unwind-protect
        (progn
          (lispm-writtingwell-render-update buf "# Title\n\nHello **world**." 'markdown)
          (with-current-buffer buf
            (should (string-match-p "Title" (buffer-string)))
            (should (string-match-p "world" (buffer-string))))
          (lispm-writtingwell-render-update buf "* Org Head\nBody text." 'org)
          (with-current-buffer buf
            (should (string-match-p "Org Head" (buffer-string))))
          (lispm-writtingwell-render-update
           buf "\\documentclass{article}\n\\begin{document}\n\\section{Alpha}\nMath $x+1$.\n\\end{document}"
           'latex)
          (with-current-buffer buf
            (should (string-match-p "Alpha" (buffer-string)))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

;;; End-to-end interactive session: overlays, click inspection, synonyms, caching, auto-mode

(defun lispm-writtingwell-test--button-labels ()
  "Collect all `lispm-ui-label' text properties in the current buffer."
  (let ((labels nil)
        (pos (point-min)))
    (while (< pos (point-max))
      (when-let* ((lbl (get-text-property pos 'lispm-ui-label)))
        (push lbl labels))
      (setq pos (or (next-single-property-change pos 'lispm-ui-label)
                    (point-max))))
    (nreverse labels)))

(ert-deftest lispm-writtingwell-end-to-end-session ()
  (let* ((analysis-calls 0)
         (synonym-calls 0)
         (lispm-writtingwell-prefer-pandoc nil)
         (lispm-writtingwell-request-function
          (lambda (kind payload callback)
            (pcase kind
              ('analysis
               (setq analysis-calls (1+ analysis-calls))
               (let ((txt (plist-get payload :text)))
                 (if (string-match-p "recieve" txt)
                     (funcall callback :ok
                              "(analysis (word :span \"recieve\" :fix (\"receive\") :gloss \"to be given something\") (syntax :span \"He go\" :fix \"He goes\" :note \"3rd-person singular\"))")
                   (funcall callback :ok "(ok)"))))
              ('synonyms
               (setq synonym-calls (1+ synonym-calls))
               (funcall callback :ok
                        "(synonyms :word \"fast\" :items ((\"rapid\" \"very quick\") (\"swift\" \"effortlessly fast\")))")))
            nil))
         (session (lispm-writtingwell)))
    (unwind-protect
        (let ((ed (lispm-writtingwell-session-editor-buffer session))
              (sug (lispm-writtingwell-session-suggestions-buffer session))
              (prev (lispm-writtingwell-session-preview-buffer session)))
          (with-current-buffer ed
            (erase-buffer)
            (insert "He go fast to recieve it.")
            (lispm-writtingwell-analyze-all)
            ;; Analysis ran once and created both red and yellow overlays.
            (should (= 1 analysis-calls))
            (let ((issues (lispm-writtingwell-ui-all-issues ed)))
              (should (= 2 (length issues)))
              (should (seq-some #'lispm-writtingwell-word-issue-p issues))
              (should (seq-some #'lispm-writtingwell-syntax-issue-p issues)))
            ;; Re-analyzing unchanged sentence hits cache (0 extra AI calls).
            (lispm-writtingwell-analyze-all)
            (should (= 1 analysis-calls))
            ;; Inspect red word -> shows correct word & gloss, no global issues list.
            (goto-char (point-min))
            (search-forward "rec")
            (lispm-writtingwell-inspect-at-point)
            (with-current-buffer sug
              (should (string-match-p "WORD ERROR" (buffer-string)))
              (should-not (string-match-p "Document Issues" (buffer-string)))
              (should (member "receive" (lispm-writtingwell-test--button-labels)))
              (should (string-match-p "to be given something" (buffer-string))))
            ;; Inspect yellow syntax issue -> shows grammar note & fix.
            (goto-char (point-min))
            (search-forward "He ")
            (lispm-writtingwell-inspect-at-point)
            (with-current-buffer sug
              (should (string-match-p "SYNTAX" (buffer-string)))
              (should (member "He goes" (lispm-writtingwell-test--button-labels))))
            ;; Inspect unmarked word "fast" -> fetches & displays synonyms.
            (goto-char (point-min))
            (search-forward "fa")
            (lispm-writtingwell-inspect-at-point)
            (should (= 1 synonym-calls))
            (with-current-buffer sug
              (should (string-match-p "SYNONYMS" (buffer-string)))
              (should (string-match-p "very quick" (buffer-string)))
              (let ((labels (lispm-writtingwell-test--button-labels)))
                (should (member "rapid" labels))
                (should (member "swift" labels))))
            ;; Auto-switch mode to Org when Org syntax is written.
            (erase-buffer)
            (insert "#+TITLE: Org Mode Test\n* Heading\nBody.")
            (lispm-writtingwell--sync-format session)
            (should (eq 'org (lispm-writtingwell-session-format session)))
            (should (derived-mode-p 'org-mode))
            (lispm-writtingwell-refresh-preview)
            (with-current-buffer prev
              (should (string-match-p "Heading" (buffer-string))))))
      (with-current-buffer (lispm-writtingwell-session-editor-buffer session)
        (lispm-writtingwell-quit))
      (when (buffer-live-p (lispm-writtingwell-session-editor-buffer session))
        (kill-buffer (lispm-writtingwell-session-editor-buffer session))))))

(ert-deftest lispm-writtingwell-uses-lispm-agent-default-model ()
  (skip-unless (require 'lispm-api nil t))
  (let* ((seen-model nil)
         (result-issues nil)
         (lispm-writtingwell-request-function nil)
         (lispm-writtingwell-api-provider 'auto)
         (lispm-writtingwell-api-model nil)
         (lispm-backends '((test-backend :api openai :url "http://localhost:11434/v1"
                                         :model "test-default-model" :key "k")))
         (lispm-backend 'test-backend)
         (lispm-model nil)
         (lispm-api-function
          (lambda (_backend body _betas &rest kw)
            (setq seen-model (alist-get 'model body))
            (funcall (plist-get kw :on-done)
                     '((content . (((type . "text")
                                    (text . "(analysis (word :span \"teh\" :fix (\"the\") :gloss \"article\"))"))))))
            nil))
         (sentence (car (lispm-writtingwell-split-sentences "Look at teh sky."))))
    (should (eq 'lispm (lispm-writtingwell-ai-active-provider)))
    (should (equal "lispm:test-backend/test-default-model"
                   (lispm-writtingwell-ai-provider-label)))
    (lispm-writtingwell-ai-analyze-sentence
     sentence 'markdown
     (lambda (status data)
       (should (eq status :ok))
       (setq result-issues data)))
    (should (equal "test-default-model" seen-model))
    (should (= 1 (length result-issues)))
    (should (equal "teh" (lispm-writtingwell-issue-span (car result-issues))))))

(provide 'lispm-writtingwell-test)
;;; lispm-writtingwell-test.el ends here
