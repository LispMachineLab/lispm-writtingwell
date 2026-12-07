;;; lispm-writtingwell-ai.el --- Async S-exp AI client via lispm-agent -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Asynchronous LLM sentence analysis and synonym lookup for
;; `lispm-writtingwell', routed directly through `lispm-agent's default
;; backend and model (`lispm-api').  Requests instruct the model to emit
;; compact, deterministic S-expressions to minimize token usage.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-writtingwell-model)

(declare-function lispm-backend-name "lispm-core" (&optional agent))
(declare-function lispm-backend "lispm-core" (name))
(declare-function lispm-api-request "lispm-api" (backend model effort system tools messages))
(defvar lispm-model)
(defvar lispm-effort)
(defvar lispm-api-function)

(defgroup lispm-writtingwell-ai nil
  "AI backend configuration for WritingWell."
  :group 'lispm-writtingwell
  :prefix "lispm-writtingwell-")

(defcustom lispm-writtingwell-api-model nil
  "Optional model override; nil uses `lispm-agent's default model."
  :type '(choice (const :tag "Use lispm-agent default model" nil)
                 (string :tag "Model name")))

(defcustom lispm-writtingwell-api-effort "low"
  "Reasoning effort passed to `lispm-api-request' for fast S-exp responses."
  :type '(choice (const "none")
                 (const "low")
                 (const "medium")
                 (const "high")))

(defvar lispm-writtingwell-request-function nil
  "Optional transport override for testing or custom async backends.
When non-nil, called as (FUNCALL FN KIND PAYLOAD CALLBACK) where KIND
is `analysis' or `synonyms', PAYLOAD is a plist, and CALLBACK is
\(lambda (STATUS DATA)) with STATUS `:ok' or `:error'.")

(defconst lispm-writtingwell-ai--analysis-system-prompt
  "You are a strict proofreading engine. Reply ONLY with one valid Lisp S-expression, no markdown fences, no prose.
Schema:
- If the sentence is completely valid prose with zero errors: (ok)
- If there are any lexical, spelling, nonsense/gibberish, or grammar/syntax errors:
  (analysis
    (word :span \"exact wrong or nonsense token\" :fix (\"correct1\" \"correct2\") :gloss \"brief definition or reason\")
    (syntax :span \"exact erroneous phrase\" :fix \"corrected phrase\" :note \"brief grammar reason\"))
Rules:
- `word' is for spelling errors, wrong word choice, typos, or random/nonsense character sequences.
- `syntax' is for grammar, agreement, missing words, or sentence structure errors.
- Every :span MUST be an exact substring of the input sentence.
- Keep glosses and notes under 12 words. Match the sentence's language."
  "Compact deterministic system prompt for sentence analysis.")

(defconst lispm-writtingwell-ai--synonyms-system-prompt
  "You are a terse thesaurus. Reply ONLY with one valid Lisp S-expression, no markdown fences, no prose.
Schema:
  (synonyms :word \"WORD\" :items ((\"syn1\" \"brief nuance\") (\"syn2\" \"brief nuance\")))
Rules:
- Return 4 to 6 context-appropriate synonyms for WORD.
- Keep each nuance under 8 words. Match the word's language."
  "Compact deterministic system prompt for synonym lookup.")

;;; Backend resolution via `lispm-agent'

(defun lispm-writtingwell-ai--ensure-lispm ()
  "Ensure `lispm-api' is loaded and return (BACKEND-NAME BACKEND MODEL).
Signals `lispm-writtingwell-error' if `lispm-agent' has no configured backend."
  (unless (or (featurep 'lispm-api) (require 'lispm-api nil t))
    (signal 'lispm-writtingwell-error
            (list "lispm-agent (`lispm-api') is not on `load-path'")))
  (let* ((bname (lispm-backend-name))
         (backend (and bname (lispm-backend bname)))
         (model (or lispm-writtingwell-api-model
                    (and (boundp 'lispm-model) lispm-model)
                    (and backend (plist-get backend :model)))))
    (unless (and bname backend)
      (signal 'lispm-writtingwell-error
              (list "No lispm-agent default backend configured (check `lispm-backend' / `lispm-backends')")))
    (list bname backend model)))

(defun lispm-writtingwell-ai-provider-label ()
  "Return a concise display label for the active `lispm-agent' model."
  (if (functionp lispm-writtingwell-request-function)
      "custom"
    (condition-case nil
        (pcase-let ((`(,bname ,_backend ,model) (lispm-writtingwell-ai--ensure-lispm)))
          (format "%s/%s" bname (or model "default")))
      (lispm-writtingwell-error "lispm-agent (unconfigured)"))))

;;; Prompt construction and `lispm-api' transport

(defun lispm-writtingwell-ai--prompts (kind payload)
  "Return cons (SYSTEM . USER) prompts for request KIND and PAYLOAD."
  (pcase kind
    ('analysis
     (cons lispm-writtingwell-ai--analysis-system-prompt
           (format "Format: %s\nSentence: %s"
                   (or (plist-get payload :format) 'markdown)
                   (or (plist-get payload :text) ""))))
    ('synonyms
     (cons lispm-writtingwell-ai--synonyms-system-prompt
           (format "Word: %s\nContext: %s"
                   (or (plist-get payload :word) "")
                   (or (plist-get payload :context) ""))))
    (_
     (signal 'lispm-writtingwell-error
             (list (format "Unknown AI request kind: %S" kind))))))

(defun lispm-writtingwell-ai--extract-lispm-text (message)
  "Extract concatenated text content from a `lispm-api' Messages-shape MESSAGE."
  (let ((content (alist-get 'content message)))
    (cond
     ((stringp content) content)
     ((or (listp content) (vectorp content))
      (mapconcat
       (lambda (block)
         (if (and (consp block) (equal (alist-get 'type block) "text"))
             (or (alist-get 'text block) "")
           ""))
       (append content nil)
       ""))
     (t ""))))

(defun lispm-writtingwell-ai--lispm-request (kind payload callback)
  "Dispatch KIND and PAYLOAD through `lispm-agent's default backend & model.
Invokes CALLBACK with (:ok SEXP-TEXT) or (:error MESSAGE)."
  (condition-case err
      (pcase-let* ((`(,_bname ,backend ,model) (lispm-writtingwell-ai--ensure-lispm))
                   (effort (or lispm-writtingwell-api-effort
                               (and (boundp 'lispm-effort) lispm-effort)
                               "low"))
                   (prompts (lispm-writtingwell-ai--prompts kind payload))
                   (messages `(((role . "user")
                                (content . [((type . "text") (text . ,(cdr prompts)))]))))
                   (req (lispm-api-request backend model effort (car prompts) nil messages))
                   (body (car req))
                   (betas (cdr req)))
        (funcall lispm-api-function
                 backend body betas
                 :on-delta #'ignore
                 :on-done (lambda (msg)
                            (funcall callback :ok
                                     (lispm-writtingwell-ai--extract-lispm-text msg)))
                 :on-error (lambda (api-err)
                             (funcall callback :error
                                      (or (and (listp api-err) (plist-get api-err :message))
                                          (format "%S" api-err))))))
    (error
     (funcall callback :error (error-message-string err))
     nil)))

;;; Public async API

(defun lispm-writtingwell-ai-cancel (handle)
  "Cancel an in-flight request HANDLE (process, timer, or function)."
  (cond
   ((processp handle)
    (when (process-live-p handle)
      (process-put handle 'lispm-aborted t)
      (delete-process handle)))
   ((timerp handle)
    (cancel-timer handle))
   ((functionp handle)
    (funcall handle))))

(defun lispm-writtingwell-ai--dispatch (kind payload callback)
  "Route KIND and PAYLOAD through `lispm-agent' to CALLBACK."
  (if (functionp lispm-writtingwell-request-function)
      (funcall lispm-writtingwell-request-function kind payload callback)
    (lispm-writtingwell-ai--lispm-request kind payload callback)))

(defun lispm-writtingwell-ai-analyze-sentence (sentence format callback)
  "Asynchronously analyze SENTENCE in FORMAT and invoke CALLBACK.
CALLBACK is called as (CALLBACK STATUS RESULT) where STATUS is `:ok'
with a list of located `lispm-writtingwell-issue' structs, or `:error'
with an error message string.  Returns a cancellable handle."
  (let* ((payload (list :text (lispm-writtingwell-sentence-text sentence)
                        :format format))
         (wrapped
          (lambda (status data)
            (if (eq status :ok)
                (condition-case err
                    (let* ((raw-issues (lispm-writtingwell-parse-analysis data))
                           (located (lispm-writtingwell-locate-issues sentence raw-issues)))
                      (funcall callback :ok located))
                  (lispm-writtingwell-error
                   (funcall callback :error (error-message-string err))))
              (funcall callback :error (format "%s" data))))))
    (lispm-writtingwell-ai--dispatch 'analysis payload wrapped)))

(defun lispm-writtingwell-ai-fetch-synonyms (word context callback)
  "Asynchronously fetch synonyms for WORD given CONTEXT and invoke CALLBACK.
CALLBACK is called as (CALLBACK STATUS RESULT) where STATUS is `:ok'
with a list of `lispm-writtingwell-synonym' structs, or `:error' with
an error message string.  Returns a cancellable handle."
  (let* ((payload (list :word word :context (or context "")))
         (wrapped
          (lambda (status data)
            (if (eq status :ok)
                (condition-case err
                    (let ((parsed (lispm-writtingwell-parse-synonyms data)))
                      (funcall callback :ok (cdr parsed)))
                  (lispm-writtingwell-error
                   (funcall callback :error (error-message-string err))))
              (funcall callback :error (format "%s" data))))))
    (lispm-writtingwell-ai--dispatch 'synonyms payload wrapped)))

(provide 'lispm-writtingwell-ai)
;;; lispm-writtingwell-ai.el ends here
