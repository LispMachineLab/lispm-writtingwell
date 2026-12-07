;;; lispm-writtingwell-ai.el --- Async S-exp AI client for WritingWell -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-writtingwell
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: wp, outlines, tex
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Asynchronous LLM analysis and synonym lookup for `lispm-writtingwell'.
;; Requests instruct the model to emit compact, deterministic S-expressions
;; (temperature 0) to minimize token usage.  Supports OpenAI-compatible APIs,
;; Anthropic Messages API, and a deterministic offline local fallback.

;;; Code:

(require 'cl-lib)
(require 'json)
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

(defcustom lispm-writtingwell-api-provider 'auto
  "AI provider used for sentence analysis and synonym lookup.
`auto' prefers `lispm' (`lispm-agent' default backend & model) when
`lispm-api' is available and has a configured backend; otherwise falls
back to `openai', `anthropic', or `local'."
  :type '(choice (const :tag "Auto-detect (prefer lispm-agent)" auto)
                 (const :tag "LispM Agent default model" lispm)
                 (const :tag "OpenAI-compatible" openai)
                 (const :tag "Anthropic" anthropic)
                 (const :tag "Local offline analyzer" local)))

(defcustom lispm-writtingwell-api-url nil
  "Override endpoint URL for the configured AI provider.
When nil, defaults to OpenAI or Anthropic standard endpoints."
  :type '(choice (const :tag "Provider default" nil)
                 (string :tag "Endpoint URL")))

(defcustom lispm-writtingwell-api-model nil
  "Model identifier sent to the AI provider.
When nil, defaults to a fast, low-cost model for the active provider."
  :type '(choice (const :tag "Provider default" nil)
                 (string :tag "Model name")))

(defcustom lispm-writtingwell-api-key nil
  "API key string or zero-argument function returning the API key.
When nil, falls back to `OPENAI_API_KEY' or `ANTHROPIC_API_KEY'."
  :type '(choice (const :tag "Environment variable" nil)
                 (string :tag "API key")
                 (function :tag "Key provider function")))

(defcustom lispm-writtingwell-request-timeout 15
  "Maximum seconds before an async AI HTTP request times out."
  :type 'integer)

(defcustom lispm-writtingwell-curl-program "curl"
  "Executable name or path of curl used for async HTTP requests."
  :type 'string)

(defvar lispm-writtingwell-request-function nil
  "Optional override for async AI requests.
When non-nil, called as (FUNCALL FN KIND PAYLOAD CALLBACK) where KIND
is `analysis' or `synonyms', PAYLOAD is a plist, and CALLBACK is
\(lambda (STATUS DATA)) with STATUS `:ok' or `:error'.  May return a
process or cancellation function.")

(defconst lispm-writtingwell-ai--analysis-system-prompt
  "You are a terse proofreading engine. Reply ONLY with one valid Lisp S-expression, no markdown fences, no prose.
Schema:
- If no errors: (ok)
- If errors exist:
  (analysis
    (word :span \"exact wrong word\" :fix (\"correct\") :gloss \"brief definition\")
    (syntax :span \"exact erroneous phrase\" :fix \"corrected phrase\" :note \"brief grammar reason\"))
Rules:
- `word' is for spelling/lexical/word-choice errors.
- `syntax' is for grammar/agreement/structure errors.
- Every :span MUST be an exact substring of the input sentence.
- Keep glosses and notes under 12 words. Respond in the sentence's language."
  "Compact deterministic system prompt for sentence analysis.")

(defconst lispm-writtingwell-ai--synonyms-system-prompt
  "You are a terse thesaurus. Reply ONLY with one valid Lisp S-expression, no markdown fences, no prose.
Schema:
  (synonyms :word \"WORD\" :items ((\"syn1\" \"brief nuance\") (\"syn2\" \"brief nuance\")))
Rules:
- Return 4 to 6 context-appropriate synonyms for WORD.
- Keep each nuance under 8 words. Match the word's language."
  "Compact deterministic system prompt for synonym lookup.")

;;; Provider resolution

(defun lispm-writtingwell-ai--resolve-key (provider)
  "Resolve API key for PROVIDER from custom variable or environment."
  (cond
   ((functionp lispm-writtingwell-api-key)
    (funcall lispm-writtingwell-api-key))
   ((and (stringp lispm-writtingwell-api-key)
         (not (string-empty-p lispm-writtingwell-api-key)))
    lispm-writtingwell-api-key)
   ((eq provider 'openai)
    (getenv "OPENAI_API_KEY"))
   ((eq provider 'anthropic)
    (getenv "ANTHROPIC_API_KEY"))
   (t nil)))

(defun lispm-writtingwell-ai--lispm-available-p ()
  "Return non-nil if `lispm-agent' (`lispm-api') has a usable default backend."
  (and (or (featurep 'lispm-api) (require 'lispm-api nil t))
       (fboundp 'lispm-backend-name)
       (fboundp 'lispm-backend)
       (fboundp 'lispm-api-request)
       (boundp 'lispm-api-function)
       (let ((name (lispm-backend-name)))
         (and name (lispm-backend name) t))))

(defun lispm-writtingwell-ai-active-provider ()
  "Return effective provider: `lispm', `openai', `anthropic', or `local'."
  (pcase lispm-writtingwell-api-provider
    ('auto
     (cond
      ((lispm-writtingwell-ai--lispm-available-p) 'lispm)
      ((or lispm-writtingwell-api-key (getenv "OPENAI_API_KEY")) 'openai)
      ((getenv "ANTHROPIC_API_KEY") 'anthropic)
      (t 'local)))
    (other other)))

(defun lispm-writtingwell-ai-provider-label ()
  "Return a concise display label for the active AI provider and model."
  (if (functionp lispm-writtingwell-request-function)
      "custom"
    (let ((provider (lispm-writtingwell-ai-active-provider)))
      (pcase provider
        ('lispm
         (if (lispm-writtingwell-ai--lispm-available-p)
             (let* ((bname (lispm-backend-name))
                    (backend (lispm-backend bname))
                    (model (or lispm-writtingwell-api-model
                               (and (boundp 'lispm-model) lispm-model)
                               (plist-get backend :model))))
               (format "lispm:%s/%s" bname (or model "default")))
           "lispm (unconfigured)"))
        ('local "local")
        (_ (format "%s/%s" provider (lispm-writtingwell-ai--model provider)))))))

(defun lispm-writtingwell-ai--endpoint (provider)
  "Return HTTP endpoint URL for PROVIDER."
  (or lispm-writtingwell-api-url
      (pcase provider
        ('openai "https://api.openai.com/v1/chat/completions")
        ('anthropic "https://api.anthropic.com/v1/messages")
        (_ ""))))

(defun lispm-writtingwell-ai--model (provider)
  "Return model identifier for PROVIDER."
  (or lispm-writtingwell-api-model
      (pcase provider
        ('openai "gpt-4o-mini")
        ('anthropic "claude-3-5-haiku-latest")
        (_ "local"))))

;;; Prompt & HTTP payload construction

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

(defun lispm-writtingwell-ai--encode-body (provider system-prompt user-prompt)
  "Encode JSON request body for PROVIDER with SYSTEM-PROMPT and USER-PROMPT."
  (pcase provider
    ('openai
     (json-serialize
      `((model . ,(lispm-writtingwell-ai--model provider))
        (temperature . 0)
        (max_tokens . 256)
        (messages . [((role . "system") (content . ,system-prompt))
                     ((role . "user") (content . ,user-prompt))]))))
    ('anthropic
     (json-serialize
      `((model . ,(lispm-writtingwell-ai--model provider))
        (temperature . 0)
        (max_tokens . 256)
        (system . ,system-prompt)
        (messages . [((role . "user") (content . ,user-prompt))]))))
    (_ "")))

(defun lispm-writtingwell-ai--extract-response (provider json-text)
  "Extract assistant message text from PROVIDER JSON-TEXT."
  (let ((parsed (json-parse-string json-text :object-type 'alist :array-type 'list)))
    (when-let* ((err (alist-get 'error parsed)))
      (signal 'lispm-writtingwell-error
              (list (or (alist-get 'message err) (format "%S" err)))))
    (pcase provider
      ('openai
       (let* ((choices (alist-get 'choices parsed))
              (first-choice (car choices))
              (msg (alist-get 'message first-choice)))
         (or (alist-get 'content msg) "")))
      ('anthropic
       (let* ((blocks (alist-get 'content parsed))
              (first-block (car blocks)))
         (or (alist-get 'text first-block) "")))
      (_ ""))))

;;; Async curl transport

(defun lispm-writtingwell-ai--curl-args (provider key)
  "Build curl argument list for PROVIDER with API KEY."
  (let ((url (lispm-writtingwell-ai--endpoint provider))
        (timeout (number-to-string (max 1 lispm-writtingwell-request-timeout))))
    (append
     (list lispm-writtingwell-curl-program
           "-sS" "--max-time" timeout
           "-X" "POST" url
           "-H" "Content-Type: application/json"
           "--data-binary" "@-")
     (pcase provider
       ('openai (list "-H" (format "Authorization: Bearer %s" key)))
       ('anthropic (list "-H" (format "x-api-key: %s" key)
                         "-H" "anthropic-version: 2023-06-01"))
       (_ nil)))))

(defun lispm-writtingwell-ai--http-request (provider kind payload callback)
  "Send async HTTP request to PROVIDER for KIND and PAYLOAD, invoking CALLBACK."
  (let ((key (lispm-writtingwell-ai--resolve-key provider)))
    (if (or (null key) (string-empty-p key))
        (lispm-writtingwell-ai--local-dispatch kind payload callback)
      (let* ((prompts (lispm-writtingwell-ai--prompts kind payload))
             (body (encode-coding-string
                    (lispm-writtingwell-ai--encode-body provider (car prompts) (cdr prompts))
                    'utf-8))
             (out-buf (generate-new-buffer " *lispm-writtingwell-http*"))
             (proc (make-process
                    :name "lispm-writtingwell-ai"
                    :buffer out-buf
                    :command (lispm-writtingwell-ai--curl-args provider key)
                    :connection-type 'pipe
                    :noquery t
                    :sentinel
                    (lambda (p _event)
                      (when (memq (process-status p) '(exit signal))
                        (let ((exit-code (process-exit-status p))
                              (raw-out ""))
                          (unwind-protect
                              (when (buffer-live-p out-buf)
                                (with-current-buffer out-buf
                                  (setq raw-out (buffer-string))))
                            (when (buffer-live-p out-buf)
                              (kill-buffer out-buf)))
                          (if (/= exit-code 0)
                              (funcall callback :error
                                       (format "HTTP request failed (exit %d): %s"
                                               exit-code (string-trim raw-out)))
                            (condition-case err
                                (let ((content (lispm-writtingwell-ai--extract-response
                                                provider raw-out)))
                                  (funcall callback :ok content))
                              (error
                               (funcall callback :error (error-message-string err)))))))))))
        (process-send-string proc body)
        (process-send-eof proc)
        proc))))

;;; Deterministic offline local fallback (emits canonical S-expressions)

(defconst lispm-writtingwell-ai--local-typos
  '(("recieve" "receive" "to be given, presented with, or paid something")
    ("teh" "the" "definite article")
    ("seperate" "separate" "forming or viewed as a unit apart or by itself")
    ("occured" "occurred" "happened or took place")
    ("definately" "definitely" "without doubt; certainly")
    ("writting" "writing" "the activity or skill of composing text")
    ("enviroment" "environment" "the surroundings or conditions in which something operates")
    ("accomodate" "accommodate" "to provide space for or adapt to")
    ("untill" "until" "up to the point in time or event mentioned")
    ("beleive" "believe" "to accept something as true")
    ("grammer" "grammar" "the whole system and structure of a language")
    ("langauge" "language" "a structured system of communication")
    ("independant" "independent" "free from outside control")
    ("neccessary" "necessary" "required to be done, achieved, or present")
    ("wierd" "weird" "suggesting something strange or unusual"))
  "Common lexical misspellings for offline fallback: (WRONG FIX GLOSS).")

(defconst lispm-writtingwell-ai--local-synonyms
  '(("fast" . (("rapid" "happening in a short time")
               ("swift" "moving with effortless speed")
               ("brisk" "active, fast, and energetic")
               ("prompt" "done without delay")))
    ("good" . (("solid" "dependable and well-made")
               ("effective" "producing the desired result")
               ("clear" "easy to understand")
               ("sound" "based on valid reasoning")))
    ("big" . (("large" "of considerable size")
              ("substantial" "of considerable importance or worth")
              ("vast" "of very great extent")
              ("major" "important or significant")))
    ("write" . (("compose" "create text with care")
                ("draft" "prepare a preliminary version")
                ("author" "originate a written work")
                ("pen" "write or compose")))
    ("clear" . (("lucid" "expressed clearly; easy to understand")
                ("concise" "brief yet comprehensive")
                ("explicit" "stated clearly and in detail")
                ("plain" "simple and direct")))
    ("important" . (("essential" "absolutely necessary")
                    ("crucial" "decisive or critical")
                    ("vital" "essential to success")
                    ("key" "of paramount importance")))
    ("use" . (("employ" "make use of")
              ("apply" "put to practical use")
              ("adopt" "choose to take up")
              ("leverage" "use to maximum advantage"))))
  "Built-in thesaurus entries for offline fallback.")

(defun lispm-writtingwell-ai-local-analyze (text)
  "Analyze TEXT deterministically offline and return a canonical S-exp string."
  (let ((forms nil)
        (case-fold-search t))
    (save-match-data
      ;; Check lexical misspellings.
      (dolist (entry lispm-writtingwell-ai--local-typos)
        (let ((wrong (nth 0 entry))
              (fix (nth 1 entry))
              (gloss (nth 2 entry)))
          (when (string-match (format "\\b\\(%s\\)\\b" (regexp-quote wrong)) text)
            (push `(word :span ,(match-string 1 text)
                         :fix (,fix)
                         :gloss ,gloss)
                  forms))))
      ;; Check duplicate adjacent words ("the the").
      (when (string-match "\\b\\([A-Za-z]+\\)[ \t]+\\1\\b" text)
        (push `(syntax :span ,(match-string 0 text)
                       :fix ,(match-string 1 text)
                       :note "Repeated word; remove the duplicate")
              forms))
      ;; Check "a" before vowel-initial word.
      (when (string-match "\\b\\(a\\)[ \t]+\\([aeiouAEIOU][A-Za-z]+\\)\\b" text)
        (let ((span (match-string 0 text))
              (next-word (match-string 2 text)))
          (push `(syntax :span ,span
                         :fix ,(format "an %s" next-word)
                         :note "Use 'an' before a vowel sound")
                forms)))
      ;; Check simple 3rd-person singular agreement ("He go", "She have", "It don't").
      (when (string-match "\\b\\(He\\|She\\|It\\)[ \t]+\\(go\\|have\\|do\\|don't\\)\\b" text)
        (let* ((subj (match-string 1 text))
               (verb (downcase (match-string 2 text)))
               (fixed-verb (pcase verb
                             ("go" "goes")
                             ("have" "has")
                             ("do" "does")
                             ("don't" "doesn't")
                             (_ verb))))
          (push `(syntax :span ,(match-string 0 text)
                         :fix ,(format "%s %s" subj fixed-verb)
                         :note ,(format "3rd-person singular '%s' takes '%s'" subj fixed-verb))
                forms))))
    (if forms
        (prin1-to-string `(analysis ,@(nreverse forms)))
      "(ok)")))

(defun lispm-writtingwell-ai-local-synonyms (word)
  "Return a canonical S-exp string of offline synonyms for WORD."
  (let* ((key (downcase (string-trim (or word ""))))
         (items (or (cdr (assoc key lispm-writtingwell-ai--local-synonyms #'equal))
                    `((,(format "%s (configure API key for full thesaurus)" key)
                       "Set OPENAI_API_KEY or ANTHROPIC_API_KEY for live AI synonyms")))))
    (prin1-to-string `(synonyms :word ,word :items ,items))))

(defun lispm-writtingwell-ai--local-dispatch (kind payload callback)
  "Run local fallback for KIND and PAYLOAD asynchronously, invoking CALLBACK."
  (let ((sexp (pcase kind
                ('analysis
                 (lispm-writtingwell-ai-local-analyze (or (plist-get payload :text) "")))
                ('synonyms
                 (lispm-writtingwell-ai-local-synonyms (or (plist-get payload :word) "")))
                (_ "(ok)"))))
    (run-at-time 0.01 nil (lambda () (funcall callback :ok sexp)))))

;;; LispM Agent default model transport (`lispm-api')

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
  "Dispatch KIND and PAYLOAD through `lispm-agent' default backend & model.
Invokes CALLBACK with (:ok SEXP-TEXT) or (:error MESSAGE)."
  (if (not (lispm-writtingwell-ai--lispm-available-p))
      (lispm-writtingwell-ai--local-dispatch kind payload callback)
    (condition-case err
        (let* ((bname (lispm-backend-name))
               (backend (lispm-backend bname))
               (model (or lispm-writtingwell-api-model
                          (and (boundp 'lispm-model) lispm-model)
                          (plist-get backend :model)))
               (effort (or (and (boundp 'lispm-effort) lispm-effort) "low"))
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
       nil))))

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
  "Route KIND and PAYLOAD through the active AI provider to CALLBACK."
  (if (functionp lispm-writtingwell-request-function)
      (funcall lispm-writtingwell-request-function kind payload callback)
    (pcase (lispm-writtingwell-ai-active-provider)
      ('lispm (lispm-writtingwell-ai--lispm-request kind payload callback))
      ('local (lispm-writtingwell-ai--local-dispatch kind payload callback))
      (provider (lispm-writtingwell-ai--http-request provider kind payload callback)))))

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
