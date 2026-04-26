;;; kimi-translate.el --- Translate text via Kimi API -*- lexical-binding: t; -*-

;; Author: User
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))
;; URL: https://github.com/user/kimi-translate

;;; Commentary:

;; Provide commands to translate buffer text using the Kimi (Moonshot) API.
;;
;; Setup:
;;   (require 'kimi-translate)
;;   (global-set-key (kbd "C-c t") #'kimi-translate-dwim)
;;
;; Configure your API key via one of:
;;   - (setq kimi-translate-api-key "your-key")
;;   - Environment variable KIMI_API_KEY

;;; Code:

(require 'url)
(require 'json)

(defgroup kimi-translate nil
  "Translate text using Kimi API."
  :group 'convenience
  :prefix "kimi-translate-")

(defcustom kimi-translate-api-key
  (or (getenv "KIMI_API_KEY") "")
  "API key for Kimi (Moonshot).
Set via `setq' or the KIMI_API_KEY environment variable."
  :type 'string
  :group 'kimi-translate)

(defcustom kimi-translate-target-lang "chinese"
  "翻译的默认目标语言。"
  :type 'string
  :group 'kimi-translate)
(defcustom kimi-translate-api-endpoint
  "https://api.moonshot.cn/v1/chat/completions"
  "API endpoint for translation.
Compatible with OpenAI-style chat completion endpoints.
Examples:
- Kimi: https://api.moonshot.cn/v1/chat/completions
- DeepSeek: https://api.deepseek.com/chat/completions"
  :type 'string
  :group 'kimi-translate)

(defcustom kimi-translate-model "moonshot-v1-8k"
  "Model to use for translation."
  :type '(choice (const "moonshot-v1-8k")
                 (const "moonshot-v1-32k")
                 (const "moonshot-v1-128k")
                 (const "deepseek-chat")
                 (const "deepseek-reasoner")
                 (string :tag "Custom model"))
  :group 'kimi-translate)

(defcustom kimi-translate-prompt-template
  "You are a professional translator. Translate the following text into %s. Preserve formatting and do not add explanations.\n\n%s"
  "Template for the translation prompt.
First %s is replaced by the target language, second %s by the text."
  :type 'string
  :group 'kimi-translate)

(defcustom kimi-translate-timeout 30
  "Timeout in seconds for API requests."
  :type 'integer
  :group 'kimi-translate)

(defvar kimi-translate--process-buffer-name " *kimi-translate*")

(defun kimi-translate--get-api-key ()
  "Return the API key, raising an error if not set."
  (if (string-empty-p kimi-translate-api-key)
      (user-error "Kimi API key not set. Configure `kimi-translate-api-key' or set KIMI_API_KEY environment variable")
    kimi-translate-api-key))

(defun kimi-translate--build-request-body (text lang)
  "Build JSON request body for TEXT translated to LANG."
  (let ((prompt (format kimi-translate-prompt-template lang text)))
    (encode-coding-string
     (json-encode
      `((model . ,kimi-translate-model)
        (messages . [((role . "user")
                      (content . ,prompt))])
        (temperature . 0.3)))
     'utf-8)))

(defun kimi-translate--extract-body (buffer)
  "Extract HTTP response body from BUFFER.
Always decode from raw UTF-8 bytes."
  (with-current-buffer buffer
    (goto-char (point-min))
    (if (re-search-forward "\r?\n\r?\n" nil t)
        (decode-coding-string
         (string-as-unibyte
          (buffer-substring-no-properties (point) (point-max)))
         'utf-8)
      "")))

(defun kimi-translate--decode-unicode-escapes (str)
  "Decode Unicode escape sequences like \\uXXXX in STR."
  (replace-regexp-in-string
   "\\\\u\\([0-9a-fA-F]\\{4\\}\\)"
   (lambda (_)
     (let ((code (string-to-number (match-string 1) 16)))
       (char-to-string code)))
   str t t))

(defun kimi-translate--decode-octal-byte-escapes (str)
  "Decode UTF-8 bytes encoded as octal escapes like \\351 in STR.
Return STR unchanged when no such pattern is detected or decoding fails."
  (if (string-match-p "\\(?:\\\\[0-7]\\{3\\}\\)\\{2,\\}" str)
      (condition-case nil
          (let* ((len (length str))
                 (i 0)
                 (bytes nil))
            (while (< i len)
              (if (and (<= (+ i 4) len)
                       (= (aref str i) ?\\)
                       (let ((oct (substring str (1+ i) (+ i 4))))
                         (string-match-p "^[0-7]\\{3\\}$" oct)))
                  (progn
                    (push (string-to-number
                           (substring str (1+ i) (+ i 4))
                           8)
                          bytes)
                    (setq i (+ i 4)))
                (let ((ch (aref str i)))
                  (if (<= ch 255)
                      (push ch bytes)
                    (let ((encoded (encode-coding-string (string ch) 'utf-8)))
                      (dotimes (j (length encoded))
                        (push (aref encoded j) bytes)))))
                (setq i (1+ i))))
            (decode-coding-string
             (apply #'unibyte-string (nreverse bytes))
             'utf-8))
        (error str))
    str))

(defun kimi-translate--normalize-content (content)
  "Normalize CONTENT returned by the API.
Handles escaped Unicode and octal byte escapes."
  (kimi-translate--decode-octal-byte-escapes
   (kimi-translate--decode-unicode-escapes content)))

(defun kimi-translate--parse-response (buffer status)
  "Parse JSON response in BUFFER and return translated text.
STATUS is the status plist from `url-retrieve'."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((http-status (or (bound-and-true-p url-http-response-status) 0))
          (body (kimi-translate--extract-body buffer))
          (err (plist-get status :error)))
      (cond
       (err
        (error "Translation API request failed: %s" (error-message-string err)))
       ((= http-status 0)
        (error "Translation API returned no response (HTTP 0). Check your network connection and API endpoint."))
       ((/= http-status 200)
        (error "Translation API returned HTTP %s: %s"
               http-status
               (if (string-empty-p body) "(empty body)" body))))
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (response (ignore-errors (json-read-from-string body)))
             (choices (and response (alist-get 'choices response)))
             (message-data (and choices (alist-get 'message (car choices))))
             (content (and message-data (alist-get 'content message-data)))
              (decoded (and content (kimi-translate--normalize-content content))))
        (if decoded
            decoded
          (error "Failed to parse translation response: %s"
                 (if (string-empty-p body) "(empty body)" body)))))))

(defun kimi-translate--insert-result (result start end)
  "Insert RESULT, replacing text between START and END if provided."
  (if (and start end)
      (progn
        (delete-region start end)
        (goto-char start)
        (insert result))
    (goto-char (point-max))
    (insert "\n\n--- Translation ---\n" result)))

(defun kimi-translate--show-result-in-origin-buffer (origin-buffer result start end)
  "Display RESULT in ORIGIN-BUFFER, replacing START END when provided.
If ORIGIN-BUFFER is read-only, update text in-place without marking the
buffer modified so content is not treated as a writable file change."
  (with-current-buffer origin-buffer
    (let ((was-read-only buffer-read-only)
          (was-modified (buffer-modified-p))
          (inhibit-read-only t))
      (save-excursion
        (kimi-translate--insert-result result start end))
      (when was-read-only
        (set-buffer-modified-p was-modified)))))

(defun kimi-translate--request (text start end lang)
  "Send TEXT to translation API for translation to LANG, replacing region START END."
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          `(("Content-Type" . "application/json")
            ("Authorization" . ,(concat "Bearer " (kimi-translate--get-api-key)))))
         (url-request-data (kimi-translate--build-request-body text lang))
         (origin-buffer (current-buffer)))
    (message "Translating...")
    (url-retrieve
     kimi-translate-api-endpoint
     (lambda (status)
       (condition-case err
           (let ((result (kimi-translate--parse-response (current-buffer) status)))
             (kimi-translate--show-result-in-origin-buffer
              origin-buffer result start end)
             (with-current-buffer origin-buffer
               (if buffer-read-only
                   (message "Translation complete in read-only buffer (not written).")
                 (message "Translation complete."))))
         (error (message "Translation failed: %s" (error-message-string err))))
       (kill-buffer (current-buffer)))
     nil
     t
     t)))

(defun kimi-translate--read-lang ()
  "Prompt for target language, defaulting to `kimi-translate-target-lang'."
  (read-string
   (format "Translate to (default %s): " kimi-translate-target-lang)
   nil nil kimi-translate-target-lang))

;;;###autoload
(defun kimi-translate-region (start end)
  "Translate the active region from START to END via Kimi API."
  (interactive "r")
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((text (buffer-substring-no-properties start end))
        (lang (kimi-translate--read-lang)))
    (kimi-translate--request text start end lang)))

;;;###autoload
(defun kimi-translate-buffer ()
  "Translate the entire current buffer via Kimi API."
  (interactive)
  (let ((text (buffer-substring-no-properties (point-min) (point-max)))
        (lang (kimi-translate--read-lang)))
    (kimi-translate--request text nil nil lang)))

;;;###autoload
(defun kimi-translate-dwim ()
  "Translate region if active, otherwise translate entire buffer."
  (interactive)
  (if (use-region-p)
      (call-interactively #'kimi-translate-region)
    (call-interactively #'kimi-translate-buffer)))

(provide 'kimi-translate)
;;; kimi-translate.el ends here
