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
(require 'info)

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

(defcustom kimi-translate-info-source-file nil
  "Default source Info file path.
Supports both .info and .info.gz files."
  :type '(choice (const :tag "Unset" nil)
                 (file :tag "Info source file"))
  :group 'kimi-translate)

(defcustom kimi-translate-info-output-file nil
  "Default output path for translated Info file."
  :type '(choice (const :tag "Auto derive from source" nil)
                 (file :tag "Translated Info output file"))
  :group 'kimi-translate)

(defcustom kimi-translate-info-chunk-size 1600
  "Max characters per Info translation request chunk."
  :type 'integer
  :group 'kimi-translate)

(defcustom kimi-translate-info-preserve-structure t
  "When non-nil, preserve Info syntax lines during translation."
  :type 'boolean
  :group 'kimi-translate)

(defcustom kimi-translate-info-ensure-dir-node t
  "When non-nil, ensure output Info directory has a minimal dir node file."
  :type 'boolean
  :group 'kimi-translate)

(defcustom kimi-translate-info-dir-entry-description
  "Chinese translated manual."
  "Description used when auto-registering translated manuals in dir menu."
  :type 'string
  :group 'kimi-translate)

(defvar kimi-translate--process-buffer-name " *kimi-translate*")
(defvar kimi-translate--info-bg-process-name "kimi-translate-info-bg")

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

(defun kimi-translate--sanitize-translated-text (text)
  "Remove control characters from TEXT that can break Info parsing.
Preserve newline, carriage-return, and tab."
  (replace-regexp-in-string
   "[\x00-\x08\x0B\x0C\x0E-\x1E\x7F]"
   ""
   text
   t
   t))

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

(defun kimi-translate--request-sync (text lang)
  "Send TEXT to translation API synchronously and return translated text in LANG."
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          `(("Content-Type" . "application/json")
            ("Authorization" . ,(concat "Bearer " (kimi-translate--get-api-key)))))
         (url-request-data (kimi-translate--build-request-body text lang))
         (response-buffer
          (url-retrieve-synchronously
           kimi-translate-api-endpoint t t kimi-translate-timeout)))
    (unless response-buffer
      (error "Translation API returned no response. Check network/API endpoint"))
    (unwind-protect
        (kimi-translate--parse-response response-buffer nil)
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

(defun kimi-translate--split-large-text (text limit)
  "Split TEXT into chunks where each chunk is at most LIMIT chars."
  (let ((paras (split-string text "\n\n"))
        (chunks nil)
        (current ""))
    (dolist (para paras)
      (let ((candidate (if (string-empty-p current)
                           para
                         (concat current "\n\n" para))))
        (if (<= (length candidate) limit)
            (setq current candidate)
          (unless (string-empty-p current)
            (push current chunks)
            (setq current ""))
          (if (<= (length para) limit)
              (setq current para)
            (let ((start 0)
                  (len (length para)))
              (while (< start len)
                (let ((end (min len (+ start limit))))
                  (push (substring para start end) chunks)
                  (setq start end))))))))
    (unless (string-empty-p current)
      (push current chunks))
    (nreverse chunks)))

(defun kimi-translate--translate-large-text-sync (text lang)
  "Translate TEXT in LANG with chunking for large input."
  (let* ((limit (max 200 kimi-translate-info-chunk-size))
         (chunks (kimi-translate--split-large-text text limit))
         (index 0)
         (count (length chunks))
         (translated nil))
    (dolist (chunk chunks)
      (setq index (1+ index))
      (message "Translating chunk %d/%d..." index count)
      (push (kimi-translate--sanitize-translated-text
             (kimi-translate--request-sync chunk lang))
            translated))
    ;; Keep explicit paragraph breaks between chunks to avoid node header glue.
    (mapconcat #'identity (nreverse translated) "\n\n")))

(defun kimi-translate--protect-inline-note-refs (text)
  "Protect inline Info note references in TEXT.
Returns (PROTECTED . MAPPING)."
  (let ((mapping nil)
        (counter 0)
        (result text)
        (note-re "\\*[Nn]ote[ \t\n]+[^:\n]+::"))
    (while (string-match note-re result)
      (let* ((match (match-string 0 result))
             (token (format "__KIMI_NOTE_REF_%d__" counter)))
        (setq counter (1+ counter))
        (push (cons token match) mapping)
        (setq result (replace-match token t t result))))
    (cons result (nreverse mapping))))

(defun kimi-translate--restore-inline-note-refs (text mapping)
  "Restore protected inline Info note refs in TEXT from MAPPING."
  (let ((result text))
    (dolist (pair mapping)
      (setq result
            (replace-regexp-in-string
             (regexp-quote (car pair)) (cdr pair) result t t)))
    result))

(defun kimi-translate--info-structural-line-p (line)
  "Return non-nil when LINE is Info structure that must not be translated."
  (or (string-match-p "\\`\\x1f?\\'" line)
      (string-match-p "\\`File: " line)
      (string-match-p "\\`\\* Menu:" line)
      (string-match-p "\\`\\* [^:\n]+::" line)
      (string-match-p "\\`\\*note\\b" line)
      (string-match-p "\\`Tag [Tt]able:" line)
      (string-match-p "\\`End [Tt]ag [Tt]able" line)
      (string-match-p "\\`Indirect:" line)))

(defun kimi-translate--translate-info-body-block (text lang)
  "Translate TEXT block to LANG, preserving empty text as-is."
  (if (string-match-p "\\`[[:space:]\n]*\\'" text)
      text
    (let* ((protected (kimi-translate--protect-inline-note-refs text))
           (body (car protected))
           (mapping (cdr protected))
           (translated (kimi-translate--translate-large-text-sync body lang)))
      (kimi-translate--restore-inline-note-refs translated mapping))))

(defun kimi-translate--extract-section-node-name (section)
  "Extract node name from SECTION header, or nil if missing."
  (when (string-match "File: [^,\n]+,[ \t]*Node:[ \t]*\\([^,\n]+\\)" section)
    (match-string 1 section)))

(defun kimi-translate--collect-note-targets (section)
  "Collect note targets from SECTION in order.
Only handles shorthand refs like *Note Foo:: ."
  (let ((targets nil)
        (pos 0)
        (note-re "\\*[Nn]ote[ \t\n]+\\([^:\n]+\\)::"))
    (while (and (< pos (length section))
                (string-match note-re section pos))
      (push (match-string 1 section) targets)
      (setq pos (match-end 0)))
    (nreverse targets)))

(defun kimi-translate--replace-note-targets-by-order (section targets)
  "Replace shorthand note targets in SECTION by TARGETS order."
  (let ((index 0)
        (pos 0)
        (result "")
  (note-re "\\(\\*[Nn]ote[ \t\n]+\\)\\([^:\n]+\\)\\(::\\)"))
    (while (and (< index (length targets))
                (string-match note-re section pos))
      (setq result
            (concat result
                    (substring section pos (match-beginning 0))
                    (match-string 1 section)
                    (nth index targets)
                    (match-string 3 section)))
      (setq pos (match-end 0))
      (setq index (1+ index)))
    (concat result (substring section pos))))

(defun kimi-translate--sync-note-refs-from-source (source-file translated-file)
  "Sync shorthand *Note targets in TRANSLATED-FILE from SOURCE-FILE by node/order."
  (let* ((source-content (with-temp-buffer
                           (insert-file-contents source-file)
                           (buffer-string)))
         (source-split (kimi-translate--split-info-by-node-headers
                        (kimi-translate--strip-info-tag-table source-content)))
         (source-sections (cdr source-split))
         (source-targets-map nil)
         (translated-content (with-temp-buffer
                               (insert-file-contents translated-file)
                               (buffer-string)))
         (translated-split (kimi-translate--split-info-by-node-headers translated-content))
         (translated-prefix (car translated-split))
         (translated-sections (cdr translated-split))
         (updated-sections nil))
    (dolist (sec source-sections)
      (let ((node (kimi-translate--extract-section-node-name sec)))
        (when node
          (push (cons node (kimi-translate--collect-note-targets sec))
                source-targets-map))))
    (setq source-targets-map (nreverse source-targets-map))
    (dolist (sec translated-sections)
      (let* ((node (kimi-translate--extract-section-node-name sec))
             (targets (and node (cdr (assoc node source-targets-map)))))
        (if (and targets (> (length targets) 0))
            (push (kimi-translate--replace-note-targets-by-order sec targets)
                  updated-sections)
          (push sec updated-sections))))
    (with-temp-file translated-file
      (set-buffer-file-coding-system 'utf-8-unix)
      (insert translated-prefix)
      (dolist (sec (nreverse updated-sections))
        (insert sec)))))

;;;###autoload
(defun kimi-translate-info-fix-note-references (source translated)
  "Fix broken shorthand *Note references in TRANSLATED using SOURCE as truth."
  (interactive
   (let* ((src (kimi-translate--read-info-source-file))
          (dst (read-file-name "Translated Info file: " nil kimi-translate-info-output-file t)))
     (list src dst)))
  (unless (file-readable-p source)
    (user-error "Source file is not readable: %s" source))
  (unless (file-readable-p translated)
    (user-error "Translated file is not readable: %s" translated))
  (kimi-translate--sync-note-refs-from-source source translated)
  (kimi-translate-info-fix-file-encoding translated)
  (message "Info note references fixed from source: %s" translated))

(defun kimi-translate--protect-info-structure-lines (text)
  "Protect structural lines in Info TEXT and return (PROTECTED . MAPPING)."
  (let ((patterns '("^\x1f.*$"
                    "^File:.*$"
                    "^\* Menu:.*$"
                    "^\* +[^:\n]+::.*$"
                    "^\*note\b.*$"
                    "^Tag Table:.*$"
                    "^End Tag Table.*$"
                    "^Indirect:.*$"
                    "^\^_.*$"))
        (counter 0)
        (mapping nil))
    (with-temp-buffer
      (insert text)
      (dolist (pat patterns)
        (goto-char (point-min))
        (while (re-search-forward pat nil t)
          (let* ((original (match-string 0))
                 (token (format "__KIMI_INFO_KEEP_%d__" counter)))
            (setq counter (1+ counter))
            (push (cons token original) mapping)
            (replace-match token t t))))
      (cons (buffer-string) (nreverse mapping)))))

(defun kimi-translate--restore-info-structure-lines (text mapping)
  "Restore protected structure placeholders in TEXT from MAPPING."
  (let ((restored text))
    (dolist (pair mapping)
      (setq restored
            (replace-regexp-in-string
             (regexp-quote (car pair)) (cdr pair) restored t t)))
    restored))

(defun kimi-translate--translate-info-section (section lang)
  "Translate one Info SECTION into LANG while preserving syntax."
  (if (or (string-match-p "\\`[[:space:]]*\\'" section)
          (string-match-p "Tag Table:" section))
      section
    (if kimi-translate-info-preserve-structure
        (let* ((ends-with-newline (string-suffix-p "\n" section))
               (lines (split-string section "\n" nil))
               (output "")
               (body-block ""))
          (dolist (line lines)
            (if (kimi-translate--info-structural-line-p line)
                (progn
                  (unless (string-empty-p body-block)
                    (setq output (concat output
                                         (kimi-translate--translate-info-body-block body-block lang)))
                    (setq body-block ""))
                  (setq output (concat output line "\n")))
              (setq body-block (concat body-block line "\n"))))
          (unless (string-empty-p body-block)
            (setq output (concat output
                                 (kimi-translate--translate-info-body-block body-block lang))))
          (if ends-with-newline
              output
            (replace-regexp-in-string "\n\\'" "" output t t)))
      (kimi-translate--translate-large-text-sync section lang))))

(defun kimi-translate--derive-info-output-file (source)
  "Derive translated Info output path from SOURCE."
  (let* ((base (if (string-suffix-p ".gz" source)
                   (substring source 0 -3)
                 source))
         (dir (file-name-directory base))
         (name (file-name-nondirectory base))
         (root (file-name-sans-extension name)))
    (expand-file-name (concat root ".zh_CN.info") dir)))

(defun kimi-translate--read-info-source-file ()
  "Read source Info file path from customization or prompt."
  (read-file-name
   "Source Info file (.info/.info.gz): "
   nil kimi-translate-info-source-file t nil
   (lambda (f)
     (or (string-suffix-p ".info" f)
         (string-suffix-p ".info.gz" f)))))

(defun kimi-translate--read-info-output-file (source)
  "Read target output file path for SOURCE."
  (let ((default-output
         (or kimi-translate-info-output-file
             (kimi-translate--derive-info-output-file source))))
    (read-file-name "Output translated Info file: "
                    (file-name-directory default-output)
                    default-output nil)))

(defun kimi-translate--this-library-file ()
  "Return absolute path of this library file."
  (or load-file-name
      (buffer-file-name)
      (locate-library "kimi-translate")
      (error "Cannot locate kimi-translate library file")))

(defun kimi-translate--make-bg-eval-form (library source output lang)
  "Build --eval form for background translation process.
LIBRARY is the file path to load, SOURCE/OUTPUT/LANG are translation args."
  (format
   (concat
    "(progn "
    "(load %S nil t) "
    "(setq kimi-translate-api-key %S "
    "      kimi-translate-api-endpoint %S "
    "      kimi-translate-model %S "
    "      kimi-translate-timeout %S "
    "      kimi-translate-info-chunk-size %S "
    "      kimi-translate-info-preserve-structure %S "
    "      kimi-translate-info-ensure-dir-node %S "
    "      kimi-translate-info-dir-entry-description %S) "
    "(kimi-translate-info-file %S %S %S))")
   library
   kimi-translate-api-key
   kimi-translate-api-endpoint
   kimi-translate-model
   kimi-translate-timeout
   kimi-translate-info-chunk-size
   kimi-translate-info-preserve-structure
   kimi-translate-info-ensure-dir-node
   kimi-translate-info-dir-entry-description
   source output lang))

(defun kimi-translate--info-bg-sentinel (process event)
  "Report PROCESS completion with EVENT to user."
  (when (memq (process-status process) '(exit signal))
    (let ((name (process-name process))
          (buf (process-buffer process)))
      (if (= (process-exit-status process) 0)
          (message "[%s] Info translation finished successfully." name)
        (message "[%s] Info translation failed: %s (see %s)"
                 name (string-trim event) (buffer-name buf))))))

(defun kimi-translate--strip-info-tag-table (content)
  "Strip existing Tag Table section from CONTENT.
A fresh tag table will be rebuilt later with `Info-tagify'."
  (replace-regexp-in-string
   "\nTag Table:[\n[:nonascii:][:ascii:]]*\'"
   "\n"
   content
   t
   nil))

(defun kimi-translate--split-info-by-node-headers (content)
  "Split CONTENT into (PREFIX . NODE-SECTIONS) by Info node headers.
Each node section starts with a line like \"File: ...,  Node: ...\"."
  (let* ((normalized
          ;; Some generators may omit the newline after ^_.
          (replace-regexp-in-string "\x1fFile:" "\x1f\nFile:" content t t))
         (parts (split-string normalized "\x1f\nFile:"))
         (prefix (car parts))
         (raw-sections (cdr parts))
         (sections nil))
    (dolist (item raw-sections)
      (push (concat "\x1f\nFile:" item) sections))
    (cons prefix (nreverse sections))))

(defun kimi-translate--ensure-info-utf8-cookie (file)
  "Ensure FILE has a UTF-8 coding cookie as the first line."
  (let ((buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (unless (looking-at-p "-\\*- coding: utf-8 -\\*-")
              (insert "-*- coding: utf-8 -*-\n"))
            (goto-char (point-min))
            (while (re-search-forward "[\x00-\x08\x0B\x0C\x0E-\x1E\x7F]" nil t)
              (replace-match "" t t))
            (save-buffer)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun kimi-translate--retagify-info-file (file)
  "Rebuild Info tag table for FILE and save it."
  (let ((buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (Info-tagify)
            (save-buffer)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun kimi-translate--strip-existing-tag-tables-in-file (file)
  "Remove existing tag table blocks and trailing local vars from FILE."
  (let ((buf (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (when (re-search-forward "^Tag [Tt]able:" nil t)
              (beginning-of-line)
              (delete-region (point) (point-max)))
            (goto-char (point-min))
            (when (re-search-forward "^\\(Local Variables:\\|局部变量：\\)" nil t)
              (beginning-of-line)
              (delete-region (point) (point-max)))
            (save-buffer)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun kimi-translate--normalize-info-file-headers (info-file)
  "Normalize File header names in INFO-FILE to match output manual name."
  (let* ((manual (kimi-translate--info-manual-name-from-file info-file))
         (buf (find-file-noselect info-file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (while (re-search-forward "\\(\x1f\\n?\\)?File: [^,\n]+,[ \t]*Node:" nil t)
              (replace-match
               (concat (or (match-string 1) "")
                       "File: " manual ",  Node:")
               t t))
            (save-buffer)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun kimi-translate--repair-info-node-boundaries (info-file)
  "Repair missing newlines and separators before node headers in INFO-FILE."
  (let ((buf (find-file-noselect info-file))
        (manual (kimi-translate--info-manual-name-from-file info-file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            ;; If a node header got glued to previous text, force a line break.
            (goto-char (point-min))
            (while (re-search-forward
                  "\\([^\n]\\)\\(File: [^,\n]+,[ \t]*\\(?:Node:\\|Next:\\)\\)"
                    nil t)
              (replace-match "\\1\n\\2" t))
            ;; Recover malformed headers like: File: Top,  Next: ...
            (goto-char (point-min))
            (while (re-search-forward "^File: \\([^,\n]+\\),[ \t]*Next:" nil t)
              (let ((node (match-string 1)))
                (replace-match
                 (format "File: %s,  Node: %s,  Next:" manual node)
                 t t)))
            ;; Canonicalize separator runs before node headers.
            (goto-char (point-min))
            (while (search-forward "\x1f\n\x1f\nFile:" nil t)
              (replace-match "\x1f\nFile:" t t))
            ;; Ensure each node header line is preceded by exactly one ^_ separator.
            (goto-char (point-min))
            (while (re-search-forward "^File: [^,\n]+,[ \t]*Node:" nil t)
              (let ((bol (line-beginning-position)))
                (unless (and (> bol (+ (point-min) 1))
                             (= (char-before bol) ?\n)
                             (= (char-before (1- bol)) ?\x1f))
                  (goto-char bol)
                  (insert "\x1f\n"))
                (forward-line 1)))
            (save-buffer)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun kimi-translate--ensure-info-dir-node-file (directory)
  "Ensure DIRECTORY has a valid Info dir node file."
  (let ((dir-file (expand-file-name "dir" directory)))
    (unless (file-exists-p dir-file)
      (with-temp-file dir-file
        (set-buffer-file-coding-system 'utf-8-unix)
        (insert "-*- coding: utf-8 -*-\n")
        (insert "\x1f\n")
        (insert "File: dir,  Node: Top\tThis is the top of the INFO tree\n\n")
        (insert "This is the Info directory node.\n\n")
        (insert "* Menu:\n\n")))
    dir-file))

(defun kimi-translate--info-manual-name-from-file (file)
  "Return Info manual name from FILE path, without extension."
  (file-name-sans-extension (file-name-nondirectory file)))

(defun kimi-translate--ensure-info-dir-menu-entry (info-file)
  "Ensure INFO-FILE appears in sibling dir menu."
  (let* ((directory (file-name-directory (expand-file-name info-file)))
         (dir-file (kimi-translate--ensure-info-dir-node-file directory))
         (manual (kimi-translate--info-manual-name-from-file info-file))
         (entry (format "* %s: (%s).  %s"
                        manual manual kimi-translate-info-dir-entry-description))
         (needle (format ": (%s)." manual)))
    (let ((buf (find-file-noselect dir-file)))
      (unwind-protect
          (with-current-buffer buf
            (let ((inhibit-read-only t))
              (goto-char (point-min))
              ;; Remove all previous entries for the same manual, then insert one.
              (while (not (eobp))
                (let ((line (buffer-substring-no-properties
                             (line-beginning-position)
                             (line-end-position))))
                  (if (string-match-p (regexp-quote needle) line)
                      (delete-region (line-beginning-position)
                                     (min (point-max) (1+ (line-end-position))))
                    (forward-line 1))))
              (goto-char (point-min))
              (if (re-search-forward "^\\* Menu:" nil t)
                  (progn
                    (forward-line 1)
                    (insert entry "\n"))
                (goto-char (point-max))
                (unless (bolp) (insert "\n"))
                (insert "* Menu:\n" entry "\n"))
              (save-buffer)))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(defun kimi-translate--rewrite-manual-dir-entry (info-file)
  "Rewrite START-INFO-DIR-ENTRY in INFO-FILE to point to translated manual."
  (let* ((manual (kimi-translate--info-manual-name-from-file info-file))
         (buf (find-file-noselect info-file)))
    (unwind-protect
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (when (search-forward "START-INFO-DIR-ENTRY" nil t)
              (forward-line 1)
              (let ((block-start (point)))
                (when (search-forward "END-INFO-DIR-ENTRY" nil t)
                  (beginning-of-line)
                  (let* ((block-end (point))
                         (block (buffer-substring-no-properties block-start block-end))
                         (updated
                          (replace-regexp-in-string
                           "(\\([^)]*\\))\\."
                           (format "(%s)." manual)
                           block t nil)))
                    (delete-region block-start block-end)
                    (goto-char block-start)
                    (insert updated)
                    (save-buffer)))))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

;;;###autoload
(defun kimi-translate-info-fix-file-encoding (file)
  "Fix display encoding for an existing translated Info FILE.
Adds UTF-8 coding cookie and rebuilds tag table."
  (interactive
   (list (read-file-name "Translated Info file: "
                         nil kimi-translate-info-output-file t)))
  (unless (file-readable-p file)
    (user-error "Info file is not readable: %s" file))
  (kimi-translate--ensure-info-utf8-cookie file)
  (kimi-translate--repair-info-node-boundaries file)
  (kimi-translate--normalize-info-file-headers file)
  (kimi-translate--rewrite-manual-dir-entry file)
  (kimi-translate--strip-existing-tag-tables-in-file file)
  (kimi-translate--retagify-info-file file)
  (when kimi-translate-info-ensure-dir-node
    (kimi-translate--ensure-info-dir-menu-entry file))
  (message "Info encoding metadata fixed: %s" file))

;;;###autoload
(defun kimi-translate-info-file (source output lang)
  "Batch translate SOURCE Info file into OUTPUT for LANG.
SOURCE supports .info and .info.gz. OUTPUT should be a .info file."
  (interactive
   (let* ((src (kimi-translate--read-info-source-file))
          (out (kimi-translate--read-info-output-file src))
          (language (kimi-translate--read-lang)))
     (list src out language)))
  (unless (file-readable-p source)
    (user-error "Source file is not readable: %s" source))
  (message "Loading Info file: %s" source)
  (let ((output-dir (file-name-directory (expand-file-name output))))
    (when (and output-dir (not (file-directory-p output-dir)))
      (make-directory output-dir t)))
  (let* ((content (with-temp-buffer
                    (insert-file-contents source)
                    (buffer-string)))
         (content-no-tag (kimi-translate--strip-info-tag-table content))
         (split (kimi-translate--split-info-by-node-headers content-no-tag))
         (prefix (car split))
         (sections (cdr split))
         (total (length sections))
         (index 0)
         (result-sections nil))
    (when (zerop total)
      (error "No Info nodes detected in source. Translation was skipped to avoid writing an unchanged file"))
    (dolist (section sections)
      (setq index (1+ index))
      (message "Translating node %d/%d..." index total)
      (push (kimi-translate--translate-info-section section lang)
            result-sections))
    (with-temp-file output
      (set-buffer-file-coding-system 'utf-8-unix)
      (insert "-*- coding: utf-8 -*-\n")
      (insert (or prefix ""))
      (dolist (item (nreverse result-sections))
        (insert item)))
    (kimi-translate--sync-note-refs-from-source source output)
    ;; Ensure UTF-8 metadata and rebuild tag table after translation.
    (kimi-translate--ensure-info-utf8-cookie output)
    (kimi-translate--repair-info-node-boundaries output)
    (kimi-translate--normalize-info-file-headers output)
    (kimi-translate--rewrite-manual-dir-entry output)
    (kimi-translate--strip-existing-tag-tables-in-file output)
    (kimi-translate--retagify-info-file output)
    (let* ((final-content (with-temp-buffer
                            (insert-file-contents output)
                            (buffer-string)))
           (final-split (kimi-translate--split-info-by-node-headers final-content))
           (final-total (length (cdr final-split))))
      (unless (= final-total total)
        (error "Translated Info node count mismatch: expected %d, got %d" total final-total)))
    (when kimi-translate-info-ensure-dir-node
      (kimi-translate--ensure-info-dir-menu-entry output))
    (message "Translated Info written: %s" output)
    output))

;;;###autoload
(defun kimi-translate-info-build-and-open (&optional source output lang)
  "Translate Info from SOURCE to OUTPUT in LANG, then open with Info."
  (interactive)
  (let* ((src (or source (kimi-translate--read-info-source-file)))
         (out (or output (kimi-translate--read-info-output-file src)))
         (language (or lang (kimi-translate--read-lang)))
         (translated (kimi-translate-info-file src out language)))
    (info translated)))

;;;###autoload
(defun kimi-translate-info-file-background (&optional source output lang)
  "Translate SOURCE Info file into OUTPUT for LANG in background.
This command starts another batch Emacs process and returns immediately."
  (interactive
   (let* ((src (kimi-translate--read-info-source-file))
          (out (kimi-translate--read-info-output-file src))
          (language (kimi-translate--read-lang)))
     (list src out language)))
  (let* ((src (or source (kimi-translate--read-info-source-file)))
         (out (or output (kimi-translate--read-info-output-file src)))
         (language (or lang kimi-translate-target-lang))
         (output-dir (file-name-directory (expand-file-name out)))
         (library (kimi-translate--this-library-file))
         (process-name (format "%s-%d"
                               kimi-translate--info-bg-process-name
                               (truncate (float-time))))
         (process-buffer (get-buffer-create
                          (format "*%s*" process-name)))
         (eval-form (kimi-translate--make-bg-eval-form
                     library src out language)))
    (unless (file-readable-p src)
      (user-error "Source file is not readable: %s" src))
    (unless (string-empty-p kimi-translate-api-key)
      (message "Using configured API key for background translation."))
    (when (and output-dir (not (file-directory-p output-dir)))
      (make-directory output-dir t))
    (with-current-buffer process-buffer
      (erase-buffer)
      (insert (format "Starting background Info translation...\nSource: %s\nOutput: %s\nLanguage: %s\n\n"
                      src out language)))
    (make-process
     :name process-name
     :buffer process-buffer
     :command (list
               (expand-file-name invocation-name invocation-directory)
               "-Q" "--batch" "--eval" eval-form)
     :noquery t
     :sentinel #'kimi-translate--info-bg-sentinel)
    (message "Background translation started: %s (logs in %s)"
             process-name
             (buffer-name process-buffer))))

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
