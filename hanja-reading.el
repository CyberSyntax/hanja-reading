;;; hanja-reading.el --- TSV-based Hanja reading minor mode  -*- lexical-binding: t; -*-

;; Author: You
;; Version: 0.2
;; Package-Requires: ((emacs "26.1"))
;; Keywords: languages, faces
;; URL: https://example.invalid/hanja-reading

;;; Commentary:
;; Display Korean readings for Hanja characters using a TSV dictionary.
;; TSV format: col0=Hanja (single char), col1=reading (string), others ignored.
;;
;; Highlights:
;; - Caches dictionary and regex globally; no reload on each toggle.
;; - Respects font-lock LIMIT (no O(n^2) scans).
;; - Optional file notification to auto-reload and refresh buffers.
;; - Managed properties (display, help-echo) cleaned up by font-lock.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup hanja-reading nil
  "Display readings from a TSV dictionary."
  :group 'convenience)

(defcustom hanja-reading-tsv-file
  ;; Find "hanja.tsv" in the same directory as this .el file.
  (expand-file-name "hanja.tsv" (file-name-directory load-file-name))
  "TSV dictionary file. Col0=Hanja, Col1=Korean reading."
  :type 'file)

(defcustom hanja-reading-enable-file-watch t
  "If non-nil, watch the TSV file and auto-refresh when it changes."
  :type 'boolean)

(defcustom hanja-reading-synchronous-toggle t
  "If non-nil, force synchronous refontification on enable/disable.
Turning this off makes toggling faster on large buffers but updates are lazy."
  :type 'boolean)

(defface hanja-reading-face
  '((t :inherit shadow :height 0.95))
  "Face for displayed readings.")

;; Buffer-local state
(defvar-local hanja-reading--ht nil)
(defvar-local hanja-reading--regex nil)
(defvar-local hanja-reading--keywords nil)

;; Global cache: FILE (absolute string) -> plist(:mtime MTIME :ht HT :regex REGEX :watch WATCH)
(defvar hanja-reading--cache (make-hash-table :test 'equal))
(defvar hanja-reading--debounce (make-hash-table :test 'equal))

(defun hanja-reading--mtime (attrs)
  "Return mtime from ATTRS of `file-attributes', compatible across Emacs versions."
  (if (fboundp 'file-attribute-modification-time)
      (file-attribute-modification-time attrs)
    (nth 5 attrs)))

(defun hanja-reading--load-tsv (file)
  "Read FILE and build a hashtable mapping single Hanja char -> reading string."
  (let ((ht (make-hash-table :test 'equal)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))))
            (unless (or (string-match-p "\\`\\s-*\\'" line) ; empty
                        (string-prefix-p "#" line))
              (let* ((cols (split-string line "\t"))
                     (char (nth 0 cols))
                     (read (nth 1 cols)))
                (when (and char read
                           (= (length char) 1)
                           (not (string-empty-p read)))
                  ;; Prefer first entry if duplicates
                  (unless (gethash char ht)
                    (puthash char read ht))))))
          (forward-line 1))))
    ht))

(defun hanja-reading--build-regex (ht)
  "Build a charset regex for keys in HT."
  (let (chars)
    (maphash (lambda (k _v)
               (when (= (length k) 1)
                 (push (string-to-char k) chars)))
             ht)
    (when chars
      (regexp-opt-charset chars))))

(defun hanja-reading--ensure-cache (file)
  "Ensure cached dict for FILE is up-to-date. Return plist entry."
  (let* ((abs (expand-file-name file))
         (attrs (and (file-readable-p abs) (file-attributes abs)))
         (mtime (and attrs (hanja-reading--mtime attrs)))
         (entry (gethash abs hanja-reading--cache)))
    (if (and entry (equal (plist-get entry :mtime) mtime))
        entry
      (let* ((ht (or (and attrs (hanja-reading--load-tsv abs))
                     (make-hash-table :test 'equal)))
             (rx (hanja-reading--build-regex ht))
             (new (list :mtime mtime :ht ht :regex rx :watch (plist-get entry :watch))))
        (puthash abs new hanja-reading--cache)
        (when (and hanja-reading-enable-file-watch
                   (fboundp 'file-notify-add-watch))
          (hanja-reading--maybe-add-watch abs))
        new))))

(defun hanja-reading--maybe-add-watch (file)
  "Add a file-notify watch for FILE if missing."
  (when (and (fboundp 'file-notify-add-watch)
             (file-exists-p file))
    (let* ((entry (gethash file hanja-reading--cache))
           (watch (plist-get entry :watch)))
      (unless (and watch (ignore-errors (file-notify-valid-p watch)))
        (let ((w (file-notify-add-watch
                  file '(change attribute-change)
                  (lambda (_ev) (hanja-reading--on-file-change file)))))
          (setq entry (plist-put entry :watch w))
          (puthash file entry hanja-reading--cache))))))

(defun hanja-reading--on-file-change (file)
  "Debounced reaction to FILE change: reload and refresh buffers."
  (let ((timer (gethash file hanja-reading--debounce)))
    (when (timerp timer) (cancel-timer timer))
    (puthash
     file
     (run-at-time
      0.25 nil
      (lambda (f)
        (remhash f hanja-reading--debounce)
        (when (file-readable-p f)
          (hanja-reading--reload-file f)))
      file)
     hanja-reading--debounce)))

(defun hanja-reading--reload-file (file)
  "Reload FILE into cache and refresh buffers using it."
  (let* ((abs (expand-file-name file))
         (entry (or (gethash abs hanja-reading--cache)
                    (hanja-reading--ensure-cache abs)))
         (ht (hanja-reading--load-tsv abs))
         (rx (hanja-reading--build-regex ht))
         (attrs (and (file-readable-p abs) (file-attributes abs)))
         (mtime (and attrs (hanja-reading--mtime attrs))))
    (setq entry (plist-put entry :ht ht))
    (setq entry (plist-put entry :regex rx))
    (setq entry (plist-put entry :mtime mtime))
    (puthash abs entry hanja-reading--cache)
    (hanja-reading--refresh-buffers abs)))

(defun hanja-reading--apply-props ()
  "Apply display/help-echo properties for current match (subexp 0)."
  (let* ((s (match-string-no-properties 0))
         (r (and hanja-reading--ht (gethash s hanja-reading--ht))))
    (when r
      (add-text-properties
       (match-beginning 0) (match-end 0)
       (list 'display (propertize r 'face 'hanja-reading-face)
             'help-echo (format "原字: %s" s)))))
  ;; Return nil so font-lock doesn't try to add a face.
  nil)

(defun hanja-reading--make-keywords ()
  "Build font-lock keywords for current buffer-local regex."
  (when hanja-reading--regex
    `((,hanja-reading--regex
       (0 (hanja-reading--apply-props) nil t)))))

(defun hanja-reading--refresh-buffers (abs-file)
  "Refresh all buffers using ABS-FILE as dictionary."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (bound-and-true-p hanja-reading-mode)
                 (string= (expand-file-name hanja-reading-tsv-file) abs-file))
        (let* ((entry (gethash abs-file hanja-reading--cache))
               (ht    (plist-get entry :ht))
               (regex (plist-get entry :regex)))
          ;; Update ht
          (setq hanja-reading--ht ht)
          ;; Replace keywords if regex changed
          (unless (equal hanja-reading--regex regex)
            (when hanja-reading--keywords
              (font-lock-remove-keywords nil hanja-reading--keywords))
            (setq hanja-reading--regex regex
                  hanja-reading--keywords (hanja-reading--make-keywords))
            (when hanja-reading--keywords
              (font-lock-add-keywords nil hanja-reading--keywords 'append)))
          (font-lock-flush)
          (when hanja-reading-synchronous-toggle
            (font-lock-ensure)))))))

;;;###autoload
(define-minor-mode hanja-reading-mode
  "Temporarily display Korean readings for Hanja using a TSV dictionary."
  :lighter " HanjaR"
  (if hanja-reading-mode
      (progn
        ;; Make font-lock manage our properties
        (setq-local font-lock-extra-managed-props
                    (cl-remove-duplicates
                     (append '(display help-echo) font-lock-extra-managed-props)))
        ;; Load or reuse cache
        (let* ((abs (expand-file-name hanja-reading-tsv-file))
               (entry (hanja-reading--ensure-cache abs)))
          (setq hanja-reading--ht (plist-get entry :ht))
          (setq hanja-reading--regex (plist-get entry :regex))
          (setq hanja-reading--keywords (hanja-reading--make-keywords))
          (when hanja-reading--keywords
            (font-lock-add-keywords nil hanja-reading--keywords 'append)))
        (font-lock-flush)
        (when hanja-reading-synchronous-toggle
          (font-lock-ensure)))
    ;; Disable
    (when hanja-reading--keywords
      (font-lock-remove-keywords nil hanja-reading--keywords))
    (setq hanja-reading--keywords nil
          hanja-reading--regex nil
          hanja-reading--ht nil)
    (font-lock-flush)
    (when hanja-reading-synchronous-toggle
      (font-lock-ensure))))

;;;###autoload
(defun hanja-reading-reload ()
  "Reload current `hanja-reading-tsv-file' and refresh buffers."
  (interactive)
  (hanja-reading--reload-file (expand-file-name hanja-reading-tsv-file)))

;;;###autoload
(global-set-key (kbd "C-c h") #'hanja-reading-mode)

(provide 'hanja-reading)
;;; hanja-reading.el ends here
