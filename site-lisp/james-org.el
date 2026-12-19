;;; james-org.el --- Org mode configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Org capture, attachment, agenda, and personal workflow configuration.

;;; Code:

(require 'cl-lib)
(require 'dnd)
(require 'james-org-image)
(require 'org)
(require 'org-element)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)

(defvar org-agenda-custom-commands)
(defvar org-capture-templates)
(defvar james/--capture-file-title nil
  "Title entered while creating a new Org file through capture.")

(defconst james/org-open-loops-filename "todo-tasks.org"
  "Org file containing the central open-loops checklist.")

(defconst james/org-open-loops-heading "Open Loops"
  "Heading containing the central open-loops checklist.")

(defconst james/org-tasks-heading "Tasks"
  "Heading containing tasks that can become open loops.")

(defgroup james-org nil
  "Personal Org mode configuration."
  :group 'org)

(defface james/org-timestamp-overdue
  '((t (:inherit org-date :foreground "firebrick" :weight bold)))
  "Face for active timestamps before today's calendar date."
  :group 'james-org)

(defface james/org-timestamp-today
  '((t (:inherit org-date :foreground "DarkGoldenrod" :weight bold)))
  "Face for active timestamps on today's calendar date."
  :group 'james-org)

(defvar-local james/org--timestamp-face nil
  "Face selected by the active timestamp font-lock matcher.")

(defvar-local james/org--timestamp-fontification-day nil
  "Calendar date when this buffer's timestamps were last refreshed.")

(defun james/org--match-due-timestamp (limit)
  "Find an active timestamp due today or earlier before LIMIT.
Match timestamps anywhere in Org text, including checkbox items, but
exclude timestamp-like text in source blocks, comments, and inline code.
Compare calendar dates, ignoring any time of day or repeater suffix."
  (let ((today (calendar-absolute-from-gregorian (calendar-current-date)))
        found)
    (while (and (not found) (re-search-forward org-ts-regexp limit t))
      (let ((date (save-match-data
                    (condition-case nil
                        (org-time-string-to-absolute (match-string-no-properties 0))
                      (error nil))))
            (timestamp-p
             (save-match-data
               (save-excursion
                 (goto-char (match-beginning 0))
                 (eq (org-element-type (org-element-context)) 'timestamp)))))
        (when (and timestamp-p date (<= date today))
          (setq james/org--timestamp-face
                (if (= date today)
                    'james/org-timestamp-today
                  'james/org-timestamp-overdue)
                found t))))
    found))

(defun james/org--refresh-timestamp-faces ()
  "Refresh date-sensitive timestamp faces after the calendar date changes."
  (let ((today (calendar-current-date)))
    (unless (equal today james/org--timestamp-fontification-day)
      (setq james/org--timestamp-fontification-day today)
      (font-lock-flush))))

(defun james/org-highlight-due-timestamps ()
  "Highlight active timestamps due today or earlier in this Org buffer."
  (font-lock-add-keywords
   nil '((james/org--match-due-timestamp
          (0 james/org--timestamp-face prepend))) 'append)
  (setq james/org--timestamp-fontification-day (calendar-current-date))
  (add-hook 'post-command-hook #'james/org--refresh-timestamp-faces nil t))

(add-hook 'org-mode-hook #'james/org-highlight-due-timestamps)

(defcustom james/org-attachment-root "attachments"
  "Root directory used to store Org attachments.
Relative paths are resolved against `org-directory'.  Absolute paths may
place attachments outside the Org collection.  The Org file's collection-
relative path is mirrored below this directory without its extension."
  :type 'directory
  :group 'james-org)

;; Defaults: Set org directories in local.el
(setq org-directory "~/org")
(setq org-agenda-files '("~/org"))

(setq org-agenda-span 10)
(setq org-todo-keywords
      '((sequence "TODO(t)" "WAITING(w)" "ON HOLD(h)" "|" "DONE(d)" "OBE(c)")))
(setq org-tags-column 0)
(setq org-startup-indented t)
(setq org-startup-with-inline-images t)
(setq org-image-actual-width '(500))
(setq org-hide-emphasis-markers t)
(setq org-pretty-entities t)
(setq org-use-sub-superscripts nil)
(setq org-goto-interface 'outline-path-completion
      org-outline-path-complete-in-steps nil)
(add-hook 'org-mode-hook 'auto-save-visited-mode)
(add-hook 'org-mode-hook (lambda () (setq line-spacing 0.3)))


(set-face-attribute 'org-level-1 nil :height 1.3 :weight 'bold)
(set-face-attribute 'org-level-2 nil :height 1.2 :weight 'bold)
(set-face-attribute 'org-level-3 nil :height 1.1 :weight 'semi-bold)
(set-face-attribute 'org-level-4 nil :height 1.05 :weight 'semi-bold)

(use-package visual-fill-column
  :hook (org-mode . visual-fill-column-mode)
  :custom
  (visual-fill-column-width 90)
  (visual-fill-column-center-text t))

(require 'rich2org)

(setq org-file-apps
      '((directory . "open %s")
        ("\\.org\\(?:_archive\\)?\\'" . emacs)
        (t . "open %s")))

(defvar james/org-download-source-name nil
  "Source name override used while formatting an Org image filename.")

(defvar james/org-image-title-from-ocr nil
  "Non-nil while inserting an image whose filename should come from OCR.")

(defconst james/org-powerpoint-extensions
  '("pot" "potm" "potx" "pps" "ppsm" "ppsx" "ppt" "pptm" "pptx")
  "Filename extensions recognized as PowerPoint documents.")

(defconst james/org-word-extensions
  '("doc" "docm" "docx" "dot" "dotm" "dotx")
  "Filename extensions recognized as Word documents.")

(defconst james/org-excel-extensions
  '("xla" "xlam" "xls" "xlsb" "xlsm" "xlsx" "xlt" "xltm" "xltx")
  "Filename extensions recognized as Excel documents.")

(defconst james/org-other-document-extensions
  '("csv" "epub" "key" "markdown" "md" "numbers" "odp" "ods" "odt"
    "pages" "rtf" "tex" "txt")
  "Other document extensions that receive a generic link icon.")

(defun james/org-storage-directory (kind &optional org-file storage-root)
  "Return the KIND storage directory for ORG-FILE.
ORG-FILE defaults to the variable `buffer-file-name'.  Its path relative
to the Org collection is mirrored below STORAGE-ROOT.  When STORAGE-ROOT
is nil, use the collection's KIND directory.  Relative storage roots are
resolved against `org-directory'."
  (let* ((org-file (or org-file buffer-file-name))
         (root (file-name-as-directory (expand-file-name org-directory))))
    (unless org-file
      (user-error "Save this Org buffer before adding files"))
    (let* ((relative (file-relative-name (expand-file-name org-file) root))
           (first-component (car (split-string relative "[/\\\\]" t))))
      (when (equal first-component "..")
        (user-error "Org file is outside org-directory: %s" org-file))
      (let ((storage-relative
             (mapconcat #'james/org-image--onedrive-safe-component
                        (split-string (file-name-sans-extension relative)
                                      "[/\\\\]" t)
                        "/")))
        (expand-file-name
         storage-relative
         (file-name-as-directory
          (expand-file-name (or storage-root kind) root)))))))

(defun james/org-image-directory (&optional org-file)
  "Return the image directory for ORG-FILE under `org-directory'."
  (james/org-storage-directory "images" org-file))

(defun james/org-attachment-directory (&optional org-file)
  "Return the configured attachment directory for ORG-FILE."
  (james/org-storage-directory
   "attachments" org-file james/org-attachment-root))

(defun james/org-download-file-name (filename)
  "Format org-download FILENAME using the Org image naming convention."
  (let* ((source (or james/org-download-source-name filename))
         (sanitized (james/org-image--sanitized-name source))
         (timestamped (concat (james/org--timestamp-prefix) sanitized)))
    (james/org-image--unique-name (james/org-image-directory) timestamped)))

(defun james/org-attachment-file-name (filename)
  "Format FILENAME using the Org attachment naming convention."
  (let* ((sanitized (james/org-image--sanitized-name filename))
         (timestamped (concat (james/org--timestamp-prefix) sanitized)))
    (james/org-image--unique-name
     (james/org-attachment-directory) timestamped)))

(defun james/org-attachment-file-p (filename)
  "Return non-nil when FILENAME should use the attachment workflow."
  (let ((extension (downcase (or (file-name-extension filename) ""))))
    (and (not (string-empty-p extension))
         (not (james/org-image-file-p filename))
         (not (member extension '("org" "org_archive"))))))

(defun james/org--link-target-extension (target)
  "Return the lowercase filename extension from link TARGET."
  (let* ((filename (url-filename (url-generic-parse-url target)))
         (filename (car (split-string (or filename "") "[?#]"))))
    (downcase (or (file-name-extension (url-unhex-string filename)) ""))))

(defun james/org--document-link-icon (target &optional attachment)
  "Return an icon for document TARGET, or nil.
When ATTACHMENT is non-nil, return the generic attachment icon for any
target that is not a recognized PowerPoint, Word, Excel, or PDF document."
  (let ((extension (james/org--link-target-extension target)))
    (cond
     ((member extension james/org-powerpoint-extensions) "📊")
     ((member extension james/org-word-extensions) "📄")
     ((member extension james/org-excel-extensions) "📈")
     ((equal extension "pdf") "📕")
     ((or attachment
          (member extension james/org-other-document-extensions))
      "📎"))))

(defun james/org--link-description (target description &optional attachment)
  "Add TARGET's document icon to DESCRIPTION when appropriate.
ATTACHMENT has the same meaning as in `james/org--document-link-icon'."
  (save-match-data
    (if-let* ((icon (or (james/org--document-link-icon target attachment)
                        (james/org--document-link-icon description))))
        (format "%s %s" icon description)
      description)))

(defun james/org-attachment--local-file (uri)
  "Return the local filename represented by URI, or nil."
  (let* ((parsed (url-generic-parse-url uri))
         (host (url-host parsed)))
    (when (and (equal (url-type parsed) "file")
               (member host (list nil "" "localhost" (system-name))))
      (url-unhex-string (url-filename parsed)))))

(defun james/org-attachment-insert (source)
  "Copy SOURCE into this Org file's attachment directory and insert a link."
  (interactive "fAttach file: ")
  (unless (derived-mode-p 'org-mode)
    (user-error "Attachments can only be added from an Org buffer"))
  (let* ((source (expand-file-name source))
         (directory (james/org-attachment-directory))
         (source-extension (downcase (or (file-name-extension source) ""))))
    (unless (file-regular-p source)
      (user-error "Attachment is not a regular file: %s" source))
    (when (or (james/org-image-file-p source)
              (member source-extension '("org" "org_archive")))
      (user-error "Use the image or Org link workflow for: %s" source))
    (make-directory directory t)
    (let ((target
           (if (file-in-directory-p source directory)
               source
             (expand-file-name
              (james/org-attachment-file-name source) directory))))
      (unless (file-equal-p source target)
        (copy-file source target nil t nil t))
      (insert (org-link-make-string
               (concat "file:"
                       (org-link-escape (file-relative-name target)))
               (james/org--link-description
                source (file-name-nondirectory source) t))
              "\n")
      target)))

(defun james/org-attachment-download (uri)
  "Download the attachment at URI and insert a relative Org link."
  (let* ((parsed (url-generic-parse-url uri))
         (source-name
          (file-name-nondirectory (url-unhex-string (url-filename parsed))))
         (directory (james/org-attachment-directory)))
    (unless (james/org-attachment-file-p source-name)
      (user-error "URI does not identify an attachment: %s" uri))
    (make-directory directory t)
    (let ((target
           (expand-file-name
            (james/org-attachment-file-name source-name) directory)))
      (url-copy-file uri target nil)
      (insert (org-link-make-string
               (concat "file:"
                       (org-link-escape (file-relative-name target)))
               (james/org--link-description uri source-name t))
              "\n")
      target)))

(defun james/org-download-dnd-with-attachments (orig-fun uri action)
  "Route non-image URI drops to attachments, otherwise call ORIG-FUN."
  (let* ((parsed (url-generic-parse-url uri))
         (source (james/org-attachment--local-file uri))
         (remote-name
          (file-name-nondirectory (url-unhex-string (url-filename parsed)))))
    (cond
     ((and (derived-mode-p 'org-mode)
           source
           (file-regular-p source)
           (james/org-attachment-file-p source))
      (james/org-attachment-insert source)
      action)
     ((and (derived-mode-p 'org-mode)
           (member (url-type parsed) '("ftp" "http" "https"))
           (james/org-attachment-file-p remote-name))
      (james/org-attachment-download uri)
      action)
     (t
      (let ((james/org-image-title-from-ocr t))
        (funcall orig-fun uri action))))))

(defun james/org-download-directory (orig-fun)
  "Use the collection image directory in Org, otherwise call ORIG-FUN."
  (if (derived-mode-p 'org-mode)
      (let ((directory (james/org-image-directory)))
        (make-directory directory t)
        directory)
    (funcall orig-fun)))

(defun james/org-download-clipboard-without-id-property (orig-fun
                                                         &optional basename)
  "Call ORIG-FUN without an ID drawer, naming the image from BASENAME."
  (let ((basename (or basename "clipboard.png")))
    (cl-letf (((symbol-function 'org-id-get-create) #'ignore))
      (funcall orig-fun basename))))

(defun james/org-download-base64-with-image-name (orig-fun &rest args)
  "Call ORIG-FUN with ARGS using image.png pending an OCR-based name."
  (let ((james/org-download-source-name "image.png")
        (james/org-image-title-from-ocr t))
    (apply orig-fun args)))

(defun james/org-download-screenshot-with-ocr-title (orig-fun &rest args)
  "Call ORIG-FUN with ARGS and mark its image for OCR-based naming."
  (let ((james/org-image-title-from-ocr t))
    (apply orig-fun args)))

;;; Searchable slide images

(defcustom james/org-ocr-enabled t
  "Automatically recognize text in newly inserted Org images."
  :type 'boolean
  :group 'james-org)

(defcustom james/org-ocr-program "tesseract"
  "Executable used for local image text recognition."
  :type 'string
  :group 'james-org)

(defcustom james/org-ocr-arguments '("-l" "eng" "--psm" "11")
  "Tesseract arguments following the input file and stdout destination.
Sparse-text mode suits slides.  Use --psm 3 for automatic page layout."
  :type '(repeat string)
  :group 'james-org)

(defcustom james/org-ocr-timeout 120
  "Maximum number of seconds allowed for a single OCR process."
  :type 'natnum
  :group 'james-org)

(cl-defstruct (james/org-ocr-job (:constructor james/org-ocr--make-job))
  marker anchor link drawer file hash arguments download force rename)

(defvar james/org-ocr--queue nil "Image recognition jobs awaiting execution.")
(defvar james/org-ocr--process nil "Currently running image recognition process.")
(defvar james/org-ocr--downloads (make-hash-table :test #'equal)
  "Download paths mapped to mutable completion status cells.")

(defun james/org-ocr--log (format-string &rest arguments)
  "Report FORMAT-STRING with ARGUMENTS and retain it in an OCR log."
  (let ((text (apply #'format format-string arguments)))
    (with-current-buffer (get-buffer-create "*Org OCR log*")
      (goto-char (point-max))
      (insert text "\n"))
    (message "OCR: %s" text)))

(defun james/org-ocr--drawer (link-end)
  "Return the OCR drawer immediately after LINK-END, or nil."
  (save-excursion
    (goto-char link-end)
    (forward-line 1)
    (when (looking-at "[ \t]*:OCR:[ \t]*$")
      (let ((element (org-element-at-point)))
        (when (eq (org-element-type element) 'drawer)
          (cons (org-element-property :begin element)
                (save-excursion
                  (re-search-forward "^[ \t]*:END:[ \t]*$"
                                     (org-element-property :end element) t)
                  (min (point-max) (1+ (line-end-position))))))))))

(defun james/org-ocr--hash (file)
  "Return a SHA256 content hash for local image FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun james/org-ocr--valid-p (job)
  "Check that JOB still refers to its original link and drawer."
  (let* ((marker (james/org-ocr-job-marker job))
         (buffer (marker-buffer marker)))
    (and (buffer-live-p buffer)
         (eq (overlay-buffer (james/org-ocr-job-anchor job)) buffer)
         (with-current-buffer buffer
           (save-excursion
             (save-restriction
               (widen)
               (goto-char marker)
               (let* ((end (+ (point) (length (james/org-ocr-job-link job))))
                      (drawer (and (<= end (point-max))
                                   (james/org-ocr--drawer end))))
                 (and (derived-mode-p 'org-mode)
                      (not buffer-read-only)
                      (= (overlay-start (james/org-ocr-job-anchor job)) (point))
                      (= (overlay-end (james/org-ocr-job-anchor job)) end)
                      (<= end (point-max))
                      (equal (buffer-substring-no-properties (point) end)
                             (james/org-ocr-job-link job))
                      ;; Do not split a paragraph edited after the link.
                      (save-excursion
                        (goto-char end)
                        (looking-at "[ \t]*$"))
                      (equal (expand-file-name
                              (org-link-unescape
                               (or (org-element-property
                                    :path (org-element-context)) "")))
                             (james/org-ocr-job-file job))
                      (equal (and drawer
                                  (buffer-substring-no-properties
                                   (car drawer) (cdr drawer)))
                             (james/org-ocr-job-drawer job))))))))))

(defun james/org-ocr--clean-text (text)
  "Normalize whitespace in recognized TEXT without guessing its reading order.
Remove empty lines, normalize line endings and page breaks, and collapse
horizontal whitespace.  Keep nonempty line boundaries and punctuation."
  (setq text (replace-regexp-in-string
              (regexp-opt '("\r\n" "\r" "\f" "\u2028" "\u2029")) "\n" text))
  (string-join
   (delq nil
         (mapcar
          (lambda (line)
            (let ((clean (string-trim
                          (replace-regexp-in-string
                           "[ \t\u00a0\u202f]+" " " line))))
              (unless (string-empty-p clean) clean)))
          (split-string text "\n")))
   "\n"))

(defun james/org-ocr--format-text (text indent)
  "Clean TEXT and escape its lines for an OCR drawer at INDENT."
  (mapconcat (lambda (line) (concat indent ": " line "\n"))
             (split-string (james/org-ocr--clean-text text) "\n" t) ""))

(defun james/org-ocr--title-filename (title file)
  "Return a sanitized filename for FILE using layout-derived TITLE."
  (when (and title (string-match-p "[[:alnum:]]" title))
    (let* ((extension (file-name-extension file))
           (basename (file-name-nondirectory file))
           (prefix (if (string-match "\\`[0-9]\\{12\\}-" basename)
                       (match-string 0 basename)
                     (james/org--timestamp-prefix))))
      (concat prefix
              (james/org-image--sanitized-name
               (concat title (if extension (concat "." extension) "")))))))

(defun james/org-ocr--rename-from-title (job title)
  "Rename JOB's image from TITLE and update its link.
Return the new filename, or nil when TITLE is unusable."
  (when-let* ((filename (james/org-ocr--title-filename
                         title (james/org-ocr-job-file job))))
    (let* ((old-file (james/org-ocr-job-file job))
           (directory (file-name-directory old-file))
           (filename (if (equal filename (file-name-nondirectory old-file))
                         filename
                       (james/org-image--unique-name directory filename)))
           (new-file (expand-file-name filename directory)))
      (unless (equal old-file new-file)
        (let* ((marker (james/org-ocr-job-marker job))
               (start (marker-position marker))
               (element (save-excursion
                          (goto-char start)
                          (org-element-context)))
               (description
                (when-let* ((begin (org-element-property :contents-begin element))
                            (end (org-element-property :contents-end element)))
                  (buffer-substring-no-properties begin end)))
               (new-link
                (org-link-make-string
                 (concat "file:"
                         (org-link-escape (file-relative-name new-file)))
                 description)))
          (rename-file old-file new-file)
          (condition-case err
              (atomic-change-group
                (goto-char start)
                (delete-region start (+ start (length (james/org-ocr-job-link job))))
                (insert new-link))
            (error
             (when (and (file-exists-p new-file)
                        (not (file-exists-p old-file)))
               (rename-file new-file old-file))
             (signal (car err) (cdr err))))
          (setf (james/org-ocr-job-file job) new-file
                (james/org-ocr-job-link job) new-link)
          (when (equal org-download-path-last-file old-file)
            (setq org-download-path-last-file new-file))
          (when (and (bound-and-true-p org-inline-image-overlays)
                     (fboundp 'org-redisplay-inline-images))
            (ignore-errors (org-redisplay-inline-images)))))
      new-file)))

(defun james/org-ocr--apply (job text &optional title)
  "Insert TEXT and use optional TITLE for JOB if the original is intact.
Return non-nil when applied.  Never save or reload the visiting file."
  (when (and (james/org-ocr--valid-p job)
             (equal (james/org-ocr-job-hash job)
                    (james/org-ocr--hash (james/org-ocr-job-file job))))
    (with-current-buffer (marker-buffer (james/org-ocr-job-marker job))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (james/org-ocr-job-marker job))
          (let* ((end (+ (point) (length (james/org-ocr-job-link job))))
                 (drawer (james/org-ocr--drawer end))
                 (indent (make-string (current-column) ?\s)))
            (undo-boundary)
            (atomic-change-group
              (if drawer
                  (progn (goto-char (car drawer))
                         (delete-region (car drawer) (cdr drawer)))
                (goto-char end)
                (end-of-line)
                (if (eobp) (insert "\n") (forward-char 1)))
              (let ((start (point)))
                (insert indent ":OCR:\n"
                        indent ": sha256: " (james/org-ocr-job-hash job) "\n"
                        indent ": options: "
                        (prin1-to-string (james/org-ocr-job-arguments job)) "\n")
                ;; Fixed-width lines cannot become headings or close drawers.
                (insert (james/org-ocr--format-text text indent))
                (insert indent ":END:\n")
                (goto-char start)
                (org-fold-hide-drawer-toggle t)))
            (when (james/org-ocr-job-rename job)
              (condition-case err
                  (unless (james/org-ocr--rename-from-title job title)
                    (james/org-ocr--log
                     "Kept original filename; no layout title found: %s"
                     (james/org-ocr-job-file job)))
                (error
                 (james/org-ocr--log
                  "Kept original filename; rename failed for %s: %s"
                  (james/org-ocr-job-file job)
                  (error-message-string err)))))
            (undo-boundary)))))
    t))

(defun james/org-ocr--cleanup-drawer (drawer)
  "Clean an existing generated OCR DRAWER, preserving its metadata.
Return `changed', `unchanged', or `skipped' for an unrecognized format."
  (save-excursion
    (goto-char (org-element-property :begin drawer))
    (let ((indent (make-string (current-indentation) ?\s))
          (end (org-element-property :contents-end drawer)))
      (forward-line 1)
      (if (not (and end
                    (looking-at (concat "[ \t]*: sha256: [0-9a-f]+[ \t]*\n"
                                        "[ \t]*: options: [^\n]*\n"))))
          'skipped
        (goto-char (match-end 0))
        (let* ((begin (point))
               (old (buffer-substring-no-properties begin end))
               (lines (split-string old "\n"))
               (prefix "\\`[ \t]*:\\(?: \\|\\'\\)")
               (blank "\\`[ \t]*\\'"))
          (if (not (cl-every (lambda (line)
                              (or (string-match-p blank line)
                                  (string-match-p prefix line)))
                            lines))
              'skipped
            (let ((clean (james/org-ocr--format-text
                          (mapconcat
                           (lambda (line) (replace-regexp-in-string prefix "" line))
                           lines "\n")
                          indent)))
              (if (equal old clean)
                  'unchanged
                (delete-region begin end)
                (insert clean)
                (goto-char (org-element-property :begin drawer))
                (org-fold-hide-drawer-toggle t)
                'changed))))))))

(defun james/org-ocr-cleanup-buffer ()
  "Tidy generated OCR drawers in this buffer without running OCR again.
Preserve metadata and other note content; leave changes for normal saving.
Unrecognized drawer formats are skipped.  Respect the current narrowing."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Use this command in Org mode"))
  (barf-if-buffer-read-only)
  (let ((changed 0) (skipped 0) drawers)
    (org-element-map (org-element-parse-buffer) 'drawer
      (lambda (drawer)
        (when (equal (org-element-property :drawer-name drawer) "OCR")
          (push drawer drawers))))
    (save-excursion
      (undo-boundary)
      (atomic-change-group
        ;; Work backwards so earlier parsed positions remain valid.
        (dolist (drawer drawers)
          (pcase (james/org-ocr--cleanup-drawer drawer)
            ('changed (cl-incf changed))
            ('skipped (cl-incf skipped)))))
      (undo-boundary))
    (message "OCR: cleaned %d drawer(s), skipped %d unrecognized format(s)"
             changed skipped)))

(defun james/org-ocr-fold-drawers ()
  "Collapse OCR drawers using Org's native, searchable folding."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*:OCR:[ \t]*$" nil t)
        (org-fold-hide-drawer-toggle t t))))
  (add-hook 'after-revert-hook #'james/org-ocr-fold-drawers nil t))

(defun james/org-ocr-exclude-from-export (_backend)
  "Remove OCR drawers from the temporary export buffer for _BACKEND."
  (let (ranges)
    (org-element-map (org-element-parse-buffer) 'drawer
      (lambda (drawer)
        (when (equal (org-element-property :drawer-name drawer) "OCR")
          (push (cons (org-element-property :begin drawer)
                      (org-element-property :end drawer)) ranges))))
    (dolist (range ranges)
      (delete-region (car range) (cdr range)))))

(add-hook 'org-mode-hook #'james/org-ocr-fold-drawers)

(defun james/org-ocr-reveal-search-result ()
  "Reveal an OCR drawer when Consult navigates to one of its lines."
  (when (derived-mode-p 'org-mode)
    (let ((drawer (org-element-lineage (org-element-context) '(drawer) t)))
      (when (equal (org-element-property :drawer-name drawer) "OCR")
        (org-fold-show-context 'isearch)))))

(with-eval-after-load 'consult
  (add-hook 'consult-after-jump-hook #'james/org-ocr-reveal-search-result))

(with-eval-after-load 'ox
  (add-hook 'org-export-before-processing-functions
            #'james/org-ocr-exclude-from-export))

(defun james/org-ocr--release (job)
  "Release the buffer anchors retained by JOB."
  (delete-overlay (james/org-ocr-job-anchor job))
  (set-marker (james/org-ocr-job-marker job) nil))

(defun james/org-ocr--complete (job text &optional title)
  "Apply TEXT and optional layout TITLE, then complete JOB."
  (james/org-ocr--log
   "%s: %s"
   (if (james/org-ocr--apply job text title)
       "Updated" "Skipped changed or closed buffer/image")
   (james/org-ocr-job-file job))
  (james/org-ocr--release job)
  (setq james/org-ocr--process nil)
  (james/org-ocr--pump))

(defun james/org-ocr--finish-title (process _event)
  "Apply layout title from completed PROCESS; _EVENT is ignored."
  (when (and (memq (process-status process) '(exit signal))
             (not (process-get process 'finished)))
    (process-put process 'finished t)
    (let ((job (process-get process 'job))
          (text (process-get process 'text))
          (output (process-buffer process))
          (errors (process-get process 'errors))
          title)
      (when-let* ((timer (process-get process 'timer))) (cancel-timer timer))
      (condition-case err
          (if (and (eq (process-status process) 'exit)
                   (zerop (process-exit-status process)))
              (setq title
                    (plist-get
                     (james/org-image-title-from-tsv
                      (with-current-buffer output (buffer-string)))
                     :title))
            (james/org-ocr--log
             "Title OCR failed %s: %s" (james/org-ocr-job-file job)
             (with-current-buffer errors (string-trim (buffer-string)))))
        (error (james/org-ocr--log "Title OCR: %s" (error-message-string err))))
      (kill-buffer output)
      (kill-buffer errors)
      (james/org-ocr--complete job text title))))

(defun james/org-ocr--start-title (job text)
  "Start layout-aware title recognition for JOB, retaining OCR TEXT."
  (let ((output (generate-new-buffer " *Org OCR title output*"))
        (errors (generate-new-buffer " *Org OCR title errors*"))
        (file (james/org-ocr-job-file job)))
    (condition-case err
        (let* ((default-directory temporary-file-directory)
               (process
                (make-process
                 :name "org-ocr-title" :buffer output :stderr errors
                 :command (append (list james/org-ocr-program file "stdout")
                                  (james/org-ocr-job-arguments job) '("tsv"))
                 :coding 'utf-8-unix :connection-type 'pipe :noquery t
                 :sentinel #'james/org-ocr--finish-title)))
          (process-put process 'job job)
          (process-put process 'text text)
          (process-put process 'errors errors)
          (process-put process 'timer
                       (run-at-time
                        james/org-ocr-timeout nil
                        (lambda ()
                          (when (process-live-p process)
                            (james/org-ocr--log "Title timed out: %s" file)
                            (delete-process process)))))
          (setq james/org-ocr--process process))
      (error
       (kill-buffer output)
       (kill-buffer errors)
       (signal (car err) (cdr err))))))

(defun james/org-ocr--finish (process _event)
  "Apply completed OCR PROCESS output; _EVENT is the process notification."
  (when (and (memq (process-status process) '(exit signal))
             (not (process-get process 'finished)))
    (process-put process 'finished t)
    (let ((job (process-get process 'job))
          (output (process-buffer process))
          (errors (process-get process 'errors)))
      (when-let* ((timer (process-get process 'timer))) (cancel-timer timer))
      (condition-case err
          (if (and (eq (process-status process) 'exit)
                   (zerop (process-exit-status process)))
              (let ((text (with-current-buffer output (buffer-string))))
                (kill-buffer output)
                (kill-buffer errors)
                (if (james/org-ocr-job-rename job)
                    (condition-case title-error
                        (james/org-ocr--start-title job text)
                      (error
                       (james/org-ocr--log
                        "Title OCR failed to start: %s"
                        (error-message-string title-error))
                       (james/org-ocr--complete job text)))
                  (james/org-ocr--complete job text)))
            (james/org-ocr--log
             "Failed %s: %s" (james/org-ocr-job-file job)
             (with-current-buffer errors (string-trim (buffer-string))))
            (kill-buffer output)
            (kill-buffer errors)
            (james/org-ocr--release job)
            (setq james/org-ocr--process nil)
            (james/org-ocr--pump))
        (error
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors))
         (james/org-ocr--log "%s" (error-message-string err))
         (james/org-ocr--release job)
         (setq james/org-ocr--process nil)
         (james/org-ocr--pump))))))

(defun james/org-ocr--start (job)
  "Start a local OCR process for JOB, or return nil if already current."
  (let* ((file (james/org-ocr-job-file job))
         (hash (james/org-ocr--hash file))
         (drawer (james/org-ocr-job-drawer job))
         (options (prin1-to-string (james/org-ocr-job-arguments job))))
    (setf (james/org-ocr-job-hash job) hash)
    (if (and (not (james/org-ocr-job-force job)) drawer
             (string-match-p (regexp-quote (concat ": sha256: " hash "\n")) drawer)
             (string-match-p (regexp-quote (concat ": options: " options "\n")) drawer))
        (progn (james/org-ocr--log "Unchanged: %s" file) nil)
      (let ((output (generate-new-buffer " *Org OCR output*"))
            (errors (generate-new-buffer " *Org OCR errors*")))
        (condition-case err
            (let* ((default-directory temporary-file-directory)
                   (process
                    (make-process
                     :name "org-ocr" :buffer output :stderr errors
                     :command (append (list james/org-ocr-program file "stdout")
                                      (james/org-ocr-job-arguments job))
                     :coding 'utf-8-unix :connection-type 'pipe :noquery t
                     :sentinel #'james/org-ocr--finish)))
              (process-put process 'job job)
              (process-put process 'errors errors)
              (process-put process 'timer
                           (run-at-time james/org-ocr-timeout nil
                                        (lambda ()
                                          (when (process-live-p process)
                                            (james/org-ocr--log "Timed out: %s" file)
                                            (delete-process process)))))
              (setq james/org-ocr--process process))
          (error
           (kill-buffer output)
           (kill-buffer errors)
           (signal (car err) (cdr err))))))))

(defun james/org-ocr--pump ()
  "Run ready jobs serially, leaving incomplete downloads queued."
  (let (job)
    (while (and (not james/org-ocr--process)
                (setq job
                      (cl-find-if
                       (lambda (candidate)
                         (not (eq (car (james/org-ocr-job-download candidate))
                                  'pending)))
                       james/org-ocr--queue)))
      (setq james/org-ocr--queue (delq job james/org-ocr--queue))
      (condition-case err
          (if (or (eq (car (james/org-ocr-job-download job)) 'failed)
                  (not (james/org-ocr--valid-p job)))
              (james/org-ocr--log "Skipped changed buffer or failed download: %s"
                                  (james/org-ocr-job-file job))
            (james/org-ocr--start job))
        (error (james/org-ocr--log "Failed %s: %s"
                                 (james/org-ocr-job-file job)
                                 (error-message-string err))))
      (unless james/org-ocr--process
        (james/org-ocr--release job)))))

(defun james/org-ocr--enqueue (element &optional force)
  "Queue the image link ELEMENT for recognition.
With FORCE, rerun even when its stored hash is current."
  (let* ((path (org-element-property :path element))
         (file (and path (expand-file-name (org-link-unescape path))))
         (begin (org-element-property :begin element))
         (end (- (org-element-property :end element)
                 (org-element-property :post-blank element))))
    (when (and (equal (org-element-property :type element) "file")
               (james/org-image-file-p file))
      (when (file-remote-p file) (user-error "OCR requires a local image"))
      (unless (executable-find james/org-ocr-program)
        (user-error "Cannot find OCR executable: %s" james/org-ocr-program))
      (unless (save-excursion (goto-char end) (looking-at "[ \t]*$"))
        (user-error "OCR needs an image link at the end of its line"))
      (unless (cl-some
               (lambda (job)
                 (let ((marker (james/org-ocr-job-marker job)))
                   (and (eq (marker-buffer marker) (current-buffer))
                        (equal (marker-position marker) begin))))
               (append james/org-ocr--queue
                       (when james/org-ocr--process
                         (list (process-get james/org-ocr--process 'job)))))
        (let* ((drawer (james/org-ocr--drawer end))
               (anchor (make-overlay begin end nil t nil))
               (job (james/org-ocr--make-job
                     :marker (copy-marker begin t)
                     :anchor anchor
                      :link (buffer-substring-no-properties begin end)
                      :drawer (and drawer (buffer-substring-no-properties
                                           (car drawer) (cdr drawer)))
                     :file file :arguments (copy-sequence james/org-ocr-arguments)
                     :download (gethash file james/org-ocr--downloads)
                     :force force
                     :rename james/org-image-title-from-ocr)))
          ;; A deleted link must not be confused with an identical next link.
          (overlay-put anchor 'evaporate t)
          (setq james/org-ocr--queue (nconc james/org-ocr--queue (list job)))
          t)))))

(defun james/org-ocr-image-at-point (&optional force)
  "Recognize the image at point; with prefix FORCE, refresh its OCR."
  (interactive "P")
  (unless (derived-mode-p 'org-mode) (user-error "Use this command in Org mode"))
  (let ((element (org-element-context)))
    (unless (and (eq (org-element-type element) 'link)
                 (james/org-ocr--enqueue element force))
      (user-error "No new local image job at point")))
  (james/org-ocr--pump))

(defun james/org-ocr-buffer ()
  "Recognize missing or changed images in the current Org buffer."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Use this command in Org mode"))
  (let ((count 0))
    (org-element-map (org-element-parse-buffer) 'link
      (lambda (element)
        (condition-case err
            (when (james/org-ocr--enqueue element) (cl-incf count))
          (error (james/org-ocr--log "%s" (error-message-string err))))))
    (message "OCR: queued %d image(s) in %s" count (buffer-name)))
  (james/org-ocr--pump))

(defun james/org-ocr-directory (directory)
  "Backfill Org images recursively beneath local DIRECTORY.
Reuse visiting buffers, preserve unsaved edits, and leave results unsaved
for normal save/autosave.  Newly visited buffers remain open for review."
  (interactive "DBackfill Org directory: ")
  (when (file-remote-p directory) (user-error "Choose a local directory"))
  (dolist (file (directory-files-recursively directory "\\.org\\'"))
    (when (and (file-regular-p file)
               (not (string-prefix-p ".#" (file-name-nondirectory file))))
      (condition-case err
          (with-current-buffer (find-file-noselect file)
            (james/org-ocr-buffer))
        (error (james/org-ocr--log "Failed %s: %s" file
                                 (error-message-string err)))))))

(defun james/org-ocr--insert-link (original link filename)
  "Call ORIGINAL with LINK and FILENAME, then queue its inserted image."
  (let ((start (copy-marker (point))))
    (unwind-protect
        (prog1 (funcall original link filename)
          (when (and james/org-ocr-enabled (derived-mode-p 'org-mode))
            (condition-case err
                (save-excursion
                  (let ((end (point)))
                    (goto-char start)
                    (when (re-search-forward org-link-bracket-re end t)
                      (goto-char (match-beginning 0))
                      (james/org-ocr--enqueue (org-element-context))
                      (james/org-ocr--pump))))
              (error (james/org-ocr--log "%s" (error-message-string err))))))
      (remhash (expand-file-name filename) james/org-ocr--downloads)
      (set-marker start nil))))

(defun james/org-ocr--track-url (original link filename)
  "Track ORIGINAL downloading LINK to FILENAME until its callback finishes."
  (if (not (and james/org-ocr-enabled (derived-mode-p 'org-mode)))
      (funcall original link filename)
    (let ((state (list 'pending))
          (retrieve (symbol-function 'url-retrieve)))
      (puthash (expand-file-name filename) state james/org-ocr--downloads)
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (url callback &rest arguments)
                   (apply retrieve url
                          (lambda (&rest callback-arguments)
                            (unwind-protect
                                (progn
                                  (setcar state 'failed)
                                  (apply callback callback-arguments)
                                  (setcar state 'ready))
                              (james/org-ocr--pump)))
                          arguments))))
        (funcall original link filename)))))

(defun james/org-ocr--track-command (original command link filename)
  "Track ORIGINAL downloading LINK to FILENAME with COMMAND."
  (if (not (and james/org-ocr-enabled (derived-mode-p 'org-mode)))
      (funcall original command link filename)
    (let ((state (list 'pending))
          (start (symbol-function 'async-start)))
      (puthash (expand-file-name filename) state james/org-ocr--downloads)
      (cl-letf (((symbol-function 'async-start)
                 (lambda (start-function &optional finish-function)
                   (funcall start start-function
                            (lambda (result)
                              (setcar state (if (eq result 0) 'ready 'failed))
                              (unwind-protect
                                  (when finish-function (funcall finish-function result))
                                (james/org-ocr--pump)))))))
        (funcall original command link filename)))))

(use-package org-download
  :ensure t
  :after org
  :config
  (setq org-download-method 'directory
        org-download-file-format-function #'james/org-download-file-name
        org-download-screenshot-method "screencapture -i %s"
        org-download-annotate-function (lambda (_link) ""))
  ;; Resolve the complete directory here so org-download's buffer-local
  ;; heading setting cannot append another path component.
  (advice-add 'org-download--dir :around #'james/org-download-directory)
  (advice-add 'org-download-clipboard :around
              #'james/org-download-clipboard-without-id-property)
  (advice-add 'org-download-screenshot :around
              #'james/org-download-screenshot-with-ocr-title)
  (advice-add 'org-download-dnd-base64 :around
              #'james/org-download-base64-with-image-name)
  (advice-add 'org-download-dnd :around
              #'james/org-download-dnd-with-attachments)
  (advice-add 'org-download-insert-link :around #'james/org-ocr--insert-link)
  (advice-add 'org-download--image/url-retrieve :around #'james/org-ocr--track-url)
  (advice-add 'org-download--image/command :around #'james/org-ocr--track-command)
  ;; Open image files in Preview.app when clicked or via C-c C-o
  (with-eval-after-load 'org
    (dolist (ext '("\\.png\\'" "\\.jpg\\'" "\\.jpeg\\'" "\\.gif\\'" "\\.webp\\'"))
      (add-to-list 'org-file-apps (cons ext "open -a Preview.app %s"))))
  :hook (org-mode . org-download-enable))

(use-package ox-clip
  :ensure t)


(defun james/org-focus-heading ()
  "Collapse everything, then reveal current subtree."
  (interactive)
  (org-overview)
  (org-reveal t)
  (org-fold-show-subtree))

(defun james/org-open-inline-image (event)
  "Open the inline Org image clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when (get-char-property (point) 'org-image-overlay)
    (org-open-at-point)))

(defun james/org-emphasize-bold ()
  "Emphasize the active Org region using bold markup."
  (interactive)
  (org-emphasize ?*))

(defun james/org-emphasize-italic ()
  "Emphasize the active Org region using italic markup."
  (interactive)
  (org-emphasize ?/))

(defun james/org-emphasize-underline ()
  "Emphasize the active Org region using underline markup."
  (interactive)
  (org-emphasize ?_))

(defun james/org-sort-checkboxes ()
  "Sort checkbox list, unchecked first."
  (interactive)
  (org-sort-list nil ?f
    (lambda ()
      (if (looking-at ".*\\[X\\]") 1 0))
    #'<))

(defun james/org-sort-checkboxes-by-date ()
  "Sort current Org list by checkbox state, then timestamp.
Unchecked items come first.  Within each checkbox state, dated items are
sorted chronologically and undated items are placed last."
  (interactive)
  (org-sort-list
   nil ?f
   (lambda ()
     (save-excursion
       (let ((checked (looking-at-p ".*\\[X\\]"))
             (end (line-end-position)))
         (format "%d:%s"
                 (if checked 1 0)
                 (if (re-search-forward org-ts-regexp-both end t)
                     (match-string 0)
                   "<9999-12-31>")))))
   #'string<))

(with-eval-after-load 'org-agenda
  (add-to-list 'org-agenda-custom-commands
    '("w" "Waiting/Owed to me"
      todo "WAITING"
      ((org-agenda-sorting-strategy '(deadline-up scheduled-up))))))

;; Auto-convert markdown links to org links on paste
(defun james/markdown-to-org-link-on-yank (orig-fun &rest args)
  "Call ORIG-FUN with ARGS, then convert Markdown links in `org-mode'."
  (apply orig-fun args)
  (when (derived-mode-p 'org-mode)
    (let ((end (point))
          (beg (mark t)))
      (when (and beg end)
        (save-restriction
          (narrow-to-region (min beg end) (max beg end))
          (goto-char (point-min))
          (while (re-search-forward "\\[\\([^]]+\\)](\\([^)]+\\))" nil t)
            (let ((title (match-string 1))
                  (url (match-string 2)))
              (replace-match
               (format "[[%s][%s]]"
                       url (james/org--link-description url title))
               t t))))))))

(advice-add 'yank :around #'james/markdown-to-org-link-on-yank)

;; =======================
;; Capture templates
;; =======================

(with-eval-after-load 'org-capture
  (add-to-list 'org-capture-templates
               `("l" "Open Loop" plain
                 (file+function james/org-open-loops-file
                                james/org-open-loops-goto-heading)
                 "- [ ] %^{Who} - %^{What}\n"
                 :empty-lines-after 1))

  (add-to-list 'org-capture-templates
               `("L" "Open Loop (dated)" plain
                 (file+function james/org-open-loops-file
                                james/org-open-loops-goto-heading)
                 "- [ ] %^{Who} - %^{What} %^t\n"
                 :empty-lines-after 1))

  (add-to-list 'org-capture-templates
               `("n" "New file" plain
                 (file ,(lambda ()
                          (let ((name (read-string "Name: ")))
                            (setq james/--capture-file-title name)
                            (expand-file-name (concat name ".org") org-directory))))
                 "#+TITLE: %(identity james/--capture-file-title)\n#+DATE: %t\n#+FILETAGS: %(let ((tags (read-string \"Tags (comma-separated): \"))) (concat \":\" (mapconcat #'string-trim (split-string tags \",\") \":\") \":\"))\n\n%?"
                 :immediate-finish nil))

  (add-to-list 'org-capture-templates
               '("o" "1:1 Agenda Item" plain
                 (file+function james/org-1on1-choose-person-file james/org-1on1-goto-topics)
                 "- [ ] %?\n")))

(defun james/org-insert-file-link ()
  "Insert an org link to a file in `org-directory' using minibuffer completion.
Uses the file's #+TITLE as the link description, falling back to the filename."
  (interactive)
  (let* ((files (directory-files org-directory nil "\\.org\\'"))
         (choice (completing-read "Link to org file: " files nil t))
         (path (expand-file-name choice org-directory))
         (title (with-temp-buffer
                  (insert-file-contents path nil 0 1024)
                  (goto-char (point-min))
                  (if (re-search-forward "^#\\+TITLE:[ \t]+\\(.+\\)" nil t)
                      (match-string 1)
                    (file-name-sans-extension choice)))))
    (insert (format "[[file:%s][%s]]" choice title))))


(defun james/org-archive--completed-items ()
  "Return completed outermost checkbox items in the current Org buffer.
Each entry is (BEGIN END TEXT), in reverse buffer order.  Keep an item
with its notes and children, and skip it if any child checkbox is unfinished."
  (let (items)
    (org-element-map (org-element-parse-buffer) 'item
      (lambda (item)
        (when (and (eq (org-element-property :checkbox item) 'on)
                   (not (org-element-lineage item '(item)))
                   (not (org-element-map item 'item
                          (lambda (child)
                            (memq (org-element-property :checkbox child)
                                  '(off trans)))
                          nil t)))
          (let ((begin (org-element-property :begin item))
                (end (org-element-property :end item)))
            ;; Leave separating blank lines in the source file.
            (save-excursion
              (goto-char end)
              (skip-chars-backward " \t\n" begin)
              (setq end (min end (line-beginning-position 2))))
            (push (list begin end (buffer-substring-no-properties begin end))
                  items)))))
    items))

(defun james/org-archive--check-file ()
  "Reject an unwritable or externally changed visited file."
  (unless (and buffer-file-name
               (file-exists-p buffer-file-name)
               (file-writable-p buffer-file-name)
               (not buffer-read-only))
    (user-error "Archive requires a writable existing file: %s"
                buffer-file-name))
  (unless (verify-visited-file-modtime (current-buffer))
    (user-error "File changed on disk; revert or reconcile it first: %s"
                buffer-file-name)))

(defun james/org-archive-completed-checkboxes ()
  "Move completed outermost checkboxes from todo-tasks.org to archive.org.
Both files live in `org-directory'.  Append to the existing top-level
Tasks Archive heading, preserving notes and nested lists.  Completed
children of unfinished items stay in place, as do checked parents with
unfinished children.  Save the archive before removing source items,
then save the source, including any existing edits in either buffer.
This command runs only when invoked explicitly and returns the item count."
  (interactive)
  (let* ((source-file (james/org-open-loops-file))
         (archive-file (expand-file-name "archive.org" org-directory)))
    (dolist (file (list source-file archive-file))
      (unless (file-exists-p file)
        (user-error "Archive requires an existing file: %s" file)))
    (when (file-equal-p source-file archive-file)
      (user-error "Source and archive must be different files"))
    (let ((source (or (get-file-buffer source-file)
                      (find-file-noselect source-file)))
          (archive (or (get-file-buffer archive-file)
                       (find-file-noselect archive-file))))
      (dolist (buffer (list source archive))
        (with-current-buffer buffer
          (james/org-archive--check-file)))
      (with-current-buffer source
        (save-excursion
          (save-restriction
            (widen)
            (let ((items (james/org-archive--completed-items)))
              (when items
                (with-current-buffer archive
                  (save-excursion
                    (save-restriction
                      (widen)
                      (goto-char (point-min))
                      (let (headings)
                        (while (re-search-forward org-heading-regexp nil t)
                          (when (and (= (org-outline-level) 1)
                                     (equal (org-get-heading t t t t)
                                            "Tasks Archive"))
                            (push (line-beginning-position) headings)))
                        (unless (= (length headings) 1)
                          (user-error "Archive needs one top-level Tasks Archive heading"))
                        (goto-char (car headings)))
                      (org-end-of-subtree t t)
                      (atomic-change-group
                        (let ((end (point)))
                          ;; Remove blank lines already left at the end of the
                          ;; archive subtree so newly archived items stay flush
                          ;; with the preceding content or heading.
                          (while (and (> (point) (point-min))
                                      (save-excursion
                                        (forward-line -1)
                                        (looking-at-p "[ \t]*$")))
                            (forward-line -1))
                          (delete-region (point) end))
                        (unless (bolp) (insert "\n"))
                        (dolist (item (reverse items))
                          (insert (nth 2 item))
                          (unless (bolp) (insert "\n")))
                        (save-buffer)))))
                ;; The archive is durable before any source text is removed.
                (dolist (item items)
                  (delete-region (nth 0 item) (nth 1 item)))
                (condition-case err
                    (save-buffer)
                  (error
                   (user-error
                    "Items archived; save todo-tasks.org to finish: %s"
                    (error-message-string err)))))
              (message "Archived %d completed checkbox item%s"
                       (length items) (if (= (length items) 1) "" "s"))
              (length items))))))))

(defun james/org-archive-done-tasks ()
  "Archive all tasks with a DONE or OBE state in the current buffer."
  (interactive)
  (org-map-entries
   (lambda ()
     (org-archive-subtree)
     (setq org-map-continue-from (org-element-property :begin (org-element-at-point))))
   "/DONE|OBE" 'file))


;; =======================
;; 1:1 Agenda System
;; =======================

(defvar james/org-agenda-person nil
  "Current person search term for agenda TODO filtering.")

(defvar james/org-agenda-person-full nil
  "Full heading name resolved from `james/org-agenda-person'.")

(defun james/org-open-loops-file ()
  "Return the path to the central open-loops file."
  (expand-file-name james/org-open-loops-filename org-directory))

(defun james/org-open-loops--find-heading ()
  "Return a marker for the open-loops heading, ignoring title case."
  (save-excursion
    (goto-char (point-min))
    (let ((target (downcase james/org-open-loops-heading))
          marker)
      (while (and (not marker) (re-search-forward org-heading-regexp nil t))
        (when (equal (downcase (org-get-heading t t t t)) target)
          (setq marker (point-marker))))
      marker)))

(defun james/org-open-loops-goto-heading ()
  "Move point to the capture position below the open-loops heading."
  (if-let* ((marker (james/org-open-loops--find-heading)))
      (progn
        (goto-char marker)
        (org-end-of-subtree t))
    (user-error "Open-loops heading not found in %s"
                (james/org-open-loops-file))))

(defun james/org-agenda--mentions-person-p (text)
  "Return non-nil when TEXT mentions the current agenda person.
Matches any word from `james/org-agenda-person', ignoring case."
  (let ((case-fold-search t))
    (cl-some (lambda (word)
               (string-match-p (regexp-quote word) text))
             (split-string james/org-agenda-person))))

(defun james/org-1on1-people ()
  "Return list of people from org files tagged with :person:."
  (let (people)
    (dolist (file (directory-files org-directory t "\\.org\\'"))
      (with-temp-buffer
        (insert-file-contents file nil 0 512)
        (goto-char (point-min))
        (when (re-search-forward "^#\\+FILETAGS:.*:person:" nil t)
          (goto-char (point-min))
          (push (if (re-search-forward "^#\\+TITLE:[ \t]+\\(.+\\)" nil t)
                    (string-trim (match-string 1))
                  (file-name-sans-extension (file-name-nondirectory file)))
                people))))
    (nreverse people)))

(defun james/org-1on1-person-file (person)
  "Return path to PERSON's org file, creating it if needed."
  (let ((file (expand-file-name (concat person ".org") org-directory)))
    (unless (file-exists-p file)
      (with-temp-file file
        (insert (format "#+TITLE: %s\n#+FILETAGS: :person:\n\n* Topics\n\n" person))))
    file))

(defvar james/org-1on1--capture-file nil
  "Temporary storage for the person file path during capture.")

(defun james/org-1on1-choose-person-file ()
  "Prompt for a person and return their org file path."
  (let* ((people (james/org-1on1-people))
         (person (completing-read "Person: " people nil nil)))
    (setq james/org-1on1--capture-file (james/org-1on1-person-file person))
    james/org-1on1--capture-file))

(defun james/org-1on1-goto-topics ()
  "Position point for new item under Topics heading, creating if needed.
Ensures a blank line after the heading, then positions at end of list."
  (goto-char (point-min))
  (unless (re-search-forward "^\\* Topics" nil t)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "* Topics"))
  (end-of-line)
  (let ((has-items (re-search-forward "^- \\[" (save-excursion (org-end-of-subtree t) (point)) t)))
    (if has-items
        (progn
          (org-end-of-subtree t)
          (unless (bolp) (insert "\n")))
      (insert "\n\n"))))

(defun james/org-agenda-skip-unless-person ()
  "Skip entry unless its heading or body mentions the current person.
Matches any word from the person's name (first or last)."
  (james/org-1on1-ensure-person)
  (let ((end (save-excursion (org-end-of-subtree t))))
    (if (or (and buffer-file-name
                 (equal (expand-file-name buffer-file-name)
                        (james/org-open-loops-file))
                 (equal (downcase (org-get-heading t t t t))
                        (downcase james/org-open-loops-heading)))
            (not (james/org-agenda--mentions-person-p
                  (buffer-substring-no-properties (point) end))))
        end
      nil)))

(defun james/org-open-loops--items ()
  "Return unchecked open loops matching the current agenda person.
Each result is a cons cell containing the item text and its source marker."
  (james/org-1on1-ensure-person)
  (let ((file (james/org-open-loops-file))
        items)
    (when (file-readable-p file)
      (with-current-buffer (find-file-noselect file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (when-let* ((heading (james/org-open-loops--find-heading)))
           (goto-char heading)
           (let ((end (save-excursion (org-end-of-subtree t))))
             (while (re-search-forward "^\\s-*- \\[ \\] \\(.*\\)" end t)
               (let ((text (match-string-no-properties 1)))
                 (when (james/org-agenda--mentions-person-p text)
                   (push (cons text (copy-marker (match-beginning 0)))
                         items)))))))))
    (nreverse items)))

(defun james/org-agenda--insert-checkbox-block (heading items empty-message)
  "Insert an agenda block named HEADING for checkbox ITEMS.
EMPTY-MESSAGE is displayed when ITEMS is nil.  Each item must be a cons cell
containing display text and a source marker."
  (let ((inhibit-read-only t))
    (insert (propertize (concat heading "\n") 'face 'org-agenda-structure))
    (if items
        (dolist (item items)
          (let ((line (concat "  [ ] " (car item) "\n")))
            (add-text-properties
             0 (length line)
             (list 'org-marker (cdr item)
                   'org-hd-marker (cdr item)
                   'mouse-face 'highlight
                   'help-echo "RET/TAB to jump to item")
             line)
            (insert line)))
      (insert (concat "  " empty-message "\n")))
    (insert "\n")))

(defun james/org-1on1-agenda-block ()
  "Custom agenda block showing unchecked items for `james/org-agenda-person'."
  (james/org-1on1-ensure-person)
  (let ((file (james/org-1on1-person-file james/org-agenda-person-full))
        items)
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (when (re-search-forward "^\\* Topics" nil t)
         (let ((end (save-excursion (org-end-of-subtree t))))
           (while (re-search-forward "^\\s-*- \\[ \\] \\(.*\\)" end t)
             (push (cons (match-string 1)
                         (copy-marker (match-beginning 0)))
                   items))))))
    (james/org-agenda--insert-checkbox-block
     "1:1 Agenda Items" (nreverse items) "No pending items")))

(defun james/org-open-loops-agenda-block ()
  "Insert pending open loops for `james/org-agenda-person' in the agenda."
  (james/org-agenda--insert-checkbox-block
   "Open Loops" (james/org-open-loops--items) "No pending open loops"))

(defun james/org-agenda-person-select ()
  "Prompt for the person used by the custom person agenda."
  (setq james/org-agenda-person nil
        james/org-agenda-person-full nil)
  (james/org-1on1-ensure-person))

(with-eval-after-load 'org-agenda
  (add-to-list 'org-agenda-custom-commands
    '("p" "Person View"
      ((funcall (lambda () (james/org-agenda-person-select)))
       (funcall (lambda () (james/org-1on1-agenda-block)))
       (funcall (lambda () (james/org-open-loops-agenda-block)))
       (todo "TODO\\|WAITING"
             ((org-agenda-overriding-header "Tasks")
              (org-agenda-sorting-strategy
               '(deadline-up scheduled-up priority-down))
              (org-agenda-skip-function
               '(james/org-agenda-skip-unless-person))))))))

(defun james/org-1on1-resolve-person (input people)
  "Resolve INPUT to a full name from PEOPLE list.
Matches exact, then prefix (first name), then substring."
  (or (car (member input people))
      (cl-find-if (lambda (p) (string-prefix-p input p t)) people)
      (cl-find-if (lambda (p) (string-match-p (regexp-quote input) p)) people)
      input))

(defun james/org-task-to-open-loop ()
  "Move the unchecked task at point to the central Open Loops checklist.
Prompt for an optional person and an optional due date.
Preserve continuation lines and nested content belonging to the source item."
  (interactive)
  (unless (and (derived-mode-p 'org-mode)
               buffer-file-name
               (file-equal-p buffer-file-name (james/org-open-loops-file)))
    (user-error "Run this from %s" (james/org-open-loops-file)))
  (widen)
  (let* ((context (org-element-context))
         (item (org-element-lineage context '(item) t))
         (heading (and item (org-element-lineage item '(headline) t))))
    (unless (and item
                 (eq (org-element-property :checkbox item) 'off)
                 (not (org-element-lineage item '(item)))
                 heading
                 (= (org-element-property :level heading) 1)
                 (equal (org-element-property :todo-keyword heading) "TODO")
                 (equal (org-element-property :raw-value heading)
                        james/org-tasks-heading))
      (user-error "Point must be in an unchecked top-level item under TODO %s"
                  james/org-tasks-heading))
    (unless (james/org-open-loops--find-heading)
      (user-error "Open-loops heading not found in %s"
                  (james/org-open-loops-file)))
    (let* ((begin (org-element-property :begin item))
           (end (org-element-property :end item))
           original tail)
      (save-excursion
        (goto-char begin)
        (unless (looking-at "^[ \t]*[-+*][ \t]+\\[ \\][ \t]+\\(.*\\)$")
          (user-error "Could not read the task at point"))
        (setq original (match-string-no-properties 1))
        (let ((body-begin (line-beginning-position 2)))
          (goto-char end)
          (skip-chars-backward " \t\n" begin)
          (setq end (min end (line-beginning-position 2))
                tail (buffer-substring-no-properties body-begin end))))
      (let* ((people (james/org-1on1-people))
             (person-input
              (string-trim
               (completing-read "Follow up with (optional): " people nil nil)))
             (person (unless (string-empty-p person-input)
                       (james/org-1on1-resolve-person person-input people)))
             (date (when (y-or-n-p "Add a due date? ")
                     (format-time-string
                      "<%Y-%m-%d %a>"
                      (org-read-date nil t nil "Due date: "))))
             (new-item
              (concat "- [ ] "
                      (if person (concat person " - ") "")
                      original
                      (if date (concat " " date) "")
                      "\n"
                      tail))
             destination)
        (atomic-change-group
          (delete-region begin end)
          (james/org-open-loops-goto-heading)
          (unless (bolp)
            (when (= (forward-line 1) 1)
              (insert "\n")))
          (setq destination (point))
          (insert new-item))
        (goto-char destination)
        (message "Moved task to Open Loops")))))

(defun james/org-1on1-ensure-person ()
  "Ensure `james/org-agenda-person' variables are set, prompting if needed."
  (unless james/org-agenda-person-full
    (let* ((people (james/org-1on1-people))
           (input (completing-read "Person: " people nil nil))
           (full (james/org-1on1-resolve-person input people)))
      (setq james/org-agenda-person input
            james/org-agenda-person-full full))))

(defun james/org-agenda-person-view ()
  "Show agenda filtered to a specific person."
  (interactive)
  (org-agenda nil "p"))

(defun james/org-1on1-add-item (person item)
  "Add ITEM under PERSON's Topics heading non-interactively.
Creates the person's file if it doesn't exist."
  (let ((file (james/org-1on1-person-file person)))
    (with-current-buffer (find-file-noselect file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (if (re-search-forward "^\\* Topics" nil t)
           (progn
             (org-end-of-subtree t)
             (unless (bolp) (insert "\n"))
             (when (save-excursion (forward-line -1) (looking-at-p "^\\* "))
               (insert "\n")))
         (goto-char (point-max))
         (unless (bolp) (insert "\n"))
         (insert "* Topics\n\n"))
       (insert (format "- [ ] %s\n" item))
       (save-buffer))
      (format "Added to %s: %s" person item))))

(provide 'james-org)
;;; james-org.el ends here
