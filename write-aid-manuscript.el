;;; write-aid-manuscript.el --- Manuscripts and local storage -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Validated JSON storage, manuscript operations and source access.

;;; Code:

(require 'json)
(require 'seq)
(require 'write-aid-core)

(defcustom write-aid-data-directory (expand-file-name "write-aid/" user-emacs-directory)
  "Local directory containing WRITE-AID metadata, not manuscript text."
  :type 'directory :group 'write-aid)

(defconst write-aid--file-limit 32)
(defconst write-aid--storage-names '("manuscripts.json" "sessions.json" "snapshots.json"))
(defvar write-aid--manuscripts-changed-hook nil)
(defvar write-aid--before-activate-hook nil)
(defvar write-aid--before-delete-hook nil)

(defun write-aid--expand-local (file &optional directory)
  "Expand FILE relative to DIRECTORY, rejecting remote paths before I/O."
  (when (or (file-remote-p file)
            (and (not (file-name-absolute-p file))
                 (file-remote-p (or directory default-directory))))
    (user-error "Remote paths are not supported: %s" file))
  (let ((expanded (let ((file-name-handler-alist nil))
                    (expand-file-name file directory))))
    (when (file-remote-p expanded)
      (user-error "Remote paths are not supported: %s" file))
    expanded))

(defun write-aid--read-local-file (prompt)
  "Read an existing local filename with PROMPT, without remote completion."
  (let* ((default-directory (if (file-remote-p default-directory) "~/" default-directory))
         (default (unless (and buffer-file-name (file-remote-p buffer-file-name)) buffer-file-name))
         (file (let ((file-name-handler-alist nil))
                 (read-file-name prompt nil default t))))
    (write-aid--expand-local file)))

(defun write-aid--data-path (name)
  "Return the local metadata path for NAME."
  (expand-file-name name (write-aid--expand-local write-aid-data-directory "~/")))

(defun write-aid--canonical (file)
  "Return FILE's expanded canonical local path."
  (let ((path (write-aid--expand-local file)))
    (let ((file-name-handler-alist nil))
      (file-truename path))))

(defun write-aid--portable (path)
  "Abbreviate a canonical PATH under the home directory."
  (let ((home (expand-file-name "~/")))
    (if (string-prefix-p home path) (concat "~/" (substring path (length home))) path)))

(defun write-aid--id-p (value)
  "Whether VALUE is a valid metadata identifier."
  (and (stringp value) (string-match-p "\\`[[:xdigit:]]\\{32\\}\\'" value)))

(defun write-aid--new-id ()
  "Generate a stable identifier for a new metadata record."
  (substring (secure-hash 'sha256 (format "%S" (list (current-time) (emacs-pid) (random))))
             0 32))

(defun write-aid--local-path-p (path)
  "Non-nil if PATH is a stored, absolute-or-home-relative local path."
  (and (stringp path) (string-match-p "\\`\\(?:~/\\|/\\)" path)
       (not (string-match-p "\0" path))
       (not (file-remote-p path))))

(defun write-aid--object-array-p (value predicate)
  "Whether VALUE is a JSON array of objects passing PREDICATE."
  (and (vectorp value)
       (cl-every (lambda (item) (and (consp item) (listp item) (funcall predicate item)))
                 value)))

(defun write-aid--distinct-p (items)
  "Whether sequence ITEMS contains no duplicate values."
  (let ((seen (make-hash-table :test #'equal)))
    (cl-every (lambda (item)
                (unless (gethash item seen) (puthash item t seen)))
              items)))

(defun write-aid--json-read (name default validator)
  "Read metadata NAME, using DEFAULT if absent and checking VALIDATOR.
Refuse to replace malformed or unsupported metadata instead of repairing it
silently."
  (let ((path (write-aid--data-path name)))
    (condition-case err
         (with-temp-buffer
           (if (let ((file-name-handler-alist nil)
                     (coding-system-for-read 'utf-8-unix)
                     (format-alist nil)
                     (after-insert-file-functions nil))
                 (cond
                  ((file-symlink-p path) (error "metadata file is a symbolic link"))
                  ((not (file-exists-p path)) nil)
                  ((not (file-regular-p path)) (error "metadata is not a regular file"))
                  (t (insert-file-contents path))))
               (let ((value (json-parse-buffer :object-type 'alist :array-type 'array
                                               :null-object :null :false-object :false)))
                 (skip-chars-forward " \t\r\n")
                 (unless (and (eobp) (listp value) (eql (alist-get 'version value) 1)
                              (funcall validator value))
                   (error "invalid or unsupported WRITE-AID metadata"))
                 value)
             default))
      (error (user-error "Cannot read %s: %s (left unchanged)"
                         path (error-message-string err))))))

(defun write-aid--json-write (name default validator value)
  "Atomically write VALUE to NAME, checking existing and new metadata.
DEFAULT and VALIDATOR are passed to `write-aid--json-read'."
  (write-aid--json-read name default validator)
  (unless (and (eql (alist-get 'version value) 1) (funcall validator value))
    (error "Refusing to save invalid WRITE-AID metadata to %s" (write-aid--data-path name)))
  (let ((path (write-aid--data-path name))
        (file-name-handler-alist nil)
        temporary)
    (make-directory (file-name-directory path) t)
    (unwind-protect
        (progn
          (setq temporary (make-temp-file (expand-file-name ".write-aid-" (file-name-directory path))))
           (with-temp-buffer
             (let ((coding-system-for-write 'utf-8-unix)
                   (write-region-annotate-functions nil)
                   (write-region-inhibit-fsync nil)
                   (format-alist nil))
               (write-region (concat (json-serialize value :null-object :null :false-object :false)
                                     "\n")
                             nil temporary nil 'silent)))
          (rename-file temporary path t)
          (setq temporary nil))
      (when temporary (delete-file temporary)))
    value))

(defun write-aid--valid-goal-p (goal)
  "Validate a stored GOAL or null."
  (or (eq goal :null)
      (and (listp goal)
           (member (alist-get 'unit goal) '("characters" "words"))
           (integerp (alist-get 'target goal))
           (> (alist-get 'target goal) 0))))

(defun write-aid--valid-manuscript-p (record)
  "Validate a single manuscript RECORD."
  (let ((name (alist-get 'name record))
        (files (alist-get 'files record)))
    (and (write-aid--id-p (alist-get 'id record))
         (stringp name) (not (string-empty-p (string-trim name)))
         (not (string-match-p "[\n\r\0]" name))
         (vectorp files) (<= 1 (length files) write-aid--file-limit)
         (cl-every #'write-aid--local-path-p files)
         (write-aid--distinct-p files)
         (write-aid--valid-goal-p (alist-get 'goal record)))))

(defun write-aid--valid-manuscripts-p (value)
  "Validate manuscript metadata VALUE."
  (let ((records (alist-get 'manuscripts value))
        (active (alist-get 'active value)))
    (and (write-aid--object-array-p records #'write-aid--valid-manuscript-p)
         (write-aid--distinct-p (mapcar (lambda (r) (alist-get 'name r)) records))
         (write-aid--distinct-p (mapcar (lambda (r) (alist-get 'id r)) records))
         (or (eq active :null)
             (seq-find (lambda (r) (equal active (alist-get 'id r))) records)))))

(defconst write-aid--empty-manuscripts '((version . 1) (active . :null) (manuscripts . [])))

(defun write-aid--manuscripts ()
  "Read the manuscript catalog."
  (write-aid--json-read "manuscripts.json" (copy-tree write-aid--empty-manuscripts)
                        #'write-aid--valid-manuscripts-p))

(defun write-aid--save-manuscripts (catalog)
  "Save CATALOG and notify listeners."
  (write-aid--json-write "manuscripts.json" write-aid--empty-manuscripts
                         #'write-aid--valid-manuscripts-p catalog)
  (run-hooks 'write-aid--manuscripts-changed-hook))

(defun write-aid--find-manuscript (catalog id)
  "Get manuscript ID from CATALOG."
  (seq-find (lambda (r) (equal id (alist-get 'id r))) (alist-get 'manuscripts catalog)))

(defun write-aid--manuscript (&optional id noerror)
  "Get manuscript ID, or the active one.  If NOERROR, allow no match."
  (let* ((catalog (write-aid--manuscripts))
         (record (write-aid--find-manuscript catalog (or id (alist-get 'active catalog)))))
    (or record (unless noerror (user-error "No such active manuscript; use M-x write-aid-manuscript-manager")))))

(defun write-aid--read-manuscript (prompt)
  "Prompt for a manuscript using PROMPT and return its identifier."
  (let* ((catalog (write-aid--manuscripts))
         (choices (mapcar (lambda (r) (cons (alist-get 'name r) (alist-get 'id r)))
                          (alist-get 'manuscripts catalog)))
         (active (rassoc (alist-get 'active catalog) choices)))
    (unless choices (user-error "No manuscript definitions"))
    (cdr (assoc (completing-read prompt choices nil t nil nil (car active)) choices))))

(defun write-aid--files (record)
  "Return the expanded file paths of manuscript RECORD in their stored order."
  (mapcar (lambda (path) (write-aid--expand-local path "~/")) (alist-get 'files record)))

(defun write-aid--read-member (manuscript prompt)
  "Prompt for a file in MANUSCRIPT using PROMPT."
  (let ((choices (mapcar (lambda (file) (cons (write-aid--portable file) file))
                         (write-aid--files manuscript))))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

(defun write-aid--check-name (catalog name &optional id)
  "Validate NAME in CATALOG, permitting the current name of manuscript ID."
  (let ((clean (string-trim name)))
    (when (or (string-empty-p clean) (string-match-p "[\n\r\0]" clean))
      (user-error "Enter a nonempty, single-line manuscript name"))
    (when (seq-some (lambda (r) (and (equal clean (alist-get 'name r))
                                     (not (equal id (alist-get 'id r)))))
                    (alist-get 'manuscripts catalog))
      (user-error "A manuscript named %s already exists" clean))
    clean))

(defun write-aid--check-local-file (file)
  "Check that FILE is local, regular and readable."
  (when (file-remote-p file) (user-error "Remote files are unsupported"))
  (unless (file-exists-p file) (user-error "File is missing"))
  (unless (file-regular-p file) (user-error "Not a regular file"))
  (unless (file-readable-p file) (user-error "File is unreadable")))

(defun write-aid--new-file (file existing)
  "Validate FILE, preventing duplication of paths in EXISTING."
  (let* ((path (write-aid--canonical file))
         (file-name-handler-alist nil))
    (write-aid--check-local-file path)
    (when (seq-some (lambda (other) (or (equal path (write-aid--canonical other))
                                        (file-equal-p path other)))
                    existing)
      (user-error "File is already in this manuscript: %s" file))
    (when (seq-some (lambda (name)
                     (let ((metadata (write-aid--data-path name)))
                       (or (equal path (file-truename metadata)) (file-equal-p path metadata))))
                   write-aid--storage-names)
      (user-error "A WRITE-AID metadata file cannot be a manuscript source"))
    (write-aid--portable path)))

;;;###autoload
(defun write-aid-create-manuscript (name first-file)
  "Create and select manuscript NAME with FIRST-FILE.  Return its identifier."
  (interactive (list (read-string "Manuscript name: ")
                     (write-aid--read-local-file "First file: ")))
  (let* ((catalog (write-aid--manuscripts))
         (id (write-aid--new-id))
         (record `((id . ,id) (name . ,(write-aid--check-name catalog name))
                   (files . ,(vector (write-aid--new-file first-file nil))) (goal . :null))))
    (setf (alist-get 'manuscripts catalog)
          (vconcat (alist-get 'manuscripts catalog) (vector record))
          (alist-get 'active catalog) id)
    (run-hook-with-args 'write-aid--before-activate-hook id)
    (write-aid--save-manuscripts catalog)
    (when (called-interactively-p 'interactive)
      (message "Created manuscript %s" (alist-get 'name record)))
    id))

(defun write-aid--edit-manuscript (id function)
  "Edit manuscript ID by applying FUNCTION to the record, then save."
  (let* ((catalog (write-aid--manuscripts))
         (record (or (write-aid--find-manuscript catalog id) (user-error "Unknown manuscript"))))
    (funcall function record catalog)
    (write-aid--save-manuscripts catalog)
    record))

(defun write-aid-select-manuscript (id)
  "Select manuscript ID as active."
  (interactive (list (write-aid--read-manuscript "Select manuscript: ")))
  (let ((catalog (write-aid--manuscripts)))
    (unless (write-aid--find-manuscript catalog id) (user-error "Unknown manuscript"))
    (run-hook-with-args 'write-aid--before-activate-hook id)
    (setf (alist-get 'active catalog) id)
    (write-aid--save-manuscripts catalog)))

(defun write-aid-rename-manuscript (id name)
  "Rename manuscript ID to NAME without changing its identifier."
  (interactive (list (write-aid--read-manuscript "Rename manuscript: ")
                     (read-string "New name: ")))
  (write-aid--edit-manuscript id (lambda (record catalog)
                                 (setf (alist-get 'name record)
                                       (write-aid--check-name catalog name id)))))

(defun write-aid-delete-manuscript (id)
  "Delete manuscript definition ID without deleting source files or history."
  (interactive (list (write-aid--read-manuscript "Delete manuscript definition: ")))
  (let* ((catalog (write-aid--manuscripts))
         (record (or (write-aid--find-manuscript catalog id) (user-error "Unknown manuscript"))))
    (when (or (not (called-interactively-p 'interactive))
               (yes-or-no-p (format "Delete the definition for %s (keep all files)? "
                                    (alist-get 'name record))))
      (run-hook-with-args 'write-aid--before-delete-hook id)
      (setf (alist-get 'manuscripts catalog)
            (vconcat (remove record (append (alist-get 'manuscripts catalog) nil))))
      (when (equal id (alist-get 'active catalog)) (setf (alist-get 'active catalog) :null))
      (write-aid--save-manuscripts catalog))))

(defun write-aid-add-file (file &optional id)
  "Append FILE to manuscript ID, defaulting to the active manuscript."
  (interactive (list (write-aid--read-local-file "Add file to active manuscript: ")))
  (write-aid--edit-manuscript
   (or id (alist-get 'id (write-aid--manuscript)))
   (lambda (record _catalog)
     (let ((files (alist-get 'files record)))
       (when (>= (length files) write-aid--file-limit)
         (user-error "A manuscript can contain at most %d files" write-aid--file-limit))
       (setf (alist-get 'files record)
             (vconcat files (vector (write-aid--new-file file (write-aid--files record)))))))))

(defun write-aid--member-index (file record)
  "Return the index of FILE in RECORD, or signal a user error."
  (or (cl-position (write-aid--canonical file) (write-aid--files record)
                   :test #'equal :key #'write-aid--canonical)
      (user-error "That file is not in this manuscript")))

(defun write-aid-remove-file (file &optional id)
  "Remove FILE from manuscript ID, defaulting to the active one; keep it on disk."
  (interactive (list (write-aid--read-member (write-aid--manuscript) "Remove file entry: ")))
  (write-aid--edit-manuscript
   (or id (alist-get 'id (write-aid--manuscript)))
   (lambda (record _catalog)
     (let ((files (alist-get 'files record))
           (index (write-aid--member-index file record)))
       (when (= (length files) 1)
         (user-error "A manuscript needs at least one file; delete the definition instead"))
       (setf (alist-get 'files record)
             (vconcat (cl-subseq files 0 index) (cl-subseq files (1+ index))))))))

(defun write-aid-reorder-file (file position &optional id)
  "Move FILE to one-based POSITION in manuscript ID, defaulting to the active one."
  (interactive (list (write-aid--read-member (write-aid--manuscript) "Move file: ")
                     (read-number "New position (starting at 1): ")))
  (write-aid--edit-manuscript
   (or id (alist-get 'id (write-aid--manuscript)))
   (lambda (record _catalog)
     (let* ((files (alist-get 'files record)) (index (write-aid--member-index file record))
            (entry (aref files index))
            (rest (vconcat (cl-subseq files 0 index) (cl-subseq files (1+ index)))))
       (unless (and (integerp position) (<= 1 position (length files)))
         (user-error "Position must be an integer from 1 to %d" (length files)))
       (setf (alist-get 'files record)
             (vconcat (cl-subseq rest 0 (1- position)) (vector entry)
                      (cl-subseq rest (1- position))))))))

(defun write-aid-set-goal (unit target &optional id)
  "Set manuscript ID's goal to TARGET characters or words, as specified by UNIT."
  (interactive (list (completing-read "Goal unit: " '("characters" "words") nil t)
                     (read-number "Goal target: ")))
  (let ((goal `((unit . ,unit) (target . ,target))))
    (unless (write-aid--valid-goal-p goal) (user-error "Enter a positive integer goal"))
    (write-aid--edit-manuscript
     (or id (alist-get 'id (write-aid--manuscript)))
     (lambda (record _catalog) (setf (alist-get 'goal record) goal)))))

(defun write-aid-clear-goal (&optional id)
  "Clear the goal for manuscript ID, defaulting to the active manuscript."
  (interactive)
  (write-aid--edit-manuscript
   (or id (alist-get 'id (write-aid--manuscript)))
   (lambda (record _catalog) (setf (alist-get 'goal record) :null))))

;; Source access and derived statistics.

(cl-defstruct (write-aid--file-stats (:constructor write-aid--file-stats-create))
  path stats chapters)
(cl-defstruct (write-aid--summary (:constructor write-aid--summary-create))
  stats files warnings)

(defvar-local write-aid--buffer-stats-cache nil)
(defvar-local write-aid--buffer-words-cache nil)
(defvar-local write-aid--buffer-text-tick nil)
(defvar write-aid--disk-count-cache (make-hash-table :test #'equal))
(defconst write-aid--binary-characters
  (concat "[\0-\x08\x0e-\x1f\x7f"
          (string (unibyte-char-to-multibyte #x80) ?-
                  (unibyte-char-to-multibyte #xff))
          "]"))

(defun write-aid--visiting-buffer (path)
  "Return an existing buffer visiting local PATH, including file aliases."
  (or (get-file-buffer path)
      ;; `find-buffer-visiting' is also able to compare inode aliases.
      (let ((file-name-handler-alist nil))
        (find-buffer-visiting path))))

(defun write-aid--check-text ()
  "Reject recognizable binary or undecodable text in the accessible buffer."
  (save-excursion
    (save-match-data
      (let ((tick (buffer-chars-modified-tick)))
        (unless (and (not (buffer-narrowed-p)) (eql tick write-aid--buffer-text-tick))
          (goto-char (point-min))
          (when (re-search-forward write-aid--binary-characters nil t)
            (user-error "Binary or undecodable contents; expected local text"))
          (unless (buffer-narrowed-p) (setq write-aid--buffer-text-tick tick)))))))

(defun write-aid--with-source (path function &optional visiting)
  "Call FUNCTION widened in local text PATH, preferring its visiting buffer.
VISITING is the visiting buffer if the caller already found it."
  (let ((path (write-aid--expand-local path "~/")))
    (let ((buffer (or visiting (write-aid--visiting-buffer path)))
          (file-name-handler-alist nil))
      (cond
       (buffer
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (save-excursion
             (save-match-data
               (write-aid--check-text)
               (funcall function))))))
       (t
        (write-aid--check-local-file path)
        (with-temp-buffer
          (let ((format-alist nil)
                (after-insert-file-functions nil)
                (coding-system-for-read nil))
            (insert-file-contents path))
          (write-aid--check-text)
          (funcall function)))))))

(defun write-aid--open-location (source &optional position)
  "Visit SOURCE and go to POSITION, or its beginning if nil."
  (if (bufferp source)
      (if (buffer-live-p source) (pop-to-buffer source) (user-error "Source buffer was killed"))
    (when (file-remote-p source) (user-error "Remote files are unsupported"))
    (let ((buffer (write-aid--visiting-buffer source)))
      (if buffer (pop-to-buffer buffer)
        (write-aid--check-local-file source)
        (find-file source))))
  (let ((target (or position (point-min))))
    (unless (<= (point-min) target (point-max)) (widen))
    (goto-char (min (point-max) target))))

(defun write-aid-open-file (file)
  "Open constituent FILE of the active manuscript."
  (interactive (list (write-aid--read-member (write-aid--manuscript) "Open file: ")))
  (write-aid--open-location file))

(defun write-aid--analyze-file (path &optional refresh)
  "Return statistics and chapter bounds for PATH, bypassing cache if REFRESH."
  (write-aid--with-source
   path
   (lambda ()
      (let* ((key (list (buffer-chars-modified-tick) path (copy-tree write-aid-chapter-patterns)))
            (cached (and (not refresh) (equal key (car write-aid--buffer-stats-cache))
                         (cdr write-aid--buffer-stats-cache))))
        (or cached
            (let ((result (write-aid--file-stats-create
                           :path path :chapters (write-aid--chapters path)
                           :stats (write-aid--scan (point-min) (point-max) path))))
              (when buffer-file-name
                (setq write-aid--buffer-stats-cache (cons key result)))
              result))))))

(defun write-aid--summarize (record &optional refresh)
  "Return manuscript statistics for RECORD, collecting any unavailable files.
If REFRESH is non-nil, recalculate even unchanged open buffers."
  (let (files warnings)
    (dolist (path (write-aid--files record))
      (condition-case err
          (push (write-aid--analyze-file path refresh) files)
        (error (push (cons path (error-message-string err)) warnings))))
    (setq files (nreverse files))
    (write-aid--summary-create
     :files files :warnings (nreverse warnings)
     :stats (write-aid--combine (mapcar #'write-aid--file-stats-stats files)))))

(defun write-aid--file-chapter-count (file)
  "Return the number of chapters, excluding the preamble, in analyzed FILE."
  (cl-count-if-not #'write-aid--chapter-preamble (write-aid--file-stats-chapters file)))

(defun write-aid--file-count (path kind)
  "Get PATH's lightweight count for KIND (`words' or `chars')."
  (let* ((path (write-aid--expand-local path "~/"))
         (visiting (write-aid--visiting-buffer path)))
    (cond
     ((and visiting (eq kind 'chars))
      (write-aid--with-source path #'buffer-size visiting))
     (visiting
      (with-current-buffer visiting
        (let ((tick (buffer-chars-modified-tick)))
          (unless (eql tick (car write-aid--buffer-words-cache))
            (setq write-aid--buffer-words-cache
                  (cons tick (write-aid--with-source path #'write-aid--count-words visiting))))
          (cdr write-aid--buffer-words-cache))))
     (t
      (let* ((file-name-handler-alist nil)
             (attributes (progn (write-aid--check-local-file path) (file-attributes path)))
             (stamp (list (file-attribute-size attributes)
                          (file-attribute-modification-time attributes)
                          (file-attribute-status-change-time attributes)
                          (file-attribute-inode-number attributes)
                          (file-attribute-device-number attributes)))
             (key (cons path kind))
             (entry (gethash key write-aid--disk-count-cache)))
        (if (equal stamp (car entry)) (cdr entry)
          (let ((count (write-aid--with-source
                        path (if (eq kind 'chars) #'buffer-size #'write-aid--count-words))))
            (when (>= (hash-table-count write-aid--disk-count-cache) 128)
              (clrhash write-aid--disk-count-cache))
            (puthash key (cons stamp count) write-aid--disk-count-cache)
            count)))))))

(defun write-aid--count-words ()
  "Count words in the accessible portion of the current buffer."
  (let ((count 0))
    (write-aid--map-words (lambda (_word _position) (cl-incf count))
                          (point-min) (point-max) t)
    count))

(defun write-aid--count-files (files kind)
  "Return (COUNT . UNAVAILABLE) across FILES for KIND."
  (let ((count 0) unavailable)
    (dolist (file files)
      (condition-case err
          (cl-incf count (write-aid--file-count file kind))
        (error (push (cons file (error-message-string err)) unavailable))))
    (cons count (nreverse unavailable))))

(provide 'write-aid-manuscript)
;;; write-aid-manuscript.el ends here
