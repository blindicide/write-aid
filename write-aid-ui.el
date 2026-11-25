;;; write-aid-ui.el --- Native views and interactive analysis -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Read-only dashboard, management, and analysis buffers with navigation.

;;; Code:

(require 'button)
(require 'write-aid-analysis)
(require 'write-aid-snapshots)
(require 'write-aid-sessions)

(defvar-local write-aid--view-renderer nil)

(defvar-keymap write-aid-view-mode-map
  :parent special-mode-map
  "g" #'write-aid-refresh-view
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(define-derived-mode write-aid-view-mode special-mode "WRITE-AID"
  "Read-only WRITE-AID view.  Use \\<write-aid-view-mode-map>\\[write-aid-refresh-view] to refresh,
TAB to move to a button, RET to activate it, and \\[quit-window] to quit."
  (setq-local truncate-lines t))

(defun write-aid-refresh-view ()
  "Refresh the current WRITE-AID view without editing any source text."
  (interactive)
  (unless write-aid--view-renderer (user-error "No WRITE-AID view to refresh"))
  (let ((inhibit-read-only t) (position (point)))
    (atomic-change-group
      (erase-buffer)
      (funcall write-aid--view-renderer))
    (goto-char (min position (point-max)))))

(defun write-aid--view (name renderer)
  "Show a read-only WRITE-AID buffer named NAME using RENDERER."
  (let ((buffer (get-buffer-create (format "*WRITE-AID %s*" name))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'write-aid-view-mode) (write-aid-view-mode))
      (setq write-aid--view-renderer renderer)
      (write-aid-refresh-view)
      (goto-char (point-min)))
    (pop-to-buffer buffer)
    buffer))

(defun write-aid--insert (format-string &rest args)
  "Insert one line using FORMAT-STRING and ARGS."
  (insert (apply #'format format-string args) "\n"))

(defun write-aid--heading (label)
  "Insert a heading for LABEL."
  (insert "\n" (propertize label 'face 'bold) "\n"))

(defun write-aid--button (label action &optional help)
  "Insert a button named LABEL that calls ACTION without arguments."
  (insert-text-button label 'follow-link t 'help-echo help
                      'action (lambda (_button) (funcall action))))

(defun write-aid--actions (&rest actions)
  "Insert ACTIONS, each a list of a button label and its function."
  (dolist (action actions)
    (insert "[")
    (write-aid--button (car action) (cadr action))
    (insert "] "))
  (insert "\n"))

(defun write-aid--command-and-refresh (command)
  "Call COMMAND interactively, then refresh the originating WRITE-AID view."
  (let ((buffer (current-buffer)))
    (call-interactively command)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (write-aid-refresh-view)))))

(defun write-aid--warnings (warnings)
  "Report which files are unavailable based on WARNINGS."
  (when warnings
    (write-aid--heading "Incomplete statistics — unavailable files")
    (dolist (warning warnings)
      (write-aid--insert "  %s: %s" (write-aid--portable (car warning)) (cdr warning)))
    (insert "\n")))

(defun write-aid--source-label (source)
  "Return a display name for SOURCE, a buffer or a local path."
  (if (bufferp source) (or (buffer-name source) "(killed buffer)") (write-aid--portable source)))

(defun write-aid--paragraph-link (label paragraph)
  "Insert LABEL and a source navigation link for PARAGRAPH."
  (if (not paragraph)
      (write-aid--insert "%s: —" label)
    (insert label ": ")
    (write-aid--button
     (format "%d characters" (write-aid--paragraph-length paragraph))
     (lambda ()
       (write-aid--open-location (write-aid--paragraph-source paragraph)
                                 (write-aid--paragraph-start paragraph)))
     (write-aid--source-label (write-aid--paragraph-source paragraph)))
    (insert "\n")))

(defun write-aid--insert-stats (stats)
  "Render comprehensive basic STATS in the current view."
  (let* ((chars (write-aid--stats-chars stats))
         (words (write-aid--stats-words stats))
         (unique (hash-table-count (write-aid--stats-frequency stats)))
         (paragraphs (write-aid--stats-paragraphs stats))
         (nonspace (write-aid--stats-nonspace stats))
         (dialogue (write-aid--stats-dialogue stats)))
    (write-aid--heading "General statistics")
    (write-aid--insert "Characters:                      %d" chars)
    (write-aid--insert "Without whitespace:              %d" nonspace)
    (write-aid--insert "Without whitespace and periods:  %d" (write-aid--stats-no-periods stats))
    (write-aid--insert "Words:                           %d" words)
    (write-aid--insert "Unique words:                    %d" unique)
    (write-aid--insert "Average characters per word:     %.2f"
                       (write-aid--divide (write-aid--stats-word-chars stats) words))
    (write-aid--insert "Type-token ratio:                %.2f%%" (write-aid--percent unique words))
    (write-aid--insert "Lines:                           %d" (write-aid--stats-lines stats))
    (write-aid--heading "Publishing estimates")
    (write-aid--insert "Pages: %s   Author's sheets: %s   Reading time: %s"
                       (write-aid--units (write-aid--pages chars))
                       (write-aid--units (write-aid--sheets chars))
                       (write-aid--reading-time words))
    (write-aid--heading "Paragraphs")
    (write-aid--insert "Paragraphs: %d   Average words: %.2f   Average characters: %.2f"
                       paragraphs (write-aid--divide words paragraphs)
                       (write-aid--divide (write-aid--stats-paragraph-chars stats) paragraphs))
    (write-aid--paragraph-link "Shortest" (write-aid--stats-shortest stats))
    (write-aid--paragraph-link "Longest" (write-aid--stats-longest stats))
    (write-aid--heading "Dialogue (heuristic)")
    (write-aid--insert "Dialogue: %.2f%%   Nondialogue: %.2f%%"
                       (write-aid--percent dialogue nonspace)
                       (write-aid--percent (- nonspace dialogue) nonspace))))

(cl-defstruct (write-aid--scope (:constructor write-aid--scope-create))
  kind source start end index title)

(defun write-aid--manuscript-scope (&optional id)
  "Make an analysis scope for manuscript ID or the active manuscript."
  (let ((record (write-aid--manuscript id)))
    (write-aid--scope-create :kind 'manuscript :source (alist-get 'id record)
                             :title (alist-get 'name record))))

(defun write-aid--region-scope (start end)
  "Make a scope for START to END in the current buffer."
  (write-aid--scope-create :kind 'region :source (current-buffer)
                           :start (copy-marker start) :end (copy-marker end t)
                           :title (format "Region in %s" (buffer-name))))

(defun write-aid--buffer-scope ()
  "Make a scope for the current buffer."
  (write-aid--scope-create :kind 'buffer :source (current-buffer) :title (buffer-name)))

(defun write-aid--file-scope (file)
  "Make a scope for local FILE."
  (let ((path (write-aid--canonical file)))
    (write-aid--scope-create :kind 'file :source path :title (write-aid--source-label path))))

(defun write-aid--chapter-scope (chapter index)
  "Make a scope for CHAPTER at zero-based INDEX in its file."
  (write-aid--scope-create :kind 'chapter :source (write-aid--chapter-source chapter)
                           :index index :title (write-aid--chapter-title chapter)))

(defun write-aid--with-scope (scope function)
  "Call FUNCTION with (START END SOURCE LABEL) inside a single-source SCOPE."
  (let ((kind (write-aid--scope-kind scope))
        (source (write-aid--scope-source scope))
        (title (write-aid--scope-title scope)))
    (pcase kind
      ((or 'region 'buffer)
       (unless (buffer-live-p source) (user-error "The source buffer was killed"))
       (with-current-buffer source
         (save-restriction
           (widen)
           (funcall function
                    (if (eq kind 'buffer) (point-min) (marker-position (write-aid--scope-start scope)))
                    (if (eq kind 'buffer) (point-max) (marker-position (write-aid--scope-end scope)))
                    source title))))
      ((or 'file 'chapter)
       (write-aid--with-source
        source
        (lambda ()
          (write-aid--check-text)
          (if (eq kind 'file)
              (funcall function (point-min) (point-max) source title)
            (let ((chapter (nth (write-aid--scope-index scope) (write-aid--chapters source))))
              (unless chapter (user-error "This chapter no longer exists; refresh the chapter index"))
              (funcall function (write-aid--chapter-start chapter) (write-aid--chapter-end chapter)
                       source (write-aid--chapter-title chapter)))))))
      (_ (error "Not a single-source scope")))))

(defun write-aid--scope-stats (scope)
  "Return (STATS WARNINGS TITLE) for SCOPE."
  (if (eq (write-aid--scope-kind scope) 'manuscript)
      (let* ((record (write-aid--manuscript (write-aid--scope-source scope)))
             (summary (write-aid--summarize record)))
        (list (write-aid--summary-stats summary) (write-aid--summary-warnings summary)
              (alist-get 'name record)))
    (write-aid--with-scope
     scope (lambda (start end source label) (list (write-aid--scan start end source) nil label)))))

(defun write-aid--chapter-data (record)
  "Measure chapters in manuscript RECORD, returning (FILES . WARNINGS).
Each element of FILES is a list of measured chapters in a single file."
  (let (files warnings)
    (dolist (path (write-aid--files record))
      (condition-case err
          (push
           (write-aid--with-source
            path
            (lambda ()
              (write-aid--check-text)
              (let ((chapters (write-aid--chapters path)))
                (dolist (chapter chapters chapters)
                  (let ((words 0) (start (write-aid--chapter-start chapter))
                        (end (write-aid--chapter-end chapter)))
                    (write-aid--map-words (lambda (_ _position) (cl-incf words)) start end t)
                    (setf (write-aid--chapter-stats chapter)
                          (write-aid--stats-create :chars (- end start) :words words)))))))
           files)
        (error (push (cons path (error-message-string err)) warnings))))
    (cons (nreverse files) (nreverse warnings))))

(defun write-aid--pick-chapter ()
  "Prompt for a chapter scope in the active manuscript."
  (let (choices)
    (dolist (chapters (car (write-aid--chapter-data (write-aid--manuscript))))
      (cl-loop for chapter in chapters for index from 0 do
               (push (cons (format "%s · %d · %s"
                                   (write-aid--source-label (write-aid--chapter-source chapter))
                                   (1+ index) (write-aid--chapter-title chapter))
                           (write-aid--chapter-scope chapter index)) choices)))
    (unless choices (user-error "No accessible chapters; see the dashboard for file warnings"))
    (cdr (assoc (completing-read "Chapter: " (nreverse choices) nil t) choices))))

(defun write-aid--ask-scope ()
  "Prompt for an analysis scope."
  (pcase (completing-read "Analyze: " '("region" "buffer" "file" "chapter" "manuscript") nil t)
    ("region" (unless (use-region-p) (user-error "Select a region first"))
     (write-aid--region-scope (region-beginning) (region-end)))
    ("buffer" (write-aid--buffer-scope))
    ("file" (write-aid--file-scope (read-file-name "Analyze file: " nil buffer-file-name t)))
    ("chapter" (write-aid--pick-chapter))
    ("manuscript" (write-aid--manuscript-scope))))

(defun write-aid--interactive-scope ()
  "Get the selection, current buffer, or active manuscript for analysis."
  (cond (current-prefix-arg (write-aid--ask-scope))
        ((derived-mode-p 'write-aid-view-mode) (write-aid--manuscript-scope))
        ((use-region-p) (write-aid--region-scope (region-beginning) (region-end)))
        (t (write-aid--buffer-scope))))

(defun write-aid--statistics-view (scope)
  "Show a detailed statistics buffer for SCOPE."
  (write-aid--view
   "Statistics"
   (lambda ()
     (pcase-let ((`(,stats ,warnings ,title) (write-aid--scope-stats scope)))
       (write-aid--insert "%s — Statistics" title)
       (write-aid--warnings warnings)
       (write-aid--actions (list "Frequency" (lambda () (write-aid-word-frequency scope)))
                           (list "Repetitions" (lambda () (write-aid-repetitions scope))))
       (write-aid--insert-stats stats)))))

(defun write-aid-buffer-statistics ()
  "Analyze the current buffer, or just its selected region."
  (interactive)
  (write-aid--statistics-view
   (if (use-region-p) (write-aid--region-scope (region-beginning) (region-end))
     (write-aid--buffer-scope))))

(defun write-aid-region-statistics (start end)
  "Analyze the selected region between START and END."
  (interactive (if (use-region-p) (list (region-beginning) (region-end))
                 (user-error "Select a region first")))
  (write-aid--statistics-view (write-aid--region-scope start end)))

(defun write-aid-file-statistics (file)
  "Analyze local FILE, preferring any unsaved visiting buffer."
  (interactive (list (read-file-name "Analyze file: " nil buffer-file-name t)))
  (write-aid--statistics-view (write-aid--file-scope file)))

(defun write-aid-chapter-statistics (scope)
  "Show complete statistics for the selected chapter SCOPE."
  (interactive (list (write-aid--pick-chapter)))
  (write-aid--statistics-view scope))

(defun write-aid-word-frequency (scope)
  "Display vocabulary frequency for SCOPE.
Use the region if selected, otherwise the buffer; from a WRITE-AID view
use the active manuscript.  With a prefix argument, choose the scope."
  (interactive (list (write-aid--interactive-scope)))
  (let (alphabetical)
    (write-aid--view
     "Frequency"
     (lambda ()
       (pcase-let* ((`(,stats ,warnings ,title) (write-aid--scope-stats scope))
                    (words (write-aid--stats-words stats))
                    (unique (hash-table-count (write-aid--stats-frequency stats)))
                    (rows (write-aid--frequency-rows stats alphabetical)))
         (write-aid--insert "%s — Word frequency" title)
         (write-aid--warnings warnings)
         (write-aid--insert "%d tokens   %d types   TTR %.2f%% (depends on text length)"
                            words unique (write-aid--percent unique words))
         (write-aid--insert "Filters: length ≥ %d, count ≥ %d, stopwords %s; %d rows shown."
                            write-aid-frequency-min-length write-aid-frequency-min-occurrences
                            (if write-aid-frequency-exclude-stopwords "excluded" "included")
                            (length rows))
         (write-aid--actions
          (list (if alphabetical "Sort by occurrences" "Sort alphabetically")
                (lambda () (setq alphabetical (not alphabetical)) (write-aid-refresh-view))))
         (write-aid--insert "%10s %11s   %s" "Occurrences" "Percentage" "Word")
         (dolist (row rows)
           (write-aid--insert "%11d %10.2f%%   %s" (nth 1 row) (nth 2 row) (car row))))))))

(defun write-aid--scope-repetitions (scope)
  "Return (REPETITIONS WARNINGS TITLE) for SCOPE."
  (if (eq (write-aid--scope-kind scope) 'manuscript)
      (let ((record (write-aid--manuscript (write-aid--scope-source scope)))
            results warnings)
        (dolist (file (write-aid--files record))
          (condition-case err
              (push (write-aid--with-source
                     file (lambda ()
                            (write-aid--check-text)
                            (write-aid--repetitions (point-min) (point-max) file
                                                    (write-aid--source-label file))))
                    results)
            (error (push (cons file (error-message-string err)) warnings))))
        (list (apply #'append (nreverse results)) (nreverse warnings) (alist-get 'name record)))
    (write-aid--with-scope
     scope (lambda (start end source label)
             (list (write-aid--repetitions start end source label) nil label)))))

(defun write-aid-repetitions (scope)
  "Detect repeated words in SCOPE, only on request.
Use a prefix argument to choose the scope."
  (interactive (list (write-aid--interactive-scope)))
  (write-aid--view
   "Repetitions"
   (lambda ()
     (pcase-let ((`(,results ,warnings ,title) (write-aid--scope-repetitions scope)))
       (write-aid--insert "%s — Local repetitions" title)
       (write-aid--warnings warnings)
       (write-aid--insert "Window: %d words   Threshold: %d occurrences   Minimum length: %d"
                          (max 1 write-aid-repetition-window)
                          (max 2 write-aid-repetition-threshold) write-aid-repetition-min-length)
       (insert "\n")
       (if (not results)
           (insert "No repetitions found.\n")
         (dolist (entry results)
           (write-aid--button
            (write-aid--repetition-word entry)
            (lambda () (write-aid--open-location (write-aid--repetition-source entry)
                                                 (write-aid--repetition-start entry))))
           (write-aid--insert " × %d   %s, character %d" (write-aid--repetition-count entry)
                              (write-aid--repetition-label entry)
                              (write-aid--repetition-start entry))))))))

(defun write-aid-chapter-index (&optional id)
  "Display interactive chapter statistics for manuscript ID or the active one."
  (interactive)
  (setq id (alist-get 'id (write-aid--manuscript id)))
  (write-aid--view
   "Chapters"
   (lambda ()
     (let* ((record (write-aid--manuscript id))
            (data (write-aid--chapter-data record))
            (total (cl-loop for chapters in (car data)
                            sum (cl-loop for chapter in chapters
                                         sum (write-aid--stats-chars
                                              (write-aid--chapter-stats chapter)))))
            (number 0))
       (write-aid--insert "%s — Chapter index" (alist-get 'name record))
       (write-aid--warnings (cdr data))
       (dolist (chapters (car data))
         (write-aid--heading (write-aid--source-label (write-aid--chapter-source (car chapters))))
         (cl-loop
          for chapter in chapters for index from 0 do
          (unless (write-aid--chapter-preamble chapter) (cl-incf number))
          (let* ((item chapter) (scope (write-aid--chapter-scope item index))
                 (stats (write-aid--chapter-stats item))
                 (chars (write-aid--stats-chars stats)) (words (write-aid--stats-words stats)))
            (insert (if (write-aid--chapter-preamble item) "  — " (format "%3d " number)))
            (write-aid--button
             (write-aid--chapter-title item)
             (lambda () (write-aid--open-location (write-aid--chapter-source item)
                                                  (write-aid--chapter-start item))))
            (write-aid--insert " — %d chars · %d words · %sp · %s a.s. · %s · %.2f%%"
                               chars words (write-aid--units (write-aid--pages chars))
                               (write-aid--units (write-aid--sheets chars))
                               (write-aid--reading-time words) (write-aid--percent chars total))
            (insert "    ")
            (write-aid--actions (list "Statistics" (lambda () (write-aid-chapter-statistics scope)))
                                (list "Frequency" (lambda () (write-aid-word-frequency scope)))
                                (list "Repetitions" (lambda () (write-aid-repetitions scope)))))))))))

(defun write-aid--file-list (record)
  "Insert the ordered file list for manuscript RECORD."
  (cl-loop for path in (write-aid--files record) for index from 1 do
           (let ((file path))
             (insert (format "%2d. " index))
             (write-aid--button (write-aid--source-label file) (lambda () (write-aid-open-file file)))
             (insert "\n"))))

(defun write-aid-list-files (&optional id)
  "Show the ordered files of manuscript ID, defaulting to the active one."
  (interactive)
  (setq id (alist-get 'id (write-aid--manuscript id)))
  (write-aid--view
   "Files"
   (lambda ()
     (let ((record (write-aid--manuscript id)))
       (write-aid--insert "%s — Files (%d / %d)" (alist-get 'name record)
                          (length (alist-get 'files record)) write-aid--file-limit)
       (write-aid--file-list record)))))

;;;###autoload
(defun write-aid-manuscript-manager ()
  "Create, select, rename and manage manuscripts and their files."
  (interactive)
  (write-aid--view
   "Manuscripts"
   (lambda ()
     (let* ((catalog (write-aid--manuscripts))
            (active-id (alist-get 'active catalog))
            (active (write-aid--find-manuscript catalog active-id)))
       (write-aid--insert "WRITE-AID™ — Manuscript manager")
       (write-aid--actions
        (list "Create" (lambda () (write-aid--command-and-refresh #'write-aid-create-manuscript)))
        (list "Rename" (lambda () (write-aid--command-and-refresh #'write-aid-rename-manuscript)))
        (list "Delete definition" (lambda () (write-aid--command-and-refresh #'write-aid-delete-manuscript)))
        (list "Dashboard" #'write-aid-dashboard))
       (if (seq-empty-p (alist-get 'manuscripts catalog))
           (insert "No manuscript definitions. Choose Create to begin.\n")
         (insert "\nSelect a manuscript:\n")
         (seq-doseq (record (alist-get 'manuscripts catalog))
           (let ((id (alist-get 'id record)))
             (insert (if (equal id active-id) "* " "  "))
             (write-aid--button (alist-get 'name record)
                                (lambda () (write-aid-select-manuscript id) (write-aid-refresh-view)))
             (write-aid--insert " (%d files)" (length (alist-get 'files record))))))
       (when active
         (write-aid--heading (format "Files in %s" (alist-get 'name active)))
         (write-aid--actions
          (list "Add file" (lambda () (write-aid--command-and-refresh #'write-aid-add-file)))
          (list "Remove file" (lambda () (write-aid--command-and-refresh #'write-aid-remove-file)))
          (list "Reorder files" (lambda () (write-aid--command-and-refresh #'write-aid-reorder-file))))
         (write-aid--file-list active))))))

(defun write-aid--goal-progress (goal stats)
  "Return (CURRENT TARGET PERCENT REMAINING) for GOAL and STATS."
  (let ((current (if (equal (alist-get 'unit goal) "words")
                     (write-aid--stats-words stats) (write-aid--stats-chars stats)))
        (target (alist-get 'target goal)))
    (list current target (write-aid--percent current target) (max 0 (- target current)))))

(defun write-aid--insert-goal (record stats)
  "Show goal progress for manuscript RECORD using STATS."
  (write-aid--heading "Progress")
  (let* ((goal (alist-get 'goal record)) (id (alist-get 'id record)))
    (if (eq goal :null)
        (insert "No goal set.\n")
      (pcase-let* ((`(,current ,target ,percent ,remaining) (write-aid--goal-progress goal stats))
                   (filled (min 20 (floor (/ percent 5)))))
        (write-aid--insert "[%s%s] %d / %d %s — %.1f%%; %d remaining"
                           (make-string filled ?#) (make-string (- 20 filled) ?-)
                           current target (alist-get 'unit goal) percent remaining)))
    (write-aid--actions
     (list "Set goal" (lambda () (write-aid--command-and-refresh #'write-aid-set-goal)))
     (list "Clear goal" (lambda () (write-aid-clear-goal id) (write-aid-refresh-view))))))

;;;###autoload
(defun write-aid-dashboard ()
  "Open the dashboard for the active manuscript.  Use g to refresh."
  (interactive)
  (write-aid--view
   "Dashboard"
   (lambda ()
     (write-aid--insert "WRITE-AID™ %s" write-aid-version)
     (let ((record (write-aid--manuscript nil t)))
       (if (not record)
           (progn (insert "\nNo active manuscript.\n")
                  (write-aid--actions (list "Manuscript manager" #'write-aid-manuscript-manager)))
         (let* ((id (alist-get 'id record))
                (summary (write-aid--summarize record t))
                (stats (write-aid--summary-stats summary))
                (scope (write-aid--manuscript-scope id)))
           (write-aid--heading (format "Manuscript: %s" (alist-get 'name record)))
           (write-aid--insert "Files: %d / %d   Chapters: %d" (length (alist-get 'files record))
                              write-aid--file-limit
                              (cl-loop for file in (write-aid--summary-files summary)
                                       sum (write-aid--file-chapter-count file)))
           (write-aid--warnings (write-aid--summary-warnings summary))
           (write-aid--actions
            (list "Manuscripts" #'write-aid-manuscript-manager)
            (list "Chapters" (lambda () (write-aid-chapter-index id)))
            (list "Frequency" (lambda () (write-aid-word-frequency scope)))
            (list "Repetitions" (lambda () (write-aid-repetitions scope)))
            (list "Sessions" (lambda () (write-aid-session-history nil id)))
            (list "Snapshots" (lambda () (write-aid-snapshots nil id))))
           (write-aid--insert-stats stats)
           (write-aid--insert-goal record stats)
           (write-aid--heading "Writing sessions")
           (condition-case err
               (let ((totals (write-aid--history-totals (write-aid--session-history id))))
                 (write-aid--insert "%d recorded sessions   Total active time: %s"
                                    (alist-get 'count totals)
                                    (write-aid--duration (alist-get 'active totals) t)))
             (user-error (write-aid--insert "%s" (error-message-string err))))
           (write-aid--insert "Current session: %s"
                              (cond ((not write-aid--current-session) "Inactive")
                                    ((write-aid--session-paused write-aid--current-session) "Paused")
                                    (t "Recording")))
           (write-aid--actions (list "Session controls" #'write-aid-session))
           (write-aid--heading "Files")
           (write-aid--file-list record)))))))

(defalias 'write-aid-refresh-statistics #'write-aid-dashboard
  "Open and recalculate the current manuscript dashboard.")

(defun write-aid--timestamp (value)
  "Format epoch seconds VALUE in local time."
  (format-time-string "%Y-%m-%d %H:%M:%S" (seconds-to-time value)))

(defun write-aid--insert-session (record live)
  "Display all metrics in session RECORD.  LIVE denotes an ongoing session."
  (write-aid--insert "Manuscript: %s" (alist-get 'name record))
  (write-aid--insert "Started: %s" (write-aid--timestamp (alist-get 'start record)))
  (write-aid--insert "%s: %s"
                     (if live "Measured at" "Ended") (write-aid--timestamp (alist-get 'end record)))
  (when (eq t (alist-get 'recovered record))
    (insert "Recovered from the last checkpoint after an unclean shutdown.\n"))
  (when (eq t (alist-get 'incomplete record))
    (insert "Incomplete word counts — one or more files were unavailable.\n"))
  (write-aid--insert "Wall time: %s   Active writing: %s"
                     (write-aid--duration (alist-get 'wall record) t)
                     (write-aid--duration (alist-get 'active record) t))
  (write-aid--insert "Characters: %d inserted, %d deleted, %+d net"
                     (alist-get 'inserted record) (alist-get 'deleted record) (alist-get 'net record))
  (write-aid--insert "Words: %d at start, %d %s, %+d net"
                     (alist-get 'start_words record) (alist-get 'end_words record)
                     (if live "now" "at end") (alist-get 'net_words record))
  (write-aid--insert "Per active minute: %.2f inserted characters, %+.2f net words"
                     (alist-get 'inserted_rate record) (alist-get 'net_words_rate record))
  (insert "Insertions include paste, undo and redo; they do not measure original writing.\n")
  (write-aid--heading "Edited files")
  (if (seq-empty-p (alist-get 'files record))
      (insert "No attributed edits.\n")
    (seq-doseq (file (alist-get 'files record))
      (let ((path (expand-file-name file "~/")))
        (write-aid--button file (lambda () (write-aid--open-location path)))
        (insert "\n")))))

(defun write-aid-session ()
  "Show controls and metrics for the current writing session."
  (interactive)
  (write-aid--view
   "Current Session"
   (lambda ()
     (let* ((session write-aid--current-session)
            (paused (and session (write-aid--session-paused session))))
       (write-aid--insert "Writing session — %s"
                          (cond (paused "Paused") (session "Recording") (t "Inactive")))
       (if session
           (write-aid--actions
            (if paused
                (list "Resume" (lambda () (write-aid--command-and-refresh #'write-aid-resume-session)))
              (list "Pause" (lambda () (write-aid--command-and-refresh #'write-aid-pause-session))))
            (list "End session" (lambda () (write-aid--command-and-refresh #'write-aid-end-session)))
            (list "History" #'write-aid-session-history))
         (write-aid--actions
          (list "Start session" (lambda () (write-aid--command-and-refresh #'write-aid-start-session)))
          (list "History" #'write-aid-session-history)))
       (when session (write-aid--insert-session (write-aid--session-record session) t))))))

(defun write-aid-session-history (&optional all id)
  "Show session history for manuscript ID or the active one.
With prefix argument ALL, or if none is active, include all manuscripts."
  (interactive "P")
  (let ((id (unless all (or id (alist-get 'id (write-aid--manuscript nil t))))))
    (write-aid--view
     "Sessions"
     (lambda ()
       (let* ((records (write-aid--session-history id))
              (totals (write-aid--history-totals records)))
         (write-aid--insert "Writing sessions — %s"
                            (if id (or (alist-get 'name (write-aid--manuscript id t)) "Archived manuscript")
                              "All manuscripts"))
         (write-aid--actions (list "Current session" #'write-aid-session)
                             (list "All manuscripts" (lambda () (write-aid-session-history t))))
         (write-aid--insert "%d sessions   Total active time: %s"
                            (alist-get 'count totals) (write-aid--duration (alist-get 'active totals) t))
         (write-aid--insert "%d inserted   %d deleted   %+d net characters   %+.2f net / session"
                            (alist-get 'inserted totals) (alist-get 'deleted totals)
                            (alist-get 'net totals) (alist-get 'average_net totals))
         (write-aid--insert "Velocity: %.2f inserted characters, %+.2f net words per active minute"
                            (alist-get 'inserted_rate totals) (alist-get 'net_words_rate totals))
         (insert "Aggregate word velocity excludes sessions with incomplete word counts.\n")
         (unless records (insert "\nNo completed sessions.\n"))
         (dolist (record records)
           (let ((entry record))
             (write-aid--button
              (write-aid--timestamp (alist-get 'start entry))
              (lambda () (write-aid--view "Session Details"
                                          (lambda () (write-aid--insert-session entry nil)))))
             (write-aid--insert "   %-18s %12s   %+d chars%s%s"
                                (alist-get 'name entry) (write-aid--duration (alist-get 'active entry) t)
                                (alist-get 'net entry)
                                (if (eq t (alist-get 'recovered entry)) " [recovered]" "")
                                (if (eq t (alist-get 'incomplete entry)) " [partial words]" "")))))))))

(defun write-aid--snapshot-label (record)
  "Return a completion label for a snapshot RECORD."
  (format "%s · %s · %s"
          (write-aid--timestamp (alist-get 'time record)) (alist-get 'name record)
          (substring (alist-get 'id record) 0 10)))

(defun write-aid--read-snapshot (prompt records)
  "Pick a snapshot from RECORDS using PROMPT."
  (unless records (user-error "No snapshots to select"))
  (let ((choices (mapcar (lambda (r) (cons (write-aid--snapshot-label r) r)) records)))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

(defun write-aid--comparison-arguments (&optional current-only id)
  "Prompt for a snapshot comparison, limited to ID when provided.
If CURRENT-ONLY, do not ask whether to use a second stored snapshot."
  (let* ((active (write-aid--manuscript nil t))
         (id (or id (and (not current-prefix-arg) (alist-get 'id active))))
         (before (write-aid--read-snapshot "Baseline snapshot: " (write-aid--snapshots id)))
         (manuscript (alist-get 'manuscript before))
         (live (write-aid--manuscript manuscript t))
         (current (or current-only
                      (and live (equal "current"
                                       (completing-read "Compare against: " '("current" "snapshot")
                                                        nil t nil nil "current"))))))
    (list before
          (unless current
            (write-aid--read-snapshot
             "Second snapshot: "
             (cl-remove (alist-get 'id before) (write-aid--snapshots manuscript)
                        :test #'equal :key (lambda (r) (alist-get 'id r))))))))

(defun write-aid--snapshot-delta-line (label delta &optional publishing)
  "Insert a comparison row for LABEL and DELTA, using PUBLISHING units if non-nil."
  (pcase-let ((`(,old ,new ,change ,percent) delta))
    (write-aid--insert
     "%-18s %12s → %-12s %12s   %s" label
     (if publishing (write-aid--units old) (number-to-string old))
     (if publishing (write-aid--units new) (number-to-string new))
     (if publishing (concat (if (< change 0) "−" "+") (write-aid--units (abs change)))
       (format "%+d" change))
     (if percent (format "%+.2f%%" percent) "n/a (zero baseline)"))))

(defun write-aid-compare-snapshots (before after)
  "Compare baseline snapshot BEFORE to AFTER.
Compare to current statistics when AFTER is nil.
Use a prefix argument to select a baseline across all manuscripts."
  (interactive (write-aid--comparison-arguments))
  (write-aid--view
   "Snapshot Comparison"
   (lambda ()
     (let* ((record (unless after (write-aid--manuscript (alist-get 'manuscript before) t)))
            (latest (or after (if record (write-aid--snapshot-data record (write-aid--summarize record))
                                (user-error "This manuscript definition was deleted; compare saved snapshots"))))
            (diff (write-aid--snapshot-differences before latest)))
       (write-aid--insert "Snapshot comparison")
       (write-aid--insert "Baseline: %s" (write-aid--snapshot-label before))
       (write-aid--insert "Compared: %s"
                          (if after (write-aid--snapshot-label after)
                            (format "Current statistics for %s" (alist-get 'name latest))))
       (unless (and (seq-empty-p (alist-get 'unavailable before))
                    (seq-empty-p (alist-get 'unavailable latest)))
         (insert "\nIncomplete statistics — one or both measurements had unavailable files.\n"))
       (write-aid--heading "Overall change")
       (dolist (item (car diff))
         (write-aid--snapshot-delta-line (alist-get (car item) write-aid--snapshot-metrics)
                                         (cdr item) (memq (car item) '(pages sheets))))
       (write-aid--heading "Per-file change")
       (dolist (entry (cadr diff))
         (pcase-let ((`(,path ,status . ,counts) entry))
           (pcase status
             ('comparable (write-aid--insert "%s" path)
              (write-aid--snapshot-delta-line "  Characters" (car counts))
              (write-aid--snapshot-delta-line "  Words" (cadr counts)))
             ('unavailable (write-aid--insert "%s — unavailable in at least one measurement" path))
             (_ (write-aid--insert "%s — %s (%d characters, %d words)"
                                   path status (car counts) (cadr counts))))))))))

(defun write-aid-compare-snapshot-to-current (snapshot)
  "Compare SNAPSHOT to live statistics for its manuscript."
  (interactive (list (car (write-aid--comparison-arguments t))))
  (write-aid-compare-snapshots snapshot nil))

(defun write-aid--snapshot-detail (snapshot)
  "Show the recorded metrics for SNAPSHOT."
  (write-aid--view
   "Snapshot Details"
   (lambda ()
     (let ((id (alist-get 'manuscript snapshot)))
       (write-aid--insert "%s" (write-aid--snapshot-label snapshot))
       (write-aid--actions
        (list "Compare to saved snapshot"
              (lambda ()
                (write-aid-compare-snapshots
                 snapshot
                 (write-aid--read-snapshot
                  "Second snapshot: "
                  (cl-remove (alist-get 'id snapshot) (write-aid--snapshots id)
                             :test #'equal :key (lambda (r) (alist-get 'id r)))))))
        (list "Compare to current"
              (lambda () (write-aid-compare-snapshot-to-current snapshot))))
       (dolist (metric write-aid--snapshot-metrics)
         (let ((value (alist-get (car metric) snapshot)))
           (write-aid--insert "%s: %s" (cdr metric)
                              (if (memq (car metric) '(pages sheets))
                                  (write-aid--units value) value))))
       (write-aid--insert "Files: %d   Chapters: %d"
                          (alist-get 'file_count snapshot) (alist-get 'chapters snapshot))
       (write-aid--heading "Recorded per-file counts")
       (seq-doseq (file (alist-get 'files snapshot))
         (write-aid--insert "%s: %d characters, %d words" (alist-get 'path file)
                            (alist-get 'chars file) (alist-get 'words file)))
       (unless (seq-empty-p (alist-get 'unavailable snapshot))
         (write-aid--heading "Incomplete statistics — unavailable files")
         (seq-doseq (path (alist-get 'unavailable snapshot)) (write-aid--insert "%s" path)))))))

(defun write-aid-snapshots (&optional all id)
  "Show snapshots for manuscript ID or the active manuscript.
With prefix argument ALL, or no active manuscript, include archived snapshots."
  (interactive "P")
  (let ((id (unless all (or id (alist-get 'id (write-aid--manuscript nil t))))))
    (write-aid--view
     "Snapshots"
     (lambda ()
       (let ((records (write-aid--snapshots id))
             (active (write-aid--manuscript id t)))
         (write-aid--insert "Snapshots — %s" (if id (or (alist-get 'name active) "Archived manuscript")
                                              "All manuscripts"))
         (apply #'write-aid--actions
                (append
                 (when active
                   (list (list "Create snapshot"
                               (lambda ()
                                 (write-aid-create-snapshot (alist-get 'id active))
                                 (write-aid-refresh-view)))))
                 (list (list "Compare"
                             (lambda ()
                               (let ((current-prefix-arg (unless id '(4))))
                                 (apply #'write-aid-compare-snapshots
                                        (write-aid--comparison-arguments nil id)))))
                       (list "All manuscripts" (lambda () (write-aid-snapshots t))))))
         (unless records (insert "\nNo snapshots yet.\n"))
         (dolist (record records)
           (let ((entry record))
             (write-aid--button (write-aid--snapshot-label entry)
                                (lambda () (write-aid--snapshot-detail entry)))
             (write-aid--insert "   %d chars   %d words%s" (alist-get 'chars entry)
                                (alist-get 'words entry)
                                (if (seq-empty-p (alist-get 'unavailable entry))
                                    "" " [incomplete]")))))))))

(provide 'write-aid-ui)
;;; write-aid-ui.el ends here
