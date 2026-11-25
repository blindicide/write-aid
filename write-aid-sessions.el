;;; write-aid-sessions.el --- Explicit writing sessions -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Session hooks are installed only while recording.  One atomic JSON file
;; holds both the checkpoint and history so recovery can be idempotent.

;;; Code:

(require 'write-aid-manuscript)

(defcustom write-aid-session-inactivity-threshold 300
  "Largest interval in seconds between edits counted as active writing."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-session-checkpoint-interval 60
  "Seconds between writes of an open session's recovery checkpoint."
  :type 'natnum :group 'write-aid)

(cl-defstruct (write-aid--session (:constructor write-aid--session-create))
  id manuscript name started start-words start-incomplete files directory
  (inserted 0) (deleted 0) (active 0.0) previous paused timer
  (edited (make-hash-table :test #'equal))
  (membership-cache (make-hash-table :test #'equal)))

(defvar write-aid--current-session nil)
(defvar-local write-aid--session-before-tick nil)
(defconst write-aid--empty-sessions '((version . 1) (records . []) (checkpoint . :null)))

(defun write-aid--session-time ()
  "Return the current session clock as epoch seconds."
  (float-time))

(defun write-aid--valid-session-p (record)
  "Whether RECORD is a completed session or checkpoint."
  (let ((start (alist-get 'start record))
        (end (alist-get 'end record))
        (files (alist-get 'files record)))
    (and (write-aid--id-p (alist-get 'id record))
         (write-aid--id-p (alist-get 'manuscript record))
         (stringp (alist-get 'name record))
         (numberp start) (numberp end) (>= end start)
         (cl-every (lambda (key) (natnump (alist-get key record)))
                   '(inserted deleted start_words end_words))
         (cl-every (lambda (key) (integerp (alist-get key record))) '(net net_words))
         (cl-every (lambda (key) (numberp (alist-get key record)))
                   '(wall active inserted_rate net_words_rate))
         (>= (alist-get 'active record) 0) (>= (alist-get 'wall record) 0)
         (memq (alist-get 'incomplete record) '(t :false))
         (memq (alist-get 'recovered record) '(t :false))
         (vectorp files) (cl-every #'write-aid--local-path-p files)
         (write-aid--distinct-p files))))

(defun write-aid--valid-sessions-p (value)
  "Whether VALUE is valid session storage."
  (let ((records (alist-get 'records value))
        (checkpoint (alist-get 'checkpoint value)))
    (and (write-aid--object-array-p records #'write-aid--valid-session-p)
         (write-aid--distinct-p (mapcar (lambda (r) (alist-get 'id r)) records))
         (or (eq checkpoint :null)
             (and (listp checkpoint) (write-aid--valid-session-p checkpoint))))))

(defun write-aid--session-storage ()
  "Read the session store in the currently bound data directory."
  (write-aid--json-read "sessions.json" (copy-tree write-aid--empty-sessions)
                        #'write-aid--valid-sessions-p))

(defun write-aid--save-session-storage (value)
  "Write session store VALUE atomically."
  (write-aid--json-write "sessions.json" write-aid--empty-sessions
                         #'write-aid--valid-sessions-p value))

(defun write-aid--record-session (store record)
  "Insert RECORD in STORE only if its identifier is not already recorded."
  (unless (seq-some (lambda (r) (equal (alist-get 'id r) (alist-get 'id record)))
                    (alist-get 'records store))
    (setf (alist-get 'records store) (vconcat (vector record) (alist-get 'records store)))))

(defun write-aid--recover-session (store)
  "Recover a stale checkpoint from STORE, at most once."
  (let ((checkpoint (alist-get 'checkpoint store)))
    (unless (or (eq checkpoint :null)
                (and write-aid--current-session
                     (equal (alist-get 'id checkpoint)
                            (write-aid--session-id write-aid--current-session))))
      (setf (alist-get 'recovered checkpoint) t)
      (write-aid--record-session store checkpoint)
      (setf (alist-get 'checkpoint store) :null)
      (write-aid--save-session-storage store)))
  store)

(defun write-aid--session-record (session)
  "Build a persistent metrics record for SESSION as of now."
  (let* ((start (write-aid--session-started session))
         (end (max start (write-aid--session-time)))
         (inserted (write-aid--session-inserted session))
         (deleted (write-aid--session-deleted session))
         (active (write-aid--session-active session))
         (words (write-aid--count-files (write-aid--session-files session) 'words))
         (start-words (write-aid--session-start-words session))
         (net-words (- (car words) start-words)))
    `((id . ,(write-aid--session-id session))
      (manuscript . ,(write-aid--session-manuscript session))
      (name . ,(write-aid--session-name session))
      (start . ,start) (end . ,end) (wall . ,(- end start)) (active . ,active)
      (inserted . ,inserted) (deleted . ,deleted) (net . ,(- inserted deleted))
      (start_words . ,start-words) (end_words . ,(car words)) (net_words . ,net-words)
      (inserted_rate . ,(write-aid--divide (* 60 inserted) active))
      (net_words_rate . ,(write-aid--divide (* 60 net-words) active))
      (incomplete . ,(if (or (cdr words) (write-aid--session-start-incomplete session)) t :false))
      (recovered . :false)
      (files . ,(vconcat (sort (hash-table-keys (write-aid--session-edited session))
                              #'string-lessp))))))

(defun write-aid--session-member (session)
  "Return the manuscript path edited in this buffer, or nil, for SESSION."
  (let* ((buffer (or (buffer-base-buffer) (current-buffer)))
         (name (buffer-local-value 'buffer-file-name buffer)))
    (when name
      (let* ((cache (write-aid--session-membership-cache session))
             (known (gethash name cache 'unknown)))
        (if (not (eq known 'unknown)) known
          (puthash
           name
           (condition-case nil
               (let* ((path (write-aid--canonical name))
                      (file-name-handler-alist nil)
                      (files (write-aid--session-files session)))
                 (or (car (member path files))
                     (seq-find (lambda (file) (file-equal-p path file)) files)))
             (error nil))
           cache))))))

(defun write-aid--session-before-change (_beg _end)
  "Remember the character tick to distinguish edits from property changes."
  (when (and write-aid--current-session
             (not (write-aid--session-paused write-aid--current-session))
             (write-aid--session-member write-aid--current-session))
    (setq write-aid--session-before-tick (buffer-chars-modified-tick))))

(defun write-aid--session-after-change (beg end old-length)
  "Attribute the change from BEG to END replacing OLD-LENGTH characters."
  (let ((session write-aid--current-session))
    (when (and session (not (write-aid--session-paused session))
               (not (eql write-aid--session-before-tick (buffer-chars-modified-tick))))
      (when-let ((file (write-aid--session-member session)))
        (let* ((now (write-aid--session-time))
               (previous (write-aid--session-previous session))
               (elapsed (and previous (- now previous))))
          (when (and elapsed (<= 0 elapsed write-aid-session-inactivity-threshold))
            (cl-incf (write-aid--session-active session) elapsed))
          (setf (write-aid--session-previous session) now)
          (cl-incf (write-aid--session-inserted session) (- end beg))
          (cl-incf (write-aid--session-deleted session) old-length)
          (puthash (write-aid--portable file) t (write-aid--session-edited session)))))))

(defun write-aid--session-selection-guard (id)
  "Prevent switching away from an open session to manuscript ID."
  (unless (equal id (write-aid--session-manuscript write-aid--current-session))
    (user-error "End the current writing session before switching manuscripts")))

(defun write-aid--session-deletion-guard (id)
  "Prevent deletion of manuscript ID while it has an open session."
  (when (equal id (write-aid--session-manuscript write-aid--current-session))
    (user-error "End the current writing session before deleting its manuscript")))

(defun write-aid--session-refresh-members ()
  "Update the open session after a manuscript is edited."
  (let* ((session write-aid--current-session)
         (write-aid-data-directory (write-aid--session-directory session))
         (record (write-aid--manuscript (write-aid--session-manuscript session) t)))
    (when record
      (setf (write-aid--session-name session) (alist-get 'name record)
            (write-aid--session-files session) (write-aid--files record))
      (clrhash (write-aid--session-membership-cache session)))))

(defun write-aid--session-checkpoint ()
  "Save a checkpoint of the open session without closing it."
  (when-let ((session write-aid--current-session))
    (let* ((write-aid-data-directory (write-aid--session-directory session))
           (store (write-aid--session-storage))
           (previous (alist-get 'checkpoint store)))
      (unless (or (eq previous :null)
                  (equal (alist-get 'id previous) (write-aid--session-id session)))
        (user-error "Another writing session has a checkpoint in %s" write-aid-data-directory))
      (setf (alist-get 'checkpoint store) (write-aid--session-record session))
      (write-aid--save-session-storage store))))

(defun write-aid--session-checkpoint-safely ()
  "Checkpoint in the background, reporting errors without affecting edits."
  (condition-case err
      (write-aid--session-checkpoint)
    (error (message "WRITE-AID checkpoint failed: %s" (error-message-string err)))))

(defun write-aid--session-close-safely ()
  "Close the current session on normal Emacs exit."
  (when write-aid--current-session
    (condition-case err
        (write-aid-end-session)
      (error (message "WRITE-AID could not close session; checkpoint kept: %s"
                      (error-message-string err))))))

(defconst write-aid--session-hooks
  '((before-change-functions . write-aid--session-before-change)
    (after-change-functions . write-aid--session-after-change)
    (kill-emacs-hook . write-aid--session-close-safely)
    (write-aid--before-activate-hook . write-aid--session-selection-guard)
    (write-aid--before-delete-hook . write-aid--session-deletion-guard)
    (write-aid--manuscripts-changed-hook . write-aid--session-refresh-members)))

(defun write-aid-start-session ()
  "Start recording edits in the active manuscript."
  (interactive)
  (when write-aid--current-session (user-error "A writing session is already open"))
  (let* ((record (write-aid--manuscript))
         (files (write-aid--files record))
         (words (write-aid--count-files files 'words)))
    (write-aid--recover-session (write-aid--session-storage))
    (let ((session (write-aid--session-create
                    :id (write-aid--new-id) :manuscript (alist-get 'id record)
                    :name (alist-get 'name record) :started (write-aid--session-time)
                    :start-words (car words) :start-incomplete (cdr words) :files files
                    :directory (file-name-directory (write-aid--data-path "sessions.json")))))
      (setq write-aid--current-session session)
      (condition-case err
          (write-aid--session-checkpoint)
        (error (setq write-aid--current-session nil) (signal (car err) (cdr err))))
      (dolist (hook write-aid--session-hooks) (add-hook (car hook) (cdr hook)))
      (let ((interval (max 1 write-aid-session-checkpoint-interval)))
        (setf (write-aid--session-timer session)
              (run-with-timer interval interval #'write-aid--session-checkpoint-safely)))
      (when (called-interactively-p 'interactive)
        (message "Writing session started for %s%s" (alist-get 'name record)
                 (if (cdr words) " (partial starting word count)" "")))
      session)))

(defun write-aid-pause-session ()
  "Pause recording edits and break the current active-time interval."
  (interactive)
  (unless write-aid--current-session (user-error "No open writing session"))
  (setf (write-aid--session-paused write-aid--current-session) t
        (write-aid--session-previous write-aid--current-session) nil)
  (write-aid--session-checkpoint-safely)
  (when (called-interactively-p 'interactive) (message "Writing session paused")))

(defun write-aid-resume-session ()
  "Resume a paused session without counting time spent paused."
  (interactive)
  (unless (and write-aid--current-session (write-aid--session-paused write-aid--current-session))
    (user-error "No paused writing session"))
  (setf (write-aid--session-paused write-aid--current-session) nil)
  (when (called-interactively-p 'interactive) (message "Writing session resumed")))

(defun write-aid--session-cleanup ()
  "Remove session hooks and timer and forget the in-memory session."
  (dolist (hook write-aid--session-hooks) (remove-hook (car hook) (cdr hook)))
  (when (and write-aid--current-session
             (timerp (write-aid--session-timer write-aid--current-session)))
    (cancel-timer (write-aid--session-timer write-aid--current-session)))
  (setq write-aid--current-session nil))

(defun write-aid-end-session ()
  "End and persist the open writing session."
  (interactive)
  (unless write-aid--current-session (user-error "No open writing session"))
  (let* ((session write-aid--current-session)
         (write-aid-data-directory (write-aid--session-directory session))
         (store (write-aid--session-storage))
         (checkpoint (alist-get 'checkpoint store))
         (record (write-aid--session-record session)))
    (unless (or (eq checkpoint :null)
                (equal (alist-get 'id checkpoint) (alist-get 'id record)))
      (user-error "Another writing session owns the checkpoint; refusing to overwrite it"))
    (write-aid--record-session store record)
    (setf (alist-get 'checkpoint store) :null)
    (write-aid--save-session-storage store)
    (write-aid--session-cleanup)
    (when (called-interactively-p 'interactive) (message "Writing session saved"))
    record))

(defun write-aid--session-history (&optional id)
  "Get completed sessions for manuscript ID, or all when nil, newest first."
  (let ((store (write-aid--recover-session (write-aid--session-storage))))
    (sort (cl-remove-if-not (lambda (r) (or (not id) (equal id (alist-get 'manuscript r))))
                            (append (alist-get 'records store) nil))
          (lambda (a b) (> (alist-get 'start a) (alist-get 'start b))))))

(defun write-aid--history-totals (records)
  "Return historical metrics across session RECORDS."
  (let* ((count (length records))
         (active (cl-loop for r in records sum (alist-get 'active r)))
         (inserted (cl-loop for r in records sum (alist-get 'inserted r)))
         (deleted (cl-loop for r in records sum (alist-get 'deleted r)))
         (net (- inserted deleted))
         (complete (cl-remove-if (lambda (r) (eq t (alist-get 'incomplete r))) records)))
    `((count . ,count) (active . ,active) (inserted . ,inserted) (deleted . ,deleted)
      (net . ,net) (average_net . ,(write-aid--divide net count))
      (inserted_rate . ,(write-aid--divide (* 60 inserted) active))
      (net_words_rate . ,(write-aid--divide
                         (* 60 (cl-loop for r in complete sum (alist-get 'net_words r)))
                         (cl-loop for r in complete sum (alist-get 'active r)))))))

(provide 'write-aid-sessions)
;;; write-aid-sessions.el ends here
