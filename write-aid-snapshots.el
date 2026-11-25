;;; write-aid-snapshots.el --- Persistent statistical snapshots -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Save and compare manuscript metrics without saving manuscript text.

;;; Code:

(require 'write-aid-manuscript)

(defconst write-aid--empty-snapshots '((version . 1) (records . [])))
(defconst write-aid--snapshot-metrics
  '((chars . "Characters") (words . "Words") (pages . "Pages")
    (sheets . "Author's sheets") (unique . "Unique words")))

(defun write-aid--valid-snapshot-file-p (file)
  "Whether FILE is a valid snapshot file summary."
  (and (write-aid--local-path-p (alist-get 'path file))
       (natnump (alist-get 'chars file)) (natnump (alist-get 'words file))))

(defun write-aid--valid-snapshot-p (record)
  "Whether RECORD is a valid snapshot."
  (let ((files (alist-get 'files record))
        (missing (alist-get 'unavailable record))
        (file-count (alist-get 'file_count record)))
    (and (write-aid--id-p (alist-get 'id record))
         (write-aid--id-p (alist-get 'manuscript record))
         (stringp (alist-get 'name record))
         (numberp (alist-get 'time record))
         (cl-every (lambda (key) (natnump (alist-get key record)))
                   '(chars words unique chapters))
         (cl-every (lambda (key) (let ((n (alist-get key record))) (and (numberp n) (>= n 0))))
                   '(pages sheets))
         (write-aid--object-array-p files #'write-aid--valid-snapshot-file-p)
         (vectorp missing) (cl-every #'write-aid--local-path-p missing)
         (integerp file-count) (<= 1 file-count write-aid--file-limit)
         (= file-count (+ (length files) (length missing)))
         (write-aid--distinct-p
          (append (mapcar (lambda (file) (alist-get 'path file)) files) missing nil)))))

(defun write-aid--valid-snapshots-p (value)
  "Whether VALUE is valid snapshot storage."
  (let ((records (alist-get 'records value)))
    (and (write-aid--object-array-p records #'write-aid--valid-snapshot-p)
         (write-aid--distinct-p (mapcar (lambda (r) (alist-get 'id r)) records)))))

(defun write-aid--snapshots (&optional id)
  "Return snapshots for manuscript ID, or all snapshots when nil."
  (let ((records (alist-get 'records
                            (write-aid--json-read "snapshots.json" write-aid--empty-snapshots
                                                  #'write-aid--valid-snapshots-p))))
    (sort (cl-remove-if-not (lambda (r) (or (not id) (equal id (alist-get 'manuscript r))))
                            (append records nil))
          (lambda (a b) (> (alist-get 'time a) (alist-get 'time b))))))

(defun write-aid--snapshot-data (record summary)
  "Convert manuscript RECORD and its SUMMARY into snapshot metadata."
  (let* ((stats (write-aid--summary-stats summary))
         (characters (write-aid--stats-chars stats))
         (files (write-aid--summary-files summary)))
    `((id . ,(write-aid--new-id))
      (manuscript . ,(alist-get 'id record))
      (name . ,(alist-get 'name record))
      (time . ,(float-time))
      (chars . ,characters)
      (words . ,(write-aid--stats-words stats))
      (pages . ,(write-aid--pages characters))
      (sheets . ,(write-aid--sheets characters))
      (unique . ,(hash-table-count (write-aid--stats-frequency stats)))
      (file_count . ,(length (alist-get 'files record)))
      (chapters . ,(cl-loop for file in files sum (write-aid--file-chapter-count file)))
      (unavailable . ,(vconcat (mapcar (lambda (warning) (write-aid--portable (car warning)))
                                       (write-aid--summary-warnings summary))))
      (files . ,(vconcat
                 (mapcar (lambda (file)
                           (let ((file-stats (write-aid--file-stats-stats file)))
                             `((path . ,(write-aid--portable (write-aid--file-stats-path file)))
                               (chars . ,(write-aid--stats-chars file-stats))
                               (words . ,(write-aid--stats-words file-stats)))))
                         files))))))

(defun write-aid-create-snapshot (&optional id)
  "Save a statistical snapshot of manuscript ID, defaulting to the active one."
  (interactive)
  (let* ((record (write-aid--manuscript id))
         (value (write-aid--json-read "snapshots.json" write-aid--empty-snapshots
                                     #'write-aid--valid-snapshots-p))
         (summary (write-aid--summarize record))
         (snapshot (write-aid--snapshot-data record summary)))
    (setf (alist-get 'records value) (vconcat (vector snapshot) (alist-get 'records value)))
    (write-aid--json-write "snapshots.json" write-aid--empty-snapshots
                           #'write-aid--valid-snapshots-p value)
    (when (called-interactively-p 'interactive)
      (message "Saved %s snapshot for %s"
               (if (write-aid--summary-warnings summary) "an incomplete" "a")
               (alist-get 'name record)))
    snapshot))

(defun write-aid--snapshot-delta (before after key)
  "Return (OLD NEW CHANGE PERCENT) from BEFORE to AFTER for KEY."
  (let* ((old (alist-get key before))
         (new (alist-get key after))
         (change (- new old)))
    (list old new change (when (> old 0) (write-aid--percent change old)))))

(defun write-aid--snapshot-differences (before after)
  "Compute overall and per-file changes from BEFORE to AFTER."
  (unless (equal (alist-get 'manuscript before) (alist-get 'manuscript after))
    (user-error "Choose snapshots from the same manuscript"))
  (let ((baseline (make-hash-table :test #'equal))
        (current (make-hash-table :test #'equal))
        paths)
    (dolist (pair (list (cons before baseline) (cons after current)))
      (seq-doseq (file (alist-get 'files (car pair)))
        (let ((path (alist-get 'path file)))
          (push path paths)
          (puthash path file (cdr pair))))
      (seq-doseq (path (alist-get 'unavailable (car pair)))
        (push path paths)
        (puthash path 'unavailable (cdr pair))))
    (list
     (mapcar (lambda (metric) (cons (car metric)
                                    (write-aid--snapshot-delta before after (car metric))))
             write-aid--snapshot-metrics)
     (mapcar (lambda (path)
               (let ((a (gethash path baseline)) (b (gethash path current)))
                 (cond
                  ((or (eq a 'unavailable) (eq b 'unavailable))
                   (list path 'unavailable))
                  ((null a) (list path 'added (alist-get 'chars b) (alist-get 'words b)))
                  ((null b) (list path 'removed (alist-get 'chars a) (alist-get 'words a)))
                  (t (list path 'comparable (write-aid--snapshot-delta a b 'chars)
                           (write-aid--snapshot-delta a b 'words))))))
             (sort (delete-dups paths) #'string-lessp)))))

(provide 'write-aid-snapshots)
;;; write-aid-snapshots.el ends here
