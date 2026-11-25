;;; write-aid-analysis.el --- Vocabulary and repetition analysis -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; On-demand analysis using WRITE-AID's shared Unicode tokenizer.

;;; Code:

(require 'write-aid-core)

(defcustom write-aid-frequency-min-length 1
  "Minimum length of words shown in frequency tables."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-frequency-min-occurrences 1
  "Minimum number of occurrences for a frequency row."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-frequency-limit 100
  "Maximum rows shown in frequency tables.  Zero means no limit."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-frequency-exclude-stopwords nil
  "Whether to hide configured stopwords in frequency tables."
  :type 'boolean :group 'write-aid)
(defcustom write-aid-english-stopwords
  '("a" "an" "and" "are" "as" "at" "be" "been" "but" "by" "for" "from" "had"
    "has" "have" "he" "her" "his" "i" "in" "is" "it" "its" "not" "of" "on"
    "or" "she" "that" "the" "their" "them" "there" "they" "this" "to" "was"
    "we" "were" "what" "when" "which" "who" "will" "with" "would" "you" "your")
  "English stopwords used when stopword exclusion is enabled."
  :type '(repeat string) :group 'write-aid)
(defcustom write-aid-russian-stopwords
  '("а" "бы" "был" "была" "были" "быть" "в" "во" "вы" "где" "да" "для" "его"
    "ее" "её" "если" "же" "за" "и" "из" "или" "их" "к" "как" "когда" "кто"
    "ли" "мы" "на" "над" "не" "ни" "но" "о" "об" "он" "она" "они" "от" "по"
    "под" "при" "с" "со" "так" "там" "то" "тоже" "только" "у" "что" "это" "я")
  "Russian stopwords used when stopword exclusion is enabled."
  :type '(repeat string) :group 'write-aid)
(defcustom write-aid-repetition-window 120
  "Length in words of the sliding window for repetitions."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-repetition-threshold 3
  "Occurrences required in a window to flag a repeated word."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-repetition-min-length 4
  "Minimum token length considered by repetition analysis."
  :type 'natnum :group 'write-aid)
(defcustom write-aid-repetition-exclude-stopwords t
  "Whether repetition analysis excludes the configured stopwords."
  :type 'boolean :group 'write-aid)

(defun write-aid--stopword-table (enabled)
  "Build a normalized stopword table if ENABLED."
  (when enabled
    (let ((table (make-hash-table :test #'equal)))
      (with-case-table (standard-case-table)
        (dolist (list (list write-aid-english-stopwords write-aid-russian-stopwords))
          (dolist (word list) (puthash (downcase word) t table))))
      table)))

(defun write-aid--frequency-rows (stats &optional alphabetical)
  "Return frequency rows from STATS, sorted ALPHABETICAL or by count."
  (let ((stopwords (write-aid--stopword-table write-aid-frequency-exclude-stopwords))
        (total (write-aid--stats-words stats))
        rows)
    (maphash
     (lambda (word count)
       (when (and (>= (length word) write-aid-frequency-min-length)
                  (>= count write-aid-frequency-min-occurrences)
                  (not (and stopwords (gethash word stopwords))))
         (push (list word count (write-aid--percent count total)) rows)))
     (write-aid--stats-frequency stats))
    (setq rows
          (sort rows (lambda (a b)
                       (cond ((or alphabetical (= (cadr a) (cadr b)))
                              (string-lessp (car a) (car b)))
                             (t (> (cadr a) (cadr b)))))))
    (if (> write-aid-frequency-limit 0) (seq-take rows write-aid-frequency-limit) rows)))

(cl-defstruct (write-aid--repetition (:constructor write-aid--repetition-create))
  word count source label start)

(defun write-aid--repetitions (start end source label)
  "Find local repetitions between START and END in SOURCE, with context LABEL."
  (let ((occurrences (make-hash-table :test #'equal))
        (stopwords (write-aid--stopword-table write-aid-repetition-exclude-stopwords))
        (window (max 1 write-aid-repetition-window))
        (threshold (max 2 write-aid-repetition-threshold))
        (index 0)
        results)
    (write-aid--map-words
     (lambda (word position)
       (when (and (>= (length word) write-aid-repetition-min-length)
                  (not (and stopwords (gethash word stopwords))))
         (push (cons index position) (gethash word occurrences)))
       (cl-incf index))
     start end)
    (maphash
     (lambda (word reversed)
       (when (>= (length reversed) threshold)
         (let* ((points (vconcat (nreverse reversed)))
                (size (length points))
                (right 0) run-start run-end)
           (cl-labels ((emit ()
                         (when run-start
                           (push (write-aid--repetition-create
                                  :word word :count (- run-end run-start)
                                  :source source :label label
                                  :start (cdr (aref points run-start)))
                                 results))))
             (dotimes (left size)
               (while (and (< right size)
                           (< (- (car (aref points right)) (car (aref points left))) window))
                 (cl-incf right))
               (when (>= (- right left) threshold)
                 (if (and run-start (< left run-end))
                     (setq run-end right)
                   (emit)
                   (setq run-start left run-end right))))
             (emit)))))
     occurrences)
    (sort results (lambda (a b) (< (write-aid--repetition-start a)
                                   (write-aid--repetition-start b))))))

(provide 'write-aid-analysis)
;;; write-aid-analysis.el ends here
