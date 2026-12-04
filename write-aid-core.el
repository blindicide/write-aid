;;; write-aid-core.el --- Counting and segmentation for WRITE-AID -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Buffer-based Unicode statistics.  This module does not visit or save files.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst write-aid-version "0.1.0"
  "Version of WRITE-AID.")

(defgroup write-aid nil
  "Offline manuscript statistics and writing tools."
  :group 'text)

(defcustom write-aid-characters-per-page 1800
  "Characters, including whitespace, in one manuscript page."
  :type 'natnum)
(defcustom write-aid-characters-per-sheet 40000
  "Characters, including whitespace, in one author's sheet."
  :type 'natnum)
(defcustom write-aid-reading-speed 250
  "Reading speed in words per minute."
  :type 'natnum)
(defcustom write-aid-decimal-places 2
  "Number of decimal places for publishing units."
  :type 'natnum)
(defcustom write-aid-chapter-patterns
  '("^[ \t]*\\(?:chapter\\|глава\\)[ \t]+\\(?:[0-9]+\\|[ivxlcdm]+\\)\\(?:[ \t]*[.:][ \t]*.*\\|[ \t]*\\)$")
  "Regular expressions for complete chapter heading lines.
Patterns are tested case-insensitively against a single line at a time.
Only matches covering the entire line are accepted."
  :type '(repeat regexp))

;; Unicode White_Space, independent of major-mode syntax tables and of
;; whether Emacs classifies a non-breaking space as whitespace.
(defconst write-aid--horizontal-space
  "\t\v\f\r \u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000")
(defconst write-aid--whitespace (concat "\n" write-aid--horizontal-space))
(defconst write-aid--not-whitespace (concat "[^" write-aid--whitespace "]+"))
(defconst write-aid--not-whitespace-or-period
  (concat "[^." write-aid--whitespace "]+"))
(defconst write-aid--blank-line (concat "[" write-aid--horizontal-space "]*$"))
(defconst write-aid--dash-paragraph-start
  (concat "^[" write-aid--horizontal-space "]*—"))

(defsubst write-aid--word-base-p (char)
  "Return non-nil when CHAR is a Unicode letter or decimal digit."
  (and char
       (if (< char 128)
           (or (<= ?a char ?z) (<= ?A char ?Z) (<= ?0 char ?9))
         (memq (get-char-code-property char 'general-category)
               '(Lu Ll Lt Lm Lo Nl Nd)))))

(defun write-aid--map-words (function start end &optional count-only)
  "Call FUNCTION for each normalized word and its position in START to END.
When COUNT-ONLY is non-nil, call it with nil instead of the word string."
  (save-excursion
    (save-match-data
      (goto-char start)
      (let ((case-fold-search nil)
            (case-table (standard-case-table)))
        (while (re-search-forward "[[:alnum:]]" end t)
          (let ((position (1- (point))))
            (when (write-aid--word-base-p (char-before))
              (let (char)
                (while (and (< (point) end)
                            (or (write-aid--word-base-p (setq char (char-after)))
                                (and (>= char 128)
                                     (memq (get-char-code-property
                                            char 'general-category) '(Mn Mc Me)))
                                (and (memq char '(?' ?’ ?- ?\u2010 ?\u2011))
                                     (< (1+ (point)) end)
                                     (write-aid--word-base-p
                                      (char-after (1+ (point)))))))
                  (forward-char 1)))
              (save-match-data
                (funcall function
                         (unless count-only
                           (with-case-table case-table
                             (downcase (buffer-substring-no-properties
                                        position (point)))))
                         position)))))))))

(cl-defstruct (write-aid--paragraph (:constructor write-aid--paragraph-create))
  source start end length)

(cl-defstruct (write-aid--stats (:constructor write-aid--stats-create))
  (chars 0) (nonspace 0) (no-periods 0) (words 0) (word-chars 0)
  (lines 0) (paragraphs 0) (paragraph-chars 0) shortest longest
  (dialogue 0) (frequency (make-hash-table :test #'equal)))

(cl-defstruct (write-aid--chapter (:constructor write-aid--chapter-create))
  title source start end preamble stats)

(defun write-aid--divide (numerator denominator)
  "Divide NUMERATOR by DENOMINATOR as floats, or return zero."
  (if (> denominator 0) (/ (float numerator) denominator) 0.0))

(defun write-aid--percent (numerator denominator)
  "Return NUMERATOR over DENOMINATOR as a percentage."
  (* 100 (write-aid--divide numerator denominator)))

(defun write-aid--pages (characters)
  "Convert CHARACTERS to manuscript pages without rounding."
  (write-aid--divide characters write-aid-characters-per-page))

(defun write-aid--sheets (characters)
  "Convert CHARACTERS to author's sheets without rounding."
  (write-aid--divide characters write-aid-characters-per-sheet))

(defun write-aid--units (number)
  "Format publishing unit NUMBER using the configured precision."
  (format (format "%%.%df" (min 12 write-aid-decimal-places)) number))

(defun write-aid--duration (seconds &optional seconds-p)
  "Format SECONDS as a duration, including seconds when SECONDS-P."
  (let* ((total (max 0 (round seconds)))
         (hours (/ total 3600))
         (minutes (% (/ total 60) 60))
         (remainder (% total 60)))
    (cond (seconds-p
           (if (> hours 0)
               (format "%d h %02d min %02d s" hours minutes remainder)
             (format "%d min %02d s" minutes remainder)))
          ((> hours 0) (format "%d h %02d min" hours minutes))
          ((> minutes 0) (format "%d min" minutes))
          ((> total 0) "< 1 min")
          (t "0 min"))))

(defun write-aid--reading-time (words)
  "Format estimated reading time for WORDS tokens."
  (write-aid--duration
   (if (> words 0)
       (max 1 (* 60 (write-aid--divide words write-aid-reading-speed)))
     0)))

(defun write-aid--matching-length (regexp start end)
  "Count the characters covered by nonempty REGEXP matches in START to END."
  (save-excursion
    (goto-char start)
    (let ((total 0))
      (while (re-search-forward regexp end t)
        (cl-incf total (- (match-end 0) (match-beginning 0))))
      total)))

(defun write-aid--dialogue (start end)
  "Count non-whitespace characters in dialogue spans between START and END."
  (save-excursion
    (save-restriction
      (save-match-data
        (narrow-to-region start end)
        (let (spans merged)
          (dolist (regexp '("\"[^\"]*\"" "“[^”]*”" "«[^»]*»"))
            (goto-char start)
            (while (re-search-forward regexp nil t)
              (push (cons (match-beginning 0) (match-end 0)) spans)))
          (goto-char start)
          (while (re-search-forward write-aid--dash-paragraph-start nil t)
            ;; A dash at the beginning of a dialogue line can continue onto
            ;; subsequent nonblank lines, even in hard-wrapped plain text.
            (let ((beg (match-beginning 0)))
              (forward-line 1)
              (while (and (not (eobp)) (not (looking-at-p write-aid--blank-line)))
                (forward-line 1))
              (push (cons beg (point)) spans)))
          (dolist (span (sort spans (lambda (a b) (< (car a) (car b)))))
            (if (and merged (<= (car span) (cdar merged)))
                (setcdr (car merged) (max (cdar merged) (cdr span)))
              (push span merged)))
          (cl-loop for (beg . stop) in merged
                   sum (write-aid--matching-length
                        write-aid--not-whitespace beg stop)))))))

(defun write-aid--paragraph-record (stats source start end)
  "Record a paragraph in STATS for SOURCE from START up to END."
  (let* ((length (- end start))
         (paragraph (write-aid--paragraph-create
                     :source source :start start :end end :length length)))
    (cl-incf (write-aid--stats-paragraphs stats))
    (cl-incf (write-aid--stats-paragraph-chars stats) length)
    (when (or (null (write-aid--stats-shortest stats))
              (< length (write-aid--paragraph-length
                         (write-aid--stats-shortest stats))))
      (setf (write-aid--stats-shortest stats) paragraph))
    (when (or (null (write-aid--stats-longest stats))
              (> length (write-aid--paragraph-length
                         (write-aid--stats-longest stats))))
      (setf (write-aid--stats-longest stats) paragraph))))

(defun write-aid--scan (start end source)
  "Calculate statistics for START to END in the current buffer, named SOURCE.
SOURCE is a buffer or absolute file name used for navigation."
  (save-excursion
    (save-restriction
      (save-match-data
        (narrow-to-region start end)
        (let ((stats (write-aid--stats-create :chars (- end start)))
              paragraph-start paragraph-end)
          (setf (write-aid--stats-nonspace stats)
                (write-aid--matching-length write-aid--not-whitespace start end)
                (write-aid--stats-no-periods stats)
                (write-aid--matching-length
                 write-aid--not-whitespace-or-period start end)
                (write-aid--stats-dialogue stats)
                (write-aid--dialogue start end))
          (write-aid--map-words
           (lambda (word position)
             (cl-incf (write-aid--stats-words stats))
             (cl-incf (write-aid--stats-word-chars stats) (- (point) position))
             (cl-incf (gethash word (write-aid--stats-frequency stats) 0)))
           start end)
          (goto-char start)
          (while (< (point) end)
            (cl-incf (write-aid--stats-lines stats))
            (if (looking-at-p write-aid--blank-line)
                (when paragraph-start
                  (write-aid--paragraph-record
                   stats source paragraph-start paragraph-end)
                  (setq paragraph-start nil))
              (unless paragraph-start (setq paragraph-start (point)))
              (setq paragraph-end (line-end-position)))
            (forward-line 1))
          (when paragraph-start
            (write-aid--paragraph-record stats source paragraph-start paragraph-end))
          stats)))))

(defun write-aid--combine (statistics)
  "Merge STATISTICS across sources, without joining their paragraph spans."
  (let ((result (write-aid--stats-create)))
    (dolist (stats statistics result)
      (cl-incf (write-aid--stats-chars result) (write-aid--stats-chars stats))
      (cl-incf (write-aid--stats-nonspace result) (write-aid--stats-nonspace stats))
      (cl-incf (write-aid--stats-no-periods result) (write-aid--stats-no-periods stats))
      (cl-incf (write-aid--stats-words result) (write-aid--stats-words stats))
      (cl-incf (write-aid--stats-word-chars result) (write-aid--stats-word-chars stats))
      (cl-incf (write-aid--stats-lines result) (write-aid--stats-lines stats))
      (cl-incf (write-aid--stats-paragraphs result) (write-aid--stats-paragraphs stats))
      (cl-incf (write-aid--stats-paragraph-chars result)
               (write-aid--stats-paragraph-chars stats))
      (cl-incf (write-aid--stats-dialogue result) (write-aid--stats-dialogue stats))
      (let ((short (write-aid--stats-shortest stats))
            (long (write-aid--stats-longest stats))
            (best-short (write-aid--stats-shortest result))
            (best-long (write-aid--stats-longest result)))
        (when (and short (or (not best-short)
                             (< (write-aid--paragraph-length short)
                                (write-aid--paragraph-length best-short))))
          (setf (write-aid--stats-shortest result) short))
        (when (and long (or (not best-long)
                            (> (write-aid--paragraph-length long)
                               (write-aid--paragraph-length best-long))))
          (setf (write-aid--stats-longest result) long)))
      (maphash (lambda (word count)
                 (cl-incf (gethash word (write-aid--stats-frequency result) 0) count))
               (write-aid--stats-frequency stats)))))

(defun write-aid--chapters (source)
  "Return chapter spans in the entire accessible buffer for SOURCE."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t)
          (start (point-min))
          (end (point-max))
          headings chapters)
      (let ((patterns (mapcar (lambda (regexp) (concat "\\`\\(?:" regexp "\\)\\'"))
                              write-aid-chapter-patterns)))
        (with-case-table (standard-case-table)
          (while (< (point) end)
            (let ((line (buffer-substring-no-properties (point) (line-end-position))))
              (when (cl-some (lambda (pattern) (string-match-p pattern line)) patterns)
                (push (cons (point) (string-trim line)) headings)))
            (forward-line 1))))
      (setq headings (nreverse headings))
      (when (and headings (> (caar headings) start))
        (push (write-aid--chapter-create :title "Preamble" :source source
                                        :start start :end (caar headings)
                                        :preamble t)
              chapters))
      (while headings
        (let ((heading (pop headings)))
          (push (write-aid--chapter-create :title (cdr heading) :source source
                                          :start (car heading)
                                          :end (if headings (caar headings) end))
                chapters)))
      (or (nreverse chapters)
          (list (write-aid--chapter-create :title (file-name-nondirectory source)
                                          :source source :start start :end end))))))

(provide 'write-aid-core)
;;; write-aid-core.el ends here
