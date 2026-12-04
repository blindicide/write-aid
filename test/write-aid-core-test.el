;;; write-aid-core-test.el --- Statistics and analysis tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(ert-deftest write-aid-test-empty-statistics ()
  (let ((stats (write-aid-test--scan "")))
    (dolist (measure '(write-aid--stats-chars write-aid--stats-nonspace
                       write-aid--stats-no-periods write-aid--stats-words
                       write-aid--stats-word-chars write-aid--stats-lines
                       write-aid--stats-paragraphs write-aid--stats-dialogue))
      (should (= (funcall measure stats) 0)))
    (should (zerop (hash-table-count (write-aid--stats-frequency stats))))
    (should-not (write-aid--stats-shortest stats))
    (should-not (write-aid--stats-longest stats))
    (should (equal (write-aid--reading-time 0) "0 min"))))

(ert-deftest write-aid-test-counts-whitespace-and-paragraphs ()
  (let ((stats (write-aid-test--scan "Hi.\t  X\nLong line.\n\t \u00a0\nZ…\n")))
    (should (= 26 (write-aid--stats-chars stats)))
    (should (= 15 (write-aid--stats-nonspace stats)))
    (should (= 13 (write-aid--stats-no-periods stats)))
    (should (= 5 (write-aid--stats-words stats)))
    (should (= 2.4 (write-aid--divide (write-aid--stats-word-chars stats) 5)))
    (should (= 4 (write-aid--stats-lines stats)))
    (should (= 2 (write-aid--stats-paragraphs stats)))
    (should (= 20 (write-aid--stats-paragraph-chars stats)))
    (should (= 2 (write-aid--paragraph-length (write-aid--stats-shortest stats))))
    (should (= 18 (write-aid--paragraph-length (write-aid--stats-longest stats))))))

(ert-deftest write-aid-test-tokenizer-unicode-and-joiners ()
  (with-temp-buffer
    (insert "Don't well-being hello, WORLD! Санкт-Петербург ГЛАВА 2026 — … - ' l’amour co‑op 世界 हिन्दी café")
    (let (words)
      (write-aid--map-words (lambda (word _position) (push word words)) (point-min) (point-max))
      (should (equal (nreverse words)
                     '("don't" "well-being" "hello" "world" "санкт-петербург" "глава"
                       "2026" "l’amour" "co‑op" "世界" "हिन्दी" "café"))))))

(ert-deftest write-aid-test-publishing-units-and-reading-speed ()
  (should (= 1.0 (write-aid--pages 1800)))
  (should (= 1.0 (write-aid--sheets 40000)))
  (should (= 0.000025 (write-aid--sheets 1)))
  (should (equal "0.01" (write-aid--units (write-aid--pages 10))))
  (let ((write-aid-characters-per-page 1000)
        (write-aid-characters-per-sheet 10000)
        (write-aid-reading-speed 300))
    (should (= 1.5 (write-aid--pages 1500)))
    (should (= 1.5 (write-aid--sheets 15000)))
    (should (equal "2 h 14 min" (write-aid--reading-time (* 134 300))))))

(ert-deftest write-aid-test-chapter-boundaries-and-reconciliation ()
  (with-temp-buffer
    (insert "Preamble\nChapter 1\nText\nCHAPTER II\nMore\nChapter 15: The Arrival\nГлава 1\nГЛАВА XII\nГлава 7. Прибытие\nChapter 8 is not a heading\n")
    (let ((chapters (write-aid--chapters "/tmp/a.txt")))
      (should (equal (mapcar #'write-aid--chapter-title chapters)
                     '("Preamble" "Chapter 1" "CHAPTER II" "Chapter 15: The Arrival"
                       "Глава 1" "ГЛАВА XII" "Глава 7. Прибытие")))
      (should (write-aid--chapter-preamble (car chapters)))
      (should (= (point-min) (write-aid--chapter-start (car chapters))))
      (cl-loop for (chapter next) on chapters do
               (should (= (write-aid--chapter-end chapter)
                          (if next (write-aid--chapter-start next) (point-max)))))
      (should (= (buffer-size)
                 (cl-loop for chapter in chapters sum
                          (write-aid--stats-chars
                           (write-aid--scan (write-aid--chapter-start chapter)
                                            (write-aid--chapter-end chapter) nil)))))
      (should (= 3 (write-aid--stats-words
                    (write-aid--scan (write-aid--chapter-start (cadr chapters))
                                     (write-aid--chapter-end (cadr chapters)) nil)))))))

(ert-deftest write-aid-test-unnamed-and-custom-chapters ()
  (with-temp-buffer
    (insert "Some prose.\nAct A\nText\n")
    (let ((chapters (write-aid--chapters "/tmp/plain.txt")))
      (should (equal (mapcar #'write-aid--chapter-title chapters) '("plain.txt")))
      (should (= (point-max) (write-aid--chapter-end (car chapters)))))
    (let ((write-aid-chapter-patterns '("act [a-z]")))
      (should (equal '("Preamble" "Act A")
                     (mapcar #'write-aid--chapter-title (write-aid--chapters "/tmp/plain.txt")))))))

(ert-deftest write-aid-test-frequency-filters-and-denominator ()
  (let ((stats (write-aid-test--scan "The the the APPLE apple яблоко ЯБЛОКО и и a pear")))
    (should (= 11 (write-aid--stats-words stats)))
    (should (= 6 (hash-table-count (write-aid--stats-frequency stats))))
    (should (equal '("the" 3) (seq-take (car (write-aid--frequency-rows stats)) 2)))
    (let ((write-aid-frequency-exclude-stopwords t)
          (write-aid-frequency-min-length 4)
          (write-aid-frequency-min-occurrences 2))
      (should (equal '("apple" "яблоко") (mapcar #'car (write-aid--frequency-rows stats t))))
      (should (= (/ 200.0 11) (caddar (write-aid--frequency-rows stats))))
      (let ((write-aid-frequency-limit 1))
        (should (= 1 (length (write-aid--frequency-rows stats))))))))

(ert-deftest write-aid-test-repetition-windows-and-navigation-offset ()
  (with-temp-buffer
    (insert "echo and ECHO or echo and echo filler filler echo. with with with")
    (let ((write-aid-repetition-window 5))
      (let ((hits (write-aid--repetitions (point-min) (point-max) (current-buffer) "Test")))
        (should (= 1 (length hits)))
        (should (equal "echo" (write-aid--repetition-word (car hits))))
        (should (= 4 (write-aid--repetition-count (car hits))))
        (should (= 1 (write-aid--repetition-start (car hits)))))
      (let ((write-aid-repetition-exclude-stopwords nil))
        (should (equal '("echo" "with")
                       (mapcar #'write-aid--repetition-word
                               (write-aid--repetitions (point-min) (point-max) nil "Test"))))))
    (let ((write-aid-repetition-window 4))
      (should-not (write-aid--repetitions (point-min) (point-max) nil "Test")))))

(ert-deftest write-aid-test-dialogue-forms-overlap-and-boundaries ()
  (let* ((stats (write-aid-test--scan
                 "Narration. \"Hi.\" “Bye!” «Да!»\n— \"Go!\" she said,\ncontinuing.\n\u00a0\nNot — dialogue. “Unclosed"))
         ;; Quote delimiters, dialogue dashes and punctuation are counted too.
         (dialogue (+ 5 6 5 1 5 3 5 11)))
    (should (= dialogue (write-aid--stats-dialogue stats)))
    (should (< dialogue (write-aid--stats-nonspace stats))))
  (should (= 0 (write-aid--stats-dialogue (write-aid-test--scan "No quotes — just a dash.")))))

(provide 'write-aid-core-test)
