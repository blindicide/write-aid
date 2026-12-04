;;; write-aid-ui-test.el --- Interactive WRITE-AID tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(ert-deftest write-aid-test-buffer-and-region-statistics-need-no-manuscript ()
  (write-aid-test--with-files
    (with-temp-buffer
      (insert "outside hello world outside")
      (let ((source (current-buffer)))
        (write-aid-buffer-statistics)
        (with-current-buffer "*WRITE-AID Statistics*"
          (should buffer-read-only)
          (should (string-match-p "^Words: +4$" (buffer-string))))
        (with-current-buffer source
          (write-aid-region-statistics 9 20))
        (with-current-buffer "*WRITE-AID Statistics*"
          (should (string-match-p "^Words: +2$" (buffer-string)))
          (should (string-match-p "^Unique words: +2$" (buffer-string)))
          (should (eq #'write-aid-refresh-view (key-binding (kbd "g"))))
          (should (eq #'quit-window (key-binding (kbd "q")))))
        (with-current-buffer source
          (should (equal "outside hello world outside" (buffer-string))))))))

(ert-deftest write-aid-test-dashboard-refresh-and-source-navigation ()
  (write-aid-test--with-files
    (let ((file (write-aid-test--file "a.txt" "Preface\n\nChapter 1\nThe story starts.\n")))
      (write-aid-create-manuscript "Example" file)
      (let ((dashboard (write-aid-dashboard)))
        (with-current-buffer dashboard
          (should (string-match-p "WRITE-AID™ 0\\.1\\.0" (buffer-string)))
          (should (string-match-p "Chapters: 1" (buffer-string)))
          (goto-char (point-min))
          (search-forward "[Chapters]")
          (button-activate (button-at (- (point) 2))))
        (with-current-buffer "*WRITE-AID Chapters*"
          (goto-char (point-min)) (search-forward "Chapter 1")
          (button-activate (button-at (1- (point)))))
        (with-current-buffer (get-file-buffer file)
          (should (= 10 (point)))
          (with-selected-window (split-window-below)
            (set-window-buffer (selected-window) (current-buffer))
            (goto-char (point-max)) (insert "Added words.\n")))
        (with-current-buffer dashboard
          (write-aid-refresh-view)
          (should (string-match-p "^Words: +8$" (buffer-string)))
          (goto-char (point-min)) (search-forward "Shortest: ")
          (button-activate (button-at (point))))
        (should (= 1 (with-current-buffer (get-file-buffer file) (point))))
        (should (equal "Preface\n\nChapter 1\nThe story starts.\n" (write-aid-test--read file)))))))

(ert-deftest write-aid-test-mode-line-and-optional-prefix-are-nonintrusive ()
  (with-temp-buffer
    (let ((write-aid-enable-keybindings nil)
          (write-aid-mode-line-visible t)
          (write-aid-mode-line-scope 'buffer)
          (write-aid--indicator-buffers nil))
      (text-mode)
      (insert (make-string 1800 ?x))
      (let ((original (key-binding (kbd "C-c w d"))))
        (write-aid-mode 1)
        (should (equal " WA 1.00p | 0.04 a.s." (write-aid--mode-line-text)))
        (should (eq original (key-binding (kbd "C-c w d"))))
        (setq write-aid-enable-keybindings t)
        (should (eq #'write-aid-dashboard (key-binding (kbd "C-c w d"))))
        (let ((map (make-sparse-keymap)))
          (use-local-map map)
          (keymap-set map "C-c w d" #'ignore)
          (should (eq #'ignore (key-binding (kbd "C-c w d"))))
          (write-aid-mode -1)
          (should (eq #'ignore (key-binding (kbd "C-c w d"))))
          (should-not write-aid--indicator-buffers))))))

(ert-deftest write-aid-test-manuscript-indicator-timer-cleans-up ()
  (write-aid-test--with-files
    (let ((write-aid-mode-line-visible t)
          (write-aid-mode-line-scope 'manuscript)
          (write-aid--indicator-buffers nil)
          (write-aid--indicator-timer nil)
          (write-aid--indicator-delay nil)
          (write-aid--indicator-count nil)
          (buffer (generate-new-buffer " *write-aid-indicator-test*")))
      (unwind-protect
          (progn
            (write-aid-create-manuscript "Book" (write-aid-test--file "a.txt" (make-string 1800 ?a)))
            (with-current-buffer buffer (write-aid-mode 1))
            (should (timerp write-aid--indicator-timer))
            (write-aid--update-indicator)
            (should (equal " WA 1.00p | 0.04 a.s." (write-aid--mode-line-text)))
            (cl-letf (((symbol-function 'write-aid--count-files)
                       (lambda (&rest _) (ert-fail "Editing must not synchronously count manuscript files"))))
              (with-current-buffer buffer
                (dotimes (_ 10) (insert "a") (write-aid--mode-line-text))))
            (kill-buffer buffer)
            (should-not write-aid--indicator-timer)
            (should-not (memq #'write-aid--reset-indicator write-aid--manuscripts-changed-hook)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest write-aid-test-global-mode-toggles-in-text-buffers ()
  (let ((buffer (generate-new-buffer " *write-aid-global-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (text-mode)
          (global-write-aid-mode 1)
          (should write-aid-mode)
          (global-write-aid-mode -1)
          (should-not write-aid-mode))
      (global-write-aid-mode -1)
      (kill-buffer buffer))))

(provide 'write-aid-ui-test)
