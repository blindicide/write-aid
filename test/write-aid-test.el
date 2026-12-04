;;; write-aid-test.el --- Run the WRITE-AID ERT suite -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'write-aid)

(defmacro write-aid-test--with-files (&rest body)
  "Run BODY with a temporary source and metadata directory, then clean up."
  (declare (indent 0) (debug t))
  `(let* ((default-directory (file-name-as-directory (make-temp-file "write-aid-test-" t)))
          (directory default-directory)
          (write-aid-data-directory (expand-file-name "data" directory))
          (write-aid--current-session nil)
          (write-aid--disk-count-cache (make-hash-table :test #'equal))
          (original-buffers (buffer-list))
          (enable-local-variables nil)
          (enable-local-eval nil))
     (unwind-protect (save-window-excursion ,@body)
       (write-aid--session-cleanup)
       (dolist (buffer (buffer-list))
         (unless (memq buffer original-buffers)
           (with-current-buffer buffer
             (when (or (and buffer-file-name (string-prefix-p directory buffer-file-name))
                       (derived-mode-p 'write-aid-view-mode))
               (set-buffer-modified-p nil)
               (kill-buffer buffer)))))
       (delete-directory directory t))))

(defun write-aid-test--file (path contents &optional coding)
  "Write fixture CONTENTS to PATH with CODING and return its absolute path."
  (let ((file (expand-file-name path))
        (coding-system-for-write (or coding 'utf-8-unix)))
    (make-directory (file-name-directory file) t)
    (write-region contents nil file nil 'silent)
    file))

(defun write-aid-test--read (file)
  "Return FILE's text for fixture assertions."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun write-aid-test--scan (text)
  "Scan TEXT in an isolated temporary buffer."
  (with-temp-buffer
    (insert text)
    (write-aid--scan (point-min) (point-max) (current-buffer))))

(require 'write-aid-core-test)
(require 'write-aid-manuscript-test)
(require 'write-aid-sessions-test)
(require 'write-aid-ui-test)

(provide 'write-aid-test)
