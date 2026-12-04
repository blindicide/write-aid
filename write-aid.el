;;; write-aid.el --- Offline writing assistance for manuscripts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: text, wp

;;; Commentary:
;; M-x write-aid-manuscript-manager is the entry point for manuscripts;
;; M-x write-aid-buffer-statistics also works without a manuscript.

;;; Code:

(require 'write-aid-ui)

(defun write-aid--set-indicator-option (symbol value)
  "Set SYMBOL to VALUE and reconcile the manuscript indicator timer."
  (set-default symbol value)
  (when (fboundp 'write-aid--configure-indicator) (write-aid--configure-indicator)))

(defcustom write-aid-mode-line-visible t
  "Whether `write-aid-mode' displays an indicator in the mode line."
  :type 'boolean :group 'write-aid :set #'write-aid--set-indicator-option)
(defcustom write-aid-mode-line-scope 'buffer
  "Scope of mode-line estimates."
  :type '(choice (const :tag "Current buffer" buffer)
                 (const :tag "Active manuscript" manuscript))
  :group 'write-aid :set #'write-aid--set-indicator-option)
(defcustom write-aid-statistics-refresh-delay 1.0
  "Idle seconds before refreshing the manuscript character indicator."
  :type 'number :group 'write-aid :set #'write-aid--set-indicator-option)
(defcustom write-aid-enable-keybindings nil
  "Whether to use C-c w in `write-aid-mode' when that prefix is unbound."
  :type 'boolean :group 'write-aid)

(defvar-keymap write-aid-command-map
  "d" #'write-aid-dashboard
  "b" #'write-aid-buffer-statistics
  "m" #'write-aid-manuscript-manager
  "c" #'write-aid-chapter-index
  "f" #'write-aid-word-frequency
  "r" #'write-aid-repetitions
  "s" #'write-aid-session
  "h" #'write-aid-session-history
  "p" #'write-aid-set-goal
  "n" #'write-aid-create-snapshot)

(defvar write-aid-mode)

(defun write-aid--prefix-filter (map)
  "Use MAP only when its prefix is enabled and currently unclaimed."
  (when (and write-aid-enable-keybindings
             (let ((write-aid-mode nil))
               (not (key-binding (kbd "C-c w")))))
    map))

(defvar-keymap write-aid-mode-map
  "C-c w" `(menu-item "" ,write-aid-command-map :filter write-aid--prefix-filter))

(defvar write-aid--indicator-buffers nil)
(defvar write-aid--indicator-timer nil)
(defvar write-aid--indicator-delay nil)
(defvar write-aid--indicator-count nil)

(defun write-aid--update-indicator ()
  "Refresh only the active manuscript's character counts outside redisplay."
  (setq write-aid--indicator-count
        (condition-case nil
            (when-let ((record (write-aid--manuscript nil t)))
              (write-aid--count-files (write-aid--files record) 'chars))
          (error 'unavailable)))
  (force-mode-line-update t))

(defun write-aid--reset-indicator ()
  "Invalidate the cached manuscript-mode-line count."
  (setq write-aid--indicator-count nil)
  (force-mode-line-update t))

(defun write-aid--configure-indicator ()
  "Manage the shared idle timer for buffers with manuscript indicators."
  (setq write-aid--indicator-buffers
        (cl-remove-if-not #'buffer-live-p write-aid--indicator-buffers))
  (let* ((enabled (and write-aid--indicator-buffers write-aid-mode-line-visible
                       (eq write-aid-mode-line-scope 'manuscript)))
         (delay (and enabled (max 0.1 write-aid-statistics-refresh-delay))))
    (unless (equal delay write-aid--indicator-delay)
      (when (timerp write-aid--indicator-timer)
        (cancel-timer write-aid--indicator-timer))
      (setq write-aid--indicator-delay delay
            write-aid--indicator-timer (when delay
                                         (run-with-idle-timer delay t #'write-aid--update-indicator)))
      (if delay
          (add-hook 'write-aid--manuscripts-changed-hook #'write-aid--reset-indicator)
        (remove-hook 'write-aid--manuscripts-changed-hook #'write-aid--reset-indicator))
      (write-aid--reset-indicator)))
  (force-mode-line-update t))

(defun write-aid--mode-line-text ()
  "Return a publishing estimate without scanning subtext or visiting files."
  (when write-aid-mode-line-visible
    (let ((count (if (eq write-aid-mode-line-scope 'manuscript)
                     write-aid--indicator-count
                   (list (buffer-size)))))
      (cond ((eq count 'unavailable) " WA !")
            ((not count) " WA …")
            (t (format " WA %sp | %s a.s.%s"
                       (write-aid--units (write-aid--pages (car count)))
                       (write-aid--units (write-aid--sheets (car count)))
                       (if (cdr count) " !" "")))))))

(defun write-aid--disable-indicator ()
  "Unregister this buffer from manuscript indicator updates."
  (remove-hook 'kill-buffer-hook #'write-aid--disable-indicator t)
  (remove-hook 'change-major-mode-hook #'write-aid--disable-indicator t)
  (setq write-aid--indicator-buffers (delq (current-buffer) write-aid--indicator-buffers))
  (write-aid--configure-indicator))

;;;###autoload
(define-minor-mode write-aid-mode
  "Show publishing estimates and optionally enable the WRITE-AID command prefix."
  :group 'write-aid
  :lighter (:eval (write-aid--mode-line-text))
  :keymap write-aid-mode-map
  (if write-aid-mode
      (progn
        (cl-pushnew (current-buffer) write-aid--indicator-buffers)
        (add-hook 'kill-buffer-hook #'write-aid--disable-indicator nil t)
        (add-hook 'change-major-mode-hook #'write-aid--disable-indicator nil t)
        (write-aid--configure-indicator))
    (write-aid--disable-indicator)))

(defun write-aid--global-turn-on ()
  "Enable local mode in text modes and file-visiting Fundamental buffers."
  (when (or (derived-mode-p 'text-mode)
            (and (eq major-mode 'fundamental-mode) buffer-file-name
                 (not (file-remote-p buffer-file-name))))
    (write-aid-mode 1)))

;;;###autoload
(define-globalized-minor-mode global-write-aid-mode write-aid-mode write-aid--global-turn-on
  :group 'write-aid)

(provide 'write-aid)
;;; write-aid.el ends here
