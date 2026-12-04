;;; chezmoi-dired.el --- Dired integration for chezmoi -*- lexical-binding: t -*-

;; Author: Harrison Pielke-Lombardo
;; Assisted-by: Claude Code
;; Maintainer: Harrison Pielke-Lombardo
;; Version: 1.2.0
;; Homepage: http://www.github.com/tuh8888/chezmoi.el
;; Keywords: vc


;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.


;;; Commentary:

;; Provides `dired' integration for `chezmoi'.

;;; Code:

(require 'dired)
(require 'chezmoi)

(defun chezmoi-dired--report-failures (command failures)
  "Report FAILURES from chezmoi COMMAND in a dedicated buffer."
  (let ((b (get-buffer-create (format "*chezmoi-dired-%s*" command))))
    (with-current-buffer b
      (erase-buffer)
      (dolist (failure (nreverse failures))
        (insert (format "%s:\n%s\n" (car failure) (cdr failure)))))
    (display-buffer b)
    (message "chezmoi %s failed for %d file(s); see %s"
             command (length failures) (buffer-name b))))

(defun chezmoi-dired--modify-marked (command &optional encrypt)
  "Run chezmoi COMMAND on files marked in Dired.
With ENCRYPT, pass `--encrypt' to chezmoi."
  (let ((failures nil))
    (dolist (file (dired-get-marked-files))
      (let ((result (chezmoi--run-command
                     (chezmoi--command-line
                      (concat command " "
                              (if encrypt "--encrypt " "")
                              (shell-quote-argument file))))))
        (unless (eql 0 (chezmoi--command-result-status result))
          (push (cons file (string-trim
                            (chezmoi--command-result-output result)))
                failures))))
    (when failures
      (chezmoi-dired--report-failures command failures))))

;;;###autoload
(defun chezmoi-dired-add-marked-files (&optional encrypt)
  "Add files marked in Dired to source state.
With a prefix argument ENCRYPT, pass `--encrypt' to chezmoi."
  (interactive "P")
  (chezmoi-dired--modify-marked "add" encrypt))

;;;###autoload
(defun chezmoi-dired-re-add-marked-files ()
  "Re-add files marked in Dired to source state."
  (interactive)
  (chezmoi-dired--modify-marked "re-add"))

;;;###autoload
(defun chezmoi-dired-forget-marked-files ()
  "Remove files marked in Dired from source state."
  (interactive)
  (let ((files (dired-get-marked-files)))
    (when (dired-mark-pop-up nil 'forget files #'yes-or-no-p
                             (format "Forget %d file(s) from source state? " (length files)))
      (dolist (file files)
        (shell-command (concat chezmoi-command " forget --force " (shell-quote-argument file)))))))

(provide 'chezmoi-dired)
;;; chezmoi-dired.el ends here
