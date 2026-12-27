;;; chezmoi-status-test.el --- Tests for chezmoi status buffer -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi)

(ert-deftest chezmoi-command-line-disables-pager ()
  "Noninteractive commands never invoke a pager."
  (let ((chezmoi-command "chezmoi"))
    (should (equal (chezmoi--command-line "status")
                   "chezmoi --color=false --no-pager status"))))

(ert-deftest chezmoi-status-shows-status-output ()
  "The status buffer contains the output of chezmoi status."
  (let ((chezmoi-command-runner
         (lambda (_command)
           (make-chezmoi--command-result :status 0 :output " M dot_foo\n"))))
    (cl-letf (((symbol-function 'switch-to-buffer) (lambda (_) nil)))
      (chezmoi-status t))
    (with-current-buffer "*chezmoi-status*"
      (should (equal (buffer-string) " M dot_foo\n"))
      (should buffer-read-only)
      (should (derived-mode-p 'special-mode)))))

(ert-deftest chezmoi-status-revert-refreshes ()
  "Reverting the status buffer runs chezmoi status again."
  (let* ((output " M dot_foo\n")
         (chezmoi-command-runner
          (lambda (_command)
            (make-chezmoi--command-result :status 0 :output output))))
    (chezmoi-status t)
    (setq output "MM dot_bar\n")
    (with-current-buffer "*chezmoi-status*"
      (revert-buffer)
      (should (equal (buffer-string) "MM dot_bar\n")))))

(provide 'chezmoi-status-test)
;;; chezmoi-status-test.el ends here
