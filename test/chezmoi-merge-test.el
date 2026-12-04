;;; chezmoi-merge-test.el --- Tests for chezmoi merge commands -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi)

(ert-deftest chezmoi-merge-starts-merge-process ()
  "Merge commands shell out to chezmoi and track their processes."
  (let ((chezmoi--merge-procs nil)
        (commands nil))
    (cl-letf (((symbol-function 'start-process-shell-command)
               (lambda (_name _buffer command)
                 (push command commands)
                 'fake-process)))
      (chezmoi-merge "/etc/passwd")
      (chezmoi-merge-all))
    (should (equal '("chezmoi merge-all" "chezmoi merge /etc/passwd")
                   commands))
    (should (equal '(fake-process fake-process) chezmoi--merge-procs))))

(ert-deftest chezmoi-merge-ignores-missing-files ()
  "Nothing is started for a file that does not exist."
  (let ((chezmoi--merge-procs nil)
        (called nil))
    (cl-letf (((symbol-function 'start-process-shell-command)
               (lambda (&rest _) (push t called))))
      (chezmoi-merge "/no/such/file"))
    (should-not called)
    (should-not chezmoi--merge-procs)))

(ert-deftest chezmoi-merge-quit-kills-processes ()
  "Quitting kills every tracked process and clears the list."
  (let ((chezmoi--merge-procs '(p1 p2))
        (killed nil))
    (cl-letf (((symbol-function 'kill-process)
               (lambda (process) (push process killed))))
      (chezmoi-merge-quit))
    (should (equal '(p2 p1) killed))
    (should-not chezmoi--merge-procs)))

(provide 'chezmoi-merge-test)
;;; chezmoi-merge-test.el ends here
