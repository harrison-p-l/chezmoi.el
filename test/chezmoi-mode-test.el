;;; chezmoi-mode-test.el --- Tests for chezmoi-mode activation -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi)

(ert-deftest chezmoi-mode-from-path-enables-mode-in-source ()
  "Opening a source file enables `chezmoi-mode'."
  (let ((chezmoi--source-dir "/home/user/.local/share/chezmoi/")
        (called nil)
        (buffer-file-name "/home/user/.local/share/chezmoi/dot_foo"))
    (cl-letf (((symbol-function 'file-in-directory-p)
               (lambda (file dir) (string-prefix-p dir file)))
              ((symbol-function 'chezmoi-mode)
               (lambda (&optional _arg) (setq called t))))
      (chezmoi--mode-from-path))
    (should (eq called t))))

(ert-deftest chezmoi-mode-from-path-ignores-other-files ()
  "Files outside the source directory do not enable `chezmoi-mode'."
  (let ((chezmoi--source-dir "/home/user/.local/share/chezmoi/")
        (called nil)
        (buffer-file-name "/tmp/foo"))
    (cl-letf (((symbol-function 'file-in-directory-p)
               (lambda (file dir) (string-prefix-p dir file)))
              ((symbol-function 'chezmoi-mode)
               (lambda (&optional _arg) (setq called t))))
      (chezmoi--mode-from-path))
    (should-not called)))

(provide 'chezmoi-mode-test)
;;; chezmoi-mode-test.el ends here
