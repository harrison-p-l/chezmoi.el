;;; chezmoi-overwrite-test.el --- Tests for chezmoi-mode overwrite option -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi)

(defun chezmoi-overwrite-test--run-mode (overwrite changed)
  "Enable and disable `chezmoi-mode' with OVERWRITE and CHANGED settings.
Return non-nil if `chezmoi--write-after-save' was attached to `after-save-hook'."
  (with-temp-buffer
    (setq-local after-save-hook nil)
    (let ((chezmoi-mode-overwrite-destination overwrite)
          (chezmoi-mode nil)
          (chezmoi-mode-hook nil))
      (cl-letf (((symbol-function 'chezmoi-changed-p) (lambda (_) changed))
                ((symbol-function 'chezmoi-template-buffer-display)
                 (lambda (&rest _) nil))
                ((symbol-function 'font-lock-add-keywords) (lambda (&rest _) nil))
                ((symbol-function 'font-lock-remove-keywords) (lambda (&rest _) nil))
                ((symbol-function 'font-lock-ensure) (lambda (&rest _) nil)))
        (chezmoi-mode 1)
        (prog1 (and (local-variable-p 'after-save-hook)
                    (memq #'chezmoi--write-after-save after-save-hook))
          (chezmoi-mode -1))))))

(ert-deftest chezmoi-mode-overwrite-forces-sync ()
  "The option syncs the target even when it changed outside Emacs."
  (should (chezmoi-overwrite-test--run-mode t t)))

(ert-deftest chezmoi-mode-overwrite-default-is-safe ()
  "Without the option, a changed target is not overwritten on save."
  (should-not (chezmoi-overwrite-test--run-mode nil t)))

(ert-deftest chezmoi-mode-overwrite-still-syncs-in-sync ()
  "Unchanged targets are synced with or without the option."
  (should (chezmoi-overwrite-test--run-mode nil nil)))

(defun chezmoi-overwrite-test--write-args (overwrite)
  "Return the arguments the save hook passes to `chezmoi-write' with OVERWRITE."
  (let ((chezmoi-mode-overwrite-destination overwrite)
        (args nil))
    (cl-letf (((symbol-function 'chezmoi-write)
               (lambda (&rest a) (setq args a))))
      (with-temp-buffer
        (setq buffer-file-name "/src/dot_foo")
        (chezmoi--write-after-save)
        (setq buffer-file-name nil)))
    args))

(ert-deftest chezmoi-mode-overwrite-forces-apply ()
  "With the option, saving passes force to `chezmoi-write'."
  (should (equal '("/src/dot_foo" t) (chezmoi-overwrite-test--write-args t))))

(ert-deftest chezmoi-mode-save-does-not-force-by-default ()
  "Without the option, saving does not force the write."
  (should (equal '("/src/dot_foo" nil) (chezmoi-overwrite-test--write-args nil))))

(provide 'chezmoi-overwrite-test)
;;; chezmoi-overwrite-test.el ends here
