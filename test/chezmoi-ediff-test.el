;;; chezmoi-ediff-test.el --- Tests for chezmoi Ediff integration -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi-ediff)

(ert-deftest chezmoi-ediff-template-uses-ediff3 ()
  "Templates can be rendered through `ediff3' when opted in."
  (let* ((chezmoi-ediff-template-use-ediff3 t)
         (orig-make-temp-file (symbol-function 'make-temp-file))
         (source (funcall orig-make-temp-file "chezmoi-template-"))
         (calls nil)
         (temp nil))
    (with-temp-file source (insert "{{ .x }}"))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'chezmoi-find) (lambda (_) source))
                    ((symbol-function 'chezmoi--template-file-p) (lambda (_) t))
                    ((symbol-function 'chezmoi-template-execute) (lambda (_) "rendered"))
                    ((symbol-function 'make-temp-file)
                     (lambda (_)
                       (setq temp (funcall orig-make-temp-file "chezmoi-ediff3-"))))
                    ((symbol-function 'ediff3)
                     (lambda (&rest args) (setq calls args))))
            (chezmoi-ediff "/target"))
          (should (equal (nth 1 calls) "/target"))
          (should (equal (nth 2 calls) source))
          (with-temp-buffer
            (insert-file-contents temp)
            (should (equal (buffer-string) "rendered"))))
      (delete-file source)
      (when temp (delete-file temp)))))

(provide 'chezmoi-ediff-test)
;;; chezmoi-ediff-test.el ends here
