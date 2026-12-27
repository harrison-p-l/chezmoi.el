;;; chezmoi-ediff3-test.el --- Tests for ediff3 on chezmoi templates -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi-ediff)

(defun chezmoi-ediff3-test--ediff3 (source-name &optional use-ediff3)
  "Run `chezmoi-ediff' on a source file named SOURCE-NAME.
Bind `chezmoi-ediff-template-use-ediff3' to USE-EDIFF3.  Return a plist
of the `ediff-buffers3' arguments, whether two-way ediff ran, and the
rendered text."
  (let* ((dir (file-name-as-directory (make-temp-file "chezmoi-ediff-" t)))
         (source (expand-file-name source-name dir))
         (target (expand-file-name "target" dir))
         (chezmoi-ediff-template-use-ediff3 use-ediff3)
         ediff3-args two-way rendered)
    (with-temp-file source (insert "{{ .x }}\n"))
    (with-temp-file target (insert "x\n"))
    (unwind-protect
        (cl-letf (((symbol-function 'chezmoi-find) (lambda (_) source))
                  ((symbol-function 'chezmoi-template-execute) #'upcase)
                  ((symbol-function 'chezmoi-ediff--ediff-files)
                   (lambda (&rest _) (setq two-way t)))
                  ((symbol-function 'ediff-buffers3)
                   (lambda (&rest args)
                     (setq ediff3-args args)
                     (setq rendered (with-current-buffer (nth 0 args)
                                      (buffer-string))))))
          (with-temp-buffer
            (chezmoi-ediff target))
          (list :args ediff3-args :two-way two-way :rendered rendered
                :source source :target target))
      (advice-remove 'ediff-get-region-contents
                     #'chezmoi-ediff--ediff-get-region-contents)
      (dolist (buffer (buffer-list))
        (when (and (buffer-file-name buffer)
                   (string-prefix-p dir (buffer-file-name buffer)))
          (kill-buffer buffer)))
      (when-let ((args ediff3-args))
        (when (buffer-live-p (nth 0 args))
          (kill-buffer (nth 0 args))))
      (delete-directory dir t))))

(ert-deftest chezmoi-ediff-template-uses-ediff3 ()
  "Templates are compared rendered, target, source when opted in."
  (let* ((result (chezmoi-ediff3-test--ediff3 "dot_foo.tmpl" t))
         (args (plist-get result :args)))
    (should args)
    (should-not (plist-get result :two-way))
    (should (equal "{{ .X }}\n" (plist-get result :rendered)))
    (should-not (buffer-file-name (nth 0 args)))
    (should (equal (plist-get result :target) (buffer-file-name (nth 1 args))))
    (should (equal (plist-get result :source) (buffer-file-name (nth 2 args))))))

(ert-deftest chezmoi-ediff-template-ediff3-is-opt-in ()
  "Without the option, templates use the two-way ediff."
  (let ((result (chezmoi-ediff3-test--ediff3 "dot_foo.tmpl")))
    (should-not (plist-get result :args))
    (should (plist-get result :two-way))))

(ert-deftest chezmoi-ediff-ediff3-skips-encrypted ()
  "Encrypted templates keep the two-way ediff with its age handling."
  (let ((result (chezmoi-ediff3-test--ediff3 "encrypted_dot_foo.tmpl.age" t)))
    (should-not (plist-get result :args))
    (should (plist-get result :two-way))))

(ert-deftest chezmoi-ediff-ediff3-kills-rendered-buffer ()
  "Quitting the ediff3 session kills the rendered buffer."
  (let* ((source (make-temp-file "chezmoi-ediff-" nil ".tmpl" "{{ .x }}"))
         (target (make-temp-file "chezmoi-ediff-target-"))
         rendered hooks)
    (unwind-protect
        (cl-letf (((symbol-function 'chezmoi-template-execute) #'upcase)
                  ((symbol-function 'ediff-buffers3)
                   (lambda (a _b _c startup &rest _)
                     (setq rendered a hooks startup))))
          (chezmoi-ediff--ediff3-template source target)
          (with-temp-buffer
            (setq-local ediff-quit-hook nil)
            (mapc #'funcall hooks)
            (run-hooks 'ediff-quit-hook))
          (should-not (buffer-live-p rendered)))
      (dolist (file (list source target))
        (when-let ((buffer (get-file-buffer file)))
          (kill-buffer buffer))
        (delete-file file)))))

(provide 'chezmoi-ediff3-test)
;;; chezmoi-ediff3-test.el ends here
