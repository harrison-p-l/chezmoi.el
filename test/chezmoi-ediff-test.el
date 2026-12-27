;;; chezmoi-ediff-test.el --- Tests for chezmoi Ediff integration -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi-ediff)

(defmacro chezmoi-ediff-test--with-repo (&rest body)
  "Run BODY in a temporary git repository bound to `dir'."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "chezmoi-ediff-" t)))
          (default-directory dir))
     (unwind-protect
         (progn
           (call-process "git" nil nil nil "init" "-q")
           ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer)
                    (string-prefix-p dir (buffer-file-name buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(defun chezmoi-ediff-test--commit (file contents)
  "Write CONTENTS to FILE and commit it."
  (with-temp-file file (insert contents))
  (call-process "git" nil nil nil "add" file)
  (call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                "commit" "-q" "-m" "c"))

(ert-deftest chezmoi-ediff-ancestor-reads-head ()
  "The ancestor is the committed file; uncommitted files have none."
  (chezmoi-ediff-test--with-repo
    (chezmoi-ediff-test--commit "dot_foo" "old\n")
    (with-temp-file "dot_foo" (insert "new\n"))
    (with-temp-file "dot_bar" (insert "bar\n"))
    (should (equal "old\n" (chezmoi-ediff--ancestor (expand-file-name "dot_foo"))))
    (should-not (chezmoi-ediff--ancestor (expand-file-name "dot_bar")))))

(ert-deftest chezmoi-ediff-merge-buffers-plain-file ()
  "A normal file merges its own buffer with a copy of the ancestor."
  (chezmoi-ediff-test--with-repo
    (chezmoi-ediff-test--commit "dot_foo" "old\n")
    (with-temp-file "dot_foo" (insert "new\n"))
    (with-temp-file "target" (insert "target\n"))
    (let ((buffers (chezmoi-ediff--merge-buffers
                    (expand-file-name "dot_foo")
                    (expand-file-name "target"))))
      (unwind-protect
          (progn
            (should (equal (expand-file-name "dot_foo")
                           (buffer-file-name (nth 0 buffers))))
            (should (equal (expand-file-name "target")
                           (buffer-file-name (nth 1 buffers))))
            (should (equal "old\n" (with-current-buffer (nth 2 buffers)
                                     (buffer-string)))))
        (kill-buffer (nth 2 buffers))))))

(ert-deftest chezmoi-ediff-merge-buffers-render-templates ()
  "A template's source and ancestor are both rendered."
  (chezmoi-ediff-test--with-repo
    (chezmoi-ediff-test--commit "dot_foo.tmpl" "old\n")
    (with-temp-file "dot_foo.tmpl" (insert "new\n"))
    (with-temp-file "target" (insert "target\n"))
    (cl-letf (((symbol-function 'chezmoi-template-execute) #'upcase))
      (let ((buffers (chezmoi-ediff--merge-buffers
                      (expand-file-name "dot_foo.tmpl")
                      (expand-file-name "target"))))
        (unwind-protect
            (progn
              (should (equal "NEW\n" (with-current-buffer (nth 0 buffers)
                                       (buffer-string))))
              (should-not (buffer-file-name (nth 0 buffers)))
              (should (equal "OLD\n" (with-current-buffer (nth 2 buffers)
                                       (buffer-string)))))
          (kill-buffer (nth 0 buffers))
          (kill-buffer (nth 2 buffers)))))))

(defun chezmoi-ediff-test--merge (source &optional ancestor)
  "Run `chezmoi-ediff-merge' on SOURCE with git ANCESTOR text.
Return the function called and its arguments."
  (let (call)
    (cl-letf (((symbol-function 'chezmoi-target-file-p) #'ignore)
              ((symbol-function 'chezmoi-target-file) (lambda (_) "/target"))
              ((symbol-function 'chezmoi-ediff--merge-buffers)
               (lambda (_ _) (list 'source 'target (when ancestor 'ancestor))))
              ((symbol-function 'ediff-merge-buffers-with-ancestor)
               (lambda (&rest args) (setq call (cons 'with-ancestor args))))
              ((symbol-function 'ediff-merge-buffers)
               (lambda (&rest args) (setq call (cons 'two-way args))))
              ((symbol-function 'message) #'ignore))
      (chezmoi-ediff-merge source))
    call))

(ert-deftest chezmoi-ediff-merge-saves-into-source ()
  "A normal file merges with its ancestor and saves into the source."
  (let ((call (chezmoi-ediff-test--merge "/src/dot_foo" t)))
    (should (equal '(with-ancestor source target ancestor)
                   (cl-subseq call 0 4)))
    (should (equal "/src/dot_foo" (nth 6 call)))))

(ert-deftest chezmoi-ediff-merge-template-is-not-saved ()
  "A rendered template merge is never saved over the template."
  (should-not (nth 6 (chezmoi-ediff-test--merge "/src/dot_foo.tmpl" t))))

(ert-deftest chezmoi-ediff-merge-without-ancestor ()
  "An uncommitted source falls back to a two-way merge."
  (let ((call (chezmoi-ediff-test--merge "/src/dot_foo")))
    (should (equal '(two-way source target) (cl-subseq call 0 3)))
    (should (equal "/src/dot_foo" (nth 5 call)))))

(ert-deftest chezmoi-ediff-merge-rejects-encrypted ()
  "Encrypted files are left to `chezmoi-ediff'."
  (should-error (chezmoi-ediff-test--merge "/src/encrypted_dot_foo.age" t)
                :type 'user-error))

(ert-deftest chezmoi-ediff-merge-kills-temporary-buffers ()
  "Quitting ediff kills the ancestor buffer."
  (let ((ancestor (generate-new-buffer "ancestor"))
        hooks)
    (cl-letf (((symbol-function 'chezmoi-target-file-p) #'ignore)
              ((symbol-function 'chezmoi-target-file) (lambda (_) "/target"))
              ((symbol-function 'chezmoi-ediff--merge-buffers)
               (lambda (_ _) (list 'source 'target ancestor)))
              ((symbol-function 'ediff-merge-buffers-with-ancestor)
               (lambda (_a _b _c startup &rest _) (setq hooks startup))))
      (chezmoi-ediff-merge "/src/dot_foo"))
    (with-temp-buffer
      (setq-local ediff-quit-hook nil)
      (mapc #'funcall hooks)
      (should ediff-autostore-merges)
      (run-hooks 'ediff-quit-hook))
    (should-not (buffer-live-p ancestor))))

(provide 'chezmoi-ediff-test)
;;; chezmoi-ediff-test.el ends here
