;;; chezmoi-template-test.el --- Tests for chezmoi template display -*- lexical-binding: t -*-

(require 'ert)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi-template)

(ert-deftest chezmoi-template-execute-runs-locally-from-remote-buffer ()
  "Templates are executed with a local `default-directory' in TRAMP buffers."
  (let* ((seen-directory nil)
         (chezmoi-command-runner
          (lambda (_command)
            (setq seen-directory default-directory)
            (make-chezmoi--command-result :status 0 :output "value")))
         (default-directory "/ssh:example.com:/home/user/"))
    (should (equal "value" (chezmoi-template-execute "{{ .chezmoi.os }}")))
    (should-not (file-remote-p seen-directory))))

(defmacro chezmoi-template-test--with-buffer (text &rest body)
  "Run BODY in a buffer holding TEXT with templates displayed.
Each template's value is its text upcased.  `calls' counts executions."
  (declare (indent 1))
  `(let* ((calls 0)
          (chezmoi-command-runner
           (lambda (command)
             (setq calls (1+ calls))
             (let ((file (car (last (split-string-shell-command command)))))
               (make-chezmoi--command-result
                :status 0
                :output (upcase (with-temp-buffer
                                  (insert-file-contents file)
                                  (buffer-string))))))))
     (with-temp-buffer
       (insert ,text)
       (setq-local chezmoi-template-display-p t)
       (chezmoi-template-buffer-display t)
       ,@body)))

(defun chezmoi-template-test--display-at (pos)
  "Return the template value displayed at POS, or nil."
  (get-text-property pos 'display))

(ert-deftest chezmoi-template-reveal-shows-text-under-point ()
  "The template under point shows its text, and its value after point leaves."
  (chezmoi-template-test--with-buffer "a {{ .x }} b"
    (should (equal "{{ .X }}" (chezmoi-template-test--display-at 3)))
    (goto-char 5)
    (chezmoi-template--post-command)
    (should-not (chezmoi-template-test--display-at 3))
    (goto-char (point-max))
    (chezmoi-template--post-command)
    (should (equal "{{ .X }}" (chezmoi-template-test--display-at 3)))))

(ert-deftest chezmoi-template-reveal-off-keeps-value ()
  "With reveal off, point on a template leaves its value shown."
  (chezmoi-template-test--with-buffer "a {{ .x }} b"
    (let ((chezmoi-template-reveal-at-point nil))
      (goto-char 3)
      (chezmoi-template--post-command)
      (should (equal "{{ .X }}" (chezmoi-template-test--display-at 3))))))

(ert-deftest chezmoi-template-edit-redisplays-only-changed-template ()
  "Editing a template runs chezmoi for it alone, once point leaves it."
  (chezmoi-template-test--with-buffer "{{ .a }}\n{{ .b }}\n"
    (goto-char 5)
    (chezmoi-template--post-command)
    (setq calls 0)
    (insert "c")
    (chezmoi-template--post-command)
    (should-not (chezmoi-template-test--display-at 1))
    (should (= 0 calls))
    (goto-char (point-max))
    (chezmoi-template--post-command)
    (should (equal "{{ .CA }}" (chezmoi-template-test--display-at 1)))
    (should (equal "{{ .B }}" (chezmoi-template-test--display-at 11)))
    (should (= 1 calls))))

(ert-deftest chezmoi-template-inserted-template-is-displayed ()
  "A template inserted away from point shows its value."
  (chezmoi-template-test--with-buffer "x\n"
    (goto-char (point-max))
    (save-excursion (goto-char 1) (insert "{{ .new }} "))
    (chezmoi-template--post-command)
    (should (equal "{{ .NEW }}" (chezmoi-template-test--display-at 1)))))

(ert-deftest chezmoi-template-display-keeps-buffer-unmodified ()
  "Displaying and revealing templates does not mark the buffer modified."
  (chezmoi-template-test--with-buffer "a {{ .x }} b"
    (set-buffer-modified-p nil)
    (goto-char 4)
    (chezmoi-template--post-command)
    (goto-char 1)
    (chezmoi-template--post-command)
    (should-not (buffer-modified-p))))

;;; chezmoi-template-test.el ends here
