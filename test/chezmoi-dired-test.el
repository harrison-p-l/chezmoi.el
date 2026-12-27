;;; chezmoi-dired-test.el --- Tests for chezmoi Dired integration -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi-dired)

(ert-deftest chezmoi-dired-add-reports-failures ()
  "Failed adds are collected into a buffer and reported."
  (let ((chezmoi-command-runner
         (lambda (command)
           (if (string-match-p "bad" command)
               (make-chezmoi--command-result
                :status 1 :output "chezmoi: bad: no such file\n")
             (make-chezmoi--command-result :status 0 :output ""))))
        (messages nil))
    (cl-letf (((symbol-function 'dired-get-marked-files)
               (lambda () '("/tmp/good" "/tmp/bad")))
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (chezmoi-dired-add-marked-files))
    (should (string-match-p "failed for 1 file" (car messages)))
    (with-current-buffer "*chezmoi-dired-add*"
      (should (equal "/tmp/bad:\nchezmoi: bad: no such file\n"
                     (buffer-string))))))

(ert-deftest chezmoi-dired-add-is-quiet-on-success ()
  "Successful adds do not report anything."
  (let ((chezmoi-command-runner
         (lambda (_command)
           (make-chezmoi--command-result :status 0 :output "")))
        (messages nil))
    (cl-letf (((symbol-function 'dired-get-marked-files)
               (lambda () '("/tmp/good")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (chezmoi-dired-add-marked-files))
    (should-not messages)))

(defvar chezmoi-dired-test--commands nil
  "Commands captured by the Dired tests.")

(ert-deftest chezmoi-dired-add-passes-encrypt ()
  "A prefix argument adds `--encrypt' to chezmoi add."
  (setq chezmoi-dired-test--commands nil)
  (let ((chezmoi-command-runner
         (lambda (command)
           (push command chezmoi-dired-test--commands)
           (make-chezmoi--command-result :status 0 :output ""))))
    (cl-letf (((symbol-function 'dired-get-marked-files)
               (lambda () '("/tmp/good"))))
      (chezmoi-dired-add-marked-files t))
    (should (string-match-p "add --encrypt /tmp/good"
                            (car chezmoi-dired-test--commands)))))

(ert-deftest chezmoi-dired-re-add-marked-files ()
  "Re-add runs chezmoi re-add without `--encrypt'."
  (setq chezmoi-dired-test--commands nil)
  (let ((chezmoi-command-runner
         (lambda (command)
           (push command chezmoi-dired-test--commands)
           (make-chezmoi--command-result :status 0 :output ""))))
    (cl-letf (((symbol-function 'dired-get-marked-files)
               (lambda () '("/tmp/good"))))
      (chezmoi-dired-re-add-marked-files))
    (should (string-match-p "re-add /tmp/good"
                            (car chezmoi-dired-test--commands)))
    (should-not (string-match-p "--encrypt"
                                (car chezmoi-dired-test--commands)))))

;;; chezmoi-dired-test.el ends here
