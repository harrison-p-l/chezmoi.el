;;; chezmoi-merge-test.el --- Tests for chezmoi merge commands -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (file-name-directory
              (directory-file-name
               (file-name-directory (or load-file-name buffer-file-name)))))
(require 'chezmoi)

(defun chezmoi-merge-test--wait (process)
  "Wait until PROCESS has exited and its sentinel has run."
  (while (process-live-p process)
    (accept-process-output process 0.05))
  (accept-process-output nil 0.05))

(ert-deftest chezmoi-merge-starts-merge-process ()
  "Merge commands shell out to chezmoi and track their processes."
  (let ((chezmoi--merge-procs nil)
        (file (make-temp-file "chezmoi-merge-"))
        (commands nil))
    (unwind-protect
        (cl-letf (((symbol-function 'start-process-shell-command)
                   (lambda (_name _buffer command)
                     (push command commands)
                     (make-symbol "process")))
                  ((symbol-function 'process-put) #'ignore)
                  ((symbol-function 'set-process-sentinel) #'ignore))
          (chezmoi-merge file)
          (chezmoi-merge-all))
      (delete-file file))
    (should (string-suffix-p " merge-all" (nth 0 commands)))
    (should (string-suffix-p (concat " merge " (shell-quote-argument file))
                             (nth 1 commands)))
    (should (= 2 (length chezmoi--merge-procs)))))

(ert-deftest chezmoi-merge-rejects-missing-files ()
  "A file that does not exist is an error and starts nothing."
  (let ((chezmoi--merge-procs nil)
        (called nil))
    (cl-letf (((symbol-function 'start-process-shell-command)
               (lambda (&rest _) (setq called t))))
      (should-error (chezmoi-merge "/no/such/file") :type 'user-error))
    (should-not called)
    (should-not chezmoi--merge-procs)))

(ert-deftest chezmoi-merge-forgets-exited-processes ()
  "An exited merge is dropped from the list and a failure is reported."
  (let* ((chezmoi--merge-procs nil)
         (chezmoi-command "sh -c 'exit 3' --")
         (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (chezmoi-merge-test--wait (chezmoi-merge-all)))
    (should-not chezmoi--merge-procs)
    (should (string-match-p "chezmoi merge-all failed" (car messages)))))

(ert-deftest chezmoi-merge-quit-kills-live-processes ()
  "Quitting kills live processes, skips exited ones, and clears the list."
  (let* ((chezmoi--merge-procs nil)
         (chezmoi-command "true")
         (done (chezmoi-merge-all))
         (chezmoi-command "sleep 30;")
         (running (chezmoi-merge-all)))
    (chezmoi-merge-test--wait done)
    ;; The sentinel already dropped DONE; put it back to check it is skipped.
    (push done chezmoi--merge-procs)
    (chezmoi-merge-quit)
    (chezmoi-merge-test--wait running)
    (should-not (process-live-p running))
    (should-not chezmoi--merge-procs)))

(provide 'chezmoi-merge-test)
;;; chezmoi-merge-test.el ends here
