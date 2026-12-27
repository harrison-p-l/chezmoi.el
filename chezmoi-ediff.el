;;; chezmoi-ediff.el --- Ediff integration for chezmoi -*- lexical-binding: t -*-

;; Author: Harrison Pielke-Lombardo
;; Assisted-by: Claude Code
;; Maintainer: Harrison Pielke-Lombardo
;; Version: 1.2.0
;; Homepage: http://www.github.com/tuh8888/chezmoi.el
;; Keywords: vc


;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.


;;; Commentary:

;; Provides `ediff' integration for `chezmoi'.

;;; Code:

(require 'chezmoi)
(require 'ediff)

(defcustom chezmoi-ediff-force-overwrite t
  "Whether to force file overwrite when ediff finishes with identical buffers."
  :type '(boolean)
  :group 'chezmoi)

(defcustom chezmoi-ediff-template-use-ediff3 nil
  "Whether `chezmoi-ediff' compares templates three ways.
When non-nil, a template's rendered value, the target and the template
source are compared side by side with `ediff3'.  When nil, template values
are rendered inline in a two-way `ediff', which is the default."
  :type '(boolean)
  :group 'chezmoi)

(defun chezmoi-ediff--ediff3-template (source-file file)
  "Compare template SOURCE-FILE with target FILE using `ediff3'.
The buffers are the rendered template, FILE and SOURCE-FILE.  The
rendered template lives in a temporary buffer that is killed when
ediff quits."
  (let* ((source (find-file-noselect source-file))
         (rendered (generate-new-buffer
                    (format "*chezmoi rendered %s*"
                            (file-name-nondirectory source-file)))))
    (with-current-buffer rendered
      (insert (chezmoi-template-execute
               (with-current-buffer source
                 (buffer-substring-no-properties (point-min) (point-max)))))
      (set-buffer-modified-p nil))
    (ediff-buffers3
     rendered (find-file-noselect file) source
     (list (lambda ()
             (add-hook 'ediff-quit-hook
                       (lambda ()
                         (when (buffer-live-p rendered)
                           (kill-buffer rendered)))
                       nil t))))))

(defvar-local chezmoi-ediff--source-file nil
  "Current ediff source-file.")

;; From age.el, which is optional.
(defvar age-always-use-default-keys)
(defvar age-default-identity)
(defvar age-default-recipient)

(defun chezmoi-ediff--age-config ()
  "Return the age section of chezmoi's config, or nil."
  (let ((config (chezmoi-get-config)))
    (and (hash-table-p config) (gethash "age" config))))

(defun chezmoi-ediff-age-recipients ()
  "Return the age recipients from chezmoi's config."
  (when-let ((age (chezmoi-ediff--age-config)))
    (let ((recipient (gethash "recipient" age))
          (recipients (gethash "recipients" age)))
      (append (and (stringp recipient) (not (string-empty-p recipient))
                   (list recipient))
              recipients))))

(defun chezmoi-ediff-age-identity ()
  "Return the age identity from chezmoi's config."
  (when-let ((age (chezmoi-ediff--age-config)))
    (gethash "identity" age)))

(defun chezmoi-ediff--age-default-keys-p ()
  "Return non-nil if chezmoi's age keys are age.el's defaults."
  (let ((recips (chezmoi-ediff-age-recipients)))
    (and (equal (chezmoi-ediff-age-identity) age-default-identity)
         (equal (if (equal 1 (length recips)) (car recips) recips)
                age-default-recipient))))

(defun chezmoi-ediff--ediff-files (source-file file)
  "Run `ediff-files' on SOURCE-FILE and FILE.
When age.el is installed and chezmoi uses age's default keys, bind
`age-always-use-default-keys' so encrypted files open without prompting."
  (if (require 'age nil t)
      (let ((age-always-use-default-keys (chezmoi-ediff--age-default-keys-p)))
        (ediff-files source-file file))
    (ediff-files source-file file)))

(defun chezmoi-ediff--ediff-get-region-contents (n buf-type ctrl-buf &optional start end)
  "An overriding fn for `ediff-get-region-contents'.
Converts and applies template diffs from the source-file.
N, BUF-TYPE, CTRL-BUF, START, and END are all passed to `ediff'."
  (ediff-with-current-buffer
      (ediff-with-current-buffer ctrl-buf (ediff-get-buffer buf-type))
    (if (string-equal chezmoi-ediff--source-file (buffer-file-name))
        (chezmoi-template-execute (buffer-substring-no-properties
                                   (or start (ediff-get-diff-posn buf-type 'beg n ctrl-buf))
                                   (or end (ediff-get-diff-posn buf-type 'end n ctrl-buf))))
      (buffer-substring
       (or start (ediff-get-diff-posn buf-type 'beg n ctrl-buf))
       (or end (ediff-get-diff-posn buf-type 'end n ctrl-buf))))))

(defun chezmoi-ediff--ediff-cleanup-hook ()
  "Write the source file if the ediff buffers ended up identical."
  (when chezmoi-ediff-force-overwrite
    (when-let (source-file (or (with-current-buffer ediff-buffer-A chezmoi-ediff--source-file)
			       (with-current-buffer ediff-buffer-B chezmoi-ediff--source-file)))
      (when (equal (with-current-buffer ediff-buffer-A (buffer-string))
		   (with-current-buffer ediff-buffer-B (buffer-string)))
	(chezmoi-write source-file t)))))

(defun chezmoi-ediff--ediff-quit-hook ()
  "Remove the `ediff-get-region-contents' override when ediff quits."
  (advice-remove 'ediff-get-region-contents #'chezmoi-ediff--ediff-get-region-contents))

(defun chezmoi-ediff--rendered-buffer (name template)
  "Return a new buffer called NAME holding TEMPLATE rendered by chezmoi."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (insert (chezmoi-template-execute template))
      (set-buffer-modified-p nil))
    buffer))

(defun chezmoi-ediff--file-string (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun chezmoi-ediff--ancestor (source-file)
  "Return SOURCE-FILE as committed at git HEAD, or nil if it is not committed."
  (let ((default-directory (file-name-directory source-file)))
    (with-temp-buffer
      (when (eql 0 (call-process "git" nil '(t nil) nil "show"
                                 (concat "HEAD:./" (file-name-nondirectory source-file))))
        (buffer-string)))))

(defun chezmoi-ediff--merge-buffers (source-file target-file)
  "Return the buffers to merge for SOURCE-FILE and TARGET-FILE.
The list holds the source, the target and the ancestor, or nil in place
of the ancestor if SOURCE-FILE is not committed.  A template's source
and ancestor are rendered, so all three compare as target contents."
  (let* ((name (file-name-nondirectory source-file))
         (template (chezmoi--template-file-p source-file))
         (ancestor (chezmoi-ediff--ancestor source-file)))
    (list (if template
              (chezmoi-ediff--rendered-buffer
               (format "*chezmoi rendered %s*" name)
               (chezmoi-ediff--file-string source-file))
            (find-file-noselect source-file))
          (find-file-noselect target-file)
          (when ancestor
            (let ((buffer (generate-new-buffer
                           (format "*chezmoi ancestor %s*" name))))
              (with-current-buffer buffer
                (insert (if template
                            (chezmoi-template-execute ancestor)
                          ancestor))
                (set-buffer-modified-p nil))
              buffer)))))

;;;###autoload
(defun chezmoi-ediff-merge (file)
  "Merge the source and target of FILE with their git ancestor in `ediff'.
FILE may be a target or a source file.  The ancestor is the source file
as committed at git HEAD; without one, this is a two-way merge.

For a normal file, quitting ediff offers to save the merge into the
source file.  A template's source is shown rendered, so its merge
cannot be saved back to the template: copy the changes you want into
the template yourself.  Encrypted files are not supported; use
`chezmoi-ediff' for those.  Does not run =chezmoi merge=."
  (interactive
   (list (or (buffer-file-name)
             (chezmoi--completing-read "Select a dotfile to merge: "
                                       (chezmoi-changed-files)
                                       'project-file))))
  (let* ((target (chezmoi-target-file-p file))
         (source-file (if target (chezmoi-source-file file) file))
         (target-file (if target file (chezmoi-target-file file))))
    (unless (and source-file target-file)
      (user-error "Could not find source and target files for %s" file))
    (when (string-match-p "encrypted_" (file-name-nondirectory source-file))
      (user-error "Use `chezmoi-ediff' for encrypted files"))
    (let* ((buffers (chezmoi-ediff--merge-buffers source-file target-file))
           (source (nth 0 buffers))
           (ancestor (nth 2 buffers))
           (merge-file (unless (chezmoi--template-file-p source-file) source-file))
           (cleanup (lambda ()
                      (dolist (buffer (list ancestor
                                            (unless merge-file source)))
                        (when (buffer-live-p buffer)
                          (kill-buffer buffer)))))
           (hooks (list (lambda ()
                          (when merge-file
                            (setq-local ediff-autostore-merges t))
                          (add-hook 'ediff-quit-hook cleanup nil t)))))
      (if ancestor
          (ediff-merge-buffers-with-ancestor
           source (nth 1 buffers) ancestor hooks nil merge-file)
        (message "%s is not committed; merging without an ancestor" source-file)
        (ediff-merge-buffers source (nth 1 buffers) hooks nil merge-file)))))

;;;###autoload
(defun chezmoi-ediff (file)
  "Choose a FILE to merge with its source using `ediff'.
Note: Does not run =chezmoi merge=."
  (interactive
   (list (chezmoi--completing-read "Select a dotfile to merge: "
				   (chezmoi-changed-files)
				   'project-file)))
  (let* ((source-file (chezmoi-find file)))
    (if (and chezmoi-ediff-template-use-ediff3
             (chezmoi--template-file-p source-file)
             (not (string-match-p "encrypted_"
                                  (file-name-nondirectory source-file))))
        (chezmoi-ediff--ediff3-template source-file file)
      (advice-add 'ediff-get-region-contents :override #'chezmoi-ediff--ediff-get-region-contents)
      (setq chezmoi-ediff--source-file source-file)
      (chezmoi-ediff--ediff-files source-file file)
      (add-hook 'ediff-cleanup-hook #'chezmoi-ediff--ediff-cleanup-hook nil t)
      (add-hook 'ediff-quit-hook #'chezmoi-ediff--ediff-quit-hook nil t))))

(provide 'chezmoi-ediff)
;;; chezmoi-ediff.el ends here
