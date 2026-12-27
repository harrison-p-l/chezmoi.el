;;; chezmoi-template.el --- Display chezmoi templates -*- lexical-binding: t -*-

;; Author: Harrison Pielke-Lombardo
;; Assisted-by: Claude Code
;; Maintainer: Harrison Pielke-Lombardo
;; Version: 1.1.0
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

;; Chezmoi is a dotfile management system that uses a source-target state
;; architecture.  This package provides convenience functions for maintaining
;; synchronization between the source and target states when making changes to
;; your dotfiles through Emacs.  It provides alternatives to `find-file' and
;; `save-buffer' for source state files which maintain synchronization to the
;; target state.  It also provides diff/ediff tools for resolving when dotfiles
;; get out of sync.  Dired and magit integration is also provided.

;;; Code:
(require 'subr-x)
(require 'chezmoi-core)

(defcustom chezmoi-template-display-p nil
  "Whether to display templates."
  :type '(boolean)
  :group 'chezmoi
  :local t)

(defvar-local chezmoi-template--buffer-displayed-p nil
  "Whether all templates are currently displayed in buffer.")

(defface chezmoi-template-face '((t (:underline t :inherit font-lock-constant-face)))
  "Face for displaying chezmoi templates values."
  :group 'chezmoi)

(defcustom chezmoi-template-regex "{{ *\\(\\.[^[:space:]]* *\\)}}" ; (pcre-to-elisp "\\{\\{ \\.\\S+ \\}\\}")
  "Regex for detecting chezmoi templates."
  :type '(choice string regexp)
  :group 'chezmoi)

(defvar chezmoi-template-key-regex "\\."
  "Regex for splitting keys.")

(defun chezmoi-template-execute (template)
  "Convert a TEMPLATE string using chezmoi'.
TEMPLATE is passed on standard input from a temporary file so that
command runners which use a terminal never receive its contents."
  (chezmoi--locally
   (let ((file (make-temp-file "chezmoi-template-")))
     (unwind-protect
         (progn
           (let ((coding-system-for-write 'utf-8-unix))
             (write-region template nil file nil 'silent))
           (chezmoi--command-result-output
            (chezmoi--run-command
             (chezmoi--command-line
              (format "execute-template < %s" (shell-quote-argument file))))))
       (delete-file file)))))

;; Reveal at point, in the style of org-appear: the template under point shows
;; its source text so it can be edited, and its value again once point leaves.
(defcustom chezmoi-template-reveal-at-point t
  "Whether the template under point shows its text instead of its value.
When non-nil and templates are displayed, moving point onto a template
shows its source text so it can be edited.  Moving point off it shows
its value again."
  :type 'boolean
  :group 'chezmoi)

(defvar-local chezmoi-template--revealed nil
  "Markers (START . END) around the template revealed at point, or nil.")

(defvar-local chezmoi-template--dirty nil
  "Marker pairs (START . END) of changed regions not yet redisplayed.")

(defvar-local chezmoi-template--cache nil
  "Hash table from template text to its value, or nil.")

(defun chezmoi-template--value (template)
  "Return the value of TEMPLATE, executing it only when not cached.
Error output is not cached, so a later fix to the configuration shows."
  (unless chezmoi-template--cache
    (setq chezmoi-template--cache (make-hash-table :test #'equal)))
  (or (gethash template chezmoi-template--cache)
      (let ((value (chezmoi-template-execute template)))
        (unless (string-match-p chezmoi-command-error-regex value)
          (puthash template value chezmoi-template--cache))
        value)))

(defun chezmoi-template--put-display-value (start end value &optional object)
  "Display the VALUE from START to END in string or buffer OBJECT."
  (unless (string-match-p chezmoi-command-error-regex value)
    (with-silent-modifications
      (put-text-property start end 'display value object)
      (put-text-property start end 'chezmoi t object))
    (font-lock-flush start end)
    (font-lock-ensure start end)))

(defun chezmoi-template--remove-display-value (start end &optional object)
  "Remove displayed template from START to END in OBJECT."
  (when (and start end)
    (with-silent-modifications
      (remove-text-properties start end '(display nil chezmoi nil) object))
    (font-lock-ensure start end)
    (font-lock-flush start end)))

(defun chezmoi-template--funcall-over-matches (f buffer-or-name)
  "Call F on each matching template in BUFFER-OR-NAME.
F is called with the start of the match, the end of the match,
the template value and BUFFER-OR-NAME."
  (with-current-buffer buffer-or-name
    ;; Widen so match offsets line up with buffer positions even when
    ;; the buffer is narrowed (e.g. by `replace-buffer-contents' callers).
    (save-restriction
      (widen)
      (let ((match -1)
            (string (buffer-substring-no-properties (point-min) (point-max))))
        (while (setq match (string-match chezmoi-template-regex string (1+ match)))
          (let* ((start (match-beginning 0))
                 (end (match-end 0))
                 (template (substring string start end))
                 (value (chezmoi-template--value template)))
            (funcall f (+ (point-min) start) (+ (point-min) end) value buffer-or-name)))))))

(defun chezmoi-template--funcall-over-display-properties (f start buffer-or-name)
  "Call F on each occurrence with display property in BUFFER-OR-NAME.
F is called with the start of the occurrence, the end of the occurrence,
the display property value, and BUFFER-OR-NAME.
When START is non-nil, find only the region around START."
  (with-current-buffer buffer-or-name
    ;; Widen so positions are valid even when the buffer is narrowed
    ;; (e.g. by `org-edit-src-exit' or `eglot-rename').
    (save-restriction
      (widen)
      (let ((end (or start (point-min)))
            (buf (current-buffer)))
        (if start
            (let ((start (previous-single-property-change end 'chezmoi buf))
                  (end (next-single-property-change start 'chezmoi buf)))
              (funcall f start end buffer-or-name))
          (while (and (setq start (next-single-property-change end 'chezmoi buf))
                      (setq end (next-single-property-change start 'chezmoi buf)))
            (funcall f start end buffer-or-name)))))))

(defun chezmoi-template--template-at (pos)
  "Return (START . END) of the template around POS, or nil.
POS at either edge of a template counts as on it."
  (save-excursion
    (save-match-data
      (goto-char pos)
      (let ((eol (line-end-position)))
        (goto-char (line-beginning-position))
        (catch 'found
          (while (re-search-forward chezmoi-template-regex eol t)
            (when (<= (match-beginning 0) pos (match-end 0))
              (throw 'found (cons (match-beginning 0) (match-end 0)))))
          nil)))))

(defun chezmoi-template--clear-region (beg end)
  "Remove displayed template values between BEG and END."
  (let ((pos beg))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'chezmoi nil end)))
        (when (get-text-property pos 'chezmoi)
          (chezmoi-template--remove-display-value pos next))
        (setq pos next)))))

(defun chezmoi-template--display-region (beg end &optional skip)
  "Redisplay the templates on the lines from BEG to END.
Leave any template overlapping SKIP, a (START . END) pair, as text."
  (save-excursion
    (save-match-data
      (save-restriction
        (widen)
        (let ((beg (progn (goto-char (max beg (point-min))) (line-beginning-position)))
              (end (progn (goto-char (min end (point-max))) (line-end-position))))
          (chezmoi-template--clear-region beg end)
          (goto-char beg)
          (while (re-search-forward chezmoi-template-regex end t)
            (let ((start (match-beginning 0))
                  (stop (match-end 0)))
              (unless (and skip (<= start (cdr skip)) (<= (car skip) stop))
                (chezmoi-template--put-display-value
                 start stop
                 (chezmoi-template--value
                  (buffer-substring-no-properties start stop))))
              (goto-char stop))))))))

(defun chezmoi-template--release (pair)
  "Point the markers in PAIR nowhere."
  (set-marker (car pair) nil)
  (set-marker (cdr pair) nil))

(defun chezmoi-template--forget ()
  "Drop the revealed template and pending changes."
  (when chezmoi-template--revealed
    (chezmoi-template--release chezmoi-template--revealed)
    (setq chezmoi-template--revealed nil))
  (mapc #'chezmoi-template--release chezmoi-template--dirty)
  (setq chezmoi-template--dirty nil))

(defun chezmoi-template--post-command ()
  "Show the template under point as text and the others as values."
  (when chezmoi-template--buffer-displayed-p
    (with-demoted-errors "chezmoi template display: %S"
      (let ((here (and chezmoi-template-reveal-at-point
                       (chezmoi-template--template-at (point))))
            (revealed chezmoi-template--revealed)
            (dirty (nreverse chezmoi-template--dirty)))
        (setq chezmoi-template--dirty nil)
        ;; Point left the revealed template: show its value again.
        (when (and revealed
                   (not (and here
                             (<= (car here) (cdr revealed))
                             (<= (car revealed) (cdr here)))))
          (chezmoi-template--display-region (car revealed) (cdr revealed) here)
          (chezmoi-template--release revealed)
          (setq chezmoi-template--revealed nil))
        ;; Show values in changed text.
        (dolist (pair dirty)
          (chezmoi-template--display-region (car pair) (cdr pair) here)
          (chezmoi-template--release pair))
        ;; Show the template under point as text.
        (when here
          (chezmoi-template--clear-region (car here) (cdr here))
          (if chezmoi-template--revealed
              (progn (set-marker (car chezmoi-template--revealed) (car here))
                     (set-marker (cdr chezmoi-template--revealed) (cdr here)))
            (setq chezmoi-template--revealed
                  (cons (copy-marker (car here)) (copy-marker (cdr here) t)))))))))

;;;###autoload
(defun chezmoi-template-buffer-display (&optional display-p start buffer-or-name)
  "Display templates found in BUFFER-OR-NAME.
If called interactively, toggle display of templates in current buffer.
Use DISPLAY-P to set display of templates on or off.
START is passed to `chezmoi-template--funcall-over-display-properties'."
  (interactive (list (let ((display-p (not chezmoi-template--buffer-displayed-p)))
                       (setq-local chezmoi-template-display-p display-p)
                       display-p)
                     nil))
  (with-current-buffer (or buffer-or-name (current-buffer))
    (setq chezmoi-template--buffer-displayed-p (and display-p chezmoi-template-display-p))
    (chezmoi-template--forget)
    (if chezmoi-template--buffer-displayed-p
        (progn
          ;; A full redisplay re-reads values, e.g. after `chezmoi data' changed.
          (setq chezmoi-template--cache nil)
          (chezmoi-template--funcall-over-matches #'chezmoi-template--put-display-value
                                                  (current-buffer))
          (add-hook 'post-command-hook #'chezmoi-template--post-command nil t)
          (add-hook 'after-change-functions #'chezmoi-template--after-change nil t))
      (chezmoi-template--funcall-over-display-properties #'chezmoi-template--remove-display-value
                                                         start (current-buffer))
      (remove-hook 'post-command-hook #'chezmoi-template--post-command t))))

(defun chezmoi-template--after-change (beg end _len)
  "Mark the text from BEG to END for redisplay after the command."
  (when chezmoi-template--buffer-displayed-p
    (push (cons (copy-marker beg) (copy-marker end t)) chezmoi-template--dirty)))

(provide 'chezmoi-template)

;;; chezmoi-template.el ends here
