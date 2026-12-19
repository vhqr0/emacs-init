;;; mdts-edit.el --- Edit code blocks of markdown-ts-mode -*- lexical-binding: t; -*-

;; Author: vhqr0 <zq_cmd@163.com>
;; Package-Requires: ((emacs "31.1"))
;; Version: 0.1.0
;; Keywords: text, languages

;;; Commentary:

;; Edit the fenced code block at point of a `markdown-ts-mode' buffer
;; in a separate buffer, in the major mode of its language:
;;
;;   (keymap-set markdown-ts-mode-map "C-c '" #'mdts-edit-code)
;;
;; The code block is the one fontified by `markdown-ts-mode', and its
;; mode is given by `markdown-ts-code-block-mode-at'.  The indentation
;; of its fence is removed in the edit buffer.  Commit the edit by
;; \\`C-c C-c', restoring the indentation and a trailing newline, or
;; abort it by \\`C-c C-k'.  One code block is edited at a time.

;;; Code:

(require 'markdown-ts-mode)

(defvar mdts-edit--overlay nil
  "Overlay of the code block being edited.")

(defvar mdts-edit--indentation 0
  "Indentation of the code block being edited.")

(defconst mdts-edit-buffer-name "*mdts-edit*"
  "Name of the buffer editing a code block.")

(defvar-keymap mdts-edit-mode-map
  "C-c '" #'mdts-edit-commit
  "C-c C-c" #'mdts-edit-commit
  "C-c C-k" #'mdts-edit-abort)

(defun mdts-edit--cleanup ()
  "Delete the overlay of the code block being edited."
  (when mdts-edit--overlay
    (delete-overlay mdts-edit--overlay)
    (setq mdts-edit--overlay nil)))

(define-minor-mode mdts-edit-mode
  "Minor mode of the buffer editing a code block."
  :lighter " Mdts-Edit"
  (when mdts-edit-mode
    (add-hook 'kill-buffer-hook #'mdts-edit--cleanup nil t)))

;;;###autoload
(defun mdts-edit-code ()
  "Edit the code block at point in a separate buffer."
  (interactive)
  (if-let* ((buffer (get-buffer mdts-edit-buffer-name)))
      (pop-to-buffer buffer)
    (let* ((ov (or (seq-find (lambda (ov) (overlay-get ov 'markdown-ts-code-block))
                             (overlays-at (point)))
                   (user-error "Not in a code block")))
           (mode (markdown-ts-code-block-mode-at))
           (beg (overlay-start ov))
           (end (overlay-end ov))
           (indentation (save-excursion
                          (goto-char beg)
                          (forward-line -1)
                          (current-indentation)))
           (line (count-lines beg (line-beginning-position)))
           (column (max 0 (- (current-column) indentation)))
           (text (buffer-substring-no-properties beg end)))
      (setq mdts-edit--overlay (make-overlay beg end))
      (setq mdts-edit--indentation indentation)
      (overlay-put mdts-edit--overlay 'face 'secondary-selection)
      (pop-to-buffer (get-buffer-create mdts-edit-buffer-name))
      (insert text)
      (indent-rigidly (point-min) (point-max) (- indentation))
      (funcall mode)
      (mdts-edit-mode 1)
      (goto-char (point-min))
      (forward-line line)
      (move-to-column column))))

(defun mdts-edit-commit ()
  "Replace the code block with the edit buffer, and kill it."
  (interactive)
  (goto-char (point-max))
  (unless (bolp)
    (insert "\n"))
  (indent-rigidly (point-min) (point-max) mdts-edit--indentation)
  (let ((buffer (current-buffer))
        (ov mdts-edit--overlay))
    (with-current-buffer (overlay-buffer ov)
      (replace-region-contents (overlay-start ov) (overlay-end ov) buffer)))
  (quit-window t))

(defun mdts-edit-abort ()
  "Kill the edit buffer, dropping the edit."
  (interactive)
  (quit-window t))

(provide 'mdts-edit)
;;; mdts-edit.el ends here
