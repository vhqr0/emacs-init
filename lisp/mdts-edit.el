;;; mdts-edit.el --- Edit code blocks of markdown-ts-mode -*- lexical-binding: t; -*-

;; Author: vhqr0 <zq_cmd@163.com>
;; Package-Requires: ((emacs "31.1") (edit-indirect "0.1.13"))
;; Version: 0.1.0
;; Keywords: text, languages

;;; Commentary:

;; Edit the fenced code block at point of a `markdown-ts-mode' buffer
;; in an `edit-indirect' buffer, in the major mode of its language:
;;
;;   (keymap-set markdown-ts-mode-map "C-c '" #'mdts-edit-code)
;;
;; The code block is the one fontified by `markdown-ts-mode', and its
;; mode is given by `markdown-ts-code-block-mode-at'.  The indentation
;; of its fence is removed in the edit buffer, and restored with a
;; trailing newline when the edit is committed.

;;; Code:

(require 'markdown-ts-mode)
(require 'edit-indirect)

(defun mdts-edit--indentation (pos)
  "Return the indentation of the fence before the code block at POS."
  (save-excursion
    (goto-char pos)
    (forward-line -1)
    (current-indentation)))

(defun mdts-edit--after-commit (beg end)
  "Restore the newline and indentation of the code block from BEG to END."
  (goto-char end)
  (unless (eq (char-before) ?\n)
    (insert "\n"))
  (indent-rigidly beg (point) (mdts-edit--indentation beg)))

;;;###autoload
(defun mdts-edit-code ()
  "Edit the code block at point by `edit-indirect-region'."
  (interactive)
  (let* ((ov (or (seq-find (lambda (ov) (overlay-get ov 'markdown-ts-code-block))
                           (overlays-at (point)))
                 (user-error "Not in a code block")))
         (mode (markdown-ts-code-block-mode-at))
         (beg (overlay-start ov))
         (indentation (mdts-edit--indentation beg))
         (line (count-lines beg (line-beginning-position)))
         (column (max 0 (- (current-column) indentation)))
         (edit-indirect-guess-mode-function (lambda (&rest _) (funcall mode))))
    (add-hook 'edit-indirect-after-commit-functions #'mdts-edit--after-commit nil t)
    (with-current-buffer (edit-indirect-region beg (overlay-end ov) t)
      (indent-rigidly (point-min) (point-max) (- indentation))
      (goto-char (point-min))
      (forward-line line)
      (move-to-column column))))

(provide 'mdts-edit)
;;; mdts-edit.el ends here
