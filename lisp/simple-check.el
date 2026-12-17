;;; simple-check.el --- Generic Flymake backend for external checkers -*- lexical-binding: t; -*-

;; Author: vhqr0 <zq_cmd@163.com>
;; Package-Requires: ((emacs "31.1"))
;; Version: 0.1.0
;; Keywords: tools

;;; Commentary:

;; A generic Flymake backend running an external checker on the buffer.
;; Add `simple-check-backend' to `flymake-diagnostic-functions' locally, such
;; as by `simple-check-setup' in a mode hook:
;;
;;   (add-hook 'clojure-mode-hook #'simple-check-setup)
;;
;; On each check, it looks up the functions of the major mode, or of its
;; nearest ancestor, in `simple-check-function-alist', a list of (MAJOR
;; COMMAND-FUNCTION REPORT-FUNCTION):
;;
;; - COMMAND-FUNCTION returns the checker command, or nil to skip
;;   checking.  The buffer contents are sent to its standard input.
;; - REPORT-FUNCTION is called with the source buffer in the checker
;;   output buffer, and returns a list of Flymake diagnostics.
;;
;; Without a checker, it reports no diagnostics.
;;
;; `simple-check-buffer' runs the checker command once by
;; `compilation-start', so the errors of its output are visited by
;; `next-error', as matched by `compilation-error-regexp-alist'.
;;
;; The checkers:
;;
;; - ruff, by `simple-check-ruff-program', for `python-base-mode'.
;; - clj-kondo, by `simple-check-clj-kondo-program', for `clojure-mode'.

;;; Code:

(require 'flymake)
(require 'compile)

(defvar simple-check-function-alist
  '((python-base-mode simple-check-ruff-make-command simple-check-ruff-make-report)
    (clojure-mode simple-check-clj-kondo-make-command simple-check-clj-kondo-make-report))
  "Alist of (MAJOR COMMAND-FUNCTION REPORT-FUNCTION) of checkers.
Used by `simple-check-backend'.  COMMAND-FUNCTION returns the checker
command, or nil to skip checking.
The buffer contents are sent to its standard input.  REPORT-FUNCTION is
called with the source buffer in the checker output buffer, and
returns the diagnostics.  A major mode uses the functions of its
nearest ancestor in this alist.")

(defvar-local simple-check-proc nil
  "Current checker process.")

(defun simple-check-functions ()
  "Return the (COMMAND-FUNCTION REPORT-FUNCTION) of the major mode."
  (seq-some (lambda (major)
              (alist-get major simple-check-function-alist))
            (derived-mode-all-parents major-mode)))

(defun simple-check-make-proc (buffer command report-function report-fn)
  "Make Flymake process running COMMAND for BUFFER.
REPORT-FUNCTION makes the diagnostics, see `simple-check-function-alist'.
REPORT-FN see `simple-check-backend'."
  (let* ((proc-buffer-name (format "*simple-check for %s*" (buffer-name buffer)))
         (sentinel
          (lambda (proc _event)
            (when (memq (process-status proc) '(exit signal))
              (let ((proc-buffer (process-buffer proc)))
                (unwind-protect
                    (if (eq proc (buffer-local-value 'simple-check-proc buffer))
                        (with-current-buffer buffer
                          (save-excursion
                            (save-restriction
                              (widen)
                              (with-current-buffer proc-buffer
                                (widen)
                                (goto-char (point-min))
                                (funcall report-fn (funcall report-function buffer))))))
                      (flymake-log :warning "Canceling obsolete checker %s" proc))
                  (kill-buffer proc-buffer)))))))
    (make-process
     :name proc-buffer-name
     :noquery t
     :connection-type 'pipe
     :buffer (generate-new-buffer-name proc-buffer-name)
     :command command
     :sentinel sentinel)))

;;;###autoload
(defun simple-check-backend (report-fn &rest _args)
  "Generic Flymake backend.
The checker is found in `simple-check-function-alist'.  REPORT-FN see
`flymake-diagnostic-functions'."
  (pcase-let* ((`(,command-function ,report-function) (simple-check-functions))
               (command (and command-function (funcall command-function))))
    (if (null command)
        (funcall report-fn nil)
      (let ((proc (simple-check-make-proc (current-buffer) command report-function report-fn)))
        (when (process-live-p simple-check-proc)
          (kill-process simple-check-proc))
        (setq simple-check-proc proc)
        (save-restriction
          (widen)
          (process-send-region proc (point-min) (point-max))
          (process-send-eof proc))))))

;;;###autoload
(defun simple-check-setup ()
  "Add `simple-check-backend' to `flymake-diagnostic-functions' locally."
  (add-hook 'flymake-diagnostic-functions #'simple-check-backend nil t))

;;;###autoload
(defun simple-check-buffer ()
  "Check the buffer, showing the checker output by `compilation-start'.
The checker is found in `simple-check-function-alist'."
  (interactive)
  (let* ((command-function (car (simple-check-functions)))
         (command (or (and command-function (funcall command-function))
                      (user-error "No checker for %s" major-mode)))
         (buffer (let ((process-connection-type nil))
                   (compilation-start (mapconcat #'shell-quote-argument command " ")
                                      nil (lambda (_mode) "*simple-check*"))))
         (proc (get-buffer-process buffer)))
    (save-restriction
      (widen)
      (process-send-region proc (point-min) (point-max)))
    (process-send-eof proc)))

;;; ruff

(defvar simple-check-ruff-program "ruff"
  "Program of ruff.")

(defun simple-check-ruff-make-command ()
  "Make ruff command."
  (when (executable-find simple-check-ruff-program)
    `(,simple-check-ruff-program
      "check" "--output-format" "concise" "--quiet"
      ,@(when-let* ((buffer-file-name (buffer-file-name)))
          `("--stdin-filename" ,buffer-file-name))
      "-")))

(defconst simple-check-ruff-diag-regexp
  "^.+:\\([[:digit:]]+\\):\\([[:digit:]]+\\): \\(.+\\)$"
  "Regexp matching a ruff diagnostic.")

(defun simple-check-ruff-make-report (buffer)
  "Make Flymake report for ruff in source BUFFER."
  (let (diags)
    (while (search-forward-regexp simple-check-ruff-diag-regexp nil t)
      (let* ((row (string-to-number (match-string 1)))
             (col (string-to-number (match-string 2)))
             (msg (match-string 3))
             (type (if (string-prefix-p "invalid-syntax:" msg) :error :warning))
             (region (flymake-diag-region buffer row col))
             (diag (flymake-make-diagnostic buffer (car region) (cdr region) type msg)))
        (push diag diags)))
    (nreverse diags)))

;;; clj-kondo

(defvar simple-check-clj-kondo-program "clj-kondo"
  "Program of clj-kondo.")

(defun simple-check-clj-kondo-make-command ()
  "Make clj-kondo command."
  (when (executable-find simple-check-clj-kondo-program)
    (let* ((buffer-file-name (buffer-file-name))
           (lang (if (not buffer-file-name)
                     "clj"
                   (file-name-extension buffer-file-name))))
      `(,simple-check-clj-kondo-program
        "--lint" "-"
        "--lang" ,lang
        ,@(when buffer-file-name
            `("--filename" ,buffer-file-name))))))

(defconst simple-check-clj-kondo-diag-regexp
  "^.+:\\([[:digit:]]+\\):\\([[:digit:]]+\\): \\([[:alpha:]]+\\): \\(.+\\)$"
  "Regexp matching a clj-kondo diagnostic.")

(defvar simple-check-clj-kondo-type-alist
  '(("error" . :error) ("warning" . :warning))
  "Alist of clj-kondo levels to Flymake types.")

(defun simple-check-clj-kondo-make-report (buffer)
  "Make Flymake report for clj-kondo in source BUFFER."
  (let (diags)
    (while (search-forward-regexp simple-check-clj-kondo-diag-regexp nil t)
      (let* ((row (string-to-number (match-string 1)))
             (col (string-to-number (match-string 2)))
             (type (or (cdr (assoc (match-string 3) simple-check-clj-kondo-type-alist)) :note))
             (msg (match-string 4))
             (region (flymake-diag-region buffer row col))
             (diag (flymake-make-diagnostic buffer (car region) (cdr region) type msg)))
        (push diag diags)))
    (nreverse diags)))

(provide 'simple-check)
;;; simple-check.el ends here
