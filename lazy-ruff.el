;;; lazy-ruff.el --- Integration with the Ruff Python linter/formatter -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Christopher Buch Madsen

;; Author: Christopher Buch Madsen
;; Assisted-by: Claude:claude-opus-4-6
;; Version: 0.4.0
;; Package-Requires: ((emacs "26.1"))
;; Keywords: languages, tools
;; URL: http://github.com/christophermadsen/emacs-lazy-ruff

;; This program is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along with
;; this program.  If not, see <https://www.gnu.org/licenses/>.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This package provides Emacs commands to format and lint Python code using
;; the external `ruff' tool.  It offers functions to format the entire buffer,
;; specific regions, or Org mode source blocks.
;;
;; Changes in 0.4.0:
;; - Replaced six `only-format'/`only-check' toggles with a single
;;   `lazy-ruff-action' variable (`both', `format', or `check').
;; - All configuration uses `defcustom' (visible in M-x customize).
;; - Uses `call-process' / `call-process-region' instead of
;;   `shell-command-to-string' (no shell injection, proper exit codes).
;; - `ruff format' runs via stdin/stdout with `--stdin-filename' for
;;   correct project config resolution (pyproject.toml / ruff.toml).
;; - `ruff check --fix' uses a temp file in the project directory so
;;   ruff can discover config by walking ancestor directories.
;; - Temp files are always cleaned up via `unwind-protect'.
;; - Buffer replacement uses `replace-buffer-contents' to preserve
;;   markers, overlays, point, and minimize undo entries.
;; - Org mode dependencies are loaded lazily.
;; - Errors from ruff are reported with exit codes and stderr output.
;; - Minimum Emacs version raised to 26.1 (for `replace-buffer-contents').
;;
;; Prerequisites:
;; - The `ruff' command-line tool must be installed and available in your
;;   system's PATH.  See: https://docs.astral.sh/ruff/installation/
;;
;; Quickstart with use-package:
;; (use-package lazy-ruff
;;   :ensure t
;;   :bind (("C-c f" . lazy-ruff-lint-format-dwim))
;;   :config
;;   (lazy-ruff-global-mode t))
;;
;; For further information, see the README at:
;; https://github.com/christophermadsen/emacs-lazy-ruff

;;; Code:

(require 'python)
(require 'cl-lib)

;; Org functions are loaded on demand inside `lazy-ruff-lint-format-block'.
(declare-function org-element-context "org-element" ())
(declare-function org-element-property "org-element" (property element))
(declare-function org-element-map "org-element" (data types fun &optional info first-match no-recursion with-affiliated))
(declare-function org-element-parse-buffer "org-element" (&optional granularity visible-only))
(declare-function org-in-src-block-p "org" (&optional inside))


;;; Customization

(defgroup lazy-ruff nil
  "Integration with the Ruff Python linter/formatter."
  :group 'tools
  :group 'languages
  :prefix "lazy-ruff-")

(defcustom lazy-ruff-executable "ruff"
  "Path or name of the ruff executable."
  :type 'string
  :group 'lazy-ruff)

(defcustom lazy-ruff-action 'both
  "Which ruff operations to perform.
`both'   - run format then check (lint with auto-fix).
`format' - run only the formatter.
`check'  - run only the linter with auto-fix."
  :type '(choice (const :tag "Both format and check" both)
                 (const :tag "Format only" format)
                 (const :tag "Check (lint fix) only" check))
  :group 'lazy-ruff)

(defcustom lazy-ruff-format-args '("--silent")
  "Arguments passed to `ruff format'.
`--stdin-filename' and `-' are added automatically when
formatting via stdin; the file path is added automatically
when formatting via a temp file."
  :type '(repeat string)
  :group 'lazy-ruff)

(defcustom lazy-ruff-check-args '("--fix" "--silent")
  "Arguments passed to `ruff check'.
The file path is appended automatically."
  :type '(repeat string)
  :group 'lazy-ruff)

(defcustom lazy-ruff-org-src-languages '("python")
  "Source block languages eligible for ruff formatting and linting."
  :type '(repeat string)
  :group 'lazy-ruff)

(defcustom lazy-ruff-show-diagnostics 'interactive
  "When to display remaining lint violations after formatting.
`interactive' - show only for interactive calls (not on save).
`t'           - always show, including on save.
`nil'         - never show."
  :type '(choice (const :tag "Interactive only" interactive)
                 (const :tag "Always" t)
                 (const :tag "Never" nil))
  :group 'lazy-ruff)

;; Deprecation notices for removed variables.
(make-obsolete-variable 'lazy-ruff-check-command   'lazy-ruff-check-args  "0.4.0")
(make-obsolete-variable 'lazy-ruff-format-command  'lazy-ruff-format-args "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-format-block  'lazy-ruff-action "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-check-block   'lazy-ruff-action "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-format-buffer 'lazy-ruff-action "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-check-buffer  'lazy-ruff-action "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-format-region 'lazy-ruff-action "0.4.0")
(make-obsolete-variable 'lazy-ruff-only-check-region  'lazy-ruff-action "0.4.0")


;;; Internal state

(defvar lazy-ruff--last-check-output nil
  "Diagnostic output captured from the most recent `ruff check' run.")

(defvar lazy-ruff--interactive-p nil
  "Bound to non-nil by interactive entry points like DWIM.
Used to propagate interactivity to sub-commands for diagnostics.")

;;; Internal helpers

(defun lazy-ruff--read-stderr (stderr-file)
  "Read and return the trimmed contents of STDERR-FILE."
  (if (and stderr-file (file-exists-p stderr-file))
      (with-temp-buffer
        (insert-file-contents stderr-file)
        (string-trim (buffer-string)))
    ""))

(defun lazy-ruff--format-via-stdin (code filename)
  "Format CODE via stdin, using FILENAME for config resolution.
Passes FILENAME to ruff with `--stdin-filename' so that ruff walks
ancestor directories from that path to find pyproject.toml / ruff.toml.
Returns the formatted code as a string, or nil on failure."
  (let ((stderr-file (make-temp-file "lazy-ruff-stderr")))
    (unwind-protect
        (with-temp-buffer
          (insert code)
          (let* ((args (append (list "format")
                              lazy-ruff-format-args
                              (list "--stdin-filename"
                                    (or filename "stdin.py")
                                    "-")))
                 (exit-code
                  (condition-case err
                      (apply #'call-process-region
                             (point-min) (point-max)
                             lazy-ruff-executable
                             t                       ; delete input region
                             (list t stderr-file)    ; stdout → buffer, stderr → file
                             nil                     ; no redisplay
                             args)
                    (file-missing
                     (user-error "lazy-ruff: `%s' not found; see https://docs.astral.sh/ruff/installation/"
                                 lazy-ruff-executable))
                    (file-error
                     (user-error "lazy-ruff: %s" (error-message-string err))))))
            (if (zerop exit-code)
                (buffer-string)
              (let ((stderr (lazy-ruff--read-stderr stderr-file)))
                (message "lazy-ruff: format failed (exit %d)%s"
                         exit-code
                         (if (string-empty-p stderr) "" (format ": %s" stderr))))
              nil)))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file)))))

(defun lazy-ruff--process-via-tempfile (code filename action)
  "Run ruff on CODE using a temp file in the project directory.
The temp file is created near FILENAME so that ruff discovers
project config by walking ancestor directories.  ACTION is
`check', `format', or `both'.  Returns the processed code as a
string, or nil on failure."
  (let* ((dir (if filename
                  (file-name-directory filename)
                default-directory))
         (temp-file (condition-case nil
                        (make-temp-file
                         (expand-file-name ".lazy-ruff-" dir) nil ".py")
                      (file-error
                       (make-temp-file "lazy-ruff-" nil ".py"))))
         (stderr-file (make-temp-file "lazy-ruff-stderr"))
         (diag-buffer nil))
    (unwind-protect
        (progn
          (write-region code nil temp-file nil 'silent)
          (let ((ok t))
            (setq lazy-ruff--last-check-output nil)
            ;; --- ruff format (in-place, first) ---
            (when (memq action '(format both))
              (let* ((args (append (list "format")
                                  lazy-ruff-format-args
                                  (list temp-file)))
                     (exit-code
                      (condition-case err
                          (apply #'call-process
                                 lazy-ruff-executable
                                 nil
                                 (list nil stderr-file)
                                 nil
                                 args)
                        (file-missing
                         (user-error "lazy-ruff: `%s' not found; see https://docs.astral.sh/ruff/installation/"
                                     lazy-ruff-executable))
                        (file-error
                         (user-error "lazy-ruff: %s" (error-message-string err))))))
                (unless (zerop exit-code)
                  (let ((stderr (lazy-ruff--read-stderr stderr-file)))
                    (message "lazy-ruff: format failed (exit %d)%s"
                             exit-code
                             (if (string-empty-p stderr) "" (format ": %s" stderr))))
                  (setq ok nil))))
            ;; --- ruff check --fix (in-place, second) ---
            (when (and ok (memq action '(check both)))
              (setq diag-buffer (generate-new-buffer " *lazy-ruff-diag*"))
              (let* (;; Strip --silent / -s so diagnostics reach stdout.
                     (check-args (cl-remove-if
                                  (lambda (a) (member a '("--silent" "-s")))
                                  lazy-ruff-check-args))
                     (args (append (list "check")
                                  check-args
                                  (list temp-file)))
                     (exit-code
                      (condition-case err
                          (apply #'call-process
                                 lazy-ruff-executable
                                 nil                        ; no stdin file
                                 (list diag-buffer stderr-file)
                                 nil                        ; no redisplay
                                 args)
                        (file-missing
                         (user-error "lazy-ruff: `%s' not found; see https://docs.astral.sh/ruff/installation/"
                                     lazy-ruff-executable))
                        (file-error
                         (user-error "lazy-ruff: %s" (error-message-string err))))))
                (setq lazy-ruff--last-check-output
                      (with-current-buffer diag-buffer
                        (string-trim (buffer-string))))
                ;; Exit 0 = clean, 1 = unfixable violations remain (fine),
                ;; ≥ 2 = ruff internal error.
                (when (>= exit-code 2)
                  (let ((stderr (lazy-ruff--read-stderr stderr-file)))
                    (message "lazy-ruff: check failed (exit %d)%s"
                             exit-code
                             (if (string-empty-p stderr) "" (format ": %s" stderr))))
                  (setq ok nil))))
            ;; --- read back result ---
            (when ok
              (with-temp-buffer
                (insert-file-contents temp-file)
                (buffer-string)))))
      (when (file-exists-p temp-file)
        (delete-file temp-file))
      (when (file-exists-p stderr-file)
        (delete-file stderr-file))
      (when (buffer-live-p diag-buffer)
        (kill-buffer diag-buffer)))))

(defun lazy-ruff--process (code filename action)
  "Run ruff on CODE and return the result as a string, or nil.
FILENAME is the real file path, used for config resolution.
ACTION is `check', `format', or `both'.

When ACTION is `format', code is piped through ruff via
stdin/stdout (fast, no temp file).  When ACTION involves `check',
a temp file in the project directory is used because `ruff check
--fix' does not emit fixed code to stdout."
  (if (eq action 'format)
      (lazy-ruff--format-via-stdin code filename)
    (lazy-ruff--process-via-tempfile code filename action)))

(defun lazy-ruff--display-diagnostics (diagnostics)
  "Display DIAGNOSTICS in the *lazy-ruff* buffer.
If DIAGNOSTICS is empty or clean, hide the buffer if visible.
Reuses an existing window without resizing; only fits on first display."
  (let ((content (string-trim (or diagnostics ""))))
    (if (or (string-empty-p content)
            (string-match-p "\\`All checks passed" content))
        ;; Clean — dismiss diagnostics window.
        (let ((buf (get-buffer "*lazy-ruff*")))
          (when (and buf (get-buffer-window buf))
            (delete-windows-on buf)))
      ;; Violations found — update buffer content.
      (let ((existing-win (get-buffer-window "*lazy-ruff*")))
        (with-current-buffer (get-buffer-create "*lazy-ruff*")
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert content "\n"))
          (special-mode)
          (goto-char (point-min)))
        (unless existing-win
          ;; First display — create window and fit to content.
          (let ((max-h (max 5 (/ (window-height) 3))))
            (display-buffer "*lazy-ruff*"
                            `((display-buffer-reuse-window
                               display-buffer-below-selected)
                              (window-height . ,(lambda (win)
                                                  (fit-window-to-buffer
                                                   win max-h)))))))))))

(defun lazy-ruff--maybe-show-diagnostics (interactivep)
  "Display diagnostics from the last check run if appropriate.
INTERACTIVEP should be non-nil when the calling command was
invoked interactively.  Consults `lazy-ruff-show-diagnostics'."
  (when (and lazy-ruff-show-diagnostics
             (memq lazy-ruff-action '(check both))
             (or (eq lazy-ruff-show-diagnostics t)
                 interactivep))
    (lazy-ruff--display-diagnostics lazy-ruff--last-check-output)))


;;; Interactive commands

;;;###autoload
(defun lazy-ruff-lint-format-buffer ()
  "Format the current Python buffer using ruff.
Uses `replace-buffer-contents' to apply changes, preserving
markers, overlays, and point position."
  (interactive)
  (unless (derived-mode-p 'python-mode 'python-base-mode)
    (user-error "Only Python buffers can be formatted with ruff"))
  (let* ((interactivep (or lazy-ruff--interactive-p
                          (called-interactively-p 'interactive)))
         (code (buffer-string))
         (filename (buffer-file-name))
         (result (lazy-ruff--process code filename lazy-ruff-action)))
    (when result
      (if (string= code result)
          ;; No changes made — but are there remaining violations?
          (let ((has-violations
                 (and lazy-ruff--last-check-output
                      (let ((s (string-trim lazy-ruff--last-check-output)))
                        (and (not (string-empty-p s))
                             (not (string-match-p "\\`All checks passed" s)))))))
            (message "lazy-ruff: %s"
                     (if has-violations
                         "no auto-fixes applied, but lint violations remain (see *lazy-ruff*)"
                       "clean")))
        (let ((source (generate-new-buffer " *lazy-ruff-result*")))
          (unwind-protect
              (progn
                (with-current-buffer source
                  (insert result))
                (replace-buffer-contents source 1.0))
            (kill-buffer source))
          (message "lazy-ruff: applied")))
      (lazy-ruff--maybe-show-diagnostics interactivep))))

;;;###autoload
(defun lazy-ruff-lint-format-region ()
  "Format the selected region using ruff."
  (interactive)
  (unless (use-region-p)
    (user-error "No region selected"))
  (let* ((start (region-beginning))
         (end (region-end))
         (code (buffer-substring-no-properties start end))
         (filename (buffer-file-name))
         (result (lazy-ruff--process code filename lazy-ruff-action)))
    (when (and result (not (string= code result)))
      ;; ruff always ensures a trailing newline; strip it if the
      ;; original region did not end with one.
      (when (and (not (string-suffix-p "\n" code))
                 (string-suffix-p "\n" result))
        (setq result (substring result 0 -1)))
      (delete-region start end)
      (goto-char start)
      (insert result))))

;;;###autoload
(defun lazy-ruff-lint-format-block ()
  "Format a Python source block in Org mode using ruff.
Cursor position is restored after formatting."
  (interactive)
  (require 'org-element)
  (let ((interactivep (or lazy-ruff--interactive-p
                         (called-interactively-p 'interactive)))
        (initial-line (line-number-at-pos))
        (initial-column (current-column)))
    (let* ((element (org-element-context))
           (lang (org-element-property :language element))
           (code (org-element-property :value element))
           (content-start (save-excursion
                            (goto-char (org-element-property :begin element))
                            (search-forward (concat "#+BEGIN_SRC " lang))
                            (line-end-position)))
           (content-end (save-excursion
                          (goto-char (org-element-property :end element))
                          (search-backward "#+END_SRC")
                          (line-beginning-position))))
      (if (not (member lang lazy-ruff-org-src-languages))
          (message "lazy-ruff: source block language `%s' is not eligible" lang)
        (let* ((filename (buffer-file-name))
               (result (lazy-ruff--process code filename lazy-ruff-action)))
          (when (and result (not (string= code result)))
            (delete-region (1+ content-start) content-end)
            (goto-char (1+ content-start))
            (insert result))
          (lazy-ruff--maybe-show-diagnostics interactivep))))
    (goto-char (point-min))
    (forward-line (1- initial-line))
    (move-to-column initial-column)))

;;;###autoload
(defun lazy-ruff-lint-format-all-blocks ()
  "Format all eligible Python source blocks in the current Org buffer.
Blocks are processed bottom-to-top so that reformatting one block
does not invalidate the positions of earlier blocks.  Diagnostics
from all blocks are collected and shown together at the end."
  (interactive)
  (unless (eq major-mode 'org-mode)
    (user-error "Not in an Org buffer"))
  (require 'org-element)
  (let* ((user-show-diag lazy-ruff-show-diagnostics)
         ;; Suppress per-block diagnostics popups.
         (lazy-ruff-show-diagnostics nil)
         (positions nil)
         (count 0)
         (all-diag nil))
    ;; Collect start positions of eligible blocks.
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (block)
        (when (member (org-element-property :language block)
                      lazy-ruff-org-src-languages)
          (push (org-element-property :begin block) positions))))
    (if (null positions)
        (message "lazy-ruff: no eligible source blocks found")
      ;; Process bottom-to-top to keep positions stable.
      (dolist (pos (sort positions #'>))
        (save-excursion
          (goto-char pos)
          (lazy-ruff-lint-format-block)
          (setq count (1+ count))
          ;; Collect non-empty, non-clean diagnostics.
          (when (and lazy-ruff--last-check-output
                     (let ((s (string-trim lazy-ruff--last-check-output)))
                       (and (not (string-empty-p s))
                            (not (string-match-p "\\`All checks passed" s)))))
            (push lazy-ruff--last-check-output all-diag))))
      (message "lazy-ruff: formatted %d source block%s"
               count (if (= count 1) "" "s"))
      ;; Show accumulated diagnostics.
      (when (and user-show-diag
                 (memq lazy-ruff-action '(check both))
                 (or (eq user-show-diag t)
                     (called-interactively-p 'interactive))
                 all-diag)
        (lazy-ruff--display-diagnostics
         (mapconcat #'identity (nreverse all-diag) "\n\n"))))))

;;;###autoload
(defun lazy-ruff-lint-format-dwim ()
  "Dispatch to the appropriate ruff command based on context.
Checks for an active region first, then an Org source block,
then falls back to formatting the whole Python buffer."
  (interactive)
  (let ((lazy-ruff--interactive-p (called-interactively-p 'interactive)))
    (cond
     ((use-region-p)
      (lazy-ruff-lint-format-region))
     ((and (eq major-mode 'org-mode)
           (org-in-src-block-p))
      (lazy-ruff-lint-format-block))
     ((derived-mode-p 'python-mode 'python-base-mode)
      (lazy-ruff-lint-format-buffer))
     (t
      (message "lazy-ruff: not in a Python buffer or Org source block, and no region selected.")))))


;;; Minor modes

;;;###autoload
(define-minor-mode lazy-ruff-mode
  "Toggle automatic ruff formatting on save in the current buffer."
  :lighter " Lazy-Ruff"
  :global nil
  (if lazy-ruff-mode
      (add-hook 'before-save-hook #'lazy-ruff-lint-format-buffer nil t)
    (remove-hook 'before-save-hook #'lazy-ruff-lint-format-buffer t)))

;;;###autoload
(define-globalized-minor-mode lazy-ruff-global-mode lazy-ruff-mode
  (lambda ()
    (when (derived-mode-p 'python-mode 'python-base-mode)
      (lazy-ruff-mode 1))))

;;;###autoload
(define-obsolete-function-alias
  'lazy-ruff-mode-global-toggle 'lazy-ruff-global-mode "0.3.1")


(provide 'lazy-ruff)
;;; lazy-ruff.el ends here
