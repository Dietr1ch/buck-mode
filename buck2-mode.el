;;; buck2-mode.el --- Buck2 command support -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; URL: https://github.com/Dietr1ch/buck-mode
;; Keywords: build tools, languages
;; Package-Requires: ((emacs "30.1"))
;; Version: 0.1.3

;;; Commentary:

;; Main entry point for Buck2 support: customization, the Buck2 minor mode,
;; its keymap, and auto-mode associations.  Command implementations live in
;; buck2-commands.el; target discovery and DWIM live in buck2-targets.el.

;;; Code:

(require 'buck2-starlark-mode)

(declare-function buck2-build "buck2-commands" (&optional arg))
(declare-function buck2-test "buck2-commands" (&optional arg))
(declare-function buck2-run "buck2-commands" (&optional arg))
(declare-function buck2-query "buck2-commands" (&optional arg))
(declare-function buck2-targets "buck2-commands" (&optional arg))
(declare-function buck2-clean "buck2-commands" (&optional arg))
(declare-function buck2-kill "buck2-commands" (&optional arg))
(declare-function buck2-last-command "buck2-commands" (&optional arg))
(declare-function buck2-completion-at-point "buck2-targets" ())

(defgroup buck2 nil
  "Editing and command support for the Buck2 build system."
  :group 'tools
  :link '(url-link "https://buck2.build/"))

(defcustom buck2-executable "buck2"
  "The Buck2 executable to invoke."
  :type 'string
  :group 'buck2)

(defcustom buck2-extra-args nil
  "Extra arguments passed to every Buck2 invocation."
  :type '(repeat string)
  :group 'buck2)

(defcustom buck2-dwim-enabled t
  "When non-nil, use the DWIM target for commands without a prefix arg.
See `buck2-dwim-target' for the resolution rules."
  :type 'boolean
  :group 'buck2)

(defcustom buck2-target-cache-ttl 60
  "Number of seconds that target completion candidates remain fresh."
  :type 'integer
  :group 'buck2)

(defcustom buck2-command-timeout 5
  "Maximum seconds to wait for a synchronous Buck2 query.
For example, this bounds target prompt completion when no cached targets
are available."
  :type 'integer
  :group 'buck2)

(defun buck2--library-version ()
  "Return the version recorded for the loaded buck2-mode library."
  (or (and (fboundp 'package-get-version)
           (let ((buffer-file-name nil))
             (ignore-errors (package-get-version))))
      (when-let* ((file (locate-library "buck2-mode.el")))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (save-match-data
            (when (re-search-forward
                   "^;;+[ \t]*Version:[ \t]*\\([^ \t\n]+\\)" nil t)
              (match-string 1)))))))

;;;###autoload
(defun buck2-version (&optional message)
  "Return the version of `buck2-mode'.
Interactively, or when MESSAGE is non-nil, display the version and the
library file that provides it."
  (interactive)
  (let* ((version (buck2--library-version))
         (library (or (symbol-file 'buck2-version 'defun)
                      (locate-library "buck2-mode"))))
    (when (or message (called-interactively-p 'interactive))
      (message "buck2-mode %s%s"
               (or version "version unknown")
               (if library (format " (%s)" library) "")))
    version))

(defvar buck2-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "b") #'buck2-build)
    (define-key map (kbd "t") #'buck2-test)
    (define-key map (kbd "r") #'buck2-run)
    (define-key map (kbd "q") #'buck2-query)
    (define-key map (kbd "d") #'buck2-targets)
    (define-key map (kbd "c") #'buck2-clean)
    (define-key map (kbd "k") #'buck2-kill)
    (define-key map (kbd "l") #'buck2-last-command)
    map)
  "Keymap for Buck2 commands, installed under `buck2-keymap-prefix'.")

(defvar buck2-mode-map (make-sparse-keymap)
  "Keymap for `buck2-mode'.")

(defvar buck2--installed-keymap-prefix nil
  "The prefix currently bound in `buck2-mode-map', if any.")

(defvar buck2-keymap-prefix)

(defun buck2--install-keymap-prefix ()
  "Bind `buck2-keymap-prefix' to `buck2-command-map' in `buck2-mode-map'."
  (when (and buck2--installed-keymap-prefix
             (not (equal buck2--installed-keymap-prefix
                         buck2-keymap-prefix)))
    (define-key buck2-mode-map
                (kbd buck2--installed-keymap-prefix) nil))
  (define-key buck2-mode-map (kbd buck2-keymap-prefix) buck2-command-map)
  (setq buck2--installed-keymap-prefix buck2-keymap-prefix))

(defcustom buck2-keymap-prefix "C-c b"
  "Key prefix for Buck2 commands in `buck2-mode-map'."
  :type 'string
  :group 'buck2
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (boundp 'buck2-command-map)
           (buck2--install-keymap-prefix))))

(buck2--install-keymap-prefix)

;;;###autoload
(define-minor-mode buck2-mode
  "Minor mode providing Buck2 commands for Starlark and BUCK buffers.
The commands are bound under `buck2-keymap-prefix', which defaults to
the `C-c b' prefix."
  :lighter " Buck2"
  :keymap buck2-mode-map
  :group 'buck2
  (if buck2-mode
      (add-hook 'completion-at-point-functions
                #'buck2-completion-at-point 0 :local)
    (remove-hook 'completion-at-point-functions
                 #'buck2-completion-at-point :local)))

;;;###autoload
(add-to-list 'auto-mode-alist
             (cons (rx ?/ (or "BUCK" "TARGETS") eos)
                   #'buck2-starlark-mode))

;;;###autoload
(add-to-list 'auto-mode-alist
             (cons (rx ?. (or "buck" "bzl" "star") eos)
                   #'buck2-starlark-mode))

;;;###autoload
(add-to-list 'magic-mode-alist
             (cons (rx bol "#!" (* nonl) "starlark" (* nonl) eol)
                   #'buck2-starlark-mode))

;;;###autoload
(add-to-list 'major-mode-remap-defaults
             '(starlark-mode . buck2-starlark-mode))

;;;###autoload
(add-hook 'buck2-starlark-mode-hook #'buck2-mode)

(require 'buck2-commands)

(provide 'buck2-mode)

;;; buck2-mode.el ends here
