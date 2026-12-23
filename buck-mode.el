;;; buck-mode.el --- Buck2 command support -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; URL: https://github.com/Dietr1ch/buck-mode
;; Keywords: build tools, languages
;; Package-Requires: ((emacs "30.1"))
;; Version: 0.2.2

;;; Commentary:

;; Main entry point for Buck2 support: customization, the Buck2 minor mode,
;; its keymap, and auto-mode associations.  Command implementations live in
;; buck-commands.el; target discovery and DWIM live in buck-targets.el.

;;; Code:

(require 'buck-starlark-mode)

(declare-function buck-build "buck-commands" (&optional arg))
(declare-function buck-test "buck-commands" (&optional arg))
(declare-function buck-run "buck-commands" (&optional arg))
(declare-function buck-query "buck-commands" (&optional arg))
(declare-function buck-targets "buck-commands" (&optional arg))
(declare-function buck-clean "buck-commands" (&optional arg))
(declare-function buck-kill "buck-commands" (&optional arg))
(declare-function buck-last-command "buck-commands" (&optional arg))
(declare-function buck-completion-at-point "buck-targets" ())

(defgroup buck nil
  "Editing and command support for the Buck2 build system."
  :group 'tools
  :link '(url-link "https://buck2.build/"))

(defcustom buck-executable "buck2"
  "The Buck2 executable to invoke."
  :type 'string
  :group 'buck)

(defcustom buck-extra-args nil
  "Extra arguments passed to every Buck2 invocation."
  :type '(repeat string)
  :group 'buck)

(defcustom buck-dwim-enabled t
  "When non-nil, use the DWIM target for commands without a prefix arg.
See `buck-dwim-target' for the resolution rules."
  :type 'boolean
  :group 'buck)

(defcustom buck-target-cache-ttl 60
  "Number of seconds that target completion candidates remain fresh."
  :type 'integer
  :group 'buck)

(defcustom buck-command-timeout 5
  "Maximum seconds to wait for a synchronous Buck2 query.
For example, this bounds target prompt completion when no cached targets
are available."
  :type 'integer
  :group 'buck)

(defun buck--source-file ()
  "Return the buck-mode source file, or nil if unavailable."
  (let* ((loaded (or (symbol-file 'buck-mode-version 'defun)
                     (locate-library "buck-mode")))
         (source (cond
                  ((and loaded (string-match-p "\\.el\\'" loaded))
                   loaded)
                  ((and loaded (string-match-p "\\.elc\\'" loaded))
                   (let ((candidate (concat (substring loaded 0 -4) ".el")))
                     (and (file-exists-p candidate) candidate))))))
    (or (and source (file-exists-p source) source)
        (locate-library "buck-mode.el"))))

(defun buck--source-version ()
  "Return the Version header of the loaded buck-mode source, or nil."
  (when-let* ((file (buck--source-file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (save-match-data
        (when (re-search-forward
               "^;;+[ \t]*Version:[ \t]*\\([^ \t\n]+\\)" nil t)
          (match-string 1))))))

(defun buck--package-version ()
  "Return the installed package version from package metadata, or nil."
  (and (fboundp 'package-get-version)
       (let ((buffer-file-name nil))
         (ignore-errors (package-get-version)))))

;;;###autoload
(defun buck-mode-version (&optional message)
  "Return the version of `buck-mode'.
Interactively, or when MESSAGE is non-nil, display the version and the
library file that provides it.  The source Version header is authoritative;
the installed package version is included when it differs."
  (interactive)
  (let* ((source-version (buck--source-version))
         (package-version (buck--package-version))
         (version (or source-version package-version))
         (library (or (symbol-file 'buck-mode-version 'defun)
                      (locate-library "buck-mode"))))
    (when (or message (called-interactively-p 'interactive))
      (message "buck-mode %s%s%s"
               (or version "version unknown")
               (if (and source-version package-version
                        (not (equal source-version package-version)))
                   (format " (installed package version %s)"
                           package-version)
                 "")
               (if library (format " (%s)" library) "")))
    version))

(defvar buck-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "b") #'buck-build)
    (define-key map (kbd "t") #'buck-test)
    (define-key map (kbd "r") #'buck-run)
    (define-key map (kbd "q") #'buck-query)
    (define-key map (kbd "d") #'buck-targets)
    (define-key map (kbd "c") #'buck-clean)
    (define-key map (kbd "k") #'buck-kill)
    (define-key map (kbd "l") #'buck-last-command)
    map)
  "Keymap for Buck2 commands, installed under `buck-keymap-prefix'.")

(defvar buck-mode-map (make-sparse-keymap)
  "Keymap for `buck-mode'.")

(defvar buck--installed-keymap-prefix nil
  "The prefix currently bound in `buck-mode-map', if any.")

(defvar buck-keymap-prefix)

(defun buck--install-keymap-prefix ()
  "Bind `buck-keymap-prefix' to `buck-command-map' in `buck-mode-map'."
  (when (and buck--installed-keymap-prefix
             (not (equal buck--installed-keymap-prefix
                         buck-keymap-prefix)))
    (define-key buck-mode-map
                (kbd buck--installed-keymap-prefix) nil))
  (define-key buck-mode-map (kbd buck-keymap-prefix) buck-command-map)
  (setq buck--installed-keymap-prefix buck-keymap-prefix))

(defcustom buck-keymap-prefix "C-c b"
  "Key prefix for Buck2 commands in `buck-mode-map'."
  :type 'string
  :group 'buck
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (boundp 'buck-command-map)
           (buck--install-keymap-prefix))))

(buck--install-keymap-prefix)

;;;###autoload
(define-minor-mode buck-mode
  "Minor mode providing Buck2 commands for Starlark and BUCK buffers.
The commands are bound under `buck-keymap-prefix', which defaults to
the `C-c b' prefix."
  :lighter " Buck2"
  :keymap buck-mode-map
  :group 'buck
  (if buck-mode
      (add-hook 'completion-at-point-functions
                #'buck-completion-at-point 0 :local)
    (remove-hook 'completion-at-point-functions
                 #'buck-completion-at-point :local)))

;;;###autoload
(add-to-list 'auto-mode-alist
             (cons (rx ?/ (or "BUCK" "TARGETS") eos)
                   #'buck-starlark-mode))

;;;###autoload
(add-to-list 'auto-mode-alist
             (cons (rx ?. (or "buck" "bzl" "star") eos)
                   #'buck-starlark-mode))

;;;###autoload
(add-to-list 'magic-mode-alist
             (cons (rx bol "#!" (* nonl) "starlark" (* nonl) eol)
                   #'buck-starlark-mode))

;;;###autoload
(add-to-list 'major-mode-remap-defaults
             '(starlark-mode . buck-starlark-mode))

;;;###autoload
(add-hook 'buck-starlark-mode-hook #'buck-mode)

(require 'buck-commands)

(provide 'buck-mode)

;;; buck-mode.el ends here
