;;; buck2-commands.el --- Buck2 command dispatch and output buffers -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Interactive Buck2 commands, asynchronous process execution, and the
;; compilation mode used for Buck2 output.  Processes are started with
;; `make-process' and explicit argument lists; no command string is passed
;; through a shell.

;;; Code:

(require 'buck2-targets)
(require 'compile)
(require 'crm)
(require 'font-lock)
(require 'seq)
(require 'subr-x)

(defvar buck2-extra-args)
(defvar buck2-dwim-enabled)

(defvar buck2--prompt-extra-flags t
  "When non-nil, a prefix argument also prompts for extra Buck2 flags.
The Spacemacs prompt variants bind this to the user's prefix argument so
target-only prompts do not ask for flags.")

(defvar-local buck2--process nil
  "The Buck2 process associated with the current output buffer.")

(defvar buck2--last-command nil
  "The last interactive Buck2 invocation as (KIND . ARGS).")

(defface buck2-test-pass
  '((t :inherit success))
  "Face for passing Buck2 test result lines."
  :group 'buck2)

(defface buck2-test-fail
  '((t :inherit error))
  "Face for failing Buck2 test result lines."
  :group 'buck2)

(defface buck2-test-skip
  '((t :inherit warning))
  "Face for skipped Buck2 test result lines."
  :group 'buck2)

(defvar buck2-test-pass-face 'buck2-test-pass
  "Face used for passing Buck2 test result lines.")
(defvar buck2-test-fail-face 'buck2-test-fail
  "Face used for failing Buck2 test result lines.")
(defvar buck2-test-skip-face 'buck2-test-skip
  "Face used for skipped Buck2 test result lines.")

(defconst buck2--diagnostic-regexp
  (concat "^[ \t]*\\(?:\\[[^]\n]+\\][ \t]*\\)?"
          "-->[ \t]*\\([^:\n]+\\):\\([0-9]+\\):\\([0-9]+\\)")
  "Regexp matching a Buck2 diagnostic location line.
The groups are the file, line, and column.")

(add-to-list 'compilation-error-regexp-alist-alist
             (list 'buck2 buck2--diagnostic-regexp 1 2 3))

(defconst buck2--test-line-prefix
  (concat "^[ \t]*\\(?:\\[[^]\n]+\\][ \t]*\\)?"
          "\\(?:[^[:alnum:][:space:]]+[ \t]*\\)?")
  "Regexp matching an optional timestamp and status symbol before a result.")

;;;###autoload
(define-derived-mode buck2-compilation-mode compilation-mode "Buck2"
  "Major mode for Buck2 output buffers.
Buck2 diagnostic locations are navigable with `next-error', and test result
lines are highlighted by status."
  (setq-local compilation-error-regexp-alist '(buck2))
  (font-lock-add-keywords
   nil
   (list
    (list (concat buck2--test-line-prefix
                  "\\(?:PASS\\|Pass\\)\\b.*$")
          0 'buck2-test-pass-face 'prepend)
    (list (concat buck2--test-line-prefix
                  "\\(?:FAIL\\|Fail\\)\\b.*$")
          0 'buck2-test-fail-face 'prepend)
    (list (concat buck2--test-line-prefix
                  "\\(?:SKIP\\|Skip\\)\\b.*$")
          0 'buck2-test-skip-face 'prepend)
    (list "\\_<error\\_>:" 0 'compilation-error-face 'prepend)
    (list "\\_<warning\\_>:" 0 'compilation-warning-face 'prepend))))

(defun buck2--run (kind args)
  "Run the Buck2 executable with ARGS in a new output buffer.
KIND names the output buffer as *buck2-KIND*.  ARGS is the complete argument
list after the executable.  Return the output buffer."
  (let* ((executable (buck2--resolve-executable))
         (command (cons executable args))
         (directory (expand-file-name default-directory))
         (root (or (ignore-errors (buck2--project-root directory))
                   directory))
         (buffer (generate-new-buffer (format "*buck2-%s*" kind))))
    (with-current-buffer buffer
      (buck2-compilation-mode)
      ;; Use the project root so relative diagnostic paths resolve correctly.
      (setq default-directory root)
      (setq compilation--start-time (float-time))
      (let ((inhibit-read-only t))
        (insert (format "$ %s\n" (string-join command " ")))))
    (let ((process
           (let ((default-directory directory))
             (make-process
              :name (format "buck2-%s" kind)
              :buffer buffer
              :command command
              :connection-type 'pipe
              :coding 'utf-8-unix
              :noquery t
              :filter #'compilation-filter
              :sentinel #'compilation-sentinel))))
      (with-current-buffer buffer
        (setq-local buck2--process process)
        (add-to-list 'compilation-in-progress process)
        (compilation--update-in-progress-mode-line)
        (setq next-error-last-buffer buffer)
        (setq buck2--last-command (cons kind args))
        (display-buffer buffer)
        buffer))))

(defun buck2--parse-args (string)
  "Split STRING into an argument list, removing empty entries."
  (seq-remove #'string-empty-p (split-string-and-unquote string)))

(defun buck2--read-extra-args ()
  "Prompt for extra Buck2 flags and return them as an argument list."
  (buck2--parse-args (read-string "Extra Buck2 flags: ")))

(defun buck2--maybe-read-extra-args (prefix)
  "Prompt for extra Buck2 flags when PREFIX and prompts are enabled."
  (when (and prefix buck2--prompt-extra-flags)
    (buck2--read-extra-args)))

(defconst buck2--target-separator
  (propertize "[ \t,]+"
              'separator ","
              'description "comma- or space-separated targets")
  "Separator regexp for multiple Buck2 targets in prompts.")

(defun buck2--read-targets ()
  "Prompt for one or more Buck2 targets with completion.
Separate multiple targets with commas or whitespace."
  (let* ((default (ignore-errors (buck2-dwim-target)))
         (crm-separator buck2--target-separator)
         (package-prefix (buck2--buffer-package-target))
         (candidates (when package-prefix
                       (condition-case nil
                           (buck2--target-prompt-candidates package-prefix)
                         (error nil))))
         (prompt (if default
                     (format "Target(s) (default %s): " default)
                   "Target(s): "))
         (input (completing-read-multiple
                 prompt candidates nil nil nil nil default)))
    (or (seq-remove #'string-empty-p input)
        (user-error "No targets given"))))

(defun buck2--dwim-targets ()
  "Return DWIM targets for the current buffer.
Inside a rule, return its target.  In a BUCK file with no enclosing rule, use
the package targets: choose a single target directly, or prompt for target(s)
when several exist.  Fall back to the package target if targets cannot be
fetched.  Other buffers use the nearest package target."
  (if-let* ((target (buck2--rule-target-at-point)))
      (list target)
    (if (and buffer-file-name
             (buck2--buck-file-p buffer-file-name))
        (let* ((scope (buck2--buffer-package-target))
               (targets (and scope
                             (ignore-errors
                               (buck2--fetch-targets-sync scope)))))
          (cond
           ((= (length targets) 1) targets)
           ((> (length targets) 1) (buck2--read-targets))
           (t (list (buck2-dwim-target)))))
      (list (buck2-dwim-target)))))

(defun buck2--resolve-targets (prefix)
  "Resolve targets for a build/test/run command.
PREFIX is the raw prefix argument.  A prefix arg prompts for targets; a
non-empty region supplies target literals; otherwise DWIM is used when
`buck2-dwim-enabled' is non-nil.  Off-target in a BUCK file, DWIM chooses a
sole package target or prompts for target(s) when several exist."
  (cond
   (prefix
    (buck2--read-targets))
   ((use-region-p)
    (or (buck2--targets-in-region)
        (user-error "No Buck2 targets found in the region")))
   (buck2-dwim-enabled
    (buck2--dwim-targets))
   (t
    (buck2--read-targets))))

(defun buck2--single-target (prefix)
  "Resolve exactly one target, signalling an error for multiple targets."
  (let ((targets (buck2--resolve-targets prefix)))
    (if (cdr targets)
        (user-error "buck2-run accepts only one target: %s"
                    (string-join targets " "))
      (car targets))))

(defun buck2--command-args (subcommand extra-flags positionals)
  "Build Buck2 arguments for SUBCOMMAND.
EXTRA-FLAGS are prompted flags, POSITIONALS are the targets or expression.
`buck2-extra-args' are included for every invocation."
  (append (list subcommand) buck2-extra-args extra-flags positionals))

;;;###autoload
(defun buck2-build (&optional prefix)
  "Build Buck2 targets in a *buck2-build* buffer.
With PREFIX, prompt for targets and extra Buck2 flags.  Otherwise use the
active region or DWIM when `buck2-dwim-enabled' is non-nil.  In a BUCK file
with no rule at point, DWIM chooses the package's only target or prompts for
target(s) when several exist."
  (interactive "P")
  (let* ((targets (buck2--resolve-targets prefix))
         (extra (buck2--maybe-read-extra-args prefix))
         (args (buck2--command-args "build" extra targets)))
    (buck2--run "build" args)))

;;;###autoload
(defun buck2-test (&optional prefix)
  "Test Buck2 targets in a *buck2-test* buffer.
With PREFIX, prompt for targets and extra Buck2 flags.  Otherwise use the
active region or DWIM when `buck2-dwim-enabled' is non-nil.  In a BUCK file
with no rule at point, DWIM chooses the package's only target or prompts for
target(s) when several exist."
  (interactive "P")
  (let* ((targets (buck2--resolve-targets prefix))
         (extra (buck2--maybe-read-extra-args prefix))
         (args (buck2--command-args "test" extra targets)))
    (buck2--run "test" args)))

;;;###autoload
(defun buck2-run (&optional prefix)
  "Run a Buck2 target in a *buck2-run* buffer.
With PREFIX, prompt for the target and extra Buck2 flags.  Always prompt for
program arguments, which are passed after `--'.  Without PREFIX, use the
active region or DWIM; in a BUCK file with no rule at point, DWIM chooses the
package's only target or prompts for target(s) when several exist."
  (interactive "P")
  (let* ((target (buck2--single-target prefix))
         (extra (buck2--maybe-read-extra-args prefix))
         (program-args (buck2--parse-args
                        (read-string "Program arguments after --: ")))
         (args (append (buck2--command-args "run" extra (list target))
                       (when program-args
                         (cons "--" program-args)))))
    (buck2--run "run" args)))

;;;###autoload
(defun buck2-query (&optional prefix)
  "Run a Buck2 query expression in a *buck2-query* buffer.
Always prompt for the expression.  With PREFIX, also prompt for extra Buck2
flags."
  (interactive "P")
  (let ((expression (read-string "Buck2 query expression: ")))
    (when (string-empty-p expression)
      (user-error "Query expression cannot be empty"))
    (let* ((extra (buck2--maybe-read-extra-args prefix))
           (args (buck2--command-args "query" extra (list expression))))
      (buck2--run "query" args))))

(defun buck2--targets-buffer-fill (buffer pattern targets error)
  "Fill BUFFER with targets for PATTERN or ERROR."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Targets for %s\n" pattern))
        (cond
         (error (insert (format "Error: %s\n" error)))
         (targets (dolist (target targets)
                    (insert target "\n")))
         (t (insert "No targets found.\n")))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))))

(defun buck2--list-targets (pattern)
  "Fetch and display Buck2 targets for PATTERN in a new buffer."
  (let* ((root (or (ignore-errors (buck2--project-root default-directory))
                   (expand-file-name default-directory)))
         (buffer (generate-new-buffer "*buck2-targets*")))
    (with-current-buffer buffer
      (buck2-compilation-mode)
      (setq default-directory root)
      (let ((inhibit-read-only t))
        (insert (format "Fetching Buck2 targets for %s...\n" pattern))))
    (display-buffer buffer)
    (setq buck2--last-command
          (list "targets" pattern buck2-extra-args))
    (condition-case err
        (buck2--fetch-targets
         pattern
         (lambda (targets error)
           (buck2--targets-buffer-fill
            buffer pattern targets error))
         t)
      (error
       (buck2--targets-buffer-fill
        buffer pattern nil (error-message-string err))))
    buffer))

;;;###autoload
(defun buck2-targets (&optional prefix)
  "List Buck2 targets for the current package in a *buck2-targets* buffer.
With PREFIX, prompt for another package or target pattern.  With an active
region, prefer a Buck2 target literal in the region, or use the region text
as the pattern."
  (interactive "P")
  (let ((default (ignore-errors (buck2--buffer-package-pattern))))
    (let ((pattern
           (cond
            ((use-region-p)
             (or (car (buck2--targets-in-region))
                 (string-trim (buffer-substring-no-properties
                               (region-beginning) (region-end)))))
            (prefix
             (read-string (format "Buck2 target pattern%s: "
                                  (if default
                                      (format " (default %s)" default)
                                    ""))
                          nil nil default))
            (t
             (or default
                 (user-error "Cannot determine the current Buck2 package"))))))
      (when (or (null pattern) (string-empty-p pattern))
        (user-error "No Buck2 target pattern given"))
      (buck2--list-targets pattern))))

;;;###autoload
(defun buck2-clean (&optional prefix)
  "Run `buck2 clean' in a *buck2-clean* buffer.
With PREFIX, prompt for extra Buck2 flags."
  (interactive "P")
  (buck2--run "clean"
              (buck2--command-args "clean"
                                   (buck2--maybe-read-extra-args prefix)
                                   nil)))

;;;###autoload
(defun buck2-kill (&optional prefix)
  "Run `buck2 kill' in a *buck2-kill* buffer.
With PREFIX, prompt for extra Buck2 flags."
  (interactive "P")
  (buck2--run "kill"
              (buck2--command-args "kill"
                                   (buck2--maybe-read-extra-args prefix)
                                   nil)))

;;;###autoload
(defun buck2-last-command (&optional _prefix)
  "Re-run the last Buck2 invocation with the same arguments."
  (interactive "P")
  (unless buck2--last-command
    (user-error "No Buck2 command has been run yet"))
  (let ((kind (car buck2--last-command))
        (args (cdr buck2--last-command)))
    (if (equal kind "targets")
        (let ((buck2-extra-args (nth 1 args)))
          (buck2--list-targets (car args)))
      (buck2--run kind args))))

(provide 'buck2-commands)

;;; buck2-commands.el ends here
