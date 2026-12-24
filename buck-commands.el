;;; buck-commands.el --- Buck2 command dispatch and output buffers -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Interactive Buck2 commands, asynchronous process execution, and the
;; compilation mode used for Buck2 output.  Processes are started with
;; `make-process' and explicit argument lists; no command string is passed
;; through a shell.

;;; Code:

(require 'buck-custom)
(require 'buck-targets)
(require 'compile)
(require 'crm)
(require 'font-lock)
(require 'seq)
(require 'subr-x)

(defvar buck--prompt-extra-flags t
  "When non-nil, a prefix argument also prompts for extra Buck2 flags.
The Spacemacs prompt variants bind this to the user's prefix argument so
target-only prompts do not ask for flags.")

(defvar-local buck--process nil
  "The Buck2 process associated with the current output buffer.")

(defvar buck--last-command nil
  "The last interactive Buck2 invocation as (KIND . ARGS).")

(defvar crm-completion-table)
(defvar helm-comp-read-use-marked)

(defface buck-test-pass
  '((t :inherit success))
  "Face for passing Buck2 test result lines."
  :group 'buck)

(defface buck-test-fail
  '((t :inherit error))
  "Face for failing Buck2 test result lines."
  :group 'buck)

(defface buck-test-skip
  '((t :inherit warning))
  "Face for skipped Buck2 test result lines."
  :group 'buck)

(defvar buck-test-pass-face 'buck-test-pass
  "Face used for passing Buck2 test result lines.")
(defvar buck-test-fail-face 'buck-test-fail
  "Face used for failing Buck2 test result lines.")
(defvar buck-test-skip-face 'buck-test-skip
  "Face used for skipped Buck2 test result lines.")

(defconst buck--diagnostic-regexp
  (concat "^[ \t]*\\(?:\\[[^]\n]+\\][ \t]*\\)?"
          "-->[ \t]*\\([^:\n]+\\):\\([0-9]+\\):\\([0-9]+\\)")
  "Regexp matching a Buck2 diagnostic location line.
The groups are the file, line, and column.")

(add-to-list 'compilation-error-regexp-alist-alist
             (list 'buck buck--diagnostic-regexp 1 2 3))

(defconst buck--test-line-prefix
  (concat "^[ \t]*\\(?:\\[[^]\n]+\\][ \t]*\\)?"
          "\\(?:[^[:alnum:][:space:]]+[ \t]*\\)?")
  "Regexp matching an optional timestamp and status symbol before a result.")

;;;###autoload
(define-derived-mode buck-compilation-mode compilation-mode "Buck2"
  "Major mode for Buck2 output buffers.
Buck2 diagnostic locations are navigable with `next-error', and test result
lines are highlighted by status."
  (setq-local compilation-error-regexp-alist '(buck))
  (font-lock-add-keywords
   nil
   (list
    (list (concat buck--test-line-prefix
                  "\\(?:PASS\\|Pass\\)\\b.*$")
          0 'buck-test-pass-face 'prepend)
    (list (concat buck--test-line-prefix
                  "\\(?:FAIL\\|Fail\\)\\b.*$")
          0 'buck-test-fail-face 'prepend)
    (list (concat buck--test-line-prefix
                  "\\(?:SKIP\\|Skip\\)\\b.*$")
          0 'buck-test-skip-face 'prepend)
    (list "\\_<error\\_>:" 0 'compilation-error-face 'prepend)
    (list "\\_<warning\\_>:" 0 'compilation-warning-face 'prepend))))

(defun buck--run (kind args)
  "Run the Buck2 executable with ARGS in a new output buffer.
KIND names the output buffer as *buck-KIND*.  ARGS is the complete argument
list after the executable.  Return the output buffer."
  (let* ((executable (buck--resolve-executable))
         (command (cons executable args))
         (directory (expand-file-name default-directory))
         (root (or (ignore-errors (buck--project-root directory))
                   directory))
         (buffer (generate-new-buffer (format "*buck-%s*" kind))))
    (with-current-buffer buffer
      (buck-compilation-mode)
      ;; Use the project root so relative diagnostic paths resolve correctly.
      (setq default-directory root)
      (setq compilation--start-time (float-time))
      (let ((inhibit-read-only t))
        (insert (format "$ %s\n" (string-join command " ")))))
    (let ((process
           (let ((default-directory directory))
             (make-process
              :name (format "buck-%s" kind)
              :buffer buffer
              :command command
              :connection-type 'pipe
              :coding 'utf-8-unix
              :noquery t
              :filter #'compilation-filter
              :sentinel #'compilation-sentinel))))
      (with-current-buffer buffer
        (setq-local buck--process process)
        (add-to-list 'compilation-in-progress process)
        (compilation--update-in-progress-mode-line)
        (setq next-error-last-buffer buffer)
        (setq buck--last-command (cons kind args))
        (display-buffer buffer)
        buffer))))

(defun buck--parse-args (string)
  "Split STRING into an argument list, removing empty entries."
  (seq-remove #'string-empty-p (split-string-and-unquote string)))

(defun buck--read-extra-args ()
  "Prompt for extra Buck2 flags and return them as an argument list."
  (buck--parse-args (read-string "Extra Buck2 flags: ")))

(defun buck--maybe-read-extra-args (prefix)
  "Prompt for extra Buck2 flags when PREFIX and prompts are enabled."
  (when (and prefix buck--prompt-extra-flags)
    (buck--read-extra-args)))

(defconst buck--target-separator
  (propertize "[ \t,]+"
              'separator ","
              'description "comma- or space-separated targets")
  "Separator regexp for multiple Buck2 targets in prompts.")

(defun buck--helm-completing-read-p ()
  "Return non-nil when Helm handles `completing-read'."
  (and (bound-and-true-p helm-mode)
       (advice-function-member-p 'helm--completing-read-default
                                 completing-read-function)))

(defun buck--target-input-list (input)
  "Return target strings parsed from INPUT.
INPUT is a string or a list of strings returned by a completion frontend."
  (let ((items (if (listp input) input (list input))))
    (seq-mapcat (lambda (item)
                  (when (stringp item)
                    (split-string item buck--target-separator t)))
                items)))

(defun buck--read-target-input (prompt candidates default multiple)
  "Read target input for PROMPT from CANDIDATES with DEFAULT.
When MULTIPLE is non-nil and Helm handles completion, enable Helm marking
so several candidates can be selected.  Return a list of target strings."
  (if (and multiple (buck--helm-completing-read-p))
      (let ((helm-comp-read-use-marked t))
        (buck--target-input-list
         (completing-read prompt candidates nil nil nil nil default)))
    (completing-read-multiple prompt candidates nil nil nil nil default)))

(defun buck--read-targets (&optional kind)
  "Prompt for one or more Buck2 targets with package completion.
KIND is `build', `test', or `run'; test prompts offer test targets.  The
candidate list is package-wide rather than focused on the rule at point.
Build and test prompts include and default to `:' for the package target and
also offer `...' for the recursive package pattern; run prompts default to
the sole binary target when there is one.  Target candidates use
package-relative shorthands for fuzzy matching and are expanded to
cell-qualified labels before returning.  Separate multiple targets with
commas or whitespace."
  (let* ((crm-separator buck--target-separator)
         (package-prefix (buck--buffer-package-target))
         (package-candidates
          (when (and package-prefix (memq kind '(build test)))
            (list ":" "...")))
         (candidates
          (let ((candidates (when package-prefix
                              (condition-case nil
                                  (buck--target-prompt-candidates
                                   package-prefix kind)
                                (error nil)))))
            (if package-candidates
                (append package-candidates
                        (seq-remove (lambda (candidate)
                                      (member candidate package-candidates))
                                    candidates))
              candidates)))
         (default
          (cond
           ((memq kind '(build test)) (and package-prefix ":"))
           ((eq kind 'run)
            (let ((targets
                   (and package-prefix
                        (seq-filter
                         (lambda (candidate)
                           (string-prefix-p ":" candidate))
                         candidates))))
              (when (= (length targets) 1)
                (car targets))))))
         ;; `completing-read-multiple' stores its collection in the
         ;; minibuffer-local `crm-completion-table'.  Completion frontends
         ;; such as Helm can evaluate the CRM collection function before that
         ;; binding is installed, so bind the table dynamically as well.
         (crm-completion-table candidates)
         (prompt (if default
                     (format "Target(s) (default %s): " default)
                   "Target(s): "))
         (input (buck--read-target-input
                 prompt candidates default (not (eq kind 'run)))))
    (or (seq-remove #'string-empty-p
                    (mapcar (lambda (target)
                              (buck--expand-target-shorthand
                               package-prefix target))
                            input))
        (user-error "No targets given"))))

(defun buck--dwim-targets (&optional kind)
  "Return DWIM targets for the current buffer.
Inside a rule, return its target.  In a BUCK file with no enclosing rule,
build and test use the package target (all targets or all tests).  Run uses
the package's sole binary target, or prompts; other commands use the package
targets relevant to KIND.  Other buffers use the nearest package target."
  (if-let* ((target (buck--rule-target-at-point)))
      (list target)
    (if (and buffer-file-name
             (buck--buck-file-p buffer-file-name))
        (if (memq kind '(build test))
            (list (buck-dwim-target))
          (let* ((scope (buck--buffer-package-target))
                 (targets (and scope
                               (ignore-errors
                                 (buck--target-prompt-targets scope kind)))))
            (cond
             ((= (length targets) 1) targets)
             ((or (eq kind 'run) (> (length targets) 1))
              (buck--read-targets kind))
             (t (list (buck-dwim-target))))))
      (list (buck-dwim-target)))))

(defun buck--resolve-targets (prefix &optional kind)
  "Resolve targets for a build/test/run command.
PREFIX is the raw prefix argument.  A prefix arg prompts for targets; a
non-empty region supplies target literals; otherwise DWIM is used when
`buck-dwim-enabled' is non-nil.  Off-target in a BUCK file, build and test
use the package target; run uses a sole binary target or prompts, and other
commands choose a sole package target or prompt for target(s) when several
exist.  KIND selects command-relevant prompt candidates."
  (cond
   (prefix
    (buck--read-targets kind))
   ((use-region-p)
    (or (buck--targets-in-region)
        (user-error "No Buck2 targets found in the region")))
   (buck-dwim-enabled
    (buck--dwim-targets kind))
   (t
    (buck--read-targets kind))))

(defun buck--single-target (prefix &optional kind)
  "Resolve exactly one target, signalling an error for multiple targets."
  (let ((targets (buck--resolve-targets prefix kind)))
    (if (cdr targets)
        (user-error "buck-run accepts only one target: %s"
                    (string-join targets " "))
      (car targets))))

(defun buck--command-args (subcommand extra-flags positionals)
  "Build Buck2 arguments for SUBCOMMAND.
EXTRA-FLAGS are prompted flags, POSITIONALS are the targets or expression.
`buck-extra-args' are included for every invocation."
  (append (list subcommand) buck-extra-args extra-flags positionals))

;;;###autoload
(defun buck-build (&optional prefix)
  "Build Buck2 targets in a *buck-build* buffer.
With PREFIX, prompt for package targets and extra Buck2 flags.  Otherwise use
the active region or DWIM when `buck-dwim-enabled' is non-nil.  In a BUCK file
with no rule at point, DWIM uses the package target, which builds all targets
in the package."
  (interactive "P")
  (let* ((targets (buck--resolve-targets prefix 'build))
         (extra (buck--maybe-read-extra-args prefix))
         (args (buck--command-args "build" extra targets)))
    (buck--run "build" args)))

;;;###autoload
(defun buck-test (&optional prefix)
  "Test Buck2 targets in a *buck-test* buffer.
With PREFIX, prompt for test targets and extra Buck2 flags.  Otherwise use the
active region or DWIM when `buck-dwim-enabled' is non-nil.  In a BUCK file
with no rule at point, DWIM uses the package target, which tests all targets
in the package."
  (interactive "P")
  (let* ((targets (buck--resolve-targets prefix 'test))
         (extra (buck--maybe-read-extra-args prefix))
         (args (buck--command-args "test" extra targets)))
    (buck--run "test" args)))

;;;###autoload
(defun buck-run (&optional prefix)
  "Run a Buck2 target in a *buck-run* buffer.
With PREFIX, prompt for a target, extra Buck2 flags, and program arguments,
which are passed after `--'.  Without PREFIX, use the active region or DWIM;
in a BUCK file with no rule at point, DWIM uses the package's sole binary
target or prompts for a target."
  (interactive "P")
  (let* ((target (buck--single-target prefix 'run))
         (extra (buck--maybe-read-extra-args prefix))
         (program-args (when prefix
                         (buck--parse-args
                          (read-string "Program arguments after --: "))))
         (args (append (buck--command-args "run" extra (list target))
                       (when program-args
                         (cons "--" program-args)))))
    (buck--run "run" args)))

;;;###autoload
(defun buck-query (&optional prefix)
  "Run a Buck2 uquery expression in a *buck-query* buffer.
Always prompt for the expression.  With PREFIX, also prompt for extra Buck2
flags."
  (interactive "P")
  (let ((expression (read-string "Buck2 query expression: ")))
    (when (string-empty-p expression)
      (user-error "Query expression cannot be empty"))
    (let* ((extra (buck--maybe-read-extra-args prefix))
           (args (buck--command-args "uquery" extra (list expression))))
      (buck--run "query" args))))

(defun buck--targets-buffer-fill (buffer pattern targets error)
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

(defun buck--list-targets (pattern)
  "Fetch and display Buck2 targets for PATTERN in a new buffer."
  (let* ((root (or (ignore-errors (buck--project-root default-directory))
                   (expand-file-name default-directory)))
         (buffer (generate-new-buffer "*buck-targets*")))
    (with-current-buffer buffer
      (buck-compilation-mode)
      (setq default-directory root)
      (let ((inhibit-read-only t))
        (insert (format "Fetching Buck2 targets for %s...\n" pattern))))
    (display-buffer buffer)
    (setq buck--last-command
          (list "targets" pattern buck-extra-args))
    (condition-case err
        (buck--fetch-targets
         pattern
         (lambda (targets _kinds error)
           (buck--targets-buffer-fill
            buffer pattern targets error)))
      (error
       (buck--targets-buffer-fill
        buffer pattern nil (error-message-string err))))
    buffer))

;;;###autoload
(defun buck-targets (&optional prefix)
  "List Buck2 targets for the current package in a *buck-targets* buffer.
With PREFIX, prompt for another package or target pattern.  With an active
region, prefer a Buck2 target literal in the region, or use the region text
as the pattern."
  (interactive "P")
  (let ((default (ignore-errors (buck--buffer-package-pattern))))
    (let ((pattern
           (cond
            ((use-region-p)
             (or (car (buck--targets-in-region))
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
      (buck--list-targets pattern))))

;;;###autoload
(defun buck-clean (&optional prefix)
  "Run `buck2 clean' in a *buck-clean* buffer.
With PREFIX, prompt for extra Buck2 flags."
  (interactive "P")
  (buck--run "clean"
              (buck--command-args "clean"
                                   (buck--maybe-read-extra-args prefix)
                                   nil)))

;;;###autoload
(defun buck-kill (&optional prefix)
  "Run `buck2 kill' in a *buck-kill* buffer.
With PREFIX, prompt for extra Buck2 flags."
  (interactive "P")
  (buck--run "kill"
              (buck--command-args "kill"
                                   (buck--maybe-read-extra-args prefix)
                                   nil)))

;;;###autoload
(defun buck-last-command (&optional _prefix)
  "Re-run the last Buck2 invocation with the same arguments."
  (interactive "P")
  (unless buck--last-command
    (user-error "No Buck2 command has been run yet"))
  (let ((kind (car buck--last-command))
        (args (cdr buck--last-command)))
    (if (equal kind "targets")
        (let ((buck-extra-args (nth 1 args)))
          (buck--list-targets (car args)))
      (buck--run kind args))))

(provide 'buck-commands)

;;; buck-commands.el ends here
