;;; buck-targets.el --- Target discovery and DWIM for Buck2 -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Target labels, DWIM resolution, region target extraction, asynchronous
;; target discovery, and completion-at-point for buck-mode.  The interactive
;; listing command builds on this file.

;;; Code:

(require 'buck-custom)
(require 'seq)
(require 'subr-x)
(require 'json)

(declare-function completion-at-point "minibuffer" ())

(defconst buck--build-file-names '("BUCK" "TARGETS")
  "File names that identify a Buck2 package directory.")

(defconst buck--target-literal-regexp
  (rx (or (seq (? (seq (+ (or word ?+ ?-)) "//"))
               "//" (* (or word ?. ?/ ?-)) ":"
               (* (or word ?+ ?. ?-)))
          (seq ":" (+ (or word ?+ ?. ?-)))))
  "Regexp matching a Buck2 target literal.")

(defconst buck--target-attributes
  '("deps" "exported_deps" "data" "resources" "visibility"
    "target_compatible_with" "exec_compatible_with")
  "Attributes whose list values contain Buck2 target labels.")

(defvar buck--target-fetches (make-hash-table :test 'equal)
  "In-flight Buck2 target fetches, keyed by (PROJECT-ROOT . SCOPE).
Each value is a plist with a :callbacks list.")

(defvar buck--completion-targets nil
  "One-element list of targets used while refreshing completion.
It is only bound around `buck--refresh-completion'.")

(defun buck--build-file-name-p (name)
  "Return non-nil if NAME is a Buck2 build file name."
  (or (member name buck--build-file-names)
      (string-match-p "\\.buck\\'" name)))

(defun buck--buck-file-p (&optional filename)
  "Return non-nil if FILENAME (or the current buffer's file) is a build file."
  (let ((name (file-name-nondirectory (or filename buffer-file-name ""))))
    (and (not (equal name ""))
         (buck--build-file-name-p name)
         t)))

(defun buck--project-root (&optional directory)
  "Return the Buck2 project root containing DIRECTORY.
The project root is the outermost directory at or above DIRECTORY that
contains a `.buckconfig', without searching above the nearest `.buckroot'."
  (let* ((dir (file-name-as-directory
               (expand-file-name (or directory default-directory))))
         (boundary (file-name-as-directory
                    (or (locate-dominating-file dir ".buckroot")
                        (expand-file-name "/"))))
         (current dir)
         (root nil))
    (catch 'done
      (while t
        (when (file-exists-p (expand-file-name ".buckconfig" current))
          (setq root current))
        (when (equal current boundary)
          (throw 'done nil))
        (let ((parent (file-name-directory
                       (directory-file-name current))))
          (when (equal parent current)
            (throw 'done nil))
          (setq current parent))))
    (if root
        root
      (user-error "Cannot find Buck2 project root above %s"
                  (abbreviate-file-name dir)))))

(defun buck--cell-config-files (root)
  "Return project config files that may define cells, in precedence order.
Files are ordered from lowest to highest precedence."
  (let* ((conf-d (expand-file-name ".buckconfig.d" root))
         (conf-d-files
          (when (file-directory-p conf-d)
            (seq-filter
             (lambda (file)
               (and (file-regular-p file)
                    (not (file-symlink-p file))))
             (directory-files-recursively conf-d "")))))
    (append (sort conf-d-files #'string<)
            (list (expand-file-name ".buckconfig" root)
                  (expand-file-name ".buckconfig.local" root)))))

(defun buck--read-cell-definitions (&optional directory)
  "Return cell definitions for the project containing DIRECTORY.
Definitions come from the root `.buckconfig', `.buckconfig.local', and
`.buckconfig.d' files.  Each entry is (CELL-NAME . CELL-ROOT), with
CELL-ROOT a directory name."
  (let* ((root (file-name-as-directory (buck--project-root directory)))
         (cells (make-hash-table :test 'equal)))
    (dolist (config (buck--cell-config-files root))
      (when (and (file-readable-p config)
                 (not (file-directory-p config)))
        (with-temp-buffer
          (insert-file-contents config)
          (goto-char (point-min))
          (let ((section nil))
            (while (not (eobp))
              (cond
               ((looking-at "^[ \t]*\\[\\([^]\n]+\\)\\]")
                (setq section (match-string 1)))
               ((and (equal section "cells")
                     (looking-at
                      "^[ \t]*\\([^#;= \t\n]+\\)[ \t]*=[ \t]*\\([^#;\n]*\\)"))
                (let ((name (match-string 1))
                      (value (string-trim (match-string 2))))
                  (puthash name
                           (file-name-as-directory
                            (expand-file-name value root))
                           cells))))
              (forward-line 1))))))
    (let (result)
      (maphash (lambda (name path)
                 (push (cons name path) result))
               cells)
      (sort result (lambda (a b) (string< (car a) (car b)))))))

(defun buck--root-cell-name (&optional directory)
  "Return the name of the root Buck2 cell for DIRECTORY."
  (let* ((root (file-name-as-directory (buck--project-root directory)))
         (root-cell (seq-find (lambda (cell)
                                (equal (cdr cell) root))
                              (buck--read-cell-definitions directory))))
    (or (car root-cell) "root")))

(defun buck--cell-info (&optional directory)
  "Return (CELL-NAME . CELL-ROOT) for the cell containing DIRECTORY."
  (let* ((dir (file-name-as-directory
               (expand-file-name (or directory default-directory))))
         (project-root (file-name-as-directory (buck--project-root dir)))
         (cells (buck--read-cell-definitions dir))
         (matches (seq-filter (lambda (cell)
                                (string-prefix-p (cdr cell) dir))
                              cells))
         (cell (car (sort matches
                          (lambda (a b)
                            (> (length (cdr a)) (length (cdr b))))))))
    (or cell
        (cons (buck--root-cell-name dir) project-root))))

(defun buck--package-name (&optional directory)
  "Return the Buck2 package name for DIRECTORY, relative to its cell root."
  (let* ((dir (file-name-as-directory (or directory default-directory)))
         (root (file-name-as-directory (cdr (buck--cell-info dir))))
         (rel (file-relative-name (directory-file-name dir)
                                  (directory-file-name root))))
    (if (member rel '("." ""))
        ""
      (if (string-prefix-p ".." rel)
          (user-error "Directory %s is outside its Buck2 cell root %s"
                      (abbreviate-file-name dir)
                      (abbreviate-file-name root))
        (replace-regexp-in-string "\\\\" "/" rel)))))

(defun buck--package-target (&optional directory)
  "Return the implicit target label for the package containing DIRECTORY."
  (let* ((dir (file-name-as-directory (or directory default-directory)))
         (cell (buck--cell-info dir))
         (root-cell (buck--root-cell-name dir))
         (package (buck--package-name dir)))
    (concat (if (equal (car cell) root-cell)
                "//"
              (concat (car cell) "//"))
            package ":")))

(defun buck--buffer-file-directory ()
  "Return the directory of the current buffer's file."
  (if buffer-file-name
      (file-name-directory buffer-file-name)
    (file-name-as-directory default-directory)))

(defun buck--directory-has-build-file-p (directory)
  "Return non-nil if DIRECTORY contains a Buck2 build file."
  (or (seq-some (lambda (name)
                  (file-exists-p (expand-file-name name directory)))
                buck--build-file-names)
      (directory-files directory nil "\\.buck\\'" t)))

(defun buck--nearest-package-directory (filename)
  "Return the nearest ancestor directory of FILENAME containing a BUCK file."
  (let* ((start (if (file-directory-p filename)
                    (file-name-as-directory filename)
                  (file-name-directory filename)))
         (root (file-name-as-directory (cdr (buck--cell-info start))))
         (dir (file-name-as-directory start)))
    (catch 'found
      (while t
        (when (buck--directory-has-build-file-p dir)
          (throw 'found dir))
        (if (equal dir root)
            (throw 'found nil))
        (setq dir (file-name-directory (directory-file-name dir)))))))

(defun buck--enclosing-list-bounds ()
  "Return (START . END) for the outermost list enclosing point, or nil."
  (let ((ppss (syntax-ppss)))
    (when (> (nth 0 ppss) 0)
      (save-excursion
        (let ((open (nth 1 ppss)))
          (when open
            (while (progn
                     (goto-char open)
                     (> (nth 0 (syntax-ppss)) 0))
              (setq open (nth 1 (syntax-ppss))))
            (goto-char open)
            (let ((start open))
              (condition-case nil
                  (progn
                    (forward-list 1)
                    (cons start (point)))
                (error nil)))))))))

(defun buck--rule-name-in-form (start end)
  "Return the `name' attribute value in the list from START to END."
  (save-excursion
    (goto-char start)
    (let (found)
      (while (and (not found)
                  (re-search-forward
                   "\\_<name\\_>[ \t]*=[ \t]*\\(\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\)"
                   end t))
        (let ((ppss (syntax-ppss (match-beginning 0))))
          (unless (or (nth 3 ppss) (nth 4 ppss))
            (setq found (or (match-string-no-properties 2)
                            (match-string-no-properties 3))))))
      found)))

(defun buck--rule-target-at-point ()
  "Return the target label for the enclosing rule at point, if any."
  (when-let* ((bounds (buck--enclosing-list-bounds))
              (name (buck--rule-name-in-form (car bounds) (cdr bounds))))
    (concat (buck--package-target (buck--buffer-file-directory))
            name)))

;;;###autoload
(defun buck-dwim-target ()
  "Return the best Buck2 target for the current buffer.
Resolution order:
1. The enclosing rule's `name' attribute, if point is inside a rule.
2. The current package, if this buffer is a Buck2 build file.
3. The nearest ancestor package containing a BUCK file.
Signal a user-error if no target can be determined."
  (or (buck--rule-target-at-point)
      (let ((file (or buffer-file-name default-directory)))
        (if (and buffer-file-name
                 (buck--buck-file-p buffer-file-name))
            (buck--package-target (file-name-directory buffer-file-name))
          (if-let* ((package-dir (buck--nearest-package-directory file)))
              (buck--package-target package-dir)
            (user-error "No BUCK file found above %s"
                        (abbreviate-file-name file)))))))

(defun buck--targets-in-region ()
  "Return Buck2 target literals found in the active region."
  (when (use-region-p)
    (let* ((text (buffer-substring-no-properties
                  (region-beginning) (region-end)))
           (start 0)
           targets)
      (while (setq start (string-match buck--target-literal-regexp text start))
        (push (match-string 0 text) targets)
        (setq start (match-end 0)))
      (nreverse targets))))

(defun buck--buffer-package-directory ()
  "Return the current buffer's package directory, or nil if unavailable."
  (ignore-errors
    (let* ((directory (buck--buffer-file-directory))
           (file (or buffer-file-name directory)))
      (if (and buffer-file-name
               (buck--buck-file-p buffer-file-name))
          directory
        (or (buck--nearest-package-directory file)
            directory)))))

(defun buck--buffer-package-name ()
  "Return the current buffer's package name, or nil if unavailable."
  (when-let* ((directory (buck--buffer-package-directory)))
    (buck--package-name directory)))

(defun buck--buffer-package-target ()
  "Return the current buffer's cell-qualified package target prefix."
  (when-let* ((directory (buck--buffer-package-directory)))
    (buck--package-target directory)))

(defun buck--buffer-package-pattern ()
  "Return the target pattern for the current buffer's package."
  (buck--buffer-package-target))

(defun buck--resolve-executable ()
  "Return the absolute path to the configured Buck2 executable."
  (let ((executable (executable-find buck-executable)))
    (unless executable
      (user-error "Cannot find Buck2 executable %S" buck-executable))
    executable))

(defun buck--normalize-target-label (root-cell package name)
  "Return a target label for PACKAGE and NAME.
ROOT-CELL is the current cell name.  Current-cell packages use
`//pkg:target'; other cells keep their cell name as `cell//pkg:target'."
  (let ((root-cell (or root-cell "root")))
    (if (string-match "\\`\\([^/]+\\)//\\(.*\\)\\'" package)
        (let ((cell (match-string 1 package))
              (pkg (match-string 2 package)))
          (if (equal cell root-cell)
              (concat "//" pkg ":" name)
            (concat cell "//" pkg ":" name)))
      (concat package ":" name))))

(defun buck--parse-target-output (text root-cell &optional with-kinds)
  "Parse target output TEXT into a sorted list of labels.
ROOT-CELL is used to normalize target labels.  Both Buck2's JSON-lines
output and plain target-label lines are accepted.  When WITH-KINDS is
non-nil, return (TARGETS . KINDS), where KINDS maps target labels to their
Buck2 rule types."
  (let (targets
        (kinds (when with-kinds (make-hash-table :test 'equal))))
    (dolist (line (split-string text "\n" t))
      (setq line (string-trim line))
      (cond
       ((string-prefix-p "{" line)
        (condition-case nil
           (let* ((object (json-parse-string line :object-type 'hash-table))
                   (package (gethash "buck.package" object))
                   (name (gethash "name" object)))
              (when (and (stringp package) (stringp name))
                (let ((label (buck--normalize-target-label
                              root-cell package name)))
                  (push label targets)
                  (when kinds
                    (let ((kind (gethash "buck.type" object)))
                      (when (stringp kind)
                        (puthash label kind kinds)))))))
          (error nil)))
       ((string-match "\\`\\([^ \t\n:]*//[^ \t\n:]*\\):\\([^ \t\n:]+\\)\\'" line)
        (push (buck--normalize-target-label
               root-cell (match-string 1 line) (match-string 2 line))
              targets))))
    (let ((result (sort (delete-dups (nreverse targets)) #'string<)))
      (if with-kinds
          (cons result kinds)
        result))))

(defun buck--parse-query-target-output (text)
  "Parse Buck2 query JSON output TEXT into (TARGETS . KINDS).
The query output is an object mapping target labels to target attributes.
Return nil when TEXT contains no target object."
  (condition-case nil
      (let ((start (string-match "{" text))
            (end nil))
        (when start
          (let ((position start))
            (while (setq position (string-match "}" text position))
              (setq end position
                    position (1+ position))))
          (when (and end (>= end start))
            (let* ((object (json-parse-string
                            (substring text start (1+ end))
                            :object-type 'hash-table))
                   (targets nil)
                   (kinds (make-hash-table :test 'equal)))
              (when (hash-table-p object)
                (maphash
                 (lambda (label attributes)
                   (when (stringp label)
                     (push label targets)
                     (when (hash-table-p attributes)
                       (let ((kind (gethash "buck.type" attributes)))
                         (when (stringp kind)
                           (puthash label kind kinds))))))
                 object))
              (when targets
                (cons (sort (delete-dups targets) #'string<)
                      kinds))))))
    (error nil)))

(defun buck--target-root (&optional directory)
  "Return the Buck2 project root for DIRECTORY, or its expanded fallback."
  (let ((dir (file-name-as-directory (or directory default-directory))))
    (file-name-as-directory
     (or (ignore-errors (buck--project-root dir))
         (expand-file-name dir)))))

(defun buck--target-key (scope)
  "Return the in-flight fetch key for target SCOPE in the current project."
  (cons (buck--target-root) scope))

(defun buck--finish-target-fetch (key buffer process root-cell)
  "Finish a target fetch for KEY in BUFFER using PROCESS."
  (let ((state (gethash key buck--target-fetches)))
    (when state
      (let* ((callbacks (plist-get state :callbacks))
             (output (when (buffer-live-p buffer)
                       (with-current-buffer buffer (buffer-string))))
             (success (and (buffer-live-p buffer)
                           (eq (process-status process) 'exit)
                           (zerop (process-exit-status process))))
             (targets nil)
             (kinds nil)
             (error nil))
        (if success
            (condition-case err
                (let ((parsed (buck--parse-target-output
                               output root-cell t)))
                  (setq targets (car parsed)
                        kinds (cdr parsed)))
              (error
               (setq success nil)
               (setq error (error-message-string err))))
          (setq error
                (string-trim
                 (if (and output (not (string-empty-p output)))
                     output
                   (format "buck2 targets failed (%s)"
                           (process-status process))))))
        (remhash key buck--target-fetches)
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (dolist (callback callbacks)
          (condition-case nil
              (funcall callback targets kinds (unless success error))
            (error nil)))))))

(defun buck--start-target-fetch (scope callback)
  "Start an asynchronous target fetch for SCOPE.
Call CALLBACK with (TARGETS KINDS ERROR) when results arrive."
  (let* ((root (buck--target-root))
         (key (cons root scope))
         (root-cell (ignore-errors (buck--root-cell-name root)))
         (executable (buck--resolve-executable))
         (command (append (list executable "targets" "--json-lines")
                          buck-extra-args
                          (list scope)))
         (buffer (generate-new-buffer " *buck-targets-fetch*"))
         (state (list :callbacks (when callback (list callback)))))
    (puthash key state buck--target-fetches)
    (condition-case err
        (let ((default-directory root))
          (make-process
           :name "buck-targets"
           :buffer buffer
           :command command
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           :sentinel
           (lambda (proc _event)
             (buck--finish-target-fetch
              key buffer proc root-cell))))
      (error
       (remhash key buck--target-fetches)
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (signal (car err) (cdr err))))))

(defun buck--fetch-targets (scope &optional callback)
  "Start or join an asynchronous target fetch for SCOPE.
Call CALLBACK with (TARGETS KINDS ERROR) when results arrive.  Return nil."
  (let ((key (buck--target-key scope)))
    (if (gethash key buck--target-fetches)
        (when callback
          (let ((state (gethash key buck--target-fetches)))
            (puthash key
                     (plist-put (copy-sequence state)
                                :callbacks
                                (cons callback (plist-get state :callbacks)))
                     buck--target-fetches)))
      (buck--start-target-fetch scope callback))
    nil))

(defun buck--query-targets-sync (scope)
  "Return (TARGETS . KINDS) for SCOPE using a synchronous Buck2 uquery.
This is a fallback for when target discovery through `buck2 targets'
produces no targets.  Return nil if the query fails or has no results."
  (condition-case nil
      (let* ((executable (buck--resolve-executable))
             (buffer (generate-new-buffer " *buck-query-targets*")))
        (unwind-protect
            (let ((status
                   (let ((coding-system-for-read 'utf-8-unix))
                     (apply #'call-process executable nil buffer nil
                            "uquery" "--json"
                            "--output-attribute" "^buck.type$"
                            (append buck-extra-args (list scope))))))
              (when (and (integerp status) (zerop status)
                         (buffer-live-p buffer))
                (buck--parse-query-target-output
                 (with-current-buffer buffer (buffer-string)))))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))))
    (error nil)))

(defun buck--fetch-target-data-sync (scope &optional timeout)
  "Return (TARGETS . KINDS) for SCOPE, waiting at most TIMEOUT seconds.
Start or join an asynchronous fetch and wait for its result.  If it yields
no targets, fall back to a synchronous Buck2 query."
  (let* ((deadline (+ (float-time)
                      (or timeout buck-command-timeout)))
         (key (buck--target-key scope))
         (finished nil)
         (result nil))
    (condition-case nil
        (progn
          (buck--fetch-targets
           scope
           (lambda (targets kinds error)
             (setq finished t)
             (unless error
               (setq result (cons targets kinds)))))
          (while (and (not finished)
                      (gethash key buck--target-fetches)
                      (< (float-time) deadline))
            (accept-process-output nil 0.05)))
      (error (setq finished t)))
    (unless (and result (car result))
      (when-let* ((fallback (buck--query-targets-sync scope)))
        (setq result fallback)))
    result))

(defun buck--fetch-targets-sync (scope &optional timeout)
  "Return target labels for SCOPE, waiting at most TIMEOUT seconds.
Target data is always fetched or joined afresh; no result cache is kept.
When target discovery yields no targets, fall back to a synchronous Buck2
uquery."
  (car (buck--fetch-target-data-sync scope timeout)))

(defun buck--target-rule-name (rule-type)
  "Return the rule name portion of RULE-TYPE."
  (if (string-match "\\([^/:]+\\)\\'" rule-type)
      (match-string 1 rule-type)
    rule-type))

(defun buck--target-test-rule-p (rule-type)
  "Return non-nil when RULE-TYPE names a test rule."
  (and (stringp rule-type)
       (let ((name (buck--target-rule-name rule-type)))
         (or (string-match-p "\\(?:^\\|[-_]\\)tests?\\'" name)
             (string-equal name "test_suite")))))

(defun buck--target-binary-rule-p (rule-type)
  "Return non-nil when RULE-TYPE names a binary rule."
  (and (stringp rule-type)
       (string-match-p
        "\\(?:^\\|[-_]\\)\\(?:binary\\|bin\\)\\'"
        (buck--target-rule-name rule-type))))

(defun buck--filter-targets-for-kind (targets kinds kind)
  "Return package TARGETS relevant to command KIND.
KINDS maps target labels to Buck2 rule types.  Build prompts list all package
targets; test prompts list test rule types, and run prompts list binary rule
types, when type metadata is available."
  (cond
   ((and (eq kind 'test) kinds
         (not (zerop (hash-table-count kinds))))
    (seq-filter (lambda (target)
                  (buck--target-test-rule-p (gethash target kinds)))
                targets))
   ((and (eq kind 'run) kinds
         (not (zerop (hash-table-count kinds))))
    (seq-filter (lambda (target)
                  (buck--target-binary-rule-p (gethash target kinds)))
                targets))
   (t targets)))

(defun buck--target-shorthands (package-prefix targets)
  "Return `:target' shorthands for PACKAGE-PREFIX from target labels TARGETS.
PACKAGE-PREFIX is a cell-qualified package target prefix ending in a colon.
Targets outside PACKAGE-PREFIX are omitted."
  (delq nil
        (mapcar (lambda (target)
                  (when (string-prefix-p package-prefix target)
                    (concat ":"
                            (substring target (length package-prefix)))))
                targets)))

(defun buck--target-candidate-list (package-prefix targets)
  "Return completion candidates for PACKAGE-PREFIX from target labels TARGETS.
PACKAGE-PREFIX is a cell-qualified package target prefix ending in a colon.
Include both fully qualified labels and `:target' shorthand for labels in
the same package."
  (append targets (buck--target-shorthands package-prefix targets)))

(defun buck--package-recursive-pattern (package-prefix)
  "Return the recursive target pattern for PACKAGE-PREFIX.
PACKAGE-PREFIX is a cell-qualified package target prefix ending in a colon.
For example, `src//pkg:' becomes `src//pkg/...', and the cell root `//:'
becomes `//...'."
  (let ((base (string-remove-suffix ":" package-prefix)))
    (if (string-suffix-p "//" base)
        (concat base "...")
      (concat base "/..."))))

(defun buck--expand-target-shorthand (package-prefix target)
  "Expand relative TARGET shorthand using PACKAGE-PREFIX.
`:' expands to the package target, `...' to the recursive package pattern,
and `:name' to the corresponding target label.  Return other input
unchanged."
  (if (not package-prefix)
      target
    (cond
     ((equal target "...")
      (buck--package-recursive-pattern package-prefix))
     ((string-prefix-p ":" target)
      (concat package-prefix (substring target 1)))
     (t target))))

(defun buck--target-prompt-targets (package-prefix &optional kind)
  "Return package targets for PACKAGE-PREFIX relevant to command KIND."
  (let* ((result (buck--fetch-target-data-sync package-prefix))
         (targets (car result))
         (kinds (cdr result)))
    (buck--filter-targets-for-kind targets kinds kind)))

(defun buck--target-prompt-candidates (package-prefix &optional kind)
  "Return completion candidates for PACKAGE-PREFIX and command KIND.
Fetch targets if needed.  Build and test prompts include `:' for the package
target that selects every target in the package, `...' for the recursive
package pattern, and the package's targets as `:target' shorthands.
Shorthands keep fuzzy matching focused on target names instead of the shared
package path."
  (let* ((targets (buck--target-prompt-targets package-prefix kind))
         (candidates (buck--target-shorthands package-prefix targets)))
    (if (memq kind '(build test))
        (append (list ":" "...")
                candidates)
      candidates)))

(defun buck--target-list-open-p ()
  "Return non-nil if point is inside a target-label list attribute."
  (let ((open (nth 1 (syntax-ppss))))
    (when (and open (eq (char-after open) ?\[))
      (save-excursion
        (goto-char open)
        (skip-chars-backward " \t\n")
        (when (eq (char-before) ?=)
          (backward-char 1)
          (skip-chars-backward " \t\n")
          (let ((end (point)))
            (skip-chars-backward "A-Za-z0-9_")
            (member (buffer-substring-no-properties (point) end)
                    buck--target-attributes)))))))

(defun buck--target-string-bounds ()
  "Return (START . END) for a target prefix at point inside a build file."
  (let* ((ppss (syntax-ppss))
         (string-start (nth 8 ppss)))
    (when (and (nth 3 ppss)
               string-start
               (buck--buck-file-p)
               (buck--target-list-open-p))
      (let* ((quote (char-after string-start))
             (content-start
              (if (and quote
                       (eq (char-after (1+ string-start)) quote)
                       (eq (char-after (+ string-start 2)) quote))
                  (+ string-start 3)
                (1+ string-start))))
        (when (<= content-start (point))
          (cons content-start (point)))))))

(defun buck--completion-result (bounds package-target targets)
  "Return completion data for BOUNDS and PACKAGE-TARGET using TARGETS."
  (let ((candidates (buck--target-candidate-list package-target targets)))
    (when candidates
      (list (car bounds) (cdr bounds) candidates))))

(defun buck--refresh-completion (buffer point targets)
  "Refresh completion in BUFFER at POINT after targets arrive.
Do nothing if the buffer is no longer selected, point moved, or the target
context changed."
  (when (and (buffer-live-p buffer)
             (eq (window-buffer (selected-window)) buffer))
    (with-current-buffer buffer
      (when (and (= (point) point)
                 (buck--target-string-bounds))
        (let ((buck--completion-targets (list targets)))
          (save-excursion
            (goto-char point)
            (condition-case nil
                (completion-at-point)
              (error nil))))))))

(defun buck-completion-at-point ()
  "Completion-at-point function for Buck2 target labels.
Inside target-label lists in a BUCK file, start an asynchronous fetch and
return the fetched candidates when completion is refreshed."
  (when-let* ((bounds (buck--target-string-bounds))
              (package-target (buck--buffer-package-target)))
    (if buck--completion-targets
        (buck--completion-result
         bounds package-target (car buck--completion-targets))
      (let ((buffer (current-buffer))
            (point (point)))
        (condition-case nil
            (buck--fetch-targets
             package-target
             (lambda (targets _kinds error)
               (unless error
                 (buck--refresh-completion buffer point targets))))
          (error nil))
        nil))))

(provide 'buck-targets)

;;; buck-targets.el ends here
