;;; buck2-targets.el --- Target discovery and DWIM for Buck2 -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Target labels, DWIM resolution, region target extraction, the asynchronous
;; target fetch/cache, and completion-at-point for buck2-mode.  The interactive
;; listing command builds on this file.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'json)

(defvar buck2-executable)
(defvar buck2-extra-args)
(defvar buck2-target-cache-ttl)
(defvar buck2-command-timeout)

(declare-function completion-at-point "minibuffer" ())

(defconst buck2--build-file-names '("BUCK" "TARGETS")
  "File names that identify a Buck2 package directory.")

(defconst buck2--target-literal-regexp
  (rx (or (seq (? (seq (+ (or word ?+ ?-)) "//"))
               "//" (* (or word ?. ?/ ?-)) ":"
               (* (or word ?+ ?. ?-)))
          (seq ":" (+ (or word ?+ ?. ?-)))))
  "Regexp matching a Buck2 target literal.")

(defconst buck2--target-attributes
  '("deps" "exported_deps" "data" "resources" "visibility"
    "target_compatible_with" "exec_compatible_with")
  "Attributes whose list values contain Buck2 target labels.")

(defvar buck2--target-cache (make-hash-table :test 'equal)
  "Cache of Buck2 target labels, keyed by (PROJECT-ROOT . SCOPE).
Each value is (TIMESTAMP . TARGETS).")

(defvar buck2--target-fetches (make-hash-table :test 'equal)
  "In-flight Buck2 target fetches, keyed by (PROJECT-ROOT . SCOPE).
Each value is a plist with a :callbacks list.")

(defvar buck2--refreshing-completion nil
  "Non-nil while refreshing completion after an asynchronous target fetch.")

(defun buck2--build-file-name-p (name)
  "Return non-nil if NAME is a Buck2 build file name."
  (or (member name buck2--build-file-names)
      (string-match-p "\\.buck\\'" name)))

(defun buck2--buck-file-p (&optional filename)
  "Return non-nil if FILENAME (or the current buffer's file) is a build file."
  (let ((name (file-name-nondirectory (or filename buffer-file-name ""))))
    (and (not (equal name ""))
         (buck2--build-file-name-p name)
         t)))

(defun buck2--project-root (&optional directory)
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

(defun buck2--cell-config-files (root)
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

(defun buck2--read-cell-definitions (&optional directory)
  "Return cell definitions for the project containing DIRECTORY.
Definitions come from the root `.buckconfig', `.buckconfig.local', and
`.buckconfig.d' files.  Each entry is (CELL-NAME . CELL-ROOT), with
CELL-ROOT a directory name."
  (let* ((root (file-name-as-directory (buck2--project-root directory)))
         (cells (make-hash-table :test 'equal)))
    (dolist (config (buck2--cell-config-files root))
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

(defun buck2--root-cell-name (&optional directory)
  "Return the name of the root Buck2 cell for DIRECTORY."
  (let* ((root (file-name-as-directory (buck2--project-root directory)))
         (root-cell (seq-find (lambda (cell)
                                (equal (cdr cell) root))
                              (buck2--read-cell-definitions directory))))
    (or (car root-cell) "root")))

(defun buck2--cell-info (&optional directory)
  "Return (CELL-NAME . CELL-ROOT) for the cell containing DIRECTORY."
  (let* ((dir (file-name-as-directory
               (expand-file-name (or directory default-directory))))
         (project-root (file-name-as-directory (buck2--project-root dir)))
         (cells (buck2--read-cell-definitions dir))
         (matches (seq-filter (lambda (cell)
                                (string-prefix-p (cdr cell) dir))
                              cells))
         (cell (car (sort matches
                          (lambda (a b)
                            (> (length (cdr a)) (length (cdr b))))))))
    (or cell
        (cons (buck2--root-cell-name dir) project-root))))

(defun buck2--package-name (&optional directory)
  "Return the Buck2 package name for DIRECTORY, relative to its cell root."
  (let* ((dir (file-name-as-directory (or directory default-directory)))
         (root (file-name-as-directory (cdr (buck2--cell-info dir))))
         (rel (file-relative-name (directory-file-name dir)
                                  (directory-file-name root))))
    (if (member rel '("." ""))
        ""
      (if (string-prefix-p ".." rel)
          (user-error "Directory %s is outside its Buck2 cell root %s"
                      (abbreviate-file-name dir)
                      (abbreviate-file-name root))
        (replace-regexp-in-string "\\\\" "/" rel)))))

(defun buck2--package-target (&optional directory)
  "Return the implicit target label for the package containing DIRECTORY."
  (let* ((dir (file-name-as-directory (or directory default-directory)))
         (cell (buck2--cell-info dir))
         (root-cell (buck2--root-cell-name dir))
         (package (buck2--package-name dir)))
    (concat (if (equal (car cell) root-cell)
                "//"
              (concat (car cell) "//"))
            package ":")))

(defun buck2--buffer-file-directory ()
  "Return the directory of the current buffer's file."
  (if buffer-file-name
      (file-name-directory buffer-file-name)
    (file-name-as-directory default-directory)))

(defun buck2--directory-has-build-file-p (directory)
  "Return non-nil if DIRECTORY contains a Buck2 build file."
  (or (seq-some (lambda (name)
                  (file-exists-p (expand-file-name name directory)))
                buck2--build-file-names)
      (directory-files directory nil "\\.buck\\'" t)))

(defun buck2--nearest-package-directory (filename)
  "Return the nearest ancestor directory of FILENAME containing a BUCK file."
  (let* ((start (if (file-directory-p filename)
                    (file-name-as-directory filename)
                  (file-name-directory filename)))
         (root (file-name-as-directory (cdr (buck2--cell-info start))))
         (dir (file-name-as-directory start)))
    (catch 'found
      (while t
        (when (buck2--directory-has-build-file-p dir)
          (throw 'found dir))
        (if (equal dir root)
            (throw 'found nil))
        (setq dir (file-name-directory (directory-file-name dir)))))))

(defun buck2--enclosing-list-bounds ()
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

(defun buck2--rule-name-in-form (start end)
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

(defun buck2--rule-target-at-point ()
  "Return the target label for the enclosing rule at point, if any."
  (when-let* ((bounds (buck2--enclosing-list-bounds))
              (name (buck2--rule-name-in-form (car bounds) (cdr bounds))))
    (concat (buck2--package-target (buck2--buffer-file-directory))
            name)))

;;;###autoload
(defun buck2-dwim-target ()
  "Return the best Buck2 target for the current buffer.
Resolution order:
1. The enclosing rule's `name' attribute, if point is inside a rule.
2. The current package, if this buffer is a Buck2 build file.
3. The nearest ancestor package containing a BUCK file.
Signal a user-error if no target can be determined."
  (or (buck2--rule-target-at-point)
      (let ((file (or buffer-file-name default-directory)))
        (if (and buffer-file-name
                 (buck2--buck-file-p buffer-file-name))
            (buck2--package-target (file-name-directory buffer-file-name))
          (if-let* ((package-dir (buck2--nearest-package-directory file)))
              (buck2--package-target package-dir)
            (user-error "No BUCK file found above %s"
                        (abbreviate-file-name file)))))))

(defun buck2--targets-in-region ()
  "Return Buck2 target literals found in the active region."
  (when (use-region-p)
    (let* ((text (buffer-substring-no-properties
                  (region-beginning) (region-end)))
           (start 0)
           targets)
      (while (setq start (string-match buck2--target-literal-regexp text start))
        (push (match-string 0 text) targets)
        (setq start (match-end 0)))
      (nreverse targets))))

(defun buck2--buffer-package-directory ()
  "Return the current buffer's package directory, or nil if unavailable."
  (ignore-errors
    (let* ((directory (buck2--buffer-file-directory))
           (file (or buffer-file-name directory)))
      (if (and buffer-file-name
               (buck2--buck-file-p buffer-file-name))
          directory
        (or (buck2--nearest-package-directory file)
            directory)))))

(defun buck2--buffer-package-name ()
  "Return the current buffer's package name, or nil if unavailable."
  (when-let* ((directory (buck2--buffer-package-directory)))
    (buck2--package-name directory)))

(defun buck2--buffer-package-target ()
  "Return the current buffer's cell-qualified package target prefix."
  (when-let* ((directory (buck2--buffer-package-directory)))
    (buck2--package-target directory)))

(defun buck2--buffer-package-pattern ()
  "Return the target pattern for the current buffer's package."
  (buck2--buffer-package-target))

(defun buck2--resolve-executable ()
  "Return the absolute path to the configured Buck2 executable."
  (let ((executable (executable-find buck2-executable)))
    (unless executable
      (user-error "Cannot find Buck2 executable %S" buck2-executable))
    executable))

(defun buck2--normalize-target-label (root-cell package name)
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

(defun buck2--parse-target-output (text root-cell)
  "Parse target output TEXT into a sorted list of labels.
ROOT-CELL is used to normalize target labels.  Both Buck2's JSON-lines
output and plain target-label lines are accepted."
  (let (targets)
    (dolist (line (split-string text "\n" t))
      (setq line (string-trim line))
      (cond
       ((string-prefix-p "{" line)
        (condition-case nil
            (let* ((object (json-parse-string line :object-type 'hash-table))
                   (package (gethash "buck.package" object))
                   (name (gethash "name" object)))
              (when (and (stringp package) (stringp name))
                (push (buck2--normalize-target-label
                       root-cell package name)
                      targets)))
          (error nil)))
       ((string-match "\\`\\([^ \t\n:]*//[^ \t\n:]*\\):\\([^ \t\n:]+\\)\\'" line)
        (push (buck2--normalize-target-label
               root-cell (match-string 1 line) (match-string 2 line))
              targets))))
    (sort (delete-dups (nreverse targets)) #'string<)))

(defun buck2--target-root (&optional directory)
  "Return the Buck2 project root for DIRECTORY, or its expanded fallback."
  (let ((dir (file-name-as-directory (or directory default-directory))))
    (file-name-as-directory
     (or (ignore-errors (buck2--project-root dir))
         (expand-file-name dir)))))

(defun buck2--target-key (scope)
  "Return the cache key for target SCOPE in the current project."
  (cons (buck2--target-root) scope))

(defun buck2--targets-fresh-p (scope)
  "Return non-nil if cached targets for SCOPE are still fresh."
  (let ((entry (gethash (buck2--target-key scope) buck2--target-cache)))
    (and entry
         (<= (- (float-time) (car entry)) buck2-target-cache-ttl))))

(defun buck2--targets-cached (scope)
  "Return cached targets for SCOPE, including stale entries."
  (cdr (gethash (buck2--target-key scope) buck2--target-cache)))

(defun buck2--finish-target-fetch (key buffer process root-cell)
  "Finish a target fetch for KEY in BUFFER using PROCESS."
  (let ((state (gethash key buck2--target-fetches)))
    (when state
      (let* ((callbacks (plist-get state :callbacks))
             (output (when (buffer-live-p buffer)
                       (with-current-buffer buffer (buffer-string))))
             (success (and (buffer-live-p buffer)
                           (eq (process-status process) 'exit)
                           (zerop (process-exit-status process))))
             (targets nil)
             (error nil))
        (if success
            (condition-case err
                (setq targets (buck2--parse-target-output output root-cell))
              (error
               (setq success nil)
               (setq error (error-message-string err))))
          (setq error
                (string-trim
                 (if (and output (not (string-empty-p output)))
                     output
                   (format "buck2 targets failed (%s)"
                           (process-status process))))))
        (remhash key buck2--target-fetches)
        (when success
          (puthash key (cons (float-time) targets) buck2--target-cache))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))
        (dolist (callback callbacks)
          (condition-case nil
              (funcall callback targets (unless success error))
            (error nil)))))))

(defun buck2--start-target-fetch (scope callback)
  "Start an asynchronous target fetch for SCOPE.
Call CALLBACK with (TARGETS ERROR) when results arrive."
  (let* ((root (buck2--target-root))
         (key (cons root scope))
         (root-cell (ignore-errors (buck2--root-cell-name root)))
         (executable (buck2--resolve-executable))
         (command (append (list executable "targets" "--json-lines")
                          buck2-extra-args
                          (list scope)))
         (buffer (generate-new-buffer " *buck2-targets-fetch*"))
         (state (list :callbacks (when callback (list callback)))))
    (puthash key state buck2--target-fetches)
    (condition-case err
        (let ((default-directory root))
          (make-process
           :name "buck2-targets"
           :buffer buffer
           :command command
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           :sentinel
           (lambda (proc _event)
             (buck2--finish-target-fetch
              key buffer proc root-cell))))
      (error
       (remhash key buck2--target-fetches)
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (signal (car err) (cdr err))))))

(defun buck2--fetch-targets (scope &optional callback force)
  "Ensure target data for SCOPE is available.
Return cached targets, if any.  When data is fresh and FORCE is nil, call
CALLBACK immediately and do not start a fetch.  Otherwise start an
asynchronous fetch, or join one already in flight, and call CALLBACK with
\(TARGETS ERROR) when it finishes."
  (let* ((key (buck2--target-key scope))
         (cached (buck2--targets-cached scope)))
    (cond
     ((and (not force) (buck2--targets-fresh-p scope))
      (when callback
        (funcall callback cached nil))
      cached)
     ((gethash key buck2--target-fetches)
      (when callback
        (let ((state (gethash key buck2--target-fetches)))
          (puthash key
                   (plist-put (copy-sequence state)
                              :callbacks
                              (cons callback (plist-get state :callbacks)))
                   buck2--target-fetches)))
      cached)
     (t
      (buck2--start-target-fetch scope callback)
      cached))))

(defun buck2--fetch-targets-sync (scope &optional timeout)
  "Return targets for SCOPE, waiting at most TIMEOUT seconds.
When no fresh cache is available, start an asynchronous fetch and wait for
it.  Fall back to stale cached data, if any, when the timeout expires."
  (unless (buck2--targets-fresh-p scope)
    (condition-case nil
        (buck2--fetch-targets scope)
      (error nil)))
  (let ((deadline (+ (float-time)
                     (or timeout buck2-command-timeout)))
        (key (buck2--target-key scope)))
    (while (and (gethash key buck2--target-fetches)
                (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (buck2--targets-cached scope))

(defun buck2--target-candidate-list (package-prefix targets)
  "Return completion candidates for PACKAGE-PREFIX from target labels TARGETS.
PACKAGE-PREFIX is a cell-qualified package target prefix ending in a colon.
Include both fully qualified labels and `:target' shorthand for labels in
the same package."
  (let ((shorthands
         (delq nil
               (mapcar (lambda (target)
                         (when (string-prefix-p package-prefix target)
                           (concat ":"
                                   (substring target (length package-prefix)))))
                       targets))))
    (append targets shorthands)))

(defun buck2--target-prompt-candidates (package-prefix)
  "Return completion candidates for PACKAGE-PREFIX, fetching if needed."
  (let ((targets (buck2--fetch-targets-sync package-prefix)))
    (buck2--target-candidate-list package-prefix targets)))

(defun buck2--target-list-open-p ()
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
                    buck2--target-attributes)))))))

(defun buck2--target-string-bounds ()
  "Return (START . END) for a target prefix at point inside a build file."
  (let* ((ppss (syntax-ppss))
         (string-start (nth 8 ppss)))
    (when (and (nth 3 ppss)
               string-start
               (buck2--buck-file-p)
               (buck2--target-list-open-p))
      (let* ((quote (char-after string-start))
             (content-start
              (if (and quote
                       (eq (char-after (1+ string-start)) quote)
                       (eq (char-after (+ string-start 2)) quote))
                  (+ string-start 3)
                (1+ string-start))))
        (when (<= content-start (point))
          (cons content-start (point)))))))

(defun buck2--refresh-completion (buffer point)
  "Refresh completion in BUFFER at POINT after targets arrive.
Do nothing if the buffer is no longer selected, point moved, or the target
context changed."
  (when (and (not buck2--refreshing-completion)
             (buffer-live-p buffer)
             (eq (window-buffer (selected-window)) buffer))
    (with-current-buffer buffer
      (when (and (= (point) point)
                 (buck2--target-string-bounds))
        (let ((buck2--refreshing-completion t))
          (save-excursion
            (goto-char point)
            (condition-case nil
                (completion-at-point)
              (error nil))))))))

(defun buck2-completion-at-point ()
  "Completion-at-point function for Buck2 target labels.
Inside target-label lists in a BUCK file, return cached targets and start an
asynchronous fetch when the cache is stale or missing."
  (when-let* ((bounds (buck2--target-string-bounds))
              (package-target (buck2--buffer-package-target)))
    (let* ((scope package-target)
           (fresh (buck2--targets-fresh-p scope))
           (targets (buck2--targets-cached scope))
           (buffer (current-buffer))
           (point (point)))
      (unless fresh
        (condition-case nil
            (buck2--fetch-targets
             scope
             (lambda (_targets error)
               (unless error
                 (buck2--refresh-completion buffer point))))
          (error nil)))
      (let ((candidates (buck2--target-candidate-list package-target targets)))
        (when candidates
          (list (car bounds) (cdr bounds) candidates))))))

(provide 'buck2-targets)

;;; buck2-targets.el ends here
