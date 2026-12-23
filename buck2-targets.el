;;; buck2-targets.el --- Target discovery and DWIM for Buck2 -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Target labels, DWIM resolution, and region target extraction for buck2-mode.
;; The interactive listing command and async completion cache build on this
;; file.

;;; Code:

(require 'seq)
(require 'subr-x)

(defconst buck2--build-file-names '("BUCK" "TARGETS")
  "File names that identify a Buck2 package directory.")

(defconst buck2--target-literal-regexp
  (rx (or (seq (? (seq (+ (or word ?+ ?-)) "//"))
               "//" (* (or word ?. ?/ ?-)) ":"
               (* (or word ?+ ?. ?-)))
          (seq ":" (+ (or word ?+ ?. ?-)))))
  "Regexp matching a Buck2 target literal.")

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
  "Return the Buck2 cell root containing DIRECTORY.
Signal a user-error if no `.buckconfig' or `.buckroot' is found."
  (let ((dir (file-name-as-directory
              (or directory default-directory))))
    (let ((root (or (locate-dominating-file dir ".buckconfig")
                    (locate-dominating-file dir ".buckroot"))))
      (if root
          (expand-file-name root)
        (user-error "Cannot find Buck2 project root above %s"
                    (abbreviate-file-name dir))))))

(defun buck2--package-name (&optional directory)
  "Return the Buck2 package name for DIRECTORY, relative to its cell root."
  (let* ((dir (file-name-as-directory (or directory default-directory)))
         (root (file-name-as-directory (buck2--project-root dir)))
         (rel (file-relative-name (directory-file-name dir)
                                  (directory-file-name root))))
    (if (member rel '("." ""))
        ""
      (if (string-prefix-p ".." rel)
          (user-error "Directory %s is outside the Buck2 project root %s"
                      (abbreviate-file-name dir)
                      (abbreviate-file-name root))
        (replace-regexp-in-string "\\\\" "/" rel)))))

(defun buck2--package-target (&optional directory)
  "Return the implicit target label for the package containing DIRECTORY."
  (concat "//" (buck2--package-name (or directory default-directory)) ":"))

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
         (root (file-name-as-directory (buck2--project-root start)))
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
    (concat "//"
            (buck2--package-name (buck2--buffer-file-directory))
            ":" name)))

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

(defun buck2--buffer-package-pattern ()
  "Return the target pattern for the current buffer's package."
  (buck2--package-target (buck2--buffer-file-directory)))

(provide 'buck2-targets)

;;; buck2-targets.el ends here
