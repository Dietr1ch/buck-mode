;;; buck2-test.el --- ERT tests for buck2-mode -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run with:
;;   emacs --batch -Q -L . -l test/buck2-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'buck2-mode)

(defun buck2-test--write (file contents)
  "Write CONTENTS to FILE, creating parent directories."
  (make-directory (file-name-directory file) t)
  (write-region contents nil file nil 'silent))

(defun buck2-test--make-project ()
  "Create a temporary Buck2 project and return its root directory."
  (let ((root (file-name-as-directory
               (make-temp-file "buck2-test-project-" t))))
    (buck2-test--write (expand-file-name ".buckconfig" root)
                       "[buildfile]\nname = prelude\n")
    (buck2-test--write (expand-file-name "foo/BUCK" root)
                       (concat "genrule(\n"
                               "    name = \"hello\",\n"
                               "    srcs = [\"a.txt\"],\n"
                               ")\n"))
    (buck2-test--write (expand-file-name "foo/sub/file.bzl" root)
                       "x = 1\n")
    (buck2-test--write (expand-file-name "foo/plain.txt" root)
                       "x = 1\n")
    (buck2-test--write (expand-file-name "bar/plain.txt" root)
                       "x = 1\n")
    root))

(defmacro buck2-test--with-project (&rest body)
  "Run BODY with `root' bound to a temporary Buck2 project."
  (declare (indent 0))
  `(let ((root (buck2-test--make-project)))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defmacro buck2-test--with-file-buffer (file &rest body)
  "Run BODY in a buffer visiting FILE, then kill that buffer."
  (declare (indent 1))
  `(let ((buffer (find-file-noselect ,file)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (with-current-buffer buffer
         (set-buffer-modified-p nil))
       (kill-buffer buffer))))

(defun buck2-test--kill-buck2-buffers ()
  "Delete all Buck2 output buffers and their processes."
  (dolist (buffer (buffer-list))
    (when (string-match-p "\\`\\*buck2-" (buffer-name buffer))
      (when (get-buffer-process buffer)
        (delete-process (get-buffer-process buffer)))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun buck2-test--fake-executable (root)
  "Create a fake Buck2 executable in ROOT and return its path."
  (let ((script (expand-file-name "fake-buck2" root)))
    (buck2-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "for arg in \"$@\"; do printf '<%s>\\n' \"$arg\"; done\n"
      "sleep \"${BUCK2_TEST_SLEEP:-0}\"\n"
      "printf 'fake buck2 output\\n'\n"))
    (set-file-modes script #o755)
    script))

(defun buck2-test--wait-for-process (buffer)
  "Wait until BUFFER's process exits."
  (let ((deadline (+ (float-time) 5)))
    (while (and (get-buffer-process buffer)
                (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (should-not (get-buffer-process buffer)))

(ert-deftest buck2-test-mode-detection ()
  (buck2-test--with-project
    (let ((modeline-file (expand-file-name "mode-line-file" root))
          (shebang-file (expand-file-name "shebang-file" root)))
      (buck2-test--write modeline-file
                         "# -*- mode: starlark -*-\nx = 1\n")
      (buck2-test--write shebang-file
                         "#!/usr/bin/env starlark\nx = 1\n")
      (dolist (file (list (expand-file-name "foo/BUCK" root)
                          (expand-file-name "foo/sub/file.bzl" root)
                          modeline-file
                          shebang-file))
        (buck2-test--with-file-buffer file
          (should (eq major-mode 'buck2-starlark-mode))
          (should (bound-and-true-p buck2-mode))))
      (buck2-test--with-file-buffer (expand-file-name "foo/BUCK" root)
        (should (eq (key-binding (kbd "C-c b b")) 'buck2-build))))))

(ert-deftest buck2-test-indentation ()
  (with-temp-buffer
    (insert "genrule(\nname = \"x\",\n)\n")
    (buck2-starlark-mode)
    (goto-char (point-min))
    (forward-line 1)
    (indent-for-tab-command)
    (should (= (current-indentation) 4)))
  (with-temp-buffer
    (insert "x = [\n1,\n]\n")
    (buck2-starlark-mode)
    (goto-char (point-min))
    (forward-line 1)
    (indent-for-tab-command)
    (should (= (current-indentation) 4))))

(ert-deftest buck2-test-font-lock ()
  (with-temp-buffer
    (insert (concat "# comment\n"
                    "load(\"//foo:bar\", \"x\")\n"
                    "@decorator\n"
                    "def fn(a = 0x10):\n"
                    "    return [\"str\", True]\n"
                    "rule(name = \"r\")\n"))
    (buck2-starlark-mode)
    (font-lock-ensure)
    (cl-flet ((face-at (needle)
                (goto-char (point-min))
                (search-forward needle)
                (get-text-property (match-beginning 0) 'face)))
      (should (eq (face-at "comment") 'font-lock-comment-face))
      (should (eq (face-at "load(") 'font-lock-keyword-face))
      (should (eq (face-at "@decorator") 'font-lock-preprocessor-face))
      (should (eq (face-at "fn(") 'font-lock-function-name-face))
      (should (eq (face-at "0x10") 'font-lock-constant-face))
      (should (eq (face-at "\"str\"") 'font-lock-string-face))
      (should (eq (face-at "True") 'font-lock-constant-face))
      (should (eq (face-at "rule(") 'font-lock-builtin-face)))))

(ert-deftest buck2-test-dwim ()
  (buck2-test--with-project
    (buck2-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (should (equal (buck2-dwim-target) "//foo:"))
      (goto-char (point-min))
      (search-forward "hello")
      (should (equal (buck2-dwim-target) "//foo:hello"))
      (goto-char (point-min))
      (search-forward "srcs")
      (should (equal (buck2-dwim-target) "//foo:hello")))
    (buck2-test--with-file-buffer (expand-file-name "foo/sub/file.bzl" root)
      (should (equal (buck2-dwim-target) "//foo:")))
    (buck2-test--with-file-buffer (expand-file-name "bar/plain.txt" root)
      (should-error (buck2-dwim-target) :type 'user-error))))

(ert-deftest buck2-test-region-targets ()
  (with-temp-buffer
    (insert "deps = [\"//foo:bar\", \":baz\", \"x\"]")
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (goto-char (point-max))
      (should (equal (buck2--targets-in-region)
                     '("//foo:bar" ":baz"))))))

(ert-deftest buck2-test-command-args ()
  (let ((buck2-extra-args '("--config" "a=b")))
    (should (equal (buck2--command-args "build"
                                        '("--keep-going")
                                        '("//foo:"))
                   '("build" "--config" "a=b" "--keep-going" "//foo:")))))

(ert-deftest buck2-test-build-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args '("--flag a b"))
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let ((out (buck2-build)))
              (buck2-test--wait-for-process out)
              (should (equal (buffer-name out) "*buck2-build*"))
              (with-current-buffer out
                (should (eq major-mode 'buck2-compilation-mode))
                (should (string-match-p
                         (regexp-quote "<build>") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "<--flag a b>") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "<//foo:>") (buffer-string)))
                (should (string-match-p
                         "fake buck2 output" (buffer-string))))
              (should (equal buck2--last-command
                             '("build" "build" "--flag a b" "//foo:")))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-concurrent-buffers ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2-dwim-enabled t)
           (buck2--last-command nil)
           (process-environment
            (cons "BUCK2_TEST_SLEEP=0.2" process-environment)))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let ((first (buck2-test))
                  (second (buck2-test)))
              (should-not (eq first second))
              (should (equal (buffer-name first) "*buck2-test*"))
              (should (equal (buffer-name second) "*buck2-test*<2>"))
              (buck2-test--wait-for-process first)
              (buck2-test--wait-for-process second)
              (with-current-buffer first
                (should (string-match-p
                         "fake buck2 output" (buffer-string))))
              (with-current-buffer second
                (should (string-match-p
                         "fake buck2 output" (buffer-string))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-targets-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let ((out (buck2-targets)))
              (buck2-test--wait-for-process out)
              (should (equal (buffer-name out) "*buck2-targets*"))
              (with-current-buffer out
                (should (string-match-p
                         (regexp-quote "<targets>") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "<//foo:>") (buffer-string))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-run-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (cl-letf (((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (if (string-match-p "Program arguments" prompt)
                             "arg1 \"arg two\""
                           ""))))
              (let ((out (buck2-run)))
                (buck2-test--wait-for-process out)
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<run>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<//foo:>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<-->") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<arg1>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<arg two>") (buffer-string)))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-prefix-prompts ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (cl-letf (((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (cond
                          ((string-match-p "Target(s)" prompt)
                           "//foo:hello")
                          ((string-match-p "Extra Buck2 flags" prompt)
                           "--keep-going")
                          ((string-match-p "Program arguments" prompt)
                           "arg")
                          (t "")))))
              (let ((out (buck2-run 4)))
                (buck2-test--wait-for-process out)
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<run>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<--keep-going>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<//foo:hello>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<-->") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<arg>") (buffer-string)))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-query-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (cl-letf (((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (if (string-match-p "query expression" prompt)
                             "deps(//foo:hello)"
                           ""))))
              (let ((out (buck2-query)))
                (buck2-test--wait-for-process out)
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<query>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<deps(//foo:hello)>")
                           (buffer-string))))))
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "")))
              (should-error (buck2-query) :type 'user-error)))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-last-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args '("--config" "a=b"))
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let* ((first (buck2-build))
                   (second (progn
                             (buck2-test--wait-for-process first)
                             (buck2-last-command))))
              (buck2-test--wait-for-process second)
              (should (equal (buffer-name first) "*buck2-build*"))
              (should (equal (buffer-name second) "*buck2-build*<2>"))
              (dolist (out (list first second))
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<--config>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<a=b>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<//foo:>") (buffer-string)))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-keymap-prefix ()
  (let ((old buck2-keymap-prefix))
    (unwind-protect
        (progn
          (customize-set-variable 'buck2-keymap-prefix "C-c x")
          (with-temp-buffer
            (buck2-mode 1)
            (should (eq (key-binding (kbd "C-c x b")) 'buck2-build))
            (should-not (eq (key-binding (kbd "C-c b b")) 'buck2-build))))
      (customize-set-variable 'buck2-keymap-prefix old))))

(provide 'buck2-test)

;;; buck2-test.el ends here
