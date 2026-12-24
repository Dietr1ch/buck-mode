;;; buck-test.el --- ERT tests for buck-mode -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Run with:
;;   emacs --batch -Q -L . -l test/buck-test.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'buck-mode)

(defun buck-test--write (file contents)
  "Write CONTENTS to FILE, creating parent directories."
  (make-directory (file-name-directory file) t)
  (write-region contents nil file nil 'silent))

(defun buck-test--make-project ()
  "Create a temporary Buck2 project and return its root directory."
  (let ((root (file-name-as-directory
               (make-temp-file "buck-test-project-" t))))
    (buck-test--write (expand-file-name ".buckroot" root) "")
    (buck-test--write (expand-file-name ".buckconfig" root)
                       "[cells]\nroot = .\n")
    (buck-test--write (expand-file-name ".buckconfig.d/cells" root)
                       "[cells]\nsrc = src\n")
    (buck-test--write (expand-file-name "foo/BUCK" root)
                       (concat "genrule(\n"
                               "    name = \"hello\",\n"
                               "    srcs = [\"a.txt\"],\n"
                               "    deps = [\"//\"],\n"
                               ")\n"))
    (buck-test--write (expand-file-name "src/package/BUCK" root)
                       (concat "genrule(\n"
                               "    name = \"hello\",\n"
                               "    deps = [\"//\"],\n"
                               ")\n"))
    (buck-test--write (expand-file-name "src/.buckconfig" root)
                       "# Cell-local configuration.\n")
    (buck-test--write (expand-file-name "foo/sub/file.bzl" root)
                       "x = 1\n")
    (buck-test--write (expand-file-name "foo/plain.txt" root)
                       "x = 1\n")
    (buck-test--write (expand-file-name "bar/plain.txt" root)
                       "x = 1\n")
    root))

(defmacro buck-test--with-project (&rest body)
  "Run BODY with `root' bound to a temporary Buck2 project."
  (declare (indent 0))
  `(let ((root (buck-test--make-project)))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defmacro buck-test--with-file-buffer (file &rest body)
  "Run BODY in a buffer visiting FILE, then kill that buffer."
  (declare (indent 1))
  `(let ((buffer (find-file-noselect ,file)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (with-current-buffer buffer
         (set-buffer-modified-p nil))
       (kill-buffer buffer))))

(defun buck-test--kill-buck-buffers ()
  "Delete all Buck2 output buffers and their processes."
  (dolist (buffer (buffer-list))
    (when (string-match-p "\\`\\*buck-" (buffer-name buffer))
      (when (get-buffer-process buffer)
        (delete-process (get-buffer-process buffer)))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun buck-test--fake-executable (root)
  "Create a fake Buck2 executable in ROOT and return its path."
  (let ((script (expand-file-name "fake-buck" root)))
    (buck-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "if [ \"$1\" = targets ]; then exit 0; fi\n"
      "for arg in \"$@\"; do printf '<%s>\\n' \"$arg\"; done\n"
      "sleep \"${BUCK_TEST_SLEEP:-0}\"\n"
      "printf 'fake buck output\\n'\n"))
    (set-file-modes script #o755)
    script))

(defun buck-test--fake-output-executable (root output &optional exit-code)
  "Create a fake Buck2 executable in ROOT that prints OUTPUT.
If EXIT-CODE is non-nil, exit with that status."
  (let ((script (expand-file-name "fake-buck-output" root)))
    (buck-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "cat <<'BUCK_TEST_OUTPUT'\n"
      output
      (unless (string-suffix-p "\n" output) "\n")
      "BUCK_TEST_OUTPUT\n"
      (when exit-code
        (format "exit %d\n" exit-code))))
    (set-file-modes script #o755)
    script))

(defun buck-test--fake-targets-executable (root)
  "Create a fake Buck2 executable for target queries in ROOT."
  (let ((script (expand-file-name "fake-buck-targets" root)))
    (buck-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "sleep \"${BUCK_TEST_SLEEP:-0}\"\n"
      "printf '[fake] targets query\\n' >&2\n"
      "case \"$*\" in\n"
      "  *\"//foo:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//foo\",\"name\":\"bar\",\"buck.type\":\"prelude//rust/rules.bzl:rust_test\"}' '{\"buck.package\":\"root//foo\",\"name\":\"baz\",\"buck.type\":\"prelude//rust/rules.bzl:rust_binary\"}'\n"
      "    ;;\n"
      "  *\"src//package:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"src//package\",\"name\":\"hello\",\"buck.type\":\"prelude//rust/rules.bzl:rust_library\"}'\n"
      "    ;;\n"
      "  *\"//:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//\",\"name\":\"hello\",\"buck.type\":\"prelude//rust/rules.bzl:rust_binary\"}'\n"
      "    ;;\n"
      "  *)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//foo\",\"name\":\"bar\",\"buck.type\":\"prelude//rust/rules.bzl:rust_test\"}'\n"
      "    ;;\n"
      "esac\n"))
    (set-file-modes script #o755)
    script))

(defun buck-test--fake-query-targets-executable (root)
  "Create a fake Buck2 executable that fails targets and serves query."
  (let ((script (expand-file-name "fake-buck-query-targets" root)))
    (buck-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "if [ \"$1\" = targets ]; then\n"
      "  printf '[fake] targets failed\\n' >&2\n"
      "  exit 1\n"
      "fi\n"
      "if [ \"$1\" = uquery ]; then\n"
      "  printf '[fake] query warning\\n' >&2\n"
      "  cat <<'BUCK_TEST_QUERY'\n"
      "{\n"
      "  \"//foo:bar\": {\"buck.type\": \"rust_test\"},\n"
      "  \"//foo:baz\": {\"buck.type\": \"rust_binary\"}\n"
      "}\n"
      "BUCK_TEST_QUERY\n"
      "  exit 0\n"
      "fi\n"
      "exit 1\n"))
    (set-file-modes script #o755)
    script))

(defun buck-test--fake-file-targets-executable (root)
  "Create a fake Buck2 executable that prints `BUCK_TEST_TARGET_FILE'."
  (let ((script (expand-file-name "fake-buck-file-targets" root)))
    (buck-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "sleep \"${BUCK_TEST_SLEEP:-0}\"\n"
      "cat \"${BUCK_TEST_TARGET_FILE:?}\"\n"))
    (set-file-modes script #o755)
    script))

(defun buck-test--write-targets-file (file names &optional package)
  "Write JSON-lines target data for NAMES to FILE.
PACKAGE defaults to `root//foo'."
  (let ((package (or package "root//foo")))
    (buck-test--write
     file
     (concat
      (mapconcat
       (lambda (name)
         (format "{\"buck.package\":\"%s\",\"name\":\"%s\"}"
                 package name))
       names "\n")
      "\n"))))

(defun buck-test--reset-target-fetches ()
  "Clear in-flight Buck2 target fetch state."
  (clrhash buck--target-fetches))

(defun buck-test--wait-for-targets (scope)
  "Wait until the target fetch for SCOPE finishes in the current project."
  (let ((key (buck--target-key scope))
        (deadline (+ (float-time) 5)))
    (while (and (gethash key buck--target-fetches)
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not (gethash key buck--target-fetches))))

(defun buck-test--wait-for-process (buffer)
  "Wait until BUFFER's process exits."
  (let ((deadline (+ (float-time) 5)))
    (while (and (get-buffer-process buffer)
                (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (should-not (get-buffer-process buffer)))

(ert-deftest buck-test-mode-detection ()
  (buck-test--with-project
    (let ((modeline-file (expand-file-name "mode-line-file" root))
          (shebang-file (expand-file-name "shebang-file" root)))
      (buck-test--write modeline-file
                         "# -*- mode: starlark -*-\nx = 1\n")
      (buck-test--write shebang-file
                         "#!/usr/bin/env starlark\nx = 1\n")
      (dolist (file (list (expand-file-name "foo/BUCK" root)
                          (expand-file-name "foo/sub/file.bzl" root)
                          modeline-file
                          shebang-file))
        (buck-test--with-file-buffer file
          (should (eq major-mode 'buck-starlark-mode))
          (should (bound-and-true-p buck-mode))
          (should (memq 'buck-completion-at-point
                        completion-at-point-functions))))
      (buck-test--with-file-buffer (expand-file-name "foo/BUCK" root)
        (should (eq (key-binding (kbd "C-c b b")) 'buck-build))))))

(ert-deftest buck-test-version ()
  (should (commandp 'buck-mode-version))
  (let ((source-version (buck--source-version)))
    (should (stringp source-version))
    (should (string-match-p "\\`[0-9]+\\.[0-9]+" source-version))
    (should (equal (buck-mode-version) source-version))
    (let (message-text)
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq message-text
                         (apply #'format format-string args)))))
        (buck-mode-version t)
        (should (string-match-p "\\`buck-mode " message-text))
        (should (string-match-p
                 (regexp-quote source-version) message-text))
        (should (string-match-p "buck-mode\\.el" message-text))))
    (let (message-text)
      (cl-letf (((symbol-function 'buck--package-version)
                 (lambda () "20261223.194034"))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq message-text
                         (apply #'format format-string args)))))
        (should (equal (buck-mode-version t) source-version))
        (should (string-match-p
                 "installed package version 20261223\\.194034"
                 message-text)))))
  (let (message-text)
    (cl-letf (((symbol-function 'buck--source-version) (lambda () nil))
              ((symbol-function 'buck--package-version)
               (lambda () "20261223.194034"))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq message-text (apply #'format format-string args)))))
      (should (equal (buck-mode-version t) "20261223.194034"))
      (should (string-match-p "\\`buck-mode 20261223\\.194034"
                              message-text)))))

(ert-deftest buck-test-autoloaded-commands-bind-customization ()
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (program (if (file-executable-p emacs) emacs invocation-name))
         (directory (file-name-directory (locate-library "buck-commands")))
         (output (generate-new-buffer " *buck-test-autoload*")))
    (unwind-protect
        (progn
          (should
           (zerop
            (call-process
             program nil output nil
             "--batch" "-Q" "-L" directory
             "--eval" "(setq load-prefer-newer t)"
             "--eval"
             (concat
              "(progn (require 'buck-commands) "
              "(princ (format \"%S|%S|%S|%S|%S\" "
              "(boundp 'buck-extra-args) buck-extra-args "
              "(boundp 'buck-executable) buck-dwim-enabled "
              "buck-command-timeout)))"))))
          (with-current-buffer output
            (should (equal (buffer-string) "t|nil|t|t|5"))))
      (kill-buffer output))))

(ert-deftest buck-test-indentation ()
  (with-temp-buffer
    (insert "genrule(\nname = \"x\",\n)\n")
    (buck-starlark-mode)
    (goto-char (point-min))
    (forward-line 1)
    (indent-for-tab-command)
    (should (= (current-indentation) 4)))
  (with-temp-buffer
    (insert "x = [\n1,\n]\n")
    (buck-starlark-mode)
    (goto-char (point-min))
    (forward-line 1)
    (indent-for-tab-command)
    (should (= (current-indentation) 4))))

(ert-deftest buck-test-font-lock ()
  (with-temp-buffer
    (insert (concat "# comment\n"
                    "load(\"//foo:bar\", \"x\")\n"
                    "@decorator\n"
                    "def fn(a = 0x10):\n"
                    "    return [\"str\", True]\n"
                    "rule(name = \"r\")\n"))
    (buck-starlark-mode)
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

(ert-deftest buck-test-dwim ()
  (buck-test--with-project
    (buck-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (should (equal (buck-dwim-target) "//foo:"))
      (goto-char (point-min))
      (search-forward "hello")
      (should (equal (buck-dwim-target) "//foo:hello"))
      (goto-char (point-min))
      (search-forward "srcs")
      (should (equal (buck-dwim-target) "//foo:hello")))
    (buck-test--with-file-buffer (expand-file-name "foo/sub/file.bzl" root)
      (should (equal (buck-dwim-target) "//foo:"))
      (should (equal (buck--buffer-package-name) "foo")))
    (buck-test--with-file-buffer (expand-file-name "src/package/BUCK" root)
      (should (equal (buck--buffer-package-name) "package"))
      (should (equal (buck-dwim-target) "src//package:"))
      (goto-char (point-min))
      (search-forward "hello")
      (should (equal (buck-dwim-target) "src//package:hello")))
    (buck-test--with-file-buffer (expand-file-name "bar/plain.txt" root)
      (should-error (buck-dwim-target) :type 'user-error))))

(ert-deftest buck-test-region-targets ()
  (with-temp-buffer
    (insert "deps = [\"//foo:bar\", \":baz\", \"x\"]")
    (let ((transient-mark-mode t))
      (push-mark (point-min) t t)
      (goto-char (point-max))
      (should (equal (buck--targets-in-region)
                     '("//foo:bar" ":baz"))))))

(ert-deftest buck-test-cell-config-sources ()
  (buck-test--with-project
    ;; A cell-local .buckconfig must not move the project root.
    (should (equal (file-name-as-directory
                    (buck--project-root (expand-file-name "src/package" root)))
                   root))
    (buck-test--write (expand-file-name ".buckconfig.local" root)
                       "[cells]\nlocal = local\n")
    (buck-test--write (expand-file-name "local/BUCK" root)
                       "genrule(\n    name = \"hello\",\n)\n")
    (buck-test--with-file-buffer (expand-file-name "local/BUCK" root)
      (should (equal (buck--buffer-package-target) "local//:")))
    ;; A nested .buckroot bounds project-root discovery.
    (let ((nested (expand-file-name "nested/" root)))
      (buck-test--write (expand-file-name ".buckroot" nested) "")
      (buck-test--write (expand-file-name ".buckconfig" nested)
                         "[cells]\nroot = .\n")
      (should (equal (file-name-as-directory (buck--project-root nested))
                     (file-name-as-directory nested))))))

(ert-deftest buck-test-command-args ()
  (let ((buck-extra-args '("--config" "a=b")))
    (should (equal (buck--command-args "build"
                                        '("--keep-going")
                                        '("//foo:"))
                   '("build" "--config" "a=b" "--keep-going" "//foo:")))))

(ert-deftest buck-test-build-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args '("--flag a b"))
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let ((out (buck-build)))
              (buck-test--wait-for-process out)
              (should (equal (buffer-name out) "*buck-build*"))
              (with-current-buffer out
                (should (eq major-mode 'buck-compilation-mode))
                (should (string-match-p
                         (regexp-quote "<build>") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "<--flag a b>") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "<//foo:>") (buffer-string)))
                (should (string-match-p
                         "fake buck output" (buffer-string))))
              (should (equal buck--last-command
                             '("build" "build" "--flag a b" "//foo:")))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-cell-build-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "src/package/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (goto-char (point-min))
            (should (equal (buck--buffer-package-target) "src//package:"))
            (let ((out (buck-build)))
              (buck-test--wait-for-process out)
              (with-current-buffer out
                (should (string-match-p
                         (regexp-quote "<src//package:>") (buffer-string)))))
            (should (equal buck--last-command
                           '("build" "build" "src//package:"))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-off-target-selection ()
  (buck-test--with-project
    (buck-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (let ((buck-dwim-enabled t))
        (goto-char (point-min))
        ;; Build and test off-target use the package target directly.
        (cl-letf (((symbol-function 'buck--fetch-target-data-sync)
                   (lambda (&rest _)
                     (error "Target discovery should be skipped")))
                 ((symbol-function 'buck--read-targets)
                   (lambda (&rest _) (error "Target prompt should be skipped")))
                 ((symbol-function 'buck--read-extra-args)
                  (lambda () (error "Extra flags must not be prompted")))
                  ((symbol-function 'buck--run)
                   (lambda (kind args) (list kind args))))
          (should (equal (buck-build) '("build" ("build" "//foo:"))))
          (should (equal (buck-test) '("test" ("test" "//foo:")))))
        ;; At-point targets win and skip target discovery.
        (goto-char (point-min))
        (search-forward "hello")
        (cl-letf (((symbol-function 'buck--fetch-target-data-sync)
                   (lambda (&rest _) (error "Target discovery should be skipped")))
                  ((symbol-function 'buck--read-extra-args)
                   (lambda () (error "Extra flags must not be prompted")))
                  ((symbol-function 'buck--run)
                   (lambda (kind args) (list kind args))))
          (should (equal (buck-build)
                         '("build" ("build" "//foo:hello")))))))))

(ert-deftest buck-test-extra-flags-gating ()
  (buck-test--with-project
    (buck-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (let* ((buck-dwim-enabled t)
             (flags-read nil))
        (cl-letf (((symbol-function 'buck--read-targets)
                   (lambda (&rest _) '("//foo:bar")))
                  ((symbol-function 'buck--read-extra-args)
                   (lambda ()
                     (setq flags-read t)
                     '("--flag")))
                  ((symbol-function 'buck--run)
                   (lambda (kind args) (list kind args))))
          (let ((buck--prompt-extra-flags t))
            (should (equal (buck-build '(4))
                           '("build" ("build" "--flag" "//foo:bar")))))
          (should flags-read)
          (setq flags-read nil)
          (let ((buck--prompt-extra-flags nil))
            (should (equal (buck-build '(4))
                           '("build" ("build" "//foo:bar")))))
          (should-not flags-read))))))

(ert-deftest buck-test-concurrent-buffers ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck-dwim-enabled t)
           (buck--last-command nil)
           (process-environment
            (cons "BUCK_TEST_SLEEP=0.2" process-environment)))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let ((first (buck-test))
                  (second (buck-test)))
              (should-not (eq first second))
              (should (equal (buffer-name first) "*buck-test*"))
              (should (equal (buffer-name second) "*buck-test*<2>"))
              (buck-test--wait-for-process first)
              (buck-test--wait-for-process second)
              (with-current-buffer first
                (should (string-match-p
                         "fake buck output" (buffer-string))))
              (with-current-buffer second
                (should (string-match-p
                         "fake buck output" (buffer-string))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-targets-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let ((out (buck-targets)))
              (buck-test--wait-for-targets "//foo:")
              (should (equal (buffer-name out) "*buck-targets*"))
              (with-current-buffer out
                (should (eq major-mode 'buck-compilation-mode))
                (should (string-match-p
                         (regexp-quote "Targets for //foo:") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "//foo:bar") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "//foo:baz") (buffer-string))))
              (should (equal buck--last-command
                             '("targets" "//foo:" nil)))
              (let ((second (buck-last-command)))
                (buck-test--wait-for-targets "//foo:")
                (should (equal (buffer-name second) "*buck-targets*<2>"))
                (with-current-buffer second
                  (should (string-match-p
                           (regexp-quote "//foo:bar") (buffer-string)))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-parsing ()
  (let ((text (concat
               "[2026-12-23T14:03:48.743-03:00] Starting new buck2 daemon...\n"
               "{\"buck.package\":\"root//foo\",\"name\":\"bar\"}\n"
               "{\"buck.package\":\"root//foo\",\"name\":\"baz\"}\n"
               "{\"buck.package\":\"root//\",\"name\":\"hello\"}\n"
               "{\"buck.package\":\"other//pkg\",\"name\":\"qux\"}\n"
               "root//foo:bar\n"
               "[2026-12-23T14:03:48.743-03:00] Build ID: abc\n"
               "{not json\n")))
    (should (equal (buck--parse-target-output text "root")
                   '("//:hello" "//foo:bar" "//foo:baz" "other//pkg:qux")))))

(ert-deftest buck-test-target-fetch ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (should (equal (buck--root-cell-name root) "root"))
            (should (equal (buck--fetch-targets-sync "//foo:" 5)
                           '("//foo:bar" "//foo:baz")))
            (should (equal (buck--fetch-targets-sync "//:" 5)
                           '("//:hello"))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-cell-targets ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "src/package/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (should (equal (buck--buffer-package-target) "src//package:"))
            (should (equal (buck--fetch-targets-sync "src//package:" 5)
                           '("src//package:hello")))
            (should (equal (buck--target-candidate-list
                            "src//package:" '("src//package:hello"))
                           '("src//package:hello" ":hello")))
            (should (equal (buck--target-prompt-candidates
                            "src//package:" 'build)
                           '(":" "..." ":hello")))
            (let ((buck--completion-targets
                   (list '("src//package:hello"))))
              (goto-char (point-min))
              (search-forward "deps = [\"//")
              (let ((result (buck-completion-at-point)))
                (should result)
                (should (member "src//package:hello" (nth 2 result)))
                (should (member ":hello" (nth 2 result))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-query-fallback ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-query-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let ((result (buck--fetch-target-data-sync "//foo:" 5))
                  (kinds nil))
              (should (equal (car result) '("//foo:bar" "//foo:baz")))
              (setq kinds (cdr result))
              (should (equal (gethash "//foo:bar" kinds) "rust_test"))
            (should (equal (gethash "//foo:baz" kinds) "rust_binary")))
            (should (equal (buck--target-prompt-candidates "//foo:" 'build)
                           '(":" "..." ":bar" ":baz")))
            (should (equal (buck--target-prompt-targets "//foo:" 'test)
                           '("//foo:bar")))
            (should (equal (buck--target-prompt-targets "//foo:" 'run)
                           '("//foo:baz"))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-fetch-fresh ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-file-targets-executable root))
           (targets-file (expand-file-name "targets.json" root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (process-environment
            (cons (concat "BUCK_TEST_TARGET_FILE=" targets-file)
                  process-environment)))
      (unwind-protect
          (buck-test--with-file-buffer file
            (buck-test--write-targets-file targets-file '("one"))
            (should (equal (buck--fetch-targets-sync "//foo:" 5)
                           '("//foo:one")))
            (buck-test--write-targets-file targets-file '("two"))
            (should (equal (buck--fetch-targets-sync "//foo:" 5)
                           '("//foo:two"))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-fetch-callback ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-file-targets-executable root))
           (targets-file (expand-file-name "targets.json" root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (process-environment
            (cons (concat "BUCK_TEST_TARGET_FILE=" targets-file)
                  process-environment))
           (refreshed nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (buck-test--write-targets-file targets-file '("one"))
            (should (equal (buck--fetch-targets-sync "//foo:" 5)
                           '("//foo:one")))
            (buck-test--write-targets-file targets-file '("two"))
            (buck--fetch-targets
             "//foo:"
             (lambda (targets _kinds error)
               (should-not error)
               (setq refreshed targets)))
            (buck-test--wait-for-targets "//foo:")
            (should (equal refreshed '("//foo:two")))
            (should-not (gethash (buck--target-key "//foo:")
                                 buck--target-fetches)))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-fetch-project-scope ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-file-targets-executable root))
           (targets-a (expand-file-name "targets-a.json" root))
           (targets-b (expand-file-name "targets-b.json" root))
           (file-a (expand-file-name "foo/BUCK" root))
           (other-root (buck-test--make-project))
           (file-b (expand-file-name "foo/BUCK" other-root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (progn
            (buck-test--write-targets-file targets-a '("one"))
            (buck-test--write-targets-file targets-b '("two"))
            (buck-test--with-file-buffer file-a
              (let ((process-environment
                     (cons (concat "BUCK_TEST_TARGET_FILE=" targets-a)
                           process-environment)))
                (should (equal (buck--fetch-targets-sync "//foo:" 5)
                               '("//foo:one")))))
            (buck-test--with-file-buffer file-b
              (let ((process-environment
                     (cons (concat "BUCK_TEST_TARGET_FILE=" targets-b)
                           process-environment)))
                (should (equal (buck--fetch-targets-sync "//foo:" 5)
                               '("//foo:two"))))))
        (delete-directory other-root t)
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-completion ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (process-environment
            (cons "BUCK_TEST_SLEEP=0.2" process-environment)))
      (unwind-protect
          (buck-test--with-file-buffer file
            (goto-char (point-min))
            (search-forward "deps = [\"//")
            (let ((refreshed nil))
              (cl-letf (((symbol-function 'buck--refresh-completion)
                         (lambda (_buffer _point targets)
                           (setq refreshed targets))))
                (should-not (buck-completion-at-point))
                (should (gethash (buck--target-key "//foo:")
                                 buck--target-fetches))
                (buck-test--wait-for-targets "//foo:")
                (should (equal refreshed '("//foo:bar" "//foo:baz")))))
            (let ((buck--completion-targets
                   (list '("//foo:bar" "//foo:baz"))))
              (let ((result (buck-completion-at-point)))
                (should result)
                (should (>= (nth 1 result) (nth 0 result)))
                (let ((candidates (nth 2 result)))
                  (should (member "//foo:bar" candidates))
                  (should (member "//foo:baz" candidates))
                  (should (member ":bar" candidates))
                  (should (member ":baz" candidates)))))
            (goto-char (point-min))
            (search-forward "srcs = [\"")
            (should-not (buck-completion-at-point))
            (goto-char (point-min))
            (search-forward "name = \"hello")
            (should-not (buck-completion-at-point)))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-prompt ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (should (equal (buck--fetch-targets-sync "//foo:" 5)
                           '("//foo:bar" "//foo:baz")))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (prompt table &rest _)
                         (should (string-match-p "Target(s)" prompt))
                         (should (member ":" table))
                         (should (member "..." table))
                         (should (member ":bar" table))
                         (should (member ":baz" table))
                         (should-not (member "//foo:bar" table))
                         (should-not (member "//foo:baz" table))
                         (list ":bar"))))
              (should (equal (buck--read-targets 'build) '("//foo:bar")))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-prompt-crm-collection ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (cl-letf
                (((symbol-function 'completing-read-multiple)
                  (lambda (&rest _)
                    ;; Simulate a completion frontend that evaluates the CRM
                    ;; collection function before the minibuffer-local
                    ;; `crm-completion-table' binding is installed.
                    (with-current-buffer
                        (window-buffer (minibuffer-window))
                      (let ((completions
                             (all-completions "" #'crm--collection-fn)))
                        (dolist (candidate '(":" "..." ":bar" ":baz"))
                          (should (member candidate completions)))
                        (should-not (member "//foo:bar" completions))
                        (should-not (member "//foo:baz" completions))))
                    (list "//foo:bar"))))
              (should (equal (buck--read-targets 'build) '("//foo:bar")))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-prompt-helm-multi ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (cl-letf (((symbol-function 'buck--helm-completing-read-p)
                       (lambda () t))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _)
                         (should (eq (symbol-value
                                      'helm-comp-read-use-marked)
                                     t))
                         (list ":bar" ":baz")))
                      ((symbol-function 'completing-read-multiple)
                       (lambda (&rest _)
                         (error "Helm multi prompt should not use CRM"))))
              (should (equal (buck--read-targets 'build)
                             '("//foo:bar" "//foo:baz"))))
            ;; Run stays single-target via CRM.
            (cl-letf (((symbol-function 'buck--helm-completing-read-p)
                       (lambda () t))
                      ((symbol-function 'completing-read-multiple)
                       (lambda (&rest _) (list ":baz")))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _)
                         (error "Run prompt should use CRM"))))
              (should (equal (buck--read-targets 'run)
                             '("//foo:baz"))))
            ;; At least one target is required.
            (cl-letf (((symbol-function 'buck--helm-completing-read-p)
                       (lambda () t))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _) nil)))
              (should-error (buck--read-targets 'build)
                            :type 'user-error)))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-kind-filter ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (should (buck--target-test-rule-p
                     "prelude//rust/rules.bzl:rust_test"))
            (should (buck--target-test-rule-p "//rules:test_suite"))
            (should-not (buck--target-test-rule-p
                         "prelude//rust/rules.bzl:rust_binary"))
            (should-not (buck--target-test-rule-p "//tools:test_runner"))
            (should (buck--target-binary-rule-p
                     "prelude//rust/rules.bzl:rust_binary"))
            (should-not (buck--target-binary-rule-p
                         "prelude//rust/rules.bzl:rust_test"))
            (should-not (buck--target-binary-rule-p
                         "prelude//rust/rules.bzl:rust_library"))
            (should (equal (buck--target-prompt-targets "//foo:" 'build)
                           '("//foo:bar" "//foo:baz")))
            (should (equal (buck--target-prompt-targets "//foo:" 'test)
                           '("//foo:bar")))
            (should (equal (buck--target-prompt-targets "//foo:" 'run)
                           '("//foo:baz")))
            (should (equal (buck--target-prompt-candidates "//foo:" 'build)
                           '(":" "..." ":bar" ":baz")))
            (should (equal (buck--target-prompt-candidates "//foo:" 'test)
                           '(":" "..." ":bar")))
            (should (equal (buck--target-prompt-candidates "//foo:" 'run)
                           '(":baz")))
            (should (equal (buck--package-recursive-pattern "//foo:")
                           "//foo/..."))
            (should (equal (buck--package-recursive-pattern "src//pkg:")
                           "src//pkg/..."))
            (should (equal (buck--package-recursive-pattern "//:") "//..."))
            (should (equal (buck--package-recursive-pattern "src//:")
                           "src//..."))
            (should (equal (buck--expand-target-shorthand "//foo:" ":")
                           "//foo:"))
            (should (equal (buck--expand-target-shorthand "//foo:" "...")
                           "//foo/..."))
            (should (equal (buck--expand-target-shorthand "//foo:" ":bar")
                           "//foo:bar"))
            (should (equal (buck--expand-target-shorthand
                            "//foo:" "//foo:bar")
                           "//foo:bar"))
            (should (equal (buck--dwim-targets 'run) '("//foo:baz")))
            (let ((prompt nil)
                  (table nil))
              (cl-letf (((symbol-function 'buck--target-prompt-targets)
                         (lambda (&rest _)
                           '("//foo:baz" "//foo:qux")))
                        ((symbol-function 'buck--target-prompt-candidates)
                         (lambda (&rest _)
                           '("//foo:baz" "//foo:qux")))
                        ((symbol-function 'completing-read-multiple)
                         (lambda (prompt-arg table-arg &rest _)
                           (setq prompt prompt-arg
                                 table table-arg)
                           (list "//foo:baz"))))
                (should (equal (buck--dwim-targets 'run)
                               '("//foo:baz"))))
              (should (equal prompt "Target(s): "))
              (should (equal table '("//foo:baz" "//foo:qux"))))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (prompt table &rest _)
                         (should (equal prompt
                                        "Target(s) (default :baz): "))
                         (should (equal table '(":baz")))
                         (list "//foo:baz"))))
              (should (equal (buck--read-targets 'run) '("//foo:baz"))))
            (cl-letf (((symbol-function 'buck--read-targets)
                       (lambda (&rest _)
                         (error "Target prompt should be skipped")))
                      ((symbol-function 'read-string)
                       (lambda (&rest _)
                         (error "Program args should not be prompted")))
                      ((symbol-function 'buck--read-extra-args)
                       (lambda ()
                         (error "Extra flags should not be prompted")))
                      ((symbol-function 'buck--run)
                       (lambda (kind args) (list kind args))))
              (should (equal (buck-run)
                             '("run" ("run" "//foo:baz")))))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (prompt table &rest _)
                         (should (equal prompt
                                        "Target(s) (default :): "))
                         (should (equal table
                                        '(":" "..." ":bar")))
                         (list ":bar")))
                      ((symbol-function 'buck--run)
                       (lambda (kind args) (list kind args)))
                      ((symbol-function 'buck--read-extra-args)
                       (lambda ()
                         (error "Extra flags should not be prompted"))))
              (let ((buck--prompt-extra-flags nil))
                (should (equal (buck-test '(4))
                               '("test" ("test" "//foo:bar")))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-target-prompt-package-wide ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (buck-test--reset-target-fetches)
    (let* ((fake (buck-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (prompt nil)
           (table nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (goto-char (point-min))
            (search-forward "name = \"hello\"")
            (should (equal (buck--rule-target-at-point) "//foo:hello"))
            (let ((fallback-prompt nil)
                  (fallback-table nil))
              (cl-letf (((symbol-function 'buck--fetch-target-data-sync)
                         (lambda (&rest _)
                           (error "Target discovery failed")))
                        ((symbol-function 'completing-read-multiple)
                         (lambda (prompt-arg table-arg &rest _)
                           (setq fallback-prompt prompt-arg
                                 fallback-table table-arg)
                           (list ":"))))
                (should (equal (buck--read-targets 'test)
                               '("//foo:"))))
              (should (equal fallback-prompt
                             "Target(s) (default :): "))
              (should (equal fallback-table
                             '(":" "..."))))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (prompt-arg table-arg &rest _)
                         (setq prompt prompt-arg
                               table table-arg)
                         (list "//foo:bar")))
                      ((symbol-function 'buck--run)
                       (lambda (kind args) (list kind args)))
                      ((symbol-function 'buck--read-extra-args)
                       (lambda ()
                         (error "Extra flags should not be prompted"))))
              (let ((buck--prompt-extra-flags nil))
                (should (equal (buck-build '(4))
                               '("build" ("build" "//foo:bar")))))))
        (buck-test--kill-buck-buffers))
      (should (equal prompt "Target(s) (default :): "))
      (should (member ":" table))
      (should (member "..." table))
      (should (member ":bar" table))
      (should (member ":baz" table))
      (should-not (member "//foo:" table))
      (should-not (member "//foo/..." table))
      (should-not (member "//foo:bar" table))
      (should-not (member "//foo:baz" table)))))

(ert-deftest buck-test-run-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (goto-char (point-min))
            (search-forward "hello")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _)
                         (error "Program args should not be prompted"))))
              (let ((out (buck-run)))
                (buck-test--wait-for-process out)
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<run>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<//foo:hello>") (buffer-string)))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-prefix-prompts ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (cl-letf (((symbol-function 'buck--target-prompt-candidates)
                       (lambda (_package &rest _) '("//foo:hello")))
                      ((symbol-function 'completing-read-multiple)
                       (lambda (prompt table &rest _)
                         (should (string-match-p "Target(s)" prompt))
                         (should (equal table '("//foo:hello")))
                         (list "//foo:hello")))
                      ((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (cond
                          ((string-match-p "Extra Buck2 flags" prompt)
                           "--keep-going")
                          ((string-match-p "Program arguments" prompt)
                           "arg")
                          (t "")))))
              (let ((out (buck-run 4)))
                (buck-test--wait-for-process out)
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
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-query-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (cl-letf (((symbol-function 'read-string)
                       (lambda (prompt &rest _)
                         (if (string-match-p "query expression" prompt)
                             "deps(//foo:hello)"
                           ""))))
              (let ((out (buck-query)))
                (buck-test--wait-for-process out)
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<uquery>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<deps(//foo:hello)>")
                           (buffer-string))))))
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "")))
              (should-error (buck-query) :type 'user-error)))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-last-command ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((fake (buck-test--fake-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args '("--config" "a=b"))
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let* ((first (buck-build))
                   (second (progn
                             (buck-test--wait-for-process first)
                             (buck-last-command))))
              (buck-test--wait-for-process second)
              (should (equal (buffer-name first) "*buck-build*"))
              (should (equal (buffer-name second) "*buck-build*<2>"))
              (dolist (out (list first second))
                (with-current-buffer out
                  (should (string-match-p
                           (regexp-quote "<--config>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<a=b>") (buffer-string)))
                  (should (string-match-p
                           (regexp-quote "<//foo:>") (buffer-string)))))))
        (buck-test--kill-buck-buffers)))))

(ert-deftest buck-test-keymap-prefix ()
  (let ((old buck-keymap-prefix))
    (unwind-protect
        (progn
          (customize-set-variable 'buck-keymap-prefix "C-c x")
          (with-temp-buffer
            (buck-mode 1)
            (should (eq (key-binding (kbd "C-c x b")) 'buck-build))
            (should-not (eq (key-binding (kbd "C-c b b")) 'buck-build))))
      (customize-set-variable 'buck-keymap-prefix old))))

(ert-deftest buck-test-compilation-highlighting ()
  (with-temp-buffer
    (insert (concat
             "[2026-12-23T14:03:48.743-03:00] ✓ Pass: root//:pass (0.0s)\n"
             "[2026-12-23T14:03:48.743-03:00] ✗ Fail: root//:fail (0.0s)\n"
             "[2026-12-23T14:03:48.743-03:00] ○ Skip: root//:skip (0.0s)\n"
             "PASS    <100ms  1 Passed   0 Skipped   0 Failed   //:pass\n"
             "FAIL    <100ms  0 Passed   0 Skipped   1 Failed   //:fail\n"
             "SKIP    <100ms  0 Passed   1 Skipped   0 Failed   //:skip\n"
             "Tests finished: Pass 1. Fail 1. Timeout 0. Fatal 0. Skip 0.\n"
             "    0: error: Example error\n"
             "    1: warning: Example warning\n"))
    (buck-compilation-mode)
    (font-lock-ensure)
    (cl-flet ((faces-at (needle)
                (goto-char (point-min))
                (search-forward needle)
                (let ((face (get-text-property (match-beginning 0) 'face)))
                  (if (listp face) face (list face)))))
      (should (memq 'buck-test-pass (faces-at "✓ Pass")))
      (should (memq 'buck-test-fail (faces-at "✗ Fail")))
      (should (memq 'buck-test-skip (faces-at "○ Skip")))
      (should (memq 'buck-test-pass (faces-at "PASS    <100ms")))
      (should (memq 'buck-test-fail (faces-at "FAIL    <100ms")))
      (should (memq 'buck-test-skip (faces-at "SKIP    <100ms")))
      (should-not (memq 'buck-test-pass (faces-at "Pass 1")))
      (should (memq 'compilation-error (faces-at "error:")))
      (should (memq 'compilation-warning (faces-at "warning:"))))))

(ert-deftest buck-test-diagnostic-navigation ()
  (buck-test--with-project
    (buck-test--kill-buck-buffers)
    (let* ((sample
            (concat
             "BUILD FAILED\n"
             "Error evaluating build file: `root//:BUCK`\n"
             "\n"
             "Caused by:\n"
             "    0: error: Error coercing attribute `srcs`\n"
             "        --> foo/BUCK:2:5\n"
             "         |\n"
             "       2 |     name = \"hello\",\n"
             "         |     ^\n"
             "       Traceback (most recent call last):\n"
             "         * BUCK:1, in <module>\n"))
           (fake (buck-test--fake-output-executable root sample 3))
           (file (expand-file-name "foo/BUCK" root))
           (buck-executable fake)
           (buck-extra-args nil)
           (buck-dwim-enabled t)
           (buck--last-command nil))
      (unwind-protect
          (buck-test--with-file-buffer file
            (let ((out (buck-build)))
              (buck-test--wait-for-process out)
              (with-current-buffer out
                (should (equal default-directory
                               (file-name-as-directory root))))
              (should (eq next-error-last-buffer out))
              (next-error 1)
              (let ((target (window-buffer (selected-window))))
                (should (equal (buffer-file-name target)
                               (expand-file-name "foo/BUCK" root)))
                (with-current-buffer target
                  (should (= (line-number-at-pos) 2)))))
              (should-error (next-error 1) :type 'user-error))
        (buck-test--kill-buck-buffers)))))

(provide 'buck-test)

;;; buck-test.el ends here
