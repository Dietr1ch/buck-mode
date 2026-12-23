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
    (buck2-test--write (expand-file-name ".buckroot" root) "")
    (buck2-test--write (expand-file-name ".buckconfig" root)
                       "[cells]\nroot = .\n")
    (buck2-test--write (expand-file-name ".buckconfig.d/cells" root)
                       "[cells]\nsrc = src\n")
    (buck2-test--write (expand-file-name "foo/BUCK" root)
                       (concat "genrule(\n"
                               "    name = \"hello\",\n"
                               "    srcs = [\"a.txt\"],\n"
                               "    deps = [\"//\"],\n"
                               ")\n"))
    (buck2-test--write (expand-file-name "src/package/BUCK" root)
                       (concat "genrule(\n"
                               "    name = \"hello\",\n"
                               "    deps = [\"//\"],\n"
                               ")\n"))
    (buck2-test--write (expand-file-name "src/.buckconfig" root)
                       "# Cell-local configuration.\n")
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
      "if [ \"$1\" = targets ]; then exit 0; fi\n"
      "for arg in \"$@\"; do printf '<%s>\\n' \"$arg\"; done\n"
      "sleep \"${BUCK2_TEST_SLEEP:-0}\"\n"
      "printf 'fake buck2 output\\n'\n"))
    (set-file-modes script #o755)
    script))

(defun buck2-test--fake-output-executable (root output &optional exit-code)
  "Create a fake Buck2 executable in ROOT that prints OUTPUT.
If EXIT-CODE is non-nil, exit with that status."
  (let ((script (expand-file-name "fake-buck2-output" root)))
    (buck2-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "cat <<'BUCK2_TEST_OUTPUT'\n"
      output
      (unless (string-suffix-p "\n" output) "\n")
      "BUCK2_TEST_OUTPUT\n"
      (when exit-code
        (format "exit %d\n" exit-code))))
    (set-file-modes script #o755)
    script))

(defun buck2-test--fake-targets-executable (root)
  "Create a fake Buck2 executable for target queries in ROOT."
  (let ((script (expand-file-name "fake-buck2-targets" root)))
    (buck2-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "sleep \"${BUCK2_TEST_SLEEP:-0}\"\n"
      "printf '[fake] targets query\\n' >&2\n"
      "case \"$*\" in\n"
      "  *\"//foo:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//foo\",\"name\":\"bar\"}' '{\"buck.package\":\"root//foo\",\"name\":\"baz\"}'\n"
      "    ;;\n"
      "  *\"src//package:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"src//package\",\"name\":\"hello\"}'\n"
      "    ;;\n"
      "  *\"//:\"*)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//\",\"name\":\"hello\"}'\n"
      "    ;;\n"
      "  *)\n"
      "    printf '%s\\n' '{\"buck.package\":\"root//foo\",\"name\":\"bar\"}'\n"
      "    ;;\n"
      "esac\n"))
    (set-file-modes script #o755)
    script))

(defun buck2-test--fake-file-targets-executable (root)
  "Create a fake Buck2 executable that prints `BUCK2_TEST_TARGET_FILE'."
  (let ((script (expand-file-name "fake-buck2-file-targets" root)))
    (buck2-test--write
     script
     (concat
      "#!/usr/bin/env bash\n"
      "sleep \"${BUCK2_TEST_SLEEP:-0}\"\n"
      "cat \"${BUCK2_TEST_TARGET_FILE:?}\"\n"))
    (set-file-modes script #o755)
    script))

(defun buck2-test--write-targets-file (file names &optional package)
  "Write JSON-lines target data for NAMES to FILE.
PACKAGE defaults to `root//foo'."
  (let ((package (or package "root//foo")))
    (buck2-test--write
     file
     (concat
      (mapconcat
       (lambda (name)
         (format "{\"buck.package\":\"%s\",\"name\":\"%s\"}"
                 package name))
       names "\n")
      "\n"))))

(defun buck2-test--reset-target-cache ()
  "Clear cached and in-flight Buck2 target data."
  (clrhash buck2--target-cache)
  (clrhash buck2--target-fetches))

(defun buck2-test--wait-for-targets (scope)
  "Wait until the target fetch for SCOPE finishes in the current project."
  (let ((key (buck2--target-key scope))
        (deadline (+ (float-time) 5)))
    (while (and (gethash key buck2--target-fetches)
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not (gethash key buck2--target-fetches))))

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
          (should (bound-and-true-p buck2-mode))
          (should (memq 'buck2-completion-at-point
                        completion-at-point-functions))))
      (buck2-test--with-file-buffer (expand-file-name "foo/BUCK" root)
        (should (eq (key-binding (kbd "C-c b b")) 'buck2-build))))))

(ert-deftest buck2-test-version ()
  (should (commandp 'buck2-version))
  (let ((version (buck2-version)))
    (should (stringp version))
    (should (string-match-p "\\`[0-9]+\\.[0-9]+" version)))
  (let (message-text)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq message-text (apply #'format format-string args)))))
      (buck2-version t)
      (should (string-match-p "\\`buck2-mode " message-text))
      (should (string-match-p "buck2-mode\\.el" message-text)))))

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
      (should (equal (buck2-dwim-target) "//foo:"))
      (should (equal (buck2--buffer-package-name) "foo")))
    (buck2-test--with-file-buffer (expand-file-name "src/package/BUCK" root)
      (should (equal (buck2--buffer-package-name) "package"))
      (should (equal (buck2-dwim-target) "src//package:"))
      (goto-char (point-min))
      (search-forward "hello")
      (should (equal (buck2-dwim-target) "src//package:hello")))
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

(ert-deftest buck2-test-cell-config-sources ()
  (buck2-test--with-project
    ;; A cell-local .buckconfig must not move the project root.
    (should (equal (file-name-as-directory
                    (buck2--project-root (expand-file-name "src/package" root)))
                   root))
    (buck2-test--write (expand-file-name ".buckconfig.local" root)
                       "[cells]\nlocal = local\n")
    (buck2-test--write (expand-file-name "local/BUCK" root)
                       "genrule(\n    name = \"hello\",\n)\n")
    (buck2-test--with-file-buffer (expand-file-name "local/BUCK" root)
      (should (equal (buck2--buffer-package-target) "local//:")))
    ;; A nested .buckroot bounds project-root discovery.
    (let ((nested (expand-file-name "nested/" root)))
      (buck2-test--write (expand-file-name ".buckroot" nested) "")
      (buck2-test--write (expand-file-name ".buckconfig" nested)
                         "[cells]\nroot = .\n")
      (should (equal (file-name-as-directory (buck2--project-root nested))
                     (file-name-as-directory nested))))))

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

(ert-deftest buck2-test-cell-build-command ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (let* ((fake (buck2-test--fake-executable root))
           (file (expand-file-name "src/package/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (goto-char (point-min))
            (should (equal (buck2--buffer-package-target) "src//package:"))
            (let ((out (buck2-build)))
              (buck2-test--wait-for-process out)
              (with-current-buffer out
                (should (string-match-p
                         (regexp-quote "<src//package:>") (buffer-string)))))
            (should (equal buck2--last-command
                           '("build" "build" "src//package:"))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-off-target-selection ()
  (buck2-test--with-project
    (buck2-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (let ((buck2-dwim-enabled t))
        (goto-char (point-min))
        ;; A sole package target is selected without prompting.
        (cl-letf (((symbol-function 'buck2--fetch-targets-sync)
                   (lambda (_scope &optional _timeout)
                     '("//foo:bar")))
                  ((symbol-function 'buck2--read-targets)
                   (lambda () (error "Target prompt should be skipped")))
                  ((symbol-function 'buck2--read-extra-args)
                   (lambda () (error "Extra flags must not be prompted")))
                  ((symbol-function 'buck2--run)
                   (lambda (kind args) (list kind args))))
          (should (equal (buck2-build) '("build" ("build" "//foo:bar")))))
        ;; Several targets prompt, still without an extra-flags prompt.
        (cl-letf (((symbol-function 'buck2--fetch-targets-sync)
                   (lambda (_scope &optional _timeout)
                     '("//foo:bar" "//foo:baz")))
                  ((symbol-function 'buck2--target-prompt-candidates)
                   (lambda (_scope)
                     '("//foo:bar" "//foo:baz" ":bar" ":baz")))
                  ((symbol-function 'completing-read-multiple)
                   (lambda (_prompt table &rest _)
                     (should (member "//foo:bar" table))
                     (should (member ":bar" table))
                     (list "//foo:bar")))
                  ((symbol-function 'buck2--read-extra-args)
                   (lambda () (error "Extra flags must not be prompted")))
                  ((symbol-function 'buck2--run)
                   (lambda (kind args) (list kind args))))
          (should (equal (buck2-build) '("build" ("build" "//foo:bar")))))
        ;; At-point targets win and skip target discovery.
        (goto-char (point-min))
        (search-forward "hello")
        (cl-letf (((symbol-function 'buck2--fetch-targets-sync)
                   (lambda (&rest _) (error "Target discovery should be skipped")))
                  ((symbol-function 'buck2--read-extra-args)
                   (lambda () (error "Extra flags must not be prompted")))
                  ((symbol-function 'buck2--run)
                   (lambda (kind args) (list kind args))))
          (should (equal (buck2-build)
                         '("build" ("build" "//foo:hello")))))))))

(ert-deftest buck2-test-extra-flags-gating ()
  (buck2-test--with-project
    (buck2-test--with-file-buffer (expand-file-name "foo/BUCK" root)
      (let* ((buck2-dwim-enabled t)
             (flags-read nil))
        (cl-letf (((symbol-function 'buck2--read-targets)
                   (lambda () '("//foo:bar")))
                  ((symbol-function 'buck2--read-extra-args)
                   (lambda ()
                     (setq flags-read t)
                     '("--flag")))
                  ((symbol-function 'buck2--run)
                   (lambda (kind args) (list kind args))))
          (let ((buck2--prompt-extra-flags t))
            (should (equal (buck2-build '(4))
                           '("build" ("build" "--flag" "//foo:bar")))))
          (should flags-read)
          (setq flags-read nil)
          (let ((buck2--prompt-extra-flags nil))
            (should (equal (buck2-build '(4))
                           '("build" ("build" "//foo:bar")))))
          (should-not flags-read))))))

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
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let ((out (buck2-targets)))
              (buck2-test--wait-for-targets "//foo:")
              (should (equal (buffer-name out) "*buck2-targets*"))
              (with-current-buffer out
                (should (eq major-mode 'buck2-compilation-mode))
                (should (string-match-p
                         (regexp-quote "Targets for //foo:") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "//foo:bar") (buffer-string)))
                (should (string-match-p
                         (regexp-quote "//foo:baz") (buffer-string))))
              (should (equal buck2--last-command
                             '("targets" "//foo:" nil)))
              (let ((second (buck2-last-command)))
                (buck2-test--wait-for-targets "//foo:")
                (should (equal (buffer-name second) "*buck2-targets*<2>"))
                (with-current-buffer second
                  (should (string-match-p
                           (regexp-quote "//foo:bar") (buffer-string)))))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-parsing ()
  (let ((text (concat
               "[2026-12-23T14:03:48.743-03:00] Starting new buck2 daemon...\n"
               "{\"buck.package\":\"root//foo\",\"name\":\"bar\"}\n"
               "{\"buck.package\":\"root//foo\",\"name\":\"baz\"}\n"
               "{\"buck.package\":\"root//\",\"name\":\"hello\"}\n"
               "{\"buck.package\":\"other//pkg\",\"name\":\"qux\"}\n"
               "root//foo:bar\n"
               "[2026-12-23T14:03:48.743-03:00] Build ID: abc\n"
               "{not json\n")))
    (should (equal (buck2--parse-target-output text "root")
                   '("//:hello" "//foo:bar" "//foo:baz" "other//pkg:qux")))))

(ert-deftest buck2-test-target-fetch-cache ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (should (equal (buck2--root-cell-name root) "root"))
            (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                           '("//foo:bar" "//foo:baz")))
            (should (equal (buck2--fetch-targets-sync "//:" 5)
                           '("//:hello")))
            (should (buck2--targets-fresh-p "//foo:"))
            (let ((buck2-executable "no-such-buck2"))
              (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                             '("//foo:bar" "//foo:baz"))))
            (let ((buck2-target-cache-ttl -1))
              (should-not (buck2--targets-fresh-p "//foo:"))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-cell-targets ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-targets-executable root))
           (file (expand-file-name "src/package/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (should (equal (buck2--buffer-package-target) "src//package:"))
            (should (equal (buck2--fetch-targets-sync "src//package:" 5)
                           '("src//package:hello")))
            (should (equal (buck2--target-candidate-list
                            "src//package:" '("src//package:hello"))
                           '("src//package:hello" ":hello")))
            (goto-char (point-min))
            (search-forward "deps = [\"//")
            (let ((result (buck2-completion-at-point)))
              (should result)
              (should (member "src//package:hello" (nth 2 result)))
              (should (member ":hello" (nth 2 result)))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-cache-expiry ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-file-targets-executable root))
           (targets-file (expand-file-name "targets.json" root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (process-environment
            (cons (concat "BUCK2_TEST_TARGET_FILE=" targets-file)
                  process-environment)))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (buck2-test--write-targets-file targets-file '("one"))
            (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                           '("//foo:one")))
            (buck2-test--write-targets-file targets-file '("two"))
            (let ((buck2-target-cache-ttl -1))
              (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                             '("//foo:two")))
              (should (equal (buck2--targets-cached "//foo:")
                             '("//foo:two")))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-cache-force ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-file-targets-executable root))
           (targets-file (expand-file-name "targets.json" root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (process-environment
            (cons (concat "BUCK2_TEST_TARGET_FILE=" targets-file)
                  process-environment))
           (refreshed nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (buck2-test--write-targets-file targets-file '("one"))
            (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                           '("//foo:one")))
            (buck2-test--write-targets-file targets-file '("two"))
            (buck2--fetch-targets
             "//foo:"
             (lambda (targets error)
               (should-not error)
               (setq refreshed targets))
             t)
            (buck2-test--wait-for-targets "//foo:")
            (should (equal refreshed '("//foo:two")))
            (should (equal (buck2--targets-cached "//foo:")
                           '("//foo:two"))))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-cache-project-scope ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-file-targets-executable root))
           (targets-a (expand-file-name "targets-a.json" root))
           (targets-b (expand-file-name "targets-b.json" root))
           (file-a (expand-file-name "foo/BUCK" root))
           (other-root (buck2-test--make-project))
           (file-b (expand-file-name "foo/BUCK" other-root))
           (buck2-executable fake)
           (buck2-extra-args nil))
      (unwind-protect
          (progn
            (buck2-test--write-targets-file targets-a '("one"))
            (buck2-test--write-targets-file targets-b '("two"))
            (buck2-test--with-file-buffer file-a
              (let ((process-environment
                     (cons (concat "BUCK2_TEST_TARGET_FILE=" targets-a)
                           process-environment)))
                (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                               '("//foo:one")))))
            (buck2-test--with-file-buffer file-b
              (let ((process-environment
                     (cons (concat "BUCK2_TEST_TARGET_FILE=" targets-b)
                           process-environment)))
                (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                               '("//foo:two"))))))
        (delete-directory other-root t)
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-completion ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (process-environment
            (cons "BUCK2_TEST_SLEEP=0.2" process-environment)))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (goto-char (point-min))
            (search-forward "deps = [\"//")
            (should-not (buck2--targets-fresh-p "//foo:"))
            (should-not (buck2-completion-at-point))
            (should (gethash (buck2--target-key "//foo:")
                             buck2--target-fetches))
            (buck2-test--wait-for-targets "//foo:")
            (let ((result (buck2-completion-at-point)))
              (should result)
              (should (>= (nth 1 result) (nth 0 result)))
              (let ((candidates (nth 2 result)))
                (should (member "//foo:bar" candidates))
                (should (member "//foo:baz" candidates))
                (should (member ":bar" candidates))
                (should (member ":baz" candidates))))
            (goto-char (point-min))
            (search-forward "srcs = [\"")
            (should-not (buck2-completion-at-point))
            (goto-char (point-min))
            (search-forward "name = \"hello")
            (should-not (buck2-completion-at-point)))
        (buck2-test--kill-buck2-buffers)))))

(ert-deftest buck2-test-target-prompt ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
    (buck2-test--reset-target-cache)
    (let* ((fake (buck2-test--fake-targets-executable root))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (should (equal (buck2--fetch-targets-sync "//foo:" 5)
                           '("//foo:bar" "//foo:baz")))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (prompt table &rest _)
                         (should (string-match-p "Target(s)" prompt))
                         (should (member "//foo:bar" table))
                         (should (member ":bar" table))
                         (should (member "//foo:baz" table))
                         (should (member ":baz" table))
                         (list ":bar"))))
              (should (equal (buck2--read-targets) '(":bar")))))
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
            (cl-letf (((symbol-function 'buck2--target-prompt-candidates)
                       (lambda (_package) '("//foo:hello")))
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

(ert-deftest buck2-test-compilation-highlighting ()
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
    (buck2-compilation-mode)
    (font-lock-ensure)
    (cl-flet ((faces-at (needle)
                (goto-char (point-min))
                (search-forward needle)
                (let ((face (get-text-property (match-beginning 0) 'face)))
                  (if (listp face) face (list face)))))
      (should (memq 'buck2-test-pass (faces-at "✓ Pass")))
      (should (memq 'buck2-test-fail (faces-at "✗ Fail")))
      (should (memq 'buck2-test-skip (faces-at "○ Skip")))
      (should (memq 'buck2-test-pass (faces-at "PASS    <100ms")))
      (should (memq 'buck2-test-fail (faces-at "FAIL    <100ms")))
      (should (memq 'buck2-test-skip (faces-at "SKIP    <100ms")))
      (should-not (memq 'buck2-test-pass (faces-at "Pass 1")))
      (should (memq 'compilation-error (faces-at "error:")))
      (should (memq 'compilation-warning (faces-at "warning:"))))))

(ert-deftest buck2-test-diagnostic-navigation ()
  (buck2-test--with-project
    (buck2-test--kill-buck2-buffers)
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
           (fake (buck2-test--fake-output-executable root sample 3))
           (file (expand-file-name "foo/BUCK" root))
           (buck2-executable fake)
           (buck2-extra-args nil)
           (buck2-dwim-enabled t)
           (buck2--last-command nil))
      (unwind-protect
          (buck2-test--with-file-buffer file
            (let ((out (buck2-build)))
              (buck2-test--wait-for-process out)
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
        (buck2-test--kill-buck2-buffers)))))

(provide 'buck2-test)

;;; buck2-test.el ends here
