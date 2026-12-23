;;; buck2-starlark-mode.el --- Starlark major mode for Buck2 -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0
;; SPDX-FileCopyrightText: 2018-2023, 2026 Google LLC
;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; Adapted and modified for buck2-mode from bazel.el in
;; https://github.com/bazel-contrib/bazel.el
;; Copyright (C) 2018-2023, 2026 Google LLC

;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;      http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.
;; The full license text is in LICENSES/Apache-2.0.txt.

;;; Commentary:

;; Major mode for editing Starlark and Buck2 build files.
;;
;; The syntax table, font-lock levels, and Python-based indentation setup are
;; adapted from bazel.el.  Buck2-specific additions are the numeric literals,
;; function definitions, decorators, and Buck2/Starlark builtins.

;;; Code:

(require 'python)
(require 'subr-x)

(defconst buck2-starlark-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Single-line comments.
    (modify-syntax-entry ?# "<" table)
    (modify-syntax-entry ?\n ">" table)
    ;; Single-quoted strings; double quotes use the default string syntax.
    (modify-syntax-entry ?' "\"" table)
    ;; These characters are punctuation, not symbol constituents, in Starlark.
    (modify-syntax-entry ?$ "." table)
    (modify-syntax-entry ?% "." table)
    (modify-syntax-entry ?& "." table)
    (modify-syntax-entry ?* "." table)
    (modify-syntax-entry ?+ "." table)
    (modify-syntax-entry ?- "." table)
    (modify-syntax-entry ?/ "." table)
    (modify-syntax-entry ?< "." table)
    (modify-syntax-entry ?= "." table)
    (modify-syntax-entry ?> "." table)
    (modify-syntax-entry ?| "." table)
    table)
  "Syntax table for `buck2-starlark-mode'.")

(defconst buck2-starlark-font-lock-keywords-1
  `((,(rx line-start (* blank) (group "load") (* blank) "(")
     1 font-lock-keyword-face))
  "Basic Starlark font-lock keywords for `buck2-starlark-mode'.")

(defconst buck2-starlark-font-lock-keywords-2
  `(,@buck2-starlark-font-lock-keywords-1
    ;; Starlark keywords.
    (,(rx symbol-start
          (or "and" "break" "continue" "def" "elif" "else" "for" "if" "in"
              "lambda" "not" "or" "pass" "return")
          symbol-end)
     . font-lock-keyword-face)
    ;; Keywords reserved for future Starlark versions.
    (,(rx symbol-start
          (or "as" "assert" "async" "await" "class" "del" "except" "finally"
              "from" "global" "import" "is" "nonlocal" "raise" "try" "while"
              "with" "yield")
          symbol-end)
     . font-lock-warning-face)
    ;; Constants.
    (,(rx symbol-start (or "True" "False" "None") symbol-end)
     . font-lock-constant-face)
    ;; Numeric literals.
    (,(rx symbol-start
          (or (seq "0" (or ?x ?X) (+ xdigit))
              (seq "0" (or ?o ?O)
                   (+ (or ?0 ?1 ?2 ?3 ?4 ?5 ?6 ?7)))
              (seq "0" (or ?b ?B) (+ (or ?0 ?1)))
              (seq (+ digit)
                   (? (seq "." (* digit)))
                   (? (seq (or ?e ?E) (? (or ?+ ?-)) (+ digit)))))
          symbol-end)
     . font-lock-constant-face)
    ;; Function definitions.
    (,(rx line-start (* blank) "def" (+ blank)
          (group (+ word))
          symbol-end)
     1 font-lock-function-name-face)
    ;; Decorators.
    (,(rx line-start (* blank) "@" (+ (or word ?.)))
     . font-lock-preprocessor-face))
  "Keywords, constants, numbers, functions, and decorators.")

(defconst buck2-starlark-font-lock-keywords-3
  `(,@buck2-starlark-font-lock-keywords-2
    ;; Starlark and Buck2 builtins.
    (,(rx symbol-start
          (or "rule" "attrs" "select" "glob" "native" "provider" "depset"
              "struct" "fail" "starlark_doc" "len" "str" "dict" "list"
              "tuple" "bool" "int" "range" "enumerate" "zip" "sorted"
              "reversed" "isinstance" "repr" "type" "getattr" "hasattr"
              "dir")
          symbol-end)
     . font-lock-builtin-face))
  "Keywords plus Starlark and Buck2 builtins.")

(defconst buck2-starlark-font-lock-keywords
  buck2-starlark-font-lock-keywords-3
  "Default value of `font-lock-keywords' in `buck2-starlark-mode'.")

;;;###autoload
(define-derived-mode buck2-starlark-mode prog-mode "Starlark"
  "Major mode for editing Buck2 Starlark files."
  ;; Starlark style uses four spaces.
  (setq-local tab-width 4)
  (setq-local python-indent-offset 4)
  (setq-local python-indent-guess-indent-offset nil)
  (setq-local indent-tabs-mode nil)
  ;; Comments.
  (setq-local comment-start "# ")
  (setq-local comment-start-skip (rx (+ ?#) (* (syntax whitespace))))
  (setq-local comment-end "")
  (setq-local comment-use-syntax t)
  ;; Sexp navigation and indentation reuse python.el's machinery.
  (setq-local parse-sexp-ignore-comments t)
  (setq-local forward-sexp-function #'python-nav-forward-sexp)
  (setq-local syntax-propertize-function python-syntax-propertize-function)
  (setq-local indent-line-function #'python-indent-line-function)
  (setq-local indent-region-function #'python-indent-region)
  (setq-local python-indent-def-block-scale 1)
  (setq-local beginning-of-defun-function #'python-nav-beginning-of-defun)
  (setq-local end-of-defun-function #'python-nav-end-of-defun)
  (setq-local add-log-current-defun-function #'python-info-current-defun)
  (add-hook 'which-func-functions #'python-info-current-defun nil :local)
  ;; Filling and auto-fill.
  (setq-local fill-paragraph-function #'python-fill-paragraph)
  (setq-local normal-auto-fill-function #'python-do-auto-fill)
  ;; Font-lock levels.
  (setq-local font-lock-defaults
              '((buck2-starlark-font-lock-keywords
                 buck2-starlark-font-lock-keywords-1
                 buck2-starlark-font-lock-keywords-2
                 buck2-starlark-font-lock-keywords-3)))
  nil)

(provide 'buck2-starlark-mode)

;;; buck2-starlark-mode.el ends here
