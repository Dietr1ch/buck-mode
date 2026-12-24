;;; buck-custom.el --- Shared customization for buck-mode -*- lexical-binding: t; -*-

;; SPDX-FileCopyrightText: 2026 Dietrich Daroch
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; User options shared by the command and target modules.  Keeping them in a
;; separate library lets autoloaded commands work before `buck-mode' itself is
;; loaded.

;;; Code:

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

(defcustom buck-command-timeout 5
  "Maximum seconds to wait for a synchronous Buck2 query.
For example, this bounds target prompt completion while Buck2 target
discovery is running."
  :type 'integer
  :group 'buck)

(provide 'buck-custom)

;;; buck-custom.el ends here
