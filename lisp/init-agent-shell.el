;;; init-agent-shell.el --- Agent Shell initialisation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Eamonn Sullivan <me@eamonnsullivan.co.uk>

;; Author: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Maintainer: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Created: 2026-12-22
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))
;; Keywords: copilot, completion, tools, convenience
;; URL: https://github.com/eamonnsullivan/emacs.d

;; This file is not part of GNU Emacs.

;;; Licence:

;; This programme is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public Licence as published by
;; the Free Software Foundation, either version 3 of the Licence, or
;; (at your option) any later version.

;; This programme is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public Licence for more details.

;; You should have received a copy of the GNU General Public Licence
;; along with this programme.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; Configure Agent Shell and run its ACP agents through the Bubblewrap
;; wrapper in the scripts repo on GNU/Linux.

;;; Code:

(defvar eds-agent-shell-sandbox 'agent-shell-bwrap
  "Sandbox wrapper to use for Agent Shell. Use `agent-shell-bwrap' or `none' to leave it unsandboxed.")

(use-package agent-shell
  :straight t
  :config
  (pcase eds-agent-shell-sandbox
    ('agent-shell-bwrap
     (setq agent-shell-command-prefix
           (list (expand-file-name "~/bin/agent-shell-bwrap") "--")))
    ('none (setq agent-shell-command-prefix nil))
    (_ (error "Unrecognised eds-agent-shell-sandbox: %S" eds-agent-shell-sandbox))))

(straight-use-package
 '(agent-ui :host github :repo "smyrgeorge/agent-ui"
            :files (:defaults "bin" "skills" "assets")))

(use-package agent-ui
  :straight t
  :after agent-shell
  :config
  (require 'server)
  (unless (server-running-p)
    (server-start))
  (agent-ui-mode 1))

(use-package agent-shell-org-config
  :straight (:host github :repo "lllShamanlll/agent-shell-org-config")
  :after agent-shell
  :demand t)

(provide 'init-agent-shell)
;;; init-agent-shell.el ends here
