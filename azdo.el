;;; azdo.el --- Explore Azure DevOps -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Victor Lattaro Volpini
;;
;; Author: Victor Lattaro Volpini
;; URL: https://github.com/lattarov/azdo
;; Version: 0.1
;; Package-Requires: ((emacs "29.1") (azdo-core "0.2"))
;; Keywords: tools, vc
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Browse and act on Azure DevOps objects from Emacs: work items,
;; pipelines and their runs, repositories, pull requests and project
;; settings.  Each sort of object is a kind (see `azdo-define-kind'),
;; shown by generic list, detail and JSON views.  `azdo-run' shows the
;; JSON of any az command in those views, and `azdo-doctor' checks the
;; setup.  M-x azdo opens the menu.
;;
;; This package has no relation to Microsoft, Azure or any associated
;; brand, and is not affiliated with, sponsored by or endorsed by
;; Microsoft.  Microsoft and Azure are trademarks of the Microsoft group
;; of companies.
;;
;;; Code:

(require 'transient)

(defgroup azdo nil
  "Explore Azure DevOps."
  :group 'tools
  :prefix "azdo-")

(require 'azdo-context)
(require 'azdo-source)
(require 'azdo-kind)
(require 'azdo-list)
(require 'azdo-item)
(require 'azdo-run)
(require 'azdo-doctor)
(require 'azdo-boards)
(require 'azdo-pipelines)
(require 'azdo-repos)
(require 'azdo-project)

(defun azdo--menu-context ()
  "Description of the menu's context group."
  (format "Context: %s" (azdo-context-string (azdo-context-current t))))

;;;###autoload (autoload 'azdo "azdo" nil t)
(transient-define-prefix azdo ()
  "Explore Azure DevOps."
  [:description azdo--menu-context
   ("C" "Switch context" azdo-context-switch)]
  [["Boards"
    ("w" "My work items" azdo-boards-mine)
    ("s" "Current iteration" azdo-boards-current-iteration)
    ("i" "Iterations" azdo-boards-iterations)
    ("q" "Query…" azdo-boards-query)]
   ["Pipelines"
    ("p" "Pipelines" azdo-pipelines-list)
    ("b" "Latest runs" azdo-pipelines-runs)
    ("v" "Variable groups" azdo-pipelines-variable-groups)]
   ["Repos"
    ("g" "Repositories" azdo-repos-list)
    ("P" "Pull requests" azdo-repos-pull-requests)]
   ["Project"
    ("o" "Projects" azdo-project-list)
    ("t" "Teams" azdo-project-teams)
    ("c" "Service connections" azdo-project-service-connections)]
   ["Tools"
    ("r" "Run an az command" azdo-run)
    ("d" "Doctor" azdo-doctor)
    ("l" "Log" azdo-show-log)]])

(provide 'azdo)
;;; azdo.el ends here
