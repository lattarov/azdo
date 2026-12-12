;;; azdo-run.el --- Any az command in the azdo views -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Victor Lattaro Volpini
;;
;; Author: Victor Lattaro Volpini
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; `azdo-run' reads an az command line and shows its JSON: an array in
;; the list view, with columns inferred from it, and an object in the
;; detail view.  Commands of the Azure DevOps groups get the context's
;; organization and project.  So `M-x azdo-run RET group list' works
;; with no Azure-specific code.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'azdo-kind)
(require 'azdo-source)
(require 'azdo-context)
(require 'azdo-list)
(require 'azdo-item)

(defcustom azdo-run-devops-groups '("devops" "boards" "repos" "pipelines" "artifacts")
  "Groups of az commands that get the context's organization."
  :type '(repeat string)
  :group 'azdo)

(defcustom azdo-run-org-commands
  '(("devops" "project") ("devops" "user") ("devops" "extension")
    ("devops" "security") ("devops" "admin") ("devops" "configure")
    ("devops" "login") ("devops" "logout") ("devops" "invoke"))
  "Command prefixes of those groups that take no `--project'."
  :type '(repeat (repeat string))
  :group 'azdo)

(defvar azdo-run-history nil
  "Command lines given to `azdo-run'.")

(defun azdo-run--args (line)
  "Arguments of the az command LINE, without a leading \"az\"."
  (let ((args (split-string-and-unquote (string-trim line))))
    (if (equal (car args) "az") (cdr args) args)))

(defun azdo-run--scope (args)
  "What of the context az ARGS gets: `project', `org' or `none'."
  (cond ((not (member (car args) azdo-run-devops-groups)) 'none)
        ((seq-some (lambda (a) (member a '("--org" "--organization"))) args) 'none)
        ((or (seq-some (lambda (p) (equal p (seq-take args (length p))))
                       azdo-run-org-commands)
             (seq-some (lambda (a) (member a '("--project" "-p"))) args))
         'org)
        (t 'project)))

(defun azdo-run--kind (args scope)
  "Anonymous kind running az ARGS with SCOPE of the context."
  (list :name 'azdo-run
        :title (concat "az " (string-join args " "))
        :id (lambda (o) (or (alist-get 'id o) (alist-get 'name o)))
        :list (lambda (ctx _arg then else)
                (azdo-az ctx args then else :org-only (eq scope 'org)))))

(defun azdo-run-display (kind ctx data)
  "Show DATA, the JSON KIND fetched for CTX, in the fitting view."
  (if (and (azdo-kind-object-p data)
           (equal (azdo-kind-objects data) (list data)))
      (azdo-item-open kind ctx data)
    (azdo-list-show kind ctx data)))

(defun azdo-run (line)
  "Run the az command LINE and show its JSON.
An array opens in the list view and an object in the detail view."
  (interactive (list (read-string "Run: az " nil 'azdo-run-history)))
  (let* ((args (or (azdo-run--args line) (user-error "No az command given")))
         (scope (azdo-run--scope args))
         (ctx (unless (eq scope 'none) (azdo-context-current)))
         (ctx (if (eq scope 'org) (plist-put (copy-sequence ctx) :project nil) ctx))
         (kind (azdo-run--kind args scope)))
    (message "Running az %s…" (string-join args " "))
    (funcall (azdo-kind-get kind :list) ctx nil
             (lambda (data)
               (message nil)
               (azdo-run-display kind ctx data))
             (lambda (msg) (message "%s" msg)))))

(provide 'azdo-run)
;;; azdo-run.el ends here
