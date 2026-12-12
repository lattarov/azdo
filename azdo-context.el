;;; azdo-context.el --- Organization, project and team of a buffer -*- lexical-binding: t; -*-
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
;; A context is a plist (:org ORG :project PROJECT :team TEAM :from
;; FROM); PROJECT and TEAM may be nil and FROM says where it came from.
;; It comes from the buffer, else from the context chosen with
;; `azdo-context-switch', else from an Azure DevOps git remote of the
;; current directory, else from the defaults of `az devops configure',
;; else from a prompt.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'azdo-core)
(require 'azdo-source)

(defvar-local azdo-context nil
  "Context of this azdo buffer.")

(defvar-local azdo-context-switch-function nil
  "Function showing this azdo buffer's contents for another context.
It is called with the new context.")

(defvar-local azdo-context-fixed nil
  "Non-nil when this buffer's contents belong to one context only.
Such as the branches of a repository.")

(defvar azdo-context-selected nil
  "Context chosen with `azdo-context-switch' outside azdo buffers.")

(defvar azdo-context-org-history nil
  "Organizations entered at the prompt.")

(defvar azdo-context-project-history nil
  "Projects entered at the prompt.")

(defun azdo-context-string (ctx)
  "Short description of context CTX."
  (if (plist-get ctx :org)
      (string-join (delq nil (list (plist-get ctx :org) (plist-get ctx :project)
                                   (plist-get ctx :team)))
                   "/")
    "no context"))

(defun azdo-context-header-line (title)
  "Header line showing the buffer's context and TITLE."
  ;; a header line gives % a meaning of its own
  (string-replace "%" "%%"
                  (format " %s  %s"
                          (propertize (azdo-context-string azdo-context) 'face 'bold)
                          title)))

;;; Sources

(defun azdo-context--from-remote ()
  "Context of the first Azure DevOps git remote of `default-directory'."
  (when (and (not (file-remote-p default-directory))
             (file-directory-p default-directory)
             (executable-find "git"))
    (cl-loop for line in (ignore-errors
                           (process-lines-ignore-status "git" "remote" "-v"))
             for parsed = (azdo-core-parse-url (cadr (split-string line)))
             when parsed
             return (list :org (plist-get parsed :org)
                          :project (plist-get parsed :project)
                          :from 'remote))))

(defun azdo-context--az-config-file ()
  "File where `az devops configure' keeps its defaults."
  (expand-file-name "azuredevops/config"
                    (or (getenv "AZURE_CONFIG_DIR") "~/.azure")))

(defun azdo-context--from-az-config ()
  "Context from the defaults of `az devops configure', or nil.
The file is read directly, which saves starting az."
  (let ((file (azdo-context--az-config-file)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (cl-flet ((setting (name)
                    (goto-char (point-min))
                    (when (re-search-forward
                           (format "^%s[ \t]*=[ \t]*\\(.*?\\)[ \t]*$" name) nil t)
                      (let ((v (match-string 1)))
                        (unless (string-empty-p v) v)))))
          (let ((org (setting "organization"))
                (project (setting "project")))
            (when (and org
                       (string-match (rx bos "https://"
                                         (or (seq "dev.azure.com/" (group-n 1 (+ (not "/"))))
                                             (seq (group-n 1 (+ (not (any "./"))))
                                                  ".visualstudio.com")))
                                     org))
              (list :org (azdo-core-unhex (match-string 1 org))
                    :project project
                    :from 'az-config))))))))

(defun azdo-context--projects (org)
  "Project names of ORG, for completion; nil when they cannot be listed."
  (ignore-errors
    (mapcar (lambda (p) (alist-get 'name p))
            (alist-get 'value (azdo-rest-sync (list :org org) "projects"
                                              :org-only t :paged t)))))

(defun azdo-context-read (&optional default)
  "Read a context from the minibuffer, starting from DEFAULT."
  (let* ((org (read-string (format-prompt "Azure DevOps organization"
                                          (plist-get default :org))
                           nil 'azdo-context-org-history
                           (plist-get default :org)))
         (project (completing-read
                   (format-prompt "Project (empty for none)"
                                  (plist-get default :project))
                   (azdo-context--projects org)
                   nil nil nil 'azdo-context-project-history
                   (plist-get default :project))))
    (when (string-empty-p org)
      (user-error "An organization is needed"))
    (list :org org
          :project (unless (string-empty-p project) project)
          :from 'prompt)))

(defun azdo-context-current (&optional no-prompt)
  "Return the context for the current buffer.
Prompt when none is found, unless NO-PROMPT is non-nil."
  (or azdo-context
      azdo-context-selected
      (azdo-context--from-remote)
      (azdo-context--from-az-config)
      (unless no-prompt
        (setq azdo-context-selected (azdo-context-read)))))

(defun azdo-context-use (ctx)
  "Make CTX the context of the current azdo buffer and of later commands.
The contents of the buffer stay as they are."
  (setq azdo-context-selected ctx)
  (when azdo-context (setq azdo-context ctx))
  (force-mode-line-update)
  (message "Azure DevOps context: %s" (azdo-context-string ctx)))

(defun azdo-context-with-project ()
  "Return the current context, asking for a project when it has none."
  (let ((ctx (azdo-context-current)))
    (if (plist-get ctx :project)
        ctx
      (let ((project (completing-read
                      (format "Project of %s: " (plist-get ctx :org))
                      (azdo-context--projects (plist-get ctx :org))
                      nil nil nil 'azdo-context-project-history)))
        (when (string-empty-p project)
          (user-error "A project is needed"))
        (setq ctx (plist-put (copy-sequence ctx) :project project))
        (unless azdo-context (setq azdo-context-selected ctx))
        ctx))))

(defun azdo-context-switch (ctx)
  "Switch to context CTX, read from the minibuffer.
In an azdo buffer, show the same list for CTX; elsewhere CTX applies to
the next azdo commands."
  (interactive
   (progn
     (when (and azdo-context azdo-context-fixed)
       (user-error "This view belongs to %s; switch from a list of the menu instead"
                   (azdo-context-string azdo-context)))
     (list (azdo-context-read (azdo-context-current t)))))
  (if (and azdo-context azdo-context-switch-function)
      (funcall azdo-context-switch-function ctx)
    (setq azdo-context-selected ctx)
    (message "Azure DevOps context: %s" (azdo-context-string ctx))))

(provide 'azdo-context)
;;; azdo-context.el ends here
