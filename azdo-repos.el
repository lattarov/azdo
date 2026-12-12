;;; azdo-repos.el --- Repositories, branches and pull requests -*- lexical-binding: t; -*-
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
;; The kinds `repo', `branch' and `pull-request'.  Pull requests are
;; handed off, not reviewed: RET on one calls `azdo-open-pr-function'
;; with its URL, which opens it in code-review when that is installed
;; and in the browser otherwise.
;;
;; The ARG of `branch' is (:label NAME :repo ID), and that of
;; `pull-request' is the same, or nil for every repository of the
;; project.
;;
;;; Code:

(require 'subr-x)
(require 'azdo-kind)
(require 'azdo-source)

(defvar azdo-context)
(declare-function code-review-azdo-start "ext:code-review-azdo" (url))

;;; Handing off a pull request

(defcustom azdo-open-pr-function #'azdo-open-pr
  "Function opening a pull request, called with its web URL."
  :type 'function
  :group 'azdo)

(defun azdo-open-pr (url)
  "Open the pull request at URL in code-review if installed, else in a browser.
Neither package needs the other: this only looks for the command that
code-review autoloads."
  (if (fboundp 'code-review-azdo-start)
      (code-review-azdo-start url)
    (browse-url url)))

;;; Repositories

(defun azdo-repos--arg (repo)
  "ARG of the kinds listing parts of REPO."
  (list :label (alist-get 'name repo) :repo (alist-get 'id repo)))

(azdo-define-kind repo
  :title "Repositories"
  :list (lambda (ctx _arg then else) (azdo-rest ctx "git/repositories" then else))
  :columns `(("Name" name 40)
             ("Default branch" ,(lambda (o) (azdo-core-strip-ref (alist-get 'defaultBranch o))) 24)
             ("State" ,(lambda (o) (and (alist-get 'isDisabled o) "disabled")) 9)
             ("Web URL" webUrl 70))
  :related '(("Branches" branch azdo-repos--arg)
             ("Pull requests" pull-request azdo-repos--arg))
  :url (lambda (ctx o)
         (or (alist-get 'webUrl o)
             (azdo-kind-web-url ctx (concat "_git/" (azdo-core-hex (alist-get 'name o))))))
  :actions '(("b" "Branches" azdo-repos-branches)
             ("p" "Pull requests" azdo-repos-pull-requests-of)
             ("c" "Copy clone URL" azdo-repos-copy-clone-url)))

(defun azdo-repos-branches (repo)
  "List the branches of REPO, at point."
  (interactive (list (azdo-object-at-point 'repo)))
  (azdo-view 'list 'branch azdo-context (azdo-repos--arg repo)))

(defun azdo-repos-pull-requests-of (repo)
  "List the active pull requests of REPO, at point."
  (interactive (list (azdo-object-at-point 'repo)))
  (azdo-view 'list 'pull-request azdo-context (azdo-repos--arg repo)))

(defun azdo-repos-copy-clone-url (repo)
  "Copy the HTTPS clone URL of REPO, at point."
  (interactive (list (azdo-object-at-point 'repo)))
  (let ((url (or (alist-get 'remoteUrl repo) (user-error "No clone URL"))))
    (kill-new url)
    (message "Copied %s" url)))

;;; Branches

(azdo-define-kind branch
  :title "Branches"
  :needs-arg t
  :list (lambda (ctx arg then else)
          (azdo-rest ctx (format "git/repositories/%s/refs" (plist-get arg :repo))
                     (lambda (data)
                       (funcall then (azdo-kind-tag (azdo-kind-objects data)
                                                    'repo (plist-get arg :label))))
                     else :query '(("filter" . "heads/"))))
  :id 'objectId
  :label (lambda (o) (concat (azdo-kind-tagged o 'repo) " "
                             (azdo-core-strip-ref (alist-get 'name o))))
  :columns `(("Branch" ,(lambda (o) (azdo-core-strip-ref (alist-get 'name o))) 50)
             ("Creator" creator.displayName 26)
             ("Commit" ,(lambda (o) (truncate-string-to-width
                                     (or (alist-get 'objectId o) "") 10))
              11))
  :url (lambda (ctx o)
         (azdo-kind-web-url
          ctx (format "_git/%s?version=GB%s" (azdo-core-hex (azdo-kind-tagged o 'repo))
                      (azdo-core-hex (azdo-core-strip-ref (alist-get 'name o))))))
  :actions '(("n" "Copy name" azdo-repos-copy-branch)))

(defun azdo-repos-copy-branch (branch)
  "Copy the name of BRANCH, at point."
  (interactive (list (azdo-object-at-point 'branch)))
  (let ((name (azdo-core-strip-ref (alist-get 'name branch))))
    (kill-new name)
    (message "Copied %s" name)))

;;; Pull requests

(defun azdo-repos--pr-url (ctx pr)
  "Web URL of PR; its project is that of its repository, or of CTX."
  (azdo-core-pr-url (plist-get ctx :org)
                    (or (azdo-core-get pr 'repository 'project 'name)
                        (plist-get ctx :project))
                    (azdo-core-get pr 'repository 'name)
                    (alist-get 'pullRequestId pr)))

(azdo-define-kind pull-request
  :title "Pull requests"
  :list (lambda (ctx arg then else)
          (azdo-rest-paged ctx (if-let* ((repo (plist-get arg :repo)))
                                   (format "git/repositories/%s/pullrequests" repo)
                                 "git/pullrequests")
                           then else
                           :query '(("searchCriteria.status" . "active"))))
  :open (lambda (ctx pr) (funcall azdo-open-pr-function (azdo-repos--pr-url ctx pr)))
  :id 'pullRequestId
  :label (lambda (o) (format "!%s %s" (alist-get 'pullRequestId o) (alist-get 'title o)))
  :columns `(("ID" pullRequestId 8)
             ("Repository" repository.name 24)
             ("Title" ,(lambda (o) (concat (and (alist-get 'isDraft o) "[draft] ")
                                           (alist-get 'title o)))
              60)
             ("Author" createdBy.displayName 22)
             ("Into" ,(lambda (o) (azdo-core-strip-ref (alist-get 'targetRefName o))) 18)
             ("Created" ,(lambda (o) (azdo-kind-time (alist-get 'creationDate o))) 17))
  :fields `(("ID" pullRequestId)
            ("Title" title)
            ("Status" status)
            ("Draft" isDraft)
            ("Repository" repository.name)
            ("Author" createdBy.displayName)
            ("From" ,(lambda (o) (azdo-core-strip-ref (alist-get 'sourceRefName o))))
            ("Into" ,(lambda (o) (azdo-core-strip-ref (alist-get 'targetRefName o))))
            ("Merge" mergeStatus)
            ("Created" ,(lambda (o) (azdo-kind-time (alist-get 'creationDate o)))))
  :sections `(("Description" description)
              ("Reviewers" ,(lambda (o)
                              (mapcar (lambda (r)
                                        (cons (intern (alist-get 'displayName r))
                                              (azdo-repos--vote (alist-get 'vote r))))
                                      (alist-get 'reviewers o)))))
  :related `(("Work items" work-item
              ,(lambda (o)
                 (list :label (format "of !%s" (alist-get 'pullRequestId o))
                       :refs (format "git/repositories/%s/pullRequests/%s/workitems"
                                     (azdo-core-get o 'repository 'id)
                                     (alist-get 'pullRequestId o))))))
  :url #'azdo-repos--pr-url
  :actions '(("r" "Review" azdo-repos-open-pull-request)))

(defun azdo-repos--vote (vote)
  "Meaning of VOTE, a reviewer's number."
  (pcase vote
    (10 "approved") (5 "approved with suggestions")
    (-5 "waiting for the author") (-10 "rejected") (_ "no vote")))

(defun azdo-repos-open-pull-request (pr)
  "Open PR, at point, with `azdo-open-pr-function'."
  (interactive (list (azdo-object-at-point 'pull-request)))
  (funcall azdo-open-pr-function (azdo-repos--pr-url azdo-context pr)))

;;; Commands of the menu

(defun azdo-repos-list ()
  "List the project's repositories."
  (interactive)
  (azdo-view 'top 'repo))

(defun azdo-repos-pull-requests ()
  "List the project's active pull requests."
  (interactive)
  (azdo-view 'top 'pull-request))

(provide 'azdo-repos)
;;; azdo-repos.el ends here
