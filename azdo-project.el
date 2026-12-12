;;; azdo-project.el --- Projects, teams and service connections -*- lexical-binding: t; -*-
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
;; The kinds `project', `team', `team-member' and `service-connection'.
;; RET on a project makes it the current context.
;;
;; The ARG of `team-member' is (:label NAME :team ID).
;;
;;; Code:

(require 'subr-x)
(require 'azdo-kind)
(require 'azdo-source)

(defvar azdo-context)
(declare-function azdo-context-use "azdo-context" (ctx))

;;; Projects

(defun azdo-project--use (ctx project)
  "Make PROJECT the current project of the organization of CTX."
  (azdo-context-use (list :org (plist-get ctx :org)
                          :project (alist-get 'name project)
                          :from 'selected)))

(azdo-define-kind project
  :title "Projects"
  :scope 'org
  :list (lambda (ctx _arg then else)
          (azdo-rest-paged ctx "projects" then else :org-only t))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "projects/%s" (alist-get 'id o)) then else :org-only t))
  :open #'azdo-project--use
  :columns `(("Name" name 34)
             ("State" state 12)
             ("Visibility" visibility 11)
             ("Updated" ,(lambda (o) (azdo-kind-time (alist-get 'lastUpdateTime o))) 17)
             ("Description" description 60))
  :url (lambda (ctx o)
         (azdo-kind-web-url (list :org (plist-get ctx :org))
                            (azdo-core-hex (alist-get 'name o))))
  :actions '(("s" "Switch to it" azdo-project-use)))

(defun azdo-project-use (project)
  "Make PROJECT, at point, the current context."
  (interactive (list (azdo-object-at-point 'project)))
  (azdo-project--use azdo-context project))

;;; Teams

(defun azdo-project--teams-path (ctx)
  "REST path of the teams of CTX's project."
  (format "projects/%s/teams" (azdo-core-hex (plist-get ctx :project))))

(defun azdo-project--team-arg (team)
  "ARG of kind `team-member' for the members of TEAM."
  (list :label (alist-get 'name team) :team (alist-get 'id team)))

(defun azdo-project--team-url (ctx id)
  "Web URL of the settings of the team ID in CTX."
  (azdo-kind-web-url ctx (format "_settings/teams?teamId=%s" id)))

(azdo-define-kind team
  :title "Teams"
  :list (lambda (ctx _arg then else)
          (azdo-rest-paged ctx (azdo-project--teams-path ctx) then else :org-only t))
  :columns '(("Name" name 40) ("Description" description 70))
  :related '(("Members" team-member azdo-project--team-arg))
  :url (lambda (ctx o) (azdo-project--team-url ctx (alist-get 'id o)))
  :actions '(("m" "Members" azdo-project-members)
             ("t" "Use this team" azdo-project-use-team)))

(defun azdo-project-members (team)
  "List the members of TEAM, at point."
  (interactive (list (azdo-object-at-point 'team)))
  (azdo-view 'list 'team-member azdo-context (azdo-project--team-arg team)))

(defun azdo-project-use-team (team)
  "Make TEAM, at point, the team whose iterations azdo shows."
  (interactive (list (azdo-object-at-point 'team)))
  (azdo-context-use (list :org (plist-get azdo-context :org)
                          :project (plist-get azdo-context :project)
                          :team (alist-get 'name team)
                          :from 'selected)))

(azdo-define-kind team-member
  :title "Team members"
  :needs-arg t
  :list (lambda (ctx arg then else)
          (azdo-rest-paged ctx (format "%s/%s/members" (azdo-project--teams-path ctx)
                                       (plist-get arg :team))
                           (lambda (data)
                             (funcall then (azdo-kind-tag (azdo-kind-objects data)
                                                          'team (plist-get arg :team))))
                           else :org-only t))
  :id 'identity.uniqueName
  :label 'identity.displayName
  :columns `(("Name" identity.displayName 34)
             ("Account" identity.uniqueName 44)
             ("Role" ,(lambda (o) (and (alist-get 'isTeamAdmin o) "admin")) 8))
  :url (lambda (ctx o) (azdo-project--team-url ctx (azdo-kind-tagged o 'team))))

;;; Service connections

(azdo-define-kind service-connection
  :title "Service connections"
  :list (lambda (ctx _arg then else)
          (azdo-rest ctx "serviceendpoint/endpoints" then else))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "serviceendpoint/endpoints/%s" (alist-get 'id o))
                     then else))
  :columns `(("Name" name 36)
             ("Type" type 18)
             ("Ready" ,(lambda (o) (if (alist-get 'isReady o) "yes" "no")) 6)
             ("URL" url 50)
             ("Created by" createdBy.displayName 24))
  :url (lambda (ctx o)
         (azdo-kind-web-url ctx (format "_settings/adminservices?resourceId=%s"
                                        (alist-get 'id o)))))

;;; Commands of the menu

(defun azdo-project-list ()
  "List the organization's projects."
  (interactive)
  (azdo-view 'top 'project))

(defun azdo-project-teams ()
  "List the project's teams."
  (interactive)
  (azdo-view 'top 'team))

(defun azdo-project-service-connections ()
  "List the project's service connections."
  (interactive)
  (azdo-view 'top 'service-connection))

(provide 'azdo-project)
;;; azdo-project.el ends here
