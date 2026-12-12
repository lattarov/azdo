;;; azdo-boards.el --- Work items and iterations -*- lexical-binding: t; -*-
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
;; The kinds `work-item' and `iteration'.  Work items are listed by a
;; WIQL query (yours by default), by iteration, or by id, and their
;; state and assignee can be changed.
;;
;; The ARG of `work-item' is nil for your own items, or a plist with a
;; :label and one of :wiql QUERY, :iteration ID (or `current'), :ids
;; LIST, or :refs PATH, a REST path listing references to work items.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'azdo-kind)
(require 'azdo-source)

(defvar azdo-context)

(defcustom azdo-boards-mine-wiql
  "SELECT [System.Id] FROM WorkItems
WHERE [System.TeamProject] = @project
AND [System.AssignedTo] = @Me
AND [System.State] NOT IN ('Closed', 'Done', 'Completed', 'Removed')
ORDER BY [System.ChangedDate] DESC"
  "WIQL query listing your open work items.
Change the states if your process names its closed ones differently."
  :type 'string
  :group 'azdo)

(defcustom azdo-boards-limit 200
  "Most work items a WIQL query lists."
  :type 'integer
  :group 'azdo)

(defconst azdo-boards--batch 200
  "Most ids Azure DevOps accepts in one request.")

(defconst azdo-boards--list-fields
  '("System.Id" "System.Title" "System.State" "System.WorkItemType"
    "System.AssignedTo" "System.IterationPath" "System.TeamProject"
    "System.ChangedDate")
  "Fields fetched for a list.")

;;; Listing

(defun azdo-boards--items (ctx ids then else &optional done)
  "Fetch the work items with IDS for CTX, in that order.
Call THEN with them, after those in DONE, or ELSE with a message.
Items deleted or out of reach are left out."
  (if (null ids)
      (funcall then done)
    (let ((batch (seq-take ids azdo-boards--batch)))
      ;; from the organization: a query may reach into other projects
      (azdo-rest ctx "wit/workitems"
                 (lambda (data)
                   (let ((items (delq nil (azdo-kind-objects data))))
                     (azdo-boards--items
                      ctx (seq-drop ids azdo-boards--batch) then else
                      (append done
                              (delq nil
                                    (mapcar (lambda (id)
                                              (seq-find (lambda (o) (eql (alist-get 'id o) id))
                                                        items))
                                            batch))))))
                 else
                 :org-only t
                 :query `(("ids" . ,(mapconcat #'number-to-string batch ","))
                          ("fields" . ,(string-join azdo-boards--list-fields ","))
                          ("errorPolicy" . "omit"))))))

(defun azdo-boards--ids (data)
  "Ids of the work items in DATA, the answer to a query.
Flat queries answer with workItems; trees, links and iterations with
workItemRelations."
  (delete-dups
   (if-let* ((items (alist-get 'workItems data)))
       (mapcar (lambda (o) (alist-get 'id o)) items)
     (delq nil (mapcar (lambda (r) (azdo-core-get r 'target 'id))
                       (alist-get 'workItemRelations data))))))

(defun azdo-boards--iteration (ctx id then else)
  "Fetch the work items of iteration ID for CTX; call THEN or ELSE."
  (azdo-rest ctx (format "work/teamsettings/iterations/%s/workitems" id)
             (lambda (data)
               (azdo-boards--items ctx (azdo-boards--ids data) then else))
             else :team t))

(defun azdo-boards--list (ctx arg then else)
  "List the work items of ARG for CTX; call THEN or ELSE.
See the commentary of this file for ARG."
  (cond
   ((plist-get arg :ids)
    (azdo-boards--items ctx (plist-get arg :ids) then else))
   ((plist-get arg :refs)
    (azdo-rest ctx (plist-get arg :refs)
               (lambda (data)
                 (azdo-boards--items
                  ctx
                  ;; references give their ids as strings
                  (mapcar (lambda (r)
                            (string-to-number (azdo-kind-string (alist-get 'id r))))
                          (azdo-kind-objects data))
                  then else))
               else))
   ((eq (plist-get arg :iteration) 'current)
    (azdo-rest ctx "work/teamsettings/iterations"
               (lambda (data)
                 (if-let* ((iteration (car (azdo-kind-objects data))))
                     (azdo-boards--iteration ctx (alist-get 'id iteration) then else)
                   (funcall else "The team has no current iteration")))
               else :team t :query '(("$timeframe" . "current"))))
   ((plist-get arg :iteration)
    (azdo-boards--iteration ctx (plist-get arg :iteration) then else))
   (t
    (azdo-rest ctx "wit/wiql"
               (lambda (data)
                 (azdo-boards--items
                  ctx (seq-take (azdo-boards--ids data) azdo-boards-limit) then else))
               else
               :method "POST"
               :query `(("$top" . ,azdo-boards-limit))
               :body `((query . ,(or (plist-get arg :wiql) azdo-boards-mine-wiql)))))))

;;; Work items

(defun azdo-boards--field (name &rest more)
  "Getter of the work item field NAME, then of the keys MORE in it."
  (append (list 'fields name) more))

(defun azdo-boards--item-ctx (ctx item)
  "CTX in the project of work ITEM, which a query may take from another one."
  (let ((project (azdo-core-get item 'fields 'System.TeamProject)))
    (if (or (null project) (equal project (plist-get ctx :project)))
        ctx
      (list :org (plist-get ctx :org) :project project))))

(defun azdo-boards--linked-ids (item)
  "Ids of the work items linked to ITEM."
  (delete-dups
   (cl-loop for r in (alist-get 'relations item)
            for url = (or (alist-get 'url r) "")
            when (string-match "/workitems/\\([0-9]+\\)\\'" (downcase url))
            collect (string-to-number (match-string 1 url)))))

(azdo-define-kind work-item
  :title "Work items"
  :list #'azdo-boards--list
  :show (lambda (ctx item then else)
          (azdo-rest ctx (format "wit/workitems/%s" (alist-get 'id item))
                     then else :org-only t :query '(("$expand" . "all"))))
  :label (lambda (o) (format "#%s %s" (alist-get 'id o)
                             (or (azdo-core-get o 'fields 'System.Title) "")))
  :columns `(("ID" id 8)
             ("Type" ,(azdo-boards--field 'System.WorkItemType) 14)
             ("State" ,(azdo-boards--field 'System.State) 12)
             ("Assigned to" ,(azdo-boards--field 'System.AssignedTo 'displayName) 22)
             ("Title" ,(azdo-boards--field 'System.Title) 70))
  :fields `(("ID" id)
            ("Type" ,(azdo-boards--field 'System.WorkItemType))
            ("State" ,(azdo-boards--field 'System.State))
            ("Reason" ,(azdo-boards--field 'System.Reason))
            ("Assigned to" ,(azdo-boards--field 'System.AssignedTo 'displayName))
            ("Area" ,(azdo-boards--field 'System.AreaPath))
            ("Iteration" ,(azdo-boards--field 'System.IterationPath))
            ("Tags" ,(azdo-boards--field 'System.Tags))
            ("Created" ,(lambda (o) (azdo-kind-time
                                     (azdo-core-get o 'fields 'System.CreatedDate))))
            ("Changed" ,(lambda (o) (azdo-kind-time
                                     (azdo-core-get o 'fields 'System.ChangedDate)))))
  :sections `(("Description" ,(azdo-boards--field 'System.Description))
              ("Repro steps" ,(azdo-boards--field 'Microsoft.VSTS.TCM.ReproSteps))
              ("Acceptance criteria"
               ,(azdo-boards--field 'Microsoft.VSTS.Common.AcceptanceCriteria)))
  :related `(("Linked work items" work-item
              ,(lambda (o)
                 (when-let* ((ids (azdo-boards--linked-ids o)))
                   (list :label (format "linked to #%s" (alist-get 'id o)) :ids ids)))))
  :url (lambda (ctx o)
         (azdo-core-web-url (plist-get ctx :org)
                            (plist-get (azdo-boards--item-ctx ctx o) :project)
                            'work-item (alist-get 'id o)))
  :limit (lambda (arg) (when (or (null arg) (plist-get arg :wiql)) azdo-boards-limit))
  :actions '(("s" "Set state" azdo-boards-set-state)
             ("a" "Assign" azdo-boards-assign)))

;;; Changing work items

(defun azdo-boards-update (ctx item field value &optional then)
  "In CTX, set FIELD, such as \"System.State\", of work ITEM to VALUE.
Call THEN, if any, with the changed item.  The change is refused when
someone else changed ITEM after it was fetched."
  (let ((id (alist-get 'id item)) (rev (alist-get 'rev item)))
    (azdo-rest ctx (format "wit/workitems/%s" id)
               (lambda (new)
                 (message "#%s: %s is now %s" id field
                          (if (string-empty-p value) "empty" value))
                 (when then (funcall then new)))
               (lambda (msg) (message "#%s was not changed: %s" id msg))
               :method "PATCH" :org-only t
               :content-type "application/json-patch+json"
               :body (vconcat
                      (when rev
                        `(((op . "test") (path . "/rev") (value . ,rev))))
                      `(((op . "add") (path . ,(concat "/fields/" field))
                         (value . ,value)))))))

(defun azdo-boards--states (ctx item)
  "States that work ITEM, seen from CTX, can have, for completion."
  (ignore-errors
    (mapcar (lambda (s) (alist-get 'name s))
            (azdo-kind-objects
             (azdo-rest-sync (azdo-boards--item-ctx ctx item)
                             (format "wit/workitemtypes/%s/states"
                                     (azdo-core-hex (azdo-core-get item 'fields
                                                                   'System.WorkItemType))))))))

(defun azdo-boards--members (ctx)
  "Unique names of the members of CTX's team, for completion.
Without a team, the project's default team is used."
  (ignore-errors
    (let* ((project (format "projects/%s" (azdo-core-hex (plist-get ctx :project))))
           (team (or (plist-get ctx :team)
                     (azdo-core-get (azdo-rest-sync ctx project :org-only t)
                                    'defaultTeam 'id))))
      (mapcar (lambda (m) (azdo-core-get m 'identity 'uniqueName))
              (azdo-kind-objects
               (azdo-rest-sync ctx (format "%s/teams/%s/members" project
                                           (azdo-core-hex team))
                               :org-only t :paged t))))))

(defun azdo-boards-set-state (item state)
  "Change the state of work ITEM, at point, to STATE."
  (interactive
   (let* ((item (azdo-object-at-point 'work-item))
          (states (azdo-boards--states azdo-context item))
          (now (azdo-core-get item 'fields 'System.State)))
     (list item (completing-read (format "State of #%s (now %s): " (alist-get 'id item) now)
                                 (remove now states) nil (and states t)))))
  (when (string-empty-p state) (user-error "No state given"))
  (let ((buffer (current-buffer)))
    (azdo-boards-update azdo-context item "System.State" state
                        (lambda (_) (azdo-refresh-buffer buffer)))))

(defun azdo-boards-assign (item who)
  "Assign work ITEM, at point, to WHO, a unique name; empty unassigns it."
  (interactive
   (let ((item (azdo-object-at-point 'work-item)))
     (list item
           (completing-read (format "Assign #%s to (empty for nobody): " (alist-get 'id item))
                            (azdo-boards--members
                             (azdo-boards--item-ctx azdo-context item))))))
  (let ((buffer (current-buffer)))
    (azdo-boards-update azdo-context item "System.AssignedTo" who
                        (lambda (_) (azdo-refresh-buffer buffer)))))

;;; Iterations

(defun azdo-boards--day (value)
  "Day of VALUE, an iteration's date; iterations have no time of day."
  (and (stringp value) (substring value 0 (min 10 (length value)))))

(azdo-define-kind iteration
  :title "Iterations"
  :list (lambda (ctx _arg then else)
          (azdo-rest ctx "work/teamsettings/iterations" then else :team t))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "work/teamsettings/iterations/%s" (alist-get 'id o))
                     then else :team t))
  :columns `(("Name" name 24)
             ("Start" ,(lambda (o) (azdo-boards--day (azdo-core-get o 'attributes 'startDate))) 11)
             ("Finish" ,(lambda (o) (azdo-boards--day (azdo-core-get o 'attributes 'finishDate))) 11)
             ("When" attributes.timeFrame 9)
             ("Path" path 50))
  :related `(("Work items" work-item
              ,(lambda (o) (list :label (or (alist-get 'path o) (alist-get 'name o))
                                 :iteration (alist-get 'id o)))))
  ;; a sprint's page is under its team; without one, link to the hub
  :url (lambda (ctx o)
         (azdo-kind-web-url
          ctx (if-let* ((team (plist-get ctx :team)) (path (alist-get 'path o)))
                  (format "_sprints/taskboard/%s/%s" (azdo-core-hex team)
                          (mapconcat #'azdo-core-hex (split-string path "\\\\" t) "/"))
                "_sprints")))
  :actions '(("i" "Work items" azdo-boards-iteration-items)))

(defun azdo-boards-iteration-items (iteration)
  "List the work items of ITERATION, at point."
  (interactive (list (azdo-object-at-point 'iteration)))
  (azdo-view 'list 'work-item azdo-context
             (list :label (or (alist-get 'path iteration) (alist-get 'name iteration))
                   :iteration (alist-get 'id iteration))))

;;; Commands of the menu

(defun azdo-boards-mine ()
  "List your open work items; see `azdo-boards-mine-wiql'."
  (interactive)
  (azdo-view 'top 'work-item))

(defun azdo-boards-current-iteration ()
  "List the work items of the team's current iteration."
  (interactive)
  (azdo-view 'top 'work-item '(:label "current iteration" :iteration current)))

(defun azdo-boards-iterations ()
  "List the team's iterations."
  (interactive)
  (azdo-view 'top 'iteration))

(defvar azdo-boards-wiql-history nil
  "WIQL queries entered.")

(defun azdo-boards-wiql (query &optional label)
  "List the work items that the WIQL QUERY finds.
LABEL names the list; it defaults to the query itself."
  (interactive
   (list (read-string "WIQL: " (azdo-boards--filter-wiql
                                (transient-args 'azdo-boards-query))
                      'azdo-boards-wiql-history)))
  (azdo-view 'top 'work-item
             (list :label (or label (string-join (split-string query) " "))
                   :wiql query)))

(defun azdo-boards--filter-wiql (args)
  "WIQL query for ARGS, the arguments of `azdo-boards-query'."
  (cl-flet ((value (name) (transient-arg-value name args))
            (quoted (s) (format "'%s'" (string-replace "'" "''" s))))
    (concat
     "SELECT [System.Id] FROM WorkItems WHERE [System.TeamProject] = @project"
     (if-let* ((v (value "--type="))) (format " AND [System.WorkItemType] = %s" (quoted v)) "")
     (if-let* ((v (value "--state="))) (format " AND [System.State] = %s" (quoted v)) "")
     (if-let* ((v (value "--assigned-to=")))
         (format " AND [System.AssignedTo] = %s"
                 (if (string-equal-ignore-case v "@me") "@Me" (quoted v)))
       "")
     (if-let* ((v (value "--title="))) (format " AND [System.Title] CONTAINS %s" (quoted v)) "")
     " ORDER BY [System.ChangedDate] DESC")))

(defun azdo-boards-query-run (args)
  "List the work items matching ARGS, from `azdo-boards-query'."
  (interactive (list (transient-args 'azdo-boards-query)))
  (azdo-boards-wiql (azdo-boards--filter-wiql args)
                    (if args
                        (mapconcat (lambda (arg) (string-remove-prefix "--" arg)) args ", ")
                      "all")))

(transient-define-prefix azdo-boards-query ()
  "Filter work items."
  ["Filter"
   ("-t" "Type" "--type=")
   ("-s" "State" "--state=")
   ("-a" "Assigned to (@me for you)" "--assigned-to=")
   ("-w" "Words in the title" "--title=")]
  ["Show"
   ("RET" "Work items" azdo-boards-query-run)
   ("e" "Edit the WIQL first" azdo-boards-wiql)])

(provide 'azdo-boards)
;;; azdo-boards.el ends here
