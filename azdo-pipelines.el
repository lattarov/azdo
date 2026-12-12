;;; azdo-pipelines.el --- Pipelines, runs, logs and variable groups -*- lexical-binding: t; -*-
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
;; The kinds `pipeline', `run', `run-step', `run-artifact' and
;; `variable-group'.  A run's steps are followed live while their
;; buffer is visible, and RET on a step shows its log.
;;
;; The ARG of `run' is nil for every run of the project, or (:label NAME
;; :pipeline ID).  That of `run-step' and `run-artifact' is (:label NAME
;; :run ID).
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'iso8601)
(require 'transient)
(require 'azdo-kind)
(require 'azdo-source)

(defvar azdo-context)

(defcustom azdo-pipelines-run-limit 100
  "Most runs listed, newest first."
  :type 'integer
  :group 'azdo)

;;; Pipelines

(defun azdo-pipelines--runs-arg (pipeline)
  "ARG of kind `run' for the runs of PIPELINE."
  (list :label (format "%s #%s" (alist-get 'name pipeline) (alist-get 'id pipeline))
        :pipeline (alist-get 'id pipeline)))

(azdo-define-kind pipeline
  :title "Pipelines"
  :list (lambda (ctx _arg then else) (azdo-rest ctx "pipelines" then else))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "pipelines/%s" (alist-get 'id o)) then else))
  :columns '(("ID" id 8) ("Name" name 50) ("Folder" folder 40))
  :related `(("Runs" run azdo-pipelines--runs-arg))
  :url (lambda (ctx o)
         (azdo-core-web-url (plist-get ctx :org) (plist-get ctx :project)
                            'pipeline (alist-get 'id o)))
  :actions '(("b" "Runs" azdo-pipelines-runs-of)
             ("r" "Run…" azdo-pipelines-run)))

(defun azdo-pipelines-runs-of (pipeline)
  "List the runs of PIPELINE, at point."
  (interactive (list (azdo-object-at-point 'pipeline)))
  (azdo-view 'list 'run azdo-context (azdo-pipelines--runs-arg pipeline)))

;;; Running a pipeline

(defun azdo-pipelines--parameters (string)
  "Parse STRING, such as \"env=dev note='two words'\", into an alist."
  (mapcar (lambda (word)
            (unless (string-match "\\`\\([^=]+\\)=\\(\\(?:.\\|\n\\)*\\)\\'" word)
              (user-error "Not a name=value parameter: %s" word))
            (cons (intern (match-string 1 word)) (match-string 2 word)))
          (split-string-shell-command string)))

(defun azdo-pipelines-queue (ctx pipeline branch parameters then else)
  "Queue a run of PIPELINE for CTX; call THEN with the run, or ELSE.
BRANCH, a name or a full ref, defaults to the pipeline's own branch.
PARAMETERS is an alist of template parameters."
  (azdo-rest ctx (format "pipelines/%s/runs" (alist-get 'id pipeline)) then else
             :method "POST"
             :body (or (append
                        (when branch
                          `((resources
                             . ((repositories
                                 . ((self
                                     . ((refName
                                         . ,(if (string-prefix-p "refs/" branch)
                                                branch
                                              (concat "refs/heads/" branch)))))))))))
                        (when parameters `((templateParameters . ,parameters))))
                       ;; nil would send no body at all
                       (make-hash-table))))

(defun azdo-pipelines-run-now (ctx pipeline args)
  "Queue a run of PIPELINE for CTX with ARGS and follow its steps.
ARGS are the arguments of the transient `azdo-pipelines-run'."
  (interactive (append (oref transient-current-prefix scope)
                       (list (transient-args 'azdo-pipelines-run))))
  (let ((name (alist-get 'name pipeline))
        (parameters (transient-arg-value "--parameters=" args)))
    (azdo-pipelines-queue
     ctx pipeline (transient-arg-value "--branch=" args)
     (and parameters (azdo-pipelines--parameters parameters))
     (lambda (run)
       (message "Queued %s %s" name (or (alist-get 'name run) (alist-get 'id run)))
       (azdo-view 'list 'run-step ctx
                  (list :label (format "%s %s" name
                                       (or (alist-get 'name run) (alist-get 'id run)))
                        :run (alist-get 'id run))))
     (lambda (msg) (message "%s was not queued: %s" name msg)))))

(transient-define-prefix azdo-pipelines-run (ctx pipeline)
  "Run PIPELINE, at point, for CTX."
  ["Options"
   ("-b" "Branch (default: the pipeline's)" "--branch=")
   ("-p" "Parameters (name=value …)" "--parameters=")]
  ["Run"
   ("RET" "Queue and follow" azdo-pipelines-run-now)]
  (interactive (list azdo-context (azdo-object-at-point 'pipeline)))
  (transient-setup 'azdo-pipelines-run nil nil :scope (list ctx pipeline)))

;;; Runs

(defun azdo-pipelines--run-label (run)
  "Name of RUN with its pipeline."
  (string-join (delq nil (list (azdo-core-get run 'definition 'name)
                               (or (alist-get 'buildNumber run)
                                   (azdo-kind-string (alist-get 'id run)))))
               " "))

(defun azdo-pipelines--run-arg (run)
  "ARG of the kinds listing parts of RUN."
  (list :label (azdo-pipelines--run-label run) :run (alist-get 'id run)))

(azdo-define-kind run
  :title "Pipeline runs"
  :list (lambda (ctx arg then else)
          (azdo-rest ctx "build/builds" then else
                     :query (append
                             (when-let* ((id (plist-get arg :pipeline)))
                               `(("definitions" . ,id)))
                             `(("queryOrder" . "queueTimeDescending")
                               ("$top" . ,azdo-pipelines-run-limit)))))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "build/builds/%s" (alist-get 'id o)) then else))
  :label (lambda (o) (azdo-pipelines--run-label o))
  :columns `(("Run" buildNumber 16)
             ("Pipeline" definition.name 28)
             ("Status" ,(lambda (o) (azdo-kind-status (alist-get 'status o))) 11)
             ("Result" ,(lambda (o) (azdo-kind-status (alist-get 'result o))) 18)
             ("Branch" ,(lambda (o) (azdo-core-strip-ref (alist-get 'sourceBranch o))) 28)
             ("Queued" ,(lambda (o) (azdo-kind-time (alist-get 'queueTime o))) 17))
  :fields `(("Run" buildNumber)
            ("Pipeline" definition.name)
            ("Status" ,(lambda (o) (azdo-kind-status (alist-get 'status o))))
            ("Result" ,(lambda (o) (azdo-kind-status (alist-get 'result o))))
            ("Reason" reason)
            ("Branch" ,(lambda (o) (azdo-core-strip-ref (alist-get 'sourceBranch o))))
            ("Commit" sourceVersion)
            ("Requested for" requestedFor.displayName)
            ("Queued" ,(lambda (o) (azdo-kind-time (alist-get 'queueTime o))))
            ("Started" ,(lambda (o) (azdo-kind-time (alist-get 'startTime o))))
            ("Finished" ,(lambda (o) (azdo-kind-time (alist-get 'finishTime o)))))
  :sections '(("Parameters" templateParameters) ("Triggered by" triggerInfo))
  :related `(("Steps" run-step azdo-pipelines--run-arg)
             ("Artifacts" run-artifact azdo-pipelines--run-arg))
  :url (lambda (ctx o)
         (azdo-core-web-url (plist-get ctx :org) (plist-get ctx :project)
                            'build (alist-get 'id o)))
  :limit (lambda (_arg) azdo-pipelines-run-limit)
  :actions '(("f" "Follow steps" azdo-pipelines-follow)
             ("l" "Logs" azdo-pipelines-logs)
             ("a" "Artifacts" azdo-pipelines-artifacts)
             ("k" "Cancel" azdo-pipelines-cancel)))

(defun azdo-pipelines-follow (run)
  "List the steps of RUN, at point, and follow them until it completes."
  (interactive (list (azdo-object-at-point 'run)))
  (azdo-view 'list 'run-step azdo-context (azdo-pipelines--run-arg run)))

(defun azdo-pipelines-artifacts (run)
  "List the artifacts of RUN, at point."
  (interactive (list (azdo-object-at-point 'run)))
  (azdo-view 'list 'run-artifact azdo-context (azdo-pipelines--run-arg run)))

(defun azdo-pipelines-cancel (run)
  "Cancel RUN, at point, after confirmation."
  (interactive (list (azdo-object-at-point 'run)))
  (let ((buffer (current-buffer))
        (label (azdo-pipelines--run-label run)))
    (when (equal (alist-get 'status run) "completed")
      (user-error "%s is already completed" label))
    (when (y-or-n-p (format "Cancel %s? " label))
      (azdo-rest azdo-context (format "build/builds/%s" (alist-get 'id run))
                 (lambda (_)
                   (message "%s is being cancelled" label)
                   (azdo-refresh-buffer buffer))
                 (lambda (msg) (message "%s was not cancelled: %s" label msg))
                 :method "PATCH" :body '((status . "cancelling"))))))

;;; Steps

(defun azdo-pipelines--tree (records)
  "Sort RECORDS, a run's timeline, as a tree and tag each with its depth.
Phases are left out: each only repeats the job under it."
  (let ((children (make-hash-table :test #'equal))
        (ids (mapcar (lambda (r) (alist-get 'id r)) records))
        rows)
    (dolist (r records)
      (let ((parent (alist-get 'parentId r)))
        (push r (gethash (and (member parent ids) parent) children))))
    (cl-labels ((walk (parent depth)
                  (dolist (r (sort (copy-sequence (gethash parent children))
                                   (lambda (a b) (< (or (alist-get 'order a) 0)
                                                    (or (alist-get 'order b) 0)))))
                    (let ((phase (equal (alist-get 'type r) "Phase")))
                      (unless phase
                        (push (car (azdo-kind-tag (list r) 'depth depth)) rows))
                      (walk (alist-get 'id r) (if phase depth (1+ depth)))))))
      ;; under the row of the run itself
      (walk nil 1))
    (nreverse rows)))

(defun azdo-pipelines--steps (build timeline)
  "Rows of the steps of BUILD from its TIMELINE, below the build itself."
  (mapcar (lambda (o)
            (car (azdo-kind-tag (list o)
                                'depth (or (azdo-kind-tagged o 'depth) 0)
                                'run (alist-get 'id build))))
          (cons `((id . ,(azdo-kind-string (alist-get 'id build)))
                  (type . "Run")
                  (name . ,(azdo-pipelines--run-label build))
                  (state . ,(alist-get 'status build))
                  (result . ,(alist-get 'result build))
                  (startTime . ,(alist-get 'startTime build))
                  (finishTime . ,(alist-get 'finishTime build)))
                (azdo-pipelines--tree (alist-get 'records timeline)))))

(defun azdo-pipelines--duration (step)
  "How long STEP took, or has taken so far, or nil."
  (when-let* ((start (alist-get 'startTime step)))
    (let* ((finish (alist-get 'finishTime step))
           (seconds (max 0 (floor (- (if finish
                                         (float-time (encode-time (iso8601-parse finish)))
                                       (float-time))
                                     (float-time (encode-time (iso8601-parse start))))))))
      (if (< seconds 3600)
          (format "%d:%02d" (/ seconds 60) (% seconds 60))
        (format "%d:%02d:%02d" (/ seconds 3600) (% (/ seconds 60) 60) (% seconds 60))))))

(defun azdo-pipelines--issues (step)
  "Count of the errors and warnings of STEP, or nil."
  (let ((errors (or (alist-get 'errorCount step) 0))
        (warnings (or (alist-get 'warningCount step) 0)))
    (unless (= 0 errors warnings)
      (string-join (delq nil (list (and (> errors 0) (format "%dE" errors))
                                   (and (> warnings 0) (format "%dW" warnings))))
                   " "))))

(azdo-define-kind run-step
  :title "Steps"
  :needs-arg t
  ;; the build comes first: once it is completed, the timeline is final
  :list (lambda (ctx arg then else)
          (let ((path (format "build/builds/%s" (plist-get arg :run))))
            (azdo-rest ctx path
                       (lambda (build)
                         (azdo-rest ctx (concat path "/timeline")
                                    (lambda (timeline)
                                      (funcall then (azdo-pipelines--steps build timeline)))
                                    else))
                       else)))
  :poll (lambda (steps)
          (let ((state (alist-get 'state (car steps))))
            (and state (not (equal state "completed")))))
  :open #'azdo-pipelines--open-step
  :columns `(("Step" ,(lambda (o) (concat (make-string (* 2 (azdo-kind-tagged o 'depth)) ?\s)
                                          (alist-get 'name o)))
              50)
             ("Type" type 10)
             ("State" ,(lambda (o) (azdo-kind-status (alist-get 'state o))) 11)
             ("Result" ,(lambda (o) (azdo-kind-status (alist-get 'result o))) 20)
             ("Time" ,(lambda (o) (azdo-pipelines--duration o)) 9)
             ("Issues" ,(lambda (o) (azdo-pipelines--issues o)) 8))
  :url (lambda (ctx o)
         (let ((url (azdo-core-web-url (plist-get ctx :org) (plist-get ctx :project)
                                       'build (azdo-kind-tagged o 'run)))
               (id (alist-get 'id o)))
           (pcase (alist-get 'type o)
             ("Job" (format "%s&view=logs&j=%s" url id))
             ("Task" (format "%s&view=logs&j=%s&t=%s" url (alist-get 'parentId o) id))
             (_ url))))
  :actions '(("l" "Log" azdo-pipelines-step-log)))

(defun azdo-pipelines--open-step (ctx step)
  "Show the log of STEP for CTX; the run's own row shows every job's."
  (let ((run (azdo-kind-tagged step 'run))
        (log (azdo-core-get step 'log 'id)))
    (cond ((equal (alist-get 'type step) "Run")
           (azdo-pipelines--open-logs ctx run (alist-get 'name step)))
          (log
           (azdo-view 'text (format "Log: %s #%s" (alist-get 'name step) log) ctx
                      (lambda (then else) (azdo-pipelines--log ctx run log then else))))
          (t (user-error "%s has no log yet" (alist-get 'name step))))))

(defun azdo-pipelines-step-log (step)
  "Show the log of STEP, at point."
  (interactive (list (azdo-object-at-point 'run-step)))
  (azdo-pipelines--open-step azdo-context step))

;;; Logs

(defun azdo-pipelines--log (ctx run log then else)
  "Fetch LOG, an id, of RUN, an id, for CTX; call THEN with its text, or ELSE."
  (azdo-rest ctx (format "build/builds/%s/logs/%s" run log)
             (lambda (data)
               (funcall then (mapconcat (lambda (line) (concat line "\n"))
                                        (azdo-kind-objects data) "")))
             else))

(defun azdo-pipelines--job-logs (ctx run then else)
  "Fetch the logs of every job of RUN, an id, for CTX.
Call THEN with them as one text, or ELSE with a message."
  (azdo-rest
   ctx (format "build/builds/%s/timeline" run)
   (lambda (timeline)
     (let ((jobs (seq-filter (lambda (r) (and (equal (alist-get 'type r) "Job")
                                              (alist-get 'log r)))
                             (azdo-pipelines--tree (alist-get 'records timeline))))
           (text ""))
       (cl-labels ((next ()
                     (if (null jobs)
                         (funcall then (if (string-empty-p text) "No log yet.\n" text))
                       (let ((job (pop jobs)))
                         (azdo-pipelines--log
                          ctx run (azdo-core-get job 'log 'id)
                          (lambda (log)
                            (setq text (format "%s===== %s =====\n%s\n" text
                                               (alist-get 'name job) log))
                            (next))
                          else)))))
         (next))))
   else))

(defun azdo-pipelines--open-logs (ctx run label)
  "Show the logs of every job of RUN, an id named LABEL, for CTX."
  (azdo-view 'text (format "Logs: %s" label) ctx
             (lambda (then else) (azdo-pipelines--job-logs ctx run then else))))

(defun azdo-pipelines-logs (run)
  "Show the logs of every job of RUN, at point."
  (interactive (list (azdo-object-at-point 'run)))
  (azdo-pipelines--open-logs azdo-context (alist-get 'id run)
                             (azdo-pipelines--run-label run)))

;;; Artifacts

(azdo-define-kind run-artifact
  :title "Artifacts"
  :needs-arg t
  :list (lambda (ctx arg then else)
          (azdo-rest ctx (format "build/builds/%s/artifacts" (plist-get arg :run))
                     then else))
  :columns '(("Name" name 40) ("Type" resource.type 18))
  ;; the browser, already signed in, downloads it
  :url (lambda (_ctx o) (azdo-core-get o 'resource 'downloadUrl)))

;;; Variable groups

(defun azdo-pipelines--variables (group)
  "Variables of GROUP as an alist of names and values."
  (mapcar (lambda (v)
            (cons (car v)
                  (if (alist-get 'isSecret (cdr v))
                      "(secret)"
                    (or (alist-get 'value (cdr v)) ""))))
          (alist-get 'variables group)))

(azdo-define-kind variable-group
  :title "Variable groups"
  :list (lambda (ctx _arg then else)
          (azdo-rest ctx "distributedtask/variablegroups" then else))
  :show (lambda (ctx o then else)
          (azdo-rest ctx (format "distributedtask/variablegroups/%s" (alist-get 'id o))
                     then else))
  :columns `(("ID" id 6)
             ("Name" name 36)
             ("Variables" ,(lambda (o) (length (alist-get 'variables o))) 10)
             ("Modified" ,(lambda (o) (azdo-kind-time (alist-get 'modifiedOn o))) 17)
             ("Description" description 50))
  :fields `(("ID" id) ("Name" name) ("Type" type) ("Description" description)
            ("Modified" ,(lambda (o) (azdo-kind-time (alist-get 'modifiedOn o))))
            ("Modified by" modifiedBy.displayName))
  :sections `(("Variables" ,(lambda (o) (azdo-pipelines--variables o))))
  :url (lambda (ctx o)
         (azdo-kind-web-url
          ctx (format "_library?itemType=VariableGroups&view=VariableGroupView&variableGroupId=%s"
                      (alist-get 'id o)))))

;;; Commands of the menu

(defun azdo-pipelines-list ()
  "List the project's pipelines."
  (interactive)
  (azdo-view 'top 'pipeline))

(defun azdo-pipelines-runs ()
  "List the latest runs of the project."
  (interactive)
  (azdo-view 'top 'run))

(defun azdo-pipelines-variable-groups ()
  "List the project's variable groups."
  (interactive)
  (azdo-view 'top 'variable-group))

(provide 'azdo-pipelines)
;;; azdo-pipelines.el ends here
