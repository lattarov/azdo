;;; azdo-test-util.el --- Shared fakes of azdo's specs -*- lexical-binding: t; -*-
;;; Commentary:
;; The az CLI is faked at `azdo-core-az-function' and HTTP at
;; `azdo-core-request-function', and nothing else.  Answers come from
;; JSON files under test/fixtures/: az output at the top, and under
;; rest/ a made-up organization shaped as the REST 7.1 reference says.
;;; Code:

(require 'buttercup)
(require 'azdo)

(defconst azdo-test--fixtures
  (expand-file-name "fixtures" (file-name-directory
                                (or load-file-name buffer-file-name)))
  "Directory of captured az output.")

(defun azdo-test--fixture (name)
  "Contents of fixture NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name azdo-test--fixtures))
    (buffer-string)))

(defvar azdo-test--az-calls nil
  "Argument lists given to the fake az, newest first.")

(defun azdo-test--fake-az (responder)
  "Return an `azdo-core-az-function' answering with RESPONDER.
RESPONDER gets ARGS and returns (EXIT-CODE STDOUT STDERR)."
  (lambda (args then else)
    (push args azdo-test--az-calls)
    (pcase-let ((`(,code ,stdout ,stderr) (funcall responder args)))
      (if (eql code 0)
          (funcall then (cons stdout stderr))
        (funcall else (cons code stderr))))
    nil))

(defun azdo-test--az-serving (table)
  "Fake az answering from TABLE, a list of (PREFIX . FIXTURE).
PREFIX is the list of leading arguments a command must have."
  (azdo-test--fake-az
   (lambda (args)
     (if-let* ((hit (seq-find (lambda (e) (equal (car e) (seq-take args (length (car e)))))
                              table)))
         (list 0 (azdo-test--fixture (cdr hit)) "")
       (list 2 "" (format "unexpected az %s" args))))))

(defun azdo-test--table (buffer)
  "Column names and row count of the vtable in BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (let ((m (text-property-search-forward 'vtable)))
        (when m
          (goto-char (prop-match-beginning m))
          (let ((table (vtable-current-table)))
            (list (mapcar #'vtable-column-name (vtable-columns table))
                  (length (vtable-objects table)))))))))

(defun azdo-test--kill-buffers ()
  "Kill every azdo buffer."
  (dolist (b (buffer-list))
    (when (string-prefix-p "azdo: " (buffer-name b))
      (kill-buffer b))))

(defconst azdo-test--ctx '(:org "contoso" :project "Payments")
  "Context used by the specs.")

;;; A fake Azure DevOps

(defvar azdo-test--requests nil
  "REST requests received, newest first, as (METHOD PATH QUERY BODY TYPE).
PATH is decoded and below the organization, QUERY is an alist.")

(defvar azdo-test--overrides nil
  "Routes tried before `azdo-test--routes', in the same form.")

(defconst azdo-test--routes
  '(("POST" "Payments/_apis/wit/wiql" "wiql")
    ("GET" "_apis/wit/workitems" "workitems")
    ("GET" "_apis/wit/workitems/101" "workitem")
    ("PATCH" "_apis/wit/workitems/101" "workitem")
    ("GET" "Payments/_apis/wit/workitemtypes/Bug/states" "workitem-states")
    ("GET" "Payments/_apis/work/teamsettings/iterations" "iterations")
    ("GET" "Payments/_apis/work/teamsettings/iterations/a589a806-bf11-4d4f-a031-c19813331553"
     "iteration")
    ("GET" "Payments/_apis/work/teamsettings/iterations/a589a806-bf11-4d4f-a031-c19813331553/workitems"
     "iteration-workitems")
    ("GET" "Payments/_apis/pipelines" "pipelines")
    ("GET" "Payments/_apis/pipelines/12" "pipeline")
    ("POST" "Payments/_apis/pipelines/12/runs" "pipeline-run")
    ("GET" "Payments/_apis/build/builds" "builds")
    ("GET" "Payments/_apis/build/builds/345" "build-done")
    ("PATCH" "Payments/_apis/build/builds/345" "build-live")
    ("GET" "Payments/_apis/build/builds/345/timeline" "timeline-done")
    ("GET" "Payments/_apis/build/builds/345/logs/6" "log-6")
    ("GET" "Payments/_apis/build/builds/345/logs/7" "log-7")
    ("GET" "Payments/_apis/build/builds/345/artifacts" "artifacts")
    ("GET" "Payments/_apis/distributedtask/variablegroups" "variablegroups")
    ("GET" "Payments/_apis/distributedtask/variablegroups/3" "variablegroup")
    ("GET" "Payments/_apis/git/repositories" "repositories")
    ("GET" "Payments/_apis/git/repositories/c3b1f0aa-1d52-4d0e-8a77-6f2b9e5c4d10/refs" "refs")
    ("GET" "Payments/_apis/git/repositories/c3b1f0aa-1d52-4d0e-8a77-6f2b9e5c4d10/pullrequests"
     "pullrequests")
    ("GET" "Payments/_apis/git/repositories/c3b1f0aa-1d52-4d0e-8a77-6f2b9e5c4d10/pullRequests/42/workitems"
     "pullrequest-workitems")
    ("GET" "Payments/_apis/git/pullrequests" "pullrequests")
    ("GET" "_apis/projects" "projects")
    ("GET" "_apis/projects/0f6c1a52-2b9e-4c1e-9a43-3c1d5a7e8b01" "project")
    ("GET" "_apis/projects/Payments" "project")
    ("GET" "_apis/projects/Payments/teams" "teams")
    ("GET" "_apis/projects/Payments/teams/5a1d0c3e-7f42-4b8a-9c11-2e6f8d4b7a90/members" "members")
    ("GET" "Payments/_apis/serviceendpoint/endpoints" "endpoints")
    ("GET" "Payments/_apis/serviceendpoint/endpoints/5f4e3d2c-1b0a-4998-8776-655443322110"
     "endpoint"))
  "What the fake organization answers: (METHOD PATH ANSWER).
ANSWER is the name of a file under fixtures/rest/, or (STATUS . TEXT).")

;; Not `url-parse-query-string': before Emacs 31 it garbles the value of a
;; key with an escape in it, as in "%24top=200".
(defun azdo-test--parse-query (query)
  "Decode the QUERY string of a URL into an alist."
  (mapcar (lambda (param)
            (let ((kv (split-string param "=")))
              (cons (azdo-core-unhex (car kv))
                    (azdo-core-unhex (string-join (cdr kv) "=")))))
          (split-string query "&" t)))

(defun azdo-test--fake-rest (method url headers body then else)
  "Answer METHOD on URL from the routes; an `azdo-core-request-function'.
HEADERS and BODY are recorded; THEN or ELSE gets the answer.  Anything
not in the routes is a 404, as it would be."
  (unless (string-match "\\`https://dev\\.azure\\.com/contoso/\\([^?]*\\)\\(?:\\?\\(.*\\)\\)?\\'" url)
    (error "Request outside the organization: %s" url))
  (let* ((raw-path (match-string 1 url))
         (raw-query (or (match-string 2 url) ""))
         ;; only now: decoding clobbers the match data
         (path (azdo-core-unhex raw-path))
         (query (azdo-test--parse-query raw-query))
         (route (seq-find (lambda (r) (and (equal (nth 0 r) method) (equal (nth 1 r) path)))
                          (append azdo-test--overrides azdo-test--routes)))
         (answer (nth 2 route)))
    (push (list method path query
                (and body (json-parse-string body :object-type 'alist :array-type 'list))
                (alist-get "Content-Type" headers nil nil #'equal))
          azdo-test--requests)
    (cond ((null route) (funcall else (cons 404 (format "{\"message\":\"no %s %s\"}" method path))))
          ((stringp answer)
           (funcall then (cons 200 (azdo-test--fixture (format "rest/%s.json" answer)))))
          ((< (car answer) 300) (funcall then answer))
          (t (funcall else answer)))
    nil))

(defun azdo-test--start ()
  "Start a spec against the fake organization, with nothing cached."
  (azdo-test--kill-buffers)
  (azdo-source-clear-cache)
  (setq azdo-test--requests nil
        azdo-test--overrides nil
        azdo-context-selected azdo-test--ctx
        azdo-core-auth-function (lambda (_org then _else) (funcall then "Bearer SECRET"))
        azdo-core-request-function #'azdo-test--fake-rest
        azdo-core-az-function (lambda (args &rest _) (error "Ran az %s" args))))

(defun azdo-test--stop ()
  "Undo `azdo-test--start'."
  (azdo-test--kill-buffers)
  (setq azdo-context-selected nil
        azdo-core-auth-function #'azdo-core--auth-header
        azdo-core-request-function #'azdo-core--plz-request
        azdo-core-az-function #'azdo-core--az-process))

(defun azdo-test--paths (&optional method)
  "Paths requested with METHOD, \"GET\" by default, oldest first."
  (cl-loop for (m path) in (reverse azdo-test--requests)
           when (equal m (or method "GET")) collect path))

(defun azdo-test--goto-row (text)
  "Move to the first table row holding TEXT."
  (goto-char (point-min))
  (unless (search-forward text nil t)
    (error "No %S in: %s" text (buffer-string)))
  (unless (vtable-current-object)
    (error "%S is not in a row" text)))

(provide 'azdo-test-util)
;;; azdo-test-util.el ends here
