;;; azdo-test.el --- Tests for azdo -*- lexical-binding: t; -*-
;;; Commentary:
;; The core: kinds, context, fetching, views, `azdo-run' and
;; `azdo-doctor'.  The services are in azdo-services-test.el.
;;; Code:

(require 'azdo-test-util)

(describe "Kinds"
  (it "registers a kind and rejects one without :list"
    (azdo-define-kind azdo-test-thing :title "Things" :list #'ignore)
    (expect (azdo-kind-get 'azdo-test-thing :title) :to-equal "Things")
    (expect (azdo-define-kind azdo-test-bad :title "Bad") :to-throw 'error)
    (expect (azdo-define-kind azdo-test-bad :title "Bad" :list #'ignore :nope 1)
            :to-throw 'error))
  (it "reads key paths, dotted symbols and lambdas"
    (let ((o '((id . 7) (_links (web (href . "https://x"))) (a (b . 2)))))
      (expect (azdo-kind-value 'id o) :to-be 7)
      (expect (azdo-kind-value '_links.web.href o) :to-equal "https://x")
      (expect (azdo-kind-value '(a b) o) :to-be 2)
      (expect (azdo-kind-value (lambda (x) (alist-get 'id x)) o) :to-be 7)
      (expect (azdo-kind-url '(:title "T" :list ignore) nil o) :to-equal "https://x")))
  (it "unwraps Azure DevOps lists and keeps other objects whole"
    (expect (azdo-kind-objects '((value ((id . 1)) ((id . 2))) (count . 2)))
            :to-equal '(((id . 1)) ((id . 2))))
    (expect (azdo-kind-objects '((value . "x") (other . 1)))
            :to-equal '(((value . "x") (other . 1))))
    (expect (azdo-kind-objects '(((id . 1)))) :to-equal '(((id . 1))))
    (expect (azdo-kind-objects nil) :to-be nil))
  (it "infers at most six scalar columns, preferred keys first"
    (let ((cols (azdo-kind-infer-columns
                 '(((zeta . "z") (nested (a . 1)) (status . "ok") (name . "n")
                    (b . 1) (c . 2) (d . 3) (e . 4) (id . 9))))))
      (expect (mapcar #'car cols) :to-equal '("id" "name" "status" "zeta" "b" "c"))))
  (it "infers one Value column for scalars"
    (expect (mapcar #'car (azdo-kind-infer-columns '("a" "b"))) :to-equal '("Value")))
  (it "puts a kind's own actions before the defaults"
    (expect (mapcar #'car (azdo-kind-actions '(:title "T" :list ignore
                                               :actions (("l" "Logs" ignore)))))
            :to-equal '("l" "v" "o" "w" "W" "j"))
    (expect (mapcar #'cadr (azdo-kind-actions '(:title "T" :list ignore
                                                :actions (("o" "Own" ignore)))))
            :to-equal '("Own" "Details" "Copy id" "Copy URL" "JSON")))
  (it "tags objects without showing the tags as JSON"
    (let ((o (car (azdo-kind-tag '(((id . 1))) 'run 5 'depth 2))))
      (expect (azdo-kind-tagged o 'run) :to-be 5)
      (expect (azdo-kind-tagged (car (azdo-kind-tag (list o) 'run 6)) 'run) :to-be 6)
      (expect (azdo-kind-untagged o) :to-equal '((id . 1)))
      (expect (azdo-kind-tagged (azdo-kind-retag '((id . 1) (full . t)) o) 'run) :to-be 5)))
  (it "formats times in the local zone and leaves odd ones alone"
    (let ((tz (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule "UTC0")
            (expect (azdo-kind-time "2026-12-12T18:00:05.1234567Z") :to-equal "2026-12-12 18:00")
            (expect (azdo-kind-time "soon") :to-equal "soon")
            (expect (azdo-kind-time nil) :to-be nil))
        (set-time-zone-rule tz)))))

(describe "Context"
  :var (dir)
  (before-each
    (setq dir (make-temp-file "azdo-ctx" t)
          azdo-context-selected nil))
  (after-each (delete-directory dir t))
  (it "reads the defaults of az devops configure"
    (make-directory (expand-file-name "azuredevops" dir))
    (with-temp-file (expand-file-name "azuredevops/config" dir)
      (insert "[defaults]\norganization = https://dev.azure.com/contoso/\nproject = Payments\n"))
    (let ((process-environment (cons (concat "AZURE_CONFIG_DIR=" dir) process-environment))
          (default-directory dir))
      (expect (azdo-context-current t)
              :to-equal '(:org "contoso" :project "Payments" :from az-config))))
  (it "prefers an Azure DevOps git remote of the current directory"
    (let ((default-directory (file-name-as-directory dir)))
      (call-process "git" nil nil nil "init" "-q")
      (call-process "git" nil nil nil "remote" "add" "origin"
                    "git@ssh.dev.azure.com:v3/contoso/Platform/api")
      (expect (azdo-context-current t)
              :to-equal '(:org "contoso" :project "Platform" :from remote))))
  (it "lets the buffer's context win, and has none otherwise"
    (let ((default-directory dir))
      (expect (azdo-context-current t) :to-be nil)
      (with-temp-buffer
        (setq azdo-context '(:org "o"))
        (expect (azdo-context-current t) :to-equal '(:org "o")))))
  (it "describes a context"
    (expect (azdo-context-string '(:org "o" :project "p")) :to-equal "o/p")
    (expect (azdo-context-string nil) :to-equal "no context")))

(describe "Fetching"
  (before-each (setq azdo-test--az-calls nil))
  (it "binds az to the context and logs failures to *azdo-log*"
    (let ((azdo-core-az-function
           (azdo-test--fake-az (lambda (_) '(1 "" "boom Bearer SECRET"))))
          (azdo-core-log-function nil)
          err)
      (when (get-buffer azdo-log-buffer) (kill-buffer azdo-log-buffer))
      (azdo-az azdo-test--ctx '("boards" "query") #'ignore (lambda (m) (setq err m)))
      (expect (car azdo-test--az-calls)
              :to-equal '("boards" "query" "--org" "https://dev.azure.com/contoso"
                          "--detect" "false" "--project" "Payments"
                          "--output" "json" "--only-show-errors"))
      (expect err :to-match "boom")
      (expect (with-current-buffer azdo-log-buffer (buffer-string)) :to-match "boom")
      (expect (with-current-buffer azdo-log-buffer (buffer-string)) :not :to-match "SECRET")))
  (it "sends REST calls under the project, or the organization"
    (let* (urls
           (azdo-core-auth-function (lambda (_o cb _e) (funcall cb "Bearer T")))
           (azdo-core-request-function
            (lambda (_m url _h _b then _e) (push url urls) (funcall then '(200 . "{}")))))
      (azdo-rest azdo-test--ctx "build/builds" #'ignore #'ignore)
      (azdo-rest azdo-test--ctx "projects" #'ignore #'ignore :org-only t)
      (expect (reverse urls)
              :to-equal '("https://dev.azure.com/contoso/Payments/_apis/build/builds?api-version=7.1"
                          "https://dev.azure.com/contoso/_apis/projects?api-version=7.1"))))
  (it "answers only the latest fetch of a buffer"
    (let (pending got)
      (with-temp-buffer
        (dotimes (i 2)
          (let ((i i))
            (azdo-source-fetch (lambda (then _else) (push (cons i then) pending) nil)
                               (lambda (v) (push v got)) #'ignore)))
        (dolist (p pending) (funcall (cdr p) (car p)))
        (expect got :to-equal '(1)))))
  (it "drops a reply that arrives after its buffer is killed"
    (let (then got)
      (with-temp-buffer
        (azdo-source-fetch (lambda (th _e) (setq then th) nil)
                           (lambda (v) (push v got)) #'ignore))
      (funcall then 1)
      (expect got :to-be nil)))
  (it "memoizes completion data, which comes from REST"
    (azdo-test--start)
    (unwind-protect
        (progn
          (expect (azdo-context--projects "contoso") :to-equal '("Payments" "Plat form"))
          (expect (azdo-context--projects "contoso") :to-equal '("Payments" "Plat form"))
          (expect (azdo-test--paths) :to-equal '("_apis/projects")))
      (azdo-test--stop))))

(describe "azdo-run (the M1 gate)"
  (before-each
    (setq azdo-test--az-calls nil
          azdo-context-selected azdo-test--ctx)
    (azdo-test--kill-buffers))
  (after-each (setq azdo-context-selected nil))
  (it "opens devops project list in the list view, with columns"
    (let ((azdo-core-az-function
           (azdo-test--az-serving '((("devops" "project" "list") . "devops-project-list.json"))))
          (buf nil))
      (azdo-run "az devops project list")
      (setq buf (get-buffer "azdo: az devops project list (contoso)"))
      (expect buf :to-be-truthy)
      (expect (car azdo-test--az-calls)
              :to-equal '("devops" "project" "list"
                          "--org" "https://dev.azure.com/contoso" "--detect" "false"
                          "--output" "json" "--only-show-errors"))
      (expect (azdo-test--table buf)
              :to-equal '(("id" "name" "state" "description" "lastUpdateTime" "revision") 2))
      (with-current-buffer buf
        (expect (buffer-string) :to-match "Payments")
        (expect (buffer-string) :to-match "Platform"))))
  (it "opens group list, outside Azure DevOps, with columns"
    (let ((azdo-core-az-function
           (azdo-test--az-serving '((("group" "list") . "group-list.json")))))
      (azdo-run "group list")
      (expect (car azdo-test--az-calls)
              :to-equal '("group" "list" "--output" "json" "--only-show-errors"))
      (expect (azdo-test--table (get-buffer "azdo: az group list (no context)"))
              :to-equal '(("id" "name" "location" "type") 2))))
  (it "adds the project to project-scoped Azure DevOps commands"
    (let ((azdo-core-az-function (azdo-test--fake-az (lambda (_) '(0 "[]" "")))))
      (azdo-run "pipelines list")
      (expect (member "--project" (car azdo-test--az-calls)) :to-be-truthy)
      (azdo-run "repos list --org https://dev.azure.com/other")
      (expect (car azdo-test--az-calls)
              :to-equal '("repos" "list" "--org" "https://dev.azure.com/other"
                          "--output" "json" "--only-show-errors"))))
  (it "opens an object in the detail view"
    (let ((azdo-core-az-function
           (azdo-test--az-serving '((("account" "show") . "account-show.json")))))
      (azdo-run "account show")
      (with-current-buffer "azdo: az account show Contoso Dev (no context)"
        (expect major-mode :to-be 'azdo-item-mode)
        (expect (buffer-string) :to-match "tenantId: 1111")
        (expect (buffer-string) :to-match "^\\* user$")
        (expect (buffer-string) :to-match "name: dev@contoso.example"))))
  (it "shows an empty result as an empty list"
    (let ((azdo-core-az-function (azdo-test--fake-az (lambda (_) '(0 "[]" "")))))
      (azdo-run "group list")
      (with-current-buffer "azdo: az group list (no context)"
        (expect (buffer-string) :to-equal "No objects.\n"))))
  (it "reports a failure without opening a view"
    (spy-on 'message)
    (let ((azdo-core-az-function (azdo-test--fake-az (lambda (_) '(2 "" "unrecognized arguments: --x")))))
      (azdo-run "group list --x")
      (expect (get-buffer "azdo: az group list --x (no context)") :to-be nil)
      (expect 'message :to-have-been-called-with "%s"
              "az group list failed: az rejected these arguments: unrecognized arguments: --x"))))

(describe "List view"
  :var (buf)
  (before-each
    (azdo-test--kill-buffers)
    (setq azdo-test--az-calls nil)
    (azdo-define-kind azdo-test-project
      :title "Projects"
      :list (lambda (ctx _arg then else)
              (azdo-az ctx '("devops" "project" "list") then else :org-only t))
      :url (lambda (ctx o) (format "https://dev.azure.com/%s/%s"
                                   (plist-get ctx :org) (alist-get 'name o)))
      :columns '(("Name" name 20) ("State" state 12))))
  (it "fetches through the kind and shows its declared columns"
    (let ((azdo-core-az-function
           (azdo-test--az-serving '((("devops" "project" "list") . "devops-project-list.json")))))
      (setq buf (azdo-list-open 'azdo-test-project azdo-test--ctx))
      (expect (buffer-name buf) :to-equal "azdo: Projects (contoso/Payments)")
      (expect (azdo-test--table buf) :to-equal '(("Name" "State") 2))))
  (it "filters rows, refreshes and acts on the row at point"
    (let ((azdo-core-az-function
           (azdo-test--az-serving '((("devops" "project" "list") . "devops-project-list.json")))))
      (setq buf (azdo-list-open 'azdo-test-project azdo-test--ctx))
      (with-current-buffer buf
        (azdo-list-filter "Platf")
        (expect (cadr (azdo-test--table buf)) :to-be 1)
        (azdo-list-filter "")
        (revert-buffer)
        (expect (length azdo-test--az-calls) :to-be 2)
        (goto-char (point-min))
        (goto-char (prop-match-beginning (text-property-search-forward 'vtable-object)))
        (expect (alist-get 'name (azdo-object-at-point)) :to-equal "Payments")
        (expect (key-binding (kbd "g")) :to-be 'revert-buffer)
        (azdo-copy-url)
        (expect (car kill-ring) :to-equal "https://dev.azure.com/contoso/Payments")
        (azdo-copy-id)
        (expect (car kill-ring) :to-equal "0f6c1a52-2b9e-4c1e-9a43-3c1d5a7e8b01")
        (azdo-list-open-object)
        (expect major-mode :to-be 'azdo-item-mode)
        (expect (buffer-string) :to-match "description: Payment services"))))
  (it "shows a failure with a retry hint"
    (let ((azdo-core-az-function (azdo-test--fake-az (lambda (_) '(1 "" "Please run 'az login'")))))
      (setq buf (azdo-list-open 'azdo-test-project azdo-test--ctx))
      (with-current-buffer buf
        (expect (buffer-string) :to-match "run `az login'")
        (expect (buffer-string) :to-match "Press g to retry")))))

(describe "Detail and JSON views"
  (before-each (azdo-test--kill-buffers))
  (it "renders HTML fields and shows the raw JSON"
    (let* ((kind '(:title "Work items" :list ignore))
           (obj '((id . 5) (title . "Fix it")
                  (description . "<p>Hello <b>world</b></p>")
                  (fields (a . 1)))))
      (with-current-buffer (azdo-item-open kind azdo-test--ctx obj)
        (expect (buffer-string) :to-match "Hello[ \n]+world")
        (expect (buffer-string) :not :to-match "<b>")
        (expect (buffer-string) :to-match "^\\* fields$")
        (with-current-buffer (azdo-show-json)
          (expect major-mode :to-be 'js-json-mode)
          (expect (json-parse-string (buffer-string) :object-type 'alist)
                  :to-equal '((id . 5) (title . "Fix it")
                              (description . "<p>Hello <b>world</b></p>")
                              (fields (a . 1))))))))
  (it "fetches the full object when the kind has :show"
    (let* ((kind (list :title "Things" :list #'ignore
                       :show (lambda (_ctx o then _else)
                               (funcall then (append o '((extra . "more")))) nil))))
      (with-current-buffer (azdo-item-open kind nil '((id . 1)))
        (expect (buffer-string) :to-match "extra: more")))))

(describe "azdo-doctor"
  (it "checks az, sign-in, the extension, the context and REST"
    (let* ((azdo-context-selected azdo-test--ctx)
           (azdo-core-az-function
            (azdo-test--fake-az
             (lambda (args)
               (pcase (car args)
                 ("version" '(0 "{\"azure-cli\": \"2.68.0\", \"extensions\": {\"azure-devops\": \"1.0.2\"}}" ""))
                 ("account" (list 0 (azdo-test--fixture "account-show.json") ""))))))
           (azdo-core-auth-function (lambda (_o cb _e) (funcall cb "Bearer T")))
           (azdo-core-request-function
            (lambda (_m _u _h _b then _e) (funcall then '(200 . "{\"value\": []}")))))
      (with-current-buffer (azdo-doctor)
        (let ((text (buffer-string)))
          (expect text :to-match "\\[ok\\]   Azure CLI: 2.68.0")
          (expect text :to-match "\\[ok\\]   azure-devops extension: 1.0.2")
          (expect text :to-match "signed in as dev@contoso.example")
          (expect text :to-match "Context: contoso/Payments")
          (expect text :to-match "\\[ok\\]   REST: reached contoso")
          (expect text :not :to-match "\\[fail\\]"))))))

;;; azdo-test.el ends here
