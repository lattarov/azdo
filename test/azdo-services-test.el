;;; azdo-services-test.el --- Tests for azdo's kinds -*- lexical-binding: t; -*-
;;; Commentary:
;; Boards, Pipelines, Repos and Project against the fake organization
;; of azdo-test-util.el.
;;; Code:

(require 'azdo-test-util)

(defconst azdo-test--web "https://dev.azure.com/contoso/"
  "Start of every web URL.")

(defconst azdo-test--run '(:label "api-ci 20261212.3" :run 345)
  "ARG of the kinds listing parts of a run.")

(defconst azdo-test--repo '(:label "pay api" :repo "c3b1f0aa-1d52-4d0e-8a77-6f2b9e5c4d10")
  "ARG of the kinds listing parts of a repository.")

(defconst azdo-test--gate
  `((work-item nil 2 "#101\\|Refund" "Reason: Approved" "Payments/_workitems/edit/101")
    (iteration nil 1 "Sprint 12" "Work items" "Payments/_sprints")
    (pipeline nil 1 "api-ci" "azure-pipelines.yml" "Payments/_build?definitionId=12")
    (run nil 2 "20261212.3" "Requested for: Ana Silva" "Payments/_build/results?buildId=345")
    (run-step ,azdo-test--run 6 "Run tests" "2 tests failed"
              "Payments/_build/results?buildId=345&view=logs&j=j1&t=t2")
    (run-artifact ,azdo-test--run 1 "drop" "PipelineArtifact"
                  "https://artprodcus3.artifacts.visualstudio.com/x/content?format=zip")
    (variable-group nil 1 "payments-prod" "API_URL: https://api.contoso.example"
                    "Payments/_library?itemType=VariableGroups&view=VariableGroupView&variableGroupId=3")
    (repo nil 1 "pay api" "\\[Branches\\]" "Payments/_git/pay%20api")
    (branch ,azdo-test--repo 2 "feature/card" "1a2b3c4d5e6f708192a3b4c5d6e7f80910111213"
            "Payments/_git/pay%20api?version=GBfeature%2Fcard")
    (pull-request nil 1 "Add card" :hand-off "Payments/_git/pay%20api/pullrequest/42")
    (project nil 2 "Plat form" :context "Plat%20form")
    (team nil 1 "Payments Team" "\\[Members\\]"
          "Payments/_settings/teams?teamId=5a1d0c3e-7f42-4b8a-9c11-2e6f8d4b7a90")
    (team-member (:label "Payments Team" :team "5a1d0c3e-7f42-4b8a-9c11-2e6f8d4b7a90") 2
                 "ben@contoso.example" "displayName: Ben Okafor"
                 "Payments/_settings/teams?teamId=5a1d0c3e-7f42-4b8a-9c11-2e6f8d4b7a90")
    (service-connection nil 1 "azure-prod" "scheme: ServicePrincipal"
                        "Payments/_settings/adminservices?resourceId=5f4e3d2c-1b0a-4998-8776-655443322110"))
  "The gate of M2 and M3, one row per kind: KIND ARG ROWS ROW OPENED URL.
OPENED is a regexp found after RET on ROW, or a keyword for the kinds
that RET does not show in a buffer.")

(describe "The gate: every v1 kind lists, opens and browses"
  (before-each (azdo-test--start))
  (after-each (azdo-test--stop))
  (it "covers every kind azdo registers"
    (expect (seq-difference
             (seq-remove (lambda (k) (string-prefix-p "azdo-test-" (symbol-name k)))
                         (azdo-kind-names))
             (mapcar #'car azdo-test--gate))
            :to-be nil))
  (pcase-dolist (`(,kind ,arg ,rows ,row ,opened ,url) azdo-test--gate)
    (it (format "%s" kind)
      (let* (browsed handed
             (browse-url-browser-function (lambda (u &rest _) (push u browsed)))
             (azdo-open-pr-function (lambda (u) (push u handed)))
             (full (if (string-prefix-p "https:" url) url (concat azdo-test--web url))))
        (spy-on 'message)
        (with-current-buffer (azdo-list-open kind azdo-test--ctx arg)
          (expect azdo-list--state :to-be 'ok)
          (expect (cadr (azdo-test--table (current-buffer))) :to-be rows)
          (goto-char (point-min))
          (re-search-forward row)
          (azdo-browse)
          (expect browsed :to-equal (list full))
          (azdo-list-open-object))
        (pcase opened
          (:hand-off (expect handed :to-equal (list full)))
          (:context (expect (azdo-context-string azdo-context-selected)
                            :to-equal "contoso/Plat form"))
          (_ (expect (with-current-buffer (window-buffer) (buffer-string))
                     :to-match opened)))))))

(describe "Work items"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "lists yours with WIQL, in the order of the query, without deleted ones"
    (with-current-buffer (azdo-boards--list-buffer)
      (expect (mapcar (lambda (o) (alist-get 'id o)) azdo-list--objects) :to-equal '(102 101))
      (expect (buffer-string) :to-match "Refund fails for <List<String>> carts"))
    (pcase-let ((`(,items ,wiql) azdo-test--requests))
      (expect (alist-get 'query (nth 3 wiql)) :to-match "@Me")
      (expect (assoc "$top" (nth 2 wiql)) :to-equal '("$top" . "200"))
      (expect (assoc "ids" (nth 2 items)) :to-equal '("ids" . "102,101"))
      (expect (assoc "errorPolicy" (nth 2 items)) :to-equal '("errorPolicy" . "omit"))))
  (it "asks for no item when the query finds none"
    (setq azdo-test--overrides
          '(("POST" "Payments/_apis/wit/wiql" (200 . "{\"workItems\":[]}"))))
    (with-current-buffer (azdo-boards--list-buffer)
      (expect (buffer-string) :to-equal "No objects.\n"))
    (expect (length azdo-test--requests) :to-be 1))
  (it "fetches more than 200 items in batches"
    (let (got)
      (azdo-boards--items azdo-test--ctx (number-sequence 1 450)
                          (lambda (items) (setq got (mapcar (lambda (o) (alist-get 'id o)) items)))
                          #'ignore)
      (expect (mapcar (lambda (r) (length (split-string (cdr (assoc "ids" (nth 2 r))) ",")))
                      (reverse azdo-test--requests))
              :to-equal '(200 200 50))
      (expect got :to-equal '(101 102))))
  (it "lists the current iteration of the context's team"
    (setq azdo-context-selected '(:org "contoso" :project "Payments" :team "Pay/Team")
          azdo-test--overrides
          `(("GET" "Payments/Pay/Team/_apis/work/teamsettings/iterations" "iterations")
            ("GET" ,(concat "Payments/Pay/Team/_apis/work/teamsettings/iterations/"
                            "a589a806-bf11-4d4f-a031-c19813331553/workitems")
             "iteration-workitems")))
    (with-current-buffer (azdo-boards-current-iteration)
      (expect (length azdo-list--objects) :to-be 2))
    (expect (assoc "$timeframe" (nth 2 (car (last azdo-test--requests))))
            :to-equal '("$timeframe" . "current")))
  (it "says when there is no current iteration"
    (setq azdo-test--overrides
          '(("GET" "Payments/_apis/work/teamsettings/iterations" (200 . "{\"value\":[]}"))))
    (with-current-buffer (azdo-boards-current-iteration)
      (expect (buffer-string) :to-match "no current iteration")))
  (it "renders rich text and links to related items, not to other links"
    (with-current-buffer (azdo-item-open 'work-item azdo-test--ctx '((id . 101)))
      (expect (buffer-string) :to-match "^#101 Refund fails for <List<String>> carts")
      (expect (buffer-string) :to-match "^\\* Description\n+Steps")
      (expect (buffer-string) :not :to-match "<div>")
      (expect (buffer-string) :not :to-match "Acceptance criteria")
      (expect (azdo-boards--linked-ids azdo-item--object) :to-equal '(90))
      (goto-char (point-min))
      (search-forward "[Linked work items]")
      (push-button (match-beginning 0))
      (expect (buffer-name (window-buffer))
              :to-equal "azdo: Work items: linked to #101 (contoso/Payments)")))
  (it "changes the state with a JSON patch that tests the revision"
    (with-current-buffer (azdo-boards--list-buffer)
      (azdo-test--goto-row "Refund")
      (spy-on 'completing-read :and-call-fake
              (lambda (_p states &rest _)
                (expect states :to-equal '("New" "Resolved" "Closed"))
                "Resolved"))
      (setq azdo-test--requests nil)
      (call-interactively #'azdo-boards-set-state))
    (let ((patch (assoc "PATCH" azdo-test--requests)))
      (expect (nth 1 patch) :to-equal "_apis/wit/workitems/101")
      (expect (nth 4 patch) :to-equal "application/json-patch+json")
      (expect (nth 3 patch)
              :to-equal '(((op . "test") (path . "/rev") (value . 7))
                          ((op . "add") (path . "/fields/System.State") (value . "Resolved")))))
    ;; and the list is fetched again
    (expect (azdo-test--paths "POST") :to-equal '("Payments/_apis/wit/wiql")))
  (it "assigns to a member of the default team, or to nobody"
    (with-current-buffer (azdo-boards--list-buffer)
      (azdo-test--goto-row "Refund")
      (spy-on 'completing-read :and-call-fake
              (lambda (_p people &rest _)
                (expect people :to-equal '("ana@contoso.example" "ben@contoso.example"))
                ""))
      (call-interactively #'azdo-boards-assign))
    (expect (cadr (nth 3 (assoc "PATCH" azdo-test--requests)))
            :to-equal '((op . "add") (path . "/fields/System.AssignedTo") (value . ""))))
  (it "reports a refused change and fetches nothing again"
    (setq azdo-test--overrides
          '(("PATCH" "_apis/wit/workitems/101" (412 . "{\"message\":\"rev is 8\"}"))))
    (with-current-buffer (azdo-boards--list-buffer)
      (azdo-test--goto-row "Refund")
      (setq azdo-test--requests nil)
      (azdo-boards-set-state (azdo-object-at-point) "Closed"))
    (expect (length azdo-test--requests) :to-be 1)
    (expect (apply #'format (spy-calls-args-for 'message (1- (spy-calls-count 'message))))
            :to-match "#101 was not changed: HTTP 412 .*rev is 8"))
  (it "refuses to change the state of something else"
    (with-current-buffer (azdo-list-open 'repo azdo-test--ctx)
      (azdo-test--goto-row "pay api")
      (expect (call-interactively #'azdo-boards-set-state) :to-throw 'user-error)))
  (it "names a filtered list after its filters, not its WIQL"
    (expect (buffer-name (azdo-boards-query-run '("--type=Bug" "--assigned-to=@me")))
            :to-equal "azdo: Work items: type=Bug, assigned-to=@me (contoso/Payments)")
    (expect (buffer-name (azdo-boards-query-run nil))
            :to-equal "azdo: Work items: all (contoso/Payments)")
    (expect (buffer-name (azdo-boards-wiql "SELECT [System.Id]\n FROM WorkItems"))
            :to-equal "azdo: Work items: SELECT [System.Id] FROM WorkItems (contoso/Payments)"))
  (it "builds WIQL from the filters, quoting them"
    (expect (azdo-boards--filter-wiql '("--type=Bug" "--assigned-to=@ME" "--title=it's"))
            :to-equal
            (concat "SELECT [System.Id] FROM WorkItems WHERE [System.TeamProject] = @project"
                    " AND [System.WorkItemType] = 'Bug' AND [System.AssignedTo] = @Me"
                    " AND [System.Title] CONTAINS 'it''s' ORDER BY [System.ChangedDate] DESC"))))

(defun azdo-boards--list-buffer ()
  "List your work items as the menu does."
  (azdo-boards-mine))

(describe "Pipelines"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "lists the newest runs of one pipeline and says when there may be more"
    (let ((azdo-pipelines-run-limit 2))
      (with-current-buffer (azdo-list-open 'pipeline azdo-test--ctx)
        (azdo-test--goto-row "api-ci")
        (with-current-buffer (call-interactively #'azdo-pipelines-runs-of)
          (expect (buffer-name) :to-equal "azdo: Pipeline runs: api-ci #12 (contoso/Payments)")
          (expect (azdo-list--header) :to-match "(2, there may be more)")
          (expect (buffer-string) :to-match "main"))))
    (expect (nth 2 (car azdo-test--requests))
            :to-have-same-items-as '(("definitions" . "12") ("queryOrder" . "queueTimeDescending")
                                     ("$top" . "2") ("api-version" . "7.1"))))
  (it "queues a run on a branch with parameters, and follows it"
    (azdo-pipelines-run-now azdo-test--ctx '((id . 12) (name . "api-ci"))
                            '("--branch=feature/x" "--parameters=env=dev note='two words'"))
    (let ((post (assoc "POST" azdo-test--requests)))
      (expect (nth 1 post) :to-equal "Payments/_apis/pipelines/12/runs")
      (expect (nth 3 post)
              :to-equal '((resources (repositories (self (refName . "refs/heads/feature/x"))))
                          (templateParameters (env . "dev") (note . "two words")))))
    (expect (buffer-name (window-buffer))
            :to-equal "azdo: Steps: api-ci 20261212.3 (contoso/Payments)"))
  (it "sends an empty object when a run has no options"
    (let (sent)
      (setq azdo-core-request-function (lambda (_m _u _h body &rest _) (setq sent body)))
      (azdo-pipelines-queue azdo-test--ctx '((id . 12)) nil nil #'ignore #'ignore)
      (expect sent :to-equal "{}")))
  (it "rejects a parameter without a value before sending anything"
    (expect (azdo-pipelines-run-now azdo-test--ctx '((id . 12)) '("--parameters=env"))
            :to-throw 'user-error)
    (expect azdo-test--requests :to-be nil))
  (it "opens the run transient on the pipeline at point"
    (with-current-buffer (azdo-list-open 'pipeline azdo-test--ctx)
      (azdo-test--goto-row "api-ci")
      (spy-on 'transient-setup)
      (call-interactively #'azdo-pipelines-run)
      (let ((scope (plist-get (nthcdr 3 (spy-calls-args-for 'transient-setup 0)) :scope)))
        (expect (car scope) :to-equal azdo-test--ctx)
        (expect (alist-get 'id (cadr scope)) :to-be 12))))
  (it "cancels a live run only when confirmed"
    (with-current-buffer (azdo-list-open 'run azdo-test--ctx)
      (azdo-test--goto-row "20261212.3")
      (spy-on 'y-or-n-p :and-return-value nil)
      (call-interactively #'azdo-pipelines-cancel)
      (expect (azdo-test--paths "PATCH") :to-be nil)
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'azdo-pipelines-cancel)
      (expect (nth 3 (assoc "PATCH" azdo-test--requests)) :to-equal '((status . "cancelling")))
      (azdo-test--goto-row "20261212.2")
      (expect (call-interactively #'azdo-pipelines-cancel) :to-throw 'user-error)))
  (it "shows the timeline as a tree under the run, without phases"
    (with-current-buffer (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)
      (expect (mapcar (lambda (o) (cons (azdo-kind-tagged o 'depth) (alist-get 'name o)))
                      azdo-list--objects)
              :to-equal '((0 . "api-ci 20261212.3") (1 . "Build") (2 . "Linux")
                          (3 . "Checkout") (3 . "Run tests") (1 . "Deploy")))
      (expect (buffer-string) :to-match "2E 1W")
      (expect (buffer-string) :to-match "2:30")))
  (it "copes with a queued run that has no timeline yet"
    (setq azdo-test--overrides '(("GET" "Payments/_apis/build/builds/345/timeline" (200 . ""))))
    (with-current-buffer (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)
      (expect (length azdo-list--objects) :to-be 1)))
  (it "follows a live run while visible, and stops when it completes"
    (let ((azdo-follow-interval 0.05)
          (builds (lambda () (seq-count (lambda (p) (string-suffix-p "/345" p))
                                        (azdo-test--paths)))))
      (setq azdo-test--overrides
            '(("GET" "Payments/_apis/build/builds/345" "build-live")
              ("GET" "Payments/_apis/build/builds/345/timeline" "timeline-live")))
      (let ((buf (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)))
        (expect (with-current-buffer buf (azdo-list--header)) :to-match "following")
        (expect (with-timeout (5) (while (< (funcall builds) 3) (sleep-for 0.02)) t) :to-be t)
        ;; hidden: no request
        (switch-to-buffer "*scratch*")
        (sleep-for 0.1)
        (let ((n (funcall builds)))
          (sleep-for 0.3)
          (expect (funcall builds) :to-be n)
          ;; back, and the run is over
          (setq azdo-test--overrides nil)
          (switch-to-buffer buf)
          (sleep-for 0.3)
          (expect (funcall builds) :to-be (1+ n)))
        (with-current-buffer buf
          (expect azdo-list--timer :to-be nil)
          (expect (buffer-string) :to-match "failed")
          (expect (azdo-list--header) :not :to-match "following")))))
  (it "keeps point on its step across refreshes"
    (with-current-buffer (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)
      (azdo-test--goto-row "Run tests")
      (revert-buffer)
      (expect (alist-get 'name (vtable-current-object)) :to-equal "Run tests")))
  (it "stops following when the buffer is killed"
    (setq azdo-test--overrides '(("GET" "Payments/_apis/build/builds/345" "build-live")))
    (let* ((buf (azdo-list-open 'run-step azdo-test--ctx azdo-test--run))
           (timer (buffer-local-value 'azdo-list--timer buf)))
      (expect (memq timer timer-list) :to-be-truthy)
      (kill-buffer buf)
      (expect (memq timer timer-list) :to-be nil)))
  (it "shows the logs of every job of a run"
    (with-current-buffer (azdo-list-open 'run azdo-test--ctx)
      (azdo-test--goto-row "20261212.3")
      (with-current-buffer (call-interactively #'azdo-pipelines-logs)
        (expect (buffer-string) :to-match "\\`===== Linux =====\n.*Job on ubuntu")
        (expect (buffer-string) :to-match "100% done"))))
  (it "says when a step has no log"
    (with-current-buffer (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)
      (azdo-test--goto-row "Deploy")
      (expect (azdo-list-open-object) :to-throw 'user-error)))
  (it "shows a log's failure with a retry hint"
    (setq azdo-test--overrides
          '(("GET" "Payments/_apis/build/builds/345/logs/6" (500 . "{\"message\":\"boom\"}"))))
    (with-current-buffer (azdo-list-open 'run-step azdo-test--ctx azdo-test--run)
      (azdo-test--goto-row "Run tests")
      (azdo-list-open-object))
    (with-current-buffer (window-buffer)
      (expect (buffer-string) :to-match "boom")
      (expect (buffer-string) :to-match "Press g to retry")))
  (it "never shows a secret variable as empty"
    (with-current-buffer (azdo-item-open 'variable-group azdo-test--ctx '((id . 3)))
      (expect (buffer-string) :to-match "API_KEY: (secret)"))))

(describe "Repos"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "goes from a repository to its branches and pull requests"
    (with-current-buffer (azdo-list-open 'repo azdo-test--ctx)
      (azdo-test--goto-row "pay api")
      (with-current-buffer (call-interactively #'azdo-repos-branches)
        (expect (nth 2 (car azdo-test--requests)) :to-equal '(("filter" . "heads/")
                                                              ("api-version" . "7.1")))
        (azdo-test--goto-row "feature/card")
        (call-interactively #'azdo-repos-copy-branch)
        (expect (car kill-ring) :to-equal "feature/card"))
      (with-current-buffer (call-interactively #'azdo-repos-pull-requests-of)
        (expect (cadr (azdo-test--table (current-buffer))) :to-be 1))
      (call-interactively #'azdo-repos-copy-clone-url)
      (expect (car kill-ring)
              :to-equal "https://contoso@dev.azure.com/contoso/Payments/_git/pay%20api")))
  (it "hides azdo's own tags from the JSON of a branch"
    (with-current-buffer (azdo-list-open 'branch azdo-test--ctx azdo-test--repo)
      (azdo-test--goto-row "main")
      (with-current-buffer (azdo-show-json)
        (expect (buffer-string) :to-match "refs/heads/main")
        (expect (buffer-string) :not :to-match "azdo--tags"))))
  (it "shows a pull request's details, votes and work items"
    (with-current-buffer (azdo-repos-pull-requests)
      (azdo-test--goto-row "[draft] Add card")
      (azdo-show-details))
    (with-current-buffer (window-buffer)
      (expect (buffer-string) :to-match "From: feature/card")
      (expect (buffer-string) :to-match "Ben Okafor: approved\n")
      (expect (buffer-string) :to-match "Ana Silva: waiting for the author")
      (goto-char (point-min))
      (search-forward "[Work items]")
      (push-button (match-beginning 0)))
    (with-current-buffer (window-buffer)
      (expect (buffer-name) :to-equal "azdo: Work items: of !42 (contoso/Payments)")
      (expect (mapcar (lambda (o) (alist-get 'id o)) azdo-list--objects) :to-equal '(101))))
  (it "opens a pull request in the browser without code-review"
    (expect (fboundp 'code-review-azdo-start) :to-be nil)
    (let (browsed)
      (let ((browse-url-browser-function (lambda (u &rest _) (push u browsed))))
        (azdo-open-pr "https://dev.azure.com/o/p/_git/r/pullrequest/1"))
      (expect browsed :to-equal '("https://dev.azure.com/o/p/_git/r/pullrequest/1"))))
  (it "opens it in code-review when that is installed"
    (let (opened)
      (cl-letf (((symbol-function 'code-review-azdo-start) (lambda (u) (push u opened)))
                ((symbol-function 'browse-url) (lambda (&rest _) (error "Browsed"))))
        (with-current-buffer (azdo-repos-pull-requests)
          (azdo-test--goto-row "Add card")
          (azdo-list-open-object)))
      (expect (azdo-core-parse-url (car opened))
              :to-equal '(:org "contoso" :project "Payments" :repo "pay api" :id 42))))
  (it "leaves out the work items button when Boards is not loaded"
    (let ((azdo-kind--registry (copy-hash-table azdo-kind--registry)))
      (remhash 'work-item azdo-kind--registry)
      (with-current-buffer (azdo-repos-pull-requests)
        (azdo-test--goto-row "Add card")
        (with-current-buffer (azdo-item-open 'pull-request azdo-test--ctx (azdo-object-at-point))
          (expect (buffer-string) :not :to-match "\\[Work items\\]"))))))

(describe "Project"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "switches the context, which the next list then uses"
    (setq azdo-test--overrides '(("GET" "Plat form/_apis/git/repositories" "repositories")))
    (with-current-buffer (azdo-project-list)
      (expect (buffer-name) :to-equal "azdo: Projects (contoso)")
      (azdo-test--goto-row "Plat form")
      (azdo-list-open-object)
      (expect (azdo-context-string azdo-context) :to-equal "contoso/Plat form")
      (expect (buffer-name (azdo-repos-list)) :to-equal "azdo: Repositories (contoso/Plat form)")))
  (it "makes a team the one whose iterations are listed"
    (setq azdo-test--overrides
          '(("GET" "Payments/Payments Team/_apis/work/teamsettings/iterations" "iterations")))
    (with-current-buffer (azdo-project-teams)
      (azdo-test--goto-row "Payments Team")
      (call-interactively #'azdo-project-use-team)
      (with-current-buffer (azdo-boards-iterations)
        (azdo-test--goto-row "Sprint 12")
        (expect (azdo-kind-url azdo-buffer-kind azdo-context (azdo-object-at-point))
                :to-equal (concat azdo-test--web "Payments/_sprints/taskboard/"
                                  "Payments%20Team/Payments/Sprint%2012")))))
  (it "asks for a project when the context has none"
    (setq azdo-context-selected '(:org "contoso"))
    (spy-on 'completing-read :and-return-value "Payments")
    (expect (buffer-name (azdo-project-teams)) :to-equal "azdo: Teams (contoso/Payments)")
    (expect (plist-get azdo-context-selected :project) :to-equal "Payments")))

(describe "Switching the context of a view"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "opens the same list for the new context, under its own name"
    (setq azdo-test--overrides '(("GET" "Other/_apis/git/repositories" "repositories")))
    (with-current-buffer (azdo-repos-list)
      (azdo-context-switch '(:org "contoso" :project "Other")))
    (expect (buffer-name (window-buffer)) :to-equal "azdo: Repositories (contoso/Other)")
    (expect (get-buffer "azdo: Repositories (contoso/Payments)") :to-be-truthy))
  (it "refuses in a view that belongs to its context"
    (with-current-buffer (azdo-list-open 'branch azdo-test--ctx azdo-test--repo)
      (expect (call-interactively #'azdo-context-switch) :to-throw 'user-error))))

(describe "The menu"
  (before-each (azdo-test--start) (spy-on 'message))
  (after-each (azdo-test--stop))
  (it "lists through each of its commands"
    (dolist (c '(azdo-boards-mine azdo-boards-current-iteration azdo-boards-iterations
                 azdo-pipelines-list azdo-pipelines-runs azdo-pipelines-variable-groups
                 azdo-repos-list azdo-repos-pull-requests
                 azdo-project-list azdo-project-teams azdo-project-service-connections))
      (expect (commandp c) :to-be t)
      (expect (buffer-local-value 'azdo-list--state (call-interactively c)) :to-be 'ok)))
  (it "opens as a transient"
    (expect (get 'azdo 'transient--prefix) :to-be-truthy)
    (expect (azdo--menu-context) :to-equal "Context: contoso/Payments")))

(describe "Modularity"
  (it "keeps services apart from views, from each other and from code-review"
    (let ((dir (file-name-directory (locate-library "azdo"))))
      (dolist (service '("boards" "pipelines" "repos" "project"))
        (with-temp-buffer
          (insert-file-contents (expand-file-name (format "azdo-%s.el" service) dir))
          (let (required)
            (while (re-search-forward "^(require '\\([a-z0-9-]+\\))" nil t)
              (push (match-string 1) required))
            (expect (seq-filter (lambda (r) (string-match-p "\\`\\(azdo\\|code-review\\)" r))
                                required)
                    :to-have-same-items-as '("azdo-kind" "azdo-source"))))))
    (expect (featurep 'code-review) :to-be nil)))

;;; azdo-services-test.el ends here
