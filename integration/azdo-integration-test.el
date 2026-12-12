;;; azdo-integration-test.el --- azdo, azdo-core and code-review together -*- lexical-binding: t; -*-
;;; Commentary:
;; Loads the real code-review next to azdo and checks that a pull
;; request goes from azdo's list to a review buffer, and that the two
;; packages share azdo-core without changing it for each other.  HTTP
;; is the fake organization of azdo-test-util.el, completed with
;; code-review's own fixtures; the diff comes from a real git clone.
;;
;; The specs run in order: the first ones need code-review not loaded.
;;; Code:

(require 'azdo-test-util)

(defconst azdo-integration--code-review
  (file-name-as-directory (or (getenv "CODE_REVIEW_DIR") (error "Set CODE_REVIEW_DIR")))
  "The code-review checkout under test.")

;; what a package manager does with code-review's autoload cookie
(autoload 'code-review-azdo-start "code-review-azdo" nil t)

(defvar code-review-log-file)
(defvar code-review-azdo-repository-directories)
(declare-function code-review-azdo--deferred "ext:code-review-azdo")
(declare-function code-review-utils--log "ext:code-review-utils")

(defvar azdo-integration--clone nil "The local clone of the repository.")
(defvar azdo-integration--commits nil "Its commits, (BASE . HEAD).")

(defun azdo-integration--git (&rest args)
  "Run git ARGS in the clone and return its output."
  (let ((default-directory azdo-integration--clone))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil
                            "-c" "user.name=T" "-c" "user.email=t@example.com"
                            "-c" "commit.gpgsign=false" args))
        (error "Git %s: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defun azdo-integration--make-clone ()
  "Create the clone, with a main and a feature/card commit."
  (setq azdo-integration--clone
        (file-name-as-directory (make-temp-file "azdo-clone" t)))
  (azdo-integration--git "init" "-q" "-b" "main")
  (azdo-integration--git "remote" "add" "origin"
                         "https://contoso@dev.azure.com/contoso/Payments/_git/pay%20api")
  (let ((file (expand-file-name "card.txt" azdo-integration--clone)))
    (write-region "cash\n" nil file nil 'silent)
    (azdo-integration--git "add" ".")
    (azdo-integration--git "commit" "-q" "-m" "Start")
    (let ((base (azdo-integration--git "rev-parse" "HEAD")))
      (write-region "cash\ncard payments\n" nil file nil 'silent)
      (azdo-integration--git "commit" "-q" "-am" "Add card payments")
      (setq azdo-integration--commits
            (cons base (azdo-integration--git "rev-parse" "HEAD"))))))

(defun azdo-integration--pr ()
  "The pull request of azdo's list, as a single GET answers it."
  (let ((pr (car (alist-get 'value (azdo-core-parse-json
                                    (azdo-test--fixture "rest/pullrequests.json"))))))
    (cons 200 (json-encode
               `((lastMergeSourceCommit (commitId . ,(cdr azdo-integration--commits)))
                 (lastMergeTargetCommit (commitId . ,(car azdo-integration--commits)))
                 ,@pr)))))

(defun azdo-integration--routes ()
  "Routes that code-review needs beyond azdo's."
  (let ((pr "Payments/_apis/git/repositories/pay api/pullRequests/42")
        (empty '(200 . "{\"count\":0,\"value\":[]}")))
    `(("GET" ,pr ,(azdo-integration--pr))
      ("GET" ,(concat pr "/threads") ,empty)
      ("GET" ,(concat pr "/iterations") ,empty)
      ("GET" ,(concat pr "/commits") ,empty)
      ("GET" ,(concat pr "/statuses") ,empty)
      ("GET" "Payments/_apis/policy/evaluations" ,empty)
      ("GET" "Payments/_apis/git/policy/configurations" ,empty)
      ("GET" "_apis/connectionData"
       (200 . "{\"authenticatedUser\":{\"id\":\"u-me\",\"providerDisplayName\":\"Me\"}}")))))

(defun azdo-integration--wait (pred)
  "Process events until PRED is non-nil or 10 seconds pass."
  (let ((end (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (funcall pred)))

(defun azdo-integration--log ()
  "Contents of code-review's log."
  (if (file-exists-p code-review-log-file)
      (with-temp-buffer (insert-file-contents code-review-log-file) (buffer-string))
    ""))

(describe "azdo, azdo-core and code-review"
  (before-all (azdo-integration--make-clone))
  (after-all (delete-directory azdo-integration--clone t))
  (before-each
    (azdo-test--start)
    (setq azdo-test--overrides (azdo-integration--routes))
    (when (get-buffer azdo-log-buffer) (kill-buffer azdo-log-buffer)))
  (after-each (azdo-test--stop))

  (it "does not load code-review to list anything"
    (dolist (kind '(work-item iteration pipeline run repo pull-request project team))
      (azdo-list-open kind azdo-test--ctx))
    (expect (featurep 'code-review) :to-be nil)
    (expect (featurep 'code-review-azdo) :to-be nil)
    (expect azdo-core-log-function :to-be nil))

  (it "takes a pull request from azdo's list to its review buffer"
    (setq code-review-azdo-repository-directories
          `(("contoso/Payments/pay api" . ,azdo-integration--clone)))
    (with-current-buffer (azdo-repos-pull-requests)
      (azdo-test--goto-row "Add card")
      (call-interactively #'azdo-list-open-object))
    (expect (featurep 'code-review) :to-be t)
    (let ((review (lambda ()
                    (seq-find (lambda (b)
                                (with-current-buffer b
                                  (and (derived-mode-p 'code-review-mode)
                                       (string-match-p "card payments$" (buffer-string)))))
                              (buffer-list)))))
      (expect (azdo-integration--wait review) :to-be-truthy)
      (with-current-buffer (funcall review)
        (expect (buffer-name) :to-match "pay api#42")
        (expect (buffer-string) :to-match "Add card payments")
        (expect (buffer-string) :to-match "card\\.txt"))))

  (it "keeps azdo's failures in azdo's log, and code-review's in its own"
    (expect azdo-core-log-function :to-be 'code-review-utils--log)
    (let ((before (azdo-integration--log)) done)
      (azdo-rest azdo-test--ctx "azdo/missing" #'ignore #'ignore)
      (azdo-rest-paged azdo-test--ctx "azdo/paged" #'ignore #'ignore)
      (expect (azdo-integration--log) :to-equal before)
      (with-current-buffer azdo-log-buffer
        (expect (buffer-string) :to-match "azdo/missing")
        (expect (buffer-string) :to-match "azdo/paged")
        (expect (buffer-string) :not :to-match "SECRET"))
      (deferred:error (code-review-azdo--deferred "GET" "contoso" "_apis/review/missing")
        (lambda (_) (setq done t)))
      (expect (azdo-integration--wait (lambda () done)) :to-be t)
      (expect (azdo-integration--log) :to-match "review/missing")
      (with-current-buffer azdo-log-buffer
        (expect (buffer-string) :not :to-match "review/missing"))))

  (it "leaves azdo-core's settings, which code-review reads, alone"
    (let ((settings (lambda ()
                      (list azdo-core-max-pages azdo-core-api-version azdo-core-host
                            azdo-core-sync-timeout azdo-core-auth-method
                            azdo-core-log-function))))
      (let ((before (funcall settings)))
        (dolist (row '(work-item run pull-request project variable-group))
          (azdo-list-open row azdo-test--ctx))
        (expect (funcall settings) :to-equal before))))

  (it "shares one token, and one az process, between both"
    (let ((asked 0) answers finish)
      (setq azdo-core-auth-function #'azdo-core--auth-header)
      (azdo-core-clear-token)
      (unwind-protect
          (cl-letf (((symbol-function 'azdo-core-process)
                     (lambda (_program _args callback &rest _)
                       (cl-incf asked)
                       (setq finish callback))))
            (azdo-rest azdo-test--ctx "projects" (lambda (_) (push 'azdo answers))
                       #'ignore :org-only t)
            (deferred:nextc (code-review-azdo--deferred "GET" "contoso" "_apis/projects")
              (lambda (_) (push 'code-review answers)))
            (expect answers :to-be nil)
            (funcall finish (format "{\"accessToken\":\"T\",\"expires_on\":%d}"
                                    (+ 3600 (truncate (float-time)))))
            (expect (azdo-integration--wait (lambda () (= 2 (length answers)))) :to-be t)
            (expect answers :to-have-same-items-as '(azdo code-review))
            (expect asked :to-be 1))
        (azdo-core-clear-token))))

  (it "lets code-review's own entry point open the URLs azdo copies"
    (spy-on 'code-review-azdo-start)
    (with-current-buffer (azdo-repos-pull-requests)
      (azdo-test--goto-row "Add card")
      (azdo-copy-url))
    (code-review-start (car kill-ring))
    (expect 'code-review-azdo-start :to-have-been-called-with (car kill-ring)))

  (it "still opens in a browser when told to"
    (let (browsed)
      (let ((azdo-open-pr-function #'browse-url)
            (browse-url-browser-function (lambda (u &rest _) (push u browsed))))
        (with-current-buffer (azdo-repos-pull-requests)
          (azdo-test--goto-row "Add card")
          (azdo-list-open-object)))
      (expect (length browsed) :to-be 1))))

;;; azdo-integration-test.el ends here
