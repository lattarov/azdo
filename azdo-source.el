;;; azdo-source.el --- Fetching for azdo -*- lexical-binding: t; -*-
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
;; Every fetch of azdo goes through this file: `azdo-az' and `azdo-rest'
;; bind azdo-core's transports to a context, `azdo-source-fetch' drops
;; stale replies, `azdo-rest-sync' memoizes completion data and
;; `azdo-log' keeps failures in *azdo-log*.  Kinds use REST; az serves
;; only `azdo-run', `azdo-doctor' and, inside azdo-core, the token.
;;
;;; Code:

(require 'cl-lib)
(require 'azdo-core)

(defcustom azdo-cache-ttl 600
  "Seconds that completion data, such as project names, is reused."
  :type 'number
  :group 'azdo)

;;; Log

(defconst azdo-log-buffer "*azdo-log*"
  "Name of the buffer where azdo logs failures.")

(defun azdo-log (origin message)
  "Append MESSAGE from ORIGIN to the *azdo-log* buffer.
Credentials are removed first."
  (with-current-buffer (get-buffer-create azdo-log-buffer)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (format-time-string "%F %T ")
                (format "%s: %s\n" origin (azdo-core-scrub message)))))))

(defun azdo-show-log ()
  "Show the *azdo-log* buffer."
  (interactive)
  (pop-to-buffer (get-buffer-create azdo-log-buffer)))

;;; Transports bound to a context

(defun azdo-az (ctx args then else &rest keys)
  "Run az ARGS for context CTX, calling THEN with its JSON or ELSE.
CTX adds `--org' and `--project'; a nil CTX adds neither.  KEYS:
`:org-only' non-nil leaves the project out, `:timeout' is in seconds.
Return the az process, or nil."
  (azdo-core-az args
                :org (plist-get ctx :org)
                :project (unless (plist-get keys :org-only)
                           (plist-get ctx :project))
                :then then :else else
                :log #'azdo-log
                :timeout (plist-get keys :timeout)))

(defun azdo-rest--path (ctx path org-only team)
  "PATH under `_apis/' of the project of CTX, or its organization.
ORG-ONLY and TEAM are as in `azdo-rest'."
  (let ((project (and (not org-only) (plist-get ctx :project)))
        (team (and team (plist-get ctx :team))))
    (concat (if project (concat (azdo-core-hex project) "/") "")
            (if (and project team) (concat (azdo-core-hex team) "/") "")
            "_apis/" path)))

(cl-defun azdo-rest (ctx path then else &key (method "GET") query body
                         org-only team api-version
                         (content-type "application/json"))
  "Send METHOD to PATH under `_apis/' for context CTX.
PATH is relative to the project of CTX, or to its organization when
ORG-ONLY is non-nil or CTX has no project.  With TEAM non-nil it is
relative to the team of CTX, if any; Azure DevOps otherwise uses the
project's default team.  QUERY, BODY, CONTENT-TYPE and API-VERSION are
as in `azdo-core-request'.  THEN gets the parsed JSON, ELSE a message.
Return nil: REST calls cannot be stopped yet."
  (azdo-core-request method (plist-get ctx :org)
                     (azdo-rest--path ctx path org-only team)
                     :query query :body body :content-type content-type
                     :api-version (or api-version azdo-core-api-version)
                     :then then :else else
                     :log #'azdo-log)
  nil)

(cl-defun azdo-rest-paged (ctx path then else &key query org-only (page-size 100))
  "GET every page of the list at PATH for context CTX.
PATH must page with `$top' and `$skip', PAGE-SIZE items at a time.
QUERY and ORG-ONLY are as in `azdo-rest'.  THEN gets an alist
`((value . ITEMS))', ELSE a message.  Return nil."
  (azdo-core-request-paged (plist-get ctx :org)
                           (azdo-rest--path ctx path org-only nil)
                           :query query :page-size page-size
                           :then then :else else
                           :log #'azdo-log)
  nil)

;;; Memo cache

(defvar azdo-source--memo (make-hash-table :test #'equal)
  "Memoized values, KEY -> (TIME . VALUE).")

(defun azdo-source-memo (key fn)
  "Return the value of FN, reused for `azdo-cache-ttl' seconds under KEY."
  (let ((hit (gethash key azdo-source--memo)))
    (if (and hit (< (- (float-time) (car hit)) azdo-cache-ttl))
        (cdr hit)
      (let ((value (funcall fn)))
        (puthash key (cons (float-time) value) azdo-source--memo)
        value))))

(defun azdo-source-clear-cache ()
  "Forget every memoized value."
  (interactive)
  (clrhash azdo-source--memo))

(cl-defun azdo-rest-sync (ctx path &key query org-only paged)
  "Return the JSON at PATH for CTX, memoized; for completion only.
QUERY and ORG-ONLY are as in `azdo-rest'.  With PAGED non-nil, every
page is read.  Signal `azdo-core-error' on failure."
  (let ((org (plist-get ctx :org))
        (full (azdo-rest--path ctx path org-only nil)))
    (azdo-source-memo
     (list org full query)
     (lambda ()
       (if paged
           (azdo-core-sync-paged org full :query query :page-size 100
                                 :log #'azdo-log)
         (azdo-core-sync "GET" org full :query query :log #'azdo-log))))))

;;; Stale replies

(defvar-local azdo-source--ticket 0
  "Number of the latest fetch of this buffer.")

(defvar-local azdo-source--process nil
  "The az process of this buffer's running fetch, if any.")

(defun azdo-source-cancel ()
  "Stop the running fetch of the current buffer and ignore its reply."
  (cl-incf azdo-source--ticket)
  (when (and (processp azdo-source--process)
             (process-live-p azdo-source--process))
    (delete-process azdo-source--process))
  (setq azdo-source--process nil))

(defun azdo-source-fetch (fetch then else)
  "Run FETCH for the current buffer, answering only its latest request.
FETCH is called with two callbacks, for the value and for an error
message, and returns the az process or nil.  THEN or ELSE then runs in
this buffer, unless a later fetch started or the buffer was killed,
which also stops the process."
  (azdo-source-cancel)
  (add-hook 'kill-buffer-hook #'azdo-source-cancel nil t)
  (let* ((buf (current-buffer))
         (ticket azdo-source--ticket)
         (live (lambda ()
                 (and (buffer-live-p buf)
                      (eql ticket (buffer-local-value 'azdo-source--ticket buf)))))
         (reply (lambda (fn)
                  (lambda (value)
                    (when (funcall live)
                      (with-current-buffer buf
                        (setq azdo-source--process nil)
                        (funcall fn value))))))
         (proc (funcall fetch (funcall reply then) (funcall reply else))))
    (when (and (funcall live) (processp proc) (process-live-p proc))
      (setq azdo-source--process proc))
    proc))

(provide 'azdo-source)
;;; azdo-source.el ends here
