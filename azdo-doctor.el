;;; azdo-doctor.el --- Check what azdo needs -*- lexical-binding: t; -*-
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
;; `azdo-doctor' checks az, its sign-in, the azure-devops extension, the
;; context and the REST path, one after the other, and says how to fix
;; what fails.  It warns, never blocks.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'azdo-core)
(require 'azdo-source)
(require 'azdo-context)

(defcustom azdo-doctor-az-min-version "2.30.0"
  "Oldest Azure CLI that the azure-devops extension supports."
  :type 'string
  :group 'azdo)

(defconst azdo-doctor-buffer "*azdo-doctor*"
  "Name of the doctor's buffer.")

(defun azdo-doctor--report (status what detail)
  "Add a line with STATUS (`ok', `warn' or `fail'), WHAT and DETAIL."
  (with-current-buffer (get-buffer-create azdo-doctor-buffer)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (propertize (pcase status ('ok "[ok]  ") ('warn "[warn]") (_ "[fail]"))
                            'face (pcase status ('ok 'success) ('warn 'warning) (_ 'error)))
                " " what ": " detail "\n")))))

(defun azdo-doctor--az-version (next)
  "Check az and the azure-devops extension, then call NEXT."
  (azdo-core-az
   '("version") :log #'azdo-log
   :then (lambda (data)
           (let ((cli (alist-get 'azure-cli data))
                 (ext (azdo-core-get data 'extensions 'azure-devops)))
             (azdo-doctor--report
              (if (and (stringp cli) (version< cli azdo-doctor-az-min-version)) 'warn 'ok)
              "Azure CLI" (format "%s at %s" (or cli "unknown version")
                                  (or (executable-find azdo-core-az-program)
                                      azdo-core-az-program)))
             (if ext
                 (azdo-doctor--report 'ok "azure-devops extension" ext)
               (azdo-doctor--report 'fail "azure-devops extension"
                                    "missing; run `az extension add --name azure-devops'")))
           (funcall next))
   :else (lambda (msg)
           (azdo-doctor--report 'fail "Azure CLI" msg)
           (funcall next))))

(defun azdo-doctor--login (next)
  "Check the az sign-in, then call NEXT."
  (azdo-core-az
   '("account" "show") :log #'azdo-log
   :then (lambda (data)
           (azdo-doctor--report 'ok "az login"
                                (format "signed in as %s"
                                        (or (azdo-core-get data 'user 'name) "unknown")))
           (funcall next))
   :else (lambda (msg)
           (azdo-doctor--report (if (eq azdo-core-auth-method 'auth-source-pat) 'warn 'fail)
                                "az login" msg)
           (funcall next))))

(defun azdo-doctor--context (ctx)
  "Report context CTX."
  (if ctx
      (azdo-doctor--report 'ok "Context"
                           (format "%s (from %s)" (azdo-context-string ctx)
                                   (or (plist-get ctx :from) "this buffer")))
    (azdo-doctor--report 'fail "Context"
                         "none found; open a checkout with an Azure DevOps remote, run `az devops configure --defaults organization=…', or press C in M-x azdo")))

(defun azdo-doctor--rest (ctx next)
  "Check the REST path for CTX, then call NEXT."
  (if (not ctx)
      (progn (azdo-doctor--report 'warn "REST" "skipped without a context")
             (funcall next))
    (azdo-rest ctx "projects"
               (lambda (_)
                 (azdo-doctor--report 'ok "REST"
                                      (format "reached %s with %s auth"
                                              (plist-get ctx :org) azdo-core-auth-method))
                 (funcall next))
               (lambda (msg)
                 (azdo-doctor--report 'fail "REST" msg)
                 (funcall next))
               :org-only t :query '(("$top" . 1)))))

(defun azdo-doctor ()
  "Check az, its sign-in, the extension, the context and the REST path."
  (interactive)
  (let ((ctx (azdo-context-current t))
        (buf (get-buffer-create azdo-doctor-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)) (erase-buffer))
      (special-mode)
      (setq-local revert-buffer-function (lambda (&rest _) (azdo-doctor))))
    (pop-to-buffer buf)
    (azdo-doctor--az-version
     (lambda ()
       (azdo-doctor--login
        (lambda ()
          (azdo-doctor--context ctx)
          (azdo-doctor--rest
           ctx (lambda () (azdo-doctor--report 'ok "Done" "press g to check again")))))))
    buf))

(provide 'azdo-doctor)
;;; azdo-doctor.el ends here
