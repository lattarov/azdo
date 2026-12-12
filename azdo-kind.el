;;; azdo-kind.el --- Kinds of Azure DevOps objects -*- lexical-binding: t; -*-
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
;; A kind declares how to list and fetch one sort of object, which
;; columns to show and what can be done with it.  Views are generic and
;; read the kind they are given.  A kind is either a name registered
;; with `azdo-define-kind', or an anonymous plist with the same keys.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'iso8601)
(require 'azdo-core)

(defvar azdo-kind--registry (make-hash-table :test #'eq)
  "Registered kinds, NAME -> plist.")

(defconst azdo-kind--keys
  '(:title :list :show :open :id :label :columns :fields :sections
    :related :url :actions :scope :needs-arg :limit :poll)
  "Keys a kind may have.")

(defun azdo-kind-register (name props)
  "Register kind NAME with PROPS, a plist; return NAME.
See `azdo-define-kind' for PROPS."
  (unless (plist-get props :title)
    (error "Kind %s has no :title" name))
  (unless (functionp (plist-get props :list))
    (error "Kind %s has no :list function" name))
  (cl-loop for (key _) on props by #'cddr
           unless (memq key azdo-kind--keys)
           do (error "Kind %s has an unknown key %s" name key))
  (puthash name (append (list :name name) props) azdo-kind--registry)
  name)

(defmacro azdo-define-kind (name &rest props)
  "Define the kind NAME with PROPS.
PROPS is a plist whose values are evaluated:
:title    name in menus and buffer names (required)
:list     function of CTX, ARG, THEN and ELSE that fetches the objects
          and returns the az process or nil (required)
:show     the same, with an object for ARG, fetching it in full
:open     function of CTX and OBJECT called by RET in place of the
          detail view
:id       getter of an object's id, by default `id'
:label    getter of an object's name, by default its name, title or id
:columns  list of (TITLE GETTER WIDTH); inferred from the JSON if absent
:fields   list of (LABEL GETTER) shown at the top of the detail view
:sections list of (TITLE GETTER) shown folded under the fields
:related  list of (LABEL KIND FUNCTION): buttons of the detail view that
          list KIND, a name, with the ARG that FUNCTION gives for the
          object; there is no button when it gives nil
:url      function of CTX and OBJECT giving its web URL
:actions  list of (KEY LABEL COMMAND) for the object at point
:scope    `org' when the objects do not belong to a project
:needs-arg non-nil when :list cannot do without ARG
:limit    function of ARG giving the most objects :list fetches, or nil
:poll     function of the objects listed, non-nil to list them again in
          `azdo-follow-interval' seconds
An ARG is nil or a plist whose :label tells it apart from others.
A GETTER is a symbol or a list of symbols naming a key path, where a
symbol may hold dots, as in `_links.web.href', or a lambda of the
object."
  (declare (indent 1))
  `(azdo-kind-register ',name (list ,@props)))

(defun azdo-kind (kind)
  "Return the plist of KIND, a registered name or a plist."
  (if (symbolp kind)
      (or (gethash kind azdo-kind--registry)
          (error "No azdo kind named %s" kind))
    kind))

(defun azdo-kind-get (kind prop)
  "Return PROP of KIND."
  (plist-get (azdo-kind kind) prop))

(defun azdo-kind-names ()
  "Names of the registered kinds."
  (hash-table-keys azdo-kind--registry))

(defun azdo-kind-registered-p (name)
  "Non-nil when a kind named NAME is registered."
  (and (gethash name azdo-kind--registry) t))

;;; Objects and getters

(defun azdo-kind-object-p (value)
  "Non-nil when VALUE is a parsed JSON object (an alist)."
  (and (consp value) (consp (car value)) (symbolp (caar value))))

(defun azdo-kind-scalar-p (value)
  "Non-nil when VALUE is a non-null JSON scalar."
  (or (stringp value) (numberp value) (eq value t)))

(defun azdo-kind-objects (data)
  "Return the list of objects in DATA, parsed JSON.
An object whose `value' (or `values', as the iterations reference has
it) is a list, as Azure DevOps wraps its lists, gives that list;
another object gives a list of itself."
  (cond ((null data) nil)
        ((and (azdo-kind-object-p data)
              (or (assq 'value data) (assq 'values data))
              (listp (cdr (or (assq 'value data) (assq 'values data))))
              (null (seq-difference (mapcar #'car data)
                                    '(value values count continuationToken))))
         (cdr (or (assq 'value data) (assq 'values data))))
        ((azdo-kind-object-p data) (list data))
        ((listp data) data)
        (t (list data))))

(defun azdo-kind--path (symbol)
  "Split SYMBOL on dots into a key path."
  (mapcar #'intern (split-string (symbol-name symbol) "\\." t)))

(defun azdo-kind-value (getter object)
  "Apply GETTER to OBJECT; see `azdo-define-kind'."
  (cond ((null getter) nil)
        ((symbolp getter)
         (if (string-search "." (symbol-name getter))
             (apply #'azdo-core-get object (azdo-kind--path getter))
           (and (azdo-kind-object-p object) (alist-get getter object))))
        ((functionp getter) (funcall getter object))
        ((consp getter)
         (and (azdo-kind-object-p object) (apply #'azdo-core-get object getter)))
        (t (error "Invalid getter %S" getter))))

(defun azdo-kind-string (value)
  "Display string of the JSON VALUE."
  (cond ((null value) "")
        ((eq value t) "true")
        ((stringp value) value)
        ((numberp value) (number-to-string value))
        (t (let ((json-encoding-pretty-print nil))
             (azdo-kind--json value)))))

(defun azdo-kind--json (value)
  "Encode VALUE, parsed JSON, back to a JSON string."
  (require 'json)
  (json-encode value))

(defun azdo-kind-id (kind object)
  "Id of OBJECT of KIND."
  (azdo-kind-value (or (azdo-kind-get kind :id) 'id) object))

(defun azdo-kind-label (kind object)
  "A short name of OBJECT of KIND, for buffer names and prompts."
  (let ((v (or (azdo-kind-value (azdo-kind-get kind :label) object)
               (seq-some (lambda (k) (azdo-kind-value k object))
                         '(name displayName title))
               (azdo-kind-id kind object))))
    (if v (azdo-kind-string v) "object")))

(defun azdo-kind-url (kind ctx object)
  "Web URL of OBJECT of KIND in context CTX, or nil."
  (if-let* ((fn (azdo-kind-get kind :url)))
      (funcall fn ctx object)
    (azdo-kind-value '_links.web.href object)))

;;; Tags: what azdo knows of an object beyond its JSON

(defun azdo-kind-tag (objects &rest tags)
  "Return OBJECTS with TAGS, a plist of symbols and values.
Tags hold what the JSON lacks, such as the run a step belongs to."
  (let ((entry (cons 'azdo--tags (cl-loop for (k v) on tags by #'cddr
                                          collect (cons k v)))))
    (mapcar (lambda (o) (append (azdo-kind-untagged o) (list entry))) objects)))

(defun azdo-kind-tagged (object key)
  "Value of tag KEY of OBJECT."
  (alist-get key (alist-get 'azdo--tags object)))

(defun azdo-kind-untagged (object)
  "OBJECT as Azure DevOps sent it."
  (if (azdo-kind-object-p object)
      (seq-remove (lambda (cell) (eq (car-safe cell) 'azdo--tags)) object)
    object))

(defun azdo-kind-retag (object from)
  "Return OBJECT with the tags of FROM."
  (if-let* ((entry (and (azdo-kind-object-p from) (assq 'azdo--tags from))))
      (append (azdo-kind-untagged object) (list entry))
    object))

;;; Helpers for kind declarations

(defun azdo-kind-time (value)
  "Local date and time of VALUE, an ISO 8601 string, or nil."
  (when (and (stringp value) (not (string-empty-p value)))
    (condition-case nil
        (format-time-string "%F %R" (encode-time (iso8601-parse value)))
      (error value))))

(defun azdo-kind-status (value)
  "String VALUE, a state or result, in the face that suits it."
  (when (stringp value)
    (pcase value
      ((or "succeeded" "ready") (propertize value 'face 'success))
      ((or "failed" "abandoned") (propertize value 'face 'error))
      ((or "inProgress" "cancelling" "canceled" "partiallySucceeded"
           "succeededWithIssues")
       (propertize value 'face 'warning))
      ((or "pending" "notStarted" "skipped") (propertize value 'face 'shadow))
      (_ value))))

(defun azdo-kind-web-url (ctx path)
  "Web URL of PATH, already encoded, in the project of CTX."
  (concat "https://" azdo-core-host "/" (azdo-core-hex (plist-get ctx :org)) "/"
          (if-let* ((project (plist-get ctx :project)))
              (concat (azdo-core-hex project) "/")
            "")
          path))

(defun azdo-kind-arg-label (arg)
  "Label of ARG, the argument of a kind's :list function, or nil."
  (and arg (or (plist-get arg :label) (format "%S" arg))))

;;; Columns

(defconst azdo-kind-preferred-keys
  '(id name displayName title state status result)
  "Keys put first, in this order, when columns are inferred.")

(defcustom azdo-kind-max-inferred-columns 6
  "Most columns inferred from JSON."
  :type 'integer
  :group 'azdo)

(defun azdo-kind--width (title getter objects)
  "Width for column TITLE reading GETTER over OBJECTS."
  (min 40 (max 4 (length title)
               (seq-reduce (lambda (w o)
                             (max w (length (azdo-kind-string
                                             (azdo-kind-value getter o)))))
                           objects 0))))

(defun azdo-kind-infer-columns (objects)
  "Columns (TITLE GETTER WIDTH) for OBJECTS, from their scalar keys."
  (let* ((sample (seq-take objects 50))
         (keys (delete-dups
                (cl-loop for o in sample
                         when (azdo-kind-object-p o)
                         append (cl-loop for (k . v) in o
                                         when (azdo-kind-scalar-p v) collect k)))))
    (if (and (null keys) sample (not (seq-some #'azdo-kind-object-p sample)))
        (let ((getter (lambda (o) o)))
          (list (list "Value" getter (azdo-kind--width "Value" getter sample))))
      (mapcar (lambda (k)
                (let ((title (symbol-name k)))
                  (list title k (azdo-kind--width title k sample))))
              (seq-take (append (seq-filter (lambda (k) (memq k keys))
                                            azdo-kind-preferred-keys)
                                (seq-remove (lambda (k) (memq k azdo-kind-preferred-keys))
                                            keys))
                        azdo-kind-max-inferred-columns)))))

(defun azdo-kind-columns (kind objects)
  "Columns of KIND, inferred from OBJECTS when KIND declares none."
  (or (azdo-kind-get kind :columns) (azdo-kind-infer-columns objects)))

;;; Actions and the object at point

(defconst azdo-kind-default-actions
  '(("v" "Details" azdo-show-details)
    ("o" "Browse" azdo-browse)
    ("w" "Copy id" azdo-copy-id)
    ("W" "Copy URL" azdo-copy-url)
    ("j" "JSON" azdo-show-json))
  "Actions every kind has, after its own.")

(defun azdo-kind-actions (kind)
  "Actions (KEY LABEL COMMAND) of KIND, its own first.
Its own actions win over the default ones with the same key."
  (let ((own (azdo-kind-get kind :actions)))
    (append own (seq-remove (lambda (a) (assoc (car a) own))
                            azdo-kind-default-actions))))

(defvar-local azdo-buffer-kind nil
  "Kind shown in this buffer.")

(defvar-local azdo-object-function nil
  "Function of no arguments returning the object at point, or nil.")

(defun azdo-object-at-point (&optional kind)
  "Return the object at point, or signal a `user-error'.
With KIND, a name, the object must be of that kind."
  (when (and kind (not (eq kind azdo-buffer-kind)))
    (user-error "This command needs a buffer of %s"
                (downcase (azdo-kind-get kind :title))))
  (or (and azdo-object-function (funcall azdo-object-function))
      (user-error "No object at point")))

;;; Views, without naming them

(defvar azdo-view-functions nil
  "Alist of (VIEW . FUNCTION), filled by the views.
VIEW is `top' (KIND &optional ARG, in the current context), `list'
\(KIND CTX &optional ARG), `item' (KIND CTX OBJECT) or `text' (TITLE CTX
FETCH), where FETCH is called with THEN, for a string, and ELSE.")

(defun azdo-view (view &rest args)
  "Open VIEW with ARGS; see `azdo-view-functions'.
Services open views through this, so they need none of them."
  (apply (or (alist-get view azdo-view-functions)
             (error "No azdo view named %s" view))
         args))

(defun azdo-refresh-buffer (buffer)
  "Fetch the contents of azdo BUFFER again, if it is still there."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (revert-buffer))))

(provide 'azdo-kind)
;;; azdo-kind.el ends here
