;;; azdo-item.el --- Detail and JSON views of azdo objects -*- lexical-binding: t; -*-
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
;; The detail view shows one object of any kind: its fields, buttons to
;; related objects, then its nested parts as sections folded with
;; `outline-minor-mode'.  HTML fields render through `shr'.  The JSON
;; view shows the raw object and the text view shows logs.  The commands
;; acting on the object at point, in any azdo view, live here too.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'outline)
(require 'button)
(require 'ansi-color)
(require 'azdo-kind)
(require 'azdo-source)
(require 'azdo-context)

(declare-function shr-insert-document "shr" (dom))
(defvar shr-width)
(declare-function libxml-parse-html-region "xml.c")

;;; Commands on the object at point

(defun azdo-show-details ()
  "Show the object at point in the detail view."
  (interactive)
  (azdo-item-open azdo-buffer-kind azdo-context (azdo-object-at-point)))

(defun azdo-browse ()
  "Open the object at point in a web browser."
  (interactive)
  (browse-url (or (azdo-kind-url azdo-buffer-kind azdo-context (azdo-object-at-point))
                  (user-error "This object has no web URL"))))

(defun azdo-copy-id ()
  "Copy the id of the object at point."
  (interactive)
  (let ((id (azdo-kind-id azdo-buffer-kind (azdo-object-at-point))))
    (unless id (user-error "This object has no id"))
    (kill-new (azdo-kind-string id))
    (message "Copied %s" (azdo-kind-string id))))

(defun azdo-copy-url ()
  "Copy the web URL of the object at point."
  (interactive)
  (let ((url (or (azdo-kind-url azdo-buffer-kind azdo-context (azdo-object-at-point))
                 (user-error "This object has no web URL"))))
    (kill-new url)
    (message "Copied %s" url)))

(defun azdo-show-json ()
  "Show the raw JSON of the object at point."
  (interactive)
  (let ((object (azdo-object-at-point)))
    (azdo-json-show object (azdo-kind-label azdo-buffer-kind object))))

(defun azdo-actions ()
  "Choose an action for the object at point."
  (interactive)
  (azdo-object-at-point)
  (let* ((actions (azdo-kind-actions azdo-buffer-kind))
         (choice (read-multiple-choice
                  "Action"
                  (mapcar (lambda (a) (list (string-to-char (nth 0 a)) (nth 1 a)))
                          actions))))
    (call-interactively
     (nth 2 (seq-find (lambda (a) (eq (string-to-char (nth 0 a)) (car choice)))
                      actions)))))

;;; JSON view

(defun azdo-json-show (object name)
  "Show OBJECT, parsed JSON, as pretty JSON in a buffer named after NAME."
  (let ((buf (get-buffer-create (format "azdo: JSON %s" name))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (azdo-kind--json (azdo-kind-untagged object)))
        (js-json-mode)
        (json-pretty-print-buffer)
        (goto-char (point-min)))
      (view-mode 1))
    (pop-to-buffer buf)
    buf))

;;; Detail view

(defvar-local azdo-item--object nil
  "The object shown.")

(defvar-local azdo-item--state nil
  "`loading', an error message, or `ok'.")

(defvar-keymap azdo-item-mode-map
  :parent special-mode-map
  "o" #'azdo-browse
  "w" #'azdo-copy-id
  "W" #'azdo-copy-url
  "j" #'azdo-show-json
  "?" #'azdo-actions
  "C" #'azdo-context-switch
  "TAB" #'azdo-item-tab
  "<backtab>" #'outline-cycle-buffer)

(define-derived-mode azdo-item-mode special-mode "Azdo-Item"
  "Show one Azure DevOps object.
\\{azdo-item-mode-map}"
  (setq-local revert-buffer-function #'azdo-item--revert)
  (setq-local azdo-object-function (lambda () azdo-item--object))
  (setq-local azdo-context-switch-function
              (lambda (ctx) (azdo-view 'list azdo-buffer-kind ctx)))
  (setq-local header-line-format
              '(:eval (azdo-context-header-line
                       (concat (azdo-kind-get azdo-buffer-kind :title)
                               (if (eq azdo-item--state 'loading) "  loading…" "")))))
  (setq-local outline-regexp "\\*+ ")
  (outline-minor-mode 1))

(defun azdo-item-open (kind ctx object)
  "Show OBJECT of KIND in context CTX; return the buffer.
When KIND has a :show function, the full object is fetched."
  (let ((buf (get-buffer-create
              (format "azdo: %s %s (%s)" (azdo-kind-get kind :title)
                      (azdo-kind-label kind object) (azdo-context-string ctx)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'azdo-item-mode) (azdo-item-mode))
      (setq azdo-buffer-kind kind
            azdo-context ctx
            azdo-context-fixed (azdo-kind-get kind :needs-arg)
            azdo-item--object object)
      (if (azdo-kind-get kind :show)
          (azdo-item--revert)
        (setq azdo-item--state 'ok)
        (azdo-item--render)))
    (pop-to-buffer buf)
    buf))

(defun azdo-item-tab ()
  "Fold the section at point, or go to the next button."
  (interactive)
  (if (save-excursion (beginning-of-line) (looking-at-p outline-regexp))
      (outline-cycle)
    (forward-button 1 t)))

(defun azdo-item--revert (&rest _)
  "Fetch the object again, when its kind can."
  (if-let* ((show (azdo-kind-get azdo-buffer-kind :show)))
      (let ((ctx azdo-context) (object azdo-item--object))
        (setq azdo-item--state 'loading)
        (azdo-item--render)
        (azdo-source-fetch (lambda (then else) (funcall show ctx object then else))
                           (lambda (full)
                             (setq azdo-item--object (azdo-kind-retag full object)
                                   azdo-item--state 'ok)
                             (azdo-item--render))
                           (lambda (msg)
                             (setq azdo-item--state msg)
                             (azdo-item--render))))
    (azdo-item--render)))

(defun azdo-item--html-p (value)
  "Non-nil when VALUE is a string holding HTML."
  (and (stringp value)
       ;; only tags that rich text uses: a title may well hold List<String>
       (let ((case-fold-search t))
         (string-match-p
          (rx "<" (opt "/")
              (or "a" "b" "blockquote" "br" "code" "div" "em" "h1" "h2" "h3" "h4"
                  "i" "img" "li" "ol" "p" "pre" "span" "strong" "table" "u" "ul")
              (or ">" "/>" (seq space (* (not (any ">"))) ">")))
          value))))

(defun azdo-item--insert-html (html)
  "Render HTML at point through `shr'."
  (if (fboundp 'libxml-parse-html-region)
      (let ((dom (with-temp-buffer
                   (insert html)
                   (libxml-parse-html-region (point-min) (point-max)))))
        (require 'shr)
        ;; a narrow or undisplayed window must not wrap every word
        (let ((shr-width (or shr-width (max 70 (window-body-width)))))
          (shr-insert-document dom))
        (unless (bolp) (insert "\n")))
    (insert html "\n")))

(defun azdo-item--insert-field (label value)
  "Insert LABEL and VALUE as one field."
  (insert (propertize (format "%s:" label) 'face 'bold))
  (if (azdo-item--html-p value)
      (progn (insert "\n") (azdo-item--insert-html value))
    (insert " " (azdo-kind-string value) "\n")))

(defun azdo-item--insert-value (value indent)
  "Insert the nested JSON VALUE indented by INDENT spaces."
  (let ((pad (make-string indent ?\s)))
    (cond
     ((azdo-kind-object-p value)
      (pcase-dolist (`(,k . ,v) value)
        (if (or (azdo-kind-object-p v) (and (consp v) (seq-some #'consp v)))
            (progn (insert pad (propertize (format "%s:" k) 'face 'bold) "\n")
                   (azdo-item--insert-value v (+ indent 2)))
          (insert pad (propertize (format "%s:" k) 'face 'bold) " "
                  (if (consp v)
                      (mapconcat #'azdo-kind-string v ", ")
                    (azdo-kind-string v))
                  "\n"))))
     ((and (consp value) (seq-some #'consp value))
      (seq-do-indexed (lambda (v i)
                        (insert pad (format "[%d]\n" i))
                        (azdo-item--insert-value v (+ indent 2)))
                      value))
     ((consp value) (insert pad (mapconcat #'azdo-kind-string value ", ") "\n"))
     ((azdo-item--html-p value) (azdo-item--insert-html value))
     (t (insert pad (azdo-kind-string value) "\n")))))

(defun azdo-item--fields (kind object)
  "Fields (LABEL GETTER) of OBJECT of KIND."
  (or (azdo-kind-get kind :fields)
      (and (azdo-kind-object-p object)
           (cl-loop for (k . v) in object
                    when (azdo-kind-scalar-p v) collect (list (symbol-name k) k)))))

(defun azdo-item--sections (kind object)
  "Sections (TITLE GETTER) of OBJECT of KIND."
  (or (azdo-kind-get kind :sections)
      (and (azdo-kind-object-p object)
           (cl-loop for (k . v) in object
                    when (consp v) collect (list (symbol-name k) k)))))

(defun azdo-item--insert-related (kind object)
  "Insert the buttons to the objects related to OBJECT of KIND."
  (let ((ctx azdo-context)
        (links (cl-loop for (label name fn) in (azdo-kind-get kind :related)
                        for arg = (and (azdo-kind-registered-p name)
                                       (funcall fn object))
                        when arg collect (list label name arg))))
    (when links
      (insert "\n")
      (pcase-dolist (`(,label ,name ,arg) links)
        (insert-text-button (format "[%s]" label)
                            'follow-link t
                            'help-echo (format "List %s" label)
                            'action (lambda (_) (azdo-view 'list name ctx arg)))
        (insert " "))
      (insert "\n"))))

(defun azdo-item--render ()
  "Draw the detail view."
  (let* ((inhibit-read-only t)
         (pos (point))
         (kind azdo-buffer-kind)
         (tagged azdo-item--object)
         ;; getters of the kind may read tags; inferred parts must not
         (plain (azdo-kind-untagged tagged)))
    (erase-buffer)
    (insert (propertize (azdo-kind-label kind tagged) 'face 'outline-1) "\n")
    (when (stringp azdo-item--state)
      (insert (propertize azdo-item--state 'face 'error) "\n"
              (substitute-command-keys "Press \\[revert-buffer] to retry.\n")))
    (if (not (azdo-kind-object-p plain))
        (azdo-item--insert-value plain 0)
      (insert "\n")
      (pcase-dolist (`(,label ,getter) (azdo-item--fields kind plain))
        (when-let* ((value (azdo-kind-value getter tagged)))
          (azdo-item--insert-field label value)))
      (azdo-item--insert-related kind tagged)
      (pcase-dolist (`(,title ,getter) (azdo-item--sections kind plain))
        (when-let* ((value (azdo-kind-value getter tagged)))
          (insert "\n" (propertize (concat "* " title) 'face 'outline-2) "\n")
          (azdo-item--insert-value value 2))))
    (goto-char (min pos (point-max)))))

;;; Text view

(defvar-local azdo-text--fetch nil
  "Function of THEN and ELSE fetching this buffer's text.")

(defvar-keymap azdo-text-mode-map
  :parent special-mode-map)

(defconst azdo-text--keywords
  '(("^.*##\\[error\\].*$" 0 'error t)
    ("^.*##\\[warning\\].*$" 0 'warning t)
    ("^.*##\\[section\\].*$" 0 'bold t)
    ("^.*##\\[command\\].*$" 0 'font-lock-keyword-face t)
    ("^=====.*=====$" 0 'outline-1 t))
  "Highlighting of the marks Azure Pipelines leaves in logs.")

(define-derived-mode azdo-text-mode special-mode "Azdo-Text"
  "Show text fetched from Azure DevOps, such as a log.
\\{azdo-text-mode-map}"
  (setq-local revert-buffer-function #'azdo-text--revert)
  (setq-local azdo-context-fixed t)
  (setq-local font-lock-defaults '(azdo-text--keywords t))
  (setq truncate-lines t))

(defun azdo-text-open (title ctx fetch)
  "Show in a buffer named after TITLE the text FETCH gives; return it.
FETCH is called with THEN, for the text, and ELSE, for a message.  CTX
is the context shown."
  (let ((buf (get-buffer-create (format "azdo: %s (%s)" title
                                        (azdo-context-string ctx)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'azdo-text-mode) (azdo-text-mode))
      (setq azdo-context ctx
            azdo-text--fetch fetch
            header-line-format (azdo-context-header-line title))
      (azdo-text--revert))
    (pop-to-buffer buf)
    buf))

(defun azdo-text--insert (text)
  "Replace the contents of the buffer with TEXT, keeping point."
  (let ((inhibit-read-only t) (pos (point)))
    (erase-buffer)
    (insert (if (string-empty-p text) "No text.\n" text))
    (ansi-color-apply-on-region (point-min) (point-max))
    (goto-char (min pos (point-max)))))

(defun azdo-text--revert (&rest _)
  "Fetch the text again."
  (when (zerop (buffer-size))
    (azdo-text--insert "Loading…\n"))
  (azdo-source-fetch azdo-text--fetch
                     #'azdo-text--insert
                     (lambda (msg)
                       (azdo-text--insert
                        (concat (propertize msg 'font-lock-face 'error) "\n\n"
                                (substitute-command-keys
                                 "Press \\[revert-buffer] to retry.\n"))))))

(setf (alist-get 'item azdo-view-functions) #'azdo-item-open
      (alist-get 'text azdo-view-functions) #'azdo-text-open)

(provide 'azdo-item)
;;; azdo-item.el ends here
