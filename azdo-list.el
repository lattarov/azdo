;;; azdo-list.el --- Generic list view of azdo objects -*- lexical-binding: t; -*-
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
;; One buffer per kind, context and argument, showing the objects in a
;; vtable whose rows are the JSON objects themselves.  A kind with a
;; :poll function, such as the steps of a run, is listed again every
;; `azdo-follow-interval' seconds while its buffer is visible.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'vtable)
(require 'azdo-kind)
(require 'azdo-source)
(require 'azdo-context)
(require 'azdo-item)

(defcustom azdo-follow-interval 5
  "Seconds between two refreshes of a list that follows live objects."
  :type 'number
  :group 'azdo)

(defvar-local azdo-list--timer nil
  "Timer of the next refresh of a list that follows live objects.")

(defvar-local azdo-list--arg nil
  "Argument given to the kind's :list function.")

(defvar-local azdo-list--objects nil
  "Objects last fetched.")

(defvar-local azdo-list--state nil
  "`loading', an error message, or `ok'.")

(defvar-local azdo-list--filter nil
  "Regexp rows must match, or nil.")

(defun azdo-list--bind (map)
  "Bind the list commands in MAP and return it."
  (keymap-set map "RET" #'azdo-list-open-object)
  (keymap-set map "g" #'revert-buffer)
  (keymap-set map "/" #'azdo-list-filter)
  (keymap-set map "v" #'azdo-show-details)
  (keymap-set map "o" #'azdo-browse)
  (keymap-set map "w" #'azdo-copy-id)
  (keymap-set map "W" #'azdo-copy-url)
  (keymap-set map "j" #'azdo-show-json)
  (keymap-set map "?" #'azdo-actions)
  (keymap-set map "C" #'azdo-context-switch)
  map)

(defvar azdo-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (azdo-list--bind map))
  "Keymap of `azdo-list-mode'.")

(defvar azdo-list-table-map (azdo-list--bind (make-sparse-keymap))
  "Keymap of the table; it takes precedence over vtable's own keys.")

(define-derived-mode azdo-list-mode special-mode "Azdo-List"
  "List Azure DevOps objects.
\\{azdo-list-mode-map}"
  (setq-local revert-buffer-function #'azdo-list--revert)
  (setq-local azdo-object-function #'vtable-current-object)
  (setq-local azdo-context-switch-function
              (lambda (ctx) (azdo-list-open azdo-buffer-kind ctx)))
  (add-hook 'kill-buffer-hook #'azdo-list--unschedule nil t)
  (setq-local header-line-format '(:eval (azdo-list--header)))
  (setq truncate-lines t))

(defun azdo-list--header ()
  "Header line of a list buffer."
  (azdo-context-header-line
   (let ((limit (azdo-kind-get azdo-buffer-kind :limit))
         (label (azdo-kind-arg-label azdo-list--arg))
         (count (length azdo-list--objects)))
     (concat (azdo-kind-get azdo-buffer-kind :title)
             (if label (format ": %s" label) "")
             (pcase azdo-list--state
               ('ok (format "  (%s%d%s)"
                            (if azdo-list--filter
                                (format "%d of " (length (azdo-list--visible)))
                              "")
                            count
                            (if (and limit (eql count (funcall limit azdo-list--arg)))
                                ", there may be more" "")))
               ('loading "  loading…")
               (_ ""))
             (if azdo-list--filter (format "  filter: %s" azdo-list--filter) "")
             (if azdo-list--timer "  following" "")))))

(defun azdo-list-open (kind ctx &optional arg)
  "Fetch and show the objects of KIND for context CTX and ARG.
Return the buffer."
  (azdo-list--open kind ctx arg nil nil))

(defun azdo-list-show (kind ctx data)
  "Show DATA, the parsed JSON KIND listed for CTX, without fetching it.
Return the buffer; refreshing it fetches again."
  (azdo-list--open kind ctx nil t data))

(defun azdo-list--open (kind ctx arg have-data data)
  "Open the list of KIND for CTX and ARG.
Show DATA when HAVE-DATA is non-nil, else fetch."
  (let ((buf (get-buffer-create
              (format "azdo: %s%s (%s)" (azdo-kind-get kind :title)
                      (if arg (concat ": " (azdo-kind-arg-label arg)) "")
                      (azdo-context-string
                       (if (eq (azdo-kind-get kind :scope) 'org)
                           (list :org (plist-get ctx :org))
                         ctx))))))
    (with-current-buffer buf
      (unless (derived-mode-p 'azdo-list-mode) (azdo-list-mode))
      (setq azdo-buffer-kind kind
            azdo-context ctx
            azdo-context-fixed (and (or arg (azdo-kind-get kind :needs-arg)) t)
            azdo-list--arg arg)
      (if have-data
          (azdo-list--show data)
        (azdo-list--revert)))
    (pop-to-buffer buf)
    buf))

(defun azdo-list--revert (&rest _)
  "Fetch the objects again; those shown stay until the answer comes."
  (let ((fn (azdo-kind-get azdo-buffer-kind :list))
        (ctx azdo-context)
        (arg azdo-list--arg))
    (azdo-list--unschedule)
    (setq azdo-list--state 'loading)
    (if azdo-list--objects
        (force-mode-line-update)
      (azdo-list--render))
    (azdo-source-fetch (lambda (then else) (funcall fn ctx arg then else))
                       #'azdo-list--show
                       (lambda (msg)
                         (setq azdo-list--state msg
                               azdo-list--objects nil)
                         (azdo-list--render)))))

(defun azdo-list--show (data)
  "Show DATA, parsed JSON, as the objects of this buffer."
  (setq azdo-list--objects (azdo-kind-objects data)
        azdo-list--state 'ok)
  (azdo-list--schedule)
  (azdo-list--render))

;;; Following live objects

(defun azdo-list--unschedule ()
  "Forget the next refresh of this list."
  (when azdo-list--timer
    (cancel-timer azdo-list--timer)
    (setq azdo-list--timer nil)))

(defun azdo-list--schedule ()
  "Plan the next refresh when the kind follows the objects shown."
  (azdo-list--unschedule)
  (when-let* ((poll (azdo-kind-get azdo-buffer-kind :poll))
              ((funcall poll azdo-list--objects)))
    (setq azdo-list--timer
          (run-at-time azdo-follow-interval nil #'azdo-list--tick (current-buffer)))))

(defun azdo-list--tick (buffer)
  "Refresh BUFFER if it is visible, else wait until it is."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq azdo-list--timer nil)
      (if (get-buffer-window buffer 'visible)
          (azdo-list--revert)
        (setq azdo-list--timer
              (run-at-time azdo-follow-interval nil #'azdo-list--tick buffer))))))

;;; Drawing

(defun azdo-list--cell (getter object)
  "Value of the cell reading GETTER from OBJECT, on one line."
  (let ((v (azdo-kind-value getter object)))
    (if (numberp v)
        v
      (let ((s (azdo-kind-string v)))
        (if (string-search "\n" s)
            (string-join (split-string s) " ")
          s)))))

(defun azdo-list--visible ()
  "Objects that match the filter."
  (if-let* ((re azdo-list--filter))
      (let ((columns (azdo-kind-columns azdo-buffer-kind azdo-list--objects)))
        (seq-filter (lambda (o)
                      (seq-some (lambda (c)
                                  (string-match-p
                                   re (azdo-kind-string (azdo-kind-value (nth 1 c) o))))
                                columns))
                    azdo-list--objects))
    azdo-list--objects))

(defun azdo-list--render ()
  "Draw the list, keeping point on its line in every window showing it."
  (let* ((inhibit-read-only t)
         (place (lambda (pos)
                  (save-excursion
                    (goto-char pos)
                    (cons (line-number-at-pos) (current-column)))))
         (return (lambda (place)
                   (goto-char (point-min))
                   (forward-line (1- (car place)))
                   (move-to-column (cdr place))
                   (point)))
         (windows (mapcar (lambda (w) (cons w (funcall place (window-point w))))
                          (get-buffer-window-list nil nil t)))
         (here (funcall place (point))))
    (erase-buffer)
    (if (stringp azdo-list--state)
        (insert (propertize azdo-list--state 'face 'error) "\n\n"
                (substitute-command-keys "Press \\[revert-buffer] to retry.\n"))
      (let ((objects (azdo-list--visible)))
        (cond (objects (azdo-list--insert-table objects))
              ((eq azdo-list--state 'loading) (insert "Loading…\n"))
              (azdo-list--filter (insert "No object matches the filter.\n"))
              (t (insert "No objects.\n")))))
    (pcase-dolist (`(,window . ,place) windows)
      (set-window-point window (save-excursion (funcall return place))))
    (funcall return here)))

(defun azdo-list--insert-table (objects)
  "Insert the table of OBJECTS at point."
  (let ((columns (azdo-kind-columns azdo-buffer-kind azdo-list--objects)))
    (make-vtable
     :columns (mapcar (lambda (c) (list :name (nth 0 c) :width (nth 2 c)))
                      columns)
     :objects objects
     :getter (lambda (object index _table)
               (azdo-list--cell (nth 1 (nth index columns)) object))
     :use-header-line nil
     :keymap azdo-list-table-map)))

(defun azdo-list-filter (regexp)
  "Show only rows with a cell matching REGEXP; empty shows all."
  (interactive (list (read-regexp "Filter rows (empty for all)")))
  (setq azdo-list--filter (unless (or (null regexp) (string-empty-p regexp)) regexp))
  (azdo-list--render))

(defun azdo-list-open-object ()
  "Open the object at point as its kind does, or show its details."
  (interactive)
  (let ((object (azdo-object-at-point)))
    (if-let* ((open (azdo-kind-get azdo-buffer-kind :open)))
        (funcall open azdo-context object)
      (azdo-item-open azdo-buffer-kind azdo-context object))))

(defun azdo-list-top (kind &optional arg)
  "List the objects of KIND, with ARG, in the current context.
Interactively, choose among the registered kinds."
  (interactive
   (list (intern (completing-read
                  "List: "
                  (seq-remove (lambda (k) (azdo-kind-get k :needs-arg))
                              (azdo-kind-names))
                  nil t))))
  (azdo-list-open kind
                  (if (eq (azdo-kind-get kind :scope) 'org)
                      (azdo-context-current)
                    (azdo-context-with-project))
                  arg))

(setf (alist-get 'list azdo-view-functions) #'azdo-list-open
      (alist-get 'top azdo-view-functions) #'azdo-list-top)

(provide 'azdo-list)
;;; azdo-list.el ends here
