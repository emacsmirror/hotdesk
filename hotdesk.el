;;; hotdesk.el --- Multiple buffer lists for projects & workspaces -*- lexical-binding: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Copyright (C) 2025-2025 Jonathan Doull
;;
;; Author: Jonathan Doull <jonathan@hotlink.technology>
;; Maintainer: Jonathan Doull <jonathan@hotlink.technology>
;; Created: 9 Jul 2025
;; Package-Version: 1.0.0
;; Package-Requires: ((emacs "29.3"))
;; Keywords: convenience, frames, local
;; URL: https://github.com/j-hotlink/hotdesk
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; `hotdesk-mode' lets you split your monolithic Emacs buffer list into
;; separate buffer lists, creating distinct work surfaces.
;;
;; How it works:
;;
;;   Buffer lists are identified by a label. By setting a frame label, you
;;   either create a new buffer list or switch to an existing one.  That's it.
;;
;; Examples:
;;
;;   Standalone Emacs (single frame):
;;   Flip between buffer-lists to simulate switching projects (see quickstart).
;;
;;   Client/Server Emacs (multi frame):
;;   Assign each frame a different buffer-list to maintain separate workspaces.
;;
;; The mode is unopinionated and doesn't interfere with your workflow. No
;; configuration is required (except assigning a label to begin), and buffer
;; lists behave normally.  Emacs' built-in `desktop` functions save and restore
;; your session of accumulated buffer lists.
;;
;; Quickstart:
;;
;;  1.  (require 'hotdesk)
;;      (hotdesk-mode 1)
;;
;;  2.  Demo the mode's behaviour (using default key bindings):
;;
;;      `C-c C-d ! desk1`    label your frame 'desk1'
;;      <open some buffers>
;;      `C-x C-b`            show your 'desk1' buffer list
;;
;;      `C-c C-d ! desk2`    re-label your frame 'desk2'
;;      <open some different buffers>
;;      `C-x C-b`            show your 'desk2' buffer list
;;
;;      `C-c C-d ! desk1`    switch to the 'desk1' buffer list
;;      `C-x C-b`            shows your 'desk1' buffers again
;;
;;      `C-c C-d g`          show and edit your buffer assignments
;;
;; See README.md at project URL for more info, integration tips and advanced
;; features.
;;
;;
;;; License:
;;
;; This program is free software; you can redistribute it and/or modify it
;; under the terms of the GNU Lesser General Public License as published by
;; the Free Software Foundation; version 3.0 or later.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Lesser General Public
;; License for more details.
;;
;; You should have received a copy of the GNU Lesser General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
;;
;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'desktop)
(require 'dired)

(put 'hotdesk-tag 'permanent-local t)
(defvar-local hotdesk-tag nil
  "Buffer-local list of labels associating buffers to frames.")

(defconst hotdesk--grid-editor-name "*Hotdesk Grid Editor*")
(defconst hotdesk--list-editor-name "*Hotdesk List Editor*")

(defvar hotdesk--grid-editor--refresh-timer nil
  "Pending refresh of the grid editor after a buffer list update.")

(defvar hotdesk--mode--seen-buffers nil
  "Weak table of buffers already considered for automatic labelling.")

(defvar hotdesk--desktop--busy nil
  "Non-nil while `desktop-read' is restoring buffers and their saved labels.")

(defcustom hotdesk-frame-title-format "%s"
  "Format string for frame title, where %s represents the frame's label."
  :type 'string
  :group 'hotdesk)

(defcustom hotdesk-overload-default-keys t
  "When non-nil, reassign buffer navigation keys to hotdesk on mode start."
  :type 'boolean
  :group 'hotdesk)

(defcustom hotdesk-buffer-whitelist
  '("*scratch*" "*Messages*")
  "List of buffer names always included in hotdesk frame buffer lists."
  :type '(repeat string)
  :group 'hotdesk)

(defcustom hotdesk-desktop-directory (locate-user-emacs-file "hotdesk/")
  "Directory containing saved desktops for individual hotdesk labels."
  :type 'directory
  :group 'hotdesk)

(defcustom hotdesk-buffer-deny-label-predicates
  (list
   #'hotdesk--buffer--deny-label-buffer-list-p
   #'hotdesk--buffer--deny-label-internal-buffer-p)
  "List of predicate functions invoked as (PREDICATE BUFFER LABEL).
If any returns non-nil, LABEL will not be assigned to BUFFER.
Add your own functions to customise labelling rules."
  :type '(repeat function)
  :group 'hotdesk)

;;
;;  hotdesk
;;

;;
;;  convenience api
;;
(defalias 'hotdesk-rename   'hotdesk-label-rename)
(defalias 'hotdesk-kill     'hotdesk-label-kill)

;;
;;  legacy aliases for 1.0.0
;;
(defalias 'hotdesk-get-frame-label   'hotdesk-frame-get-label)
(defalias 'hotdesk-set-frame-label   'hotdesk-frame-set-label)
(defalias 'hotdesk-del-frame-label   'hotdesk-frame-del-label)
(defalias 'hotdesk-set-frame-title   'hotdesk-frame-set-title)
(defalias 'hotdesk-get-buffer-labels 'hotdesk-buffer-get-labels)
(defalias 'hotdesk-add-buffer-label  'hotdesk-buffer-add-label)
(defalias 'hotdesk-del-buffer-label  'hotdesk-buffer-del-label)
(defalias 'hotdesk-switch-buffer     'hotdesk-buffer-switch)
(defalias 'hotdesk-show-listing      'hotdesk-listing-show)
(defalias 'hotdesk-start-grid-editor 'hotdesk-grid-editor-start)
(defalias 'hotdesk-start-list-editor 'hotdesk-list-editor-start)
(defalias 'hotdesk-refresh           'hotdesk-mode-refresh)

;;
;;  hotdesk mode
;;
(defvar-keymap hotdesk-list-editor-mode-map
  :doc "Keymap for hotdesk-list-editor-mode."
  :parent tabulated-list-mode-map
  "<SPC>" #'hotdesk-list-editor-toggle-label
  "x"     #'hotdesk-list-editor-toggle-label
  "q"     #'hotdesk-list-editor-quit
  "g"     #'hotdesk-mode-refresh)

(defvar-keymap hotdesk-grid-editor-mode-map
  :doc "Keymap for hotdesk-grid-editor-mode."
  :parent tabulated-list-mode-map
  "m"     #'hotdesk-grid-editor-toggle-mode-column
  "<SPC>" #'hotdesk-grid-editor-toggle-label
  "x"     #'hotdesk-grid-editor-toggle-label
  "RET"   #'hotdesk-grid-editor-visit-buffer
  "q"     #'hotdesk-grid-editor-quit
  "g"     #'hotdesk-mode-refresh)

(defvar-keymap hotdesk-mode-map
  :doc "Keymap for `hotdesk-mode', a global minor mode for per-frame buffer
 groups."
  ;; Do not set :parent for a global minor mode map.
  "C-c C-d ?"   #'hotdesk-frame-get-label
  "C-c C-d !"   #'hotdesk-frame-set-label
  "C-c C-d @"   #'hotdesk-frame-set-title
  "C-c C-d $"   #'hotdesk-frame-del-label
  "C-c C-d C-b" #'hotdesk-listing-show
  "C-c C-d b"   #'hotdesk-buffer-switch
  "C-c C-d g"   #'hotdesk-grid-editor-start
  "C-c C-d l"   #'hotdesk-list-editor-start
  "C-c C-d *"   #'hotdesk-frame-duplicate
  "C-c C-d >"   #'hotdesk-export
  "C-c C-d <"   #'hotdesk-import
  "C-c C-d r"   #'hotdesk-label-rename
  "C-c C-d k"   #'hotdesk-label-kill
  "C-c C-d ="   #'hotdesk-buffer-get-labels
  "C-c C-d +"   #'hotdesk-buffer-add-label
  "C-c C-d -"   #'hotdesk-buffer-del-label)

(defgroup hotdesk nil
  "Frame-centric buffer management for Emacs."
  :prefix "hotdesk-"
  :group 'convenience)

;;
;;  mode functions
;;

;;;###autoload
(define-minor-mode hotdesk-mode
  "Minor mode for assigning buffers to frames via hotdesk labels."
  :lighter " Hotdesk"
  :keymap hotdesk-mode-map
  :global t
  (if hotdesk-mode
      (progn
        (hotdesk--desktop--enable)
        (hotdesk--mode--buffer-hooks-enable)
        (hotdesk--mode--overload-key-bindings-enable)
        (add-hook 'buffer-list-update-hook
                  #'hotdesk--grid-editor--schedule-refresh)
        (add-hook 'hotdesk-grid-editor-mode-hook
                  #'hotdesk--grid-editor--mode-on-start)
        (add-hook 'hotdesk-list-editor-mode-hook
                  #'hotdesk--list-editor--mode-on-start)
        (add-hook 'after-delete-frame-functions
                  #'hotdesk--mode--on-frame-deleted))
    (progn
      (hotdesk--desktop--disable)
      (hotdesk--mode--buffer-hooks-disable)
      (hotdesk--mode--overload-key-bindings-disable)
      (remove-hook 'buffer-list-update-hook
                   #'hotdesk--grid-editor--schedule-refresh)
      (when hotdesk--grid-editor--refresh-timer
        (cancel-timer hotdesk--grid-editor--refresh-timer)
        (setq hotdesk--grid-editor--refresh-timer nil))
      (remove-hook 'hotdesk-grid-editor-mode-hook
                   #'hotdesk--grid-editor--mode-on-start)
      (remove-hook 'hotdesk-list-editor-mode-hook
                   #'hotdesk--list-editor--mode-on-start)
      (remove-hook 'after-delete-frame-functions
                   #'hotdesk--mode--on-frame-deleted))))

(defun hotdesk-mode-refresh (&optional label)
  "Update listing buffer and LABEL related UI buffers."
  (interactive)
  (progn
    (hotdesk--listing--refresh label)
    (let ((list (get-buffer hotdesk--list-editor-name)))
      (when (buffer-live-p list)
        (with-current-buffer list
          (hotdesk--list-editor--refresh))))
    (let ((grid (get-buffer hotdesk--grid-editor-name)))
      (when (buffer-live-p grid)
        (with-current-buffer grid
          (hotdesk--grid-editor--refresh))))))

(defun hotdesk--mode--on-frame-deleted (_frame)
  "Call `hotdesk-mode-refresh' after FRAME is removed from `frame-list'."
  (hotdesk-mode-refresh))

(defun hotdesk--mode--buffer-hooks-enable ()
  "Enable automatic labelling for buffers when mode enabled."
  (unless hotdesk--mode--seen-buffers
    (setq hotdesk--mode--seen-buffers
          (make-hash-table :test #'eq :weakness 'key))
    (dolist (buffer (buffer-list))
      (puthash buffer t hotdesk--mode--seen-buffers)))
  (add-hook 'after-change-major-mode-hook
            #'hotdesk--mode--buffer-mode-change-hook)
  (add-hook 'find-file-hook #'hotdesk--mode--label-new-buffer))

(defun hotdesk--mode--buffer-hooks-disable ()
  "Disable automatic labelling and clear the buffer table."
  (remove-hook 'after-change-major-mode-hook
               #'hotdesk--mode--buffer-mode-change-hook)
  (remove-hook 'find-file-hook #'hotdesk--mode--label-new-buffer)
  (setq hotdesk--mode--seen-buffers nil))

(defun hotdesk--mode--buffer-mode-change-hook ()
  "On major mode change, apply a new non-file buffer's label.

During a file visit, `normal-mode' can run `after-change-major-mode-hook'
before `set-auto-mode' chooses the file's major mode.  Checking label
deny predicates at that point could use `fundamental-mode' and consume
the buffer's only automatic labelling attempt.  For file buffers,
`find-file-hook' makes that decision after Emacs has set the file's mode.

A bare `get-buffer-create' starts a buffer in `fundamental-mode' without
running this hook; allocation and major mode setup are separate."
  (unless buffer-file-name
    (hotdesk--mode--label-new-buffer)))

(defun hotdesk--mode--label-new-buffer ()
  "Consider the current buffer for automatic labelling once, at setup."
  (let ((buffer (current-buffer)))
    (unless (gethash buffer hotdesk--mode--seen-buffers)
      (puthash buffer t hotdesk--mode--seen-buffers)
      (let ((label (hotdesk--frame--get-label (last-nonminibuffer-frame))))
        (when (and label
                   (not hotdesk--desktop--busy)
                   (zerop buffer-display-count)
                   (not (local-variable-p 'hotdesk-tag))
                   (hotdesk--buffer--add-label buffer label))
          (hotdesk-mode-refresh label))))))

(defun hotdesk--mode--overload-key-bindings-enable ()
  "Assume default Emacs keys if `hotdesk-overload-default-keys' not nil."
  (when hotdesk-overload-default-keys
    (global-set-key (kbd "C-x C-b") #'hotdesk-listing-show)
    (global-set-key (kbd "C-x b")   #'hotdesk-buffer-switch)))

(defun hotdesk--mode--overload-key-bindings-disable ()
  "Restore default Emacs keys if `hotdesk-overload-default-keys' not nil."
  (when hotdesk-overload-default-keys
    (global-set-key (kbd "C-x C-b") #'list-buffers)
    (global-set-key (kbd "C-x b")   #'switch-to-buffer)))

(defun hotdesk--mode--format-prefix (format-string &rest args)
  "Format FORMAT-STRING with ARGS and prefix it with \"[hotdesk] \"."
  (apply #'format-message (concat "[hotdesk] " format-string) args))

(defun hotdesk--mode--get-all-user-buffers ()
  "Return the global `buffer-list' filtered for user buffers."
  (seq-filter #'hotdesk--buffer--filter-is-user-buffer-p (buffer-list)))

(defun hotdesk--mode--get-all-labels ()
  "Return a sorted list of unique labels from both frames and buffers."
  (let ((frame-labels
         (delete-dups
          (delq nil (mapcar #'hotdesk--frame--get-label (frame-list)))))
        (buffer-labels
         (delete-dups
          (mapcan (lambda (buffer)
                    (unless (hotdesk--buffer--is-comint-fontification-p buffer)
                      (copy-sequence (hotdesk--buffer--get-labels buffer))))
                  (buffer-list)))))
    (sort (delete-dups (append frame-labels buffer-labels)) #'string-lessp)))

;;
;;  frame functions
;;
(defun hotdesk-frame-get-label ()
  "Identify and display the current frame's label."
  (interactive)
  (message "%S" (hotdesk--frame--get-label (selected-frame))))

(defun hotdesk-frame-set-label ()
  "Set the current frame label, or remove label if user selection is '<none>'.
Input cannot contain spaces.

The label selects the frame's buffer list without changing any buffer labels.
Set the frame title using the new label and switch any open buffer list for
the previous label to the new one."
  (interactive)
  (let* ((frame   (selected-frame))
         (options (append (hotdesk--mode--get-all-labels) '("<none>")))
         (old     (or (hotdesk--frame--get-label frame) "<none>"))
         (prompt  (hotdesk--mode--format-prefix
                   "enter label for this frame [%s] (no spaces): " old))
         (filter  (lambda (str) (not (string-match-p " " str))))
         (minibuffer-allow-text-properties t)
         (new     (completing-read prompt options nil nil nil nil nil filter)))
    (cond

     ((string-empty-p new)
      (message "Labelling skipped."))

     ((and new (string= new "<none>"))
      (hotdesk--frame--del-label frame)
      (message "Label removed from the current frame.")
      (hotdesk-mode-refresh))

     ((and new (not (string-match-p " " new)))
      (unless (equal old new)
        (let* ((label     (intern new))
               (new-title (format hotdesk-frame-title-format label))
               (old-name  (when (not (string= old "<none>"))
                            (hotdesk--listing--get-name old)))
               (new-name  (hotdesk--listing--get-name label)))

          ;; Set the new frame label and title
          (hotdesk--frame--set-label frame label)
          (set-frame-name new-title)

          (when old-name
            ;; Switch open buffer lists to the new label
            (dolist (win (window-list frame))
              (when (string= (buffer-name (window-buffer win)) old-name)
                (set-window-buffer win (get-buffer-create new-name))))

            ;; Kill the old buffer if no longer needed
            (let ((old-buffer (get-buffer old-name)))
              (when (and old-buffer
                         (not (memq old (hotdesk--mode--get-all-labels))))
                (kill-buffer old-buffer))))

          ;; Refresh to reflect the new frame label
          (hotdesk-mode-refresh label)))))))

(defun hotdesk-frame-del-label ()
  "Remove any label assigned to the current frame."
  (interactive)
  (hotdesk--frame--del-label (selected-frame))
  (message "Label removed from the current frame.")
  (hotdesk-mode-refresh))

(defun hotdesk-frame-set-title ()
  "Prompt for a new frame title.
Default to the format given by `hotdesk-frame-title-format'."
  (interactive)
  (let* ((frame         (selected-frame))
         (label         (or (hotdesk--frame--get-label frame) "none"))
         (default-title (format hotdesk-frame-title-format label))
         (new-title  (read-from-minibuffer
                      (hotdesk--mode--format-prefix "enter new frame title: ")
                      default-title)))
    (set-frame-parameter frame 'title new-title)
    (set-frame-name new-title)))

(defun hotdesk-frame-duplicate ()
  "Duplicate the current frame's window layout, label, and title.
The windows in the new frame display the same live buffers.
Return the new frame."
  (interactive)
  (let* ((frame   (selected-frame))
         (label   (hotdesk--frame--get-label frame))
         (name    (frame-parameter frame 'name))
         (graphic (display-graphic-p frame))
         (windows (window-state-get (frame-root-window frame)))
         (duplicate
          (make-frame
           `((terminal . ,(frame-terminal frame))
             (width . ,(frame-width frame))
             (height . ,(frame-height frame))
             ;; Emacs reserves automatic terminal frame names such as F1.
             (name . ,(unless (and (not graphic)
                                   (string-match-p "\\`F[0-9]+\\'" name))
                        name))
             (title . ,(frame-parameter frame 'title))
             (hotdesk-tag . ,label))))
         (restored nil))
    (unwind-protect
        (progn
          (window-state-put windows (frame-root-window duplicate) 'safe)
          (setq restored t))
      (unless restored
        (delete-frame duplicate)))
    (unless graphic
      (select-frame duplicate))
    (hotdesk-mode-refresh label)
    duplicate))

(defun hotdesk--frame--get-label (frame)
  "Return the label currently assigned to FRAME, or nil if none."
  (frame-parameter frame 'hotdesk-tag))

(defun hotdesk--frame--set-label (frame label)
  "Apply LABEL to FRAME."
  (set-frame-parameter frame 'hotdesk-tag label))

(defun hotdesk--frame--del-label (frame)
  "Delete any label assigned to FRAME."
  (modify-frame-parameters frame '((hotdesk-tag . nil))))

(defun hotdesk--frame--init (frame title label)
  "Assign a TITLE and LABEL to FRAME."
  (with-selected-frame frame (set-frame-name title))
  (set-frame-parameter frame 'title title)
  (hotdesk--frame--set-label frame label)
  (hotdesk-mode-refresh))

;;
;;  label functions
;;
(defun hotdesk-label-rename (label new-label)
  "Rename live LABEL to NEW-LABEL on all its buffers and frames.
Preserve other buffer labels.  A frame name or title is updated only if
it equals LABEL formatted with `hotdesk-frame-title-format'.
Keep open buffer lists usable under the destination label.

Both prompts complete existing labels; the destination also accepts a new name.
If NEW-LABEL already exists, ask for confirmation before merging
memberships.  During a merge, buffers denied NEW-LABEL lose LABEL but
remain open with their other labels.  A rename to an unused label
requires all new assignments to be permitted.
Saved desktop files are unaffected."
  (interactive
   (let* ((labels (hotdesk--mode--get-all-labels))
          (current (hotdesk--frame--get-label (selected-frame))))
     (unless labels
       (user-error "%s" (hotdesk--mode--format-prefix "no labels to rename")))
     (let* ((name (completing-read
                   (hotdesk--mode--format-prefix "label to rename: ")
                   labels nil t (and current (symbol-name current))))
            (label (cl-find name labels :key #'symbol-name :test #'equal)))
       (unless label
         (user-error
          "%s" (hotdesk--mode--format-prefix "specify a label to rename")))
       (list label
             (intern (completing-read
                      (format "rename %s to: " name) labels))))))
  (unless (and new-label (symbolp new-label)
               (not (string-empty-p (symbol-name new-label)))
               (not (equal (symbol-name new-label) "<none>"))
               (not (string-match-p "[[:space:]]" (symbol-name new-label))))
    (user-error
     "%s" (hotdesk--mode--format-prefix "specify a new label without spaces")))
  (let* ((labels (hotdesk--mode--get-all-labels))
         (existing
          (if (memq new-label labels)
              new-label
            (cl-find (symbol-name new-label) labels
                     :key #'symbol-name
                     :test #'equal))))
    (unless (memq label labels)
      (user-error "%s" (hotdesk--mode--format-prefix "unknown label %S" label)))
    (unless (eq label existing)
      (when (or (not existing)
                (yes-or-no-p
                 (hotdesk--mode--format-prefix
                  (concat "label %S already exists; merge %S into it?")
                  existing label label existing)))
        (hotdesk--label--rename label (or existing new-label) existing)))))

(defun hotdesk-label-kill (label)
  "Close the buffers and frames for LABEL, prompting for it interactively.
Prefill the minibuffer with the selected frame's label when it has one.
Remove LABEL from each buffer assigned it and kill the buffer if it has
no other labels.  User buffers that did not have LABEL, including
unlabeled buffers, are left alone.  A buffer can remain open if Emacs
declines to kill it or a surviving indirect buffer still uses it.
Comint's input-fontification buffer closes with its owner.

Before removing labels or closing buffers, offer to save modified file
buffers and non-file buffers that opt in via `buffer-offer-save'.
Honor `buffer-save-without-query' for buffers expected to close.
Declining to save discards the changes on close.  Exiting the upfront
save prompts early leaves the workspace open and keeps any saves made.
Skip the running-process confirmation for `shell-mode' buffers.

Close frames labelled LABEL using `delete-frame'.  Open an unlabelled
replacement if closing those frames would leave a non-daemon Emacs
session without a usable frame."
  (interactive
   (let ((labels (hotdesk--mode--get-all-labels))
         (current (when-let
                      ((label (hotdesk--frame--get-label (selected-frame))))
                    (symbol-name label))))
     (unless labels
       (user-error "%s" (hotdesk--mode--format-prefix "no labels to close")))
     (let ((name
            (completing-read
             (hotdesk--mode--format-prefix
              "kill frames and buffers for label: ")
             labels nil t current)))
       (list (unless (string-empty-p name) (intern name))))))
  (unless (and label (symbolp label))
    (user-error "%s" (hotdesk--mode--format-prefix "specify a label to close")))
  (let*
      ((label-buffers
        (seq-filter
         (lambda (buffer)
           (and (hotdesk--buffer--has-label buffer label)
                (not (hotdesk--buffer--is-comint-fontification-p buffer))))
         (buffer-list)))
       (closing (seq-remove
                 (lambda (buffer) (remq label (hotdesk--buffer--get-labels buffer)))
                 label-buffers))
       (save-ticks (hotdesk--buffer--save-before-kill closing))
       (base-buffers nil))
    ;; Remove labels and close indirect buffers before their base buffers.
    (dolist (buffer label-buffers)
      (when (and (buffer-live-p buffer)
                 (hotdesk--buffer--has-label buffer label))
        (hotdesk--buffer--del-label buffer label)
        (when (and (buffer-live-p buffer)
                   (not (hotdesk--buffer--get-labels buffer)))
          (if (buffer-base-buffer buffer)
              (hotdesk--buffer--kill buffer)
            (push buffer base-buffers)))))
    ;; Recheck for user indirect buffers that stayed open before killing a base.
    (dolist (buffer base-buffers)
      (when (and (buffer-live-p buffer)
                 (not (hotdesk--buffer--get-labels buffer))
                 (hotdesk--buffer--is-safe-to-close-p buffer))
        (hotdesk--buffer--kill buffer (alist-get buffer save-ticks)))))
  (let*
      ((frames (frame-list))
       (labelled (seq-filter
                  (lambda (frame) (eq label (hotdesk--frame--get-label frame)))
                  frames)))
    (when (and labelled
               (not (daemonp))
               (not (seq-some
                      (lambda (frame)
                       (and (not (memq frame labelled))
                            (frame-visible-p frame)
                            (not (frame-parent frame))
                            (not (frame-parameter frame 'delete-before))))
                     frames)))
      (make-frame '((hotdesk-tag . nil) (visibility . t) (minibuffer . t)
                    (parent-frame . nil) (delete-before . nil))))
    ;; Close frames that borrow a minibuffer before closing its owner.
    (dolist (frame
             (seq-sort-by
              (lambda (frame)
                (if (eq frame (window-frame (minibuffer-window frame))) 1 0))
              #'< labelled))
      (when (frame-live-p frame)
        (delete-frame frame (daemonp)))))
  (hotdesk-mode-refresh label))

(defun hotdesk--label--rename (label new-label merge)
  "Replace LABEL with NEW-LABEL.
If MERGE is non-nil, remove LABEL even where NEW-LABEL is denied."
  (let* ((buffers
          (seq-filter
           (lambda (buffer)
             (and
              (hotdesk--buffer--has-label buffer label)
              (not (hotdesk--buffer--is-comint-fontification-p buffer))))
           (buffer-list)))
         (frames
          (seq-filter
           (lambda (frame)
             (eq (hotdesk--frame--get-label frame) label))
           (frame-list)))
         (old-title (when frames (format hotdesk-frame-title-format label)))
         (new-title (when frames (format hotdesk-frame-title-format new-label)))
         (listing (get-buffer (hotdesk--listing--get-name label)))
         (listing-name (hotdesk--listing--get-name new-label))
         (destination (get-buffer listing-name))
         (blocked
          (seq-filter
           (lambda (buffer)
             (and (not (hotdesk--buffer--has-label buffer new-label))
                  (not (hotdesk--buffer--allow-label-p buffer new-label))))
           buffers)))
    (when (and blocked (not merge))
      (user-error
       "%s" (hotdesk--mode--format-prefix
             "label %S is denied for buffer %S"
             new-label (buffer-name (car blocked)))))
    (when (and destination
               (not (with-current-buffer destination
                      (derived-mode-p 'Buffer-menu-mode))))
      (user-error
       "%s"
       (hotdesk--mode--format-prefix "buffer %S already exists" listing-name)))
    ;; Emacs reserves automatic names such as F1 on text terminals.
    (when (and new-title
               (let ((case-fold-search nil))
                 (string-match-p "\\`F[0-9]+\\'" new-title))
               (seq-some
                (lambda (frame)
                  (and (not (display-graphic-p frame))
                       (equal (frame-parameter frame 'name) old-title)))
                frames))
      (user-error "%s"
                  (hotdesk--mode--format-prefix
                   "frame name %S is reserved" new-title)))
    (dolist (buffer buffers)
      (let ((labels (hotdesk--buffer--get-labels buffer)))
        (hotdesk--buffer--set-labels
         buffer (if (or (memq new-label labels) (memq buffer blocked))
                    (remq label labels)
                  (cl-substitute new-label label labels :test #'eq)))))
    (dolist (frame frames)
      (hotdesk--frame--set-label frame new-label)
      (when (equal (frame-parameter frame 'name) old-title)
        (set-frame-parameter frame 'name new-title))
      (when (equal (frame-parameter frame 'title) old-title)
        (set-frame-parameter frame 'title new-title)))
    (hotdesk--listing--rename
     (when (and listing
                (with-current-buffer listing
                  (derived-mode-p 'Buffer-menu-mode)))
       listing)
     destination new-label)
    (hotdesk-mode-refresh new-label)
    (when blocked
      (message
       "Merged %S into %S; label %S was denied for: %s"
       label new-label new-label (mapconcat #'buffer-name blocked ", ")))))


(defun hotdesk--label--get-buffers (label)
  "Return user buffers for LABEL and any `hotdesk-buffer-whitelist' buffers.
If LABEL is nil, return the standard buffer list."
  (if label
      (let ((whitelist (mapcar #'get-buffer hotdesk-buffer-whitelist)))
        (seq-filter
         (lambda (buffer)
           (or (memq buffer whitelist)
               (and (hotdesk--buffer--filter-is-user-buffer-p buffer)
                    (hotdesk--buffer--filter-is-label-match-p buffer label))))
         (buffer-list)))
    (buffer-list)))

;;
;;  buffer functions
;;
(defun hotdesk-buffer-get-labels (&optional buffer)
  "Show the labels for BUFFER (defaults to `current-buffer')."
  (interactive)
  (let* ((buffer (or buffer (current-buffer)))
         (labels (hotdesk--buffer--get-labels buffer)))
    (message "%S" labels)))

(defun hotdesk-buffer-add-label ()
  "Append the frame label to the current buffer."
  (interactive)
  (let* ((frame (selected-frame))
         (label (hotdesk--frame--get-label frame)))
    (when label
      (progn
        (hotdesk--buffer--add-label (current-buffer) label)
        (hotdesk-mode-refresh label)
        (message "added label '%s' to %s" label (buffer-name))))))

;;
;;   this should utilise the hotdesk buffer list, not the global one
;;
(defun hotdesk-buffer-del-label ()
  "Remove the frame label from the current buffer."
  (interactive)
  (let* ((frame (selected-frame))
         (label (hotdesk--frame--get-label frame)))
    (when label
      (let* ((buffer (current-buffer))
             (name   (buffer-name buffer)))
        (bury-buffer buffer)
        (switch-to-buffer (hotdesk--buffer--other buffer frame))
        (hotdesk--buffer--del-label buffer label)
        (hotdesk-mode-refresh label)
        (message "removed label '%s' from %s" label name)))))

(defun hotdesk-buffer-switch ()
  "Switch to a user specified buffer (similar to Emacs `switch-to-buffer').
The buffers offerred for selection are restricted to those labelled for
`selected-frame'."
  (interactive)
  (let* ((frame    (selected-frame))
         (label    (hotdesk--frame--get-label frame))
         (current  (current-buffer))
         (buffers  (seq-remove (lambda (b) (eq b current))
                               (hotdesk--label--get-buffers label)))
         (names    (mapcar #'buffer-name buffers))
         (default  (buffer-name (hotdesk--buffer--other current frame)))
         (default? (and (member default names) default))
         (prompt   (if default?
                       (hotdesk--mode--format-prefix
                        "switch to buffer (default %s): " default)
                     (hotdesk--mode--format-prefix "switch to buffer: ")))
         (buf-name (completing-read prompt names
                                    nil  ; predicate
                                    nil  ; require-match
                                    nil nil default)))
    (when buf-name
      (switch-to-buffer buf-name))))

(defun hotdesk--buffer--deny-label-buffer-list-p (buffer _label)
  "Return t if BUFFER is a Buffer List buffer."
  (and (string-match-p "\\*Buffer List:" (buffer-name buffer)) t))

(defun hotdesk--buffer--deny-label-internal-buffer-p (buffer _label)
  "Return t if BUFFER is an internal (not user-facing) buffer."
  (not (hotdesk--buffer--filter-is-user-buffer-p buffer)))

(defun hotdesk--buffer--get-labels (buffer)
  "Return the list of labels assigned to BUFFER, or nil if none."
  (with-current-buffer buffer
    (when (local-variable-p 'hotdesk-tag) hotdesk-tag)))

(defun hotdesk--buffer--set-labels (buffer labels)
  "Set BUFFER's label list to LABELS."
  (with-current-buffer buffer
    (setq-local hotdesk-tag labels)))

(defun hotdesk--buffer--has-label (buffer label)
  "Return t if BUFFER has LABEL among its labels, nil otherwise."
  (memq label (hotdesk--buffer--get-labels buffer)))

(defun hotdesk--buffer--add-label (buffer label)
  "Attempt to append LABEL to BUFFER's label list.
Return non-nil when the label is newly added, nil if it was already
present or denied by `hotdesk-buffer-deny-label-predicates'."
  (when (hotdesk--buffer--allow-label-p buffer label)
    (unless (hotdesk--buffer--has-label buffer label)
      (let ((labels (hotdesk--buffer--get-labels buffer)))
        (hotdesk--buffer--set-labels buffer (cons label labels))
        t))))

(defun hotdesk--buffer--del-label (buffer label)
  "Remove LABEL from BUFFER's label list.
Return non-nil when the label was present and removed, nil otherwise."
  (when (hotdesk--buffer--has-label buffer label)
    (let ((labels (hotdesk--buffer--get-labels buffer)))
      (hotdesk--buffer--set-labels buffer (delq label labels))
      t)))

(defun hotdesk--buffer--is-comint-fontification-p (buffer)
  "Return non-nil if BUFFER is its base buffer's Comint fontification helper."
  (when-let ((base (buffer-base-buffer buffer)))
    (and (fboundp 'comint-indirect-buffer)
         (with-current-buffer base
           (eq buffer (comint-indirect-buffer t))))))

(defun hotdesk--buffer--is-save-candidate-p (buffer closing)
  "Return non-nil if BUFFER can be considered for saving before closing.
CLOSING is the list of buffers scheduled to close.  A user indirect
buffer outside that list keeps BUFFER out of the save prompts."
  (not (seq-some
        (lambda (other)
          (and (eq (buffer-base-buffer other) buffer)
               (not (memq other closing))
               (not (hotdesk--buffer--is-comint-fontification-p other))))
        (buffer-list))))

(defun hotdesk--buffer--is-safe-to-close-p (buffer)
  "Return non-nil if no user indirect buffer still depends on BUFFER.
Check after attempting to close the scheduled indirect buffers."
  (not (seq-some
        (lambda (other)
          (and (eq (buffer-base-buffer other) buffer)
               (not (hotdesk--buffer--is-comint-fontification-p other))))
        (buffer-list))))

(defun hotdesk--buffer--save-for-kill (buffer)
  "Save BUFFER and abort the close if it is still modified."
  (with-current-buffer buffer
    (save-buffer))
  (when (and (buffer-live-p buffer) (buffer-modified-p buffer))
    (user-error "%s" (hotdesk--mode--format-prefix "Buffer %S is still modified"
                                             (buffer-name buffer)))))

(defun hotdesk--buffer--save-before-kill (buffers)
  "Offer to save BUFFERS that are expected to close.
Return an alist of buffers and the modification ticks covered by the
save prompts.  Signal `quit' if the save questions are exited early."
  (let ((closing
         (seq-filter
          (lambda (buffer) (hotdesk--buffer--is-save-candidate-p buffer buffers))
          buffers)))
    (dolist (buffer closing)
      (when (and (buffer-live-p buffer)
                 (buffer-modified-p buffer)
                 (buffer-local-value 'buffer-save-without-query buffer))
        (hotdesk--buffer--save-for-kill buffer)))
    (let ((saveable (files--buffers-needing-to-be-saved
                     (lambda () (memq (current-buffer) closing))))
          (ticks nil)
          (complete nil))
      (map-y-or-n-p
       (lambda (buffer)
         (when (and (buffer-live-p buffer) (buffer-modified-p buffer))
           (setf (alist-get buffer ticks) (buffer-chars-modified-tick buffer))
           (if-let ((file (buffer-file-name buffer)))
               (hotdesk--mode--format-prefix "Save file %s? " file)
             (hotdesk--mode--format-prefix "Save buffer %s? "
                                           (buffer-name buffer)))))
       #'hotdesk--buffer--save-for-kill
       ;; Emacs stops requesting buffers if the user exits the questions early.
       (lambda ()
         (if saveable
             (pop saveable)
           (setq complete t)
           nil))
       '("buffer" "buffers" "save"))
      (unless complete (signal 'quit nil))
      ticks)))

(defun hotdesk--buffer--kill (buffer &optional save-tick)
  "Kill BUFFER, skipping shell process queries.
Skip a second save prompt if BUFFER's text still matches SAVE-TICK
from the save round.  Recheck opted-in non-file buffers with later edits."
  ;; Emacs's kill-time save prompt only handles file-visiting buffers.
  (when (and (not (buffer-file-name buffer))
             (not (buffer-base-buffer buffer))
             (buffer-modified-p buffer)
             (not (eql save-tick (buffer-chars-modified-tick buffer)))
             (or (buffer-local-value 'buffer-offer-save buffer)
                 (buffer-local-value 'buffer-save-without-query buffer)))
    (hotdesk--buffer--save-before-kill (list buffer)))
  (when (buffer-live-p buffer)
    (let* ((shell-proc (with-current-buffer buffer
                         (and (derived-mode-p 'shell-mode)
                              (get-buffer-process buffer))))
           (will-ask (and shell-proc (process-query-on-exit-flag shell-proc)))
           (ask-save (symbol-function 'kill-buffer--possibly-save)))
      (unwind-protect
          (progn
            (when will-ask (set-process-query-on-exit-flag shell-proc nil))
            (cl-letf
                (((symbol-function 'kill-buffer--possibly-save)
                  (lambda (target)
                    (or
                     (and (eq target buffer)
                          (eql save-tick (buffer-chars-modified-tick target)))
                     (funcall ask-save target)))))
              (kill-buffer buffer)))
        (when will-ask (set-process-query-on-exit-flag shell-proc will-ask))))))

(defun hotdesk--buffer--allow-label-p (buffer label)
  "Return non-nil if all predicates permit assignment of LABEL to BUFFER.
Predicates are defined in `hotdesk-buffer-deny-label-predicates'."
  (catch 'blocked
    (dolist (pred hotdesk-buffer-deny-label-predicates)
      (when (functionp pred)
        (condition-case err
            (when (funcall pred buffer label)
              (throw 'blocked nil))
          (error (message "%s" (hotdesk--mode--format-prefix
                                "Label predicate failed: %s"
                                (error-message-string err)))))))
    t))

(defun hotdesk--buffer--other (buffer frame)
  "Return most recent buffer other than BUFFER in FRAME, as per `other-buffer'."
  (other-buffer buffer t frame))

(defun hotdesk--buffer--filter-is-user-buffer-p (buffer)
  "Return non-nil if BUFFER is a user-facing buffer."
  (not (or (string-prefix-p " " (buffer-name buffer))
           (hotdesk--buffer--is-comint-fontification-p buffer))))

(defun hotdesk--buffer--filter-is-label-match-p (buffer label)
  "Return t if BUFFER has a LABEL matching the current frame.
Returns nil for unmatched (and unlabelled) buffers."
  (hotdesk--buffer--has-label buffer label))

;;
;;  listing functions (as in the list of buffers for a frame)
;;
(defun hotdesk-listing-show ()
  "Display or refresh the current frame-specific buffer list."
  (interactive)
  (let ((frame (selected-frame)))
    (if (frame-live-p frame)
        (let ((buffer (hotdesk--listing--get-buffer-create
                       (hotdesk--frame--get-label frame))))
          (display-buffer buffer '(display-buffer-pop-up-window)))
      (message "%s" (hotdesk--mode--format-prefix
                     "The frame is invalid or has been deleted.")))))

(defun hotdesk--listing--get-name (label)
  "Generate the shared buffer list name for LABEL."
  (format "*Buffer List: %s*" label))

(defun hotdesk--listing--get-buffer-create (label)
  "Prepare and return the buffer list for LABEL.
If LABEL is nil, use the standard buffer list.
Overloads Emacs `get-buffer-create' and renames the buffer for LABEL.
Set the local `revert-buffer-function' to ensure scoped updates, required
every invocation because Emacs `get-buffer-create' internals reset this to
 `tabulated-list-revert'."
  (if label
      (let* ((newname     (hotdesk--listing--get-name label))
             (original-fn (symbol-function 'get-buffer-create)))
        (cl-letf (((symbol-function 'get-buffer-create)
                   (lambda (name &rest rest)
                     (if (string= name "*Buffer List*")
                         (apply original-fn newname rest)
                       (apply original-fn name rest)))))
          (let ((buffer (list-buffers-noselect
                         nil
                         (lambda () (hotdesk--label--get-buffers label)))))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (setq-local
                 revert-buffer-function
                 (lambda (&rest _)
                   (hotdesk--listing--rebuild label (current-buffer)))))
              buffer))))
    (list-buffers-noselect nil nil)))

(defun hotdesk--listing--rename (source destination label)
  "Keep listings open under LABEL after a rename or merge.
When both SOURCE and DESTINATION exist, use the destination list in
windows that showed the source list.  Preserve the source buffer if
it was modified or has dependent indirect buffers."
  (when source
    (if destination
        (progn
          (dolist (window (get-buffer-window-list source nil t))
            (let ((dedicated (window-dedicated-p window)))
              (unwind-protect
                  (progn
                    (set-window-dedicated-p window nil)
                    (set-window-buffer window destination))
                (set-window-dedicated-p window dedicated))))
          (when (and (not (buffer-modified-p source))
                     (hotdesk--buffer--is-safe-to-close-p source))
            (kill-buffer source)))
      (with-current-buffer source
        (rename-buffer (hotdesk--listing--get-name label)))))
  (when (or source destination)
    (hotdesk--listing--get-buffer-create label)))

(defun hotdesk--listing--rebuild (label buffer)
  "Reinitialise the contents of BUFFER to match the buffer list for LABEL."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (tabulated-list-init-header)
      (hotdesk--listing--get-buffer-create label)
      (tabulated-list-print t t))))

(defun hotdesk--listing--refresh (&optional label)
  "Refresh the visible listing windows (buffer lists) for LABEL frames.
If LABEL is nil, refresh listings on all frames."
  (let ((labels (if (null label) (hotdesk--mode--get-all-labels) (list label))))
    (dolist (frame (frame-list))
      (let ((label (hotdesk--frame--get-label frame)))
        (when (or (null labels) (memq label labels))
          (let ((win (get-buffer-window
                      (hotdesk--listing--get-name label) frame)))
            (when win
              (with-selected-window win
                (hotdesk--listing--rebuild label (window-buffer win))))))))))

;;
;;  desktop integration
;;
(defun hotdesk--desktop--save-shell-buffer (directory)
  "Return the shell's working directory for a desktop saved in DIRECTORY."
  (list :dir (desktop-file-name default-directory directory)))

(defun hotdesk--desktop--restore-shell-buffer (_file name misc)
  "Restore shell buffer NAME in the working directory saved in MISC.
Reuse an existing shell buffer, and skip names in use by other buffers.
Start a new shell process only when the saved directory is available."
  (if-let ((buffer (get-buffer name)))
      (when (eq (buffer-local-value 'major-mode buffer) 'shell-mode) buffer)
    (when-let* ((directory (plist-get misc :dir))
                ((stringp directory))
                (default-directory
                 (file-name-as-directory
                  (expand-file-name directory desktop-dirname)))
                ((file-directory-p default-directory)))
      (let ((buffer (generate-new-buffer name))
            (restored nil))
        (unwind-protect
            (setq restored (save-window-excursion (shell buffer)))
          (unless restored
            (when-let ((process (get-buffer-process buffer)))
              (set-process-query-on-exit-flag process nil))
            (kill-buffer buffer)))))))

(defun hotdesk--desktop--setup-shell-buffer ()
  "Enable desktop saving for a shell buffer without a custom save setting.
Only install the saver when hotdesk's handler will read its data."
  (when (and (eq major-mode 'shell-mode)
             (eq (cdr (assq 'shell-mode desktop-buffer-mode-handlers))
                 #'hotdesk--desktop--restore-shell-buffer)
             (not (local-variable-p 'desktop-save-buffer))
             (not desktop-save-buffer))
    (setq-local desktop-save-buffer #'hotdesk--desktop--save-shell-buffer)))

(defun hotdesk--desktop--disable-labelling (restore &rest args)
  "Call desktop RESTORE with ARGS, preserving its label assignments."
  (let ((hotdesk--desktop--busy t))
    (apply restore args)))

(defun hotdesk--desktop--filter-frame-name (parameter
                                            _filtered parameters _saving)
  "Keep the frame name in PARAMETER unless it is reserved on a terminal.
Use PARAMETERS to distinguish graphical frames from terminal frames.
Emacs rejects names like F1 when setting the name of a terminal frame."
  (let ((name (cdr parameter))
        (case-fold-search nil))
    (not (and (stringp name)
              (string-match-p "\\`F[0-9]+\\'" name)
              (or (frameset-switch-to-tty-p parameters)
                  (and (not (alist-get 'display parameters))
                       (not (frameset-switch-to-gui-p parameters))))))))

(defun hotdesk--desktop--frame-filters ()
  "Return desktop frame filters that keep frame names by default.
Replace the inherited `name' exclusion without changing custom filters."
  (let ((rule (assq 'name frameset-filter-alist)))
    (if (or (not rule)
            (and (eq (cdr rule) :never)
                 (eq rule (assq 'name frameset-persistent-filter-alist))))
        (cons '(name . hotdesk--desktop--filter-frame-name)
              frameset-filter-alist)
      frameset-filter-alist)))

(defun hotdesk--desktop--with-frame-filters (function &rest args)
  "Call desktop FUNCTION with ARGS using hotdesk's frame filters."
  (let ((frameset-filter-alist (hotdesk--desktop--frame-filters)))
    (apply function args)))

(defun hotdesk--desktop--enable ()
  "Enable desktop label, frame name, and shell persistence for `hotdesk-mode'."
  (when (fboundp 'desktop-read)
    (advice-add 'desktop-read
                :around #'hotdesk--desktop--disable-labelling)
    (advice-add 'desktop-create-buffer
                 :around #'hotdesk--desktop--disable-labelling))
  (advice-add 'desktop-save-frameset
              :around #'hotdesk--desktop--with-frame-filters)
  (advice-add 'desktop-restore-frameset
              :around #'hotdesk--desktop--with-frame-filters)
  (when (boundp 'desktop-locals-to-save)
    (unless (memq 'hotdesk-tag desktop-locals-to-save)
      (add-to-list 'desktop-locals-to-save 'hotdesk-tag)))
  (unless (assq 'shell-mode desktop-buffer-mode-handlers)
    (push '(shell-mode . hotdesk--desktop--restore-shell-buffer)
          desktop-buffer-mode-handlers))
  (add-hook 'shell-mode-hook #'hotdesk--desktop--setup-shell-buffer 90)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (hotdesk--desktop--setup-shell-buffer))))

(defun hotdesk--desktop--disable ()
  "Disable the desktop integration installed by `hotdesk-mode'."
  (when (fboundp 'desktop-read)
    (advice-remove 'desktop-read
                   #'hotdesk--desktop--disable-labelling)
    (advice-remove 'desktop-create-buffer
                    #'hotdesk--desktop--disable-labelling))
  (advice-remove 'desktop-save-frameset
                 #'hotdesk--desktop--with-frame-filters)
  (advice-remove 'desktop-restore-frameset
                 #'hotdesk--desktop--with-frame-filters)
  (when (boundp 'desktop-locals-to-save)
    (setq desktop-locals-to-save
          (remove 'hotdesk-tag desktop-locals-to-save)))
  (remove-hook 'shell-mode-hook #'hotdesk--desktop--setup-shell-buffer)
  (setq desktop-buffer-mode-handlers
        (remove '(shell-mode . hotdesk--desktop--restore-shell-buffer)
                desktop-buffer-mode-handlers))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (eq desktop-save-buffer #'hotdesk--desktop--save-shell-buffer)
        (kill-local-variable 'desktop-save-buffer)))))

;;
;;  persistence functions for import/export
;;
(defun hotdesk--persistence--is-valid-file-name-p (name)
  "Return non-nil if NAME can be used as a desktop filename stem."
  (let ((case-fold-search nil))
    (and (not (string= name "nil"))
         (string-match-p "\\`[a-z0-9_-]+\\'" name)
         ;; Windows reserves device names even with a file extension.
         (not
          (and (memq system-type '(windows-nt cygwin))
               (string-match-p
                "\\`\\(?:con\\|prn\\|aux\\|nul\\|com[1-9]\\|lpt[1-9]\\)\\'"
                name))))))

(defun hotdesk--persistence--get-filename (label)
  "Return the native desktop file name for LABEL."
  (let ((name (symbol-name label)))
    (unless (hotdesk--persistence--is-valid-file-name-p name)
      (user-error "%s" (hotdesk--mode--format-prefix
                        "Invalid desktop label %S; see `hotdesk-export'" name)))
    (expand-file-name (concat name ".desktop") hotdesk-desktop-directory)))

(defun hotdesk--persistence--get-folder-labels ()
  "Return the names of the labels with saved desktops."
  (when (file-directory-p hotdesk-desktop-directory)
    (let ((case-fold-search nil))
      (sort
       (delq nil
             (mapcar
              (lambda (file)
                (let ((name (file-name-base file)))
                  (when
                      (and (hotdesk--persistence--is-valid-file-name-p name)
                           (file-regular-p file))
                    name)))
              (directory-files hotdesk-desktop-directory t "\\.desktop\\'")))
       #'string-lessp))))

(defun hotdesk--persistence--is-qualified-frame-p (frame label)
  "Return non-nil if FRAME participates in the desktop for LABEL."
  (and (eq label (hotdesk--frame--get-label frame))
       (not (frame-parameter frame 'desktop-dont-save))))

(defun hotdesk--persistence--export-frame-filters ()
  "Return desktop frame filters that preserve names and the hotdesk label."
  (cons '(hotdesk-tag . nil) (hotdesk--desktop--frame-filters)))

(defun hotdesk--persistence--import-frame-filters ()
  "Return frame filters that retain names, apply labels, and omit environment."
  (append '((hotdesk-tag . nil) (environment . :never))
          (hotdesk--desktop--frame-filters)))

;;
;;  export functions
;;
(defun hotdesk-export (&optional label)
  "Save LABEL's buffers and frames, defaulting to the selected frame's label.
Interactively, prefill the minibuffer with that frame's label if it has one.
Save its frames, window layouts, and desktop-saveable tagged buffers.
Write LABEL.desktop to `hotdesk-desktop-directory'.  Save only LABEL
on each frame and buffer so `desktop-read' can restore it.
Use ASCII lowercase letters, digits, hyphens or underscores.  The
name \"nil\" and Windows device names on Windows are reserved."
  (interactive
   (let ((labels (hotdesk--mode--get-all-labels))
         (current (when-let
                      ((label (hotdesk--frame--get-label (selected-frame))))
                    (symbol-name label))))
     (unless labels
       (user-error "%s" (hotdesk--mode--format-prefix "No labels to save")))
     (list (intern (completing-read
                     (hotdesk--mode--format-prefix
                      "save label to desktop file (<TAB> for options): ")
                     labels nil t current)))))
  (setq label (or label (hotdesk--frame--get-label (selected-frame))))
  (unless label
    (user-error "%s" (hotdesk--mode--format-prefix "No label to save")))
  (let* ((file (hotdesk--persistence--get-filename label))
         (directory (file-name-directory file))
         (frames (seq-filter
                  (lambda (frame)
                    (hotdesk--persistence--is-qualified-frame-p frame label))
                  (frame-list)))
         (tagged (seq-filter
                  (lambda (buffer)
                    (hotdesk--buffer--has-label buffer label))
                  (hotdesk--mode--get-all-user-buffers))))
    (unless (or (and desktop-restore-frames frames) tagged)
      (user-error "%s" (hotdesk--mode--format-prefix
                        "No frames or saveable buffers for label %s" label)))
    (make-directory directory t)
    (hotdesk--export--verify-file-writable file label)
    (let* ((temp (make-temp-file (expand-file-name ".hotdesk-" directory)))
           (desktop-base-file-name (file-name-nondirectory temp))
           (desktop-base-lock-name (concat desktop-base-file-name ".lock"))
           (desktop-dirname directory)
           (desktop-file-modtime
            (file-attribute-modification-time (file-attributes temp)))
           (desktop-file-checksum nil)
           (desktop-io-file-version desktop-native-file-version)
           (desktop-saved-frameset nil)
           ;; normal `desktop-read' resolves local paths from its current buffer
           (desktop-file-name-format (if (eq desktop-file-name-format 'local)
                                         'absolute desktop-file-name-format))
           (buffer-info (symbol-function 'desktop-buffer-info))
           (save-buffer-p (symbol-function 'desktop-save-buffer-p))
           (saved-frames nil)
           (saved-buffers nil))
      (unwind-protect
          (progn
            (cl-letf
                (((symbol-function 'desktop-save-frameset)
                  (lambda ()
                    (setq
                     desktop-saved-frameset
                     (when (and desktop-restore-frames frames)
                       (frameset-save
                        frames
                        :app 'hotdesk
                        :filters (hotdesk--persistence--export-frame-filters)))
                     saved-frames desktop-saved-frameset)))
                 ((symbol-function 'desktop-buffer-info)
                  (lambda (buffer)
                    ;; do not call desktop save handlers for other labels
                    (when (memq buffer tagged)
                      (let ((info (save-current-buffer
                                    (funcall buffer-info buffer))))
                        ;; use the actual name that the frameset refers to
                        (setcar info nil)
                        (setf (nth 9 info)
                              (cons (list 'hotdesk-tag label)
                                    (delq 'hotdesk-tag
                                          (assq-delete-all 'hotdesk-tag
                                                           (nth 9 info)))))
                        info))))
                 ((symbol-function 'desktop-save-buffer-p)
                  (lambda (&rest info)
                    (when (and info (apply save-buffer-p info))
                      (setq saved-buffers t)))))
              (desktop-save directory t))
            (unless (or saved-frames saved-buffers)
              (user-error
               "%s" (hotdesk--mode--format-prefix
                     "No frames or saveable buffers for label %s" label)))
            (hotdesk--export--verify-file-writable file label)
            (rename-file temp file t))
        (when (file-exists-p temp) (delete-file temp))))
    (message "Saved desktop for %s" label)))

(defun hotdesk--export--verify-file-writable (file label)
  "Check that FILE is available for saving LABEL."
  (when (or (file-exists-p (concat file ".lock"))
            (and desktop-dirname (equal file (desktop-full-file-name))
                 (desktop-owner)))
    (user-error
     "%s" (hotdesk--mode--format-prefix "desktop for %s is locked" label)))
  (when (and (file-exists-p file) (not (file-regular-p file)))
    (user-error
     "%s" (hotdesk--mode--format-prefix
           "desktop path is not a regular file: %s" file))))

;;
;;  import functions
;;
(defun hotdesk-import (label &optional as)
  "Load the desktop saved for LABEL into the current Emacs session.
Interactively, prefill the minibuffer with the selected frame's label.
Use AS, if non-nil, as the label for imported buffers and frames.
Reuse eligible frames with the destination label or create new ones.
Ignore labels stored in the file and preserve existing buffer labels."
  (interactive
   (let ((labels (hotdesk--persistence--get-folder-labels))
         (current (when-let
                      ((label (hotdesk--frame--get-label (selected-frame))))
                    (symbol-name label))))
     (unless labels
       (user-error "%s" (hotdesk--mode--format-prefix "No saved desktops")))
     (list
      (intern (completing-read
                (hotdesk--mode--format-prefix "restore desktop label: ")
                labels nil t current)))))
  (unless (symbolp as)
    (user-error
     "%s" (hotdesk--mode--format-prefix "Destination label must be a symbol")))
  (let* ((import-label            (or as label))
         (file                    (hotdesk--persistence--get-filename label))
         (desktop-dirname         (file-name-directory file))
         (desktop-file-modtime    (when (file-regular-p file)
                                    (file-attribute-modification-time
                                     (file-attributes file))))
         (desktop-io-file-version nil)
         (desktop-delay-hook      nil)
         (names                   (make-hash-table :test #'equal))
         (listing                 (hotdesk--listing--get-name import-label)))
    (unless desktop-file-modtime
      (user-error "%s" (hotdesk--mode--format-prefix
                        "No saved desktop for %s" label)))
    (pcase-let
        ((`(,frameset ,buffers) (hotdesk--import--read file label names)))
      (dolist (name hotdesk-buffer-whitelist)
        (when (get-buffer name) (puthash name name names)))
      (let ((missing (hotdesk--import--restore-buffers
                      buffers import-label names))
            (desktop-saved-frameset frameset))
        (when (desktop-restoring-frameset-p)
          (hotdesk--import--restore-frames frameset import-label names listing))
        (hotdesk-mode-refresh import-label)
        (if missing
            (message "Restored desktop for %s; skipped: %s"
                     import-label (mapconcat #'identity missing ", "))
          (message "Restored desktop for %s" import-label))))))

(defun hotdesk--import--decode-form (form names)
  "Decode a desktop value FORM without evaluating lisp code.
Resolve marker targets through the buffer name table NAMES after reopening."
  (pcase form
    ((or 'nil 't (pred keywordp) (pred numberp) (pred stringp)
         (pred vectorp) (pred recordp)) form)
    (`(quote ,value) value)
    (`(,(and constructor (or 'list 'desktop-list* 'vector 'record)) . ,args)
     (apply constructor
            (mapcar (lambda (arg) (hotdesk--import--decode-form arg names)) args)))
    (`(symbol-function ',(and name (pred symbolp)))
     (let ((function (symbol-function name)))
       (unless (or (null function) (subrp function))
         (user-error "%s" (hotdesk--mode--format-prefix
                           "Unsupported desktop function: %s" name)))
       function))
    (`(let ((mk (make-marker)))
        (add-hook 'desktop-delay-hook
                  (lambda () (set-marker mk ,position (get-buffer ,buffer))))
        mk)
     (let ((marker (make-marker)))
       (when (and (integerp position) (stringp buffer))
         (add-hook 'desktop-delay-hook
                   (lambda ()
                     (when-let* ((target (gethash buffer names))
                                 (live (get-buffer target)))
                       (set-marker marker position live)))))
       marker))
    (_ (user-error "%s"
                   (hotdesk--mode--format-prefix
                    "Unsupported desktop value: %S"
                    (if (consp form) (car form) form))))))

(defun hotdesk--import--read (file label names)
  "Read FILE for LABEL and return its frameset and buffer records.
Ignore session globals and other top-level forms.
Use NAMES to look up buffers referenced by saved markers."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-emacs))
      (insert-file-contents file))
    (let (frameset buffers)
      (with-syntax-table emacs-lisp-mode-syntax-table
        (while (progn (forward-comment (point-max)) (not (eobp)))
          (pcase (read (current-buffer))
            (`(setq desktop-saved-frameset ,value)
             (setq frameset (hotdesk--import--decode-form value names)))
            (`(,(or 'desktop-create-buffer 'desktop-append-buffer-args)
               ,(and version (pred integerp)) . ,args)
             (push (cons version
                         (mapcar (lambda (arg)
                                   (hotdesk--import--decode-form arg names))
                                 args))
                   buffers)))))
      (unless (and (or (null frameset) (frameset-valid-p frameset))
                   (or frameset buffers))
        (user-error "%s" (hotdesk--mode--format-prefix
                          "Invalid desktop for %s" label)))
      (dolist (record buffers)
        (let ((point (nth 5 record)))
          ;; `desktop-create-buffer' also accepts executable point forms.
          (unless (and (stringp (nth 2 record))
                       (or (null point) (integerp point)))
            (user-error "%s" (hotdesk--mode--format-prefix
                              "Invalid saved buffer in desktop for %s" label))))
        ;; Apply membership through hotdesk's normal label rules on restore.
        (setf (nth 9 record)
              (delq 'hotdesk-tag
                    (assq-delete-all 'hotdesk-tag (nth 9 record)))))
      (list frameset (nreverse buffers)))))

(defun hotdesk--import--restore-buffer (info version label)
  "Restore a buffer from desktop INFO and VERSION and give it LABEL."
  (let* ((filename (nth 0 info))
         (name (nth 1 info))
         (mode (nth 2 info))
         (named (get-buffer name))
         (buffer (cond
                  (filename
                   (or (find-buffer-visiting (expand-file-name filename))
                       (apply #'desktop-create-buffer version info)))
                  ((eq mode 'dired-mode)
                   (or (when-let ((directory (car (nth 7 info))))
                         (dired-find-buffer-nocreate
                          (if (consp directory) (car directory) directory)))
                       (apply #'desktop-create-buffer version info)))
                  ((not named) (apply #'desktop-create-buffer version info))
                  ((and (not (buffer-file-name named))
                        (eq mode (buffer-local-value 'major-mode named)))
                   named))))
    (when (buffer-live-p buffer)
      (unless (hotdesk--buffer--has-label buffer label)
        (when (hotdesk--buffer--allow-label-p buffer label)
          (hotdesk--buffer--set-labels
           buffer (cons label (hotdesk--buffer--get-labels buffer)))))
      (buffer-name buffer))))

(defun hotdesk--import--restore-buffers (buffers label names)
  "Restore desktop BUFFERS with LABEL and record their NAMES.
Return the names of buffers that could not be restored."
  (let ((buffer-hook-enabled
         (memq #'hotdesk--mode--buffer-mode-change-hook
               (default-value 'after-change-major-mode-hook)))
        missing)
    (when buffer-hook-enabled (hotdesk--mode--buffer-hooks-disable))
    (unwind-protect
        (save-window-excursion
          (let ((default-directory desktop-dirname))
            ;; These bindings are normally provided by `desktop-read'.
            (cl-progv '(desktop-first-buffer desktop-buffer-ok-count
                        desktop-buffer-fail-count)
                '(nil 0 0)
              (dolist (record buffers)
                (let* ((name (nth 2 record))
                       (restored
                        (condition-case-unless-debug err
                            (hotdesk--import--restore-buffer
                             (cdr record) (car record) label)
                          (error
                           (message "%s"
                                    (hotdesk--mode--format-prefix
                                     "%s: %s" name (error-message-string err)))
                           nil))))
                  (if restored
                      (puthash name restored names)
                    (push name missing))))
              (run-hooks 'desktop-delay-hook))))
      (when buffer-hook-enabled (hotdesk--mode--buffer-hooks-enable)))
    (nreverse missing)))

(defun hotdesk--import--restore-window-state (state names listing)
  "Map buffer names in window STATE through NAMES, falling back to *scratch*.
Recreate the generated LISTING buffer if shown in the layout."
  (dolist (entry (cdr state))
    (pcase (car entry)
      ((or 'leaf 'hc 'vc)
       (hotdesk--import--restore-window-state entry names listing))
      ('buffer
       (let* ((saved-name (cadr entry))
              (name (or (gethash saved-name names)
                        ;; a renamed desktop may contain an old listing name.
                        (when (and (stringp saved-name)
                                   (string-prefix-p "*Buffer List: " saved-name)
                                   (string-suffix-p "*" saved-name))
                          listing))))
         (cond ((equal name listing) (get-buffer-create listing))
               ((not name)
                (setq name "*scratch*")
                (let ((start (with-current-buffer (get-buffer-create name)
                               (point-min))))
                  (setf (alist-get 'start (cddr entry)) start
                        (alist-get 'point (cddr entry)) start
                        (alist-get 'dedicated (cddr entry)) nil))))
         (setcar (cdr entry) name)))
      ('next-buffers
       (setcdr entry (delq nil (mapcar (lambda (name) (gethash name names))
                                       (cdr entry)))))
      ('prev-buffers
       (setcdr entry (delq nil
                           (mapcar
                            (lambda (previous)
                              (let ((name (gethash (car previous) names)))
                                (when name (cons name (cdr previous)))))
                            (cdr entry))))))))

(defun hotdesk--import--avoid-frame-id-conflicts (frameset label)
  "Give FRAMESET fresh IDs where an ineligible frame already owns them.
Preserve relationships between states within the saved desktop for LABEL."
  (let ((states (frameset-states frameset))
        (frames (frame-list))
        replacements)
    ;; Frameset would otherwise clear the ID of the live frame on a collision.
    (dolist (state states)
      (when-let* ((id (frameset-cfg-id (car state)))
                  (frame (frameset-frame-with-id id frames)))
        (unless (hotdesk--persistence--is-qualified-frame-p frame label)
          (push (cons id (format "%s-%s" id (gensym "hotdesk")))
                replacements))))
    (when replacements
      (dolist (state states)
        (dolist (parameter (car state))
          (pcase (car parameter)
            ('frameset--mini
             (when-let ((id (cdr (assoc (cddr parameter) replacements))))
               (setcdr (cdr parameter) id)))
            ((or 'frameset--id 'frameset--parent-frame
                 'frameset--delete-before 'frameset--mouse-wheel-frame)
             (when-let ((id (cdr (assoc (cdr parameter) replacements))))
               (setcdr parameter id)))))))))

(defun hotdesk--import--restore-frames (frameset label names listing)
  "Restore FRAMESET for LABEL using buffer NAMES and the generated LISTING."
  (hotdesk--import--avoid-frame-id-conflicts frameset label)
  (puthash listing listing names)
  (dolist (state (frameset-states frameset))
    (setf (alist-get 'hotdesk-tag (car state)) label)
    (hotdesk--import--restore-window-state (cddr state) names listing)
    (when-let ((layout (alist-get 'window-state (car state))))
      (hotdesk--import--restore-window-state (cdr layout) names listing))
    (dolist (tab (alist-get 'tabs (car state)))
      (when-let ((layout (and (consp tab) (alist-get 'ws (cdr tab)))))
        (hotdesk--import--restore-window-state (cdr layout) names listing))))
  (let ((default-minibuffer-frame default-minibuffer-frame)
        restored)
    (frameset-restore
     frameset
     :reuse-frames   (lambda (frame)
                       (hotdesk--persistence--is-qualified-frame-p frame label))
     :filters        (hotdesk--persistence--import-frame-filters)
     :cleanup-frames (lambda (frame action)
                       (when (and (memq action '(:created :reused))
                                  (eq label (hotdesk--frame--get-label frame)))
                         (push frame restored)))
     :force-display  desktop-restore-in-current-display
     :force-onscreen (and desktop-restore-forces-onscreen (display-graphic-p)))
    (when (and restored (not (memq (selected-frame) restored)))
      (select-frame-set-input-focus (or (seq-find #'frame-visible-p restored)
                                        (car restored))))
    ;; The listing may only be displayed when the user switches tabs.
    (when (and restored (get-buffer listing))
      (hotdesk--listing--get-buffer-create label))))

;;
;;  grid editor
;;
(defvar hotdesk--grid-editor-show-mode-column nil
  "Indicates whether the grid editor should show the major mode column.")

(defun hotdesk-grid-editor-start ()
  "Display a global interactive buffer-to-frame-label assignment grid."
  (interactive)
  (let ((buffer (get-buffer-create hotdesk--grid-editor-name)))
    (with-current-buffer buffer
      (hotdesk-grid-editor-mode))
    (pop-to-buffer buffer)))

(defun hotdesk-grid-editor-toggle-mode-column ()
  "Toggle the visibility of the major mode column in the grid editor."
  (interactive)
  (setq hotdesk--grid-editor-show-mode-column
        (not hotdesk--grid-editor-show-mode-column))
  (hotdesk-mode-refresh))

(defun hotdesk-grid-editor-visit-buffer ()
  "Open the buffer at point in another window."
  (interactive)
  (when-let ((buffer (tabulated-list-get-id)))
    (when (buffer-live-p buffer)
      (switch-to-buffer-other-window buffer))))

(defun hotdesk-grid-editor-toggle-label ()
  "Toggle assignment between the buffer and label identified by point."
  (interactive)
  (let* ((grid   (selected-window))
         (buffer (tabulated-list-get-id))
         (label  (or (get-text-property (point) 'hotdesk-label)
                     (get-text-property (1- (point)) 'hotdesk-label))))
    (when (and buffer label)
      (when (hotdesk--buffer--allow-label-p buffer label)
        (if (hotdesk--buffer--has-label buffer label)
            (hotdesk--buffer--del-label buffer label)
          (hotdesk--buffer--add-label buffer label))
        (hotdesk-mode-refresh label)
        (select-window grid)))))

(defun hotdesk-grid-editor-quit ()
  "Quit the hotdesk grid editor by killing its buffer."
  (interactive)
  (let ((buffer (get-buffer hotdesk--grid-editor-name)))
    (when (and buffer
               (with-current-buffer buffer
                 (eq major-mode 'hotdesk-grid-editor-mode)))
      (kill-buffer buffer))))

(defun hotdesk--grid-editor--schedule-refresh ()
  "Queue a buffer list check for the visible grid editor."
  (when (and (not hotdesk--grid-editor--refresh-timer)
             (get-buffer-window hotdesk--grid-editor-name 'visible))
    (setq hotdesk--grid-editor--refresh-timer
          (run-at-time
           0 nil
           #'hotdesk--grid-editor--refresh-if-buffer-list-changed))))

(defun hotdesk--grid-editor--mode-on-start ()
  "Update minor mode line for hotdesk in grid editor."
  (setq-local minor-mode-alist
              (assq-delete-all 'hotdesk-mode minor-mode-alist)))

(defun hotdesk--grid-editor--calculate-label-counts ()
  "Calculate the number of frames using each label."
  (mapcar (lambda (label)
            (cons label
                  (length (cl-remove-if-not
                           (lambda (frame)
                             (eq (hotdesk--frame--get-label frame) label))
                           (frame-list)))))
          (hotdesk--mode--get-all-labels)))

(defun hotdesk--grid-editor--heading (label count)
  "Format a column heading with LABEL and its COUNT."
  (format "[%d]%s" count (symbol-name label)))

(defun hotdesk--grid-editor--setup-columns ()
  "Setup tabulated list columns sized according to label length.
Optionally include a column for major modes if enabled."
  (let* ((labels  (hotdesk--grid-editor--calculate-label-counts))
         (columns (vconcat
                   (vector (list "Buffer" 35 t))
                   (when hotdesk--grid-editor-show-mode-column
                     (vector (list "Major Mode" 30 t)))
                   (cl-mapcar
                    (lambda (label-count)
                      (let* ((label (car label-count))
                             (count (cdr label-count))
                             (name  (hotdesk--grid-editor--heading label count))
                             (width (string-width name)))
                        (list name width t :pad-right 1)))
                    labels))))
    (setq tabulated-list-format columns)
    (when-let ((name (car tabulated-list-sort-key)))
      (unless (cl-find name columns :key #'car :test #'equal)
        (setq tabulated-list-sort-key
              (save-match-data
                (when-let*
                    (((string-match "\\`\\[[0-9]+\\]" name))
                     (label-name (substring name (match-end 0)))
                     (label-count
                      (cl-find label-name labels
                               :test #'equal
                               :key (lambda (entry) (symbol-name (car entry))))))
                  (cons (hotdesk--grid-editor--heading
                         (car label-count) (cdr label-count))
                        (cdr tabulated-list-sort-key)))))))
    (tabulated-list-init-header)))

(defun hotdesk--grid-editor--label-index (col)
  "Return zero-based label index for column COL."
  (let* ((columns tabulated-list-format)
         (widths  (mapcar (lambda (c) (nth 1 c)) columns)))
    (let ((col-offset (if hotdesk--grid-editor-show-mode-column 2 1)))
      (cl-loop for idx from 0 below (length widths)
               for start = (cl-reduce
                            #'+ (cl-subseq widths 0 idx) :initial-value 0)
               for end   = (+ start (nth idx widths))
               if (and (>= col start) (< col end))
               return (- idx col-offset)))))

(defun hotdesk--grid-editor--label-icon-string (buffer label)
  "Return the grid cell rendering for LABEL on BUFFER."
  (cond
   ((not (hotdesk--buffer--allow-label-p buffer label))    "   ")
   ((hotdesk--buffer--has-label buffer label)              "[x]")
   ((member (buffer-name buffer) hotdesk-buffer-whitelist) " * ")
   (t                                                      "[ ]")))

(defun hotdesk--grid-editor--render-row (buffer labels)
  "Return a grid editor row for BUFFER with frame labels LABELS.
Include the major mode if the column is enabled, and propertize columns with
identifying `hotdesk-label'."
  (let* ((buffer-name (buffer-name buffer))
         (mode-column (when hotdesk--grid-editor-show-mode-column
                        (list (symbol-name
                               (with-current-buffer buffer major-mode)))))
         (label-columns
          (mapcar
           (lambda (l)
             (propertize (hotdesk--grid-editor--label-icon-string buffer l)
                         'hotdesk-label l))
           labels)))
    (list buffer (apply #'vector
                        (cons buffer-name
                              (append mode-column label-columns))))))

(defun hotdesk--grid-editor--refresh-if-buffer-list-changed ()
  "Refresh the visible grid if its buffer identities or names have changed."
  (setq hotdesk--grid-editor--refresh-timer nil)
  (when-let ((window (get-buffer-window hotdesk--grid-editor-name 'visible)))
    (with-current-buffer (window-buffer window)
      (when (eq major-mode 'hotdesk-grid-editor-mode)
        (let ((buffers (hotdesk--mode--get-all-user-buffers))
              (rendered-names (make-hash-table :test #'eq)))
          (dolist (entry tabulated-list-entries)
            (puthash (car entry) (aref (cadr entry) 0) rendered-names))
          (unless (and (= (length buffers) (hash-table-count rendered-names))
                       (cl-every (lambda (buffer)
                                   (equal (buffer-name buffer)
                                          (gethash buffer rendered-names)))
                                 buffers))
            (hotdesk--grid-editor--refresh)))))))

(defun hotdesk--grid-editor--refresh ()
  "Refresh the contents of the current grid editor buffer."
  (let ((inhibit-read-only t))
    (hotdesk--grid-editor--setup-columns)
    (let* ((buffers (hotdesk--mode--get-all-user-buffers))
           (labels  (hotdesk--mode--get-all-labels)))
      (setq tabulated-list-entries
            (mapcar (lambda (buffer)
                      (hotdesk--grid-editor--render-row buffer labels))
                    buffers))
      (tabulated-list-print t))))

(define-derived-mode hotdesk-grid-editor-mode tabulated-list-mode
  "Hotdesk Grid Editor"
  "Editor for assigning buffer labels globally.

All defined labels (applied to either frames or buffers) are shown in columns.
The number '[n]' in the heading row gives the number of frames using that label.

The editor is contolled with:
\\{hotdesk-grid-editor-mode-map}"
  :interactive nil
  (hotdesk--grid-editor--refresh))

;;
;;  list editor
;;
(defvar hotdesk--list-editor--source-buffer nil
  "Buffer that is being edited in the current hotdesk list editor session.")

(defun hotdesk-list-editor-start ()
  "Interactively toggle label assignment for the current buffer."
  (interactive)
  (let* ((source (current-buffer))
         (editor (get-buffer-create hotdesk--list-editor-name)))
    (with-current-buffer editor
      (hotdesk-list-editor-mode)
      (setq-local hotdesk--list-editor--source-buffer source)
      (hotdesk-mode-refresh))
    (pop-to-buffer editor)))

(defun hotdesk-list-editor-toggle-label ()
  "Toggle frame-label assignment for the label at point, if allowed."
  (interactive)
  (let* ((label (tabulated-list-get-id))
         (buffer hotdesk--list-editor--source-buffer))
    (when (and label buffer (buffer-live-p buffer)
               (hotdesk--buffer--allow-label-p buffer label))
      (if (hotdesk--buffer--has-label buffer label)
          (hotdesk--buffer--del-label buffer label)
        (hotdesk--buffer--add-label buffer label))
      (hotdesk-mode-refresh))))

(defun hotdesk-list-editor-quit ()
  "Quit the hotdesk list editor by killing its buffer."
  (interactive)
  (let ((buffer hotdesk--list-editor-name))
    (when (get-buffer buffer)
      (kill-buffer buffer))))

(defun hotdesk--list-editor--mode-on-start ()
  "Update minor mode line for hotdesk in list editor."
  (setq-local minor-mode-alist
              (assq-delete-all 'hotdesk-mode minor-mode-alist)))

(defun hotdesk--list-editor--render-row (source label)
  "Render a row for the list editor, indicating LABEL status for SOURCE buffer."
  (let ((allowed (hotdesk--buffer--allow-label-p source label))
        (has (hotdesk--buffer--has-label source label)))
    (list label
          (vector (cond ((not allowed) "   ")
                        (has            "[x]")
                        (t              "[ ]"))
                  (symbol-name label)))))

(defun hotdesk--list-editor--refresh ()
  "Rebuild the editor content with current frame labels."
  (let ((editor (get-buffer hotdesk--list-editor-name)))
    (when (and editor (buffer-live-p editor))
      (with-current-buffer editor
        (when (eq major-mode 'hotdesk-list-editor-mode)
          (if (buffer-live-p hotdesk--list-editor--source-buffer)
              (let* ((source hotdesk--list-editor--source-buffer)
                     (bufname (buffer-name source))
                     (col-width (+ 1 (max 9 (string-width bufname))))
                     (format (vector
                              (list bufname col-width t)
                              (list "Label" 25 t)))
                     (flabels (hotdesk--mode--get-all-labels)))
                (if (null flabels)
                    (let ((inhibit-read-only t))
                      (erase-buffer)
                      (insert "No labels defined, assign a frame label."))
                  (progn
                    (let ((entries
                           (mapcar
                            (lambda (label)
                              (hotdesk--list-editor--render-row source label))
                            flabels)))
                      (setq tabulated-list-format format)
                      (unless (cl-find (car tabulated-list-sort-key) format
                                       :key #'car :test #'equal)
                        (setq tabulated-list-sort-key nil))
                      (setq tabulated-list-entries nil)
                      (tabulated-list-init-header)
                      (setq tabulated-list-entries entries)
                      (tabulated-list-print t t)))))
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert "Source buffer is no longer available."))))))))

(define-derived-mode hotdesk-list-editor-mode tabulated-list-mode
  "Hotdesk List Editor"
  "Editor for interactively toggling a buffer's label assignments.

The editor is contolled with:
\\{hotdesk-list-editor-mode-map}"
  :interactive nil
  (tabulated-list-init-header))

(provide 'hotdesk)
;;; hotdesk.el ends here
