;;; hotdesk-buffer-label-test.el --- Tests for automatic buffer labelling -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; From the project root, run:
;; emacs -Q --batch -l hotdesk.el -l test/hotdesk-buffer-label-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'desktop)
(require 'ert)
(require 'hotdesk)

(defun hotdesk--test-buffer-label--with-mode (test)
  "Call TEST with Hotdesk enabled in a labelled frame."
  (let* ((frame (selected-frame))
         (label (hotdesk--frame--get-label frame))
         (mode-was-enabled hotdesk-mode)
         (hotdesk-overload-default-keys nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (hotdesk--frame--set-label frame 'label-test-x)
            (unless mode-was-enabled (hotdesk-mode 1))
            (funcall test frame))
        (unless mode-was-enabled (hotdesk-mode -1))
        (hotdesk--frame--set-label frame label)))))

(ert-deftest hotdesk-buffer-label-frame-change-only-switches-list ()
  (let ((labelled (generate-new-buffer "label-test-visible-labelled"))
        (unlabelled (generate-new-buffer "label-test-visible-unlabelled")))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (frame)
           (delete-other-windows)
           (hotdesk--buffer--set-labels labelled '(label-test-x))
           (switch-to-buffer labelled)
           (let ((unlabelled-window (split-window-right))
                 (list-window (split-window-below)))
             (set-window-buffer unlabelled-window unlabelled)
             (set-window-buffer list-window
                                (hotdesk--listing--get-buffer-create 'label-test-x))
             (let ((completing-read-function (lambda (&rest _) "label-test-y")))
               (cl-letf (((symbol-function 'set-frame-name) #'ignore))
                 (call-interactively #'hotdesk-frame-set-label)))
             (should (eq (hotdesk--frame--get-label frame) 'label-test-y))
             (should (eq (window-buffer (selected-window)) labelled))
             (should (eq (window-buffer unlabelled-window) unlabelled))
             (should (equal (hotdesk--buffer--get-labels labelled) '(label-test-x)))
             (should-not (hotdesk--buffer--get-labels unlabelled))
             (with-current-buffer (window-buffer list-window)
               (should (equal (buffer-name) "*Buffer List: label-test-y*"))
               (should (eq major-mode 'Buffer-menu-mode))
               (should-not (assq labelled tabulated-list-entries))
               (should-not (assq unlabelled tabulated-list-entries))))))
      (dolist (buffer (list labelled unlabelled
                            "*Buffer List: label-test-x*"
                            "*Buffer List: label-test-y*"))
        (when (get-buffer buffer) (kill-buffer buffer))))))

(ert-deftest hotdesk-buffer-label-switching-preserves-creation-label ()
  (let ((target nil))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (frame)
           (let ((original (current-buffer))
                 (name (generate-new-buffer-name "label-test-switch")))
             (setq target (switch-to-buffer name))
             (should (equal (hotdesk--buffer--get-labels target) '(label-test-x)))
             (switch-to-buffer original)
             (hotdesk--frame--set-label frame 'label-test-y)
             (switch-to-buffer target)
             (should (equal (hotdesk--buffer--get-labels target) '(label-test-x)))
             (switch-to-buffer original)
             (let ((completing-read-function (lambda (&rest _) name)))
               (hotdesk-buffer-switch))
             (should (eq (current-buffer) target))
             (text-mode)
             (should (equal (hotdesk--buffer--get-labels target) '(label-test-x)))
             (hotdesk-buffer-add-label)
             (should (equal (hotdesk--buffer--get-labels target)
                            '(label-test-y label-test-x))))))
      (when (buffer-live-p target) (kill-buffer target)))))

(ert-deftest hotdesk-buffer-label-setup-needs-no-buffer-list-notification ()
  (let ((target nil))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (_frame)
           (let ((buffer-list-update-hook nil))
             (setq target (switch-to-buffer (generate-new-buffer-name "label-test-setup")))
             (should (equal (hotdesk--buffer--get-labels target) '(label-test-x))))))
      (when (buffer-live-p target) (kill-buffer target)))))

(ert-deftest hotdesk-buffer-label-does-not-relabel-existing-unlabelled-buffers ()
  (let ((existing (generate-new-buffer "label-test-existing"))
        (new nil)
        (displayed nil))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (_frame)
           (switch-to-buffer existing)
           (text-mode)
           (should-not (hotdesk--buffer--get-labels existing))
           (setq new (switch-to-buffer (generate-new-buffer-name "label-test-remove")))
           (should (hotdesk--buffer--has-label new 'label-test-x))
           (hotdesk-buffer-del-label)
           (switch-to-buffer new)
           (text-mode)
           (should-not (hotdesk--buffer--get-labels new))
           (setq displayed (generate-new-buffer "label-test-displayed"))
           (switch-to-buffer displayed)
           (text-mode)
           (should-not (hotdesk--buffer--get-labels displayed))))
      (kill-buffer existing)
      (when (buffer-live-p new) (kill-buffer new))
      (when (buffer-live-p displayed) (kill-buffer displayed)))))

(ert-deftest hotdesk-buffer-label-file-visit-honors-initial-major-mode ()
  (let ((allowed (make-temp-file "label-test-allowed-" nil ".txt"))
        (denied (make-temp-file "label-test-denied-" nil ".el")))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (frame)
           (let ((hotdesk-buffer-deny-label-predicates
                  (cons (lambda (buffer _label)
                          (eq (buffer-local-value 'major-mode buffer)
                              'emacs-lisp-mode))
                        hotdesk-buffer-deny-label-predicates)))
             (should (equal (hotdesk--buffer--get-labels (find-file-noselect allowed))
                            '(label-test-x)))
             (let ((target (find-file-noselect denied)))
               (should-not (hotdesk--buffer--get-labels target))
               (hotdesk--frame--set-label frame 'label-test-y)
               (switch-to-buffer target)
               (text-mode)
               (should-not (hotdesk--buffer--get-labels target))))))
      (dolist (file (list allowed denied))
        (when-let ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
        (delete-file file)))))

(ert-deftest hotdesk-buffer-label-grid-visit-is-label-neutral ()
  (should-not (get-buffer hotdesk--grid-editor-name))
  (let ((target (generate-new-buffer "label-test-grid-visit")))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (_frame)
           (hotdesk--buffer--set-labels target '(label-test-other))
           (hotdesk-grid-editor-start)
           (let ((row (text-property-any (point-min) (point-max)
                                         'tabulated-list-id target)))
             (should row)
             (goto-char row)
             (call-interactively (key-binding (kbd "RET")))
             (should (eq (current-buffer) target))
             (should (equal (hotdesk--buffer--get-labels target)
                            '(label-test-other))))))
      (hotdesk-grid-editor-quit)
      (kill-buffer target))))

(ert-deftest hotdesk-buffer-label-desktop-preserves-saved-labels ()
  (let* ((directory (make-temp-file "label-test-desktop-" t))
         (saved (make-temp-file (expand-file-name "saved-" directory) nil ".txt"))
         (unlabelled (make-temp-file (expand-file-name "unlabelled-" directory)
                                     nil ".txt"))
         (files (list saved unlabelled))
         (desktop-buffers-not-to-save-function
          (lambda (file &rest _) (member file files)))
         (desktop-dirname nil)
         (desktop-globals-to-save nil)
         (desktop-saved-frameset nil)
         (desktop-restore-frames nil)
         (desktop-restore-eager 0)
         (desktop-buffer-args-list nil)
         (desktop-lazy-timer nil))
    (unwind-protect
        (hotdesk--test-buffer-label--with-mode
         (lambda (_frame)
           (hotdesk--buffer--set-labels (find-file-noselect saved) '(label-test-saved))
           (with-current-buffer (find-file-noselect unlabelled)
             (kill-local-variable 'hotdesk-tag))
           (desktop-save directory t)
           (dolist (file files) (kill-buffer (find-buffer-visiting file)))
           (setq desktop-dirname nil)
           (let ((noninteractive nil))
             (should (desktop-read directory)))
           (should-not (find-buffer-visiting unlabelled))
           (desktop-lazy-complete)
           (let ((labelled-buffer (find-buffer-visiting saved))
                 (unlabelled-buffer (find-buffer-visiting unlabelled)))
             (should labelled-buffer)
             (should unlabelled-buffer)
             (should (equal (hotdesk--buffer--get-labels labelled-buffer)
                            '(label-test-saved)))
             (should-not (hotdesk--buffer--get-labels unlabelled-buffer)))))
      (desktop-lazy-abort)
      (dolist (file files)
        (when-let ((buffer (find-buffer-visiting file))) (kill-buffer buffer)))
      (delete-directory directory t))))

;;; hotdesk-buffer-label-test.el ends here
