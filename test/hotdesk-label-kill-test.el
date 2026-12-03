;;; hotdesk-label-kill-test.el --- Tests for closing hotdesk labels -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; From the project root, run:
;; emacs -Q --batch -l hotdesk.el -l test/hotdesk-label-kill-test.el \
;;   -f ert-run-tests-batch-and-exit
;; To include the frame test, load both files in a fresh interactive Emacs
;; and run M-x ert RET ^hotdesk-label-kill- RET.

(require 'ert)
(require 'hotdesk)

(defun hotdesk--test-kill--with-directory (test)
  "Call TEST with a temporary directory, then remove its files and buffers."
  (let ((directory (make-temp-file "hotdesk-kill-" t))
        (make-backup-files nil)
        (create-lockfiles nil)
        (use-dialog-box nil))
    (unwind-protect
        (save-window-excursion (funcall test directory))
      (dolist (buffer (buffer-list))
        (when-let ((file (buffer-file-name buffer)))
          (when (file-in-directory-p file directory)
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))))
      (delete-directory directory t))))

(defun hotdesk--test-kill--visit-modified (directory name labels)
  "Visit NAME in DIRECTORY with LABELS and add an unsaved edit."
  (let ((file (expand-file-name name directory)))
    (write-region "original\n" nil file nil 'silent)
    (let ((buffer (find-file-noselect file)))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "edited\n"))
      (hotdesk--buffer--set-labels buffer labels)
      buffer)))

(defun hotdesk--test-kill--file-contents (file)
  "Read the contents of FILE from disk, independently of its visiting buffer."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(ert-deftest hotdesk-label-kill-cancel-keeps-workspace-and-completed-saves ()
  (hotdesk--test-kill--with-directory
   (lambda (directory)
     (let* ((label (make-symbol "kill-test-work"))
            (frame (selected-frame))
            (original-label (hotdesk--frame--get-label frame))
            (saved (hotdesk--test-kill--visit-modified directory "saved.txt" (list label)))
            (unsaved (hotdesk--test-kill--visit-modified directory "unsaved.txt" (list label)))
            (saved-file (buffer-file-name saved))
            (unsaved-file (buffer-file-name unsaved)))
       (unwind-protect
           (progn
             (hotdesk--frame--set-label frame label)
             (switch-to-buffer saved)
             (let ((unread-command-events (list ?y ?q ?\C-g)))
               (should (eq (condition-case nil (hotdesk-label-kill label)
                             (quit 'cancelled))
                           'cancelled))
               (should (equal unread-command-events '(?\C-g))))
             (should (frame-live-p frame))
             (should (eq (hotdesk--frame--get-label frame) label))
             (dolist (buffer (list saved unsaved))
               (should (buffer-live-p buffer))
               (should (equal (hotdesk--buffer--get-labels buffer) (list label))))
             (should-not (buffer-modified-p saved))
             (should (buffer-modified-p unsaved))
             (should (equal (with-current-buffer unsaved (buffer-string)) "original\nedited\n"))
             (should (equal (hotdesk--test-kill--file-contents saved-file) "original\nedited\n"))
             (should (equal (hotdesk--test-kill--file-contents unsaved-file) "original\n")))
         (when (frame-live-p frame) (hotdesk--frame--set-label frame original-label)))))))

(ert-deftest hotdesk-label-kill-saves-or-discards-only-buffers-it-closes ()
  (hotdesk--test-kill--with-directory
   (lambda (directory)
     (let* ((work (make-symbol "kill-test-work"))
            (other (make-symbol "kill-test-other"))
            (saved (hotdesk--test-kill--visit-modified directory "keep.txt" (list work)))
            (discarded (hotdesk--test-kill--visit-modified directory "discard.txt" (list work)))
            (shared (hotdesk--test-kill--visit-modified directory "shared.txt" (list work other)))
            (unrelated (hotdesk--test-kill--visit-modified directory "unrelated.txt" (list other)))
            (unlabelled (hotdesk--test-kill--visit-modified directory "unlabelled.txt" nil))
            (saved-file (buffer-file-name saved))
            (discarded-file (buffer-file-name discarded)))
       (switch-to-buffer saved)
       ;; An unexpected extra prompt should fail instead of waiting for input.
       (let ((unread-command-events (list ?y ?n ?\C-g)))
         (hotdesk-label-kill work)
         (should (equal unread-command-events '(?\C-g))))
       (should-not (buffer-live-p saved))
       (should-not (buffer-live-p discarded))
       (should (equal (hotdesk--test-kill--file-contents saved-file) "original\nedited\n"))
       (should (equal (hotdesk--test-kill--file-contents discarded-file) "original\n"))
       (dolist (buffer (list shared unrelated unlabelled))
         (should (buffer-live-p buffer))
         (should (buffer-modified-p buffer))
         (should (equal (with-current-buffer buffer (buffer-string)) "original\nedited\n"))
         (should (equal (hotdesk--test-kill--file-contents (buffer-file-name buffer))
                        "original\n")))
       (should (equal (hotdesk--buffer--get-labels shared) (list other)))
       (should (equal (hotdesk--buffer--get-labels unrelated) (list other)))
       (should-not (hotdesk--buffer--get-labels unlabelled))))))

(ert-deftest hotdesk-label-kill-keeps-edits-made-by-a-save-hook ()
  (hotdesk--test-kill--with-directory
   (lambda (directory)
     (let* ((label (make-symbol "kill-test-work"))
            (buffer (hotdesk--test-kill--visit-modified directory "save-hook.txt" (list label)))
            (file (buffer-file-name buffer)))
       (with-current-buffer buffer
         (add-hook 'after-save-hook
                   (lambda () (goto-char (point-max)) (insert "after save\n"))
                   nil t))
       (let ((unread-command-events (list ?y ?\C-g)))
         (should-error (hotdesk-label-kill label) :type 'user-error)
         (should (equal unread-command-events '(?\C-g))))
       (should (buffer-live-p buffer))
       (should (buffer-modified-p buffer))
       (should (equal (hotdesk--buffer--get-labels buffer) (list label)))
       (should (equal (with-current-buffer buffer (buffer-string))
                      "original\nedited\nafter save\n"))
       (should (equal (hotdesk--test-kill--file-contents file) "original\nedited\n"))))))

(ert-deftest hotdesk-label-kill-keeps-base-of-surviving-indirect-buffer ()
  (hotdesk--test-kill--with-directory
   (lambda (directory)
     (let* ((work (make-symbol "kill-test-work"))
            (other (make-symbol "kill-test-other"))
            (base (hotdesk--test-kill--visit-modified directory "base.txt" (list work)))
            (indirect (make-indirect-buffer base (generate-new-buffer-name "kill-test-indirect"))))
       (unwind-protect
           (progn
             (hotdesk--buffer--set-labels indirect (list other))
             (let ((unread-command-events (list ?q)))
               (hotdesk-label-kill work)
               ;; A save prompt would consume this key and cancel the close.
               (should (equal unread-command-events '(?q))))
             (should (buffer-live-p base))
             (should (buffer-live-p indirect))
             (should (eq (buffer-base-buffer indirect) base))
             (should-not (hotdesk--buffer--get-labels base))
             (should (equal (hotdesk--buffer--get-labels indirect) (list other)))
             (should (buffer-modified-p base))
             (should (equal (with-current-buffer indirect (buffer-string)) "original\nedited\n"))
             (should (equal (hotdesk--test-kill--file-contents (buffer-file-name base))
                            "original\n")))
         (when (buffer-live-p indirect) (kill-buffer indirect)))))))

(ert-deftest hotdesk-label-kill-closes-only-frames-with-the-selected-label ()
  (skip-unless (not noninteractive))
  (let* ((label (make-symbol "kill-test-work"))
         (outside (selected-frame))
         (unrelated-label (hotdesk--frame--get-label outside))
         (before (frame-list))
         (first (make-frame `((hotdesk-tag . ,label))))
         (second (make-frame `((hotdesk-tag . ,label)))))
    (unwind-protect
        (progn
          (select-frame outside)
          (hotdesk-label-kill label)
          (should-not (frame-live-p first))
          (should-not (frame-live-p second))
          (should (cl-every #'frame-live-p before))
          (should (= (length (frame-list)) (length before)))
          (should (eq (hotdesk--frame--get-label outside) unrelated-label)))
      (dolist (frame (list second first))
        (when (frame-live-p frame) (delete-frame frame))))))

;;; hotdesk-label-kill-test.el ends here
