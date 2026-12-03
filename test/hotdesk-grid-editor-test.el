;;; hotdesk-grid-editor-test.el --- Tests for live grid updates -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; From the project root, run:
;; emacs -Q --batch -l hotdesk.el -l test/hotdesk-grid-editor-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'hotdesk)

(defun hotdesk--test-grid--flush-updates ()
  "Let Emacs run any deferred grid refresh."
  (sleep-for 0 10))

(defun hotdesk--test-grid--with-visible-grid (test)
  "Call TEST with the grid buffer displayed in an unselected window."
  (should-not (get-buffer hotdesk--grid-editor-name))
  (let* ((frame (selected-frame))
         (label (hotdesk--frame--get-label frame))
         (work-buffer (current-buffer))
         (mode-was-enabled hotdesk-mode)
         (hotdesk-overload-default-keys nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (hotdesk--frame--set-label frame nil)
            (unless mode-was-enabled (hotdesk-mode 1))
            (hotdesk-grid-editor-start)
            (let ((grid (current-buffer))
                  (work-window (split-window-below)))
              (set-window-buffer work-window work-buffer)
              (select-window work-window)
              (should (get-buffer-window grid 'visible))
              (hotdesk--test-grid--flush-updates)
              (funcall test grid)))
        (hotdesk-grid-editor-quit)
        (hotdesk--frame--set-label frame label)
        (unless mode-was-enabled (hotdesk-mode -1))))))

(defun hotdesk--test-grid--row (grid buffer)
  "Return the text of BUFFER's rendered row in GRID, or nil if absent."
  (with-current-buffer grid
    (save-excursion
      (when-let ((position (text-property-any (point-min) (point-max)
                                              'tabulated-list-id buffer)))
        (goto-char position)
        (buffer-substring-no-properties (line-beginning-position)
                                        (line-end-position))))))

(defun hotdesk--test-grid--goto-checkbox (buffer label)
  "Move to the checkbox for LABEL in BUFFER's row of the current grid."
  (let ((row (text-property-any (point-min) (point-max)
                               'tabulated-list-id buffer)))
    (should row)
    (goto-char row)
    (let ((cell (text-property-any (point) (line-end-position)
                                  'hotdesk-label label)))
      (should cell)
      (goto-char cell))))

(ert-deftest hotdesk-grid-editor-tracks-buffer-creation-and-kill ()
  (hotdesk--test-grid--with-visible-grid
   (lambda (grid)
     (let ((work-window (selected-window))
           (target (generate-new-buffer "grid-test-new")))
       (unwind-protect
           (progn
             (hotdesk--test-grid--flush-updates)
             (should (hotdesk--test-grid--row grid target))
             (should (kill-buffer target))
             (hotdesk--test-grid--flush-updates)
             (should-not (hotdesk--test-grid--row grid target))
             (should (eq work-window (selected-window))))
         (when (buffer-live-p target) (kill-buffer target)))))))

(ert-deftest hotdesk-grid-editor-tracks-buffer-rename-and-replacement ()
  (let ((target (generate-new-buffer "grid-test-original"))
        (new-name (generate-new-buffer-name "grid-test-renamed"))
        (replacement nil))
    (unwind-protect
        (hotdesk--test-grid--with-visible-grid
         (lambda (grid)
           (should (hotdesk--test-grid--row grid target))
           (with-current-buffer target (rename-buffer new-name))
           (hotdesk--test-grid--flush-updates)
           (should (string-prefix-p new-name
                                     (hotdesk--test-grid--row grid target)))
           (should (kill-buffer target))
           (setq replacement (get-buffer-create new-name))
           (hotdesk--test-grid--flush-updates)
           (should-not (hotdesk--test-grid--row grid target))
           (should (hotdesk--test-grid--row grid replacement))))
      (when (buffer-live-p target) (kill-buffer target))
      (when (buffer-live-p replacement) (kill-buffer replacement)))))

(ert-deftest hotdesk-grid-editor-marks-unchecked-whitelisted-cells ()
  (let* ((whitelisted (generate-new-buffer "grid-test-whitelisted"))
         (ordinary (generate-new-buffer "grid-test-ordinary"))
         (checked (make-symbol "grid-test-checked"))
         (unchecked (make-symbol "grid-test-unchecked"))
         (denied (make-symbol "grid-test-denied"))
         (new-name (generate-new-buffer-name "grid-test-no-longer-whitelisted"))
         (hotdesk-buffer-whitelist (list (buffer-name whitelisted)))
         (hotdesk-buffer-deny-label-predicates
          (cons (lambda (buffer label) (and (eq buffer whitelisted) (eq label denied)))
                hotdesk-buffer-deny-label-predicates)))
    (unwind-protect
        (progn
          (hotdesk--buffer--set-labels whitelisted (list checked))
          (hotdesk--buffer--set-labels ordinary (list unchecked denied))
          (hotdesk--test-grid--with-visible-grid
           (lambda (grid)
             (should (string-prefix-p (buffer-name whitelisted)
                                      (hotdesk--test-grid--row grid whitelisted)))
             (with-current-buffer grid
               (hotdesk--test-grid--goto-checkbox whitelisted unchecked)
               (should (looking-at-p (regexp-quote " * ")))
               (hotdesk--test-grid--goto-checkbox whitelisted checked)
               (should (looking-at-p (regexp-quote "[x]")))
               (hotdesk--test-grid--goto-checkbox whitelisted denied)
               (should (looking-at-p "   "))
               (hotdesk--test-grid--goto-checkbox ordinary checked)
               (should (looking-at-p (regexp-quote "[ ]"))))
             (with-current-buffer whitelisted (rename-buffer new-name))
             (hotdesk--test-grid--flush-updates)
             (with-current-buffer grid
               (hotdesk--test-grid--goto-checkbox whitelisted unchecked)
               (should (looking-at-p (regexp-quote "[ ]")))))))
      (when (buffer-live-p whitelisted) (kill-buffer whitelisted))
      (when (buffer-live-p ordinary) (kill-buffer ordinary)))))

(ert-deftest hotdesk-grid-editor-ignores-buffer-reordering ()
  (let ((target (generate-new-buffer "grid-test-switch")))
    (unwind-protect
        (hotdesk--test-grid--with-visible-grid
         (lambda (grid)
           (let ((tick (buffer-chars-modified-tick grid)))
             (should-not (eq (car (buffer-list)) target))
             (switch-to-buffer target)
             (should (eq (car (buffer-list)) target))
             (hotdesk--test-grid--flush-updates)
             (should (= tick (buffer-chars-modified-tick grid))))))
      (when (buffer-live-p target) (kill-buffer target)))))

(ert-deftest hotdesk-grid-editor-toggles-label-and-keeps-point-on-row ()
  (let ((target (generate-new-buffer "grid-test-toggle"))
        (other (generate-new-buffer "grid-test-other"))
        (label (make-symbol "grid-test-label"))
        (heading "[0]grid-test-label"))
    (unwind-protect
        (progn
          (hotdesk--buffer--set-labels other (list label))
          (hotdesk--test-grid--with-visible-grid
           (lambda (grid)
             (let ((grid-window (get-buffer-window grid)))
               (select-window grid-window)
               (hotdesk--test-grid--goto-checkbox target label)
               (should (looking-at-p (regexp-quote "[ ]")))
               (hotdesk-grid-editor-toggle-label)
               (should (hotdesk--buffer--has-label target label))
               (should (eq (tabulated-list-get-id) target))
               (should (looking-at-p (regexp-quote "[x]")))
               (hotdesk-grid-editor-toggle-label)
               (should-not (hotdesk--buffer--has-label target label))
               (should (eq (tabulated-list-get-id) target))
               (should (looking-at-p (regexp-quote "[ ]")))
               (hotdesk--test-grid--goto-checkbox other label)
               (setq tabulated-list-sort-key (cons heading nil))
               (hotdesk-grid-editor-toggle-label)
               (should-not (hotdesk--buffer--has-label other label))
               (should-not (cl-find heading tabulated-list-format
                                    :key #'car :test #'equal))
               (should-not tabulated-list-sort-key)
               (should (eq (tabulated-list-get-id) other))
               (should (eq (selected-window) grid-window))))))
      (when (buffer-live-p target) (kill-buffer target))
      (when (buffer-live-p other) (kill-buffer other)))))

;;; hotdesk-grid-editor-test.el ends here
