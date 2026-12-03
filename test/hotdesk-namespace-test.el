;;; hotdesk-namespace-test.el --- Tests for hotdesk command names -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;; From the project root, run:
;; emacs -Q --batch -l hotdesk.el -l test/hotdesk-namespace-test.el \
;;   -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'hotdesk)

(ert-deftest hotdesk-namespace-legacy-commands-remain-callable ()
  (dolist (entry '((hotdesk-rename . hotdesk-label-rename)
                   (hotdesk-kill . hotdesk-label-kill)
                   (hotdesk-get-frame-label . hotdesk-frame-get-label)
                   (hotdesk-set-frame-label . hotdesk-frame-set-label)
                   (hotdesk-del-frame-label . hotdesk-frame-del-label)
                   (hotdesk-set-frame-title . hotdesk-frame-set-title)
                   (hotdesk-get-buffer-labels . hotdesk-buffer-get-labels)
                   (hotdesk-add-buffer-label . hotdesk-buffer-add-label)
                   (hotdesk-del-buffer-label . hotdesk-buffer-del-label)
                   (hotdesk-switch-buffer . hotdesk-buffer-switch)
                   (hotdesk-show-listing . hotdesk-listing-show)
                   (hotdesk-start-grid-editor . hotdesk-grid-editor-start)
                   (hotdesk-start-list-editor . hotdesk-list-editor-start)
                   (hotdesk-refresh . hotdesk-mode-refresh)))
    (should (commandp (car entry)))
    (should (eq (indirect-function (car entry)) (indirect-function (cdr entry))))))

(ert-deftest hotdesk-namespace-editor-bindings-use-canonical-commands ()
  (should (eq (lookup-key hotdesk-mode-map (kbd "C-c C-d g")) 'hotdesk-grid-editor-start))
  (should (eq (lookup-key hotdesk-mode-map (kbd "C-c C-d l")) 'hotdesk-list-editor-start))
  (dolist (map (list hotdesk-grid-editor-mode-map hotdesk-list-editor-mode-map))
    (should (eq (lookup-key map (kbd "g")) 'hotdesk-mode-refresh))))

;;; hotdesk-namespace-test.el ends here
