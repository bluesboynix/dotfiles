;;; tool-magit.el --- Magit configuration -*- lexical-binding: t; -*-

;; Dependencies
(ensure-package 'magit)
(ensure-package 'magit-todos)   ; Optional: highlight TODO/FIXME in the status buffer

(use-package magit
  :bind (("C-x g" . magit-status)
         ("C-x G" . magit-dispatch))
  :custom
  ;; Show the status buffer in the current window, except for diff/commit views
  (magit-display-buffer-function
   #'magit-display-buffer-same-window-except-diff-v1)
  ;; Refine the diff of the hunk at point ('t = current hunk, 'all = every hunk)
  (magit-diff-refine-hunk t)
  ;; Don't prompt to save unrelated buffers when staging/committing
  (magit-save-repository-buffers nil)
  ;; Show full date/time info in commit headers
  (magit-revision-insert-related-refs t)
  :config
  ;; Automatically revert buffers visiting files that changed in Git
  (magit-auto-revert-mode 1)
  ;; Refresh the status buffer when the repo changes on disk
  (magit-refresh-status-buffer-on-revert-mode 1))

;; Optional: surface TODO/FIXME comments as a section in the status buffer
(use-package magit-todos
  :after magit
  :hook (magit-mode . magit-todos-mode)
  :custom
  (magit-todos-keyword-suffix "\\b")
  (magit-todos-depth 5))

(provide 'tool-magit)
;;; tool-magit.el ends here
