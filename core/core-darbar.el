;;; core-darbar.el --- Optional Darbar integration -*- lexical-binding: t; -*-

(require 'core-util)

(when-let* (((secret-get darbar-repository))
            (workspace (secret-get darbar-workspace-directory))
            ((file-directory-p workspace)))
  (setq darbar-workspace-directory workspace)
  (elpaca `(darbar :repo ,(secret-get darbar-repository)
                   :main "lisp/darbar.el"
                   :files ("lisp/*.el" (:exclude "lisp/*-test.el")))
    (use-package darbar
      :ensure nil
      :demand t
      :bind ("C-c q d" . +darbar-open)
      :config
      (defun +darbar-open ()
        "Open Darbar's Wazir in the selected window."
        (interactive)
        (pop-to-buffer-same-window (agent-shell-darbar-open-wazir))))))

(provide 'core-darbar)
;;; core-darbar.el ends here
