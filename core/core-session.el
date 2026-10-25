;;; -*- lexical-binding: nil; -*-
(use-package emacs
  :ensure nil
  :config
  (setq auto-save-list-file-prefix (concat CACHE-DIR "auto-save-list/.saves-")
        auto-save-file-name-transforms `((".*" ,auto-save-list-file-prefix t)))
  ;; Courtesy: Doom
  (defun make-hashed-autosave-filename-a(&rest args)
    "Hashes the filename to avoid long filenames."
    (let ((buffer-file-name
           (if (or
                ;; Don't do anything for non-file-visiting buffers. Names
                ;; generated for those are short enough already.
                (null buffer-file-name)
                ;; If an alternate handler exists for this path, bow out.  Most of
                ;; them end up calling `make-auto-save-file-name' again anyway, so
                ;; we still achieve this advice's ultimate goal.
                (find-file-name-handler buffer-file-name
                                        'make-auto-save-file-name))
               buffer-file-name
             (sha1 buffer-file-name))))
      (apply args)))
  (advice-add 'make-auto-save-file-name :around #'make-hashed-autosave-filename-a))

(use-package recentf
  :ensure nil
  :hook (after-init . recentf-mode)
  :config
  (setq recentf-save-file (concat CACHE-DIR "recentf"))
  (setq recentf-max-saved-items 1000)
  (setq recentf-filename-handlers
        '(substring-no-properties    ; strip out lingering text properties
          abbreviate-file-name)))

(use-package server
  :ensure nil
  :demand t
  :config
  (unless (server-running-p)
    (server-start))
  (remove-hook 'kill-buffer-query-functions 'server-kill-buffer-query-function))

(use-package saveplace
  :ensure nil
  :demand t
  :config
  (setq save-place-file (concat CACHE-DIR "places"))
  (save-place-mode 1)
  (setq-default save-place t)
  ;; Add a fail safe in case of a crash
  (advice-add 'save-place-alist-to-file :around #'inhibit-message-a)
  (run-with-idle-timer 20 t 'save-place-alist-to-file))

(use-package savehist
  :ensure nil
  :init (setq savehist-additional-variables
              ;; search entries
              '(search-ring regexp-search-ring)
              ;; save every minute
              savehist-autosave-interval 60
              ;; keep the home clean
              savehist-file (concat () CACHE-DIR "savehist" ))
  :config
  (savehist-mode 1))

(use-package multisession
  :ensure nil
  :init
  (setq multisession-directory (concat CACHE-DIR "multisession/")))

(use-package desktop
  :ensure nil
  :init
  (add-to-list 'command-switch-alist (cons "--restore" #'restore-from-desktop))
  (setq desktop-dirname CACHE-DIR)
  (defun quick-desktop-save()
    (interactive)
    (let ((desktop-file-modtime (nth 5 (file-attributes (concat desktop-dirname ".emacs.desktop")))))
      (desktop-save desktop-dirname t)))
  (defun restore-from-desktop(&rest _)
    (interactive)
    (desktop-read desktop-dirname))
  (add-hook 'kill-emacs-hook #'quick-desktop-save))

(use-package restart-emacs
  :init
  (defun restart-and-restore()
    (interactive)
    (require 'restart-emacs)
    (quick-desktop-save)
    (restart-emacs '("--restore")))
  :bind (("C-c R n"  . restart-emacs-start-new-emacs)
         ("C-c R r"  . restart-emacs)
         ("C-c R R"  . restart-and-restore)))

(setq confirm-kill-emacs 'yes-or-no-p)
(provide 'core-session)
