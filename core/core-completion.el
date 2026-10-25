;;; -*- lexical-binding: nil; -*-
(use-package vertico
  :demand t
  :bind (("C-c v" . vertico-repeat)
         (:map vertico-map
               ("<return>" . vertico-directory-enter)
               ("<backspace>" . vertico-directory-delete-char)
               ("M-<backspace>" . vertico-directory-delete-word)
               ("M-q" . vertico-multiform-flat)
               ("C-c C-c" . embark-act)
               (">" . embark-become)
               ("M-*" . embark-act-all)
               ("C-<tab>" . embark-act-with-completing-read)
               ("C-c C-o" . embark-export)))
  :hook (minibuffer-setup . vertico-repeat-save)
  :config
  (vertico-mode t)
  (vertico-multiform-mode t) ; M-{B(uffer) F(lat) G(rid) R(everse) U(nobtrusive) V(ertical)}'
  (setq vertico-resize nil
        vertico-count 15)
  ;; (setq vertico-multiform-commands nil)
  ;; (setq vertico-multiform-categories
  ;;       '((consult-location buffer)
  ;;         (consult-grep buffer)))
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy)
  (if (bound-and-true-p savehist-loaded)
      (add-to-list 'savehist-additional-variables
                   'vertico-repeat-history)))

(use-package embark
  :bind* (("M-o" . embark-act)
          ("C-M-o" . embark-act-noquit)
          (:map minibuffer-local-map
                ("C-," . embark-become)
                ("C-<tab>" . embark-act-with-completing-read)
                ("C-<return>" . embark-dwim-noquit)))
  :config
  (with-eval-after-load 'vertico
    (add-to-list 'vertico-multiform-categories '(embark-keybinding grid)))
  ;; (setq prefix-help-command #'embark-prefix-help-command) ; Which key replacement
  (+popup-rule "^\\*Embark Export:" :regexp t :align below :size 0.35 :escape nil)
  (setq embark-help-key "?")   ;; Press ? to switch to completing read mode for longer lists
  (setq embark-quit-after-action
        '((consult-projectile-embark-action-remove . nil)
          (t . t)))
  ;; (defvar +embark-become-keymap (define-keymap))
  (defun embark-act-noquit ()
    "Run action but don't quit the minibuffer afterwards."
    (interactive)
    (let ((embark-quit-after-action nil))
      (embark-act)))
  (defun embark-dwim-noquit()
    (interactive)
    (let ((embark-quit-after-action nil))
      (embark-dwim)
      (embark--restart)))
  (defun embark-act-with-completing-read (&optional arg)
    (interactive "P")
    (let* ((embark-prompter 'embark-completing-read-prompter)
           (embark-indicators '(embark-minimal-indicator)))
      (embark-act arg)))
  (defvar +embark-buffer-keymap (define-keymap))
  (define-key +embark-buffer-keymap "p" #'consult-projectile)
  (define-key +embark-buffer-keymap "P" #'consult-projectile-switch-project)
  (define-key +embark-buffer-keymap "a" #'affe-find)
  (define-key +embark-buffer-keymap "A" #'affe-find-no-ignore)
  (define-key +embark-buffer-keymap "b" #'consult-buffer)
  (define-key +embark-buffer-keymap "B" #'consult-project-buffer)
  (define-key +embark-buffer-keymap "f" #'find-file)

  (define-key embark-file-map "L" #'copy-file-link-for-org)
  (add-to-list 'embark-become-keymaps '+embark-buffer-keymap))

(use-package embark-consult
  :after (embark consult))


(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("C-x B"   . consult-project-buffer)
         ("C-x r b" . consult-bookmark)
         ("C-c s s" . consult-ripgrep)
         ("M-s g"   . consult-ripgrep)
         ("M-s r"   . consult-isearch-history)
         ("M-g M-g" . consult-goto-line)
         ("M-y"     . consult-yank-pop)
         ("C-x c i" . consult-imenu)
         ("M-g i" . consult-imenu)
         ("C-M-s"   . consult-line)
         ("C-M-S-s" . consult-line-multi)
         (:map minibuffer-local-map
               ("M-s" . consult-history)
               ("M-r" . consult-history)))
  :init
  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  (setq consult-narrow-key "<")
  (defun +consult-skip-encrypted-pdf-preview-a (fn file)
    "Do not preview encrypted PDF FILE with Consult."
    (if (and (string-match-p "\\.[pP][dD][fF]\\'" file)
             (require 'pdf-info nil t)
             (unwind-protect
                 (ignore-errors (pdf-info-encrypted-p file))
               (ignore-errors (pdf-info-close file))))
        nil
      (funcall fn file)))
  (advice-add 'consult--find-file-temporarily
              :around #'+consult-skip-encrypted-pdf-preview-a)
  ;; Courtesy: James Cherti
  (setq consult-async-input-debounce 0.05
      consult-async-input-throttle 0.1
      consult-async-refresh-delay 0.05)

  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  (advice-add #'register-preview :override #'consult-register-window)
  (advice-add #'multi-occur :override #'consult-multi-occur))


(use-package marginalia
  :demand t
  :config
  (marginalia-mode))

(use-package orderless
  :init
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion))))
  :config
  (setq orderless-component-separator 'orderless-escapable-split-on-space)
  (defun orderless-flex-if-twiddle (pattern _index _total)
    (when (string-suffix-p "~" pattern)
      `(orderless-flex . ,(substring pattern 0 -1))))

  ;; (defun orderless-first-initialism (pattern index _total)
  ;;   (if (= index 0) 'orderless-initialism))

  (defun orderless-without-if-bang (pattern _index _total)
    (cond
     ((equal "!" pattern)
      '(orderless-literal . ""))
     ((string-prefix-p "!" pattern)
      `(orderless-without-literal . ,(substring pattern 1)))))

  (setq orderless-style-dispatchers '(orderless-flex-if-twiddle
                                      orderless-without-if-bang)))

(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode t)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package hippie-exp
  :ensure nil
  :init
  (setq hippie-expand-try-functions-list '(try-expand-dabbrev
                                           try-expand-dabbrev-all-buffers
                                           try-expand-dabbrev-from-kill
                                           try-complete-file-name-partially
                                           try-complete-file-name
                                           try-expand-all-abbrevs
                                           try-expand-line
                                           try-expand-list
                                           try-complete-lisp-symbol-partially
                                           try-complete-lisp-symbol))
  :bind ("M-/" . hippie-expand))


(use-package corfu
  :hook ((prog-mode text-mode comint-mode) . corfu-mode)
  :bind (:map corfu-map
              ("RET" . nil))
  :config
  (setq-default corfu-auto t
                corfu-auto-delay 0.04
                corfu-auto-prefix 2
                corfu-preselect 'valid
                corfu-count 3
                corfu-max-width 120
                corfu-on-exact-match nil)

  (defun text-corfu-configuration()
    (setq-local corfu-auto-prefix 3
                corfu-auto-delay 0.2))

  (add-hook 'text-mode-hook #'text-corfu-configuration)
  (setq corfu-popupinfo-delay '(2.0 . 1.0))
  (add-to-list 'completion-category-overrides `(lsp-capf (styles ,@completion-styles)))
  (add-hook 'corfu-mode-hook 'corfu-history-mode)
  (add-hook 'corfu-mode-hook 'corfu-echo-mode)

  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables 'corfu-history)))

(use-package nerd-icons-corfu
  :after (corfu)
  :demand t
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))


(use-package yasnippet
  :ensure yasnippet
  :hook ((prog-mode text-mode) . yas-minor-mode)
  :config
  (setq yasnippet-snippets-dir (expand-file-name "snippets" user-emacs-directory))
  (setq yas-snippet-dirs `(,yasnippet-snippets-dir))
  :diminish (yas-minor-mode . "Ⓨ"))

(use-package yasnippet-capf
  :after (corfu)
  :demand t
  :config
  (defun +yasnippet-capf()
    (add-hook 'completion-at-point-functions #'yasnippet-capf 30 t))
  (setq yasnippet-capf-max-search-distance 20)
  (add-hook 'yas-minor-mode-hook #'+yasnippet-capf)
  (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(use-package autoinsert
  :ensure nil
  :demand t
  :config
  (defun +autoinsert-yas-expand()
    "Replace text in yasnippet template."
    (let ((yas-indent-line nil))
      (yas-expand-snippet (buffer-string) (point-min) (point-max))))

  (auto-insert-mode t)
  (setq auto-insert-directory (expand-file-name "auto-insert" user-emacs-directory))


  (add-to-list 'auto-insert-alist '((php-ts-mode . "PHP source code") . ["php.template" +autoinsert-yas-expand]))
  (add-to-list 'auto-insert-alist '((go-ts-mode . "Go source code") . ["go.template" +autoinsert-yas-expand]))
  (add-to-list 'auto-insert-alist '((sh-mode . "Shell scripts") . ["sh.template" +autoinsert-yas-expand]))
  (add-to-list 'auto-insert-alist '((sh-mode . "Shell scripts") . ["sh.template" +autoinsert-yas-expand]))
  (add-to-list 'auto-insert-alist '((emacs-lisp-mode . "Elisp source code") . ["el.template" +autoinsert-yas-expand]))
  (add-to-list 'auto-insert-alist '(("blog-src/.*\\.org" . "Hugo blog") . ["hugo-org.template" +autoinsert-yas-expand]))

  (setq auto-insert-query nil))

(provide 'core-completion)
