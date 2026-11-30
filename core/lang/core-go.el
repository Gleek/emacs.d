;;  go install golang.org/x/tools/gopls@latest -*- lexical-binding: nil; -*-
;;  go install github.com/fatih/gomodifytags@latest
;;  go install github.com/go-delve/delve/cmd/dlv@latest
;;  go install github.com/rogpeppe/godef@latest
;;  go install github.com/motemen/gore/cmd/gore@latest
;;  DEPRECATED: go get -u github.com/stamblerre/gocode
;;  go install golang.org/x/tools/cmd/godoc@latest
;;  go install golang.org/x/tools/cmd/goimports@latest
;;  go install golang.org/x/tools/cmd/gorename@latest
;;  go install github.com/vburenin/ifacemaker@latest
;;
;; https://golangci-lint.run/usage/install/#local-installation
;; brew install golangci-lint
;; curl -sSfL https://raw.githubusercontent.com/golangci/golangci-lint/master/install.sh | sh -s -- -b $(go env GOPATH)/bin v1.31.0

;;; Code:

;; (setq auto-mode-alist (delete '("\\.go\\'" . go-ts-mode) auto-mode-alist))

;; DAP support: https://emacs-lsp.github.io/dap-mode/page/configuration/#go
;; if you want to launch a binary or test to debug, use "Go Dlv Launch File Configuration"
;; if you want to debug current test function inside test file use "Go Dlv Test Current Function Configuration"
;; if you want to debug current subtest put your cursor on this subtest and use "Go Dlv Test Current Subtest Configuration"
;; if you want to debug already running application select "Go Dlv Attach Configuration"




(push '(go-dot-mod-mode . go-mod-ts-mode) major-mode-remap-alist)
(push '(go-mode . go-ts-mode) major-mode-remap-alist)

(defun +gofmt-before-save()
  (interactive)
  (require 'go-mode)
  (when (or (eq major-mode 'go-mode)
            (eq major-mode 'go-ts-mode))
    (gofmt)))

(defun go-guess-package-name()
  "Guess the package name of the current buffer."
  (save-excursion
    (goto-char (point-min))
    (if (re-search-forward "^package[ \t]+\\([a-zA-Z0-9_]+\\)" nil t)
        (match-string 1)
      nil)))

(defun go-interface-to-struct (&optional arg struct-name)
  "Run imply on the interface at point.
With prefix argument ARG, create a new buffer for the output.
STRUCT-NAME can be used to specify the name of the struct to be created.

Expects imply installed (`go install github.com/gleek/imply@latest`) and in the path."
  (interactive "P")
  (let* ((interface-name (thing-at-point 'symbol))
         (file-name (buffer-file-name))
         (package-name (file-name-nondirectory (directory-file-name (file-name-directory file-name))))
         (default-struct-name (concat interface-name "Impl"))
         (struct-name (or struct-name (read-string (format "Struct name (default %s): " default-struct-name)
                                                   nil nil default-struct-name)))
         (imply-command (format "imply %s %s %s" file-name interface-name struct-name))
         (imply-output (shell-command-to-string imply-command))
         (struct-start (string-match "type " imply-output))
         (filtered-output (if struct-start
                              (substring imply-output struct-start)
                            imply-output)))
    (if arg
        ;; Create a new buffer and insert the output
        (with-current-buffer (get-buffer-create (concat "*imply-" interface-name "*"))
          (erase-buffer)
          (insert imply-output)
          (go-ts-mode)
          (switch-to-buffer (current-buffer)))
      ;; Insert the output after the interface in the current buffer
      (save-excursion
        (forward-list)
        (insert "\n" filtered-output)))))


(defun +generate-interface(&optional arg)
  "Generate interface from struct using ifacemaker.
Requires go install github.com/vburenin/ifacemaker@latest.
Call with prefix arg to create a new buffer with the interface definition."
  (interactive "P")
  (let* ((struct-name (thing-at-point 'symbol))
         (package-name (if arg (read-string "Package name: " (go-guess-package-name)) "dummy"))
         (interface-name (read-string "Interface name: " (format "I%s" struct-name)))
         (file-name (buffer-file-name))
         (shell-command (format "ifacemaker -f=%s -s=%s -i=%s  -p=%s -c=' '" file-name struct-name interface-name package-name))
         (output (shell-command-to-string shell-command))
         (output (substring output (string-match "package " output)))
         ;; Just get string from the "interface" line
         (interface (substring output (string-match "type.*interface" output))))
    ;; If called with prefix arg, create a new buffer otherwise just insert the interface definition in current buffer
    (if arg
        (with-current-buffer (get-buffer-create (format "*interface-%s" struct-name))
          (erase-buffer)
          (go-ts-mode)
          (insert output)
          (goto-char (point-min))
          (display-buffer (current-buffer)))
      (progn
        ;; Go to beginning of line and insert the interface
        (beginning-of-line)
        (insert (format "%s" interface))))))

(use-package go-tag
  :after (go-ts-mode)
  :demand t
  :commands (+go-tag-add)
  :config
  (defun +go-tag-add(arg)
    (interactive "P")
    (if (eq arg nil)
        (let ((go-tag-args '("-transform" "camelcase")))
          (call-interactively 'go-tag-add))
      (let ((go-tag-args nil))
        (call-interactively 'go-tag-add)))))

(use-package go-ts-mode
  :ensure nil
  :mode "\\.go\\'"
  :bind (:map go-ts-mode-map
              ("C-z a" . +go-tag-add)
              ("C-z i" . +generate-interface)
              ("C-z s" . go-interface-to-struct))
  :config
  (add-hook 'go-ts-mode-hook (lambda() (setq-local format-all-formatters '(("Go" goimports)))))
  ;; (add-hook 'go-ts-mode-hook (lambda() (require 'dap-dlv-go)))
  (add-hook 'before-save-hook '+gofmt-before-save)
  (set-default (if (boundp 'go-ts-indent-offset)
                   'go-ts-indent-offset
                 'go-ts-mode-indent-offset)
               tab-width))


;; git clone https://github.com/cweill/gotests
;; cd gotests/gotests
;; go build
;; cp gotests $GOPATH/bin/.
(use-package go-gen-test
  :bind (:map go-ts-mode-map
              ("C-z t" . go-gen-test-dwim)))

(use-package go-mode
  :bind (:map go-mode-map
              ("C-z a" . +go-tag-add)
              ("C-c C-d" . nil))
  :config
  ;; (setq dap-go-debug-program `("node" ,(concat dap-go-debug-path "/extension/dist/debugAdapter.js")))
  (setq gofmt-command "goimports")
  (add-hook 'before-save-hook '+gofmt-before-save))


(use-package gorepl-mode
  :hook ((go-mode go-ts-mode) . gorepl-mode)
  :bind (:map gorepl-mode-map
              ("C-c C-g" . nil)))

(use-package go-playground
  :init
  (setq go-playground-basedir (expand-file-name "src/example.com/playground/" (getenv "GOPATH"))))

(use-package flycheck-golangci-lint
  ;; Not needed separately as handled by https://github.com/nametake/golangci-lint-langserver
  :disabled t
  :hook ((go-mode go-ts-mode) . +go-setup-checkers)
  :config
  (add-to-list 'flycheck-checker-max-level '(golangci-lint . warning))
  (setq flycheck-golangci-lint-enable-linters
        '("bodyclose" "depguard" "dupl" "errcheck" "exhaustive" "funlen" "gochecknoinits" "goconst"
          "gocritic" "gocognit" "gofmt" "goimports" "revive" "gosec" "gosimple" "govet" "ineffassign" "lll"
          "misspell" "noctx" "rowserrcheck" "staticcheck" "typecheck" "unparam" "unused"
          "whitespace" "gomodguard" "sqlclosecheck" "errcheck"))

  (defun +go-setup-checkers()
    (flycheck-golangci-lint-setup)
    ;; Demote golangci errors to warning
    (setq-local flycheck-local-checkers-chain '((lsp . golangci-lint)))))




(provide 'core-go)
