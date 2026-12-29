;;; consult-projectile-plus.el ---                                  -*- lexical-binding: t; -*-

;; Copyright (C) 2022 Umar Ahmad
;; Created: May 15, 2022
;; Modified: May 15, 2022
;; Version: 0.0.1
;; Author: Umar Ahmad
;;; Commentary: Extensions for consult-projectile.el

;; 

;;; Code:

(require 'consult-projectile)
(require 'embark)
(require 'projectile)

(defvar consult-projectile-switch-action nil)
(defvar embark-projectile-project-actions (define-keymap))

(defun consult-projectile-remove-this-project()
  (projectile-remove-current-project-from-known-projects))

(defun consult-projectile-find-file-manually()
  (call-interactively 'find-file))

(defun consult-projectile-new-agent-shell()
  "Open a new agent-shell instance."
  (let ((current-prefix-arg '(4)))
    (call-interactively 'agent-shell)))

(cl-defun consult-projectile-embark-with-project-directory
    (&rest args &key run target type &allow-other-keys)
  "Run an Embark action from the selected projectile project."
  (let ((default-directory
         (if (eq type 'consult-projectile-project)
             (file-name-as-directory (expand-file-name target))
           default-directory)))
    (apply run args)))

(defvar consult-projectile-embark-actions
  '(("o" "default" "jump to project buffer or file" 'consult-projectile)
    ("f" "find-file" "jump to a project file" 'consult-projectile-find-file)
    ("v" "vc" "open project in vc-dir / magit / monky" 'projectile-vc)
    ("d" "find-directory" "jump to a project directory" 'consult-projectile-find-dir)
    ("D" "dired" "open project in dired" 'projectile-dired)
    ("b" "buffer" "jump to a project buffer" 'consult-projectile-switch-to-buffer)
    ("B" "beads" "open Beads for project" 'beads)
    ("m" "manual-find-file" "find file manually from project root" 'consult-projectile-find-file-manually)
    ("a" "affe" "find file with affe" 'affe-find)
    ("z" "affe-no-ignore" "find file with affe" 'affe-find-no-ignore)
    ("s" "rg" "search project with rg" 'consult-ripgrep)
    ("k" "kill" "kill all project buffers" 'projectile-kill-buffers)
    ("K" "remove" "remove project from known projects" 'consult-projectile-remove-this-project)
    ("Q" "agent-shell" "open agent-shell at project root" 'consult-projectile-new-agent-shell)))

(defvar consult-projectile-embark-actions-prefix
  "consult-projectile-embark-action-")


(defun consult-projectile-plus-bind-actions()
  (mapc
   (lambda (el)
     (define-key embark-projectile-project-actions
                 (car el)
                 (intern (concat consult-projectile-embark-actions-prefix (nth 1 el)))))
   consult-projectile-embark-actions)
  (setq embark-projectile-project-actions
        (make-composed-keymap embark-projectile-project-actions
                              embark-general-map))
  (add-to-list 'embark-keymap-alist '(consult-projectile-project . embark-projectile-project-actions)))

(defun consult-projectile-create-actions-defuns(el)
  `(defun ,(intern
            (concat
             consult-projectile-embark-actions-prefix
             (nth 1 el)))
       (dir) ,(nth 2 el)
       (let ((projectile-switch-project-action ,(nth 3 el)))
         (projectile-switch-project-by-name dir))))

(defmacro consult-projectile-init-defuns()
  `(progn ,@(mapcar
             'consult-projectile-create-actions-defuns
             consult-projectile-embark-actions)))

(defun consult-projectile-plus-init()
  (consult-projectile-init-defuns)
  (consult-projectile-plus-bind-actions)
  (if-let* ((hooks (assq :always embark-around-action-hooks)))
      (cl-pushnew #'consult-projectile-embark-with-project-directory (cdr hooks))
    (push '(:always consult-projectile-embark-with-project-directory)
          embark-around-action-hooks))
  (add-to-list 'embark-post-action-hooks
               '(consult-projectile-embark-action-remove embark--restart)))

(provide 'consult-projectile-plus)
;;; consult-projectile-plus.el ends here
