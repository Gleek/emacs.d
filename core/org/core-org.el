;;; core-org.el ---                                  -*- lexical-binding: t; -*-

;; Copyright (C) 2025 Umar Ahmad
;; Created: February 08, 2025
;; Modified: February 08, 2025
;; Version: 0.0.1
;; Author: Umar Ahmad
;;; Commentary:

;; Main file that loads all org-files

;;; Code:
(defvar +org-directory
  (if IS-ANDROID
      "/storage/emulated/0/Org files/"
    "~/Dropbox/org-files/"))
(use-package org)
(use-package core-org-tools :demand t :ensure nil)
(use-package core-org-ui :demand t :ensure nil)
(use-package core-gtd :demand t :ensure nil)
(use-package core-org-notes :demand t :ensure nil)

(provide 'core-org)
;;; core-org.el ends here
