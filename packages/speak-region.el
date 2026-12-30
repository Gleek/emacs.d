;;; speak-region.el ---                                  -*- lexical-binding: t; -*-

;; Copyright (C) 2022 Umar Ahmad
;; Created: February 19, 2022
;; Modified: February 19, 2022
;; Version: 0.0.1
;; Author: Umar Ahmad
;;; Commentary:

;; 

;;; Code:
(defvar speak-tmp-file-name "speak-region.wav")
(defvar speak-speed "280")

(defvar speak-region-debug nil)

(defun speak-region-pdf()
  (interactive)
  (require 'pdf-tools)
  (speak-region (mapconcat 'identity (pdf-view-active-region-text) "\n")))

(defun speak-region-buf()
  (interactive)
  (speak-region (buffer-substring-no-properties (region-beginning) (region-end))))

(defun speak-region--clean(str)
  "Clean the STR to make it readable."
  (let* ((hyphenated-join (replace-regexp-in-string "\\(.\\)[-­]\n" "\\1" str))
         (joined-lines (replace-regexp-in-string "\\(.+\\)\n" "\\1 " hyphenated-join))
         (padded-lines (replace-regexp-in-string "\n+" "\n\n" joined-lines))
         (str (shell-quote-argument padded-lines)))
    str))

(defun speak-region(buf-str)
  "Cleans and plays the string using say and mpv.
`BUF-STR' is the string to read."
  (let* ((str (speak-region--clean buf-str))
         (file-name (expand-file-name speak-tmp-file-name (temporary-file-directory)))
         (command (format "say -r %s -o %s --data-format=LEF32@22050 %s && mpv %s\n"
                          speak-speed
                          file-name
                          str
                          file-name)))
    (if speak-region-debug (message "Running: %s" command))
    (start-process-shell-command "say" nil
                                 command)))

(provide 'speak-region)
;;; speak-region.el ends here
