;;; core-tools.el --- Core utility tools and packages for Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; This file contains a collection of essential utility tools and packages
;; that enhance the Emacs experience.  It includes file management utilities,
;; productivity enhancements, external integrations like AI assistants (gptel),
;; and various other convenience features.

;;; Code:

(setq url-configuration-directory (concat CACHE-DIR "url"))
(setq gamegrid-user-score-file-directory (concat CACHE-DIR "games"))
(defun copy-file-name-to-clipboard ()
  "Copy the current buffer file name to the clipboard."
  (interactive)
  (let ((filename (if (equal major-mode 'dired-mode)
                      default-directory
                    (buffer-file-name))))
    (when filename
      (kill-new filename)
      (message "Copied buffer file name '%s' to the clipboard." filename))))

(defun insert-date ()
  "Insert a timestamp according to locale's date and time format."
  (interactive)
  (insert (format-time-string "%c" (current-time))))

(defun rename-file-and-buffer ()
  "Rename the current buffer and file it is visiting."
  (interactive)
  (let ((filename (buffer-file-name)))
    (if (not (and filename (file-exists-p filename)))
        (message "Buffer is not visiting a file!")
      (let ((new-name (read-file-name "New name: " filename)))
        (cond
         ((vc-backend filename) (vc-rename-file filename new-name))
         (t
          (rename-file filename new-name t)
          (set-visited-file-name new-name t t)))))))

(defun html2text ()
  "Replacement for standard html2text using shr."
  (interactive)
  (shr-render-region (point-min) (point-max))
  (goto-char (point-min)))


(defun capitalize-first-char (&optional string)
  "Capitalize only the first character of the input STRING."
  (when (and string (> (length string) 0))
    (let ((first-char (substring string nil 1))
          (rest-str   (substring string 1)))
      (concat (capitalize first-char) rest-str))))

(defun insert-uuid ()
  (interactive)
  (shell-command "echo -n \"$(uuidgen)\"" t))

(defun sort-lines-nocase ()
  (interactive)
  (let ((sort-fold-case t))
    (call-interactively 'sort-lines)))

(defun remind (time message)
  "Set a reminder to notify after TIME with MESSAGE.
TIME is a string consisting of a number followed by 's', 'm', or 'h'. (e.g., 10s, 5m, 1h)"
  (interactive "sTime: \nsMessage: ")
  (let* ((unit (substring time -1))
         (number (string-to-number (substring time 0 -1)))
         (seconds (cond
                   ((string= unit "s") number)
                   ((string= unit "m") (* 60 number))
                   ((string= unit "h") (* 3600 number))
                   (t (error "Invalid time format. Use 's' for seconds, 'm' for minutes, or 'h' for hours.")))))
    (run-at-time seconds
                 nil
                 (lambda (msg)
                   (alert msg :title "Reminder")
                   (play-sound-file (concat RES-DIR "bell.wav")))
                 message)))

(use-package emacs :ensure nil
  :bind (("C-c r". rename-file-and-buffer)
         ([f5] . kmacro-edit-macro)))

(use-package image-mode :ensure nil
  :init
  (defun +scale-image()
    (when (eq major-mode 'image-mode)
      (scale-image)))
  (defun scale-image-register-hook ()
    "Register the image scaling hook."
    (add-hook 'text-scale-mode-hook '+scale-image))

  (defun +image-enable-horizontal-scroll ()
    "Enable horizontal trackpad scrolling in the current image buffer."
    (setq-local mouse-wheel-tilt-scroll t))

  (defun +image-scroll-horizontally (event)
    "Pan the image under horizontal scroll EVENT."
    (interactive "e")
    (let ((window (posn-window (event-start event))))
      (when (window-live-p window)
        (with-selected-window window
          (let* ((pixels (car-safe (nth 4 event)))
                 (columns (cond ((not (numberp pixels)) (event-line-count event))
                                ((zerop pixels) 0)
                                (t (max 1 (round (abs pixels) (frame-char-width))))))
                 (right (eq (event-basic-type event) 'wheel-right)))
            (image-forward-hscroll
             (if (eq right (not mouse-wheel-flip-direction)) columns (- columns))))))))

  :hook ((image-mode . scale-image-register-hook)
         (image-mode . +image-enable-horizontal-scroll))
  :bind (:map image-mode-map
              ("<wheel-left>" . +image-scroll-horizontally)
              ("<wheel-right>" . +image-scroll-horizontally)
              ("<double-wheel-left>" . +image-scroll-horizontally)
              ("<double-wheel-right>" . +image-scroll-horizontally)
              ("<triple-wheel-left>" . +image-scroll-horizontally)
              ("<triple-wheel-right>" . +image-scroll-horizontally)
              ("C-f" . image-forward-hscroll-small)
              ("C-b" . image-backward-hscroll-small)
              ("M-f" . image-forward-hscroll-large)
              ("M-b" . image-backward-hscroll-large)
              ("C-n" . image-forward-vscroll-small)
              ("C-p" . image-backward-vscroll-small)
              ("t" . image-get-ocr-text)
              ("T" . image-get-ocr-pdf))
  :config
  (defun image-get-ocr-text()
    (interactive)
    (async-shell-command (format "tesseract %s -" (shell-quote-argument (buffer-file-name)))
                         (format "*tesseract-ocr-%s*"
                                 (file-name-nondirectory (buffer-file-name)))))

  (defun image-get-ocr-pdf()
    (interactive)
    (let ((file (make-temp-file "ocr-")))
      (message "pdf file %s" file)
      (shell-command (format "tesseract %s %s --psm 12 pdf" (shell-quote-argument (buffer-file-name)) file)
                     nil nil)
      (display-buffer (find-file-noselect (format "%s.pdf" file)))))

  (defun image-forward-hscroll-small()
    (interactive)
    (image-forward-hscroll 5))

  (defun image-backward-hscroll-small()
    (interactive)
    (image-backward-hscroll 5))

  (defun image-forward-hscroll-large()
    (interactive)
    (image-forward-hscroll 30))

  (defun image-backward-hscroll-large()
    (interactive)
    (image-backward-hscroll 30))

  (defun image-forward-vscroll-small()
    (interactive)
    (image-next-line 5))

  (defun image-backward-vscroll-small()
    (interactive)
    (image-previous-line 5))

  (defun image-forward-vscroll-large()
    (interactive)
    (image-next-line 30))

  (defun image-backward-vscroll-large()
    (interactive)
    (image-previous-line 30))

  (defun scale-image ()
    "Scale the image by the same factor specified by the text scaling."
    (image-transform-set-scale
     (expt text-scale-mode-step
           text-scale-mode-amount))))

(use-package eimp
  :hook (image-mode . eimp-mode)
  :bind (:map eimp-minor-mode-map
              (("<S-down-mouse-1>" . eimp-crop-mouse)))
  :config
  (defun +eimp-remove-background (arg)
    (interactive "P")
    (require 'eimp)
    (let* ((file-name (buffer-file-name))
           (is-jpg (and file-name (or (string= (file-name-extension file-name) "jpg")
                                      (string= (file-name-extension file-name) "jpeg"))))
           (convert-to-png (and is-jpg (y-or-n-p "Convert JPG to PNG before background removal?")))
           (png-file (when convert-to-png (concat (file-name-sans-extension file-name) ".png")))
           ;; Get top 5 colors
           (color-list-command (format "convert %s -format '%%c' -colors 5 histogram:info:- | sort -r | grep -o '#[0-9A-Fa-f]\\{6\\}' | sed 's/(standard input)://'"
                                       (shell-quote-argument file-name)))
           (color-list (split-string (shell-command-to-string color-list-command) "\n" t))
           (chosen-color (if arg
                             (completing-read "Choose a color: " color-list)
                           (car color-list))) ; Use completing-read if arg is provided, otherwise choose the top candidate
           (fuzz-input (if arg
                           (read-string "Enter fuzz percentage: " "20")
                         "20"))
           (fuzz (format "%s%%" fuzz-input))
           (mogrify-args (list "-fuzz" fuzz "-transparent" chosen-color)))
      (if (and is-jpg (not convert-to-png))
          (error "Cannot make JPG images transparent without converting to PNG"))
      (when convert-to-png
        (shell-command (format "convert %s %s" (shell-quote-argument file-name) (shell-quote-argument png-file)))
        (find-file png-file))
      (eimp-mogrify-image mogrify-args)))

  (defun +eimp-crop-coordinate (coordinate displayed original)
    "Map COORDINATE to ORIGINAL pixels, snapping near DISPLAYED edges."
    (cond ((<= coordinate 5) 0)
          ((>= coordinate (- displayed 5)) original)
          (t (round (* coordinate (/ (float original) displayed))))))

  (defun +eimp-crop-frame-coordinates (position)
    "Return frame coordinates for POSITION, including fringes and frame edges."
    (let ((window (posn-window position))
          (xy (posn-x-y position)))
      (if (not (windowp window))
          xy
        (if (memq (posn-area position) '(left-fringe right-fringe))
            (cons (+ (car xy) (car (window-pixel-edges window)))
                  (+ (cdr xy) (cadr (window-inside-pixel-edges window))))
          (eimp-frame-relative-coordinates position)))))

  (defun eimp-crop-mouse (event)
    "Crop to the rectangle selected by Shift-dragging EVENT.
Drag between any two opposite corners of the area to keep."
    (interactive "e")
    (let* ((start (event-start event))
           (window (posn-window start))
           (anchor (posn-object-x-y start)))
      (unless (posn-image start)
        (user-error "No image at mouse"))
      (mouse-set-point event)
      (unless (eimp-get-display-property)
        (backward-char))
      (let* ((spec (eimp-get-image))
             (original (image-size
                        (create-image (eimp-get-image-data)
                                      (plist-get (cdr spec) :type) t :scale 1)
                        t))
             (displayed (posn-object-width-height start))
             (origin (eimp-frame-relative-coordinates start))
             (x1 (+eimp-crop-coordinate (car anchor) (car displayed) (car original)))
             (y1 (+eimp-crop-coordinate (cdr anchor) (cdr displayed) (cdr original)))
             (message-log-max nil)
             x2 y2 width height same-frame)
        (setq origin (cons (- (car origin) (car anchor))
                           (- (cdr origin) (cdr anchor))))
        (message "Crop anchor: (%d, %d); drag to the opposite corner" x1 y1)
        (track-mouse
          (while
              (progn
                (setq event (read-event)
                      same-frame
                      (let ((target (posn-window (event-end event))))
                        (eq (if (windowp target) (window-frame target) target)
                            (window-frame window))))
                (when (and (or (mouse-movement-p event)
                               (memq (event-basic-type event) '(mouse-1 drag-mouse-1)))
                           same-frame)
                  (let* ((position (event-end event))
                         (end (if (equal (posn-image position) (posn-image start))
                                  (posn-object-x-y position)
                                (let ((xy (+eimp-crop-frame-coordinates position)))
                                  (cons (- (car xy) (car origin))
                                        (- (cdr xy) (cdr origin)))))))
                    (setq x2 (+eimp-crop-coordinate (car end) (car displayed) (car original))
                          y2 (+eimp-crop-coordinate (cdr end) (cdr displayed) (cdr original))
                          width (abs (- x2 x1))
                          height (abs (- y2 y1)))
                    (message "Crop: (%d, %d) to (%d, %d), %d x %d pixels"
                             (min x1 x2) (min y1 y2)
                             (max x1 x2) (max y1 y2) width height)))
                (or (mouse-movement-p event)
                    (memq (car-safe event) '(switch-frame select-window))))))
        (when (and (memq (event-basic-type event) '(mouse-1 drag-mouse-1))
                   same-frame
                   width height (> width 0) (> height 0))
          (eimp-mogrify-image
           (list "-crop" (format "%dx%d+%d+%d"
                                 width height (min x1 x2) (min y1 y2))
                 "+repage")))))))


(use-package transient
  :init
  (setq transient-levels-file (concat CACHE-DIR "transient/levels.el")
        transient-values-file (concat CACHE-DIR "transient/values.el")
        transient-history-file (concat CACHE-DIR "transient/history.el")))

(use-package simple-http
  :ensure nil
  :config
  (defun httpd-start-here (directory port)
    (interactive (list (read-directory-name "Root directory: " default-directory nil t)
                       (read-number "Port: " 8017)))
    (setq httpd-root directory)
    (setq httpd-port port)
    (httpd-start)
    (browse-url (concat "http://localhost:" (number-to-string port) "/")))

  (setq httpd-root "~/Development/testing"))

;; (use-package zeal-at-point
;;   :config (setq zeal-at-point-zeal-version "0.3.1"))
;; (use-package howdoi :disabled t)

(when IS-MAC
  (use-package osx-dictionary
    :config
    (+popup-rule "^\\*osx-dictionary\\*" :regexp t :align below :size 0.4)
    :bind (("C-c s D" . osx-dictionary-search-input))))


(use-package alert
  ;; Keep in-process AppleScript through native compilation until Alert #124 lands.
  :ensure (:host github :repo "Gleek/alert")
  :init
  (defvar alert-default-style)
  (setq alert-default-style (if IS-MAC 'osx-notifier 'libnotify)))



(use-package helpful
  :init
  (global-set-key [remap describe-function] #'helpful-callable)
  (global-set-key [remap describe-command]  #'helpful-command)
  (global-set-key [remap describe-variable] #'helpful-variable)
  (global-set-key [remap describe-key]      #'helpful-key)
  (global-set-key [remap describe-symbol]   #'helpful-symbol)
  :config
  (+popup-rule "^\\*[Hh]elp" :regexp t :align below :size 0.35 :select t))


(use-package async
  :init
  (setq async-byte-compile-log-file (concat CACHE-DIR "async-bytecomp.log")))

;; (use-package scratch)

(use-package restclient
  :hook (restclient-mode . display-line-numbers-mode)
  :mode ("\\.rest\\'" . restclient-mode)
  :bind (:map restclient-mode-map (("C-c C-c" . restclient-http-send-current-stay-in-window)
                                   ("C-c C-v" . restclient-http-send-current)
                                   ("C-c n n" . nil)))
  :config
  (+popup-rule "^\\*HTTP Response" :regexp t :align below :size 0.4)
  (+popup-rule "^\\*Restclient Info" :regexp t :align below :size 0.4)
  (add-hook 'restclient-mode-hook
            (lambda()
              (setq imenu-generic-expression '((nil "^[A-Z]+\s+.+" 0)))))

  (defvar +restclient-debug nil)
  (setq +restclient-debug t)
  (setq restclient-inhibit-cookies t)

  (defun +restclient-copy-curl-command ()
    "Formats the request as a curl command and copies the command to the clipboard."
    (interactive)
    (restclient-http-parse-current-and-do
     '(lambda (method url headers entity)
        (let* ((header-args
                (apply 'append
                       (mapcar (lambda (header)
                                 (list "-H" (format "\"%s: %s\"" (car header) (cdr header))))
                               headers)))
               (header-parsed (mapconcat 'identity header-args " "))
               (method-arg (concat "-X" " " method))
               (entity-arg (if (> 0 (string-width entity)) ""
                             (format "-d \x27%s\x27" entity)))
               (curl-command (format "curl %s %s %s %s" header-parsed method-arg url entity-arg)))
          (kill-new curl-command)
          (message "curl command copied to clipboard.")))))

  ;; (defun +rest-client-http-call (orig-fn &rest args)
  ;;   "Make a few modifications before making the call"
  ;;   (let ((gnutls-verify-error t)
  ;;         ;; TODO fix
  ;;         (url-debug +restclient-debug))
  ;;     (message "URL debug => %s" url-debug)
  ;;     (apply orig-fn args)))
  ;; (advice-add '+rest-client-http-call :around #'restclient-http-do)
  )

(use-package request
  :ensure nil
  :config
  (setopt request-storage-directory (concat CACHE-DIR "request/")))


(use-package verb
  :after org
  :bind (:map org-mode-map
              ("C-c C-r" . verb-command-map)))


(use-package speed-type
  :config
  (defun +speed-type-setup (&rest _)
    ;; (variable-pitch-mode t)
    (setq cursor-type 'bar)
    (olivetti-mode)
    (text-scale-set 1))
  (defun +speed-type-skill (wpm)
    "Updated skill according to my targets!"
    (cond ((< wpm 55) "Beginner")
          ((< wpm 60) "Intermediate")
          ((< wpm 70) "Average")
          ((< wpm 85) "Pro")
          ((< wpm 110) "Master")
          (t          "Racer")))
  (advice-add 'speed-type--skill :override '+speed-type-skill)
  (advice-add 'speed-type--setup :after '+speed-type-setup)
  (setq speed-type-default-lang 'English)
  (setq speed-type-gb-dir (concat CACHE-DIR "speed-type/")))




(use-package system-packages
  :bind (("C-c P s" . system-packages-search)
         ("C-c P i" . system-packages-install)
         ("C-c P u" . system-packages-uninstall)
         ("C-c P U" . system-packages-update)
         ("C-c P l" . system-packages-list-installed-packages))
  :config
  (+popup-rule "^\\*system-packages\\*" :regexp t :align below :size 0.4))

(use-package ready-player
  :bind-keymap ("C-c m" . ready-player-minor-mode-map)
  :bind (:map dired-mode-map
              ("E" . +ready-player-enqueue-next))
  :mode ((rx "." (or "mp3" "wav" "flac" "m4a" "aac" "ogg" "opus" "aiff") eos)
         . ready-player-major-mode)
  :custom
  (ready-player-ask-for-project-sustainability nil)
  (ready-player-autoplay nil)
  (ready-player-my-media-collection-location (expand-file-name "~/Music/"))
  :config
  (defun +ready-player-enqueue-next ()
    "Play marked Dired audio files or directories after the current track.
Use Ready Player's existing Dired playlist and search index.
Enables playlist repeat for automatic progression.  Reverting the playlist
Dired buffer discards these temporary additions."
    (interactive)
    (let* ((player (or (ready-player--active-buffer t)
                       (user-error "Open a Ready Player track first")))
           (current (buffer-file-name player))
           (playlist (with-current-buffer player
                       (ready-player--dired-playback-buffer)))
           (files (seq-uniq
                   (seq-filter
                    (lambda (file) (and (ready-player-is-audio-p file)
                                        (not (equal file current))))
                    (mapcan (lambda (path)
                              (if (file-directory-p path)
                                  (sort (directory-files-recursively path ".") #'string-lessp)
                                (list path)))
                            (dired-get-marked-files))))))
      (unless files (user-error "No other audio files selected"))
      (with-current-buffer playlist
        (save-excursion
          (dolist (file files)
            (when (dired-goto-file file) (dired-kill-line 1)))
          (unless (dired-goto-file current)
            (user-error "Current track is missing from the playback list"))
          (forward-line 1)
          (let ((inhibit-read-only t))
            (dired-insert-directory default-directory
                                    (concat dired-actual-switches " -d") files))))
      (setq ready-player-repeat 'playlist)
      (ready-player--index-dired-buffer playlist)
      (ready-player--refresh)
      (message "Play next: %d audio file(s)" (length files))))
  (when IS-MAC
    (ready-player-macos-use-sf-symbols))
  (define-key ready-player-minor-mode-map (kbd "d")
              (lambda () (interactive) (dired "~/Music/")))
  (ready-player-mode +1))

(use-package bongo
  :bind (("C-c b s" . bongo-seek)
         ("C-c b b" . +jump-to-music)
         ("C-c b P" . bongo-playlist)
         ("C-c b i" . bongo-show)
         ("C-c b n" . bongo-play-next)
         ("C-c b x" . +bongo-playlist-terminate)
         ("C-c b R" . +bongo-playlist-random-toggle)
         ("C-c b r" . bongo-play-random)
         ("C-c b p" . bongo-play-previous)
         ("C-c b SPC" . bongo-pause/resume)
         (:map bongo-dired-library-mode-map
               ("e" . +bongo-dired-append-enqueue-and-next)))
  :config
  ;; Courtesy: Protesilaos
  (defun +bongo-playlist-reset ()
    "Stop playback and reset `bongo' playlist marks.
To reset the playlist is to undo the marks produced by non-nil
`bongo-mark-played-tracks'."
    (interactive)
    (when (bongo-playlist-buffer-p)
      (bongo-stop)
      (bongo-reset-playlist)))
  (defun +bongo-playlist-random-toggle ()
    "Toggle `bongo-random-playback-mode' in playlist buffers."
    (interactive)
    (with-bongo-playlist-buffer
     (if (eq bongo-next-action 'bongo-play-random-or-stop)
         (bongo-progressive-playback-mode)
       (bongo-random-playback-mode))))
  (defun +bongo-playlist-play-random()
    (interactive)
    (unless (bongo-playlist-buffer)
      (bongo-playlist-buffer))
    (when (or (bongo-playlist-buffer-p)
              (bongo-library-buffer-p))
      (unless (bongo-playing-p)
        (with-current-buffer (bongo-playlist-buffer)
          (bongo-play-random)
          (bongo-random-playback-mode)
          (bongo-recenter)))))
  (defun +bongo-playlist-terminate ()
    "Stop playback and clear the entire `bongo' playlist buffer.
Contrary to the standard `bongo-erase-buffer', this also removes
the currently playing track."
    (interactive)
    (when (bongo-playlist-buffer-p)
      (bongo-stop)
      (bongo-erase-buffer)))
  (defun +bongo-dired-append-enqueue-and-next (&optional n maybe-display-playlist)
    "Append the Dired track at point to the playlist, then move down."
    (interactive (list (prefix-numeric-value current-prefix-arg)
                       'maybe-display-playlist))
    (bongo-dired-append-enqueue-lines n maybe-display-playlist)
    (dired-next-line 1))
  (setq bongo-default-directory "~/Music")
  (setq bongo-prefer-library-buffers nil)
  (setq bongo-mark-played-tracks t)
  (setq bongo-insert-whole-directory-trees t)
  (setq bongo-display-inline-playback-progress t)
  (setq bongo-mode-line-indicator-mode nil)
  (setq bongo-header-line-mode nil)
  (setq bongo-logo nil)
  (setq bongo-display-track-icons nil)
  (setq bongo-display-track-lengths nil)
  (setq bongo-display-header-icons nil)
  (setq bongo-display-playback-mode-indicator t)

  (setq bongo-enabled-backends '(mpv))
  (setq bongo-vlc-program-name "vlc")

  ;; Courtesy: Protesilaos
  (defun +bongo-playlist-buffer-no-banner ()
    "Set up a Bongo playlist buffer without its header commentary.
To be advised as override for `bongo-default-playlist-buffer'.
To actually enable this, evaluate `+bongo-remove-headers'."
    (with-current-buffer (get-buffer-create bongo-default-playlist-buffer-name)
      (unless (derived-mode-p 'bongo-playlist-mode)
        (bongo-playlist-mode))
      (current-buffer)))
  (defun +bongo-library-buffer-no-banner ()
    "Set up a Bongo library buffer without its header commentary.
To be advised as override for `bongo-default-library-buffer'.

To actually enable this, evaluate `+bongo-remove-headers'."
    (with-current-buffer (get-buffer-create bongo-default-library-buffer-name)
      (unless (derived-mode-p 'bongo-library-mode)
        (bongo-library-mode))
      (current-buffer)))
  (defun +bongo-remove-headers ()
    "Remove comment headers from Bongo buffers."
    (advice-add 'bongo-default-playlist-buffer :override #'+bongo-playlist-buffer-no-banner)
    (advice-add 'bongo-default-library-buffer :override #'+bongo-library-buffer-no-banner))
  (+bongo-remove-headers)

  (defun +jump-to-music()
    (interactive)
    (dired bongo-default-directory)
    (bongo-dired-library-mode)
    (setq-local bongo-playlist-buffer bongo-default-playlist-buffer-name)))


(use-package keepass-mode)
(use-package keepass-mode-plus
  :ensure nil
  ;; Load the validation advice before `keepass-mode' handles the first file.
  :bind (("C-c s p" . keepass-quick-switch)
         (:map keepass-mode-map
               ("s" . +keepass-search)))
  :config
  (setq keepass-password-file (secret-get keepass-password-file)))

(use-package totp
  :commands (totp-copy-pin-as-kill totp-display)
  :bind ("C-c s P" . totp-display)
  :config
  (add-to-list 'auth-sources (secret-get auth-source-file))
  ;; epg version >= 2.4.1 doesn't work with emacs without it
  ;; (fset 'epg-wait-for-status 'ignore)
  ;; This shouldn't be done as it might corrupt files
  (defvar auth-source-timer nil)
  ;; Courtesy : Mickey Peterson
  (defun totp-display (auth)
    "Select a TOTP AUTH from `auth-sources' and display its TOTP."
    (interactive
     (list
      (let ((candidates (mapcar
                         (lambda (auth)
                           (cons (format "User '%s' on %s"
                                         (propertize (plist-get auth :user) 'face 'font-lock-keyword-face)
                                         ;; removes "TOTP:" prefix from the host name
                                         (propertize (substring (plist-get auth :host) 5) 'face 'font-lock-string-face))
                                 auth))
                         (seq-filter (lambda (auth) (string-prefix-p "TOTP:" (plist-get auth :host)))
                                     (auth-source-search :max 10000)))))
        (if auth-source-timer
            (cancel-timer auth-source-timer))
        (setq auth-source-timer (run-with-timer 100 nil (lambda () (auth-source-forget-all-cached))))
        (cdr (assoc (completing-read "Pick a TOTP> " candidates) candidates)))))
    (let ((code (totp (funcall (plist-get auth :secret)))))
      (message "Your TOTP for '%s' is: %s (sent to kill ring)"
               (propertize (plist-get auth :host) 'face 'font-lock-keyword-face)
               (propertize code 'face 'font-lock-string-face))
      (kill-new code)
      code)))

(use-package proced
  :ensure nil
  :commands proced
  :config
  (setq-default proced-auto-update-flag t)
  (setq proced-auto-update-interval 1)
  (setq proced-descend t)
  (setq proced-filter 'user))
(use-package proced-narrow
  :after proced
  :diminish
  :bind (:map proced-mode-map
              ("/" . proced-narrow)))

(use-package qalc
  :commands (qalc-completing-read)
  :ensure (:fetcher github :repo "gleek/qalc.el"))

(use-package calc
  :ensure nil
  :bind ("C-*" . calc)
  :config
  (+popup-rule "^\\*Calc" :regexp t :align below :size 0.4 :select t :escape nil)

  ;; TODO: fixme error("Eager macro-expansion failure: %S" (void-variable ))
  ;; (defmath tzconv(dt tz &optional tz2)
  ;;   ;; if only tz is present assume that the dt is in local timezone and convert to tz
  ;;   ;; if both tz and tz2 are present assume dt is in tz timezone and convert to tz2
  ;;   (if tz2
  ;;       :"unixtime(unixtime(dt) + tzone(tz) - tzone(tz2))"
  ;;       :"unixtime(unixtime(dt)+tzone()-tzone(tz))"))
  (setq math-additional-units
        '(
          (GiB "1024 * MiB" "Giga Byte")
          (MiB "1024 * KiB" "Mega Byte")
          (KiB "1024 * B" "Kilo Byte")
          (B nil "Byte")
          (Gib "1024 * Mib" "Giga Bit")
          (Mib "1024 * Kib" "Mega Bit")
          (Kib "1024 * b" "Kilo Bit")
          (b "B / 8" "Bit"))
        math-units-table nil))

(use-package vertico-calc :ensure nil
  :after vertico
  :bind ("M-*" . vertico-calc))

(use-package calc-currency
  :ensure (:fetcher github :repo "jws85/calc-currency")
  :commands (calc-currency-load)
  :after (:any calc vertico-calc)
  :demand t
  :config
  (setq calc-currency-exchange-rates-file
        (concat CACHE-DIR "calc-currency-exchange-rates.el"))
  ;; (calc-currency-update-file)
  (calc-currency-load))


(use-package shortdoc :ensure nil
  :bind ("C-h s" . shortdoc-display-group))

(use-package impostman :ensure nil
  :commands (impostman-import-file impostman-import-string +impostman-import-only-collection)
  :config
  (defun +impostman-import-only-collection()
    (interactive)
    (let* ((collection (impostman-read-collection-filename))
           (output-name "restclient")
           (output-alist (impostman--get-output-alist output-name)))
      (impostman-parse-file collection nil output-alist))))


(defun reset-line-spacing()
  (setq-local line-spacing 0.0))

(use-package artist
  :ensure nil
  :hook (artist-mode . reset-line-spacing))

(use-package ascii-art-to-unicode)

(use-package uniline
  :init
  (autoload 'uniline-mode "uniline" "Major mode for editing uniline text files." t)
  :commands (unline-mode)
  :bind (:map uniline-mode-map
              ("`" . uniline-launch-interface))
  :config
  (add-hook 'uniline-mode-hook 'reset-line-spacing)
  (add-hook 'uniline-mode-hook 'picture-mode)
  (require 'uniline-transient))



(use-package epaint :ensure nil
  :load-path "packages/epaint/"
  :commands (epaint))

(use-package +sync-remote
  :commands +sync-remote-start
  ;; Need to load early so that the custom variables can be marked safe to be used in .dir-locals.
  :bind ("C-c x a z" . +sync-remote-start)
  :ensure nil)

(use-package awqat
  :ensure (:fetcher github :repo "zkry/awqat")
  :bind ("C-c a s" . awqat-times-for-day)
  :config
  (setq calendar-latitude  (nth 0 (secret-get current-location))
        calendar-longitude (nth 1 (secret-get current-location)))
  (setq awqat-asr-hanafi t)
  (setq awqat-prayer-safety-offsets '(0.0 0.0 0.0 0.0 0.0 0.0))
  (awqat-set-preset-karachi-university-of-islamic-sciences))

(when IS-MAC
  (defun play-sound-mac(sound)
    (start-process "org-clock-play-notification" nil
                   "afplay" (plist-get (cdr sound) :file)))
  (advice-add 'play-sound :override 'play-sound-mac))

(when IS-ANDROID
  (advice-add 'play-sound :override 'ignore))


(use-package emacs
  :ensure nil
  :init
  (setq nsm-settings-file (concat CACHE-DIR "network-security.data")))


(use-package keycast
  :bind ("C-c t k" . +toggle-keycast)
  :config
  (setq keycast-mode-line-insert-after '(:eval (doom-modeline-format--main)))
  (defun +toggle-keycast()
    (interactive)
    (if (member '("" keycast-mode-line) global-mode-string)
        (progn (setq global-mode-string (delete '("" keycast-mode-line) global-mode-string))
               (remove-hook 'pre-command-hook 'keycast--update)
               (message "Keycast disabled"))
      (add-to-list 'global-mode-string '("" keycast-mode-line))
      (add-hook 'pre-command-hook 'keycast--update t)
      (message "Keycast enabled"))))


(provide 'core-tools)

;;; core-tools.el ends here
