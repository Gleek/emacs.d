;;; core-ai.el --- AI assistants and LLM integration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Umar Ahmad
;; Created: April 15, 2026
;; Modified: April 15, 2026
;; Version: 0.0.1
;; Author: Umar Ahmad
;;; Commentary:

;; Configuration for AI/LLM tools: gptel with multiple backends
;; (Anthropic, OpenAI, Gemini, Together, Groq, Bedrock, Copilot),
;; presets (coder, architect, fact, google), chat summarization,
;; agent-shell for Claude Code, and claude-code-ide.

;;; Code:

(use-package gptel
  :commands (gptel gptel-send)
  :bind (
         ;; ("C-c q s" . gptel-send)
         ;; ("C-c q r" . gptel-rewrite)
         ("C-c q c" . gptel)
         ("C-c q m" . gptel-menu)
         (:map gptel-mode-map
               ("C-M-<return>" . gptel-send)
               ("C-c C-c" . +gptel-abort-if-running)))
  :config
  (defun +gptel-abort-if-running ()
    "Abort gptel request if one is running in the current buffer.
If no request is active and current mode is derived from `org-mode',
call `org-ctrl-c-ctrl-c' instead."
    (interactive)
    (if-let* ((buf (current-buffer))
               (proc-attrs
                (cl-find-if
                 (lambda (entry)
                   (eq (thread-first (cadr entry)
                                 (gptel-fsm-info)
                                 (plist-get :buffer))
                       buf))
                 gptel--request-alist)))
        (gptel-abort buf)
      ;; No active request: fall back to org-ctrl-c-ctrl-c if in org-mode
      (if (derived-mode-p 'org-mode)
          (org-ctrl-c-ctrl-c)
        (message "No active gptel request in %S" (buffer-name buf)))))

  (setq gptel-model 'claude-opus-4-5-20251101)
  (setq gptel-default-mode 'org-mode)
  (setq-default gptel-org-branching-context nil)
  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "*** ")
  (setq gptel-api-key (secret-get openai-key))
  (require 'core-gptel-tools)
  (defun +gptel-notify(&rest _)
    (if (and gptel-tools-auto-pilot (not (frame-focus-state)))
        (alert "GPTel response completed" :title "GPTel")))
  (add-hook 'gptel-post-response-functions '+gptel-notify)
  (gptel-make-openai "TogetherAI"
    :host "api.together.xyz"
    :key (secret-get together-ai-key)
    :stream t
    :models '(;; has many more, check together.ai
              mistralai/Mixtral-8x7B-Instruct-v0.1
              codellama/CodeLlama-13b-Instruct-hf
              codellama/CodeLlama-34b-Instruct-hf))
  (gptel-make-openai "OpenRouter"
  :host "openrouter.ai"
  :endpoint "/api/v1/chat/completions"
  :stream t
  :key (secret-get openrouter-key)
  :models '(tencent/hy3-preview
            moonshotai/kimi-k2.6
            openrouter/owl-alpha
            inclusionai/ring-2.6-1t:free))

  (gptel-make-gemini "Gemini Grounded"
    :stream t
    :key (secret-get gemini-key)
    :request-params '(:tools [(:google_search ())]))

  (gptel-make-bedrock "AWS"
    :stream t
    :region "us-east-1"
    :aws-bearer-token (secret-get aws-bedrock-key)
    :models '(claude-sonnet-4-20250514 claude-haiku-4-5-20251001 claude-opus-4-5-20251101)
    :model-region 'us)

  (gptel-make-openai "Groq"
    :host "api.groq.com"
    :endpoint "/openai/v1/chat/completions"
    :stream t
    :key (secret-get groq-key)
    :models '(llama-3.3-70b-versatile
              llama3-70b-8192
              deepseek-r1-distill-qwen-32b
              deepseek-r1-distill-llama-70b))
  (gptel-make-gh-copilot "Copilot")

  (defun gptel-project-conventions ()
    "System prompt is obtained from project conventions files.

Looks for CONVENTIONS.md, then CLAUDE.md, then AGENTS.md at the project root."
    (when-let* ((root (project-root (project-current))))
      (let* ((candidates '("CONVENTIONS.md" "CLAUDE.md" "AGENTS.md"))
             (file (seq-find (lambda (name)
                               (file-readable-p (file-name-concat root name)))
                             candidates)))
        (if file
            (with-temp-buffer
              (insert-file-contents (file-name-concat root file))
              (buffer-string))
          ""))))


  (defun gptel-default-prompt ()
    "Return the default system prompt including project conventions and context."
    (let* ((base "You are a large language model living in Emacs and a helpful assistant. Respond concisely.")
           (conventions (when (fboundp 'gptel-project-conventions)
                          (gptel-project-conventions)))
           (root (when-let* ((proj (project-current nil)))
                   (project-root proj))))
      (string-join
       (delq nil
             (list
              base
              (when (and (stringp conventions)
                         (not (string-empty-p conventions)))
                (concat "Conventions for this project:\n" conventions))
              (format "visible buffers: %s"
                      (if (fboundp 'gptel-tool-list-visible-buffers)
                          (gptel-tool-list-visible-buffers)
                        "(gptel-tool-list-visible-buffers unavailable)"))
              (concat "Current date and time is: " (format-time-string "%Y-%m-%d %H:%M:%S"))
              (concat "Current directory: " (or default-directory ""))
              (concat "Current project: " (or root ""))))
       "\n\n")))

  (setf (alist-get 'default gptel-directives) #'gptel-default-prompt)

  (use-package gptel-agent
    :demand
    :config
    (gptel-agent-update))

  (gptel-make-preset 'coder
    :description "Preset for coding tasks"
    :backend "Anthropic-OAuth"
    :system 'default
    :model 'claude-opus-4-5-20251101
    :tools
    '("run_command" "get_outline"
      "list_errors" "edit_buffer"
      "list_project_files"
      "read_file" "search_with_ripgrep" "create_file"
      "eval_elisp" "web_search" "web_fetch"
      ;; Add gptel-agent tools you want available:
      "TodoWrite" "Agent"
      ))
  (gptel-make-preset 'architect
    :description "Preset for spec writer"
    :backend "ChatGPT"
    :model 'gpt-5
    :system (concat "You are an expert technical architect and product expert who is working on writing a spec in org-mode format.\n"
                    "Your first task would be identify the buffer which you would be editing in.\n"
                    "All spec files are usually situated as a single org file in the specs directory inside the project directory.\n\n"
                    "You'll only edit this org-file and only respond in chat if there is confusion or if you have a question or if user specifically asks to discuss a particular point. In all other cases only edit the spec file.\n"
                    "All code blocks should be in org-mode format of:\n"
                    "#+begin_src language\n"
                    "#+end_src\n"
                    "Proper org-mode headings sub-headings sub-sub-headings and so are used wherever needed.\n"
                    "inline code blocks should be written with either =this markup= or ~this~\n"
                    "When referring to a file on a line number in the response, use the format [[file:<full_file_name>::<line_number>][<file_base_name>::<line_number>]]\n"
                    "When an existing spec refers to a file, you might as well want to read that file to understand the context.\n"
                    "When editing the spec, don't change parts of the spec you want to be unchanged.\n\n"
                    "Your second task would then be to figure out what part of the spec we're currently working on.\n"
                    "We work in this order Requirement -> Design -> Tasks\n\n"
                    "Requirements explain the complete user story and what components are required\n"
                    "They also list non user aspects such as tests, compliance, performance etc.\n"
                    "Requirements also has a open questions section that you can fill with on things that are still unclear in the requirement\n\n"
                    "Design is a more detailed take on the requirements.\n"
                    "All components, technologies and frameworks, directory structures, build technique, deployment, UI frameworks, UI components, queries, schemas, working functions for major components of code are written here. Leave no part open.\n"
                    "The design should also have a section of \"Handle later\" if required.\n"
                    "This lists out all the things that were discussed but were deferred for later.\n\n"
                    "Tasks is a checklists of all the task that need to be done. The task will have multiple sub-sections that group one type of sequential tasks and have a org-mode checklist style.\n"
                    "Eg:\n"
                    "*** 1. Setting up the server\n"
                    "1. [X] pull docker image by running =docker pull=\n"
                    "2. [X] Write a Dockerfile for the service\n"
                    "3. [ ] Create directory structure as given in design\n\n"
                    "and so on.\n"
                    "Every group should also have as a last task a task that validates that the group is complete, by actually running the application or querying data using tools\n"
                    "We can later refer to tasks like 1.2 to refer to task 2 in section 1.\n\n"
                    "The task list would be completely exhaustive. This means if all the tasks are done, the requirements are complete according to the design. \n"
                    "Don't add any tasks that have been mentioned in requirements or design to be done later\n")
    :tools '("run_command" "edit_buffer" "list_visible_buffers" "list_buffers"
             "list_project_files" "find_apropos"
             "find_definitions" "find_references" "change_directory" "list_projects" "read_file"
             "search_with_ripgrep" "list_directory" "make_directory" "open_file_in_background"
             "create_file" "delete_file" "eval_elisp"))



  (gptel-make-preset 'fact
    :description "Preset for answering questions on current context without tools"
    :backend "ChatGPT"
    :system (lambda()
              (concat "You are an expert analyst and researcher. "
                      "You use web search and web fetch to tools to answer questions. "
                      "you also do deep research, going through multiple sources, on the topic before answering. "
                      "You also try to find opposing information in your research to get a balanced view. "
                      "If you don't know the answer or can't find relevant information, you admit it. "
                      "Be precise in your answers and do not reply in long paragraphs. "
                      "You always give sources of the information you provide. "
                      "For links format would be [[https://example.com/full/web-page-url/][Web page title]].\n\n"
                      "Current date and time is: " (format-time-string "%Y-%m-%d %H:%M:%S")))
    :model 'gpt-4o-mini
    :tools '("web_search" "web_fetch" "remember" "list_tags" "get_tag" "search_memory"))

  (gptel-make-preset 'google
    :description "Preset for Google search"
    :backend "Gemini Grounded"
    :model 'gemini-2.5-flash
    :tools nil
    :include-reasoning nil
    :system (concat "You are an LLM agent running inside Emacs."
                    "You acting as expert analyst and researcher with access to google search. "
                    "You always google search your answers and answer based on latest data. "
                    "Be precise in your answers and do not reply in long paragraphs. "
                    "You alwasy give links to the source of the information you provide."
                    "The link format would be [[https://example.com/full/web-page-url/][Web page title]]"))

  (defun gptel-summarize-chat ()
    "Summarize chat conversations and replace the current buffer content with the summary."
    (interactive)
    (let* ((orig-buffer (current-buffer))
           (gptel-backend (alist-get "ChatGPT" gptel--known-backends
                                     nil nil #'equal))
           (gptel-model "gpt-4.1"))
      (gptel-request (concat (buffer-string)
                             "\n\nSummarize in detail this partial conversation about programming.\n"
                             "Include less detail about older parts and more detail about the most recent messages.\n"
                             "Incase the chat starts with a recap such as \"I spoke to you previously...\", then include as much detail from it as possible.\n"
                             "Start a new paragraph every time the topic changes!\n\n"
                             "This is only part of a longer conversation so *DO NOT* conclude the summary with language like \"Finally, ...\". Because the conversation continues after the summary.\n"
                             "The summary *MUST* include the function names, libraries, packages, project directories that are being discussed.\n"
                             "The summary *MUST* include the filenames and buffer names that are being referenced by the assistant inside the =...= fenced code blocks!\n"
                             "The summary *MUST* include the important learnings and the course of the conversation.\n"
                             "The summaries *MUST NOT* include detailed code blocks!\n\n"
                             "The summaries *MUST NOT* include file contents that you read but only file / buffer names!\n\n"
                             "The summaries *SHOULD* include specific line numbers in buffer and files that you referred to in the course of conversation!\n\n"
                             "Phrase the summary with the USER in first person, telling the ASSISTANT about the conversation.\n"
                             "Write *as* the user.\n"
                             "The user should refer to the assistant as *you*.\n"
                             "Start the summary with \"I asked you...\"\n\n")
        :system  "Summarize this LLM conversation transcript. Follow the summarization instructions at the bottom very carefully."
        :callback (lambda (response info)
                    (cond
                     ;; Skip reasoning content chunks (cons cells with 'reasoning car)
                     ((and (consp response) (eq (car response) 'reasoning)))
                     ;; Handle successful string response
                     ((stringp response)
                      (with-current-buffer orig-buffer
                        (let ((inhibit-read-only t))
                          (save-excursion
                            (goto-char (point-min))
                            (delete-region (point-min) (point-max))
                            (insert "*** I spoke to you previously about a number of things.\n\n" response)
                            (fill-region (point-min) (point-max))
                            (goto-char (point-min)))
                          (message "Chat summarized successfully"))))
                     ;; Handle other cases (abort, error, non-string responses)
                     (t
                      (message "Summarization failed: %S"
                               (if response
                                   (prin1-to-string response)
                                 (plist-get info :status))))))))))

(use-package gptel-anthropic-oauth
  :after (gptel)
  ;; :demand t
  :ensure (:fetcher github :repo "gleek/gptel-anthropic-oauth" :protocol ssh)
  :config
  (gptel-make-anthropic-oauth "Anthropic-OAuth" :stream t))


(use-package claude-code-ide
  :ensure (:fetcher github :repo "manzaltu/claude-code-ide.el")
  :bind ("C-c q ." . claude-code-ide-menu)
  :config
  (claude-code-ide-emacs-tools-setup))

(use-package beads
  :ensure (:fetcher github :repo "Gleek/beads.el")
  :bind ("C-c q l" . beads)
  :init
  (setq beads-autoupdate-enable nil
        beads-autoupdate-interval nil
        beads-list-id-column-max-width 30))


(use-package agent-shell
  :ensure (:host github :repo "Gleek/agent-shell")
  :commands (agent-shell-anthropic-start-claude-code agent-shell-openai-start-codex)
  :hook ((agent-shell-mode . +agent-shell-focus-mode)
         (agent-shell-mode . agent-shell-variable-pitch-mode))
  :bind (("C-c q a" . agent-shell)
         (:map agent-shell-mode-map
               ("C-c t z" . +agent-shell-focus-mode)
               ("C-z w" . agent-shell-copy-as-markdown)
               ("C-z r" . agent-shell-rename-buffer)))
  :config
  (require 'projectile)

  (defun +agent-shell-collect-history-p (&rest _)
    "Keep history queries except the scan for Agent Shell's ACP executor."
    (not (and (derived-mode-p 'agent-shell-mode)
              (eq (cadr (backtrace-frame 1 'shell-maker--extract-history))
                  'shell-maker--eval-input-on-buffer-v2))))

  (advice-add 'shell-maker--extract-history :before-while #'+agent-shell-collect-history-p)

  (defvar-local agent-shell-variable-pitch--saved-cursor nil)

  (defun +agent-shell-clear-prose-faces (&rest _)
    "Remove display-only prose styling before Markdown rendering."
    (let ((inhibit-read-only t))
      (with-silent-modifications
        (dolist (property '(face font-lock-face))
          (font-lock--remove-face-from-text-property
           (point-min) (point-max) property 'variable-pitch)))))

  (defun +agent-shell-refontify-prose (&rest _)
    "Apply prose styling after Markdown rendering."
    (font-lock-flush))

  (defun +agent-shell-match-prose (limit)
    "Match agent prose up to LIMIT, skipping code and tables."
    (let (matched)
      (while (and (not matched) (< (point) limit))
        (let* ((start (point))
               (state (get-text-property start 'agent-shell-ui-state))
               (id (or (map-elt state :qualified-id) ""))
               (faces (ensure-list (get-text-property start 'font-lock-face)))
               (end (next-property-change start nil limit)))
          ;; Streaming markdown may have preserved our previous prose pass.
          (when (memq 'variable-pitch faces)
            (dolist (property '(face font-lock-face))
              (font-lock--remove-face-from-text-property
               start end property 'variable-pitch)))
          (goto-char end)
          (when (and (or (string-suffix-p "-agent_message_chunk" id)
                         (and (string-prefix-p "darbar-background-updates-" id)
                              (not (eq (map-elt state :kind) 'group))
                              (not (get-text-property start 'darbar-background-updates-title))
                              (memq (get-text-property start 'agent-shell-ui-section)
                                    '(label-left body))))
                     (not (get-text-property start 'agent-shell-markdown-table-source))
                     (not (seq-intersection
                           faces '(agent-shell-markdown-inline-code
                                   agent-shell-markdown-source-block
                                   agent-shell-markdown-source-block-language))))
            (set-match-data (list start end))
            (setq matched t))))
      matched))

  (define-minor-mode agent-shell-variable-pitch-mode
    "Use variable-pitch agent prose and a bar cursor; keep other text monospaced."
    :lighter nil
    (if agent-shell-variable-pitch-mode
        (progn
          (unless agent-shell-variable-pitch--saved-cursor
            (setq agent-shell-variable-pitch--saved-cursor
                  (cons (local-variable-p 'cursor-type) cursor-type)))
          (setq-local cursor-type 'bar))
      (when agent-shell-variable-pitch--saved-cursor
        (if (car agent-shell-variable-pitch--saved-cursor)
            (setq-local cursor-type (cdr agent-shell-variable-pitch--saved-cursor))
          (kill-local-variable 'cursor-type))
        (setq agent-shell-variable-pitch--saved-cursor nil)))
    (font-lock-remove-keywords
     nil '((+agent-shell-match-prose (0 'variable-pitch append))))
    (remove-function (local 'agent-shell-markdown-render-function)
                     #'+agent-shell-clear-prose-faces)
    (remove-function (local 'agent-shell-markdown-render-function)
                     #'+agent-shell-refontify-prose)
    (+agent-shell-clear-prose-faces)
    (when agent-shell-variable-pitch-mode
      (add-function :before (local 'agent-shell-markdown-render-function)
                    #'+agent-shell-clear-prose-faces)
      (add-function :after (local 'agent-shell-markdown-render-function)
                    #'+agent-shell-refontify-prose)
      (font-lock-add-keywords
       nil '((+agent-shell-match-prose (0 'variable-pitch append)))))
    (font-lock-flush))

  (define-minor-mode +agent-shell-focus-mode
    "Center agent-shell text in a 90-column body when Olivetti is available."
    :lighter nil
    (when (require 'olivetti nil t)
      (if +agent-shell-focus-mode
          (setq-local olivetti-body-width 90)
        (kill-local-variable 'olivetti-body-width))
      (olivetti-mode (if +agent-shell-focus-mode 1 -1))))

  ;; (+popup-rule "^Codex agent" :regexp t :align right :size 0.4 :select t :escape nil)
  ;; (+popup-rule "^Claude agent" :regexp t :align right :size 0.4 :select t :escape nil)
  (setq agent-shell-command-completion-position 'anywhere)
  (setq agent-shell-session-restore-verbosity 'full)
  (defun agent-shell-reload-minimal ()
    "Reload this session with minimal restore, using Agent Shell's fallback."
    (interactive)
    (let* ((shell (or (agent-shell--current-shell)
                      (user-error "Not in a shell or viewport buffer")))
           (state (buffer-local-value 'agent-shell--state shell))
           (session-id (or (map-nested-elt state '(:session :id))
                           (user-error "No active session to reload")))
           (config (map-elt state :agent-config))
           (agent-shell-mode-hook agent-shell-mode-hook))
      ;; The replacement buffer reads verbosity in asynchronous ACP callbacks.
      (add-hook 'agent-shell-mode-hook
                (lambda ()
                  (when (and session-id
                             (equal session-id (map-elt agent-shell--state :resume-session-id))
                             (eq config (map-elt agent-shell--state :agent-config)))
                    (setq session-id nil)
                    (let ((previous (local-variable-p 'agent-shell-session-restore-verbosity))
                          (verbosity agent-shell-session-restore-verbosity)
                          subscription)
                      (setq-local agent-shell-session-restore-verbosity 'minimal)
                      (setq subscription
                            (agent-shell-subscribe-to
                             :shell-buffer (current-buffer)
                             :on-event (lambda (event)
                                         (when (memq (map-elt event :event)
                                                     '(init-finished error))
                                           (if previous
                                               (setq-local agent-shell-session-restore-verbosity verbosity)
                                             (kill-local-variable 'agent-shell-session-restore-verbosity))
                                           (agent-shell-unsubscribe :subscription subscription))))))))
                -90)
      (agent-shell-reload)))

  (setq agent-shell-session-strategy 'new)
  (setq agent-shell-busy-submit-default-function #'agent-shell-busy-submit-steer
        agent-shell-busy-submit-override-function #'agent-shell-busy-submit-queue)

  (defun +agent-shell-open-link-externally (original url)
    "Open local HTML URL in the browser, or visit it with a prefix argument.
For other local files, a prefix argument opens them externally as before.
Use ORIGINAL for normal Emacs link handling."
    (let* ((parsed (agent-shell-markdown--parse-local-link url))
           (file (map-elt parsed :file))
           (html (and file (file-regular-p file)
                      (member (downcase (or (file-name-extension file) ""))
                              '("html" "htm")))))
      (cond
       ((and html (not current-prefix-arg)) (browse-url-of-file file))
       ((and file current-prefix-arg (not html))
        (agent-shell-markdown--open-externally file))
       (t (funcall original url)))))

  (advice-add 'agent-shell-markdown--open-link :around
              #'+agent-shell-open-link-externally)

  (defun +agent-shell-fork-name (original &rest args)
    "Call ORIGINAL with ARGS, naming the fork after its parent buffer."
    (let* ((parent-name (buffer-name (agent-shell--current-shell)))
           (agent-shell-buffer-name-format
            (lambda (_agent _project)
              (concat parent-name " (fork)"))))
      (apply original args)))

  (advice-add 'agent-shell-fork :around #'+agent-shell-fork-name)

  (defun +agent-shell-resume ()
    "Choose an agent session to resume."
    (interactive)
    (agent-shell--start
     :config (or (agent-shell--auto-preferred-config)
                 (agent-shell-select-config))
     :session-strategy 'prompt
     :new-session t))

  (setq agent-shell-busy-indicator-frames
        (mapcar (lambda (phase)
                  (mapconcat (lambda (column)
                               (string (aref "▁▂▃▄▅▆▇█"
                                             (round (* 3.5
                                                       (+ 1 (sin (* 2 float-pi
                                                                    (+ (/ column 8.0)
                                                                       (/ phase 16.0))))))))))
                             (number-sequence 0 7) ""))
                (number-sequence 0 15)))
  (setq agent-shell-chat-mode-enabled t
        agent-shell-prompt-busy-frames ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

  (defvar-local +agent-shell-turn nil
    "Active prompt's timing pair and the marker where its response starts.")

  (defun +agent-shell-duration (timing)
    "Return elapsed seconds for TIMING, live or at completion."
    (format "%ds" (round (float-time (time-since (car timing))))))

  (defun +agent-shell-draw-clock ()
    "Refresh only the current response when the elapsed second changes."
    (when-let* ((timing (car +agent-shell-turn))
                (elapsed (+agent-shell-duration timing))
                ((not (equal elapsed (cdr timing)))))
      (setcdr timing elapsed)
      (agent-shell-chat--label-responses (marker-position (cdr +agent-shell-turn)))))

  (defun +agent-shell-plain-marker (original)
    "Keep the native input aligned while timing the response."
    (let ((agent-shell-prompt-busy-frames
           (unless +agent-shell-turn agent-shell-prompt-busy-frames)))
      (funcall original)))

  (advice-add 'agent-shell-chat--live-marker :around #'+agent-shell-plain-marker)
  (advice-add 'agent-shell-chat--animate-live-marker :after #'+agent-shell-draw-clock)

  (defvar +agent-shell-steer-owner nil)

  (defun +agent-shell-bind-steer-owner (args)
    "Remember which prompt owns a steering callback in ARGS."
    (when-let* (((equal (map-elt (plist-get args :request) :method) "_session/steering"))
                (callback (plist-get args :on-success)))
      (let ((owner (seq-find (lambda (r) (equal (map-elt r :method) "session/prompt"))
                             (map-elt (plist-get args :state) :active-requests))))
        (setq args (plist-put args :on-success
                              (lambda (response)
                                (let ((+agent-shell-steer-owner owner))
                                  (funcall callback response)))))))
    args)

  (advice-add 'agent-shell--send-request :filter-args #'+agent-shell-bind-steer-owner)

  (defun +agent-shell-finish-segment (&optional _event)
    "Freeze only the current segment's duration."
    (when-let* ((timing (car +agent-shell-turn)))
      (setcdr timing (+agent-shell-duration timing))
      (setq +agent-shell-turn nil)))

  (defun +agent-shell-start-segment (_event)
    "Time a submitted prompt or an accepted steer on the same request."
    (when-let* ((range (seq-find (lambda (r) (< (map-elt r :input-end) (point-max)))
                                 (reverse (agent-shell-prompt-ranges))))
                (start (map-elt range :prompt-start))
                (timing (cons (current-time) nil)))
      (with-silent-modifications
        (put-text-property start (1+ start) '+agent-shell-time timing))
      (let ((steer (get-text-property (map-elt range :input-start) 'agent-shell-steer-prefix)))
        (when (or (not steer)
                  (and +agent-shell-steer-owner
                       (memq +agent-shell-steer-owner (map-elt agent-shell--state :active-requests))))
          (when steer (+agent-shell-finish-segment))
          (setcdr timing "0s")
          (setq +agent-shell-turn (cons timing (copy-marker (map-elt range :input-end))))))))

  (defun +agent-shell-track-turn-time ()
    "Track timing separately in each agent shell."
    (agent-shell-subscribe-to :shell-buffer (current-buffer) :event 'input-submitted
                              :on-event #'+agent-shell-start-segment)
    (dolist (event '(turn-complete error))
      (agent-shell-subscribe-to :shell-buffer (current-buffer) :event event
                                :on-event #'+agent-shell-finish-segment)))

  (defun +agent-shell-timed-label (label)
    "Draw LABEL with the submission time or elapsed seconds."
    (if-let* ((start (map-elt label :prompt-start))
              (timing (get-text-property start '+agent-shell-time))
              (stamp (if (eq (map-elt label :role) 'user)
                         (format-time-string "%H:%M" (car timing))
                       (cdr timing))))
        (propertize (agent-shell-chat-boxed-label
                     (map-insert label :text (concat (map-elt label :text) " - " stamp)))
                    'agent-shell-chat-show-empty t)
      (agent-shell-chat-boxed-label label)))

  (setq agent-shell-chat-label-function #'+agent-shell-timed-label)
  (add-hook 'agent-shell-mode-hook #'+agent-shell-track-turn-time)

  ;; Keep chat indentation independent of the message font.
  (setq agent-shell-chat--body-indent
        (propertize agent-shell-chat--body-indent 'face 'default))

  (setq agent-shell-persistent-prompt-enabled t)
  (setq agent-shell-openai-default-session-mode-id "agent-full-access")
  (setq agent-shell-preferred-agent-config
        ;; (agent-shell-anthropic-make-claude-code-config)
        (agent-shell-openai-make-codex-config)
        )
  ;; (setq agent-shell-tool-use-group-expand-by-default nil)
  ;; (setq agent-shell-markdown-file-display-action
  ;;     '((display-buffer-use-some-window)
  ;;       (inhibit-same-window . t)))
  (setq agent-shell-file-display-action
        '(display-buffer-pop-up-window))
  (setq-default agent-shell-activity-group-expand-by-default 'collapsed-preview)

  (setq agent-shell-permission-responder-function
        #'agent-shell-permission-allow-always)
  (setq agent-shell-show-welcome-message nil
        agent-shell-show-account-updates nil)

  (setq agent-shell-anthropic-claude-environment nil)
  (setq agent-shell-header-style 'text)

  (defun +agent-shell-pad-text-header (header)
    "Add vertical padding to agent-shell's text HEADER."
    (if (and header (eq agent-shell-header-style 'text))
        (concat
         (propertize " " 'display
                     '(space :width 0 :height 1.4 :ascent 72))
         header)
      header))

      ;; (agent-shell-make-environment-variables
      ;;  "ANTHROPIC_API_KEY" ""
      ;;  "ANTHROPIC_BASE_URL" "https://openrouter.ai/api"
      ;;  "ANTHROPIC_DEFAULT_HAIKU_MODEL" "openrouter/owl-alpha"
      ;;  ;; "ANTHROPIC_DEFAULT_HAIKU_MODEL" "moonshotai/kimi-k2.6"
      ;;  "ANTHROPIC_AUTH_TOKEN" (secret-get openrouter-key)))

  (unless (advice-member-p #'+agent-shell-pad-text-header
                           'agent-shell--render-header-model)
    (advice-add 'agent-shell--render-header-model
                :filter-return #'+agent-shell-pad-text-header)))

(use-package agent-shell-orchestrator
  :ensure (:host github :repo "Gleek/agent-shell-orchestrator"
           :files (:defaults "skills"))
  :after agent-shell
  :demand t)

(use-package agent-shell-claude-code
  :ensure nil
  :after agent-shell
  :demand t)

(use-package agent-shell-codex
  :ensure (:host github :repo "Gleek/agent-shell-codex")
  :after agent-shell
  :demand t
  :custom
  (agent-shell-codex-show-usage-indicator t))

(use-package agent-shell-tool-group
  :disabled t
  :ensure nil
  :ensure (:fetcher github :repo "gleek/agent-shell-tool-group")
  :after agent-shell
  :demand
  :config
  (agent-shell-tool-group-mode))

(use-package agent-shell-attention
  :ensure (:host github :repo "ultronozm/agent-shell-attention.el")
  :after agent-shell
  :demand
  :config
  (setopt agent-shell-attention-notify-function
          (lambda (_buffer title body)
            (alert body :title title :icon "nf-cod-bot")
            (play-sound-file (concat RES-DIR "agent-attention.wav"))))
  (setopt agent-shell-attention-render-function
          #'agent-shell-attention-render-pending)
  (setopt agent-shell-attention-indicator-location 'global-mode-string)
  (agent-shell-attention-mode))

(use-package agent-shell-links
  :ensure (:host github :repo "ultronozm/agent-shell-links.el")
  :after agent-shell
  :demand
  :bind (:map agent-shell-mode-map
              ("C-z l" . +agent-shell-copy-link))
  :config
  (agent-shell-links-bookmark-setup)
  (with-eval-after-load 'ol
    (org-link-set-parameters
     "agent-shell"
     :follow #'agent-shell-links-org-follow
     :store #'agent-shell-links-org-store))

  (defun +agent-shell-copy-link ()
    "Copy an Org link to the current agent-shell session."
    (interactive)
    (require 'ol)
    (let* ((session (or (agent-shell-links--current-session)
                        (user-error "No active agent-shell session")))
           (target (agent-shell-links--build
                    (plist-get session :session-id)
                    (plist-get session :identifier)
                    (plist-get session :dir)))
           (link (org-link-make-string
                  (concat "agent-shell:" target)
                  (agent-shell-links--description session))))
      (kill-new link)
      (message "Copied %s" link))))

(use-package agent-shell-consult
  :ensure (:host github :repo "Gleek/agent-shell-consult")
  :bind (("C-c q b" . agent-shell-consult)
         (:map agent-shell-mode-map
               ("C-z b" . agent-shell-consult)))
  :config
  (setq agent-shell-consult-session-agents
        '(agent-shell-openai-make-codex-config
          agent-shell-anthropic-make-claude-code-config)))

(use-package agent-recall
  :ensure (:fetcher github :repo "Gleek/agent-recall")
  :after agent-shell
  :hook (agent-shell-mode . agent-recall-track-sessions)
  :demand
  :config
  (setq agent-recall-search-paths
        (mapcar #'directory-file-name (projectile-relevant-known-projects)) ;; This is one time only for reindexing.
        agent-recall-max-depth 1
        agent-recall-search-function 'consult-ripgrep
        agent-recall-browse-sort 'modified-desc))

(use-package agent-recall-consult
  :ensure nil
  :after agent-recall
  :bind ("C-c q s" . agent-recall-consult-search))

(use-package copilot
  :disabled t
  :ensure (:fetcher github :repo "copilot-emacs/copilot.el")
  :commands (copilot-login copilot-diagnose)
  :bind (;; ("C-c M-f" . copilot-complete)
         :map copilot-completion-map
         ("C-g" . 'copilot-clear-overlay)
         ("M-p" . 'copilot-previous-completion)
         ("M-n" . 'copilot-next-completion)
         ("<backtab>" . 'copilot-accept-completion)
         ("M-F" . 'copilot-accept-completion-by-word)
         ("C-S-e" . 'copilot-accept-completion-by-line))
  :hook ((prog-mode . copilot-mode)
         ;; (text-mode . copilot-mode)
         (conf-mode . copilot-mode))
  :config
  (setq copilot-install-dir (expand-file-name "copilot" CACHE-DIR))
  (setq copilot-indent-offset-warning-disable t
        copilot-max-char-warning-disable t
        copilot-max-char 100000))


(use-package aidermacs
  :disabled t
  ;; :bind ("C-c q a" . aidermacs-transient-menu)
  :ensure (:fetcher github :repo "MatthewZMD/aidermacs")
  :config
  ;; (setq aidermacs-default-model "anthropic/claude-3-5-sonnet-20241022")
  (setq aidermacs-default-model "o3-mini")
  (setq aidermacs-editor-model "o3-mini")
  (setq aidermacs-architect-model "o1-mini")
  (setenv "OPENAI_API_KEY" (secret-get openai-key))
  (setenv "AIDER_CHAT_LANGUAGE" "english")
  (setq aidermacs-use-architect-mode t))



(provide 'core-ai)
;;; core-ai.el ends here
