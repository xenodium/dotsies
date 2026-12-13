;;; -*- lexical-binding: t; -*-

(use-package eca :ensure t)

(use-package acp
  :config
  (use-package agent-shell
    :bind (("C-c C-w" . agent-shell)
           :map agent-shell-mode-map
           (("C-c C-w" . agent-shell))
           :map org-mode-map
           (("C-c C-w" . agent-shell))
           :map objc-mode-map
           (("C-c C-w" . agent-shell))
           :map emacs-lisp-mode-map
           (("C-c C-w" . agent-shell)))
    :commands
    (agent-shell-anthropic-start-claude-code
     agent-shell-google-start-gemini
     agent-shell-openai-start-codex
     agent-shell-goose-start-agent
     agent-shell)
    :validate-custom
    ((agent-shell-prefer-viewport-interaction nil)
     (agent-shell-session-strategy 'prompt))
    :config
    (setq agent-shell-preferred-agent-config 'claude-code)
    (setq agent-shell-elicitation--experimental-feature-enabled t)
    (setq agent-shell-context-sources '(files region error))
    (setq agent-shell-session-restore-verbosity 'first-last)
    (setq agent-shell-google-authentication
          (agent-shell-google-make-authentication
           :api-key (lambda () (nth 0 (process-lines "pass" "show" "google-key")))))
    (setq agent-shell-anthropic-authentication
          (agent-shell-anthropic-make-authentication
           :login t))
    (setq agent-shell-deepseek-authentication
          (agent-shell-openai-make-authentication
           :api-key (lambda () (nth 0 (process-lines "pass" "show" "deepseek-key")))))
    (setq agent-shell-openai-authentication
          (agent-shell-openai-make-authentication
           :api-key (lambda () (nth 0 (process-lines "pass" "show" "openai-key")))))
    (setq agent-shell-goose-authentication
          (agent-shell-make-goose-authentication
           :openai-api-key (lambda () (nth 0 (process-lines "pass" "show" "openai-key")))))))

(use-package chatgpt-shell
  :commands
  (chatgpt-shell
   chatgpt-shell-prompt-compose)
  :validate-custom
  ((chatgpt-shell-model-version "chatgpt-4o-latest")
   (chatgpt-shell-deepseek-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "deepseek-key"))))
   (chatgpt-shell-openai-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "openai-key"))))
   (chatgpt-shell-perplexity-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "perplexity-key"))))
   (chatgpt-shell-kagi-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "kagi-key"))))
   (chatgpt-shell-openrouter-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "openrouter-key"))))
   (chatgpt-shell-google-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "google-key"))))
   (chatgpt-shell-anthropic-key
    (lambda ()
      (nth 0 (process-lines "pass" "show" "anthropic-key")))))
  :bind (("C-c C-e" . chatgpt-shell-prompt-compose)
         :map smartparens-mode-map
         (("C-c e" . chatgpt-shell-quick-insert))
         :map c-mode-map
         (("C-c e" . chatgpt-shell-quick-insert))
         :map org-mode-map
         (("C-c C-e" . chatgpt-shell-prompt-compose))
         :map objc-mode-map
         (("C-c C-e" . chatgpt-shell-prompt-compose))
         :map eshell-mode-map
         (("C-c C-e" . chatgpt-shell-prompt-compose))
         :map emacs-lisp-mode-map
         (("C-c C-e" . chatgpt-shell-prompt-compose))))

(use-package ob-chatgpt-shell
  :commands (org-babel-execute:chatgpt-shell)
  :config
  (ob-chatgpt-shell-setup))

(use-package ob-dall-e-shell
  :commands (org-babel-execute:dall-e-shell)
  :config
  (ob-dall-e-shell-setup))

(use-package dall-e-shell
  :validate-custom
  (dall-e-shell-openai-key
   (lambda ()
     (nth 0 (process-lines "pass" "show" "openai-key"))))
  (dall-e-shell-image-output-directory "~/Downloads/DALL-E"))
