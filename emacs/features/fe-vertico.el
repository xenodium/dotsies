;;; fe-vertico.el -*- lexical-binding: t; -*-

;; Minibuffer completion: vertico (UI) + orderless (matching) +
;; marginalia (annotations) + consult (commands) + embark (actions/export).

(use-package delsel
  ;; Load now, so :bind runs after delsel's load-time
  ;;
  ;;   (define-key minibuffer-local-map "\C-g" 'minibuffer-keyboard-quit)
  ;;
  ;; Lazy loading (implied by :bind) binds first, so delsel's binding
  ;; would win as soon as the first C-g loads it.
  :demand t
  ;; All minibuffers (vertico's included) inherit `minibuffer-local-map'.
  :bind (([remap keyboard-quit] . ar/keyboard-quit-dwim)
         :map minibuffer-local-map
         ("C-g" . ar/keyboard-quit-dwim))
  :config
  (defun ar/keyboard-quit-dwim ()
    "Quit, doing what I mean.

In order: deactivate region, clear minibuffer content, close the
minibuffer (even when unfocused), or `keyboard-quit'.

When completing files, only the file name part (after the last /) is
considered content.  For example, \"~/stuff/foo\" clears to
\"~/stuff/\"."
    (interactive)
    (cond ((region-active-p)
           (setq deactivate-mark t))
          ((minibufferp)
           (if-let* ((contents (minibuffer-contents))
                     (text (if (eq 'file (completion-metadata-get
                                          (completion-metadata contents
                                                               minibuffer-completion-table
                                                               minibuffer-completion-predicate)
                                          'category))
                               (file-name-nondirectory contents)
                             contents))
                     ((not (string-empty-p text))))
               (delete-region (- (point-max) (length text)) (point-max))
             (minibuffer-keyboard-quit)))
          ((active-minibuffer-window)
           (abort-recursive-edit))
          (t
           (keyboard-quit)))))

(use-package vertico
  :ensure t
  ;; :bind would otherwise defer loading (and enabling) vertico until
  ;; one of its bindings is used, which can't happen while it's off.
  :demand t
  :validate-custom
  (vertico-count-format nil)
  (vertico-cycle nil)
  (enable-recursive-minibuffers t)
  :bind (:map vertico-map
              ("C--" . ar/vertico-shrink)
              ("C-+" . ar/vertico-grow))
  :config
  (add-hook 'minibuffer-setup-hook
            (lambda ()
              (setq truncate-lines nil)))

  (defun ar/update-vertico-count (&optional _)
    "Make `vertico-count' proportional to the selected frame's size.

Minibuffer-only frames (e.g. popups) are filled, minus the prompt line.
For example, a 378px tall popup with 21px lines gets 17 candidates."
    ;; setq-default: don't clobber session-local counts
    ;; (e.g. `ar/vertico-grow' or popups).
    (setq-default vertico-count
                  (if (eq (frame-root-window) (minibuffer-window))
                      ;; Count in pixels, as `frame-height' ignores `line-spacing'.
                      (max 1 (1- (/ (window-body-height (minibuffer-window) t)
                                    (default-line-height))))
                    (round (* 0.01666 (frame-pixel-height))))))

  (add-hook 'window-state-change-functions #'ar/update-vertico-count)

  (defun ar/vertico-grow ()
    "Show more candidates in current session."
    (interactive)
    (setq-local vertico-count (1+ vertico-count)))

  (defun ar/vertico-shrink ()
    "Show fewer candidates in current session."
    (interactive)
    ;; `vertico-resize' follows `resize-mini-windows' (grow-only by
    ;; default), so the window wouldn't shrink with `vertico-count'.
    (setq-local vertico-resize t)
    (setq-local vertico-count (max 1 (1- vertico-count))))

  (vertico-mode +1))

(use-package vertico-directory
  :after vertico
  :bind (:map vertico-map
              ("DEL" . vertico-directory-delete-char))
  ;; Tidy shadowed file names (e.g. typing ~/ after /some/path/).
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Resume the last completion session.
(use-package vertico-repeat
  :after vertico
  :bind ("C-c C-r" . vertico-repeat)
  :hook (minibuffer-setup . vertico-repeat-save)
  :config
  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables 'vertico-repeat-history)))

(use-package orderless
  :ensure t
  :validate-custom
  ;; Space-separated words, any order, with diacritic folding (e matches é).
  ;; Per-word prefixes (see `orderless-affix-dispatch-alist') like
  ;; "!word" to exclude or "&word" to match annotations (e.g. "&busy"
  ;; for busy agent shells).
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-matching-styles (list #'char-fold-to-regexp)))

(use-package marginalia
  :ensure t
  :config
  (defun ar/marginalia-annotate-buffer (cand)
    "Like `marginalia-annotate-buffer', without the status column.

Drops the read-only/modified/remote flags (e.g. \"%%-\").  For example:

  \"fe-vertico.el\" => \"  19k  ELisp/l     ~/.emacs.d/features/fe-vertico.el\""
    (when-let* ((buffer (or (and (stringp cand)
                                 (get-text-property 0 'uniquify-orig-buffer cand))
                            (get-buffer cand))))
      (if (buffer-live-p buffer)
          (marginalia--fields
           ;; Mode is 5 columns wider than marginalia's (20) to make up for the
           ;; dropped flags and separator, keeping file columns aligned with
           ;; other annotators (e.g. agent-shell-marginalia's).
           ((format-mode-line '((7 (:propertize "%I" face marginalia-size))
                                marginalia-separator
                                (25 (-25 (:propertize mode-name face marginalia-mode))))
                              nil nil buffer))
           ((marginalia--buffer-file buffer)
            :truncate -0.5 :face 'marginalia-file-name))
        (marginalia--fields ("(dead buffer)" :face 'error)))))

  ;; Swap in place, keeping other annotators (e.g. agent-shell-marginalia's).
  (setf (map-elt marginalia-annotators 'buffer)
        (seq-map (lambda (annotator)
                   (if (eq annotator 'marginalia-annotate-buffer)
                       'ar/marginalia-annotate-buffer
                     annotator))
                 (map-elt marginalia-annotators 'buffer)))

  (marginalia-mode +1))

;; Agent icons, short names and status annotations for agent-shell
;; buffers in buffer completion (e.g. consult-buffer).
(use-package agent-shell-marginalia
  :load-path "/Users/alvaro/stuff/code/agent-shell-marginalia/"
  :after agent-shell
  :config
  (agent-shell-marginalia-mode +1))

(use-package consult
  :ensure t
  :commands (ar/consult-rg)
  :init
  ;; In-buffer completion (`completion-at-point', e.g. agent-shell's / and
  ;; @) via vertico. Otherwise *Completions* pops up.
  ;; In :init, as consult is deferred until first use (via :bind).
  (setq completion-in-region-function #'consult-completion-in-region)
  :bind (("C-x b" . consult-buffer)
         ("C-x C-b" . consult-buffer)
         ("C-c i" . consult-imenu)
         ("M-y" . consult-yank-pop)
         ("C-s" . ar/consult-line-dwim)
         ("C-r" . ar/consult-line-backward-dwim)
         :map minibuffer-local-map
         ("C-r" . consult-history))
  :validate-custom
  ;; Don't follow (preview) candidates while moving. M-. previews on demand.
  (consult-preview-key "M-.")
  :config
  ;; No "Buffer"/"File" section headers.
  (consult-customize consult-buffer :group nil)

  ;; "a SPC" in `consult-buffer' narrows to agent shells, most recently
  ;; active first.
  (defvar ar/consult-source-agent-shell
    `( :name     "Agent shell"
       :narrow   ?a
       :hidden   t
       :category buffer
       :face     consult-buffer
       :history  buffer-name-history
       :state    ,#'consult--buffer-state
       :items
       ,(lambda ()
          (when (fboundp 'agent-shell-buffers)
            (seq-map #'buffer-name
                     (seq-sort-by (lambda (buffer)
                                    (float-time
                                     (or (agent-shell-last-activity-time
                                          :shell-buffer buffer)
                                         0)))
                                  #'>
                                  (agent-shell-buffers))))))
    "`consult-buffer' source for agent-shell buffers.")

  (add-to-list 'consult-buffer-sources 'ar/consult-source-agent-shell t)

  ;; consult-line

  (defvar-keymap ar/consult-line-map
    :doc "Keymap active while in `consult-line'."
    "C-s" #'ar/consult-line-next-or-last-search
    "C-r" #'vertico-previous)

  ;; Follow the selection, despite preview being disabled elsewhere
  ;; (see `consult-preview-key').
  ;; Customizations are looked up by `this-command', so wrappers
  ;; need listing too.
  (consult-customize consult-line ar/consult-line-dwim ar/consult-line-backward-dwim
                     :keymap ar/consult-line-map
                     :preview-key 'any)

  (defun ar/consult-line-next-or-last-search ()
    "With empty input, insert the last search.  Otherwise, go to next match."
    (interactive)
    (if (and (string-empty-p (minibuffer-contents))
             (symbol-value minibuffer-history-variable))
        (insert (seq-first (symbol-value minibuffer-history-variable)))
      (vertico-next)))

  (defun ar/consult-line-dwim ()
    "Search lines in buffer, starting with the active region (if any).

Uses `phi-search' with multiple cursors and `isearch-forward' while
recording a keyboard macro."
    (interactive)
    (cond ((and (bound-and-true-p multiple-cursors-mode)
                (fboundp 'phi-search))
           (call-interactively #'phi-search))
          (defining-kbd-macro
            (call-interactively #'isearch-forward))
          (t
           ;; Consult copies faces and invisibility from the buffer, so
           ;; matches in hidden text (e.g. collapsed agent-shell sections
           ;; or folded org) would render blank. Show plain text instead.
           (let ((consult-fontify-preserve
                  (and consult-fontify-preserve
                       (not (text-property-not-all (point-min) (point-max)
                                                   'invisible nil)))))
             (consult-line (when (use-region-p)
                             (prog1 (buffer-substring-no-properties (mark) (point))
                               (deactivate-mark))))))))

  (defun ar/consult-line-backward-dwim ()
    "Like `ar/consult-line-dwim', but searching backward where possible.

`consult-line' has no direction, so it's the same as
`ar/consult-line-dwim' unless using multiple cursors or recording a
keyboard macro."
    (interactive)
    (cond ((and (bound-and-true-p multiple-cursors-mode)
                (fboundp 'phi-search-backward))
           (call-interactively #'phi-search-backward))
          (defining-kbd-macro
            (call-interactively #'isearch-backward))
          (t
           (ar/consult-line-dwim))))

  ;; ripgrep

  (defvar ar/consult-rg--default-location nil
    "Last directory searched by `ar/consult-rg'.")

  (defun ar/consult-rg (arg &optional initial)
    "Search with ripgrep in last used directory.

With prefix ARG (or no previous directory), ask for one.
INITIAL is the initial minibuffer input."
    (interactive "P")
    (when (or arg (not ar/consult-rg--default-location))
      (setq ar/consult-rg--default-location
            (read-directory-name "search in: " default-directory nil t)))
    ;; Prefix consumed here. Prevent consult from also using it.
    (let ((current-prefix-arg nil))
      (if (executable-find "rg")
          ;; Pre-fill an (editable) rg file filter after the search
          ;; pattern, leaving point before it. For example:
          ;;
          ;;   #needle --glob !*.min.js
          (minibuffer-with-setup-hook
              (:append (lambda ()
                         ;; Installed here, as `consult-customize' keymaps
                         ;; only apply when `this-command' is the consult
                         ;; command (not wrappers or hydra heads).
                         (use-local-map (make-composed-keymap ar/consult-rg-map
                                                              (current-local-map)))
                         (unless initial
                           (goto-char (1+ (minibuffer-prompt-end))))))
            (consult-ripgrep ar/consult-rg--default-location
                             (or initial "# --glob **")))
        (consult-grep ar/consult-rg--default-location initial))))

  (defun ar/consult-rg-change-directory ()
    "Restart `ar/consult-rg' in a new directory, keeping current input."
    (interactive)
    (let ((input (minibuffer-contents)))
      (run-at-time 0 nil (lambda ()
                           (ar/consult-rg t input)))
      (abort-recursive-edit)))

  (defvar ar/consult-rg--win-config nil
    "Window configuration before `ar/consult-rg-export'.")

  (defun ar/consult-rg-export ()
    "Export results to an editable grep buffer (via wgrep).

Like `read-only-mode' (\\[read-only-mode]) in dired, which switches
to editable wdired."
    (interactive)
    (setq ar/consult-rg--win-config (current-window-configuration))
    (add-hook 'embark-after-export-hook #'ar/consult-rg--after-export)
    (embark-export))

  (defun ar/consult-rg--after-export ()
    "Make the exported grep buffer editable and fill the frame."
    (remove-hook 'embark-after-export-hook #'ar/consult-rg--after-export)
    (when (derived-mode-p 'grep-mode)
      (wgrep-change-to-wgrep-mode)
      (delete-other-windows)))

  (defvar-keymap ar/consult-rg-map
    :doc "Keymap active while in `consult-ripgrep' and `consult-grep'."
    "C-x C-f" #'ar/consult-rg-change-directory
    "C-x C-q" #'ar/consult-rg-export)

  (consult-customize consult-ripgrep consult-grep :keymap ar/consult-rg-map))

(use-package xref
  :validate-custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref))

(use-package embark
  :ensure t
  :bind (("C-." . embark-act)
         :map minibuffer-local-map
         ("C-c C-e" . embark-export)))

(use-package embark-consult
  :ensure t
  :after (embark consult))

;; Used by `ar/consult-rg-export' (grep results editing).
(use-package wgrep
  :ensure t
  :bind
  (:map wgrep-mode-map
        ("C-c C-c" . ar/wgrep-finish-edit)
        ("C-c C-k" . ar/wgrep-abort-changes))
  :config
  (defun ar/wgrep--restore-windows ()
    "Quit the grep buffer and restore windows from before the export."
    (quit-window)
    (when ar/consult-rg--win-config
      (set-window-configuration ar/consult-rg--win-config)
      (setq ar/consult-rg--win-config nil))
    (select-window (seq-first (window-list))))

  (defun ar/wgrep-finish-edit ()
    "Apply and save edits, then restore windows."
    (interactive)
    (let ((wgrep-auto-save-buffer t))
      (wgrep-finish-edit))
    (ar/wgrep--restore-windows))

  (defun ar/wgrep-abort-changes ()
    "Discard edits, then restore windows."
    (interactive)
    (wgrep-abort-changes)
    (ar/wgrep--restore-windows)))

(use-package projectile
  :bind ("C-x f" . projectile-find-file))

(use-package consult-dash
  :ensure t
  :commands consult-dash
  :config
  (defun ar/dash-parse-apple-api-query (query)
    "Parse QUERY if recognized as dash-apple-api://. Nil otherwise.

dash-apple-api://load?request_key=hsM5TRxINf#<dash_entry_language=swift><dash_entry_menuDescription=MKMapRect><dash_entry_name=MKMapRect>

=> ((\"dash_entry_language\" . \"swift\")
    (\"dash_entry_menuDescription\" . \"MKMapRect\")
    (\"dash_entry_name\" . \"MKMapRect\"))"
    (when (s-prefix-p "dash-apple-api://" query)
      (seq-map (lambda (item)
                 (let ((values (s-split "=" item)))
                   (cons (seq-first values) (seq-elt values 1))))
               (thread-last (seq-elt (s-split "#" query) 1)
                            (s-chop-suffix ">")
                            (s-chop-prefix "<")
                            (s-split "><")))))

  (defun adviced:dash-docs-result-url (orig-fun &rest r)
    "Transform dash-apple-api:// queries to dash://.

Calls ORIG-FUN with R otherwise."
    (if-let* ((apple-api-query (ar/dash-parse-apple-api-query (seq-elt r 1))))
        (format "dash://%s" (map-elt apple-api-query "dash_entry_name"))
      (apply orig-fun r)))

  (advice-add #'dash-docs-result-url
              :around
              #'adviced:dash-docs-result-url))

;;; Still ivy-based. `ivy-read' works without `ivy-mode' enabled.
;;; TODO: Port to consult.

(use-package ar-counsel-find
  :commands ar/counsel-find)

(defvar request-curl-options)

(defun ar/counsel-hacking-with-swift-search ()
  "Ivy interface for dynamically querying hackingwithswift.com."
  (interactive)
  (require 'ivy)
  (require 'request)
  (require 'json)
  (require 'url-http)
  (ivy-read "hacking with swift: "
            (lambda (input)
              (or
               (ivy-more-chars)
               (let ((request-curl-options (list "-H" (string-trim (url-http-user-agent-string)))))
                 (request
                   "https://www.hackingwithswift.com/example-code/search"
                   :type "GET"
                   :params (list
                            (cons "search" input))
                   :parser 'json-read
                   :success (cl-function
                             (lambda (&key data &allow-other-keys)
                               (ivy-update-candidates
                                (mapcar (lambda (item)
                                          (let-alist item
                                            (propertize .title 'url .url)))
                                        data)))))
                 0)))
            :action (lambda (selection)
                      (browse-url (concat "https://www.hackingwithswift.com"
                                          (get-text-property 0 'url selection))))
            :dynamic-collection t
            :caller 'ar/counsel-hacking-with-swift-search))

(defun ar/counsel-apple-search ()
  "Ivy interface for dynamically querying apple.com docs."
  (interactive)
  (require 'ivy)
  (require 'request)
  (require 'json)
  (require 'url-http)
  (ivy-read "apple docs: "
            (lambda (input)
              (let* ((url (url-encode-url (format "https://developer.apple.com/search/search_data.php?q=%s" input)))
                     (c1-width (round (* (- (window-width) 9) 0.3)))
                     (c2-width (round (* (- (window-width) 9) 0.5)))
                     (c3-width (- (window-width) 9 c1-width c2-width)))
                (or
                 (ivy-more-chars)
                 (let ((request-curl-options (list "-H" (string-trim (url-http-user-agent-string)))))
                   (request url
                     :type "GET"
                     :parser 'json-read
                     :success (cl-function
                               (lambda (&key data &allow-other-keys)
                                 (ivy-update-candidates
                                  (mapcar (lambda (item)
                                            (let-alist item
                                              (propertize
                                               (format "%s   %s   %s"
                                                       (truncate-string-to-width (propertize (or .title "")
                                                                                             'face '(:foreground "yellow")) c1-width nil ?\s "…")
                                                       (truncate-string-to-width (or .description "") c2-width nil ?\s "…")
                                                       (truncate-string-to-width (propertize (string-join (or .api_ref_data.languages "") "/")
                                                                                             'face '(:foreground "cyan1")) c3-width nil ?\s "…"))
                                               'url .url)))
                                          (cdr (car data)))))))
                   0))))
            :action (lambda (selection)
                      (browse-url (concat "https://developer.apple.com"
                                          (get-text-property 0 'url selection))))
            :dynamic-collection t
            :caller 'ar/counsel-apple-search))
