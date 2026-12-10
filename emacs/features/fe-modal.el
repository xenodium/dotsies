;;; -*- lexical-binding: t; -*-

;; Search for things modally, using completing-read.
(use-package ar-modal
  ;; Need these accessible outside Emacs.
  :commands (ar/modal-search-org-links
             ar/modal-search-short-links
             ar/modal-clipboard
             ar/modal-reload-bookmarks
             ar/modal--bookmarks
             ar/hammerspoon-org-modal-add-todo)
  :config
  ;; Add TODOs modally.
  (use-package ar-hammerspoon-org-modal))
