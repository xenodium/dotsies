;;; -*- lexical-binding: t; -*-

(when (memq window-system '(mac ns))
  ;; No icon on window.
  (setq ns-use-proxy-icon nil)

  ;; Make ⌘ meta modifier.
  (setq mac-command-modifier 'meta)
  ;; Don't use ⌥ for any binding.
  (setq mac-option-modifier 'none)

  ;; Use existing frame when opening files.
  (setq ns-pop-up-frames nil)

  ;; Transparent titlebar on macOS.
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark))

  (setq delete-by-moving-to-trash t)

  ;; Overrides Emacs's built-in `system-move-file-to-trash'.
  ;; Only used while `trash-directory' is nil.
  (defun system-move-file-to-trash (file)
    "Use Homebrew's trash to move FILE to the system trash via Finder."
    (let ((trash "/opt/homebrew/opt/trash/bin/trash"))
      (unless (file-executable-p trash)
        (error "%s not found. Needs \"brew install trash\"" trash))
      (with-temp-buffer
        (unless (zerop (call-process trash nil t nil
                                     "-F" (expand-file-name file)))
          (error "trash failed: %s" (string-trim (buffer-string)))))))

  (use-package ns-win
    ;; Easily insert # on macOS/UK keyboard.
    ;; https://coffeeandcode.neocities.org/emacs-keyboard-config-on-mac.html
    :bind ("M-3" . ar/macos-insert-hash)
    :config
    (defun ar/macos-insert-hash ()
      (interactive)
      (insert "#")))

  ;; Want menu bar on macOS.
  (use-package menu-bar
    :defer 20
    :config
    (menu-bar-mode 1))

  ;; macOS color picker.
  (use-package color-picker
    :commands color-picker)


  (add-to-list 'load-path "/Users/alvaro/stuff/code/ready-player")

  (use-package ready-player
    :validate-custom
    (ready-player-my-media-collection-location "~/Music/Music/Media.localized/Music")
    :config
    (ready-player-macos-use-sf-symbols)
    (ready-player-mode +1))

  (add-to-list 'load-path "/Users/alvaro/stuff/code/EmacsMacOSModule")

  (use-package macos
    :commands (macos-reveal-in-finder
               macos-share
               macos-load-module)
    :config
    (macos-load-module))

  (defun ar/bluetooth-connect ()
    "Connect to paired bluetooth device."
    (interactive)
    (require 'cl-lib)
    (cl-assert (string-equal system-type "darwin")
               nil "macOS only. Sorry :/")
    (cl-assert (executable-find "BluetoothConnector")
               nil "Install BluetoothConnector from https://github.com/lapfelix/BluetoothConnector")
    (let* ((devices
            ;; Alist of (name . mac).
            (seq-map
             (lambda (item)
               (let ((device (split-string item " - ")))
                 (cons (nth 1 device) (nth 0 device))))
             (seq-filter
              (lambda (line)
                ;; Keep lines like: af-8c-3b-b1-99-af - Device name
                (string-match-p "^[0-9a-f]\\{2\\}" line))
              (with-current-buffer (get-buffer-create "*BluetoothConnector*")
                (erase-buffer)
                ;; BluetoothConnector exits with 64 if no param is given.
                ;; Invoke with no params to get a list of devices.
                (unless (eq 64 (call-process "BluetoothConnector" nil (current-buffer)))
                  (error (buffer-string)))
                (split-string (buffer-string) "\n")))))
           (name (completing-read "(Dis)connect: "
                                  (completion-table-with-metadata
                                   devices
                                   '((display-sort-function . identity)
                                     (cycle-sort-function . identity)))
                                  nil t nil
                                  'ar/misc-bluetooth-connect--history
                                  ;; Preselect last device.
                                  (car (bound-and-true-p ar/misc-bluetooth-connect--history)))))
      (start-process "BluetoothConnector"
                     (get-buffer-create "*BluetoothConnector*")
                     "BluetoothConnector" (cdr (assoc name devices)) "--notify"))))
