;;; ar-org.el --- Org support. -*- lexical-binding: t; -*-

;;; Commentary:
;; Org mode helpers.

;;; Code:

(require 'ar-file)
(require 'ar-buffer)
(require 'org)
(require 'dash)
(require 's)
(require 'cl-lib)

(cl-defstruct
    ar/org-link
  description
  url)

;; TODO: Move to ar/org-daily.
(defvar ar/org-daily-file-path "~/stuff/active/non-public/private.org"
  "Path to daily.org file.")

(defun ar/org-get-daily-file-path ()
  (ar/file-assert-file-exists ar/org-daily-file-path))

(defun ar/org-search-file-buffer-forward (file-path regex)
  "Search FILE-PATH buffer using regex REGEX.  Move point to first instance."
  (ar/buffer-switch-to-file file-path)
  (goto-char 0)
  (re-search-forward regex nil)
  (beginning-of-line))

(defun ar/org-goto-file (file-path id)
  "Open org FILE-PATH at ID."
  (org-open-link-from-string (format "[[#%s]]" id)))

(defun ar/org-open-file-special-path (file-path)
  "Open special FILE-PATH.
Examples: path/to/file.txt#/s/regex Opens file.txt and moves cursor to regex."
  (cond ((string-match "#/s/" file-path)
         (let* ((split-path (split-string file-path "#/s/"))
                (path (expand-file-name (nth 0 split-path)))
                (regex (nth 1 split-path)))
           (ar/org-search-file-buffer-forward path regex)
           (org-flag-heading nil)))
        (t
         (find-file file-path))))

(defun ar/org-update-drawer (drawer content)
  "Update DRAWER with CONTENT."
  (save-excursion
    (save-restriction
      ;; e.g match drawer like:
      ;; :MODIFIED:
      ;; [2015-03-22 Sun]
      ;; :END:
      (let ((drawer-re (concat "^[ \t]*:"
                               drawer
                               ":[[:ascii:]]*?:END:[ \t]*\n")))
        (ar/org-point-to-heading-1)
        (narrow-to-region (point)
                          (save-excursion
                            (outline-next-heading)
                            (point)))
        (if (re-search-forward drawer-re
                               nil t)
            ;; Remove existing drawer.
            (progn
              (goto-char (match-beginning 0))
              (replace-match ""))
          (org-end-of-meta-data t))
        ;; Insert new drawer + format.
        (org-insert-drawer nil drawer)
        (beginning-of-line 0)
        (org-indent-line)
        (forward-line)
        (insert content)
        (beginning-of-line 1)
        (org-indent-line)
        (beginning-of-line 2)
        (org-indent-line)
        ;; TODO: Avoid adding trailing caused by org-indent-line.
        (delete-trailing-whitespace)))))

(defun ar/org-build-backlog-link ()
  "Build an org backlog link, prompting for url and description."
  (format "TODO [[%s][%s]]"
          (if (string-match-p "^http" (current-kill 0))
              (current-kill 0)
            (read-string "URL: "))
          (read-string "Description: ")))

(defun ar/org-build-link (url description)
  "Build an org link with URL and DESCRIPTION."
  (format "[[%s][%s]]" url description))

(defun ar/org-blog-custom-id-from-title (title)
  "Create an org CUSTOM_ID from a TITLE."
  (replace-regexp-in-string " "
                            "-"
                            (replace-regexp-in-string "[^-a-zA-Z 0-9]"
                                                      ""
                                                      (downcase title))))

(defun ar/org-point-to-heading-1 ()
  "Move point to heading level 1."
  (while (org-up-heading-safe)))

(defun ar/org-element-at-heading-1 ()
  "Get nearest heading 1 element."
  (save-excursion
    (ar/org-point-to-heading-1)
    (org-element-at-point)))

(defun ar/org-get-element-type (element)
  "Get ELEMENT type."
  (nth 0 element))

(defun ar/org-get-element-properties (element)
  "Get ELEMENT properties."
  (nth 1 element))

(defun ar/org-custom-id-at-heading-1 ()
  "Get :CUSTOM_ID: property at nearest heading 1."
  (plist-get (ar/org-get-element-properties
              (ar/org-element-at-heading-1))
             :CUSTOM_ID))

;; https://github.com/howardabrams/dot-files/blob/HEAD/emacs-client.org
(defun ar/org-src-color-blocks-light ()
  "Color the block headers and footers to make them stand out more for lighter themes."
  (interactive)
  (custom-set-faces
   '(org-block-begin-line
     ((t (:underline "#A7A6AA" :foreground "#008ED1" :background "#EAEAFF"))))
   '(org-block-end-line
     ((t (:overline "#A7A6AA" :foreground "#008ED1" :background "#EAEAFF"))))
   '(which-func ((t (:foreground "#008000"))))))

;; Based on https://github.com/howardabrams/dot-files/blob/HEAD/emacs-client.org
(defun ar/org-src-color-blocks-dark ()
  "Color the block headers and footers to make them stand out more for dark themes."
  (interactive)
  (custom-set-faces
   '(org-block-begin-line
     ((t (:foreground "#008ED1" :background nil))))
   '(org-block ((t (:background "SlateBlue4" :foreground nil :box nil))))
   '(org-block-end-line
     ((t (:foreground "#008ED1" :background nil))))
   '(which-func ((t (:foreground "green"))))))

;; https://github.com/jkitchin/scimax/blob/35fb264c9aa4e525d9e39b6fd54aeae9844d6ebd/scimax-org.el#L830
(defun ar/org-return (&optional arg)
  "Add new list item, heading or table row with RET.
A double return on an empty element deletes it.
Use a prefix arg to get regular RET.
A prefix arg of 4 opens link in new window.
A prefix arg of 5 opens link in new frame."
  (interactive "P")
  (cond
   ;; single prefix arg, no fancy stuff, just org-return
   ((and arg (listp arg) (equal arg '(4)))
    (org-return))

   ((null arg)
    (cond

     ((eq 'line-break (car (org-element-context)))
      (org-return t))

     ;; Open links like usual, unless point is at the end of a line.
     ((and (eq 'link (car (org-element-context))) (not (eolp)))
      (org-return))

     ((looking-at org-heading-regexp)
      (org-return))


     ;; when you are here
     ;; * headline...
     ;;              ^
     ;; this rule is activated
     ((and (bolp)
	   ;; This avoids the case where you are at the beginning of a line that is not folded
	   (save-excursion
	     (let ((p (point)))
	       (org-beginning-of-line)
	       (not (= p (point)))))
	   ;; This is a heuristic device where I found C-a C-e does not return
	   ;; to the same place. I feel like this is new behavior since org
	   ;; 9.5ish, but am not sure
	   (save-excursion
	     (let ((p (point)))
	       (org-beginning-of-line)
	       (org-end-of-line)
	       (not (= p (point))))))
      (org-show-entry)
      (org-insert-heading))

     ;; It doesn't make sense to add headings in inline tasks. Thanks Anders
     ;; Johansson!
     ((org-inlinetask-in-task-p)
      (org-return))

     ;; checkboxes - add new or delete empty
     ((org-at-item-checkbox-p)
      (cond
       ;; at the end of a line.
       ((and (eolp)
	     (not (eq 'item (car (org-element-context)))))
	(org-insert-todo-heading nil))
       ;; no content, delete
       ((and (eolp) (eq 'item (car (org-element-context))))
	(delete-region (line-beginning-position) (point)))
       ((eq 'paragraph (car (org-element-context)))
	(goto-char (org-element-property :end (org-element-context)))
	(org-insert-todo-heading nil))
       (t
	(org-return))))

     ;; lists end with two blank lines, so we need to make sure we are also not
     ;; at the beginning of a line to avoid a loop where a new entry gets
     ;; created with only one blank line.
     ((org-in-item-p)
      (cond
       ;; empty definition list
       ((and (looking-at " ::")
	     (looking-back "- " 3))
	(beginning-of-line)
	(delete-region (line-beginning-position) (line-end-position)))
       ;; empty item
       ((and (looking-at "$")
	     (looking-back "- " 3))
	(beginning-of-line)
	(delete-region (line-beginning-position) (line-end-position)))
       ;; numbered list
       ((and (looking-at "$")
	     (looking-back "[0-9]+. " (line-beginning-position)))
	(beginning-of-line)
	(delete-region (line-beginning-position) (line-end-position)))
       ((and (looking-at "$")
	     (looking-at "^"))
	(org-return))
       ;; insert new item
       (t
	(end-of-line)
	(org-insert-item))))

     ;; org-heading
     ((org-at-heading-p)
      (if (not (string= "" (org-element-property :title (org-element-context))))
	  (progn
	    ;; Go to end of subtree suggested by Pablo GG on Disqus post.
	    (org-end-of-subtree)
	    (org-insert-heading-respect-content)
	    (outline-show-entry))
	;; The heading was empty, so we delete it
	(beginning-of-line)
	(delete-region (line-beginning-position) (line-end-position))))

     ;; tables
     ((org-at-table-p)
      (if (-any?
	   (lambda (x) (not (string= "" x)))
	   (nth
	    (- (org-table-current-dline) 1)
	    (remove 'hline (org-table-to-lisp))))
	  (org-return)
	;; empty row
	(beginning-of-line)
	(delete-region (line-beginning-position) (line-end-position))
	(org-return)))
     ;; fall-through
     (t
      (org-return))))

   ;; other window,
   ((= arg 4)
    (clone-indirect-buffer-other-window (buffer-name) t)
    (org-return))

   ;; other frame
   ((= arg 5)
    (clone-frame)
    (org-return))

   ;; fall-through case
   (t
    (org-return))))

(defun ar/org-timestamp-at-point ()
  "Update blog entry timestamp at point."
  (interactive)
  (ar/org-update-drawer "MODIFIED"
                        (format-time-string "[%Y-%m-%d %a]")))

(defun ar/org--preprocess-url-title (url-title)
  "Reformat page URL-TITLE For example:
HTTPS Is Easy | Irreal => HTTPS Is Easy (Irreal)"
  (string-match "^\\(.*\\)\\( | \\)\\(.*\\)$" url-title)
  (let ((site (match-string 3 url-title))
        (description (match-string 1 url-title)))
    (if (and site description)
        (format "%s (%s)" description site)
      url-title)))

(defun ar/org-insert-clipboard-link ()
  "Insert a bookmark link from clipboard."
  (interactive)
  (cl-assert (string-match-p "^http" (current-kill 0)) nil "Not URL in clipboard")
  (org-cliplink-retrieve-title
   (current-kill 0)
   (lambda (url default-description)
     (insert (format "%s."
                     (ar/org-build-link url
                                        (read-string "Description: " (ar/org--preprocess-url-title
                                                                      default-description))))))))

(defun ar/org-clipboard-url-or-title ()
  "Return URL if found in clipboard or query for title otherwise."
  (let ((value (substring-no-properties (current-kill 0))))
    (if (string-match-p "^http" value)
        value
      (read-string (format "(%s): " value) nil nil value))))

(defun ar/org-get-headings-in-file (filename &optional needle target-level)
  "Return a list of cons: (heading . marker) for FILENAME searching matching NEEDLE regexp and TARGET-LEVEL if set.  Ignored otherwise."
  ;; This method is mostly distilled from `helm-org--get-candidates-in-file'.
  (with-current-buffer (pcase filename
                         ((pred bufferp) filename)
                         ((pred stringp) (find-file-noselect filename t)))
    (let ((match-fn #'match-string)
          (search-fn (lambda ()
                       (re-search-forward
                        org-complex-heading-regexp nil t))))
      (save-excursion
        (save-restriction
          (unless (and (bufferp filename)
                       (buffer-base-buffer filename))
            ;; Only widen direct buffers, not indirect ones.
            (widen))
          (goto-char (point-min))
          (and (boundp 'org-outline-path-cache)
               (setq org-outline-path-cache nil))
          (-filter (lambda (item)
                     (if needle
                         (s-matches-p needle (car item))
                       t))
                   (cl-loop with width = 1000
                            while (funcall search-fn)
                            for beg = (point-at-bol)
                            for end = (point-at-eol)
                            when (null (text-property-any
                                        beg end 'fontified t))
                            do (jit-lock-fontify-now beg end)
                            for level = (length (match-string 1))
                            for heading = (funcall match-fn 4)
                            if (or (null target-level)
                                   (eq level target-level))
                            collect `(,(funcall match-fn 0)
                                      . ,(point-marker)))))))))

(defun ar/org-entry-child-headings (path id)
  "Get org child headings for entry with PATH and ID."
  (with-current-buffer (find-file-noselect (expand-file-name path))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (cl-assert (ar/buffer-string-match-p (format ":CUSTOM_ID:[ ]*%s" id))
                (format "Cannot find %s#%s" path id))
        (goto-char (ar/buffer-first-match-beginning))
        (org-end-of-meta-data t)
        (let ((child-headings '())
              (child-heading))
          (when (org-at-heading-p)
            ;; Extract first child.
            (add-to-list 'child-headings
                         (cons (org-get-heading 'no-tags)
                               (copy-marker (point))))
            (while (org-get-next-sibling)
              (add-to-list 'child-headings
                           (cons (org-get-heading 'no-tags)
                                 (copy-marker (point))))))
          child-headings)))))

(defun ar/org-goto-marker (marker)
  "Go to org file MARKER."
  (switch-to-buffer (marker-buffer marker))
  (goto-char (marker-position marker))
  (org-show-context)
  (re-search-backward "^\\*+ " nil t)
  (org-show-entry)
  (org-show-subtree)
  (recenter-top-bottom 3))

;; Bookmarks, backlog and TODO pickers (formerly ar-ivy-org.el).

(declare-function org-link-resolved-clipboard-url-or-title "org-link")
(declare-function org-link-url "org-link")
(declare-function org-link-title "org-link")

(defun ar/org--read (prompt items action)
  "Pick from ITEMS (in their order) with PROMPT and call ACTION with it.
ITEMS is an alist of (text . value).  ACTION receives the (text . value)."
  (funcall action
           (assoc (completing-read prompt
                                   (completion-table-with-metadata
                                    items
                                    '((display-sort-function . identity)
                                      (cycle-sort-function . identity)))
                                   nil t)
                  items)))

(defun ar/org-add-bookmark-dwim ()
  "Add a bookmark or TODO to backlog from clipboard."
  (interactive)
  (require 'org-link)
  (org-link-resolved-clipboard-url-or-title
   (lambda (link)
     (ar/org--read "Save to: "
                       (ar/org--blog-items "~/stuff/projects/blog/index.org" "\\(bookmarks\\)\\|\\(backlog\\)")
                       (lambda (selection)
                         (let ((breadcrumb-marker (point-marker))
                               (category (car selection))
                               (marker (cdr selection)))
                           (switch-to-buffer (marker-buffer marker))
                           (widen)
                           (goto-char (marker-position marker))
                           (org-show-context)
                           (re-search-backward "^\\*+ " nil t)
                           (org-show-entry)
                           (org-show-subtree)
                           (org-end-of-meta-data t)

                           (cond ((s-matches-p "Bookmarks" category)
                                  (if (org-link-url link)
                                      (insert (format "- [[%s][%s]].\n" (org-link-url link) (org-link-title link)))
                                    (insert (format "- %s.\n" (read-string "Bookmark: " (org-link-title link)))))
                                  (org-sort-list nil ?a)

                                  ;; Remove duplicates after inserting new one.
                                  (let ((begin (org-in-item-p)))
                                    (cl-assert begin nil "Not in list")
                                    (goto-char begin)
                                    (let* ((struct (org-list-struct))
                                           (prevs (org-list-prevs-alist struct)))
                                      (delete-duplicate-lines (org-list-get-list-begin begin struct prevs)
                                                              (org-list-get-list-end begin struct prevs)))))
                                 ((s-matches-p "backlog" category)
                                  (org-insert-heading)
                                  (if (org-link-url link)
                                      (insert (format "TODO [[%s][%s]]." (org-link-url link) (org-link-title link)))
                                    (insert (format "TODO %s." (read-string "TODO: " (org-link-title link)))))
                                  (ar/org-timestamp-at-point)))

                           (ar/org-timestamp-at-point)

                           (hide-other)
                           (save-buffer)
                           (switch-to-buffer (marker-buffer breadcrumb-marker))
                           (message "Added \"%s\" to \"%s\"" (org-link-title link) category)))))))

(defun ar/org-add-backlog-link ()
  "Add a link to blog."
  (interactive)
  (ar/org-add-backlog-url (if (string-match-p "^http" (current-kill 0))
                                  (current-kill 0)
                                (read-string "URL: "))))

(defun ar/org-add-backlog-url (url)
  "Add a bookmark to blog."
  (org-cliplink-retrieve-title
   url
   (lambda (url description)
     (setq description
           (ar/org--preprocess-url-title
            (read-string "Description: " description)))
     (ar/org--read "Heading: "
                       (ar/org--blog-items "~/stuff/projects/blog/index.org" "backlog")
                       (lambda (item)
                         (let ((breadcrumb-marker (point-marker))
                               (marker (cdr item)))

                           (save-excursion
                             (save-restriction
                               (switch-to-buffer (marker-buffer marker))
                               (widen)
                               (goto-char (marker-position marker))
                               (org-show-context)
                               (re-search-backward "^\\*+ " nil t)
                               (org-show-entry)

                               (org-show-subtree)
                               (org-end-of-meta-data t)
                               (org-insert-heading)

                               (insert (format "TODO [[%s][%s]]." url description))
                               (ar/org-timestamp-at-point)
                               (save-buffer)

                               (switch-to-buffer (marker-buffer breadcrumb-marker)))))
                         (message "Added: \"%s\"" url))))))


(defun ar/org--blog-items (filename needle)
  (sort
   (mapcar (lambda (item)
             ;;  * [2014-07-13 Sun] [[#emacs-meetup][#]] Emacs London meetup bookmarks
             ;; <------------ remove ------------------>
             (let* ((text (replace-regexp-in-string ".*#\\]\\] " ""
                                                    (car item)))
                    (text-no-properties (substring-no-properties text)))
               (setcar item text-no-properties)
               item))
           (ar/org-get-headings-in-file filename needle))
   (lambda (a b)
     (string< (car a) (car b)))))

(defun ar/org-my-todos ()
  "Navigate to TODO or mark as done."
  (interactive)
  (ar/org--read "TODOs: "
                    (sort
                     (mapcar (lambda (item)
                               ;;  ********* TODO Emacs London meetup bookmarks
                               ;; <--- remove --->
                               (cons (substring (replace-regexp-in-string "[* ]*TODO[ ]*" ""
                                                                          (car item)))
                                     (cdr item)))
                             (ar/org-get-headings-in-file (ar/org-get-daily-file-path) "TODO"))
                     (lambda (a b)
                       (string< (car a) (car b))))
                    (lambda (item)
                      (let ((marker (cdr item)))
                        (org-goto-marker-or-bmk marker)
                        (org-show-siblings)))))

(provide 'ar-org)

;;; ar-org.el ends here
