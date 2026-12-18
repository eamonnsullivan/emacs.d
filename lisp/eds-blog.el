;;; eds-blog.el --- Blogging tools and initialisation -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Eamonn Sullivan <me@eamonnsullivan.co.uk>

;; Author: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Maintainer: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Version: 0.1
;; Package-Requires: ((emacs "31.0"))
;; Keywords: blog, publishing, tools
;; URL: https://github.com/eamonnsullivan/eds-blog

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file provides initialisation and tools for blogging workflows
;; in Emacs, supporting publishing, editing, and organisation.

;;; Licence:

;; This programme is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public Licence as published by
;; the Free Software Foundation, either version 3 of the Licence, or
;; (at your option) any later version.

;; This programme is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public Licence for more details.

;; You should have received a copy of the GNU General Public Licence
;; along with this programme.  If not, see <https://www.gnu.org/licenses/>.

;;; Code:

(require 'eds-utils)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'widget)
(require 'wid-edit)

(declare-function magit-run-git "magit-process" (&rest args))

(defun eds-blog/post-url-regexp (slug)
  "Return a regexp matching a post URL line for SLUG."
  (format "^url:[ \t]*[\"']?/posts/%s/?[\"']?[ \t]*$"
          (regexp-quote slug)))

(defun eds-blog/main-posts ()
  "Return a pair of post paths and URL lines from `main' in this project."
  (with-temp-buffer
    (unless (eql 0 (process-file "git" nil '(t nil) nil
                                 "ls-tree" "-r" "-t" "--name-only" "-z"
                                 "main" "--" "content/posts"))
      (user-error "Could not list posts on main in %s" default-directory))
    (let ((paths (split-string (buffer-string) "\0" t)))
      (erase-buffer)
      (pcase (process-file "git" nil '(t nil) nil
                           "grep" "-I" "-h" "--no-line-number" "--no-column"
                           "--no-color" "-e" "^url:" "main" "--"
                           "content/posts/*.md")
        (0 (cons paths (buffer-string)))
        (1 (cons paths "")) ; No matching URL lines.
        (_ (user-error "Could not read post URLs on main in %s"
                       default-directory))))))

(defun eds-blog/slug-taken-p (project slug)
  "Return non-nil if SLUG is already used by a post in PROJECT.
SLUG is taken when `content/posts/SLUG.md' or a `content/posts/SLUG'
directory exists, or when any Markdown file under `content/posts' has
a front matter `url' of `/posts/SLUG/' (with or without the trailing
slash or quotes)."
  (let* ((posts-dir (expand-file-name "content/posts" project))
         (url-regexp (eds-blog/post-url-regexp slug)))
    (and (file-directory-p posts-dir)
         (or (file-exists-p (expand-file-name (concat slug ".md") posts-dir))
             (file-directory-p (expand-file-name slug posts-dir))
             (seq-some
              (lambda (file)
                (with-temp-buffer
                  ;; Front matter is at the top, so no need to read it all.
                  (insert-file-contents file nil 0 4096)
                  (goto-char (point-min))
                  (re-search-forward url-regexp nil t)))
              (directory-files-recursively posts-dir "\\.md\\'"))))))

(defun eds-blog/unique-slug (project title &optional main-posts)
  "Return a slug for TITLE that is not yet used by a post in PROJECT.
Also check MAIN-POSTS, when supplied, as returned by `eds-blog/main-posts'.
Start with the plain slug and append -2, -3 and so on until it is free."
  (let* ((base (eds-utils/process-title title))
         (slug base)
         (n 1))
    (while (or (eds-blog/slug-taken-p project slug)
               (and main-posts
                    (let ((path (concat "content/posts/" slug)))
                      (or (member (concat path ".md") (car main-posts))
                          (member path (car main-posts))
                          (string-match-p (eds-blog/post-url-regexp slug)
                                          (cdr main-posts))))))
      (setq n (1+ n)
            slug (format "%s-%d" base n)))
    slug))

(defun eds-blog/insert-skeleton-blog-post (title &optional author slug)
  "Insert Hugo front matter for a blog post with TITLE.
When AUTHOR is non-nil and non-empty, include it in the post metadata.
When SLUG is non-nil, use it for the post URL instead of one derived
from TITLE."
  (let* ((date (format-time-string "%Y-%m-%d"))
         (slug (or slug (eds-utils/process-title title)))
         (url (format "/posts/%s/" slug)))
    (goto-char (point-min))
    (insert (format "---\ntitle: %s\ndate: \"%sT00:00:00+00:00\"\nurl: %s\n%s"
                    (json-encode-string title)
                    date
                    (json-encode-string url)
                    (if (and author (not (string-empty-p author)))
                        (format "author: %s\n" (json-encode-string author))
                      ""))
            "tags: []\n---\n\n")))

(defun eds-blog/start-blog-post (project title &optional author)
  "Create a new post for PROJECT with TITLE and today's date on a new branch.
When AUTHOR is non-nil and non-empty, include it in the post metadata.
If the slug derived from TITLE is used in the working tree or on `main',
append -2, -3 and so on, and use the chosen slug in the filename, branch
and URL."
  (unless (fboundp 'magit-run-git)
    (require 'magit))
  (let* ((project (expand-file-name project))
         (default-directory (file-name-as-directory project))
         (slug (eds-blog/unique-slug project title (eds-blog/main-posts)))
         (branch (concat (format-time-string "%Y-%m-%d") "-" slug))
         (filename (expand-file-name (concat "content/posts/" slug ".md")
                                     project)))
    ;; Run synchronously, with `default-directory' bound to the project.
    ;; The async Magit commands refresh from a process sentinel after this
    ;; binding has gone, which fails with "Not inside Git repository".
    (unless (eql 0 (magit-run-git "checkout" "-b" branch "main"))
      (user-error "Could not create branch %s in %s" branch project))
    (when (or (file-exists-p filename) (file-symlink-p filename))
      (user-error "Post already exists after checkout: %s" filename))
    (find-file filename)
    (eds-blog/insert-skeleton-blog-post title author slug)
    (save-buffer)))

(defun eds/launch-blog-ux ()
  "Open a panel to start a blog post."
  (interactive)
  (let* ((buffer (get-buffer-create "*Blog*"))
         (window (display-buffer-in-side-window buffer '((side . bottom)
                                                         (slot . 0)
                                                         (window-height . 12)))))
    (select-window window)
    (kill-all-local-variables)
    (let ((inhibit-read-only t))
      (erase-buffer)))
  (remove-overlays)
  (widget-insert "Start a blog post:\n\n")
  (let* ((project (widget-create 'radio-button-choice
                                 :tag "Project: "
                                 :value "~/git/svpsouthruislip.org.uk"
                                 '(item :tag "SVP" "~/git/svpsouthruislip.org.uk")
                                 '(item :tag "Personal" "~/git/eamonnsullivan.co.uk")))
         (title (widget-create 'editable-field
                               :format "Title: %v\n"
                               ""))
         (author (widget-create 'editable-field
                                :format "Author: %v\n"
                                "Paul O'Regan")))
    (widget-put project
                :notify
                (lambda (widget &rest _)
                  (pcase (widget-value widget)
                    ("~/git/svpsouthruislip.org.uk"
                     (widget-apply author :value-set "Paul O'Regan"))
                    ("~/git/eamonnsullivan.co.uk"
                     (widget-apply author :value-set "Eamonn Sullivan")))))

    (widget-create 'push-button
                   :notify (lambda (&rest _) (kill-buffer))
                   "Cancel")
    (widget-insert " ")
    (widget-create 'push-button
                   :notify (lambda (&rest _)
                             (let ((project-value (widget-value project))
                                   (title-value (widget-value title))
                                   (author-value (widget-value author)))
                               (kill-buffer)
                               (eds-blog/start-blog-post project-value title-value author-value)))
                   "Create")
    (use-local-map widget-keymap)
    (widget-setup)
    (goto-char (widget-get title :from))
    (widget-forward 1)))

;;;###autoload
(defun eds-blog/start-personal-blog-post (title &optional author)
  "Create a new post on my personal blog with TITLE.
When AUTHOR is non-nil and non-empty, include it in the post metadata."
  (interactive "sTitle: ")
  (eds-blog/start-blog-post "~/git/eamonnsullivan.co.uk" title author))

;;;###autoload
(defun eds-blog/start-svp-blog-post (title &optional author)
  "Create a new post on the svp blog with TITLE.
When AUTHOR is non-nil and non-empty, include it in the post metadata."
  (interactive "sTitle: ")
  (eds-blog/start-blog-post "~/git/svpsouthruislip.org.uk" title author))

(defun eds-blog/link-to-svp-contact-page (selected-text)
  "Make a link to the SVP's contact page from SELECTED-TEXT."
  (if (> (length selected-text) 0)
      (format "[%s](/contact/)" selected-text)
    nil))

;;;###autoload
(defun eds-blog/make-svp-contact-link ()
  "Make a link to the SVP's contact page from the current selection."
  (interactive)
  (if (use-region-p)
      (let ((yank-text (buffer-substring-no-properties (region-beginning) (region-end))))
        (if (> (length yank-text) 0)
            (progn
              (delete-region (region-beginning) (region-end))
              (insert (eds-blog/link-to-svp-contact-page yank-text)))
          (message "No active selection found!")))))


(defun eds-blog/markdown-convert-buffer-to-org ()
  "Convert the current Markdown buffer to a sibling .org file using Pandoc.
Pass the accessible buffer contents to Pandoc without changing the buffer.
Signal a user error if the buffer has no file, Pandoc is absent, or
conversion fails.  Return the output filename on success."
  (interactive)
  (unless (buffer-file-name)
    (user-error "Buffer not attached to any file"))
  (let ((executable (executable-find "pandoc"))
        (output-file (concat (file-name-sans-extension
                              (expand-file-name (buffer-file-name)))
                             ".org")))
    (unless executable
      (user-error "Pandoc not found; install pandoc to convert Markdown"))
    (let ((status (call-process-region (point-min) (point-max)
                                       executable nil nil nil
                                       "-f" "markdown" "-t" "org"
                                       "-o" output-file)))
      (unless (equal status 0)
        (user-error "Pandoc conversion failed: %s" status)))
    (message "Saved Org conversion to %s" output-file)
    output-file))

(provide 'eds-blog)
;;; eds-blog.el ends here
