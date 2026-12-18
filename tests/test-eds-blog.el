;;; test-eds-blog.el --- unit tests for eds-blog.el  -*- lexical-binding:t -*-
;;
;; Copyright (C) 2026 Eamonnn Sullivan
;;
;;
;; Author: Eamonn Sullivan <me@eamonnsullivan.co.uk>
;; Version: 1.0
;; Keywords: emacs org-mode
;; URL: https://eamonnsullivan.co.uk
;;
;;
;;; Commentary:
;;
;;
;;; Code:

(load-file "tests/setup.el")

(describe "eds-blog/insert-skeleton-blog-post"
  (it "inserts Hugo front matter without an author"
    (with-temp-buffer
      (cl-letf (((symbol-function 'format-time-string)
                 (lambda (&rest _) "2026-03-19")))
        (eds-blog/insert-skeleton-blog-post "My First Blog Post")
        (expect (buffer-string)
                :to-equal
                (concat "---\n"
                        "title: \"My First Blog Post\"\n"
                        "date: \"2026-03-19T00:00:00+00:00\"\n"
                        "url: \"/posts/my-first-blog-post/\"\n"
                        "tags: []\n"
                        "---\n\n")))))

  (it "includes a non-empty author in Hugo front matter"
    (with-temp-buffer
      (cl-letf (((symbol-function 'format-time-string)
                 (lambda (&rest _) "2026-03-19")))
        (eds-blog/insert-skeleton-blog-post "SVP News" "Paul O'Regan")
        (expect (buffer-string)
                :to-equal
                (concat "---\n"
                        "title: \"SVP News\"\n"
                        "date: \"2026-03-19T00:00:00+00:00\"\n"
                        "url: \"/posts/svp-news/\"\n"
                        "author: \"Paul O'Regan\"\n"
                        "tags: []\n"
                        "---\n\n")))))

  (it "omits an empty author from Hugo front matter"
    (with-temp-buffer
      (cl-letf (((symbol-function 'format-time-string)
                 (lambda (&rest _) "2026-03-19")))
        (eds-blog/insert-skeleton-blog-post "Personal News" "")
        (expect (buffer-string) :not :to-match "author:"))))

  (it "uses an explicit slug for the URL instead of the title"
    (with-temp-buffer
      (cl-letf (((symbol-function 'format-time-string)
                 (lambda (&rest _) "2026-03-19")))
        (eds-blog/insert-skeleton-blog-post "An Example" nil "an-example-2")
        (expect (buffer-string) :to-match "url: \"/posts/an-example-2/\"")))))

(describe "eds-blog/start-blog-post"
  (before-each
    (spy-on 'eds-blog/main-posts :and-return-value (cons nil "")))

  (it "loads Magit when its Git runner is undefined"
    (spy-on 'find-file)
    (spy-on 'eds-blog/insert-skeleton-blog-post)
    (spy-on 'save-buffer)
    (let ((original-require (symbol-function 'require)))
      (cl-letf (((symbol-function 'magit-run-git) nil)
                ((symbol-function 'require)
                 (lambda (feature &rest args)
                   (if (eq feature 'magit)
                       (progn
                         (fset 'magit-run-git (lambda (&rest _) 0))
                         feature)
                     (apply original-require feature args)))))
        (eds-blog/start-blog-post "/mock/project" "First Post")))
    (expect 'find-file :to-have-been-called-with
            "/mock/project/content/posts/first-post.md"))

  (it "creates a new blog post file with the correct name and branch"
    (let ((project "/mock/project")
          (title "My First Blog Post"))
      (spy-on 'find-file)
      (spy-on 'eds-blog/insert-skeleton-blog-post)
      (spy-on 'save-buffer)
      (spy-on 'magit-run-git :and-return-value 0)
      (eds-blog/start-blog-post project title)
      (let* ((expected-branch (concat (format-time-string "%Y-%m-%d") "-my-first-blog-post"))
             (expected-filename (concat project "/content/posts/" "my-first-blog-post.md")))
        (expect 'find-file :to-have-been-called-with expected-filename)
        (expect 'eds-blog/insert-skeleton-blog-post
                :to-have-been-called-with title nil "my-first-blog-post")
        (expect 'save-buffer :to-have-been-called)
        (expect 'magit-run-git :to-have-been-called-with
                "checkout" "-b" expected-branch "main"))))

  (it "signals a user error and creates no file when git fails"
    (spy-on 'find-file)
    (spy-on 'magit-run-git :and-return-value 128)
    (expect (eds-blog/start-blog-post "/mock/project" "Some Title")
            :to-throw 'user-error)
    (expect 'find-file :not :to-have-been-called))

  (it "passes author to the skeleton blog post"
    (let ((project "/mock/project")
          (title "My First Blog Post")
          (author "Eamonn Sullivan"))
      (spy-on 'find-file)
      (spy-on 'eds-blog/insert-skeleton-blog-post)
      (spy-on 'save-buffer)
      (spy-on 'magit-run-git :and-return-value 0)
      (eds-blog/start-blog-post project title author)
      (expect 'eds-blog/insert-skeleton-blog-post
              :to-have-been-called-with title author "my-first-blog-post")))

  (it "appends a suffix to the file, branch and URL when the slug is taken"
    (let ((project (make-temp-file "eds-blog-" t)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "content/posts" project) t)
            (write-region "old" nil
                          (expand-file-name "content/posts/an-example.md" project))
            (spy-on 'find-file)
            (spy-on 'save-buffer)
            (spy-on 'magit-run-git :and-return-value 0)
            (spy-on 'eds-blog/insert-skeleton-blog-post)
            (eds-blog/start-blog-post project "An Example")
            (expect 'find-file :to-have-been-called-with
                    (concat project "/content/posts/an-example-2.md"))
            (expect 'magit-run-git :to-have-been-called-with
                    "checkout" "-b"
                    (concat (format-time-string "%Y-%m-%d") "-an-example-2")
                    "main")
            (expect 'eds-blog/insert-skeleton-blog-post
                    :to-have-been-called-with "An Example" nil "an-example-2"))
        (delete-directory project t)))))

(describe "eds-blog/start-blog-post with a Git repository"
  (let (project)
    (before-each
      (setq project (make-temp-file "eds-blog-git-" t))
      (let ((default-directory (file-name-as-directory project)))
        (spy-on 'magit-run-git :and-call-fake
                (lambda (&rest args)
                  (apply #'process-file "git" nil nil nil args)))
        (expect (magit-run-git "init" "-b" "main") :to-equal 0)
        (expect (magit-run-git "config" "user.name" "Blog Test") :to-equal 0)
        (expect (magit-run-git "config" "user.email" "blog-test@example.com") :to-equal 0)
        (expect (magit-run-git "config" "commit.gpgsign" "false") :to-equal 0)
        (make-directory (expand-file-name "content/posts" project) t)))

    (after-each
      (dolist (buffer (buffer-list))
        (let ((filename (buffer-file-name buffer)))
          (when (and filename (file-in-directory-p filename project))
            (kill-buffer buffer))))
      (delete-directory project t))

    (it "skips filename and URL collisions that exist only on main"
      (let* ((default-directory (file-name-as-directory project))
             (original "---\ntitle: Original\n---\nOriginal body.\n")
             (legacy "---\nurl: \"/posts/an-example-2/\"\n---\nLegacy body.\n")
             (original-path "content/posts/an-example.md")
             (legacy-path "content/posts/nested/legacy.md")
             (new-path "content/posts/an-example-3.md"))
        (make-directory "content/posts/nested")
        (write-region original nil original-path)
        (write-region legacy nil legacy-path)
        (expect (magit-run-git "add" "content/posts") :to-equal 0)
        (expect (magit-run-git "commit" "-m" "Add existing posts") :to-equal 0)
        (expect (magit-run-git "checkout" "-b" "older") :to-equal 0)
        (expect (magit-run-git "rm" "-r" "content/posts") :to-equal 0)
        (expect (magit-run-git "commit" "-m" "Remove posts on older branch") :to-equal 0)
        (expect (file-exists-p original-path) :to-be nil)
        (save-current-buffer
          (eds-blog/start-blog-post project "An Example"))
        (expect (file-exists-p new-path) :to-be-truthy)
        (dolist (post (list (cons original-path original)
                            (cons legacy-path legacy)))
          (with-temp-buffer
            (insert-file-contents (car post))
            (expect (buffer-string) :to-equal (cdr post))))
        (with-temp-buffer
          (insert-file-contents new-path)
          (expect (buffer-string) :to-match "url: \"/posts/an-example-3/\""))
        (with-temp-buffer
          (expect (process-file "git" nil t nil "branch" "--show-current")
                  :to-equal 0)
          (expect (string-trim (buffer-string))
                  :to-equal (concat (format-time-string "%Y-%m-%d")
                                    "-an-example-3")))))

    (it "refuses to open a file that appears during checkout"
      (let ((path (expand-file-name "content/posts/an-example.md" project)))
        (spy-on 'eds-blog/main-posts :and-return-value (cons nil ""))
        (spy-on 'magit-run-git :and-call-fake
                (lambda (&rest _)
                  (write-region "Original body." nil path)
                  0))
        (spy-on 'find-file)
        (expect (eds-blog/start-blog-post project "An Example")
                :to-throw 'user-error)
        (expect 'find-file :not :to-have-been-called)
        (with-temp-buffer
          (insert-file-contents path)
          (expect (buffer-string) :to-equal "Original body."))))))

(describe "eds-blog/slug-taken-p"
  (let (project)
    (before-each
      (setq project (make-temp-file "eds-blog-" t))
      (make-directory (expand-file-name "content/posts" project) t))
    (after-each
      (delete-directory project t))

    (it "is nil when the posts directory does not exist"
      (expect (eds-blog/slug-taken-p "/mock/project" "an-example") :to-be nil))

    (it "is nil when nothing uses the slug"
      (write-region "---\ntitle: x\nurl: \"/posts/other/\"\n---\n" nil
                    (expand-file-name "content/posts/other.md" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be nil))

    (it "is true when a file has the slug as its name"
      (write-region "x" nil (expand-file-name "content/posts/an-example.md" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be-truthy))

    (it "is true when a directory has the slug as its name"
      (make-directory (expand-file-name "content/posts/an-example" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be-truthy))

    (it "is true when another file's front matter url uses the slug"
      (write-region "---\ntitle: Old\nurl: \"/posts/an-example/\"\n---\n" nil
                    (expand-file-name "content/posts/2020-old-name.md" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be-truthy))

    (it "matches an unquoted url without a trailing slash"
      (write-region "---\nurl: /posts/an-example\n---\n" nil
                    (expand-file-name "content/posts/old.md" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be-truthy))

    (it "does not match a url that merely starts with the slug"
      (write-region "---\nurl: \"/posts/an-example-extra/\"\n---\n" nil
                    (expand-file-name "content/posts/old.md" project))
      (expect (eds-blog/slug-taken-p project "an-example") :to-be nil))))

(describe "eds-blog/unique-slug"
  (let (project)
    (before-each
      (setq project (make-temp-file "eds-blog-" t))
      (make-directory (expand-file-name "content/posts" project) t))
    (after-each
      (delete-directory project t))

    (it "returns the plain slug when free"
      (expect (eds-blog/unique-slug project "An Example") :to-equal "an-example"))

    (it "appends -2 when the plain slug is taken"
      (write-region "x" nil (expand-file-name "content/posts/an-example.md" project))
      (expect (eds-blog/unique-slug project "An Example") :to-equal "an-example-2"))

    (it "keeps counting until a free slug is found"
      (write-region "x" nil (expand-file-name "content/posts/an-example.md" project))
      (write-region "x" nil (expand-file-name "content/posts/an-example-2.md" project))
      (write-region "---\nurl: \"/posts/an-example-3/\"\n---\n" nil
                    (expand-file-name "content/posts/legacy.md" project))
      (expect (eds-blog/unique-slug project "An Example") :to-equal "an-example-4"))))

(describe "eds-blog/start-personal-blog-post"
  (it "passes title and author to the personal blog project"
    (spy-on 'eds-blog/start-blog-post
            :and-call-fake (lambda (&rest _) nil))
    (eds-blog/start-personal-blog-post "My Personal Post" "Eamonn Sullivan")
    (expect 'eds-blog/start-blog-post
            :to-have-been-called-with "~/git/eamonnsullivan.co.uk"
                                     "My Personal Post"
                                     "Eamonn Sullivan"))

  (it "passes nil author to the personal blog project when author is omitted"
    (spy-on 'eds-blog/start-blog-post
            :and-call-fake (lambda (&rest _) nil))
    (eds-blog/start-personal-blog-post "My Personal Post")
    (expect 'eds-blog/start-blog-post
            :to-have-been-called-with "~/git/eamonnsullivan.co.uk"
                                     "My Personal Post"
                                     nil)))

(describe "eds-blog/start-svp-blog-post"
  (it "passes title and author to the SVP blog project"
    (spy-on 'eds-blog/start-blog-post)
    (eds-blog/start-svp-blog-post "My SVP Post" "Paul O'Regan")
    (expect 'eds-blog/start-blog-post
            :to-have-been-called-with "~/git/svpsouthruislip.org.uk"
                                     "My SVP Post"
                                     "Paul O'Regan"))

  (it "passes nil author to the SVP blog project when author is omitted"
    (spy-on 'eds-blog/start-blog-post)
    (eds-blog/start-svp-blog-post "My SVP Post")
    (expect 'eds-blog/start-blog-post
            :to-have-been-called-with "~/git/svpsouthruislip.org.uk"
                                     "My SVP Post"
                                     nil)))

(describe "eds-blog/link-to-svp-contact-page"
  (it "inserts a contact link around the provided text"
    (expect (eds-blog/link-to-svp-contact-page "test")
            :to-equal "[test](/contact/)")
    (expect (eds-blog/link-to-svp-contact-page "Hello World")
            :to-equal "[Hello World](/contact/)"))
  (it "returns nil for empty or nil input"
    (expect (eds-blog/link-to-svp-contact-page "")
            :to-be nil)
    (expect (eds-blog/link-to-svp-contact-page nil)
            :to-be nil)))

(describe "eds-blog/markdown-convert-buffer-to-org"
  (it "passes buffer input and literal output paths directly to Pandoc"
    (with-temp-buffer
      (setq buffer-file-name "/tmp/notes ; $(echo unsafe).md")
      (insert "# Unsaved Markdown\n")
      (let ((original (buffer-string))
            (original-point (point))
            (original-modified (buffer-modified-p)))
        (spy-on 'executable-find :and-return-value "/usr/bin/pandoc")
        (spy-on 'call-process-region
                :and-call-fake
                (lambda (start end &rest _)
                  (expect (buffer-substring-no-properties start end)
                          :to-equal original)
                  0))
        (spy-on 'shell-command-on-region)
        (expect (eds-blog/markdown-convert-buffer-to-org)
                :to-equal "/tmp/notes ; $(echo unsafe).org")
        (expect 'call-process-region :to-have-been-called-with
                (point-min) (point-max) "/usr/bin/pandoc" nil nil nil
                "-f" "markdown" "-t" "org"
                "-o" "/tmp/notes ; $(echo unsafe).org")
        (expect 'shell-command-on-region :not :to-have-been-called)
        (expect (buffer-string) :to-equal original)
        (expect (point) :to-equal original-point)
        (expect (buffer-modified-p) :to-equal original-modified))))

  (it "rejects buffers without filenames"
    (with-temp-buffer
      (spy-on 'call-process-region)
      (expect (eds-blog/markdown-convert-buffer-to-org) :to-throw 'user-error)
      (expect 'call-process-region :not :to-have-been-called)))

  (it "reports missing Pandoc without starting a process"
    (with-temp-buffer
      (setq buffer-file-name "/tmp/notes.md")
      (spy-on 'executable-find :and-return-value nil)
      (spy-on 'call-process-region)
      (expect (eds-blog/markdown-convert-buffer-to-org) :to-throw 'user-error)
      (expect 'call-process-region :not :to-have-been-called)))

  (it "reports nonzero exit status and signal termination"
    (dolist (status '(1 "killed"))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/notes.md")
        (insert "# Notes\n")
        (spy-on 'executable-find :and-return-value "/usr/bin/pandoc")
        (spy-on 'call-process-region :and-return-value status)
        (expect (eds-blog/markdown-convert-buffer-to-org) :to-throw 'user-error)
        (expect (buffer-string) :to-equal "# Notes\n")))))

(provide 'test-eds-blog)
;;; test-eds-blog.el ends here
