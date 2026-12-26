;;; orglyth-tests.el --- Tests for Orglyth -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Exercise publishing through the public command with bundled Org.

;;; Code:

(require 'cl-lib)
(require 'cort)
(require 'org-id)
(require 'orglyth-html)
(require 'orglyth-latex)

(defmacro orglyth-tests--with-site (&rest body)
  "Evaluate BODY with a disposable project bound as `root'."
  (declare (indent 0))
  `(let ((root (make-temp-file "orglyth-test-" t))
         (orglyth-html-source-dir-name "src")
         (orglyth-html-asset-extensions '("css" "png"))
         (orglyth-html-exclude-regexp nil)
         (org-html-extension "html"))
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defun orglyth-tests--write (root path content)
  "Write CONTENT to PATH relative to ROOT."
  (let ((file (expand-file-name path root)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert content))))

(defun orglyth-tests--read (root path)
  "Read PATH relative to ROOT."
  (with-temp-buffer
    (insert-file-contents (expand-file-name path root))
    (buffer-string)))

(defvar orglyth-tests--items nil
  "Destination list for `orglyth-add-list-to-list' tests.")

(cort-deftest orglyth-tests-add-list-evaluates-append-once
  '((:equal
     (let ((orglyth-tests--items '(old))
           (calls 0))
       (list (orglyth-add-list-to-list 'orglyth-tests--items '(a old b)
               (= (cl-incf calls) 1))
             orglyth-tests--items
             calls))
     '(orglyth-tests--items (old a b) 1))
    (:equal
     (let ((orglyth-tests--items '(old)))
       (orglyth-add-list-to-list 'orglyth-tests--items '(a b))
       orglyth-tests--items)
     '(a b old))))

(cort-deftest orglyth-tests-publish-tree
  '((:equal
     (orglyth-tests--with-site
       (let ((org-publish-project-alist '(("unrelated")))
             (org-publish-cache (make-hash-table :test 'equal)))
         (puthash "saved" t org-publish-cache)
         (orglyth-tests--write root "src/index.org"
                              "#+title: Field Notes\n\n[[file:posts/cafe.org][Article]]\n")
         (orglyth-tests--write root "src/posts/cafe.org"
                              "#+title: A café visit\n\n* A break\n\n[[file:cup.png]]\n")
         (orglyth-tests--write root "src/posts/cup.png" "image contents")
         (orglyth-tests--write root "src/site.css" "body { color: black; }")
         (orglyth-tests--write root "src/private.el" "not a site asset")
         (list
          (equal (orglyth-html-publish root "public")
                 (expand-file-name "public/" root))
          (and (string-match-p "href=\"posts/cafe.html\""
                               (orglyth-tests--read root "public/index.html"))
               t)
          (let ((page (orglyth-tests--read root "public/posts/cafe.html")))
            (and (string-match-p "<title>A café visit</title>" page)
                 (string-match-p "src=\"cup.png\"" page)
                 t))
          (orglyth-tests--read root "public/posts/cup.png")
          (orglyth-tests--read root "public/site.css")
          (file-exists-p (expand-file-name "public/private.el" root))
          (file-exists-p (expand-file-name "public/posts/cafe.org" root))
          (file-exists-p (expand-file-name "src/index.html" root))
          org-publish-project-alist
          (gethash "saved" org-publish-cache))))
     '(t t t "image contents" "body { color: black; }" nil nil nil
         (("unrelated")) t))))

(cort-deftest orglyth-tests-custom-source-and-republish
  '((:equal
     (orglyth-tests--with-site
       (let ((orglyth-html-source-dir-name "articles")
             (orglyth-html-asset-extensions nil))
         (orglyth-tests--write root "articles/index.org" "Original text")
         (orglyth-tests--write root "articles/site.css" "/* stylesheet */")
         (with-file-modes #o755
           (orglyth-html-publish root "public"))
         (let ((file (expand-file-name "public/index.html" root)))
           (unless (/= 0 (logand (file-modes file) #o044))
             (error "New HTML should be readable by the web server"))
           (set-file-modes file #o640))
         (orglyth-tests--write root "articles/index.org" "Revised text")
         (orglyth-html-publish root "public")
         (list (and (string-match-p "Revised text"
                                    (orglyth-tests--read root "public/index.html"))
                    t)
               (file-modes (expand-file-name "public/index.html" root))
               (file-exists-p (expand-file-name "public/site.css" root)))))
     '(t #o640 nil))))

(cort-deftest orglyth-tests-new-html-honors-default-modes
  '((:equal
     (orglyth-tests--with-site
       (orglyth-tests--write root "src/index.org" "Private text")
       (with-file-modes #o700
         (orglyth-html-publish root "public"))
       (file-modes (expand-file-name "public/index.html" root)))
     #o600)))

(cort-deftest orglyth-tests-invalid-directories
  '((:equal
     (orglyth-tests--with-site
       (let ((missing (condition-case err
                          (orglyth-html-publish root "public")
                        (user-error (error-message-string err)))))
         (make-directory (expand-file-name "src" root))
         (make-symbolic-link "src" (expand-file-name "linked" root))
         (orglyth-tests--write root "existing-file" "keep me")
         (list (and (string-match-p "source directory does not exist" missing) t)
               (file-exists-p (expand-file-name "public" root))
               (mapcar
                (lambda (path)
                  (condition-case err
                      (orglyth-html-publish root path)
                    (user-error
                     (and (string-match-p "must not overlap"
                                          (error-message-string err))
                          t))))
                '("src" "src/output" "linked/output" "."))
               (condition-case err
                   (orglyth-html-publish root "existing-file")
                 (user-error (and (string-match-p "is not a directory"
                                                 (error-message-string err))
                                  t)))
               (orglyth-tests--read root "existing-file"))))
     '(t nil (t t t t) t "keep me"))))

(cort-deftest orglyth-tests-export-failure-and-retry
  '((:equal
     (orglyth-tests--with-site
       (let ((temporary-file-directory (file-name-as-directory root)))
         (orglyth-tests--write root "src/index.org" "#+include: \"missing.inc\"\n")
         (let ((failure (condition-case err
                            (orglyth-html-publish root "public")
                          (error (error-message-string err))))
               (written (file-exists-p (expand-file-name "public/index.html" root))))
           (orglyth-tests--write root "src/missing.inc" "Recovered article\n")
           (orglyth-html-publish root "public")
           (list (and (string-match-p "missing.inc" failure) t)
                 written
                 (and (string-match-p "Recovered article"
                                      (orglyth-tests--read root "public/index.html"))
                      t)
                 (directory-files root nil "\\`orglyth-publish-")))))
     '(t nil t nil))))

(cort-deftest orglyth-tests-export-file-name-links
  '((:equal
     (orglyth-tests--with-site
       (orglyth-tests--write
        root "src/index.org"
        "[[file:posts/first.org][First]]\n\n[[file:posts/first.org::*Section][Section]]\n")
       (orglyth-tests--write
        root "src/posts/first.org"
        "#+export_file_name: custom name#1\n\n* Section\n:PROPERTIES:\n:CUSTOM_ID: detail\n:END:\n")
       (orglyth-html-publish root "public")
       (let ((index (orglyth-tests--read root "public/index.html"))
             (article (orglyth-tests--read root "public/posts/custom name#1.html")))
         (list
          (and (string-match-p "href=\"posts/custom%20name%231.html\">First" index) t)
          (and (string-match-p "href=\"posts/custom%20name%231.html#detail\">Section" index) t)
          (and (string-match-p "id=\"detail\"" article) t)
          (file-exists-p (expand-file-name "public/posts/first.html" root)))))
     '(t t t nil))))

(cort-deftest orglyth-tests-export-file-name-id-links
  '((:equal
     (orglyth-tests--with-site
       (let* ((org-id-track-globally t)
              (org-id-locations-file (expand-file-name "ids" root))
              (org-id-locations (make-hash-table :test 'equal))
              (org-id-files nil)
              (source (file-name-as-directory
                       (file-truename (expand-file-name "src" root)))))
         (orglyth-tests--write
          root "src/index.org"
          (concat "[[id:renamed][Renamed]]\n\n[[id:plain][Plain]]\n\n"
                  "[[id:local][Local]]\n\n"
                  "* Here\n:PROPERTIES:\n:ID: local\n:END:\n"))
         (orglyth-tests--write
          root "src/posts/first.org"
          "#+export_file_name: custom name#1\n\n* Section\n:PROPERTIES:\n:ID: renamed\n:END:\n")
         (orglyth-tests--write
          root "src/posts/second.org"
          "* Section\n:PROPERTIES:\n:ID: plain\n:END:\n")
         (puthash "renamed" (concat source "posts/first.org") org-id-locations)
         (puthash "plain" (concat source "posts/second.org") org-id-locations)
         (puthash "local" (concat source "index.org") org-id-locations)
         (orglyth-html-publish root "public")
         (let ((index (orglyth-tests--read root "public/index.html")))
           (list
            (and (string-match-p
                  "href=\"posts/custom%20name%231.html#\\(?:ID-\\)?renamed\">Renamed" index)
                 t)
            (and (string-match-p
                  "href=\"posts/second.html#\\(?:ID-\\)?plain\">Plain" index)
                 t)
            (and (string-match-p "href=\"#[^\"]+\">Local" index) t)
            (file-exists-p
             (expand-file-name "public/posts/custom name#1.html" root))))))
     '(t t t t))))

(cort-deftest orglyth-tests-renamed-link-with-compound-extension
  '((:equal
     (orglyth-tests--with-site
       (let ((org-html-extension "preview.html"))
         (orglyth-tests--write
          root "src/index.org"
          "[[file:posts/note.preview.org::*Section][Read]]\n")
         (orglyth-tests--write
          root "src/posts/note.preview.org"
          "#+export_file_name: note\n\n* Section\n:PROPERTIES:\n:CUSTOM_ID: details\n:END:\n")
         (orglyth-html-publish root "public")
         (list
          (and (string-match-p "href=\"posts/note.preview.html#details\">Read"
                               (orglyth-tests--read root "public/index.preview.html"))
               t)
          (and (string-match-p "id=\"details\""
                               (orglyth-tests--read root "public/posts/note.preview.html"))
               t))))
     '(t t))))

(cort-deftest orglyth-tests-org-files-are-not-assets
  '((:equal
     (orglyth-tests--with-site
       (let ((orglyth-html-asset-extensions '("ORG" "css")))
         (orglyth-tests--write root "src/index.org" "A published page")
         (orglyth-tests--write root "src/style.css" "/* stylesheet */")
         (orglyth-html-publish root "public")
         (list (directory-files (expand-file-name "public" root) nil "^[^.]")
               (orglyth-tests--read root "public/style.css"))))
     '(("index.html" "style.css") "/* stylesheet */"))))

(cort-deftest orglyth-tests-check-without-installing
  '((:equal
     (orglyth-tests--with-site
       (let ((temporary-file-directory (file-name-as-directory root))
             (notifications nil))
         (let ((org-publish-after-publishing-hook
                (list (lambda (_source output) (push output notifications)))))
           (orglyth-tests--write root "src/z.org" "Fresh content")
           (orglyth-tests--write root "src/assets/style.css" "/* site */")
           (orglyth-tests--write root "src/posts/old.org" "#+export_file_name: new\n")
           (orglyth-tests--write root "public/z.html" "Live content")
           (let ((missing (orglyth-html-check root "missing"))
                 (missing-written (file-exists-p (expand-file-name "missing" root)))
                 (existing (orglyth-html-check root "public")))
             (orglyth-tests--write root "src/z.org" "#+include: \"missing.inc\"\n")
             (let ((failure (condition-case err
                                (orglyth-html-check root "public")
                              (error (error-message-string err)))))
               (list missing missing-written existing
                     (and failure (string-match-p "missing.inc" failure) t)
                     (orglyth-tests--read root "public/z.html")
                     (file-exists-p (expand-file-name "public/assets" root))
                     notifications
                     (directory-files root nil "^orglyth-publish-")))))))
     '(("assets/style.css" "posts/new.html" "z.html") nil
       ("assets/style.css" "posts/new.html" "z.html") t "Live content" nil nil nil))))

(cort-deftest orglyth-tests-check-validates-destinations
  '((:equal
     (orglyth-tests--with-site
       (orglyth-tests--write root "src/index.org" "Updated content")
       (orglyth-tests--write root "public/index.html/keep" "Existing content")
       (let ((error (condition-case err
                        (orglyth-html-check root "public")
                      (user-error (error-message-string err)))))
         (list (and error (string-match-p "output path is a directory" error) t)
               (orglyth-tests--read root "public/index.html/keep"))))
     '(t "Existing content"))))

(cort-deftest orglyth-tests-exclude-source-paths
  '((:equal
     (orglyth-tests--with-site
       (let ((orglyth-html-exclude-regexp "\\(?:^drafts/\\|/notes\\.org$\\)"))
         (orglyth-tests--write root "src/index.org" "Home")
         (orglyth-tests--write root "src/drafts/private.org" "#+include: \"missing.inc\"\n")
         (orglyth-tests--write root "src/drafts/figure.png" "draft asset")
         (orglyth-tests--write root "src/posts/notes.org" "Internal notes")
         (orglyth-tests--write root "src/posts/example.org" "Public article")
         (orglyth-tests--write root "src/posts/figure.png" "public asset")
         (let ((paths (orglyth-html-check root "public")))
           (orglyth-html-publish root "public")
           (list paths
                 (file-exists-p (expand-file-name "public/drafts" root))
                 (file-exists-p (expand-file-name "public/posts/notes.html" root))
                 (orglyth-tests--read root "public/posts/figure.png")
                 (and (string-match-p "Public article"
                                      (orglyth-tests--read root "public/posts/example.html"))
                      t)))))
     '(("index.html" "posts/example.html" "posts/figure.png") nil nil
       "public asset" t))))

(cort-deftest orglyth-tests-reject-output-symlinks
  '((:equal
     (orglyth-tests--with-site
       (orglyth-tests--write root "src/index.org" "#+title: First page\n")
       (orglyth-tests--write root "src/posts/second.org" "#+title: Second page\n")
       (orglyth-tests--write root "public/unchanged.html" "<p>Published</p>\n")
       (make-symbolic-link (expand-file-name "src/posts/second.org" root)
                           (expand-file-name "public/index.html" root))
       (let ((leaf (condition-case err
                       (orglyth-html-publish root "public")
                     (user-error (error-message-string err)))))
         (delete-file (expand-file-name "public/index.html" root))
         (make-symbolic-link (expand-file-name "src/posts" root)
                             (expand-file-name "public/posts" root))
         (let ((directory (condition-case err
                              (orglyth-html-publish root "public")
                            (user-error (error-message-string err)))))
           (list
            (and (string-match-p "symbolic link: .*/public/index.html" leaf) t)
            (and (string-match-p "symbolic link: .*/public/posts" directory) t)
            (orglyth-tests--read root "src/posts/second.org")
            (orglyth-tests--read root "public/unchanged.html")
            (file-exists-p (expand-file-name "src/posts/second.html" root))
            (file-exists-p (expand-file-name "public/index.html" root))))))
     '(t t "#+title: Second page\n" "<p>Published</p>\n" nil nil))))

(cort-deftest orglyth-tests-reject-output-collisions
  '((:equal
     (orglyth-tests--with-site
       (let ((orglyth-html-asset-extensions '("html" "css")))
         (orglyth-tests--write root "src/index.org" "#+title: Generated article\n")
         (orglyth-tests--write root "src/index.html" "<p>Conflicting asset</p>\n")
         (orglyth-tests--write root "src/site.css" "body { color: black; }")
         (orglyth-tests--write root "public/index.html" "<p>Existing site</p>\n")
         (let ((asset (condition-case err
                          (orglyth-html-publish root "public")
                        (user-error (error-message-string err)))))
           (delete-file (expand-file-name "src/index.html" root))
           (orglyth-tests--write root "src/other.org" "#+export_file_name: index\n")
           (let ((page (condition-case err
                           (orglyth-html-publish root "public")
                         (user-error (error-message-string err))))
                 (existing (orglyth-tests--read root "public/index.html"))
                 (copy (file-exists-p (expand-file-name "public/site.css" root))))
             (delete-file (expand-file-name "src/other.org" root))
             (orglyth-tests--write root "src/extra.html" "<p>Unique asset</p>\n")
             (orglyth-html-publish root "public")
             (list
              (and (string-match-p "collision at index.html" asset) t)
              (and (string-match-p "collision at index.html" page) t)
              existing copy
              (orglyth-tests--read root "public/extra.html"))))))
     '(t t "<p>Existing site</p>\n" nil "<p>Unique asset</p>\n"))))

(cort-deftest orglyth-tests-latex-export
  '((:equal
     (let ((orglyth-latex-enable-option t)
           (org-latex-classes org-latex-classes)
           (org-latex-default-class org-latex-default-class)
           (org-latex-hyperref-template org-latex-hyperref-template)
           (org-latex-pdf-process org-latex-pdf-process)
           (org-latex-logfiles-extensions org-latex-logfiles-extensions)
           (org-latex-packages-alist nil)
           (org-latex-listings org-latex-listings)
           (org-latex-listings-options org-latex-listings-options)
           (org-latex-listings-langs org-latex-listings-langs))
       (orglyth-latex-init)
       (with-temp-buffer
         (org-mode)
         (insert "* A heading")
         (let ((latex (org-export-as 'latex))
               (graphicx (regexp-quote "\\usepackage{graphicx}")))
           (list
            (and (string-match-p (regexp-quote "\\documentclass[uplatex, dvipdfmx]{jsarticle}")
                                 latex)
                 t)
            (and (string-match graphicx latex)
                 (not (string-match graphicx latex (match-end 0))))))))
     '(t t))))

(cort-deftest orglyth-tests-latex-listings-backend
  '((:equal
     (let ((orglyth-latex-enable-option t)
           (org-latex-classes org-latex-classes)
           (org-latex-default-class org-latex-default-class)
           (org-latex-hyperref-template org-latex-hyperref-template)
           (org-latex-pdf-process org-latex-pdf-process)
           (org-latex-logfiles-extensions org-latex-logfiles-extensions)
           (org-latex-packages-alist nil)
           (org-latex-listings-options org-latex-listings-options)
           (org-latex-listings-langs org-latex-listings-langs)
           (backend (if (boundp 'org-latex-src-block-backend)
                        'org-latex-src-block-backend
                      'org-latex-listings)))
       (cl-progv (list backend) '(nil)
         (cl-letf (((symbol-function 'executable-find)
                    (lambda (_command) "/test/kpsewhich"))
                   ((symbol-function 'shell-command-to-string)
                    (lambda (command)
                      (if (equal command "kpsewhich jlisting.sty")
                          "/test/jlisting.sty\n"
                        ""))))
           (orglyth-latex-init)
           (list (symbol-value backend)
                 (and (member '("" "jlisting") org-latex-packages-alist) t)))))
     '(listings t))))

;; Local Variables:
;; no-byte-compile: t
;; End:

;;; orglyth-tests.el ends here
