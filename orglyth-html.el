;;; orglyth-html.el --- Publish Org sites to HTML -*- lexical-binding: t; -*-

;; Copyright (C) 2017 Conao

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Keywords: hypermedia
;; URL: https://github.com/conao3/orglyth.el

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Put the site's Org files and assets under src/.  Run
;; M-x orglyth-html-publish and choose the site root and output directory.

;;; Code:

(require 'orglyth)
(require 'ox-html)
(require 'ox-publish)

(defgroup orglyth-html nil
  "Publish Orglyth sites to HTML."
  :group 'orglyth)

(defcustom orglyth-html-init-sexp-string
  "(require 'ox-html)\n(setq org-html-with-latex 'mathjax)\n"
  "Lisp source for a standalone Org HTML export configuration.
Orglyth leaves evaluation of this string to the caller."
  :group 'orglyth-html
  :type 'string)

(defcustom orglyth-html-source-dir-name "src"
  "Name of the directory containing the site's source files.
A relative name is resolved from the site root."
  :group 'orglyth-html
  :type 'string)

(defcustom orglyth-html-asset-extensions
  '("css" "js" "avif" "gif" "ico" "jpeg" "jpg" "png" "svg" "webp"
    "woff" "woff2" "pdf")
  "File extensions to copy alongside published pages.
Specify extensions without a leading period.  Nil copies no assets."
  :group 'orglyth-html
  :type '(repeat string))

;;;###autoload
(defun orglyth-html-publish (root output)
  "Publish the site at ROOT to the directory OUTPUT.
Export Org files under `orglyth-html-source-dir-name' and copy
files matching `orglyth-html-asset-extensions'.  Preserve their
relative paths.  Resolve a relative OUTPUT from ROOT.

Return the absolute output directory after a successful build."
  (interactive
   (let ((root (read-directory-name "Site root: " nil nil t)))
     (list root (read-directory-name "Publish to: " root
                                     (expand-file-name "public/" root)))))
  (let* ((source (file-name-as-directory
                  (file-truename
                   (expand-file-name orglyth-html-source-dir-name root))))
         (output (file-name-as-directory
                  (file-truename (expand-file-name output root)))))
    (unless (file-directory-p source)
      (user-error "Orglyth source directory does not exist: %s" source))
    (when (or (string-equal source output)
              (file-in-directory-p output source)
              (file-in-directory-p source output))
      (user-error "Orglyth source and output directories must not overlap"))
    (when (and (file-exists-p (directory-file-name output))
               (not (file-directory-p output)))
      (user-error "Orglyth output path is not a directory: %s" output))
    (let* ((properties (list :base-directory source
                             :publishing-directory output
                             :recursive t))
           (asset-extensions
            (remove "org" orglyth-html-asset-extensions))
           (org-publish-project-alist
            `(("orglyth-pages" ,@properties
               :base-extension "org"
               :publishing-function org-html-publish-to-html)
              ,@(when asset-extensions
                  `(("orglyth-assets" ,@properties
                     :base-extension ,(mapconcat #'regexp-quote
                                                 asset-extensions "\\|")
                     :publishing-function org-publish-attachment)))))
           (org-publish-cache nil)
           (org-publish-timestamp-directory
            (file-name-as-directory (make-temp-file "orglyth-publish-" t))))
      (unwind-protect
          (progn
            (make-directory output t)
            (dolist (project org-publish-project-alist)
              (org-publish project t)))
        (delete-directory org-publish-timestamp-directory t)))
    (message "Orglyth published to %s" (abbreviate-file-name output))
    output))

(provide 'orglyth-html)
;;; orglyth-html.el ends here
