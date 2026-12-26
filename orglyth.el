;;; orglyth.el --- Publish static sites from Org -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (org "9.3"))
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

;; Use M-x orglyth-html-publish to export a site's Org files to HTML.
;; The command uses Org's publishing and HTML export facilities.

;;; Code:

(require 'org)

(defgroup orglyth nil
  "Publish sites and configure exports from Org."
  :group 'org)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  functions
;;

(defmacro orglyth-add-list-to-list (dest-lst source-lst &optional append)
  "Add the items in SOURCE-LST to the list variable DEST-LST.
Add new items at the front, or at the end when APPEND is non-nil.
Keep the order of the added items and return the symbol DEST-LST."
  (declare (indent 1))
  (let ((append-value (make-symbol "append")))
    `(let ((,append-value ,append))
       (mapc (lambda (x)
               (add-to-list ,dest-lst x ,append-value))
             (if ,append-value ,source-lst (reverse ,source-lst)))
       ,dest-lst)))

;; Retain the old no-op for callers that reference it.
(defalias (intern "orglyth-:export-include") #'ignore)

(provide 'orglyth)
;;; orglyth.el ends here
