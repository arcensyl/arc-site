;;; Copyright © 2026 Arcensyl <dev@arcensyl.me>
;;;
;;; This program is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by the Free
;;; Software Foundation; either version 3 of the License, or (at your option)
;;; any later version.
;;;
;;; This program is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;;; for more details.
;;;
;;; You should have received a copy of the GNU General Public License along
;;; with this program.  If not, see <http://www.gnu.org/licenses/>.

(in-package #:arc-site)

(defun read-expr (expr &key package)
  "Read the string EXPR as a Lisp expression and return the result.
Unlike `read-from-string', this function does not allow arbitrary code execution.

If PACKAGE is non-nil, EXPR will be read within it instead of the current package."
  (let ((*read-eval* nil)
        (*package* (or package *package*)))
    (nth-value 0 (read-from-string expr))))

(defun format-timestring-for-rss (destination timestamp)
  "Format TIMESTAMP into a string suitable for use in an RSS feed.
The resulting string will be written to DESTINATION.
If DESTINATION is nil, the string is returned instead."
  (local-time:format-timestring destination
                                timestamp
                                :format '(:short-weekday ", "
                                          :day " " :short-month " " :year " "
                                          (:hour 2) ":" (:min 2) ":" (:sec 2) " GMT")
                                :timezone local-time:+utc-zone+))

(defun read-page (name)
  "Given the NAME of a page, return the content of its corresponding HTML file.
The strings returned by this function should not be given to clients.
Instead, they should be processed through `render-page' first."
  (uiop:read-file-string
   (merge-pathnames (sera:concat name ".html") (find-site-path "pages/"))))

(defun read-doc-with-data (path)
  "Read an HTML document that contains a data s-expression.
This document is read from the file at PATH.

This returns both the document's content and the extracted data.

In the document, data and content is split with \"<!-- CONTENT_START -->\"."
  (let* ((doc (uiop:read-file-string path))
         (parts (str:split "<!-- CONTENT_START -->" doc)))
    (if (>= (length parts) 2)
        (values (str:trim-left (second parts))
                (read-expr (first parts)))
        (error "Document is missing data or content section"))))

(defmacro with-doc-and-data (schema path &body body)
  "Run BODY after reading a HTML document with a data s-expression.
The document is read from the file at PATH.

SCHEMA describes the format of the data s-expression.
The first element is a symbol representing the type of data in the s-expression.
The other elements are variables that should be bound to parts of this data.

For example, the schema '(person name)' matches the data '(person \"Alice\")'.

Inside BODY, the variable 'doc' will also be bound.
This variable refers to the document itself, but without the data s-expression."
  (let ((data-sym (gensym)))
    `(multiple-value-bind (doc ,data-sym) (read-doc-with-data ,path)
       (declare (ignorable doc))

       (unless (and (listp ,data-sym)
                    (= (length ,data-sym) ,(length schema))
                    (eq (car ,data-sym) ',(car schema)))
         (error "Document's data does not follow the schema: ~a" ',schema))
       
       (let ,(loop for var in (cdr schema)
                   for idx from 1
                   collect `(,var (nth ,idx ,data-sym)))
         ,@body))))
