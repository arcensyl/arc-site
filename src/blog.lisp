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

(defclass blog-post ()
  ((slug
    :initarg :slug
    :accessor post-slug
    :type string
    :documentation "The internal identifier for this blog post.
This should be a unique string.")
   (title
    :initarg :title
    :accessor post-title
    :type string
    :documentation "The human-readable title of this blog post.")
   (time
    :initarg :time
    :accessor post-time
    :type local-time:timestamp
    :documentation "This blog post's creation date, which is used for sorting.")
   (content
    :initarg :content
    :accessor post-content
    :type string
    :documentation "The actual content, an HTML string, of this blog post.")
   (description
    :initarg :description
    :initform "[no description]"
    :accessor post-description
    :type string
    :documentation "A description or summary of this blog post.")
   (tags
    :initarg :tags
    :initform '()
    :accessor post-tags
    :type (list-of string)
    :documentation "Tags that apply to this blog post."))
  (:documentation "Represents a simple blog post."))

(defun post-time-string (post)
  "Return a human-readable string representing POST's creation date."
  (local-time:format-timestring nil
                                (post-time post)
                                :format '((:year 4) "-" (:month 2) "-" (:day 2) " @ "
                                          :hour ":" (:min 2) " " :timezone)
                                :timezone local-time:+utc-zone+))

(defun post-tag-string (post)
  "Return an HTML string listing all of POST's tags.
Each tag will become a button, allowing users to easily filter for it."
  (sp:with-html-string
    (:ul :class "post-tags"
         (loop for tag in (post-tags post)
               do (:li (:a :href (str:concat "/blog?tag=" tag)
                           (str:concat "#" tag)))))))

(defun post-title-button (post)
  "Return an HTML string containing POST's title as a button."
  (sp:with-html-string
    (:a :href (str:concat "/blog/" (post-slug post)) (post-title post))))

(defun post-link (post)
  "Return a string containing the complete URL for POST."
  (find-site-link (str:concat "/blog/" (post-slug post))))

(defmethod print-object ((obj blog-post) stream)
  (print-unreadable-object (obj stream :type t)
    (format stream "~a" (post-slug obj))))

;; TODO: Consider using a database to store blog posts.

(defvar *blog-post-store* (make-hash-table :test #'equal)
  "A hash table containing all available blog posts.
Do not manipulate this directly; use `index-blog-posts' instead.")

(defun blog-post-list (&optional tag)
  "Return a list of all available blog posts.
If TAG is non-nil, filter the list to only contain posts with it.

The list is automatically sorted newest to oldest."
  (sort
   (loop for post being the hash-value of *blog-post-store*
         when (or (not tag) (member tag (post-tags post) :test #'equal))
           collect post)
   (lambda (a b) (local-time:timestamp> (post-time a)
                                        (post-time b)))))

(defvar *blog-rss-feed* nil
  "A string containing the blog's RSS feed.
This is automatically built as part of `index-blog-posts'.")

(defun write-post-rss-item (post)
  "Given POST, write its corresponding XML representation to the current sink.
This function will fail if called wheh there isn't an XML sink available."
  (cxml:with-element "item"
    (cxml:with-element "title" (cxml:text (post-title post)))
    (cxml:with-element "link" (cxml:text (post-link post)))
    (cxml:with-element "description" (cxml:text (post-description post)))
    (cxml:with-element "pubDate" (cxml:text (format-timestring-for-rss nil (post-time post))))
    (cxml:with-element "guid" (cxml:text (post-link post)))))

(defun build-blog-rss-feed ()
  "Build and return an RSS feed for the blog.

This feed should be cached and reused by the consumer.
Currently, the variable `*blog-rss-feed*' is intended to be used for this purpose."
  (cxml:with-xml-output (cxml:make-string-sink)
    (cxml:with-element "rss"
      (cxml:attribute "version" "2.0")
      (cxml:attribute "xmlns:atom" "http://www.w3.org/2005/Atom")

      (cxml:with-element "channel"
        (cxml:with-element "title" (cxml:text "Arcensyl's Blog"))
        (cxml:with-element "link" (cxml:text "https://arcensyl.me/blog"))
        
        (cxml:with-element "description"
          (cxml:text "Arcensyl's ramblings about life, technology, and other random topics."))
        
        (cxml:with-element "lastBuildDate"
          (cxml:text (format-timestring-for-rss nil (local-time:now))))

        (cxml:with-element "language" (cxml:text "en-us"))

        (cxml:with-element "atom:link"
          (cxml:attribute "href" "https://arcensyl.me/blog/feed.rss")
          (cxml:attribute "rel" "self")
          (cxml:attribute "type" "application/xml"))
        
        (loop for post in (blog-post-list)
              do (write-post-rss-item post))))))

;; TODO: Consider how the following function works in a live, multi-threaded environment.
;; If called after the server starts, will global variables fall out of sync?

(defun index-blog-posts ()
  "Index all blog posts, and then rebuild the cached RSS feed.
Returns the total number of blog posts."
  (clrhash *blog-post-store*)

  (prog1
      (loop for path in (uiop:directory-files (find-site-path "assets/blog/"))
            when (equal (pathname-type path) "html")
              do (with-doc-and-data (blog title raw-time desc tags) path
                   (setf (gethash (pathname-name path) *blog-post-store*)
                         (make-instance 'blog-post
                                        :slug (pathname-name path)
                                        :title title
                                        :time (local-time:unix-to-timestamp raw-time)
                                        :content doc
                                        :description desc
                                        :tags tags)))
              and sum 1 into count
            finally (return count))
    (setf *blog-rss-feed* (build-blog-rss-feed))))

(defun dispatch-blog-post-handlers (req)
  "Dispatch REQ to a handler that returns a requested blog post.
If REQ does not refer to a valid blog post, return nil instead.

This function should be added to `hunchentoot:*dispatch-table*'."
  (let* ((prefix "/blog/")
         (path (ht:script-name req))
         (name (and (str:starts-with-p prefix path)
                    (subseq path (length prefix))))
         (post (and name (gethash name *blog-post-store*))))
    (when post
      (lambda () (render-blog-post post)))))

(pushnew #'dispatch-blog-post-handlers
         ht:*dispatch-table*)

(ht:define-easy-handler (serve-rss-feed :uri "/blog/feed.rss") ()
  (setf (ht:content-type*) "application/xml")
  *blog-rss-feed*)

(ht:define-easy-handler (serve-random-blog-post :uri "/blog/random") ()
  (let* ((pool (blog-post-list))
         (idx (random (length pool)))
         (post (nth idx pool)))
    (ht:redirect (str:concat "/blog/" (post-slug post)))))
