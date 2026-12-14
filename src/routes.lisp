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

(ht:define-easy-handler (serve-robot-rules :uri "/robots.txt") ()
  (setf (ht:content-type*) "text/plain")
  "User-Agent: *
Disallow: /assets/")

(ht:define-easy-handler (serve-root :uri "/") ()
  (setf (ht:content-type*) "text/html")
  (render-page "Arcensite" (read-page "root")))

(ht:define-easy-handler (serve-blog :uri "/blog") (tag)
  (setf (ht:content-type*) "text/html")
  (let* ((posts (blog-post-list tag))
         (count (length posts)))
    (render-page "Arc: Blog"
                 (sp:with-html-string
                   (:h1 "Blog")
                   (:hr)
                   (:span :class "post-card-list-info"
                          (str:concat (format nil "Showing ~d post~:p" count)
                                      (if tag (format nil " with the tag \"~a\"" tag) "")))
                   (:ul :class "post-card-list"
                        (loop for post in posts
                              do (:li (:raw (render-blog-post-card post)))))))))

(ht:define-easy-handler (serve-about :uri "/about") ()
  (setf (ht:content-type*) "text/html")
  (render-page "Arc: About" (read-page "about")))

(ht:define-easy-handler (serve-sitemap :uri "/sitemap") ()
  (setf (ht:content-type*) "text/html")
  (render-page "Arc: Sitemap" (read-page "sitemap")))

(ht:define-easy-handler (serve-links :uri "/links") ()
  (setf (ht:content-type*) "text/html")
  (render-page "Arc: Links" (read-page "links")))
