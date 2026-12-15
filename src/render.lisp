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

;; TODO: Un-hard-code the navbar's items.

(defun render-navbar ()
  "Build an HTML representation of the site's navigation bar.
This bar is automatically placed at the top of all pages."
  (sp:with-html-string
    (:header :class "navbar-container"
             (:nav :class "navbar" :aria-label "Main"
                   (:ul :class "navbar-list"
                        (:li :class "navbar-item"
                             (:a :href "/" "Home"))
                        (:li :class "navbar-item"
                             (:a :href "/blog" "Blog"))
                        (:li :class "navbar-item"
                             (:a :href "/about" "About"))
                        (:li :class "navbar-item"
                             (:a :href "/sitemap" "Sitemap"))
                        (:li :class "navbar-item"
                             (:a :href "/links" "Links")))))))

(defun render-page (title page &key stylesheet icon)
  "Given a PAGE and its TITLE, build a full HTML document to send to clients.
PAGE should itself be an HTML string, typically one returned by `read-page'.

There are several optional parameters to change the rendered page:

  STYLESHEET - URL of the CSS file to use for styling the page
    Default: /assets/style.css

  ICON - URL of the icon to display
    Default: /assets/favicon.ico"
  (sp:with-html-string
    (:doctype)
    (:html :lang "en"
           (:head
            (:meta :charset "utf-8")
            (:meta :name "viewport" :content "width=device-width, initial-scale=1")
            (:title title)
            (:link :rel "stylesheet" :href (or stylesheet "/assets/style.css"))
            (:link :rel "icon" :type "image/x-icon" :href (or icon "/assets/favicon.ico")))
           (:raw (render-navbar))
           (:body
            (:main
             (:div.content (:raw page)))))))

(defun render-blog-post (post)
  "Given POST, build a full HTML document to send to clients.
This function defers to `render-page' for non-body elements."
  (render-page (str:concat (post-title post) " - Arc: Blog")
               (sp:with-html-string
                 (:h1 (post-title post))
                 (:div :class "horizontal-box"
                       (:div :class "post-time" (:raw (post-time-string post)))
                       (:raw (post-tag-string post)))
                 (:hr)
                 (:div.blog-post (:raw (post-content post))))))

(defun render-blog-post-card (post)
  "Given POST, render its corresponding card as an HTML string."
  (sp:with-html-string
    (:article :class "post-card"
              (:header :class "post-card-header"
                       (:h2 :class "post-card-title" (:raw (post-title-button post)))
                       (:time :class "post-time"
                              (post-time-string post)))
              (:p :class "post-card-desc"
                  (post-description post))
              (:raw (post-tag-string post)))))
