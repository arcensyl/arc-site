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

(defparameter *web-port* 1832
  "The port used by the web server.")

;; TODO: Set up Slynk.

(defparameter *slynk-port* 1833
  "The port used by the Slynk server.")

(defvar *site-root*
  (asdf:system-source-directory :arc-site)
  "The directory containing this website's files.")

(defvar *site-url* "http://127.0.0.1:1832"
  "The URL of this website, without a trailing slash.
This should be the public URL that is exposed to the internet.")

(defvar *server* nil
  "The web server itself.
Technically, this is just a Hunchentoot acceptor.")

(defun start-server ()
  "Initialize and start the web server.
The server will accept connections through `*web-port*'.

This returns T if the server starts without any issues."
  (if *server*
      (error "Web server is already running")
      (progn
        (setf *server* (make-instance 'ht:easy-acceptor :port *web-port*))
        (ht:start *server*)))
  t)

(defun stop-server ()
  "Stop the web server.

This returns T if the server stops without any issues."
  (if *server*
      (progn
        (ht:stop *server*)
        (setf *server* nil))
      (error "Web server is already stopped"))
  t)

(defun find-site-path (path)
  "Given a relative PATH, return the absolute path under `*site-root*'.
Leading slashes are automatically trimmed, so PATH will always be relative."
  (merge-pathnames (str:trim-left path :char-bag '(#\/)) *site-root*))

(defun find-site-link (path)
  "Given a relative PATH, return the complete URL for that resource.
Unlike with traditional file system paths, PATH is expected to start with a slash."
  (str:concat *site-url*
              (if (str:starts-with-p "/" path) "" "/")
              path))

(pushnew
 (ht:create-folder-dispatcher-and-handler "/assets/"
                                          (find-site-path "assets/"))
 ht:*dispatch-table*)
