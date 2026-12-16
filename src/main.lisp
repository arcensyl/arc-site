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

(defvar *web-address* nil
  "The address that the web server will bind to.
If this is nil, the server will listen on all addresses.")

(defvar *web-port* 1832
  "The port used by the web server.")

(defvar *slynk-port* 1833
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

(defvar *server-guard* nil
  "Boolean that indicates if we are waiting on the server.
This is only used within `wait-for-server'.")

(defvar *server-init-guard* nil
  "Boolean that indicates if the server has been initialized.")

(defun init-server ()
  "Initialize the server before it starts.
This is a no-op if called more than once."
  (unless *server-init-guard*
    (setf *server-init-guard* t)

    (index-blog-posts)
    
    (pushnew
     (ht:create-folder-dispatcher-and-handler "/assets/"
                                              (find-site-path "assets/"))
     ht:*dispatch-table*)))

(defun start-server ()
  "Initialize and start the web and Slynk servers.
The web server will listen on `*web-port*', and the Slynk server on `*slynk-port*'.

This returns T if both servers start without any issues."
  (init-server)
  
  (if *server*
      (error "Server is already running")
      (let ((acceptor (make-instance 'ht:easy-acceptor
                                     :address *web-address*
                                     :port *web-port*
                                     :document-root *site-root*)))
        (ht:start acceptor)

        (handler-case
            (slynk:create-server :interface "127.0.0.1"
                                 :port *slynk-port*
                                 :dont-close t)
          (error (err)
            (ignore-errors (ht:stop acceptor))
            (error err)))
        
        (setf *server* acceptor)))
  t)

(defun stop-server ()
  "Stop the web and Slynk servers.

This returns T if the server stops without any issues.
If the server is already stopped, nil is returned instead."
  (if *server*
      (progn
        (unwind-protect
             (ht:stop *server*)
          (setf *server* nil)
          (setf *server-guard* nil)
          (slynk:stop-server *slynk-port*))
        t)
      (warn "Server is already stopped")))

(defun handle-shutdown (sig siginfo context)
  "Handles shutdown signals while waiting on the server.
Do not call this function directly."
  (declare (ignore sig siginfo context))
  (setf *server-guard* nil))

(defun wait-for-server ()
  "Block the current thread while the server is running.

This also installs handlers for SIGINT and SIGTERM interrupts.
If those signals are received, the server will be automatically stopped.

This function should only be used in non-interactive environments."
  (unless *server*
    (error "Server is not running"))

  (setf *server-guard* t)
  (sb-sys:enable-interrupt sb-posix:sigint #'handle-shutdown)
  (sb-sys:enable-interrupt sb-posix:sigterm #'handle-shutdown)

  (unwind-protect
       (loop while *server-guard*
             do (sleep 0.5))
    (when *server*
      (ignore-errors (stop-server)))))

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

