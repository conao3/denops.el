;;; denops.el --- Run Denops plugins  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/denops.el

;; This program is free software: you can redistribute it and/or modify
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

;; Connect with `denops-start-server' and call plugins with `denops-request'.


;;; Code:

(require 'subr-x)
(require 'denops-rpc)

(defgroup denops nil
  "Run Denops plugins in Emacs."
  :group 'convenience
  :link '(url-link :tag "GitHub" "https://github.com/conao3/denops.el"))

(defun denops--disconnect ()
  "Release the Denops connection and its managed server."
  (let* ((connection denops--process)
         (buffer (and connection (process-buffer connection)))
         (server denops--server-process)
         (inhibit-quit t))
    ;; Reset ownership first so the sentinels cannot reenter cleanup.
    (setq denops--process nil
          denops--server-process nil
          denops--current-buffer nil)
    (unwind-protect
        (progn
          (when (process-live-p connection)
            (delete-process connection))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))
      (when (process-live-p server)
        (unwind-protect
            (progn
              (ignore-errors (interrupt-process server))
              (let ((deadline (+ (float-time) 0.5)))
                (while (and (process-live-p server) (< (float-time) deadline))
                  (accept-process-output server 0.05))))
          (when (process-live-p server)
            (delete-process server)))))))

(defun denops--sentinel (process event)
  "Handle PROCESS shutdown reported by EVENT."
  (when (and (not (process-live-p process))
             (memq process (list denops--process denops--server-process)))
    (let* ((detail (format "%s: %s" (process-name process) (string-trim-right event)))
           (reason (or (process-get process 'denops-error) detail)))
      (process-put process 'denops-error reason)
      (when (and (eq process denops--server-process)
                 denops--process
                 (not (process-get denops--process 'denops-error)))
        (process-put denops--process 'denops-error reason))
      (unwind-protect
          (denops--logging detail)
        (denops--disconnect)))))

(defun denops--server-filter (process chunk)
  "Read the managed server identity from PROCESS output CHUNK."
  (save-match-data
    (let ((output (concat (process-get process 'denops-output) chunk))
          (start 0))
      (while (string-match "\n" output start)
        (let ((line (substring output start (match-beginning 0))))
          (setq start (match-end 0))
          (if (string-match "\\`127\\.0\\.0\\.1:\\([0-9]+\\)\r?\\'" line)
              (process-put process 'denops-port (string-to-number (match-string 1 line)))
            (denops--logging line))))
      (process-put process 'denops-output (substring output start)))))

(defun denops--start-local-server ()
  "Start the configured Deno server and return its listening port."
  (let* ((default-directory (file-name-as-directory
                             (expand-file-name denops-server-directory)))
         (script (expand-file-name "denops/@denops-private/cli.ts")))
    (unless (file-readable-p script)
      (error "Cannot read Denops server entry point: %s" script))
    (let (server)
      (let ((inhibit-quit t))
        (setq server
              (make-process
               :name "denops-server"
               :command (list denops-deno-program "run" "-A" script
                              "--hostname" "127.0.0.1" "--port"
                              (number-to-string denops-server-port) "--quiet" "--identity")
               :connection-type 'pipe :coding 'utf-8-unix :noquery t
               :filter #'denops--server-filter :sentinel #'denops--sentinel)
              denops--server-process server))
      (denops-rpc--wait server (lambda () (process-get server 'denops-port))
                       "server startup")
      (unless (process-live-p server)
        (error "Denops server startup: %s"
               (or (process-get server 'denops-error) "process closed")))
      (process-get server 'denops-port))))

(defun denops--connect (host port)
  "Open the Denops TCP connection to HOST and PORT."
  (let ((buffer (generate-new-buffer " *denops frames*"))
        process success)
    (unwind-protect
        (progn
          (when (eq denops-server-protocol 'msgpack)
            (with-current-buffer buffer (set-buffer-multibyte nil)))
          (setq process
                (make-network-process
                 :name "denops" :buffer buffer :host host :service port :nowait t
                 :coding (if (eq denops-server-protocol 'msgpack) 'binary 'utf-8-unix)
                 :noquery t :filter #'denops-rpc--filter :sentinel #'denops--sentinel))
          (process-put process 'denops-protocol denops-server-protocol)
          (process-put process 'denops-id 0)
          (process-put process 'denops-pending (make-hash-table :test 'eql))
          (setq success t)
          process)
      (unless success
        (when (process-live-p process) (delete-process process))
        (kill-buffer buffer)))))

;;;###autoload
(defun denops-start-server ()
  "Connect to Denops, start a configured local server, and load plugins."
  (interactive)
  (when denops--starting
    (user-error "Denops startup is already running"))
  (unless (process-live-p denops--process)
    (let ((denops--starting t)
          (local (eq denops-server-host 'local))
          success)
      (setq denops--buffer (get-buffer-create "*denops*")
            denops--current-buffer (current-buffer))
      (unwind-protect
          (let* ((host (if local "127.0.0.1" denops-server-host))
                 (managed (and local denops-server-directory))
                 (port denops-server-port)
                 process)
            (denops-rpc--check-protocol denops-server-protocol)
            (unless (and (integerp port) (<= (if managed 0 1) port 65535))
              (user-error "Invalid Denops port: %S%s" port
                          (if managed "" " (external servers require a nonzero port)")))
            (when managed (setq port (denops--start-local-server)))
            (let ((inhibit-quit t))
              (setq process (denops--connect host port)
                    denops--process process))
            (denops-rpc--wait process (lambda () (eq (process-status process) 'open))
                             "TCP connection")
            (denops-rpc--notify process nil nil)
            (denops-rpc--wait process
                             (lambda () (process-get process 'denops-ready))
                             "handshake")
            (dolist (plugin (denops--gather-plugins))
              (denops-rpc--request process "load" (vector (car plugin) (cdr plugin))
                                   (format "load %s" (car plugin))))
            (unless (process-live-p process)
              (error "Denops startup: %s"
                     (or (process-get process 'denops-error) "connection closed")))
            (denops--logging (format "Connected to %s:%s (%s)" host port denops-server-protocol))
            (setq success t))
        (unless success (denops--disconnect)))))
  denops--buffer)

;;;###autoload
(defun denops-stop-server ()
  "Disconnect from Denops and stop any server started by Emacs."
  (interactive)
  (denops--disconnect)
  (denops--logging "Disconnected"))

(defun denops-connected-p ()
  "Return non-nil if the Denops connection is ready for plugin requests."
  (and (not denops--starting)
       denops--process
       (eq (process-status denops--process) 'open)
       (process-get denops--process 'denops-ready)
       t))

(defun denops-request (plugin method &rest args)
  "Call METHOD in PLUGIN with ARGS and return its result.
Start a connection first with `denops-start-server'.
If you quit or the call times out, Emacs stops waiting, but the plugin
may still finish the operation."
  (unless (denops-connected-p)
    (user-error "Denops is disconnected or still starting"))
  (denops-rpc--request denops--process "dispatch" (vector plugin method (vconcat args))
                       (format "%s/%s" plugin method)))

(defun denops--send-notify (type command args)
  "Send an invoke notification for COMMAND with ARGS.
TYPE must be \"invoke\"."
  (unless (equal type "invoke")
    (error "Unsupported Denops notification type: %s" type))
  (unless (denops-connected-p)
    (user-error "Denops is disconnected or still starting"))
  (denops-rpc--notify denops--process command (vconcat args)))

(provide 'denops)

;;; denops.el ends here
