;;; denops-var.el --- Denops client                      -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Keywords: convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This is a client library for Denops.

;;; Code:

(defcustom denops-server-host 'local
  "Denops server host.
Use `local' to connect to loopback or start a configured local server."
  :type '(choice (const :tag "Local" local)
                 (string :tag "Host"))
  :group 'denops)

(defcustom denops-server-port 50635
  "Denops TCP port.
Use zero to let a managed server choose a free port."
  :type 'integer
  :group 'denops)

(defcustom denops-server-directory nil
  "Directory of the denops.vim checkout for a managed server.
When nil, connect to an existing TCP server.  This option only
applies when `denops-server-host' is `local'."
  :type '(choice (const :tag "External server" nil) directory)
  :group 'denops)

(defcustom denops-deno-program "deno"
  "Deno executable used to start a managed server."
  :type 'string
  :group 'denops)

(defcustom denops-server-protocol 'json
  "Denops TCP transport.
Use `json' for Vim's JSON channel or `msgpack' for MessagePack RPC.
The latter requires the optional msgpack package."
  :type '(choice (const json) (const msgpack))
  :group 'denops)

(defcustom denops-timeout 30
  "Maximum number of seconds per startup stage or RPC reply."
  :type 'number
  :group 'denops)

(defcustom denops-load-path (list (locate-user-emacs-file "denops"))
  "Directories containing plugins as NAME/main.ts."
  :type '(repeat directory)
  :group 'denops)

(defvar denops--buffer nil)
(defvar denops--process nil)
(defvar denops--server-process nil)
(defvar denops--starting nil)
(defvar denops--current-buffer nil)

(provide 'denops-var)
;;; denops-var.el ends here
