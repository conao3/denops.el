;;; denops-subr.el --- Denops client                      -*- lexical-binding: t; -*-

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

(require 'denops-var)

(defun denops--logging (msg)
  "Append MSG to the Denops log."
  (when (buffer-live-p denops--buffer)
    (with-current-buffer denops--buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert (current-time-string) " " msg "\n"))))))

(defun denops--gather-plugins ()
  "Find plugins in `denops-load-path', in search path order."
  (let (plugins)
    (dolist (dir denops-load-path)
      (when (file-directory-p dir)
        (dolist (name (directory-files dir nil "\\`[-_0-9A-Za-z]+\\'"))
          (let ((script (expand-file-name (concat name "/main.ts") dir)))
            (when (and (file-regular-p script) (not (assoc name plugins)))
              (push (cons name (file-truename script)) plugins))))))
    (nreverse plugins)))

(provide 'denops-subr)
;;; denops-subr.el ends here
