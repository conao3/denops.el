;;; denops-method.el --- Denops client                      -*- lexical-binding: t; -*-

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

(require 'denops-subr)

(defun denops-method--cmd (command)
  "Run the supported Vim COMMAND."
  (cond
   ((equal command "enew")
    (setq denops--current-buffer (generate-new-buffer "*denops output*"))
    (pop-to-buffer denops--current-buffer))
   ((string-match-p
     "\\`doautocmd <nomodeline> User DenopsSystemPlugin[-A-Za-z]*:[-A-Za-z0-9_]+\\'"
     command))
   (t (error "Unsupported Denops command: %s" command)))
  0)

(defun denops-method--setline (number lines)
  "Replace lines from line NUMBER with LINES in the Denops buffer."
  (let ((lines (if (stringp lines) (list lines) (append lines nil))))
    (with-current-buffer denops--current-buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (if (or (< number 1) (> (forward-line (1- number)) 0))
              1
            ;; `newline' can fill or expand abbrevs in the inserted text.
            (when (and lines (eobp) (not (bolp)))
              (insert "\n"))
            (while lines
              (delete-region (point) (line-end-position))
              (insert (pop lines))
              (if (eobp)
                  (when lines (insert "\n"))
                (forward-line 1)))
            0))))))

(defun denops-method--call (process name args)
  "Handle a host call on PROCESS to NAME with ARGS."
  (pcase name
    ("denops#_internal#meta#get"
     (let ((meta (make-hash-table :test 'equal)))
       (puthash "host" (if (eq (process-get process 'denops-protocol) 'json)
                           "vim" "nvim")
                meta)
       (puthash "version" emacs-version meta)
       (puthash "mode" "release" meta)
       (puthash "platform" (pcase system-type
                             ('darwin "mac")
                             ((or 'windows-nt 'ms-dos 'cygwin) "windows")
                             (_ "linux"))
                meta)
       meta))
    ("denops#_internal#event#emit"
     (when (equal (elt args 0) "DenopsSystemReady")
       (process-put process 'denops-ready t))
     0)
    ("execute"
     (if (equal (elt args 0) "doautocmd <nomodeline> User DenopsReady")
         (progn (process-put process 'denops-ready t) "")
       (error "Unsupported Denops execute call: %S" args)))
    ("denops#api#cmd" (denops-method--cmd (elt args 0)))
    ("setline" (denops-method--setline (elt args 0) (elt args 1)))
    ((or "denops#_internal#echo#log" "denops#_internal#echo#info"
         "denops#_internal#echo#warn" "denops#_internal#echo#error"
         "denops#_internal#echo#debug")
     (denops--logging (mapconcat (lambda (arg) (format "%s" arg)) args " "))
     0)
    (_ (error "Unsupported Denops host function: %s" name))))

(provide 'denops-method)
;;; denops-method.el ends here
