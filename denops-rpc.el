;;; denops-rpc.el --- Denops RPC transport                      -*- lexical-binding: t; -*-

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

(require 'json)
(require 'denops-method)

(declare-function msgpack-read "ext:msgpack" (&rest args))
(declare-function msgpack-encode "ext:msgpack" (obj))
(defvar msgpack-false)
(defvar msgpack-null)

(defun denops-rpc--check-protocol (protocol)
  "Check that PROTOCOL is supported and its codec is available."
  (pcase protocol
    ('json nil)
    ('msgpack
     (unless (require 'msgpack nil t)
       (user-error "Denops MessagePack transport requires the msgpack package")))
    (_ (user-error "Unsupported Denops protocol: %S" protocol))))

(defconst denops-rpc--json-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?\[ "(]" table)
    (modify-syntax-entry ?\] ")[" table)
    (modify-syntax-entry ?\{ "(}" table)
    (modify-syntax-entry ?\} "){" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    table)
  "Syntax table used to find the end of a JSON frame.")

(defun denops-rpc--read-json ()
  "Read one complete JSON frame in the current buffer."
  (unless (eq (char-after) ?\[)
    (error "Expected a Denops JSON array"))
  (condition-case nil
      (with-syntax-table denops-rpc--json-syntax-table
        (scan-sexps (point) 1))
    (scan-error (signal 'end-of-buffer nil)))
  (let ((json-array-type 'vector)
        (json-object-type 'hash-table)
        (json-key-type 'string)
        (json-false :json-false)
        (json-null nil))
    (json-read)))

(defun denops-rpc--read-msgpack ()
  "Read one MessagePack frame in the current unibyte buffer."
  (msgpack-read :array-type 'vector :map-type 'hash-table
                :key-type 'string :null-value nil :false-value :json-false
                :bin-type 'msgpack-bin))

(defun denops-rpc--send (process frame)
  "Encode FRAME and send it to PROCESS."
  (process-send-string
   process
   (if (eq (process-get process 'denops-protocol) 'json)
       (let ((json-false :json-false)
             (json-null nil))
         (concat (json-encode frame) "\n"))
     (let ((msgpack-false :json-false)
           (msgpack-null nil))
       (msgpack-encode frame)))))

(defun denops-rpc--host-call (process id method args)
  "Handle METHOD with ARGS from PROCESS and reply to request ID."
  (let* ((json (eq (process-get process 'denops-protocol) 'json))
         (reply
          (condition-case err
              (cons (pcase method
                      ((or "denops#api#vim#call" "nvim_call_function")
                       (denops-method--call process (elt args 0) (elt args 1)))
                      ("nvim_set_client_info" nil)
                      (_ (denops-method--call process method args)))
                    nil)
            (error (cons nil (error-message-string err))))))
    (cond
     ((null id)
      (when (cdr reply) (denops--logging (cdr reply))))
     (json
      (denops-rpc--send process (vector id (vector (car reply) (or (cdr reply) "")))))
     (t
      (denops-rpc--send process (vector 1 id (and (cdr reply) (vector 0 (cdr reply)))
                                       (car reply)))))))

(defun denops-rpc--response (process id result error)
  "Store RESULT and ERROR for request ID on PROCESS."
  (let ((pending (gethash id (process-get process 'denops-pending))))
    ;; A completed reply must not change while processing a batch of frames.
    (when (and pending (not (car pending)))
      (setcdr pending (cons result error))
      (setcar pending t))))

(defun denops-rpc--dispatch (process frame)
  "Dispatch one RPC FRAME received from PROCESS."
  (if (eq (process-get process 'denops-protocol) 'json)
      (pcase frame
        (`[,(and (pred integerp) id) [,result ,error]]
         (denops-rpc--response process id result error))
        (`["call" ,method ,args ,id]
         (denops-rpc--host-call process id method args))
        (`["call" ,method ,args]
         (denops-rpc--host-call process nil method args))
        (`["redraw" ,_] (redisplay))
        (_ (error "Invalid Denops JSON frame: %S" frame)))
    (pcase frame
      (`[1 ,id ,error ,result] (denops-rpc--response process id result error))
      (`[0 ,id ,method ,args] (denops-rpc--host-call process id method args))
      (`[2 ,method ,args] (denops-rpc--host-call process nil method args))
      (_ (error "Invalid Denops MessagePack frame: %S" frame)))))

(defun denops-rpc--take-frame (process)
  "Remove and return the first complete frame buffered for PROCESS."
  (with-current-buffer (process-buffer process)
    (goto-char (point-min))
    (let ((json (eq (process-get process 'denops-protocol) 'json)))
      (when json (skip-chars-forward " \t\r\n"))
      (delete-region (point-min) (point))
      (unless (eobp)
        (condition-case nil
            (let ((frame (if json (denops-rpc--read-json) (denops-rpc--read-msgpack))))
              (delete-region (point-min) (point))
              (unless (vectorp frame)
                (error "Expected a Denops RPC array"))
              frame)
          (end-of-buffer nil))))))

(defun denops-rpc--filter (process chunk)
  "Buffer TCP CHUNK from PROCESS and handle any complete frames."
  (save-match-data
    (condition-case err
        (when (process-live-p process)
          (with-current-buffer (process-buffer process)
            (goto-char (point-max))
            (insert chunk))
          (let (frame)
            (while (and (process-live-p process)
                        (setq frame (denops-rpc--take-frame process)))
              (denops-rpc--dispatch process frame))))
      (error
       (let ((detail (error-message-string err)))
         (process-put process 'denops-error detail)
         (unwind-protect
             (denops--logging detail)
           (delete-process process)))))))

(defun denops-rpc--wait (process predicate operation)
  "Wait for PREDICATE on PROCESS, or signal an error for OPERATION."
  (let ((deadline (+ (float-time) denops-timeout)))
    (while (and (not (funcall predicate))
                (process-live-p process)
                (< (float-time) deadline))
      (accept-process-output process (max 0 (min 0.1 (- deadline (float-time))))))
    (unless (funcall predicate)
      (error "Denops %s: %s" operation
             (or (process-get process 'denops-error)
                 (if (process-live-p process) "timed out" "process closed"))))))

(defun denops-rpc--notify (process method args)
  "Notify PROCESS to invoke METHOD with ARGS."
  (denops-rpc--send
   process
   (if (eq (process-get process 'denops-protocol) 'json)
       (vector 0 (if method (vector "invoke" method args) ["void"]))
     (if method (vector 2 "invoke" (vector method args)) [2 "void" []]))))

(defun denops-rpc--error-text (reply-error)
  "Extract a useful message from a non-nil RPC REPLY-ERROR."
  (cond
   ((hash-table-p reply-error)
    (or (gethash "message" reply-error)
        (gethash "name" reply-error)
        (and (> (hash-table-count reply-error) 0) reply-error)
        "unspecified server error"))
   ((and (vectorp reply-error) (= (length reply-error) 2)
         (stringp (aref reply-error 1)))
    (aref reply-error 1))
   (t reply-error)))

(defun denops-rpc--request (process method args &optional operation)
  "Invoke METHOD with ARGS on PROCESS and return its reply.
Use OPERATION, or METHOD if omitted, to describe failures."
  (let* ((id (1+ (process-get process 'denops-id)))
         (pending (process-get process 'denops-pending))
         (reply (list nil))
         (operation (or operation method)))
    (process-put process 'denops-id id)
    (unwind-protect
        (progn
          (puthash id reply pending)
          (denops-rpc--send
           process
           (if (eq (process-get process 'denops-protocol) 'json)
               (vector id (vector "invoke" method args))
             (vector 0 id "invoke" (vector method args))))
          (denops-rpc--wait process (lambda () (car reply)) operation)
          (when (cddr reply)
            (error "Denops %s: %s" operation (denops-rpc--error-text (cddr reply))))
          (cadr reply))
      (remhash id pending))))

(provide 'denops-rpc)
;;; denops-rpc.el ends here
