;;; denops-tests.el --- Test definitions for denops  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `denops'.


;;; Code:

(require 'cl-lib)
(require 'cort)
(require 'denops)
(require 'denops-json)

(cort-deftest denops-tests-json-false
  '((:equal (denops-json-encode '(:json-false 1)) "{\"json-false\":1}")
    (:equal (denops-json-encode '(:a :json-false :json-false 2))
            "{\"a\":false,\"json-false\":2}")))

(declare-function msgpack-encode "ext:msgpack" (obj))

(defun denops-tests--fragmented-replies (protocol)
  "Feed split and coalesced replies in PROTOCOL to a connection."
  (let* ((buffer (generate-new-buffer " *denops test frames*"))
         (process (make-pipe-process :name "denops-test" :buffer buffer :noquery t))
         (pending (make-hash-table :test 'eql))
         (first (list nil))
         (second (list nil))
         (text "日本語 \"quoted\" [brackets]")
         (wire-first (if (eq protocol 'json)
                         (json-encode (vector 1 (vector text nil)))
                       (msgpack-encode (vector 1 1 nil text))))
         (wire-second (if (eq protocol 'json)
                          " \n[2,[[false],null]]"
                        (msgpack-encode [1 2 nil [:msgpack-false]]))))
    (unwind-protect
        (progn
          (when (eq protocol 'msgpack)
            (with-current-buffer buffer (set-buffer-multibyte nil)))
          (process-put process 'denops-protocol protocol)
          (process-put process 'denops-pending pending)
          (puthash 1 first pending)
          (puthash 2 second pending)
          (let ((split (/ (length wire-first) 2)))
            (denops-rpc--filter process (substring wire-first 0 split))
            (list (car first)
                  (progn
                    (denops-rpc--filter process
                                        (concat (substring wire-first split)
                                                wire-second))
                    (list first second
                          (with-current-buffer buffer (buffer-size)))))))
      (delete-process process)
      (kill-buffer buffer))))

(cort-deftest denops-tests-json-framed-replies
  '((:equal (denops-tests--fragmented-replies 'json)
            '(nil ((t "日本語 \"quoted\" [brackets]")
                   (t [:json-false]) 0)))))

;; CI installs the optional codec; JSON-only checkouts can run the rest.
(when (require 'msgpack nil t)
  (cort-deftest denops-tests-msgpack-framed-replies
    '((:equal (denops-tests--fragmented-replies 'msgpack)
              '(nil ((t "日本語 \"quoted\" [brackets]")
                     (t [:json-false]) 0))))))

(defun denops-tests--startup (protocol ready)
  "Run startup in PROTOCOL with a mock server.
READY selects a successful handshake, timeout, quit, or plugin load error."
  (let ((denops--buffer nil)
        (denops--process nil)
        (denops--server-process nil)
        (denops--current-buffer nil)
        (denops-server-host 'local)
        (denops-server-port 0)
        (denops-server-directory ".")
        (denops-server-protocol protocol)
        (denops-timeout 0.05)
        (denops--starting nil)
        managed connection frames outcome)
    (unwind-protect
        (cl-letf (((symbol-function 'denops-rpc--check-protocol)
                   ;; Test startup framing independently of the optional codec.
                   #'ignore)
                  ((symbol-function 'denops--start-local-server)
                   (lambda ()
                     (setq managed (make-process :name "denops-test-server"
                                                 :command '("cat") :noquery t
                                                 :connection-type 'pipe)
                           denops--server-process managed)
                     12345))
                  ((symbol-function 'denops--connect)
                   (lambda (_host _port)
                     (setq connection (make-pipe-process
                                       :name "denops-test-connection"
                                       :buffer (generate-new-buffer " *denops test*")
                                       :noquery t))
                     (process-put connection 'denops-protocol protocol)
                     (process-put connection 'denops-id 0)
                     (process-put connection 'denops-pending (make-hash-table))
                     connection))
                  ((symbol-function 'denops--gather-plugins)
                   (lambda () '(("test" . "/plugins/test/main.ts"))))
                  ((symbol-function 'denops-rpc--send)
                   (lambda (process frame)
                     (push frame frames)
                     (cond
                      ((equal frame (if (eq protocol 'json)
                                        [0 ["void"]] [2 "void" []]))
                       (when (eq ready 'quit) (signal 'quit nil))
                       (when ready
                         (denops-rpc--dispatch
                          process (if (eq protocol 'json)
                                      ["call" "denops#api#vim#call"
                                       ["execute" ["doautocmd <nomodeline> User DenopsReady" ""]] 7]
                                    [0 7 "nvim_call_function"
                                       ["denops#_internal#event#emit" ["DenopsSystemReady"]]]))))
                      ((equal frame (if (eq protocol 'json)
                                        [1 ["invoke" "load" ["test" "/plugins/test/main.ts"]]]
                                      [0 1 "invoke" ["load" ["test" "/plugins/test/main.ts"]]]))
                       (let ((err (and (eq ready 'load-error) "cannot load test")))
                         (denops-rpc--dispatch process (if (eq protocol 'json)
                                                           (vector 1 (vector nil err))
                                                         (vector 1 1 err nil)))))))))
          (setq outcome (condition-case err
                            (progn
                              (denops-start-server)
                              (if (denops-connected-p) 'ready 'not-ready))
                          (quit 'quit)
                          (error (error-message-string err))))
          (when (eq outcome 'ready) (denops-stop-server))
          (list outcome (nreverse frames) (process-live-p connection)
                (process-live-p managed) (buffer-live-p (process-buffer connection))
                denops--process denops--server-process))
      (denops--disconnect)
      (when (buffer-live-p denops--buffer) (kill-buffer denops--buffer)))))

(cort-deftest denops-tests-handshake-and-cleanup
  '((:equal (denops-tests--startup 'json t)
            '(ready ([0 ["void"]] [7 ["" ""]]
                     [1 ["invoke" "load" ["test" "/plugins/test/main.ts"]]])
                    nil nil nil nil nil))
    (:equal (denops-tests--startup 'msgpack t)
            '(ready ([2 "void" []] [1 7 nil 0]
                     [0 1 "invoke" ["load" ["test" "/plugins/test/main.ts"]]])
                    nil nil nil nil nil))
    (:equal (denops-tests--startup 'msgpack nil)
            '("Denops handshake: timed out" ([2 "void" []]) nil nil nil nil nil))
    (:equal (denops-tests--startup 'json 'quit)
            '(quit ([0 ["void"]]) nil nil nil nil nil))
    (:equal (denops-tests--startup 'json 'load-error)
            '("Denops load test: cannot load test"
              ([0 ["void"]] [7 ["" ""]]
               [1 ["invoke" "load" ["test" "/plugins/test/main.ts"]]])
              nil nil nil nil nil))))

(cort-deftest denops-tests-setline
  '((:equal (with-temp-buffer
              (let ((denops--current-buffer (current-buffer)))
                (insert "one\ntwo\nthree\nfour")
                (list (denops-method--setline 2 ["second" "third"])
                      (denops-method--setline 6 "out of range")
                      (denops-method--setline 5 "fifth")
                      (buffer-string))))
            '(0 1 0 "one\nsecond\nthird\nfour\nfifth"))))

(cort-deftest denops-tests-setline-literal-text
  '((:equal (with-temp-buffer
              (let ((denops--current-buffer (current-buffer))
                    (fill-column 10))
                (auto-fill-mode 1)
                (list (denops-method--setline 1 ["aaaa bbbb cccc" "end"])
                      (buffer-string))))
            '(0 "aaaa bbbb cccc\nend"))
    (:equal (with-temp-buffer
              (let ((denops--current-buffer (current-buffer))
                    (local-abbrev-table (make-abbrev-table)))
                (define-abbrev local-abbrev-table "foo" "expanded")
                (abbrev-mode 1)
                (list (denops-method--setline 1 "foo")
                      (denops-method--setline 2 "end")
                      (buffer-string))))
            '(0 0 "foo\nend"))))

(cort-deftest denops-tests-setline-narrowed-buffer
  '((:equal (with-temp-buffer
              (let ((denops--current-buffer (current-buffer)))
                (insert "one\ntwo\nthree")
                (narrow-to-region 5 8)
                (list (denops-method--setline 1 "first")
                      (buffer-string)
                      (progn (widen) (buffer-string)))))
            '(0 "two" "first\ntwo\nthree"))))

(cl-defmacro denops-tests--with-connection ((process) &body body)
  "Bind PROCESS to a fake JSON connection and evaluate BODY."
  (declare (indent 1))
  (let ((buffer (make-symbol "buffer")))
    `(let* ((,buffer (generate-new-buffer " *denops test*"))
            (,process (make-pipe-process :name "denops-test" :buffer ,buffer
                                         :noquery t)))
       (unwind-protect
           (progn
             (process-put ,process 'denops-protocol 'json)
             (process-put ,process 'denops-id 0)
             (process-put ,process 'denops-pending (make-hash-table :test 'eql))
             ,@body)
         (delete-process ,process)
         (when (buffer-live-p ,buffer) (kill-buffer ,buffer))))))

(defun denops-tests--wait-and-recover (failure)
  "Simulate request FAILURE, then a stale reply and a successful call."
  (denops-tests--with-connection (process)
    (let ((denops--process process)
          (denops--starting nil)
          (denops-timeout 0)
          (pending (process-get process 'denops-pending))
          frames)
      (process-put process 'denops-ready t)
      (cl-letf (((symbol-function 'process-send-string)
                 (lambda (_process wire)
                   (push wire frames)
                   (cond
                    ((= (length frames) 2)
                     (denops-rpc--filter process
                                         "[1,[\"stale\",null]]\n[2,[false,null]]\n[2,[true,null]]\n"))
                    ((eq failure 'quit) (signal 'quit nil))
                    ((eq failure 'send) (error "Write failed"))))))
        (let ((first (condition-case err
                         (denops-request "echo" "call")
                       (quit 'quit)
                       (error (error-message-string err)))))
          (list first (hash-table-count pending)
                (denops-request "echo" "call" "日本語")
                (hash-table-count pending) (denops-connected-p)
                (let ((json-array-type 'vector) (json-false :json-false))
                  (mapcar #'json-read-from-string (nreverse frames)))))))))

(cort-deftest denops-tests-request-cleanup
  (mapcar (lambda (case)
            `(:equal (denops-tests--wait-and-recover ',(car case))
                     '(,(cadr case) 0 :json-false 0 t
                       ([1 ["invoke" "dispatch" ["echo" "call" []]]]
                        [2 ["invoke" "dispatch" ["echo" "call" ["日本語"]]]]))))
          '((timeout "Denops echo/call: timed out")
            (quit quit)
            (send "Write failed"))))

(cort-deftest denops-tests-structured-errors
  '((:equal (denops-tests--with-connection (process)
              (let ((denops--process process) (denops--starting nil))
                (process-put process 'denops-ready t)
                (cl-letf (((symbol-function 'process-send-string)
                           (lambda (_process _wire)
                             (denops-rpc--filter
                              process
                              "[1,[null,{\"name\":\"TypeError\",\"message\":\"not found\"}]]"))))
                  (list
                   (condition-case err (denops-request "echo" "call")
                     (error (error-message-string err)))
                   (hash-table-count (process-get process 'denops-pending))
                   (denops-connected-p)))))
            '("Denops echo/call: not found" 0 t))
    (:equal (denops-rpc--error-text [0 "not found"]) "not found")
    (:equal (denops-rpc--error-text (make-hash-table)) "unspecified server error")))

(cort-deftest denops-tests-managed-server-output
  '((:equal (denops-tests--with-connection (process)
              (with-temp-buffer
                (let ((denops--buffer (current-buffer)))
                  (string-match "before" "before")
                  (denops--server-filter process "starting\n127.0.0.")
                  (let ((before (process-get process 'denops-port)))
                    (denops--server-filter process "1:12345\r\nnext")
                    (list before
                          (process-get process 'denops-port)
                          (process-get process 'denops-output)
                          (string-suffix-p "starting\n" (buffer-string))
                          (match-string 0 "before"))))))
            '(nil 12345 "next" t "before"))))

(cort-deftest denops-tests-connection-status-and-stale-sentinel
  '((:equal (denops-tests--with-connection (process)
              (denops-tests--with-connection (old)
                (let ((denops--process process)
                      (denops--starting nil)
                      (denops--server-process nil)
                      (denops--current-buffer nil)
                      (denops--buffer nil))
                  (let ((before (denops-connected-p)))
                    (process-put process 'denops-ready t)
                    (delete-process old)
                    (denops--sentinel old "finished")
                    (let ((ready (denops-connected-p))
                          (starting (let ((denops--starting t)) (denops-connected-p))))
                      (denops-stop-server)
                      (list before ready starting (denops-connected-p)))))))
            '(nil t nil nil))))

(cort-deftest denops-tests-server-close-reaches-pending-call
  '((:equal (denops-tests--with-connection (process)
              (denops-tests--with-connection (server)
                (let ((denops--process process)
                      (denops--server-process server)
                      (denops--starting nil)
                      (denops--current-buffer nil)
                      (denops--buffer nil))
                  (process-put process 'denops-ready t)
                  (cl-letf (((symbol-function 'process-send-string)
                             (lambda (_process _wire)
                               (process-put server 'denops-error "Deno stopped")
                               (delete-process server)
                               (denops--sentinel server "finished"))))
                    (list (condition-case err (denops-request "echo" "call")
                            (error (error-message-string err)))
                          (hash-table-count (process-get process 'denops-pending))
                          (denops-connected-p))))))
            '("Denops echo/call: Deno stopped" 0 nil))))

(cort-deftest denops-tests-invalid-configuration
  '((:equal (condition-case err (denops-rpc--check-protocol 'other)
              (user-error (error-message-string err)))
            "Unsupported Denops protocol: other")
    (:equal (cl-letf (((symbol-function 'require) #'ignore))
              (condition-case err (denops-rpc--check-protocol 'msgpack)
                (user-error (error-message-string err))))
            "Denops MessagePack transport requires the msgpack package")
    (:equal (let ((denops--process nil) (denops--starting nil)
                  (denops--server-process nil) (denops--current-buffer nil)
                  (denops-server-host 'local) (denops-server-directory nil)
                  (denops-server-port 0) (denops-server-protocol 'json)
                  (denops--buffer nil))
              (unwind-protect
                  (cl-letf (((symbol-function 'denops--connect)
                             (lambda (&rest _) (error "Unexpected connection attempt"))))
                    (condition-case err (denops-start-server)
                      (user-error (error-message-string err))))
                (when (buffer-live-p denops--buffer) (kill-buffer denops--buffer))))
            "Invalid Denops port: 0 (external servers require a nonzero port)")))

;;; denops-tests.el ends here
