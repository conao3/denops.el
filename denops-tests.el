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

(cort-deftest denops-tests-framed-replies
  '((:equal (denops-tests--fragmented-replies 'json)
            '(nil ((t "日本語 \"quoted\" [brackets]")
                   (t [:json-false]) 0)))
    (:equal (denops-tests--fragmented-replies 'msgpack)
            '(nil ((t "日本語 \"quoted\" [brackets]")
                   (t [:json-false]) 0)))))

(defun denops-tests--startup (protocol ready)
  "Run startup in PROTOCOL with a mock server that becomes READY or times out."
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
        (cl-letf (((symbol-function 'denops--start-local-server)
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
                       (denops-rpc--dispatch process (if (eq protocol 'json)
                                                         [1 [nil nil]] [1 1 nil nil])))))))
          (setq outcome (condition-case err
                            (progn (denops-start-server) 'ready)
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
            '("Denops handshake: timed out" ([2 "void" []]) nil nil nil nil nil))))

(cort-deftest denops-tests-setline
  '((:equal (with-temp-buffer
              (let ((denops--current-buffer (current-buffer)))
                (insert "one\ntwo\nthree\nfour")
                (list (denops-method--setline 2 ["second" "third"])
                      (denops-method--setline 6 "out of range")
                      (denops-method--setline 5 "fifth")
                      (buffer-string))))
            '(0 1 0 "one\nsecond\nthird\nfour\nfifth"))))

;;; denops-tests.el ends here
