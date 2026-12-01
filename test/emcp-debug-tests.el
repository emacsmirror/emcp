;;; emcp-debug-tests.el --- Tests for emcp-debug.el -*- lexical-binding: t -*-

;; Author: Marten Lienen <ml@martenlienen.com>

;;; License

;; This file is part of EMCP.

;; EMCP is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; EMCP is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.

;; You should have received a copy of the GNU General Public License
;; along with EMCP.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for the /debug prompt.

;;; Code:

(require 'backtrace)
(require 'emcp-debug)
(require 'emcp-test-helpers)
(require 'ert)

(ert-deftest emcp-tests-prompt-debug ()
  "The prompt shares the problem, backtraces and the end of *Messages*."
  (let ((backtrace (generate-new-buffer "*emcp tests/backtrace*"))
        (emcp-debug-buffer-lines 1))
    (unwind-protect
        (emcp-test-with-server server (emcp--server-build :prompts '(emcp-prompt-debug))
          (with-current-buffer backtrace
            (insert "Debugger entered--Lisp error: (emcp-tests-error)\n")
            (backtrace-mode))
          (let ((inhibit-message t))
            (message "emcp-tests-old-message")
            (message "emcp-tests-new-message"))
          (let* ((response (emcp-test-client-request
                            (emcp-test-make-client :server server) "prompts/get"
                            '((name . "debug")
                              (arguments . ((problem . "emcp-tests-problem"))))))
                 (messages (alist-get 'messages (emcp-test-response-data response)))
                 (text (alist-get 'text (alist-get 'content (aref messages 0)))))
            (should (= (length messages) 1))
            (should (string-search "emcp-tests-problem" text))
            (should (string-search "<buffer name=\"*emcp tests/backtrace*\">\nDebugger entered--Lisp error: (emcp-tests-error)\n</buffer>" text))
            (should (string-match-p (rx "<buffer name=\"" (literal messages-buffer-name) "\">\n"
                                        "[Omitted " (+ digit) " earlier line" (? "s") ".]\n"
                                        "emcp-tests-new-message\n</buffer>")
                                    text))
            (should-not (string-search "emcp-tests-old-message" text))))
      (kill-buffer backtrace))))

(provide 'emcp-debug-tests)
;;; emcp-debug-tests.el ends here
