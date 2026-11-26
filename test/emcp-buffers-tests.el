;;; emcp-buffers-tests.el --- Tests for emcp-buffers.el -*- lexical-binding: t -*-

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

;; Tests for the buffer://{+name} resource template.

;;; Code:

(require 'emcp-buffers)
(require 'emcp-test-helpers)
(require 'ert)

(ert-deftest emcp-tests-resource-read-buffer ()
  "A buffer reads as its whole text, even if it is narrowed."
  (let ((buffer (get-buffer-create "*emcp tests/buffer*")))
    (unwind-protect
        (emcp-test-with-server server (emcp--server-build :resources '(emcp-resource-buffer))
          (with-current-buffer buffer
            (insert "first\nsecond\n")
            (narrow-to-region 1 6))
          (let* ((uri "buffer://*emcp%20tests/buffer*")
                 (response (emcp-test-client-request (emcp-test-make-client :server server)
                                                     "resources/read" `((uri . ,uri))))
                 (content (aref (alist-get 'contents (emcp-test-response-data response)) 0)))
            (should (equal (alist-get 'uri content) uri))
            (should (equal (alist-get 'mimeType content) "text/plain"))
            (should (equal (alist-get 'text content) "first\nsecond\n"))))
      (kill-buffer buffer))))

(ert-deftest emcp-tests-resource-read-buffer-not-found ()
  (emcp-test-with-server server (emcp--server-build :resources '(emcp-resource-buffer))
    (let* ((uri "buffer://*emcp-tests-missing*")
           (error (alist-get 'error (emcp-test-client-request
                                     (emcp-test-make-client :server server)
                                     "resources/read" `((uri . ,uri))))))
      (should (= (alist-get 'code error) emcp--jsonrpc-invalid-params))
      (should (equal (alist-get 'data error) `((uri . ,uri)))))))

(ert-deftest emcp-tests-buffers-complete ()
  "Buffer names complete like in `read-buffer', without internal buffers."
  (let ((visible (get-buffer-create "emcp-tests-visible"))
        (internal (get-buffer-create " emcp-tests-internal"))
        (completion-styles '(substring)))
    (unwind-protect
        (let ((names (emcp-buffers--complete 'name "emcp-tests-" nil)))
          (should (member "emcp-tests-visible" names))
          (should-not (member " emcp-tests-internal" names)))
      (kill-buffer visible)
      (kill-buffer internal))))

(provide 'emcp-buffers-tests)
;;; emcp-buffers-tests.el ends here
