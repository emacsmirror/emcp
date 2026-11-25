;;; emcp-info-tests.el --- Tests for the Info tool and resource -*- lexical-binding: t -*-

;; Author: Marten Lienen <ml@martenlienen.com>

;;; License

;; This file is part of EMCP.

;; EMCP is free software: you can redistribute it and/or modify it under the terms of the
;; GNU General Public License as published by the Free Software Foundation, either version
;; 3 of the License, or (at your option) any later version.

;; EMCP is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY;
;; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
;; PURPOSE.  See the GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License along with EMCP.  If
;; not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for the info-search tool and the info resource in emcp-info.el.

;;; Code:

(require 'emcp-info)
(require 'emcp-test-helpers)
(require 'ert)
(require 'seq)

(ert-deftest emcp-tests-resource-template-list ()
  (emcp-test-with-server server (emcp--server-build :resources '(emcp-resource-info-node))
    (let* ((client (emcp-test-make-client :server server))
           (response (emcp-test-client-request client "resources/templates/list"))
           (templates (alist-get 'resourceTemplates (emcp-test-response-data response))))
      (should (= (length templates) 1))
      (should (equal (alist-get 'uriTemplate (aref templates 0))
                     "info://{manual}/{node}")))))

(ert-deftest emcp-tests-resource-read-info ()
  (emcp-test-with-server server (emcp--server-build :resources '(emcp-resource-info-node))
    (let* ((client (emcp-test-make-client :server server))
           (response (emcp-test-client-request client "resources/read"
                                               '((uri . "info://elisp/Top"))))
           (content (aref (alist-get 'contents (emcp-test-response-data response)) 0))
           (text (alist-get 'text content)))
      (should (equal (alist-get 'mimeType content) "text/plain"))
      (should (string-match-p "Emacs Lisp" text))
      (should (string-search "\nMenu:\n  Introduction: info://elisp/Introduction\n" text))
      (should (string-search "  Lisp Data Types: info://elisp/Lisp%20Data%20Types\n" text)))))

(ert-deftest emcp-tests-resource-read-info-not-found ()
  (emcp-test-with-server server (emcp--server-build :resources '(emcp-resource-info-node))
    (let ((client (emcp-test-make-client :server server)))
      (dolist (uri '("info://elisp/No%20Such%20Node" "info://no-such-manual/Top"))
        (ert-info (uri)
          (let ((error (alist-get 'error (emcp-test-client-request client "resources/read"
                                                                   `((uri . ,uri))))))
            (should (= (alist-get 'code error) emcp--jsonrpc-invalid-params))
            (should (equal (alist-get 'data error) `((uri . ,uri))))))))))

(ert-deftest emcp-tests-info-complete ()
  "Manuals and the nodes of a manual complete, prefix matches first."
  (should (equal (car (emcp-info--complete 'manual "eli" nil)) "elisp"))
  (let ((nodes (emcp-info--complete 'node "buffer cont" '((manual . "elisp")))))
    (should (equal (car nodes) "Buffer Contents")))
  ;; Substring matches follow
  (should (member "Buffer Contents"
                  (emcp-info--complete 'node "contents" '((manual . "elisp")))))
  ;; Nodes need a manual
  (should-not (emcp-info--complete 'node "Top" nil)))

(ert-deftest emcp-tests-info-replace-xrefs ()
  ;; *note Node::
  (should (equal (emcp-info--replace-xrefs "*note Symbols::" "elisp")
                 "Symbols (info://elisp/Symbols)"))
  ;; *note Label: Node.
  (should (equal (emcp-info--replace-xrefs "*note my label: Symbols." "elisp")
                 "my label (info://elisp/Symbols)"))
  ;; *note (manual)Node::
  (should (equal (emcp-info--replace-xrefs "*note (emacs)Buffers::" "elisp")
                 "Buffers (info://emacs/Buffers)"))
  ;; *note Label: (manual)Node.
  (should (equal (emcp-info--replace-xrefs "*note see this: (emacs)Buffers." "elisp")
                 "see this (info://emacs/Buffers)")))

(ert-deftest emcp-tests-info-search ()
  (emcp-test-with-tool-response response 'emcp-tools-info-search
                                '((pattern . "defun") (manual . "elisp"))
    (let* ((content (alist-get 'content (alist-get 'result response)))
           (first (aref content 0)))
      (should (equal (alist-get 'type first) "resource_link"))
      (should (string-match-p "^info://" (alist-get 'uri first))))))

(ert-deftest emcp-tests-info-search-all-manuals-invisible ()
  "Searching all manuals neither shows nor creates an *info* buffer."
  (let ((buffer (generate-new-buffer " *emcp-tests-user*"))
        (info-buffer (get-buffer "*info*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (emcp-test-with-tool-response response 'emcp-tools-info-search
                                          '((pattern . "buffer-list"))
              (should (seq-some (lambda (link)
                                  (string-prefix-p "info://elisp/" (alist-get 'uri link)))
                                (alist-get 'content (alist-get 'result response))))))
          (should (eq (window-buffer) buffer))
          (should (eq (get-buffer "*info*") info-buffer)))
      (kill-buffer buffer))))

(provide 'emcp-info-tests)
;;; emcp-info-tests.el ends here
