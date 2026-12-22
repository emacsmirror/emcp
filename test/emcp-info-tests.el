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

;; Tests for the search-manuals tool and the info resource in
;; emcp-info.el.

;;; Code:

(require 'cl-lib)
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
  "Manuals and the nodes of a manual complete, ignoring case for nodes."
  (let ((completion-styles '(basic))
        (completion-ignore-case nil))
    (should (member "elisp" (emcp-info--complete 'manual "eli" nil)))
    (should (member "Buffer Contents"
                    (emcp-info--complete 'node "buffer cont" '((manual . "elisp")))))
    ;; Nodes need a manual
    (should-not (emcp-info--complete 'node "Top" nil))))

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

;;; Symbol lookup

(defun emcp-tests--symbol-uris (name)
  "Return the URIs of the links for the symbol NAME."
  (mapcar (lambda (link) (alist-get 'uri link)) (emcp-info--symbol-links name)))

(ert-deftest emcp-tests-info-symbol-links-finds-registered-manual ()
  "Manuals that packages register with info-look through other-modes are searched."
  (let ((info-lookup-alist (copy-tree info-lookup-alist))
        (info-lookup-cache nil))
    ;; `erts-mode' is only in the ert manual, but lacks the ert- prefix
    (should-not (emcp-tests--symbol-uris "erts-mode"))
    (info-lookup-add-help :mode 'emcp-tests-lookup-mode :topic 'symbol
                          :regexp ".+" :doc-spec '(("(ert)Index")))
    (push 'emcp-tests-lookup-mode
          (nth 5 (info-lookup->mode-value 'symbol 'emacs-lisp-mode)))
    (should (cl-every (lambda (uri) (string-prefix-p "info://ert/" uri))
                      (emcp-tests--symbol-uris "erts-mode")))
    (should (emcp-tests--symbol-uris "erts-mode"))))

(ert-deftest emcp-tests-info-symbol-links-guesses-unregistered-manual ()
  "Manuals unknown to info-look are found by the prefix of the symbol."
  (let ((info-lookup-alist
         `((symbol ,(assq 'emacs-lisp-mode (alist-get 'symbol info-lookup-alist))))))
    (should (equal (emcp-tests--symbol-uris "ert-deftest")
                   '("info://ert/How%20to%20Write%20Tests")))
    ;; Prefixes can contain dashes
    (should (member "info://use-package/Install%20package"
                    (emcp-tests--symbol-uris "use-package-always-ensure")))))

(ert-deftest emcp-tests-info-symbol-links-custom ()
  "The Info links of customization options are returned if they exist."
  (let ((symbol 'emcp-tests--linked-option))
    (unwind-protect
        (progn
          (put symbol 'custom-links
               '((info-link :tag "Manual" "(elisp) Buffer List")
                 (custom-manual "(emacs)")
                 (url-link "https://example.com")
                 (info-link "(elisp)No Such Node")
                 (info-link "(no-such-manual)Top")))
          (should (equal (emcp-tests--symbol-uris (symbol-name symbol))
                         '("info://elisp/Buffer%20List" "info://emacs/Top"))))
      (put symbol 'custom-links nil))))

;;; Search tool

(ert-deftest emcp-tests-search-manuals ()
  (emcp-test-with-tool-response response 'emcp-tools-search-manuals
                                '((pattern . "defun") (manual . "elisp"))
    (let* ((content (alist-get 'content (alist-get 'result response)))
           (first (aref content 0)))
      (should (equal (alist-get 'type first) "resource_link"))
      (should (string-match-p "^info://" (alist-get 'uri first))))))

(ert-deftest emcp-tests-search-manuals-all-manuals-invisible ()
  "Searching all manuals neither shows nor creates an *info* buffer."
  (let ((buffer (generate-new-buffer " *emcp-tests-user*"))
        (info-buffer (get-buffer "*info*")))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (emcp-test-with-tool-response response 'emcp-tools-search-manuals
                                          '((pattern . "buffer-list"))
              (should (seq-some (lambda (link)
                                  (string-prefix-p "info://elisp/" (alist-get 'uri link)))
                                (alist-get 'content (alist-get 'result response))))))
          (should (eq (window-buffer) buffer))
          (should (eq (get-buffer "*info*") info-buffer)))
      (kill-buffer buffer))))

(provide 'emcp-info-tests)
;;; emcp-info-tests.el ends here
