;;; emcp-tools-eval-tests.el --- Tests for the eval tool -*- lexical-binding: t -*-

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

;; Tests for the eval tool in emcp-tools-eval.el.

;;; Code:

(require 'emcp-test-helpers)
(require 'emcp-tools-eval)
(require 'ert)

;;; Parsing

(ert-deftest emcp-tests-eval-parse-single-form ()
  (should (equal (emcp-tools-eval--parse "(+ 1 2)")
                 '(+ 1 2))))

(ert-deftest emcp-tests-eval-parse-multiple-forms ()
  ;; Multiple top-level forms are wrapped in `progn'.
  (should (equal (emcp-tools-eval--parse "(setq x 1) (setq y 2)")
                 '(progn (setq x 1) (setq y 2)))))

(ert-deftest emcp-tests-eval-parse-malformed ()
  (should-error (emcp-tools-eval--parse "(unbalanced")
                :type 'emcp-tools-eval-parse-error))

(defun emcp-tests--parse-error (code)
  "Return the message of the parse error for CODE."
  (condition-case err
      (progn (emcp-tools-eval--parse code) nil)
    (emcp-tools-eval-parse-error (cadr err))))

(ert-deftest emcp-tests-eval-parse-unclosed-paren ()
  ;; Points to the innermost unclosed list
  (let ((msg (emcp-tests--parse-error "(let ((x 1)\n  (foo x)")))
    (should (string-search "2 unclosed parentheses" msg))
    (should (string-search "line 1, column 6:\n(let ((x 1)\n     ^" msg))))

(ert-deftest emcp-tests-eval-parse-unterminated-string ()
  (let ((msg (emcp-tests--parse-error "(foo)\n(message \"hi)")))
    (should (string-search "Unterminated string starting at line 2, column 10" msg))))

(ert-deftest emcp-tests-eval-parse-invalid-syntax ()
  (let ((msg (emcp-tests--parse-error "(foo))")))
    (should (string-search "Invalid Lisp syntax \")\" at line 1, column 6:\n(foo))\n     ^"
                           msg))))

(ert-deftest emcp-tests-eval-parse-tabs-and-char-literals ()
  ;; Columns are display columns and the caret lines up under tabs
  (should (string-search "line 1, column 9:\n(foo)\t)\n     \t^"
                         (emcp-tests--parse-error "(foo)\t)")))
  ;; ?\" is a character, not the start of a string
  (should (string-search "2 unclosed parentheses"
                         (emcp-tests--parse-error "(list ?\\\" (foo"))))

(ert-deftest emcp-tests-eval-parse-comments-only ()
  (should (equal (emcp-tests--parse-error ";; just a comment\n")
                 "No forms in the code argument")))

(ert-deftest emcp-tests-eval-parse-empty ()
  (should-error (emcp-tools-eval--parse "   \n  ")
                :type 'emcp-tools-eval-parse-error))

;;; Authorization

(ert-deftest emcp-tests-eval-authorize-mode-accept ()
  ;; Server mode `accept' overrides a default-reject policy.
  (emcp-test-with-server server (emcp--server-build)
    (setf (emcp--server-mode server :emcp-tools-eval-mode) 'accept)
    (let ((emcp-tools-eval-default-policy nil))
      (should (eq (emcp-tools-eval--authorize server) t)))))

(ert-deftest emcp-tests-eval-authorize-mode-reject ()
  ;; Server mode `reject' overrides a default-accept policy.
  (emcp-test-with-server server (emcp--server-build)
    (setf (emcp--server-mode server :emcp-tools-eval-mode) 'reject)
    (let ((emcp-tools-eval-default-policy t))
      (should (eq (emcp-tools-eval--authorize server) nil)))))

(ert-deftest emcp-tests-eval-authorize-default-policy ()
  (emcp-test-with-server server (emcp--server-build)
    (let ((emcp-tools-eval-default-policy t))
      (should (eq (emcp-tools-eval--authorize server) t)))
    (let ((emcp-tools-eval-default-policy nil))
      (should (eq (emcp-tools-eval--authorize server) nil)))
    (let ((emcp-tools-eval-default-policy 'ask))
      (should (eq (emcp-tools-eval--authorize server) 'ask)))))

(ert-deftest emcp-tests-eval-action-once ()
  (emcp-test-with-server server (emcp--server-build)
    (should (eq (emcp-tools-eval--apply-action 'yes-once server) t))
    (should (eq (emcp-tools-eval--apply-action 'no-once server) nil))))

(ert-deftest emcp-tests-eval-action-mode ()
  (emcp-test-with-server server (emcp--server-build)
    (let ((emcp-tools-eval-default-policy 'ask))
      (should (eq (emcp-tools-eval--apply-action 'mode-accept server) t))
      (should (eq (emcp-tools-eval--authorize server) t))
      (should (eq (emcp-tools-eval--apply-action 'mode-reject server) nil))
      (should (eq (emcp-tools-eval--authorize server) nil)))))

;;; The tool

(ert-deftest emcp-tests-eval-tool-default-accept ()
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(+ 40 2)"))
      (let ((text (alist-get 'text (aref (alist-get 'content
                                                    (alist-get 'result response)) 0))))
        (should (equal text "```emacs-lisp\n42\n```"))))))

(ert-deftest emcp-tests-eval-tool-string-verbatim ()
  ;; A string result is printed verbatim, without quotes or escaping.
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(concat \"fo\\\"o\" \"bar\")"))
      (let ((text (alist-get 'text (aref (alist-get 'content
                                                    (alist-get 'result response)) 0))))
        (should (equal text "```emacs-lisp\nfo\"obar\n```"))))))

(ert-deftest emcp-tests-eval-tool-non-string-prin1 ()
  ;; A non-string result is printed with prin1, so a list of strings stays
  ;; unambiguous and re-readable.
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(list \"a\" \"b\")"))
      (let ((text (alist-get 'text (aref (alist-get 'content
                                                    (alist-get 'result response)) 0))))
        (should (equal text "```emacs-lisp\n(\"a\" \"b\")\n```"))))))

(ert-deftest emcp-tests-eval-tool-default-reject ()
  (let ((emcp-tools-eval-default-policy nil))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(+ 1 2)"))
      (should (eq (alist-get 'isError (alist-get 'result response)) t)))))

(ert-deftest emcp-tests-eval-tool-malformed ()
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(unbalanced"))
      (let* ((result (alist-get 'result response))
             (text (alist-get 'text (aref (alist-get 'content result) 0))))
        (should (eq (alist-get 'isError result) t))
        (should (string-search "1 unclosed parenthesis" text))))))

(ert-deftest emcp-tests-eval-tool-runtime-error ()
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(error \"boom\")"))
      (let* ((result (alist-get 'result response)))
        (should (eq (alist-get 'isError result) t))
        (let ((text (alist-get 'text (aref (alist-get 'content result) 0))))
          (should (string-match-p "boom" text)))))))

(ert-deftest emcp-tests-eval-tool-lisp-error-names-condition ()
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(emcp-tests--no-such-function)"))
      (let ((text (alist-get 'text (aref (alist-get 'content
                                                    (alist-get 'result response)) 0))))
        (should (string-prefix-p "Lisp error (void-function): " text))))))

(ert-deftest emcp-tests-eval-tool-quit ()
  ;; C-g during the evaluation still answers the request
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(signal 'quit nil)"))
      (let ((result (alist-get 'result response)))
        (should (eq (alist-get 'isError result) t))
        (should (string-search "C-g" (alist-get 'text (aref (alist-get 'content result) 0))))))))

(ert-deftest emcp-tests-eval-tool-rejection-reasons ()
  (let ((emcp-tools-eval-default-policy nil))
    (emcp-test-with-tool-response response 'emcp-tools-eval '((code . "1"))
      (should (string-search "emcp-tools-eval-default-policy"
                             (alist-get 'text (aref (alist-get 'content
                                                               (alist-get 'result response))
                                                    0)))))))

(defun emcp-tests--eval-text (arguments)
  "Return the text of the eval tool's result for ARGUMENTS, accepting all calls."
  (let ((emcp-tools-eval-default-policy t))
    (emcp-test-with-tool-response response 'emcp-tools-eval arguments
      (alist-get 'text (aref (alist-get 'content (alist-get 'result response)) 0)))))

(ert-deftest emcp-tests-eval-tool-max-chars ()
  (let ((emcp-tools-eval--default-max-chars 5))
    ;; The default applies
    (should (string-prefix-p "```emacs-lisp\naaaaa\n```\n[Truncated to the first 5 of 10 characters."
                             (emcp-tests--eval-text '((code . "(make-string 10 ?a)")))))
    ;; The agent can raise or disable the limit
    (should (equal (emcp-tests--eval-text '((code . "(make-string 10 ?a)") (max_chars . 0)))
                   "```emacs-lisp\naaaaaaaaaa\n```"))
    (should (equal (emcp-tests--eval-text '((code . "(make-string 10 ?a)") (max_chars . 100)))
                   "```emacs-lisp\naaaaaaaaaa\n```"))
    (should (string-prefix-p "```emacs-lisp\naaa\n```\n[Truncated"
                             (emcp-tests--eval-text '((code . "(make-string 10 ?a)")
                                                      (max_chars . 3.0)))))
    (should (equal (emcp-tests--eval-text '((code . "(make-string 10 ?a)") (max_chars . -1)))
                   "```emacs-lisp\naaaaaaaaaa\n```"))))

;;; Async

(ert-deftest emcp-tests-eval-tool-async ()
  ;; The call ends with the value passed to respond, even from a timer
  (should (equal (emcp-tests--eval-text
                  '((code . "(run-at-time 0.01 nil (lambda () (respond (list 1 2)))) 'ignored")
                    (async . t)))
                 "```emacs-lisp\n(1 2)\n```"))
  ;; Only the first call of respond counts
  (should (equal (emcp-tests--eval-text
                  '((code . "(respond \"first\") (respond \"second\")") (async . t)))
                 "```emacs-lisp\nfirst\n```"))
  ;; max_chars applies to the response
  (should (string-prefix-p "```emacs-lisp\naaa\n```\n[Truncated"
                           (emcp-tests--eval-text
                            '((code . "(respond (make-string 10 ?a))")
                              (async . t) (max_chars . 3)))))
  ;; Errors before respond still end the call
  (should (equal (emcp-tests--eval-text '((code . "(car 1)") (async . t)))
                 "Lisp error (wrong-type-argument): Wrong type argument: listp, 1"))
  ;; respond does not exist in synchronous calls
  (should (string-prefix-p "Lisp error (void-function)"
                           (emcp-tests--eval-text '((code . "(respond 1)"))))))

;;; Printing

(cl-defstruct emcp-tests--point x y)

(defun emcp-tests--print (value &optional max-chars)
  "Return the text of VALUE as printed by the eval tool with MAX-CHARS."
  (car (emcp-tools-eval--print value max-chars)))

(ert-deftest emcp-tests-eval-print ()
  (should (equal (emcp-tests--print "plain") "plain"))
  ;; Text properties are dropped, unless the agent prints them itself
  (should (equal (emcp-tests--print (propertize "ab" 'face 'bold)) "ab"))
  (should (equal (emcp-tests--print (list (propertize "ab" 'face 'bold)))
                 "(\"ab\")"))
  (should (equal (emcp-tests--print (prin1-to-string (propertize "ab" 'face 'bold)))
                 "#(\"ab\" 0 2 (face bold))"))
  (should (equal (emcp-tests--print (make-emcp-tests--point :x 1 :y 2))
                 "#s(emcp-tests--point :x 1 :y 2)"))
  (should (string-prefix-p "#f(compiled-function (x)"
                           (emcp-tests--print (byte-compile (lambda (x) (1+ x))))))
  (let ((table (make-hash-table :test #'equal)))
    (puthash "k" '(1 2) table)
    (should (equal (emcp-tests--print (list table))
                   "(#s(hash-table test equal data (\"k\" (1 2))))")))
  ;; Cycles and shared structure are labelled, also inside hash tables
  (let ((cycle (list 1 2))
        (table (make-hash-table)))
    (setcdr (cdr cycle) cycle)
    (puthash 'k cycle table)
    (should (equal (emcp-tests--print cycle) "#1=(1 2 . #1#)"))
    (should (equal (emcp-tests--print table)
                   "#s(hash-table test eql data (k #1=(1 2 . #1#)))")))
  (let ((shared (list 1 2)))
    (should (equal (emcp-tests--print (list shared shared)) "(#1=(1 2) #1#)")))
  (let ((table (make-hash-table)))
    (puthash 'self table table)
    (should (equal (emcp-tests--print table) "#1=#s(hash-table test eql data (self #1#))")))
  (should (equal (emcp-tests--print '("a\nb\rc")) "(\"a\\nb\\15c\")")))

(ert-deftest emcp-tests-eval-print-limit ()
  ;; Strings know their full length
  (should (equal (emcp-tools-eval--print "abcdef" 4) '("abcd" . 6)))
  (should (equal (emcp-tools-eval--print "abcd" 4) '("abcd")))
  (should (equal (emcp-tools-eval--print "abcdef" 0) '("abcdef")))
  ;; Other values stop printing at the limit
  (should (equal (emcp-tools-eval--print '(1 2 3) 4) '("(1 2" . t)))
  (should (equal (emcp-tools-eval--print '(1 2 3) 7) '("(1 2 3)")))
  ;; Printing a long list costs only what is shown
  (let ((long (number-sequence 1 1000000)))
    (should (< (car (benchmark-run 1 (emcp-tools-eval--print long 100))) 2))))

(defvar emcp-tests--probe nil
  "Scratch variable used by the eval tool's `progn'-wrap test.")

(ert-deftest emcp-tests-eval-tool-progn-wrap ()
  ;; Multiple top-level forms: result is the value of the last.
  (let ((emcp-tools-eval-default-policy t)
        (emcp-tests--probe nil))
    (emcp-test-with-tool-response response 'emcp-tools-eval
                                  '((code . "(setq emcp-tests--probe 1) (1+ emcp-tests--probe)"))
      (let ((text (alist-get 'text (aref (alist-get 'content
                                                    (alist-get 'result response)) 0))))
        (should (equal text "```emacs-lisp\n2\n```"))
        (should (= emcp-tests--probe 1))))))

;;; Context

(ert-deftest emcp-tests-eval-user-window-skips-confirm-buffers ()
  ;; A selected confirmation buffer's window is not the user's window
  (save-window-excursion
    (with-temp-buffer
      (delete-other-windows)
      (set-window-buffer (selected-window) (current-buffer))
      (let ((origin (selected-window))
            (other (split-window))
            (confirm (generate-new-buffer "*EMCP confirm test*")))
        (unwind-protect
            (progn
              (with-current-buffer confirm (emcp-confirm-mode))
              (set-window-buffer other confirm)
              (select-window other)
              (should (eq (emcp-tools-eval--user-window) origin)))
          (kill-buffer confirm))))))

(ert-deftest emcp-tests-eval-runs-in-request-context ()
  ;; The code runs in the window and buffer from when the request arrived,
  ;; and the user's selection stays as it is
  (let ((emcp-tests--probe nil))
    (save-window-excursion
      (with-temp-buffer
        (delete-other-windows)
        (set-window-buffer (selected-window) (current-buffer))
        (let ((origin (selected-window))
              (origin-buffer (current-buffer))
              (other (split-window)))
          (select-window other)
          (with-temp-buffer
            (set-window-buffer other (current-buffer))
            (emcp-tools-eval--eval-form
             '(setq emcp-tests--probe (list (selected-window) (current-buffer)))
             origin origin-buffer nil nil #'ignore)
            (should (equal emcp-tests--probe (list origin origin-buffer)))
            (should (eq (selected-window) other))))))))

;;; Cancellation

(ert-deftest emcp-tests-eval-tool-client-disconnect ()
  "A client disconnect dismisses the open confirmation buffer unevaluated."
  (let ((emcp-tools-eval-default-policy 'ask)
        (emcp-confirm-notify-function nil)
        (emcp-tests--probe nil)
        (confirm-buffer nil))
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buffer &rest _) (setq confirm-buffer buffer))))
      (emcp-test-with-http-server server (emcp--server-build :tools '(emcp-tools-eval))
        (emcp-test-with-http-connection conn server
          (emcp-test-http-request
           conn 'POST (emcp-test-make-request
                       "tools/call"
                       '((name . "eval")
                         (arguments . ((code . "(setq emcp-tests--probe t)"))))))
          (should (buffer-live-p confirm-buffer))
          (delete-process conn)
          (emcp-test-wait-for (not (buffer-live-p confirm-buffer)))
          (should-not emcp-tests--probe))))))

(provide 'emcp-tools-eval-tests)
;;; emcp-tools-eval-tests.el ends here
