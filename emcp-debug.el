;;; emcp-debug.el --- Debugging primitives for EMCP -*- lexical-binding: t -*-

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

;; The `emcp-prompt-debug' prompt asks the agent to debug what is
;; currently going wrong in Emacs.  It shares open backtraces,
;; warnings and the latest messages, so that the agent starts with the
;; same evidence that the user sees.

;;; Code:

(require 'seq)

(require 'emcp-core)

(defcustom emcp-debug-buffer-lines 50
  "Number of lines from the end of *Warnings* and *Messages* to include in /debug."
  :group 'emcp
  :type 'natnum)

(defun emcp-debug--buffer-section (buffer &optional lines)
  "Return the text of BUFFER wrapped in a named tag.

With LINES, include only the last LINES lines and omit the rest with a
note."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (if lines
            (progn (goto-char (point-max))
                   (skip-chars-backward "\n")
                   (forward-line (- 1 lines)))
          (goto-char (point-min)))
        (let ((omitted (count-lines (point-min) (point))))
          (format "<buffer name=%S>\n%s%s\n</buffer>"
                  (buffer-name buffer)
                  (if (> omitted 0)
                      (format "[Omitted %d earlier line%s.]\n"
                              omitted (if (= omitted 1) "" "s"))
                    "")
                  ;; Keep the indentation of the first line
                  (string-trim (buffer-substring-no-properties (point) (point-max))
                               "\n+")))))))

(emcp-defprompt emcp-prompt-debug
    ((problem "What went wrong, e.g. which command you ran and what you expected"
              :default nil))
  "Ask the agent to debug what is currently going wrong in Emacs.

The prompt shares all backtrace buffers, e.g. *Backtrace* from the
debugger, and the last `emcp-debug-buffer-lines' lines of *Warnings* and
*Messages*."
  :name "debug"
  :title "Debug Emacs"
  :description "Debug what is going wrong in Emacs with the open backtraces, warnings and latest messages."
  ;; debug.el switches *Backtrace* from `debugger-mode' to
  ;; `backtrace-mode' when the debugger exits and keeps the buffer, so
  ;; only `debugger-mode' buffers are current
  (let* ((active (match-buffers '(derived-mode . debugger-mode)))
         (earlier (seq-difference (match-buffers '(derived-mode . backtrace-mode)) active))
         (logs (seq-keep #'get-buffer (list "*Warnings*" messages-buffer-name)))
         (text (string-join
                `("Something is going wrong in my Emacs.  Find the root cause, explain it and propose a fix.  Ask me before you apply the fix."
                  ,@(when (and problem (not (string-blank-p problem)))
                      (list (concat "This is what I observe: " problem)))
                  ,(format "I use Emacs %s." emacs-version)
                  ,@(if active
                        (cons "These are the backtraces of the debugger that is currently active:"
                              (mapcar #'emcp-debug--buffer-section active))
                      (list "The debugger is not active."))
                  ,@(when earlier
                      (cons "These backtraces are from earlier and may be unrelated:"
                            (mapcar #'emcp-debug--buffer-section earlier)))
                  ,@(mapcar (lambda (buffer)
                              (emcp-debug--buffer-section buffer emcp-debug-buffer-lines))
                            logs))
                "\n\n")))
    `((messages . [((role . "user")
                    (content . ((type . "text")
                                (text . ,text))))]))))

(provide 'emcp-debug)
;;; emcp-debug.el ends here
