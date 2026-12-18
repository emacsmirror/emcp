;;; emcp-screenshot.el --- Frame screenshot primitives for EMCP -*- lexical-binding: t -*-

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

;; Capture Emacs frames as PNG bytes and expose them via the
;; `emcp-tools-screenshot' tool and the `emcp-prompt-screenshot'
;; prompt.
;;
;; `emcp-screenshot-function' selects how frames are captured.
;; `x-export-frames' only exists in X11 builds with Cairo and in PGTK
;; builds.  On `--with-ns' Emacs, `emcp-screenshot-macos' captures the
;; frame's window with `CGWindowListCreateImage' via JXA.  Unlike
;; `screencapture -l' and ScreenCaptureKit, it also captures a native
;; fullscreen frame in an inactive Space.  Apple deprecated it in
;; macOS 14, so `screencapture -l' remains as a fallback.  There is
;; deliberately no fallback to `screencapture -R <rect>', because the
;; rectangle would show whatever else is on screen and leak it to the
;; agent.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(require 'emcp-core)

(declare-function x-export-frames "xfns.c")

(defconst emcp-screenshot--macos-script
  "ObjC.import('CoreGraphics');
ObjC.import('AppKit');
function run([pid, title, path]) {
  const windows = ObjC.castRefToObject(
    $.CGWindowListCopyWindowInfo($.kCGWindowListOptionAll, 0));
  for (let i = 0; i < windows.count; i++) {
    const w = windows.objectAtIndex(i);
    const name = w.objectForKey('kCGWindowName');
    if (w.objectForKey('kCGWindowOwnerPID').intValue !== Number(pid)
        || !name || ObjC.unwrap(name) !== title) continue;
    const id = w.objectForKey('kCGWindowNumber').intValue;
    try {
      const image = $.CGWindowListCreateImage(
        $.CGRectNull, $.kCGWindowListOptionIncludingWindow, id,
        $.kCGWindowImageBoundsIgnoreFraming | $.kCGWindowImageBestResolution);
      if (Number($.CGImageGetWidth(image)) > 0) {
        $.NSBitmapImageRep.alloc.initWithCGImage(image)
          .representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $())
          .writeToFileAtomically(path, true);
      }
    } catch (e) {}
    return String(id);
  }
  return '';
}"
  "JXA script that captures the window of Emacs process PID titled TITLE.

It writes the PNG to PATH and prints the window's CGWindowID, so that the
caller can fall back to `screencapture -l' if the capture failed.  The
capture fails without stopping the script if a future macOS removes
`CGWindowListCreateImage'.")

(defun emcp-screenshot--read-png (file)
  "Return the contents of FILE as unibyte string, or nil if it is empty."
  (when (> (file-attribute-size (file-attributes file)) 0)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun emcp-screenshot-macos (frame)
  "Return PNG bytes of FRAME's macOS window, or nil on failure.

Captures the window with `CGWindowListCreateImage' and falls back to
\"screencapture -l\".  Both capture only the window itself, even if it
is occluded, so no other screen content can leak.  The window is found by
its title, which is FRAME's name."
  (when-let* ((osascript (executable-find "osascript"))
              (tmp (make-temp-file "emcp-screenshot-" nil ".png")))
    (unwind-protect
        (with-temp-buffer
          (when (eq 0 (call-process osascript nil '(t nil) nil
                                    "-l" "JavaScript"
                                    "-e" emcp-screenshot--macos-script
                                    (number-to-string (emacs-pid))
                                    (frame-parameter frame 'name)
                                    tmp))
            (or (emcp-screenshot--read-png tmp)
                (when-let* ((id (string-trim (buffer-string)))
                            ((string-match-p "\\`[0-9]+\\'" id))
                            (screencapture (executable-find "screencapture"))
                            ((eq 0 (call-process screencapture nil nil nil
                                                 "-x" "-o" "-t" "png"
                                                 (concat "-l" id) tmp))))
                  (emcp-screenshot--read-png tmp)))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(defun emcp-screenshot-cairo (frame)
  "Return PNG bytes of FRAME via `x-export-frames'.

It exists in X11 builds with Cairo and in PGTK builds."
  (x-export-frames frame 'png))

(defcustom emcp-screenshot-function
  (cond ((fboundp 'x-export-frames) #'emcp-screenshot-cairo)
        ((featurep 'ns) #'emcp-screenshot-macos))
  "Function that captures a frame for the screenshot tool and prompt.

It is called with a visible, graphical frame and returns the frame's
screenshot as a unibyte string of PNG bytes, or nil if it cannot capture
the frame.

The default depends on the Emacs build.  If there is no built-in backend
for the build, it is nil, which disables screenshots,"
  :group 'emcp
  :type '(choice (const :tag "Disabled" nil)
                 (function-item emcp-screenshot-cairo)
                 (function-item emcp-screenshot-macos)
                 (function :tag "Custom function")))

(defun emcp-screenshot--capture-frames ()
  "Return PNG bytes of all visible, graphical frames that could be captured."
  (cl-loop for frame in (frame-list)
           for png = (and (frame-visible-p frame)
                          (display-graphic-p frame)
                          (funcall emcp-screenshot-function frame))
           when png collect png))

(emcp-deftool emcp-tools-screenshot ()
  "View screenshots of all visible Emacs frames."
  :name "screenshot"
  :title "Take Screenshot"
  :summary "Screenshots of all visible frames"
  :annotations (:read-only t :open-world nil)
  (if emcp-screenshot-function
      (if-let* ((blocks (cl-loop for png in (emcp-screenshot--capture-frames)
                                 collect `((type . "image")
                                           (data . ,(base64-encode-string png t))
                                           (mimeType . "image/png")))))
          `((content . ,(vconcat blocks)))
        '((content . [((type . "text")
                       (text . "No visible frame could be captured."))])
          (isError . t)))
    '((content . [((type . "text")
                   (text . "Screenshots are unavailable in this Emacs"))])
      (isError . t))))

(emcp-defprompt emcp-prompt-screenshot ()
  "Share screenshots of all visible Emacs frames."
  :name "screenshot"
  :title "Screenshot"
  (let* ((captures (when emcp-screenshot-function (emcp-screenshot--capture-frames)))
         (n (length captures))
         (messages
          (list `((role . "user")
                  (content . ((type . "text")
                              (text . ,(if emcp-screenshot-function
                                           (format "This is what I see in Emacs: (%d %s)"
                                                   n (if (= n 1) "frame" "frames"))
                                         "Screenshots are unavailable in this Emacs"))))))))
    (cl-loop for png in captures
             for i from 1
             do (when (> n 1)
                  (push `((role . "user")
                          (content . ((type . "text")
                                      (text . ,(format "Frame %d" i)))))
                        messages))
             (push `((role . "user")
                     (content . ((type . "image")
                                 (data . ,(base64-encode-string png t))
                                 (mimeType . "image/png"))))
                   messages))
    `((messages . ,(vconcat (nreverse messages))))))

(provide 'emcp-screenshot)
;;; emcp-screenshot.el ends here
