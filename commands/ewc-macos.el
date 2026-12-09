;;; ewc-macos.el --- macOS: the app in front, Finder and the screen, by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Voice commands for macOS, said while Emacs or another app is in
;; front:
;;
;;   scroll down | scroll up    the app in front, with Page Down / Page Up
;;                              (Emacs itself when it's in front; this
;;                              takes over Earwig's "scroll")
;;   lock screen                as Control-Command-Q does
;;   finder                     the buffer's directory in Finder
;;
;; Also the helpers ewc-spotify.el and ewc-macos-capture.el use: running
;; AppleScript and JavaScript for Automation with osascript, the app in
;; front, and sending keystrokes to it.
;;
;; Keystrokes (scrolling, locking, copying the selection) need Emacs
;; allowed in System Settings > Privacy & Security > Accessibility.
;; They're sent with `do-applescript', from Emacs itself: sent by
;; osascript, macOS wants osascript allowed instead, which would let any
;; script do it.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'subr-x)

(declare-function dired-current-directory "dired" (&optional localp))

(defun ewc-macos-osascript (script &rest args)
  "Run AppleScript SCRIPT with osascript, ARGS for its `on run argv'; return its output.
Trimmed; signal a `user-error' with osascript's message when it fails."
  (ewc-macos--osascript "AppleScript" script args))

(defun ewc-macos-osascript-js (script &rest args)
  "Run JavaScript SCRIPT with osascript, ARGS for its `run(argv)'; return its output.
As for `ewc-macos-osascript'."
  (ewc-macos--osascript "JavaScript" script args))

(defun ewc-macos--osascript (language script args)
  "Run SCRIPT in LANGUAGE with osascript, with ARGS, as `ewc-macos-osascript' says."
  (with-temp-buffer
    (let* ((coding-system-for-read 'utf-8)
           (coding-system-for-write 'utf-8)
           (status (apply #'call-process "osascript" nil t nil "-l" language "-e" script args))
           (output (string-trim (buffer-string))))
      (if (eq status 0)
          output
        (user-error "AppleScript failed: %s" output)))))

(defun ewc-macos-front-app ()
  "Return the name of the app in front, as \"Google Chrome\", or nil."
  (let ((info (with-temp-buffer
                (call-process "sh" nil t nil "-c" "lsappinfo info -only name \"$(lsappinfo front)\"")
                (buffer-string))))
    (and (string-match "=\"\\(.*\\)\"" info) (match-string 1 info))))

(defun ewc-macos-app-running-p (process)
  "Non-nil if an app whose process is called PROCESS, as \"Spotify\", is running."
  (eql 0 (call-process "pgrep" nil nil nil "-xq" process)))

(defun ewc-macos-keystroke (keystroke)
  "Send KEYSTROKE, System Events' words for it, to the app in front.
As \"key code 121\" or \"keystroke \\\"c\\\" using command down\"; with
`do-applescript', see the Commentary."
  (condition-case err
      (do-applescript (concat "tell application \"System Events\" to " keystroke))
    (error (user-error "Keystroke failed (Emacs allowed in Accessibility?): %s"
                       (error-message-string err)))))

(defun ewc-macos-scroll (direction)
  "Scroll DIRECTION, `down' or `up': Emacs, if it's in front.
Otherwise the app in front, with Page Down or Page Up."
  (if (equal (ewc-macos-front-app) "Emacs")
      (call-interactively (if (eq direction 'down) #'scroll-up-command #'scroll-down-command))
    (ewc-macos-keystroke (if (eq direction 'down) "key code 121" "key code 116"))))

(defun ewc-macos-lock-screen ()
  "Lock the screen, as Control-Command-Q does."
  (interactive)
  (ewc-macos-keystroke "keystroke \"q\" using {control down, command down}"))

(defun ewc-macos-open-in-finder ()
  "Show the current buffer's directory in Finder.
That's the file's directory, the directory Dired is listing, or else
`default-directory'."
  (interactive)
  (let ((dir (expand-file-name
              (or (and buffer-file-name (file-name-directory buffer-file-name))
                  (and (derived-mode-p 'dired-mode) (dired-current-directory))
                  default-directory
                  "~"))))
    (when (file-remote-p dir)
      (user-error "Cannot open remote directory in Finder: %s" dir))
    (let ((default-directory dir))
      (call-process "open" nil 0 nil "."))))

(phony-defun ewc-say-scroll ("scroll" (direction (| "down" "up")))
  "Scroll down | up: Emacs or the app in front."
  (ewc-macos-scroll (intern direction)))

(phony-defun ewc-say-lock-screen ("lock" (? "the") "screen")
  "Lock the screen."
  (ewc-macos-lock-screen))

(phony-defun ewc-say-finder "finder"
  "Show the buffer's directory in Finder."
  (ewc-macos-open-in-finder))

(provide 'ewc-macos)
;;; ewc-macos.el ends here
