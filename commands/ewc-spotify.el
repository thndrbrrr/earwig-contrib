;;; ewc-spotify.el --- Spotify playback by voice (macOS)  -*- lexical-binding: t; -*-

;;; Commentary:

;; Spotify, by voice, with its AppleScript:
;;
;;   spotify                        start Spotify, or bring it to the front
;;   next [track | song]            previous [track | song]
;;   play [music]                   pause [music]
;;
;; Playback commands only act when Spotify is running; it isn't started
;; for them.  "previous" goes to the start of the track a few seconds in,
;; as Spotify's own does.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'ewc-macos)

(defun ewc-spotify (command)
  "Have Spotify do COMMAND, as its AppleScript says it: \"next track\", \"pause\".
Only if it's running; it isn't started for it."
  (if (not (ewc-macos-app-running-p "Spotify"))
      (message "Spotify isn't running")
    (ewc-macos-osascript (format "tell application \"Spotify\" to %s" command))
    (message "Spotify: %s" command)))

(phony-defun ewc-say-spotify "spotify"
  "Start Spotify, or bring it to the front."
  (do-applescript "tell application \"Spotify\" to activate"))

(phony-defun ewc-say-spotify-next ("next" (? (| "track" "song")))
  "Spotify: next track."
  (ewc-spotify "next track"))

(phony-defun ewc-say-spotify-previous ("previous" (? (| "track" "song")))
  "Spotify: previous track (the start of this one, a few seconds in)."
  (ewc-spotify "previous track"))

(phony-defun ewc-say-spotify-play ("play" (? "music"))
  "Spotify: play."
  (ewc-spotify "play"))

(phony-defun ewc-say-spotify-pause ("pause" (? "music"))
  "Spotify: pause."
  (ewc-spotify "pause"))

(provide 'ewc-spotify)
;;; ewc-spotify.el ends here
