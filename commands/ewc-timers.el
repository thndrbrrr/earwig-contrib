;;; ewc-timers.el --- Kitchen timers, alarms and reminders by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Timers, alarms at a time of day, and reminders, by voice:
;;
;;   timer 3 minutes 20 seconds        set a timer called pasta for 8 minutes
;;   alarm 17:30                       set an alarm for half past five called tea
;;   remind me in 20 minutes to call Sam    remind me to stretch in an hour
;;   stop | silence | shut up | turn off the alarm   (silences what's ringing)
;;   cancel timer | cancel the pasta timer | cancel all timers
;;   list timers | list alarms | list reminders
;;   cancel reminder | cancel the reminder to call Sam | cancel all reminders
;;
;; A timer or alarm plays a sound over and over when it goes off, until
;; it's stopped (see `ewc-timer-sound-repeat').  A reminder shows its
;; text as a notification and says it, once.
;;
;; macOS: sounds are played with afplay, notifications shown with
;; osascript and reminders spoken with say.  Elsewhere, set
;; `ewc-timer-play-command', `ewc-timer-sound-file',
;; `ewc-alarm-sound-file' and `ewc-reminder-notify-function'.
;;
;; "stop" and the like only ever silence what's ringing, timer or alarm,
;; whatever it's called; "cancel" removes one that's set.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup ewc-timers nil
  "Kitchen timers, alarms and reminders by voice."
  :group 'earwig)

(defcustom ewc-timer-play-command '("afplay")
  "Program and arguments that play a sound file once; the file is added last.
afplay is macOS's; on Linux, \"paplay\" or (\"mpv\" \"--really-quiet\")."
  :type '(repeat string))

(defcustom ewc-timer-sound-file "/System/Library/Sounds/Hero.aiff"
  "Sound file a timer plays, over and over, when it's done.
Anything `ewc-timer-play-command' can play; macOS's own sounds are in
/System/Library/Sounds."
  :type 'file)

(defcustom ewc-timer-sound-repeat nil
  "How many times a timer plays `ewc-timer-sound-file'; nil is until stopped."
  :type '(choice (const :tag "Until stopped" nil) integer))

(defcustom ewc-alarm-sound-file "/System/Library/Sounds/Blow.aiff"
  "Sound file an alarm plays, over and over, at its time.
As for `ewc-timer-sound-file'."
  :type 'file)

(defcustom ewc-alarm-sound-repeat nil
  "How many times an alarm plays `ewc-alarm-sound-file'; nil is until stopped."
  :type '(choice (const :tag "Until stopped" nil) integer))

(defcustom ewc-reminder-notify-function #'ewc-reminder-notify-macos
  "Function called with a reminder's text when it's due, to show and say it."
  :type 'function)

(defvar ewc-timer--timers nil
  "Timers, alarms and reminders that haven't gone off yet, the latest first.
Each is a plist: :kind (`timer', `alarm' or `reminder'), :timer, the
Emacs timer, :name, a string or nil, :description, as \"3 minutes\" or
\"17:30\", and :end, the time it goes off.")

(defvar ewc-timer--ringing nil
  "Timers and alarms that are ringing, as plists.
:what (\"Timer\" or \"Alarm\"), :label, as `ewc-timer--label' makes it,
:file, the sound, :remaining, times still to play, nil for until it's
stopped, and :process, playing the sound.")

;;;; Ringing

(defun ewc-timer--sound-file (kind)
  "Return the sound file of KIND, `timer' or `alarm', or signal an error."
  (let ((file (expand-file-name (if (eq kind 'alarm) ewc-alarm-sound-file
                                  ewc-timer-sound-file))))
    (unless (file-readable-p file)
      (user-error "No %s sound file: %s" kind file))
    file))

(defun ewc-timer--what (kind)
  "Return KIND, `timer', `alarm' or `reminder', as said in messages."
  (pcase kind ('alarm "Alarm") ('reminder "Reminder") (_ "Timer")))

(defun ewc-timer--label (entry)
  "Return ENTRY of `ewc-timer--timers' as e.g. \"pasta (5 minutes)\"."
  (let ((name (plist-get entry :name))
        (description (plist-get entry :description)))
    (if name (format "%s (%s)" name description) description)))

(defun ewc-timer--clean-name (name)
  "Return NAME, as given or said, trimmed; nil when there's none."
  (when name
    (let ((name (string-trim (replace-regexp-in-string "[.?!,;:]+\\'" "" name))))
      (unless (string-empty-p name) name))))

(defun ewc-timer--name-key (name)
  "Return NAME for comparing: lowercase, without \"the\" and punctuation."
  (let ((key (downcase (string-trim (replace-regexp-in-string "[[:punct:]]+" " " name)))))
    (string-trim (replace-regexp-in-string " +" " " (string-remove-prefix "the " key)))))

(defun ewc-timer--ring (ringing)
  "Play the sound once for RINGING, and again when it ends, as long as it rings."
  (plist-put ringing :process
             (make-process :name "ewc-timer-sound"
                           :command (append ewc-timer-play-command
                                            (list (plist-get ringing :file)))
                           :noquery t
                           :sentinel (lambda (process _event)
                                       (ewc-timer--rang ringing process)))))

(defun ewc-timer--rang (ringing process)
  "Ring RINGING again when PROCESS, its sound, ends; at the last time, it's done.
With no :remaining, it rings until it's stopped; one that was stopped
isn't in `ewc-timer--ringing' anymore."
  (when (and (memq ringing ewc-timer--ringing)
             (memq (process-status process) '(exit signal)))
    (let ((what (plist-get ringing :what))
          (label (plist-get ringing :label))
          (remaining (plist-get ringing :remaining)))
      (when remaining
        (plist-put ringing :remaining (setq remaining (1- remaining))))
      (cond ((/= (process-exit-status process) 0)
             (setq ewc-timer--ringing (delq ringing ewc-timer--ringing))
             (message "%s sound failed: %s exited with %d (%s)"
                      what (car ewc-timer-play-command)
                      (process-exit-status process) label))
            ((or (null remaining) (> remaining 0))
             (ewc-timer--ring ringing))
            (t
             (setq ewc-timer--ringing (delq ringing ewc-timer--ringing))
             (message "%s done: %s" what label))))))

(defun ewc-timer-stop-alarm ()
  "Silence the timers and alarms that are ringing.
When none is, just say so; nothing that's set is cancelled."
  (interactive)
  (if (null ewc-timer--ringing)
      (message "Nothing ringing")
    (let ((ringing ewc-timer--ringing))
      ;; Forgotten first, so their sentinels don't ring them again
      (setq ewc-timer--ringing nil)
      (dolist (each ringing)
        (when-let* ((process (plist-get each :process)))
          (delete-process process)))
      (message "Stopped: %s"
               (mapconcat (lambda (each)
                            (format "%s %s" (downcase (plist-get each :what))
                                    (plist-get each :label)))
                          ringing ", ")))))

(defun ewc-timer--describe (seconds)
  "Return SECONDS as e.g. \"3 minutes 20 seconds\"."
  (let ((parts (cl-loop for (unit . size) in '(("hour" . 3600) ("minute" . 60) ("second" . 1))
                        for n = (/ seconds size)
                        do (setq seconds (% seconds size))
                        when (> n 0)
                        collect (format "%d %s%s" n unit (if (= n 1) "" "s")))))
    (if parts (string-join parts " ") "0 seconds")))

(defun ewc-timer--clock (seconds)
  "Return SECONDS as a clock, \"1:05:09\" or \"5:09\"."
  (let ((seconds (max 0 (round seconds))))
    (if (>= seconds 3600)
        (format "%d:%02d:%02d" (/ seconds 3600) (% (/ seconds 60) 60) (% seconds 60))
      (format "%d:%02d" (/ seconds 60) (% seconds 60)))))

(defun ewc-timer--done (entry)
  "Forget ENTRY of `ewc-timer--timers', which went off, and ring it.
It rings until it's stopped, or `ewc-timer-sound-repeat' or
`ewc-alarm-sound-repeat' times when that's a number; then \"done\" is
said."
  (let* ((kind (plist-get entry :kind))
         (what (ewc-timer--what kind))
         (ringing (list :what what :label (ewc-timer--label entry) :file nil
                        :remaining (if (eq kind 'alarm) ewc-alarm-sound-repeat
                                     ewc-timer-sound-repeat)
                        :process nil)))
    (setq ewc-timer--timers (delq entry ewc-timer--timers))
    (push ringing ewc-timer--ringing)
    (condition-case err
        (progn
          (plist-put ringing :file (ewc-timer--sound-file kind))
          (ewc-timer--ring ringing))
      (error (setq ewc-timer--ringing (delq ringing ewc-timer--ringing))
             (message "%s sound failed: %s (%s)"
                      what (error-message-string err) (plist-get ringing :label))))
    (when (plist-get ringing :process)
      (message "%s ringing: %s (\"stop alarm\" or M-x ewc-timer-stop-alarm)"
               what (plist-get ringing :label)))))

(defun ewc-timer--add (kind when name description &optional done)
  "Add a timer or alarm, KIND, that goes off at WHEN, a time, and return it.
NAME and DESCRIPTION are as for `ewc-timer--timers'.  DONE is called
with the entry when it goes off, instead of `ewc-timer--done'; it should
remove the entry from `ewc-timer--timers'."
  (unless (eq kind 'reminder)           ; No sound, no timer
    (ewc-timer--sound-file kind))
  (let ((entry (list :kind kind :timer nil :name (ewc-timer--clean-name name)
                     :description description :end when)))
    ;; The timer needs its entry, to know which one went off
    (plist-put entry :timer (run-at-time when nil (or done #'ewc-timer--done) entry))
    (push entry ewc-timer--timers)
    entry))

(defun ewc-timer--read-name ()
  "Read an optional name for a timer or alarm; nil for none."
  (ewc-timer--clean-name (read-string "Name (optional): ")))

;;;; Timers

(defun ewc-timer--seconds (duration)
  "Return DURATION, as for `ewc-timer-start', in whole seconds, or signal an error."
  (let ((seconds (round (cond ((numberp duration) duration)
                              ((string-match-p "\\`[ \t]*[0-9.]+[ \t]*\\'" duration)
                               (* 60 (string-to-number duration)))
                              (t (or (timer-duration duration)
                                     (user-error "Not a duration: %s" duration)))))))
    (when (<= seconds 0)
      (user-error "Not a duration: %s" duration))
    seconds))

(defun ewc-timer-start (duration &optional name)
  "Start a timer that rings after DURATION, called NAME if non-nil.
It plays `ewc-timer-sound-file', see `ewc-timer-sound-repeat'.  DURATION
is seconds, or a string like \"3 min 20 sec\" or \"90 seconds\", as for
`timer-duration'; a bare number is minutes."
  (interactive (list (read-string "Timer for (e.g. 3 min 20 sec): ")
                     (ewc-timer--read-name)))
  (let* ((seconds (ewc-timer--seconds duration))
         (entry (ewc-timer--add 'timer (time-add nil seconds) name
                                (ewc-timer--describe seconds))))
    (message "Timer set: %s" (ewc-timer--label entry))))

;;;; Reminders: like a timer, but shown and said once instead of ringing

(defun ewc-reminder-notify-macos (text)
  "Show TEXT as a macOS notification, and say it with `say'."
  (condition-case err
      (with-temp-buffer
        (unless (eq 0 (call-process "osascript" nil t nil "-e" "on run argv
  display notification (item 1 of argv) with title \"Reminder\" sound name \"Glass\"
end run" text))
          (error "%s" (string-trim (buffer-string)))))
    (error (message "Reminder notification failed: %s" (error-message-string err))))
  (make-process :name "ewc-reminder-say" :command (list "say" text) :noquery t))

(defun ewc-reminder-set (duration text)
  "Remind of TEXT after DURATION, as for `ewc-timer-start'.
It's shown and said by `ewc-reminder-notify-function'."
  (interactive (list (read-string "Remind in (e.g. 20 min): ")
                     (read-string "Remind of: ")))
  (let* ((text (or (ewc-timer--clean-name text) (user-error "Nothing to remind of")))
         (seconds (ewc-timer--seconds duration))
         (entry (ewc-timer--add 'reminder (time-add nil seconds) text
                                (ewc-timer--describe seconds) #'ewc-reminder--done)))
    (message "Reminder set: %s" (ewc-timer--label entry))))

(defun ewc-reminder--done (entry)
  "Forget ENTRY of `ewc-timer--timers', a reminder, and show and say its text."
  (setq ewc-timer--timers (delq entry ewc-timer--timers))
  (let ((text (plist-get entry :name)))
    (message "Reminder: %s" text)
    (funcall ewc-reminder-notify-function text)))

;;;; Alarms, at a time of day

(defun ewc-alarm--minutes (text)
  "Return the minutes TEXT says, as \"quarter\", \"half\", \"20\", \"ten minutes\"."
  (let ((text (string-trim (replace-regexp-in-string
                            "\\`a \\| minutes?\\'" "" text))))
    (pcase text
      ("quarter" 15)
      ("half" 30)
      (_ (ewc-alarm--number text)))))

(defun ewc-alarm--number (text)
  "Return the whole number TEXT says, in digits or words, or nil.
Numbers said one after another make one: \"five thirty\" is 530."
  (if (string-match-p "\\`[0-9]+\\'" text)
      (string-to-number text)
    (earwig-parse-number text t t)))

(defun ewc-alarm--parse-time (text)
  "Return the time of day TEXT says, as (HOUR MINUTE HALF), or signal an error.
HALF is `am', `pm' or nil when TEXT doesn't say.  Understands e.g.
\"17:30\", \"5:30 pm\", \"5.30\", \"5pm\", \"5 o'clock\", \"five thirty\",
\"half past five\", \"quarter to six\", \"7 in the morning\", \"noon\"
and \"midnight\"; spoken \"5:30\" arrives as \"5 30\"."
  (let* ((case-fold-search t)
         (said text)
         (text (downcase (string-trim text)))
         half hour minute)
    (setq text (replace-regexp-in-string "\\([0-9]\\)[:.h]\\([0-9][0-9]\\)" "\\1 \\2" text))
    (setq text (replace-regexp-in-string "\\b\\([ap]\\)\\.? ?m\\b\\.?" "\\1m" text))
    (setq text (replace-regexp-in-string "\\([0-9]\\)\\([ap]m\\)" "\\1 \\2" text))
    (setq text (replace-regexp-in-string "[-,]" " " text))
    (setq text (replace-regexp-in-string
                " *\\(?:o'clock\\|o clock\\|oclock\\|sharp\\|hours\\)\\b" "" text))
    (cond ((string-match " *\\(?:\\bam\\|in the morning\\)\\'" text)
           (setq half 'am text (substring text 0 (match-beginning 0))))
          ((string-match " *\\(?:\\bpm\\|in the \\(?:afternoon\\|evening\\)\\|tonight\\)\\'" text)
           (setq half 'pm text (substring text 0 (match-beginning 0)))))
    (setq text (string-trim (replace-regexp-in-string " +" " " text)))
    (cond
     ;; Noon is 12 pm, so it isn't taken for midnight
     ((member text '("noon" "midday")) (setq hour 12 minute 0 half 'pm))
     ((equal text "midnight") (setq hour 0 minute 0 half nil))
     ((string-match "\\`\\(.+\\) \\(past\\|after\\|to\\|before\\|till\\|til\\)\\(?: the hour of\\)? \\(.+\\)\\'"
                    text)
      (let* ((minutes (ewc-alarm--minutes (match-string 1 text)))
             (to (member (match-string 2 text) '("to" "before" "till" "til")))
             (of-text (match-string 3 text))
             (of (pcase of-text
                   ((or "noon" "midday") (setq half 'pm) 12)
                   ("midnight" (setq half nil) 0)
                   (_ (ewc-alarm--number of-text)))))
        (when (and minutes of (< 0 minutes 60) (<= 0 of 24))
          (setq hour (if to (mod (1- of) 24) of)
                minute (if to (- 60 minutes) minutes))
          (when (and to (eq half 'pm) (= hour 11))
            (setq half 'am)))))         ; "Ten to noon"
     ;; As "17:30" arrives, digits for hours and minutes
     ((string-match "\\`\\([0-9]\\{1,2\\}\\) \\([0-9]\\{2\\}\\)\\'" text)
      (setq hour (string-to-number (match-string 1 text))
            minute (string-to-number (match-string 2 text))))
     (t
      (let ((n (ewc-alarm--number text)))
        (cond ((null n))
              ((<= n 24) (setq hour (% n 24) minute 0))
              ((and (<= 100 n 2400) (< (% n 100) 60))
               (setq hour (% (/ n 100) 24) minute (% n 100)))))))
    (unless (and hour minute (<= 0 hour 23) (<= 0 minute 59)
                 (or (null half) (<= 1 hour 12)))
      (user-error "Not a time of day: %s" said))
    (list hour minute half)))

(defun ewc-alarm--next (hour minute half)
  "Return the next time it's HOUR:MINUTE, HALF `am', `pm' or nil.
With no HALF, 1 to 12 o'clock is whichever comes first, morning or
afternoon: at 14:00, \"5:30\" is 17:30."
  (let* ((now (decode-time))
         (hours (cond ((eq half 'am) (list (% hour 12)))
                      ((eq half 'pm) (list (+ 12 (% hour 12))))
                      ((<= 1 hour 12) (list (% hour 12) (+ 12 (% hour 12))))
                      (t (list hour)))))
    (car (sort (cl-loop for h in hours
                        append (cl-loop for day in '(0 1)
                                        for time = (encode-time
                                                    (list 0 minute h
                                                          (+ (decoded-time-day now) day)
                                                          (decoded-time-month now)
                                                          (decoded-time-year now)
                                                          nil -1 nil))
                                        when (time-less-p nil time)
                                        collect time))
               #'time-less-p))))

(defun ewc-alarm-set (time &optional name)
  "Set an alarm that rings at TIME, the next time it's that time of day.
Name it NAME if non-nil.  TIME is a string as for
`ewc-alarm--parse-time': \"17:30\", \"5:30 pm\", \"half past five\"...
It plays `ewc-alarm-sound-file', see `ewc-alarm-sound-repeat'."
  (interactive (list (read-string "Alarm at (e.g. 17:30, 5:30 pm): ")
                     (ewc-timer--read-name)))
  (let* ((when (apply #'ewc-alarm--next (ewc-alarm--parse-time time)))
         (tomorrow (/= (decoded-time-day (decode-time when))
                       (decoded-time-day (decode-time))))
         (entry (ewc-timer--add 'alarm when name
                                (concat (format-time-string "%H:%M" when)
                                        (if tomorrow " tomorrow" "")))))
    (message "Alarm set: %s, in %s" (ewc-timer--label entry)
             (ewc-timer--clock (float-time (time-subtract when nil))))))

;;;; Cancelling and listing

(defun ewc-timer--of-kind (kind)
  "Return the entries of `ewc-timer--timers' of KIND, the latest first."
  (seq-filter (lambda (entry) (eq (plist-get entry :kind) kind)) ewc-timer--timers))

(defun ewc-timer--named (kind name)
  "Return the entries of KIND called NAME, or signal an error.
Ones called just that come first; else ones whose name has NAME in it,
which must be one only."
  (let* ((key (ewc-timer--name-key name))
         (entries (seq-filter (lambda (entry) (plist-get entry :name))
                              (ewc-timer--of-kind kind)))
         (exact (seq-filter (lambda (entry)
                              (equal (ewc-timer--name-key (plist-get entry :name)) key))
                            entries))
         (partial (seq-filter (lambda (entry)
                                (string-search key (ewc-timer--name-key (plist-get entry :name))))
                              entries)))
    (cond (exact exact)
          ((null partial)
           (user-error "No %s called \"%s\"%s" (downcase (ewc-timer--what kind)) name
                       (if entries
                           (format "; there's %s"
                                   (mapconcat (lambda (entry) (plist-get entry :name))
                                              entries ", "))
                         "")))
          ((cdr partial)
           (user-error "Which %s? %s" (downcase (ewc-timer--what kind))
                       (mapconcat (lambda (entry) (plist-get entry :name)) partial ", ")))
          (t partial))))

(defun ewc-timer--cancel (kind &optional all name)
  "Cancel the latest timer, alarm or reminder of KIND; with ALL, all of them.
With NAME, the latest called that, see `ewc-timer--named'.  Without
NAME, when a timer or alarm is ringing, stop it instead, as
`ewc-timer-stop-alarm'; not for a reminder, which doesn't ring."
  (let ((what (ewc-timer--what kind)))
    (cond
     ((and ewc-timer--ringing (not name) (not (eq kind 'reminder)))
      (ewc-timer-stop-alarm))
     ((null (ewc-timer--of-kind kind))
      (user-error "No %s set" (downcase what)))
     (t
      (let ((cancelled (cond (all (ewc-timer--of-kind kind))
                             (name (list (car (ewc-timer--named kind name))))
                             (t (list (car (ewc-timer--of-kind kind)))))))
        (dolist (entry cancelled)
          (cancel-timer (plist-get entry :timer)))
        (setq ewc-timer--timers (seq-difference ewc-timer--timers cancelled #'eq))
        (message "Cancelled %s%s: %s" (downcase what) (if (cdr cancelled) "s" "")
                 (mapconcat #'ewc-timer--label cancelled ", ")))))))

(defun ewc-timer--list (kind)
  "Show the timers, alarms or reminders of KIND, the one going off first at the top."
  (let* ((what (ewc-timer--what kind))
         (entries (sort (copy-sequence (ewc-timer--of-kind kind))
                        (lambda (a b) (time-less-p (plist-get a :end) (plist-get b :end)))))
         (ringing (seq-filter (lambda (each) (equal (plist-get each :what) what))
                              ewc-timer--ringing))
         (lines (append
                 (mapcar (lambda (each) (format "  %s  ringing" (plist-get each :label)))
                         ringing)
                 (mapcar (lambda (entry)
                           (format "  %s  %s left" (ewc-timer--label entry)
                                   (ewc-timer--clock
                                    (float-time (time-subtract (plist-get entry :end) nil)))))
                         entries))))
    (if lines
        (message "%ss:\n%s" what (string-join lines "\n"))
      (message "No %ss set" (downcase what)))))

(defun ewc-timer-cancel (&optional all name)
  "Cancel the timer started last; with prefix argument ALL, all of them.
With NAME, the latest timer called that.  Without, when a timer or
alarm is ringing, stop it instead, as with `ewc-timer-stop-alarm'."
  (interactive "P")
  (ewc-timer--cancel 'timer all name))

(defun ewc-timer-list ()
  "Show the running timers and the time each has left."
  (interactive)
  (ewc-timer--list 'timer))

(defun ewc-alarm-cancel (&optional all name)
  "Cancel the alarm set last; with prefix argument ALL, all of them.
With NAME, the latest alarm called that.  Without, when a timer or
alarm is ringing, stop it instead, as with `ewc-timer-stop-alarm'."
  (interactive "P")
  (ewc-timer--cancel 'alarm all name))

(defun ewc-alarm-list ()
  "Show the alarms that are set and the time till each."
  (interactive)
  (ewc-timer--list 'alarm))

(defun ewc-reminder-cancel (&optional all name)
  "Cancel the reminder set last; with prefix argument ALL, all of them.
With NAME, the latest reminder called that."
  (interactive "P")
  (ewc-timer--cancel 'reminder all name))

(defun ewc-reminder-list ()
  "Show the reminders that are set and the time till each."
  (interactive)
  (ewc-timer--list 'reminder))

;;;; Voice commands

(phony-define-dictionary ewc--timer-unit
  "A unit of a spoken timer duration, as said."
  (mapcar (lambda (unit) (cons unit unit))
          '("hour" "hours" "minute" "minutes" "min" "mins" "second" "seconds" "sec" "secs")))

(phony-defun ewc--amount ((words (+ word)))
  "A number, as for `earwig-parse-number': digits or words, decimals too."
  :interactive nil
  (earwig-parse-number (string-join words " ")))

(phony-defun ewc--duration-part ((? "and") (amount (| ewc--amount "a" "an"))
                                 (unit ewc--timer-unit))
  "AMOUNT of UNIT, as \"3 minutes\"; \"a\" or \"an\" is one."
  :interactive nil
  (format "%s %s" (if (numberp amount) amount 1) unit))

;; A name for a timer or alarm, before its time ("called NAME") or
;; after it ("called NAME", "and then call it NAME")
(phony-defun ewc--name-before ((| "called" "named") (name earwig-text))
  "NAME of a timer or alarm, said before its time."
  :interactive nil
  name)

(phony-defun ewc--name-after ((? "and") (? "then")
                              (| "called" "named" "call it" "name it")
                              (name earwig-text))
  "NAME of a timer or alarm, said after its time."
  :interactive nil
  name)

(phony-defun ewc-say-timer ((? (| "set" "add" "start" "create") (? (| "a" "an")))
                            (? "new") "timer" (? (before ewc--name-before))
                            (? "for") (parts (+ ewc--duration-part))
                            (? (after ewc--name-after)))
  "Start a timer, optionally named.
[set a] timer [called NAME] [for] 3 minutes [20 seconds] [called NAME]."
  (ewc-timer-start (string-join parts " ") (or before after)))

(phony-defun ewc-say-stop-alarm
  ((| "stop" "stop it" "silence" "quiet" "be quiet" "shut up"
      (seq (| "stop" "silence" "quiet" "shut up") (? (| "the" "that" "this"))
           (| "alarm" "alarms" "timer" "timers" "ringing" "noise" "sound" "beeping"))
      (seq "turn off" (? (| "the" "that" "this")) (| "alarm" "alarms" "timer" "timers"))))
  "Silence the timers and alarms that are ringing.
stop [it] | silence | [be] quiet | shut up, or stop | silence | quiet |
shut up | turn off [the] alarm | timer | ringing | noise | sound | beeping."
  (ewc-timer-stop-alarm))

(phony-defun ewc-say-cancel-timer ((| "cancel" "delete" "remove") (? "the") "timer")
  "Cancel the latest timer; stops a ringing one."
  (ewc-timer-cancel))

(phony-defun ewc-say-cancel-named-timer
  ((| "cancel" "delete" "remove") (? "the")
   (| (seq "timer" (? (| "called" "named")) (name earwig-text))
      (seq (name2 earwig-text) "timer")))
  "Cancel the timer called NAME.
cancel [the] timer [called] NAME, cancel the NAME timer."
  (ewc-timer-cancel nil (or name name2)))

(phony-defun ewc-say-cancel-all-timers ((| "cancel" "delete" "remove") "all"
                                        (? "the") "timers")
  "Cancel all timers."
  (ewc-timer-cancel t))

(phony-defun ewc-say-list-timers ((| "list" "show") (? "me") (? "all") (? (| "the" "my"))
                                  (? (| "active" "running")) "timers")
  "Show the running timers and the time each has left."
  (ewc-timer-list))

;; Alarms.  Not "stop" to cancel one, that's for a ringing one.
(phony-defun ewc--clock-time ((words (+ word)))
  "A time of day, as for `ewc-alarm--parse-time': 17:30, 5:30 pm, half past five."
  :interactive nil
  ;; Checked here, so a reading where it's no time is ruled out
  (let ((time (string-join words " ")))
    (ewc-alarm--parse-time time)
    time))

(phony-defun ewc-say-alarm ((? (| "set" "add" "create") (? (| "a" "an")))
                            (? "new") "alarm" (? (before ewc--name-before))
                            (? (| "for" "at")) (time ewc--clock-time)
                            (? (after ewc--name-after)))
  "Set an alarm: [set an] alarm [called NAME] [for | at] 17:30 [called NAME]."
  (ewc-alarm-set time (or before after)))

(phony-defun ewc-say-cancel-alarm ((| "cancel" "delete" "remove") (? "the") "alarm")
  "Cancel the latest alarm; stops a ringing one."
  (ewc-alarm-cancel))

(phony-defun ewc-say-cancel-named-alarm
  ((| "cancel" "delete" "remove") (? "the")
   (| (seq "alarm" (? (| "called" "named")) (name earwig-text))
      (seq (name2 earwig-text) "alarm")))
  "Cancel the alarm called NAME.
cancel [the] alarm [called] NAME, cancel the NAME alarm."
  (ewc-alarm-cancel nil (or name name2)))

(phony-defun ewc-say-cancel-all-alarms ((| "cancel" "delete" "remove") "all"
                                        (? "the") "alarms")
  "Cancel all alarms."
  (ewc-alarm-cancel t))

(phony-defun ewc-say-list-alarms ((| "list" "show") (? "me") (? "all") (? (| "the" "my"))
                                  (? (| "active" "upcoming")) "alarms")
  "Show the alarms that are set and the time till each."
  (ewc-alarm-list))

;; Reminders
(phony-defun ewc-say-remind-in ("remind me"
                                (| (seq "in" (parts (+ ewc--duration-part))
                                        "to" (task earwig-text))
                                   (seq "to" (task2 earwig-text)
                                        "in" (parts2 (+ ewc--duration-part)))))
  "Remind of TASK after a while, with a notification and spoken.
remind me in 20 minutes to TASK, remind me to TASK in 20 minutes."
  (ewc-reminder-set (string-join (or parts parts2) " ") (or task task2)))

(phony-defun ewc-say-list-reminders ((| "list" "show") (? "me") (? "all") (? (| "the" "my"))
                                     (? (| "active" "upcoming")) "reminders")
  "Show the reminders that are set and the time till each."
  (ewc-reminder-list))

(phony-defun ewc-say-cancel-reminder ((| "cancel" "delete" "remove") (? "the") "reminder")
  "Cancel the latest reminder."
  (ewc-reminder-cancel))

(phony-defun ewc-say-cancel-named-reminder
  ((| "cancel" "delete" "remove") (? "the")
   (| (seq (| "reminder" "reminders") (? (| "called" "named" "to" "for")) (name earwig-text))
      (seq (name2 earwig-text) "reminder")))
  "Cancel the reminder called NAME.
cancel [the] reminder [called | to] NAME, cancel the NAME reminder."
  (ewc-reminder-cancel nil (or name name2)))

(phony-defun ewc-say-cancel-all-reminders ((| "cancel" "delete" "remove") (? "all")
                                           (? "the") "reminders")
  "Cancel all reminders: cancel [all] [the] reminders."
  (ewc-reminder-cancel t))

(provide 'ewc-timers)
;;; ewc-timers.el ends here
