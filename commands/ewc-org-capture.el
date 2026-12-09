;;; ewc-org-capture.el --- Org capture, GTD inbox and agenda by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Capturing to an Org inbox by voice, with what the entry gets said
;; after its text, and following up on the entry afterwards:
;;
;;   inbox call the dentist due Friday tagged phone
;;   add to inbox buy milk scheduled tomorrow priority A
;;   inbox                       (opens the capture buffer, dictating)
;;   remind me tomorrow to call the bank     (a TODO, scheduled)
;;   tag it health | schedule it for Monday | due Friday | urgent | refile it
;;   file it | discard it        (in the capture buffer)
;;   show capture | undo capture
;;   open agenda | toggle agenda
;;
;; What an entry gets, after its text and as many as you like:
;; "scheduled [for] WHEN", "due | by | deadline WHEN", "tagged [with] TAG
;; [and] TAG", "priority A | B | C", "urgent", "high | low priority",
;; "with [a] note TEXT", "with link" (a link to where you are), and
;; "open it" (to dictate into the capture buffer).  Tags are the ones in
;; use, said as words: "phone" is @PHONE, "to listen" to_listen.
;;
;; "schedule it", "due", "tag it", "priority" and "refile it" act on the
;; entry captured last, for `ewc-org-capture-follow-up-seconds' after
;; it, or else on the agenda item or the Org entry at point.
;;
;; Set `ewc-org-inbox-template' to the keys of your inbox's capture
;; template (in `org-capture-templates'), and `ewc-org-agenda-key' to
;; the agenda view "open agenda" opens.  "schedule" and "open agenda"
;; take over Earwig's own commands of those words.
;;
;; Dictating into the capture buffer uses Earwig's internal
;; `earwig--recording-p' and `earwig--toggle-recording', not
;; `earwig-dictate', whose tap-or-hold logic is for a key press.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'seq)
(require 'subr-x)

(defvar org-note-abort)
(defvar org-capture-mode)
(defvar org-capture-last-stored-marker)
(defvar org-capture-prepare-finalize-hook)
(defvar org-capture-templates)
(defvar org-tag-alist)
(defvar org-tag-persistent-alist)
(defvar org-priority-highest)
(defvar org-priority-lowest)
(defvar org-agenda-buffer-name)
(defvar org-agenda-text-search-extra-files)
(declare-function org-agenda "org-agenda" (&optional arg keys restriction))
(declare-function org-agenda-files "org" (&optional unrestricted archives))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading))
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function org-get-tags "org" (&optional epom local))
(declare-function org-set-tags "org" (tags))
(declare-function org-schedule "org" (arg &optional time))
(declare-function org-deadline "org" (arg &optional time))
(declare-function org-priority "org" (&optional action show))
(declare-function org-cut-subtree "org" (&optional n))
(declare-function org-refile "org-refile" (&optional arg default-buffer rfloc msg))
(declare-function org-global-tags-completion-table "org" (&optional files))
(declare-function org-get-at-bol "org-macs" (property))
(declare-function org-store-link "ol" (arg &optional interactive?))
(declare-function org-capture-string "org-capture" (string &optional keys))
(declare-function org-capture-finalize "org-capture" (&optional stay-with-capture))
(declare-function org-capture-kill "org-capture" ())
(declare-function org-capture-refile "org-capture" ())
(declare-function org-capture-goto-last-stored "org-capture" ())
(declare-function org-agenda-schedule "org-agenda" (arg &optional time))
(declare-function org-agenda-deadline "org-agenda" (arg &optional time))
(declare-function org-agenda-priority "org-agenda" (&optional force-direction))
(declare-function org-agenda-set-tags "org-agenda" (&optional tag onoff))
(declare-function org-agenda-refile "org-agenda" (&optional goto rfloc no-update))

(defgroup ewc-org-capture nil
  "Org capture, GTD inbox and agenda by voice."
  :group 'earwig)

(defcustom ewc-org-inbox-template "t"
  "Keys of the capture template \"inbox\" and \"remind me\" capture with."
  :type 'string)

(defcustom ewc-org-agenda-key "a"
  "Keys of the agenda view \"open agenda\" and \"toggle agenda\" open."
  :type 'string)

(defcustom ewc-org-capture-dictate t
  "Non-nil to start dictating when a voice command opens a capture buffer."
  :type 'boolean)

(defcustom ewc-org-capture-follow-up-seconds 120
  "How long after a capture the Org voice commands act on its entry.
\"schedule it\", \"due\", \"tag it\", \"priority\" and \"refile it\" act on
the entry captured last, from the keyboard too, for this many seconds
after it and after each of them, except in the agenda and in a capture
buffer.  Otherwise they act on the agenda item or the Org entry at point."
  :type 'integer)

(defvar ewc-org--capture-last nil
  "(MARKER HEADING TIME) of the entry captured last, see `ewc-org--capture-note'.
HEADING is without TODO, priority and tags.")

;;;; Capturing

(defun ewc-org--dictate ()
  "Start dictating into the current buffer, as the dictation key does.
Nothing happens if Earwig records already, where toggling would stop
the dictation the command was given in."
  (if (earwig--recording-p)
      (message "Already dictating")
    (earwig--toggle-recording 'dictate)))

(defun ewc-org--capitalize (text)
  "Return TEXT with its first letter in capitals."
  (concat (upcase (substring text 0 1)) (substring text 1)))

(defun ewc-org--date (when)
  "Return the date said as WHEN, as for `earwig-spoken-time', as YYYY-MM-DD.
Nil for no WHEN or \"someday\"."
  (when-let* ((time (and when (earwig-spoken-time when))))
    (format-time-string "%Y-%m-%d" time)))

(defun ewc-org--at-marker (marker fn)
  "Call FN at the Org heading of MARKER, in its buffer widened; return its value."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (org-back-to-heading t)
        (funcall fn)))))

(defun ewc-org--apply (props)
  "Give the Org entry at point what PROPS says, a plist as `ewc--org-modifier' has.
:scheduled and :deadline are dates as said, :tags tags to add to its
own, :priority a character, :note and :link lines for its body, :body
text for it as is, after them.  :open is for `ewc-org-capture'."
  (save-excursion
    (org-back-to-heading t)
    (when-let* ((date (ewc-org--date (plist-get props :scheduled))))
      (org-schedule nil date))
    (when-let* ((date (ewc-org--date (plist-get props :deadline))))
      (org-deadline nil date))
    (when-let* ((priority (plist-get props :priority)))
      (org-priority priority))
    (when-let* ((tags (plist-get props :tags)))
      (org-set-tags (seq-uniq (append (org-get-tags nil t) tags))))
    (when-let* ((body (delq nil (list (plist-get props :note) (plist-get props :link)
                                      (plist-get props :body)))))
      (org-back-to-heading t)
      (org-end-of-subtree t t)
      (unless (bolp) (insert "\n"))
      (insert (string-join body "\n"))
      (unless (eobp) (insert "\n")))))

(defun ewc-org--describe (props)
  "Return what PROPS gives an entry, for a message: \" · due Fri Dec 4 · :work:\"."
  (let ((day (lambda (when) (format-time-string "%a %b %-d" (earwig-spoken-time when)))))
    (mapconcat (lambda (part) (concat " · " part))
               (delq nil
                     (list (and (ewc-org--date (plist-get props :scheduled))
                                (concat "scheduled " (funcall day (plist-get props :scheduled))))
                           (and (ewc-org--date (plist-get props :deadline))
                                (concat "due " (funcall day (plist-get props :deadline))))
                           (and (plist-get props :priority)
                                (format "[#%c]" (plist-get props :priority)))
                           (and (plist-get props :tags)
                                (concat ":" (string-join (plist-get props :tags) ":") ":"))
                           (and (plist-get props :note) "with note")
                           (and (plist-get props :link) "with link")))
               "")))

(defun ewc-org--capture-templates (keys finish)
  "Return `org-capture-templates' with template KEYS finishing at once if FINISH.
That overrides its own :immediate-finish either way."
  (let (found)
    (prog1 (mapcar (lambda (template)
                     (if (and (equal (car template) keys) (nthcdr 4 template))
                         (progn (setq found t)
                                (append (seq-take template 5) (list :immediate-finish finish)
                                        (nthcdr 5 template)))
                       template))
                   org-capture-templates)
      (unless found
        (user-error "No capture template \"%s\": see `ewc-org-inbox-template'" keys)))))

(defun ewc-org-capture (keys text &optional props)
  "Capture TEXT with the capture template KEYS, the entry given PROPS.
PROPS is a plist as for `ewc-org--apply', its :link t for a link to
here.  With TEXT the entry is filed at once, unless PROPS has :open.
Otherwise the capture buffer is shown, PROPS done, for dictating into,
see `ewc-org-capture-dictate': on the heading without TEXT, below it
with."
  (require 'org-capture)
  (require 'ol)
  (let* ((text (and text (not (string-blank-p text)) (ewc-org--capitalize text)))
         (props (copy-sequence props))
         (description (nth 1 (assoc keys org-capture-templates))))
    ;; Here, before the capture changes buffers
    (when (eq (plist-get props :link) t)
      (setq props (plist-put props :link (or (ignore-errors (org-store-link nil))
                                             (user-error "Nothing here to link to")))))
    (when-let* ((note (plist-get props :note)))
      (setq props (plist-put props :note (ewc-org--capitalize note))))
    (if (and text (not (plist-get props :open)))
        (let ((org-capture-templates (ewc-org--capture-templates keys t))
              (org-capture-prepare-finalize-hook
               (cons (lambda ()
                       (unless org-note-abort
                         (goto-char (point-min))
                         (ewc-org--apply props)))
                     org-capture-prepare-finalize-hook)))
          ;; TEXT goes in as %i, so %-sequences in it aren't expanded
          (org-capture-string text keys)
          (message "%s: %s%s" description text (ewc-org--describe props)))
      (let ((org-capture-templates (ewc-org--capture-templates keys nil)))
        (org-capture-string (or text "") keys))
      (unless (bound-and-true-p org-capture-mode)
        (user-error "The capture buffer didn't open"))
      (save-excursion
        (goto-char (point-min))
        (ewc-org--apply props))
      (when text
        (goto-char (point-max))
        (unless (bolp) (insert "\n")))
      (when ewc-org-capture-dictate
        (ewc-org--dictate)))))

(defun ewc-org-capture-inbox (text &optional props)
  "Capture TEXT to the inbox, `ewc-org-inbox-template', with PROPS.
As for `ewc-org-capture'."
  (ewc-org-capture ewc-org-inbox-template text props))

(defun ewc-org-remind (when task &optional props)
  "Add TASK as a TODO to the inbox, scheduled for WHEN, with PROPS.
WHEN is as said, for `earwig-spoken-time'; \"someday\" or nil is no
date.  PROPS as for `ewc-org-capture'."
  (ewc-org-capture-inbox task (if (ewc-org--date when)
                                  (append (list :scheduled when) props)
                                props)))

;;;; Following up on the entry captured last

(defun ewc-org--capture-note ()
  "Note the entry just captured, for following up on; on `org-capture-after-finalize-hook'."
  (unless org-note-abort
    (let ((marker org-capture-last-stored-marker))
      (when (and (markerp marker) (marker-buffer marker))
        (when ewc-org--capture-last
          (set-marker (car ewc-org--capture-last) nil))
        (setq ewc-org--capture-last
              (list (copy-marker marker)
                    (ewc-org--at-marker marker (lambda () (org-get-heading t t t t)))
                    (current-time)))))))

(with-eval-after-load 'org-capture
  (add-hook 'org-capture-after-finalize-hook #'ewc-org--capture-note))

(defun ewc-org--capture-valid ()
  "The marker of the entry captured last, if it's still there, else nil.
Not if it moved, as by refiling from the capture buffer, or was removed."
  (pcase ewc-org--capture-last
    (`(,marker ,heading ,_)
     (and (marker-buffer marker)
          (equal heading (ignore-errors
                           (ewc-org--at-marker marker (lambda () (org-get-heading t t t t)))))
          marker))))

(defun ewc-org--capture-recent ()
  "The marker of the entry captured last, if a voice command should act on it.
That's if it's recent, see `ewc-org-capture-follow-up-seconds', and
this is no agenda or capture buffer."
  (and (not (derived-mode-p 'org-agenda-mode))
       (not (bound-and-true-p org-capture-mode))
       ewc-org--capture-last
       (< (float-time (time-since (nth 2 ewc-org--capture-last)))
          ewc-org-capture-follow-up-seconds)
       (ewc-org--capture-valid)))

(defun ewc-org--act (fn &optional agenda-fn)
  "Call FN at the Org entry a voice command is for; return its heading.
That's the entry captured last, if `ewc-org--capture-recent', and its
buffer is saved then.  Otherwise the agenda item, with AGENDA-FN called
on its line, or the Org entry at point, with FN."
  (let ((recent (ewc-org--capture-recent)))
    (cond
     (recent
      (prog1 (ewc-org--at-marker recent (lambda () (funcall fn) (org-get-heading t t t t)))
        (setf (nth 2 ewc-org--capture-last) (current-time))
        (with-current-buffer (marker-buffer recent)
          (when buffer-file-name (save-buffer)))))
     ((derived-mode-p 'org-agenda-mode)
      (let ((marker (or (org-get-at-bol 'org-hd-marker) (user-error "No Org entry on this line"))))
        (funcall (or agenda-fn (user-error "Not in the agenda")))
        (ewc-org--at-marker marker (lambda () (org-get-heading t t t t)))))
     ((derived-mode-p 'org-mode)
      (save-excursion
        (org-back-to-heading t)
        (funcall fn)
        (org-get-heading t t t t)))
     (t (user-error "No Org entry here, and nothing captured in the last %d seconds"
                    ewc-org-capture-follow-up-seconds)))))

(defun ewc-org-set (props)
  "Give the Org entry a voice command is for what PROPS says.
PROPS as for `ewc-org--apply', but no :note or :link in the agenda;
which entry as `ewc-org--act' says."
  (let* ((scheduled (ewc-org--date (plist-get props :scheduled)))
         (deadline (ewc-org--date (plist-get props :deadline)))
         (priority (plist-get props :priority))
         (tags (plist-get props :tags))
         (heading (ewc-org--act
                   (lambda () (ewc-org--apply props))
                   (lambda ()
                     (when scheduled (org-agenda-schedule nil scheduled))
                     (when deadline (org-agenda-deadline nil deadline))
                     (when priority (org-agenda-priority priority))
                     (dolist (tag tags) (org-agenda-set-tags tag 'on))))))
    (message "%s%s" heading (ewc-org--describe props))))

(defun ewc-org-refile ()
  "Refile the entry captured last, if recent; or the capture, agenda item or Org entry.
In a capture buffer, the capture is filed to where it's refiled to."
  (cond
   ((bound-and-true-p org-capture-mode)
    (ewc-org-capture-finish 'refile))
   ((ewc-org--capture-recent)
    (let ((marker (ewc-org--capture-recent)))
      (ewc-org--at-marker marker (lambda () (call-interactively #'org-refile)))
      ;; It's somewhere else now
      (setq ewc-org--capture-last nil)))
   ((derived-mode-p 'org-agenda-mode)
    (call-interactively #'org-agenda-refile))
   (t (call-interactively #'org-refile))))

(defun ewc-org-undo-capture ()
  "Remove the entry captured last from where it went, into the kill ring."
  (let ((marker (or (ewc-org--capture-valid) (user-error "No captured entry to remove")))
        (heading (nth 1 ewc-org--capture-last)))
    (ewc-org--at-marker marker #'org-cut-subtree)
    (with-current-buffer (marker-buffer marker)
      (when buffer-file-name (save-buffer)))
    (setq ewc-org--capture-last nil)
    (message "Removed, into the kill ring: %s" heading)))

(defun ewc-org--capture-buffer ()
  "Make the capture buffer current: this one, or else the only one there is."
  (unless (bound-and-true-p org-capture-mode)
    (pcase (seq-filter (lambda (buffer)
                         (and (boundp 'org-capture-mode)
                              (buffer-local-value 'org-capture-mode buffer)))
                       (buffer-list))
      (`(,buffer) (pop-to-buffer buffer))
      ('nil (user-error "No capture buffer"))
      (_ (user-error "More than one capture buffer: go to the one to finish")))))

(defun ewc-org-capture-finish (&optional how)
  "Finish the capture: file it, or with HOW `discard' discard it, `refile' refile it.
Dictation stops first, as it goes into the capture buffer."
  (ewc-org--capture-buffer)
  (when (earwig--recording-p)
    (earwig--toggle-recording 'dictate))
  (if (eq how 'discard)
      (org-capture-kill)
    ;; Without the blank lines dictation may have left at the end
    (save-excursion
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (delete-region (point) (point-max))
      (insert "\n"))
    (if (eq how 'refile)
        (call-interactively #'org-capture-refile)
      (org-capture-finalize))))

;;;; Tags, as said

(defvar ewc-org--tags-cache nil
  "(TIME . TAGS) for `ewc-org--tags'.")

(defun ewc-org--tags ()
  "Return the tags in use, in the agenda files and the tag alists; a minute old at most.
The files of `org-agenda-text-search-extra-files' count too, as an inbox
file is often one of them, not an agenda file."
  (require 'org)
  (unless (and ewc-org--tags-cache
               (< (float-time (time-since (car ewc-org--tags-cache))) 60))
    (let ((files (append (org-agenda-files)
                         (seq-filter (lambda (file) (and (stringp file) (file-exists-p file)))
                                     org-agenda-text-search-extra-files))))
      (setq ewc-org--tags-cache
            (cons (current-time)
                  (seq-uniq (seq-filter #'stringp
                                        (mapcar (lambda (tag) (if (consp tag) (car tag) tag))
                                                (append org-tag-alist org-tag-persistent-alist
                                                        (org-global-tags-completion-table
                                                         files)))))))))
  (cdr ewc-org--tags-cache))

(defun ewc-org--tag (words)
  "Return the tag in use that WORDS, a list, say; else signal a `user-error'.
Case, @, _ and spaces don't count: \"phone\" is @PHONE, \"to listen\" to_listen."
  (let ((key (lambda (tag) (downcase (replace-regexp-in-string "[@_ -]" "" tag))))
        (said (string-join words " ")))
    (or (and (<= (length words) 3)
             (seq-find (lambda (tag) (equal (funcall key tag) (funcall key said)))
                       (ewc-org--tags)))
        (user-error "Not a tag in use: %s" said))))

;;;; The agenda

(defun ewc-org-open-agenda ()
  "Open the agenda view `ewc-org-agenda-key'."
  (org-agenda nil ewc-org-agenda-key))

(defun ewc-org-toggle-agenda ()
  "Hide the agenda if it's there, deleting its window; else open it."
  (require 'org-agenda)
  (if-let* ((buffer (get-buffer org-agenda-buffer-name)))
      (progn
        (when-let* ((window (get-buffer-window buffer)))
          (unless (one-window-p)
            (delete-window window)))
        (kill-buffer buffer))
    (ewc-org-open-agenda)))

;;;; Voice commands

(phony-defun ewc-say-toggle-agenda ((| "show" "hide" "toggle") (? "the") "agenda")
  "Show or hide the agenda."
  (ewc-org-toggle-agenda))

(phony-defun ewc-say-open-agenda ((? "open" (? "the")) "agenda")
  "Open my agenda view: [open [the]] agenda."
  (ewc-org-open-agenda))

(phony-define-dictionary ewc--org-priority-letter
  "A priority letter as heard; its value is the character."
  '(("a" . ?A) ("b" . ?B) ("be" . ?B) ("bee" . ?B) ("c" . ?C) ("see" . ?C) ("sea" . ?C)))

(phony-defun ewc--org-priority ((| (seq "priority" (letter ewc--org-priority-letter))
                                   (high (| "urgent" "high priority"))
                                   (low "low priority")))
  "A priority, as a character: priority A | B | C, urgent, high | low priority."
  :interactive nil
  (require 'org)
  (cond (letter letter) (high org-priority-highest) (low org-priority-lowest)))

(phony-defun ewc--org-tag ((words (+ word)))
  "A tag in use, as said: \"phone\" for @PHONE, see `ewc-org--tag'.
A reading where it's no tag is ruled out."
  :interactive nil
  (ewc-org--tag words))

;; Its words aren't free text, so a reading with tags beats one without
(put 'ewc--org-tag 'earwig-free 'closed)

(phony-defun ewc--org-tag-item ((? "and") (tag ewc--org-tag))
  "A tag, perhaps after \"and\"."
  :interactive nil
  tag)

(phony-defun ewc--org-modifier
  ((| (seq (| "scheduled" "schedule it") (? "for") (scheduled earwig-when))
      (seq (| "due" "by" "deadline") (deadline earwig-when))
      (seq (| "tag" "tags" "tagged") (? (| "with" "as")) (tags (+ ewc--org-tag-item)))
      (priority ewc--org-priority)
      (seq "with" (? "a") (| "note" "notes") (note earwig-text))
      (link (| "with link" "with a link" "link here" "link this"))
      (open (| "and open it" "and edit it" "open it" "edit it"))))
  "What a captured entry gets, as a plist for `ewc-org-capture'.
scheduled [for] WHEN, due | by | deadline WHEN, tagged [with] TAG [and]
TAG..., a priority, with [a] note TEXT, with link (to here), open it
\(in the capture buffer)."
  :interactive nil
  (cond (scheduled (list :scheduled scheduled))
        (deadline (list :deadline deadline))
        (tags (list :tags tags))
        (priority (list :priority priority))
        (note (list :note note))
        (link (list :link t))
        (open (list :open t))))

(phony-defun ewc-say-inbox ((? "add to" (? (| "the" "my"))) (| "inbox" "in box")
                            (? (text earwig-text)) (? (mods (+ ewc--org-modifier))))
  "Capture to the inbox: [add to] inbox [TEXT] [MODIFIERS].
With TEXT it's filed at once; without, or with \"open it\", the capture
buffer opens for dictating.  MODIFIERS as `ewc--org-modifier' says:
\"inbox call the dentist due Friday tagged phone\"."
  (ewc-org-capture-inbox text (apply #'append mods)))

(phony-defun ewc-say-remind ("remind me" (? (date (| earwig-when "someday"))) "to"
                             (task earwig-text) (? (mods (+ ewc--org-modifier))))
  "Add a TODO to the inbox, scheduled DATE: today, tomorrow, on DAY...
MODIFIERS after TASK as for \"inbox\"."
  (ewc-org-remind date task (apply #'append mods)))

(phony-defun ewc-say-capture-file ((| "file it" "file that" "finish" "finish it" "finish capture"))
  "File the capture, the capture buffer's entry."
  (ewc-org-capture-finish))

(phony-defun ewc-say-capture-discard ((| "discard" "discard it" "discard capture"
                                         "abort capture" "throw it away"))
  "Discard the capture, the capture buffer's entry."
  (ewc-org-capture-finish 'discard))

;; These act on the entry captured last, see
;; `ewc-org-capture-follow-up-seconds'; else on the agenda item or the
;; Org entry at point.  "schedule" replaces Earwig's.
(phony-defun ewc-say-schedule ("schedule" (? (| "it" "this")) (? "for") (date earwig-when))
  "Schedule the entry captured last, the agenda item or the Org entry, for DATE."
  (ewc-org-set (list :scheduled date)))

(phony-defun ewc-say-deadline ((| "due" "deadline" "make it due" "make this due")
                               (date earwig-when))
  "Give the entry captured last, the agenda item or the Org entry, a deadline of DATE."
  (ewc-org-set (list :deadline date)))

(phony-defun ewc-say-tag ((| "tag" "tag it" "tag this") (? (| "with" "as"))
                          (tags (+ ewc--org-tag-item)))
  "Tag the entry captured last, the agenda item or the Org entry: tag it TAG [and] TAG."
  (ewc-org-set (list :tags tags)))

(phony-defun ewc-say-priority ((? (| "make it" "make this")) (priority ewc--org-priority))
  "Set the priority of the entry captured last, the agenda item or the Org entry."
  (ewc-org-set (list :priority priority)))

(phony-defun ewc-say-refile ((| "refile" "re file" "refile it" "refile this"))
  "Refile the entry captured last, the capture, the agenda item or the Org entry."
  (ewc-org-refile))

(phony-defun ewc-say-show-capture ((| "show it" "show capture" "show last capture"
                                      "go to capture"))
  "Go to the entry captured last."
  (require 'org-capture)
  (call-interactively #'org-capture-goto-last-stored))

(phony-defun ewc-say-undo-capture ((| "undo capture" "undo inbox" "remove capture"))
  "Remove the entry captured last, into the kill ring."
  (ewc-org-undo-capture))

(provide 'ewc-org-capture)
;;; ewc-org-capture.el ends here
