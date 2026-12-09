;;; ewc-cleanup.el --- Clean up dictated text with an LLM, by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; "clean up last paragraph" (or "clean up that", or "clean up" for the
;; selection) sends the text to a program that rewrites it as clean
;; written text, by default Claude Code's `claude -p', and puts the
;; result in its place when it's done.  "cancel clean up" cancels it.
;;
;; The program, `ewc-cleanup-command', gets the text on standard input
;; and writes the cleaned-up text to standard output; any program that
;; does so will do.  It runs in the background, and while it does the
;; text is marked: a background colour, a bar in the left fringe (a
;; "┃ " in a terminal), a "Cleaning up…" line above it, edits refused
;; inside it, and C-c C-k there to cancel.  When it's done the new text
;; flashes green; when it fails it stays marked in red until dismissed
;; with C-c C-k or "dismiss clean up".  The program's error output is
;; in the *ewc-cleanup* buffer.
;;
;; The part is named as Earwig's editing commands name their targets:
;; "last paragraph", "last two sentences", "that".  Words to look for
;; aren't parts, so a misheard part doesn't read as this command and
;; clean up whatever it happens to find.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'pulse)
(require 'seq)
(require 'subr-x)

(declare-function evil-visual-state-p "evil-states" (&optional state))
(declare-function evil-exit-visual-state "evil-states" (&optional later buffer))
(defvar evil-visual-beginning)
(defvar evil-visual-end)

(defconst ewc-cleanup-default-prompt
  "The text on standard input is probably a speech-to-text transcript or a
rough draft.  Turn it into clean written text the author would be happy
to send as their own.

Fix: transcription errors (misheard words, wrong homophones, mangled
names and technical terms; use context to work out the intended word);
punctuation, capitalization and sentence boundaries; filler and speech
habits (\"um\", \"uh\", \"you know\", \"like\", \"basically\"); false starts,
self-corrections and repetition (when the speaker corrects themselves,
keep only the correction); run-on sentences; clumsy wording, so the
text reads as written rather than spoken.

Keep: the meaning, every point the author makes, and their order; the
author's voice and level of formality; existing markup (Markdown or Org
headings, lists, links, code); names, numbers, dates and quotes.

Do not add content, opinions or conclusions that are not there, and do
not summarize or shorten beyond removing filler and repetition.

If you cannot tell what a word was meant to be, keep your best guess
and mark it as [guess?].

Output only the cleaned text, in the same format as the input, with no
notes or explanations of your own."
  "The prompt `ewc-cleanup-command' gives Claude Code by default.")

(defgroup ewc-cleanup nil
  "Clean up dictated text with an LLM."
  :group 'earwig)

(defcustom ewc-cleanup-command (list "claude" "-p" ewc-cleanup-default-prompt)
  "Program and arguments that clean up text.
It gets the text on standard input, and writes the result to standard
output."
  :type '(repeat string))

;;;; Marking the text being cleaned up

(defface ewc-cleanup-pending
  '((((background dark)) :background "#3a3220" :extend t)
    (t :background "#fff1c2" :extend t))
  "Text that is being cleaned up in the background.")

(defface ewc-cleanup-badge
  '((t :inherit warning :weight bold :height 0.85))
  "The status line shown above a region that is being cleaned up.")

(defface ewc-cleanup-done
  '((((background dark)) :background "#24502f" :extend t)
    (t :background "#c9f0d0" :extend t))
  "Flashed over text when its cleanup finishes.")

(defface ewc-cleanup-failed
  '((((background dark)) :background "#4a2226" :extend t)
    (t :background "#ffd9d9" :extend t))
  "Text whose cleanup failed.")

(when (fboundp 'define-fringe-bitmap)
  (define-fringe-bitmap 'ewc-cleanup-bar [#b11100000] nil nil '(top t)))

(defconst ewc-cleanup--frames ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])

(defvar-keymap ewc-cleanup-map
  :doc "Active while point is inside a region being cleaned up."
  "C-c C-k" #'ewc-cleanup-cancel)

(defun ewc-cleanup--guard (_ov after &rest _)
  "Refuse edits inside a region that is being cleaned up.
AFTER is nil before the change, which is when it can be refused."
  (unless after
    (user-error "This text is being cleaned up; try again in a moment")))

(defun ewc-cleanup--bar ()
  "A bar in the left fringe on graphical frames, \"┃ \" in a terminal."
  (if (display-graphic-p)
      (propertize " " 'display '(left-fringe ewc-cleanup-bar warning))
    (propertize "┃ " 'face 'warning)))

(defun ewc-cleanup--with-bar (prefix)
  "Return the bar followed by PREFIX, a `line-prefix' or `wrap-prefix' value.
So the bar doesn't take away indentation such as org-indent's."
  (cond ((null prefix) (ewc-cleanup--bar))
        ((stringp prefix) (concat (ewc-cleanup--bar) prefix))
        (t (concat (ewc-cleanup--bar) (propertize " " 'display prefix)))))

(defun ewc-cleanup--line-overlays (beg end)
  "Put the bar on every screen line from BEG to END; return the overlays.
One overlay per line, adding the bar to that line's own prefixes.  A
line BEG is in the middle of gets it on the screen line BEG is on."
  (let (ovs)
    (save-excursion
      (goto-char beg)
      (while (and (< (point) end) (not (eobp)))
        (let* ((bol (line-beginning-position))
               (s (point))
               (e (min end (line-beginning-position 2)))
               (o (make-overlay s e nil t nil)))
          (overlay-put o 'priority 100)
          (overlay-put o 'wrap-prefix
                       (ewc-cleanup--with-bar (get-text-property bol 'wrap-prefix)))
          (if (= s bol)
              (overlay-put o 'line-prefix
                           (ewc-cleanup--with-bar (get-text-property bol 'line-prefix)))
            (overlay-put o 'before-string (ewc-cleanup--bar)))
          (push o ovs))
        (forward-line 1)))
    ovs))

(defun ewc-cleanup--badge (ov)
  "The status line shown above OV."
  (let ((frame (aref ewc-cleanup--frames
                     (% (overlay-get ov 'ewc-cleanup-tick)
                        (length ewc-cleanup--frames))))
        (lines (overlay-get ov 'ewc-cleanup-lines)))
    (concat (propertize
             (format " %s Cleaning up %d line%s… "
                     frame lines (if (= lines 1) "" "s"))
             'face 'ewc-cleanup-badge)
            "\n")))

(defun ewc-cleanup--tick (ov)
  "Advance the spinner in OV's status line."
  (if (not (overlay-buffer ov))
      (ewc-cleanup--teardown ov)
    (overlay-put ov 'ewc-cleanup-tick (1+ (overlay-get ov 'ewc-cleanup-tick)))
    (overlay-put (overlay-get ov 'ewc-cleanup-badge) 'before-string
                 (ewc-cleanup--badge ov))))

(defun ewc-cleanup--start (beg end &optional cancel-fn)
  "Mark BEG..END as being cleaned up in the background; return the overlay.
CANCEL-FN, if non-nil, is called by `ewc-cleanup-cancel'."
  (let* ((bol (save-excursion (goto-char beg) (line-beginning-position)))
         (ov (make-overlay beg end nil t nil))
         (badge (make-overlay bol bol)))
    (overlay-put ov 'ewc-cleanup t)
    (overlay-put ov 'face 'ewc-cleanup-pending)
    (overlay-put ov 'priority 100)
    (overlay-put ov 'help-echo
                 "Being cleaned up · C-c C-k or say \"cancel clean up\" to cancel")
    (overlay-put ov 'keymap ewc-cleanup-map)
    (overlay-put ov 'modification-hooks (list #'ewc-cleanup--guard))
    (overlay-put ov 'ewc-cleanup-cancel cancel-fn)
    (overlay-put ov 'ewc-cleanup-tick 0)
    (overlay-put ov 'ewc-cleanup-lines (max 1 (count-lines beg end)))
    (overlay-put ov 'ewc-cleanup-badge badge)
    (overlay-put badge 'before-string (ewc-cleanup--badge ov))
    (overlay-put ov 'ewc-cleanup-bars (ewc-cleanup--line-overlays beg end))
    (overlay-put ov 'ewc-cleanup-timer
                 (run-with-timer 0.1 0.1 #'ewc-cleanup--tick ov))
    ov))

(defun ewc-cleanup--teardown (ov &optional keep-badge)
  "Remove OV's spinner timer, bars and, unless KEEP-BADGE, status line."
  (when-let* ((timer (overlay-get ov 'ewc-cleanup-timer)))
    (cancel-timer timer)
    (overlay-put ov 'ewc-cleanup-timer nil))
  (mapc #'delete-overlay (overlay-get ov 'ewc-cleanup-bars))
  (overlay-put ov 'ewc-cleanup-bars nil)
  (unless keep-badge
    (when-let* ((badge (overlay-get ov 'ewc-cleanup-badge)))
      (delete-overlay badge))))

(defun ewc-cleanup--replace (beg end text)
  "Put TEXT in place of BEG..END, leaving point and window points be.
Positions after END move along with the text after it; those inside
keep their offset from BEG, up to the end of TEXT."
  (let* ((delta (- (length text) (- end beg)))
         (new-end (+ beg (length text)))
         (moved (lambda (pos)
                  (cond ((<= pos beg) pos)
                        ((>= pos end) (+ pos delta))
                        (t (min pos new-end)))))
         (pt (point))
         (windows (mapcar (lambda (w) (cons w (window-point w)))
                          (get-buffer-window-list nil nil t))))
    (goto-char beg)
    (delete-region beg end)
    (insert text)
    (goto-char (funcall moved pt))
    (pcase-dolist (`(,w . ,pos) windows)
      (set-window-point w (funcall moved pos)))))

(defun ewc-cleanup--finish (ov &optional new-text)
  "End OV; if NEW-TEXT is non-nil, put it in place of OV's text.  Then flash.
Point stays where it was, in the text around OV."
  (ewc-cleanup--teardown ov)
  (when-let* ((buf (overlay-buffer ov)))
    (with-current-buffer buf
      (let ((beg (copy-marker (overlay-start ov)))
            (end (copy-marker (overlay-end ov) t)))
        (delete-overlay ov)
        (when new-text
          (ewc-cleanup--replace (marker-position beg) (marker-position end) new-text))
        (pulse-momentary-highlight-region beg end 'ewc-cleanup-done)))))

(defun ewc-cleanup--fail (ov &optional reason)
  "Leave OV on screen marked as failed, with REASON in its status line."
  (ewc-cleanup--teardown ov t)
  (when (overlay-buffer ov)
    (overlay-put ov 'modification-hooks nil)
    (overlay-put ov 'ewc-cleanup-cancel nil)
    (overlay-put ov 'face 'ewc-cleanup-failed)
    (overlay-put ov 'help-echo
                 "Cleanup failed · C-c C-k or say \"dismiss clean up\" to dismiss")
    (overlay-put (overlay-get ov 'ewc-cleanup-badge) 'before-string
                 (concat (propertize
                          (format " ✕ Cleanup failed%s "
                                  (if reason (concat ": " reason) ""))
                          'face '(:inherit error :weight bold :height 0.85))
                         "\n"))))

(defun ewc-cleanup--nearest ()
  "Return the cleanup overlay nearest point in this buffer, or nil.
One that point is in or at either end of comes first."
  (let ((pos (point)))
    (car (sort (seq-filter (lambda (o) (overlay-get o 'ewc-cleanup))
                           (overlays-in (point-min) (point-max)))
               :key (lambda (o)
                      (cond ((< pos (overlay-start o)) (- (overlay-start o) pos))
                            ((> pos (overlay-end o)) (- pos (overlay-end o)))
                            (t 0)))))))

(defun ewc-cleanup-cancel ()
  "Cancel the running cleanup nearest point, or dismiss a failed one.
Point needn't be in it: the nearest one in the buffer is taken."
  (interactive)
  (let* ((ov (or (ewc-cleanup--nearest)
                 (user-error "No cleanup in this buffer")))
         (fn (overlay-get ov 'ewc-cleanup-cancel)))
    (when fn
      (funcall fn))
    (ewc-cleanup--teardown ov)
    (delete-overlay ov)
    (message (if fn "Cleanup cancelled" "Cleanup dismissed"))))

;;;; Cleaning up

(defun ewc-cleanup-region (beg end)
  "Clean up the dictated text from BEG to END with `ewc-cleanup-command'.
It runs in the background, with the text marked until the result
replaces it: edits inside it are refused, and `ewc-cleanup-cancel'
\(C-c C-k in it, or \"cancel clean up\") cancels.  If it fails, the text
stays marked as failed until dismissed with the same.  If the text has
changed anyway by the time the result arrives, it is left alone and the
result is put in the kill ring.

Interactively, BEG and END are evil's visual selection or the active
region, which is how Earwig's \"select ...\" leaves them."
  (interactive
   (cond ((and (bound-and-true-p evil-local-mode) (evil-visual-state-p))
          (list (marker-position evil-visual-beginning)
                (marker-position evil-visual-end)))
         ((use-region-p)
          (list (region-beginning) (region-end)))
         (t (user-error "No region selected"))))
  (unless (executable-find (car ewc-cleanup-command))
    (user-error "No %s here: see `ewc-cleanup-command'" (car ewc-cleanup-command)))
  (let* ((text (buffer-substring-no-properties beg end))
         (out (generate-new-buffer " *ewc-cleanup-output*"))
         (log (get-buffer-create "*ewc-cleanup*"))
         (cancelled nil)
         ov proc)
    (if (and (bound-and-true-p evil-local-mode) (evil-visual-state-p))
        (evil-exit-visual-state)
      (deactivate-mark))
    (with-current-buffer log
      (goto-char (point-max))
      (insert (format "\n--- %s\n" (format-time-string "%F %T"))))
    (setq proc
          (make-process
           :name "ewc-cleanup"
           :buffer out
           :stderr log
           :coding 'utf-8
           :connection-type 'pipe
           :command ewc-cleanup-command
           :noquery t
           :sentinel
           (lambda (p _event)
             (when (memq (process-status p) '(exit signal))
               (let ((new (with-current-buffer out (buffer-string))))
                 (kill-buffer out)
                 ;; Don't add a final newline the region didn't have
                 (unless (string-suffix-p "\n" text)
                   (setq new (string-trim-right new "\n+")))
                 (cond
                  (cancelled
                   (message "Cleanup cancelled"))
                  ((not (overlay-buffer ov))
                   (kill-new new)
                   (message "Buffer gone; the cleaned-up text is in the kill ring"))
                  ((not (and (zerop (process-exit-status p))
                             (not (string-blank-p new))))
                   (ewc-cleanup--fail ov (format "see %s" (buffer-name log)))
                   (message "Cleanup failed; see %s" (buffer-name log)))
                  ((not (string= text (with-current-buffer (overlay-buffer ov)
                                        (buffer-substring-no-properties
                                         (overlay-start ov) (overlay-end ov)))))
                   (kill-new new)
                   (ewc-cleanup--fail ov "text changed; result in the kill ring")
                   (message "Text changed meanwhile; the cleaned-up text is in the kill ring"))
                  (t
                   (ewc-cleanup--finish ov new)
                   (message "Cleanup done"))))))))
    (process-send-string proc text)
    (process-send-eof proc)
    ;; The sentinel can't run before this, as Emacs isn't waiting for output
    (setq ov (ewc-cleanup--start beg end
                                 (lambda ()
                                   (setq cancelled t)
                                   (when (process-live-p proc)
                                     (delete-process proc)))))
    (message "Cleaning up...")))

;;;; Voice commands

(phony-defun ewc-say-clean-up ((| "clean up" "cleanup") (? (part earwig-part)))
  "Clean up PART with an LLM: last paragraph, that; or the selection."
  (let ((range (earwig-part-range part)))
    (if range
        (ewc-cleanup-region (car range) (cdr range))
      (call-interactively #'ewc-cleanup-region))))

(phony-defun ewc-say-cancel-clean-up ((| "cancel" "dismiss" "stop") (? "the")
                                      (| "clean up" "cleanup"))
  "Cancel or dismiss the nearest cleanup, running or failed."
  (call-interactively #'ewc-cleanup-cancel))

(provide 'ewc-cleanup)
;;; ewc-cleanup.el ends here
