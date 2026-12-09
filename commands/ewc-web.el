;;; ewc-web.el --- Google search and web apps by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Opening web pages in the browser, with `browse-url':
;;
;;   google [QUERY]       search Google for QUERY, or ask for one
;;   mail                 Gmail's inbox
;;   calendar             Google Calendar's month view
;;   claude web           a new chat on claude.ai (also "web Claude")
;;
;; "google" is often heard as "googled", "mail" as "mayo" or "male", and
;; "Claude" as "cloud", "clawed", "cloth" or "quad"; each is in its
;; command's pattern.  Set `ewc-web-mail-url' and `ewc-web-calendar-url'
;; for another account (the /u/0/ in them) or service.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'url-util)

(defgroup ewc-web nil
  "Google search and web apps by voice."
  :group 'earwig)

(defcustom ewc-web-mail-url "https://mail.google.com/mail/u/0/#inbox"
  "What \"mail\" opens."
  :type 'string)

(defcustom ewc-web-calendar-url "https://calendar.google.com/calendar/u/0/r/month"
  "What \"calendar\" opens."
  :type 'string)

(defcustom ewc-web-claude-url "https://claude.ai/new"
  "What \"Claude web\" opens."
  :type 'string)

(defun ewc-web-google (query)
  "Search Google for QUERY in the browser.
Interactively, ask for it, the selected text filled in."
  (interactive
   (list (read-string "Search Google: "
                      (and (use-region-p)
                           (buffer-substring-no-properties (region-beginning) (region-end))))))
  (browse-url (concat "https://www.google.com/search?q=" (url-hexify-string query))))

(phony-defun ewc-say-google ((| "google" "googled") (? (query earwig-text)))
  "Search Google for QUERY, or prompt for one."
  (if query
      (ewc-web-google query)
    (call-interactively #'ewc-web-google)))

(phony-defun ewc-say-mail ((| "mail" "mayo" "male"))
  "Open Gmail's inbox."
  (browse-url ewc-web-mail-url))

(phony-defun ewc-say-calendar "calendar"
  "Open Google Calendar's month view."
  (browse-url ewc-web-calendar-url))

(phony-defun ewc-say-claude-web
  ((| (seq (| "claude" "cloud" "clawed" "cloth" "quad") "web")
      (seq "web" (| "claude" "cloud" "clawed" "cloth" "quad"))))
  "Open a new chat on claude.ai: Claude web, web Claude."
  (browse-url ewc-web-claude-url))

(provide 'ewc-web)
;;; ewc-web.el ends here
