;;; ewc-denote.el --- Denote notes by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Making and finding Denote notes by voice:
;;
;;   new note [[about | called] TITLE]   a note, with TITLE filled in
;;   find note [NAME]                    find a note, starting from NAME
;;
;; "find" is often heard as "fine", which works too.  Needs denote and,
;; for "find note", consult and consult-denote; "find note NAME" uses
;; `consult-find', which needs a find program (on Windows, GNU find).

;;; Code:

(require 'earwig)
(require 'phony)

(declare-function denote "denote" (&rest _))
(declare-function denote-directories "denote" ())
(declare-function consult-find "consult" (&optional dir initial))
(declare-function consult-denote-find "consult-denote" ())

(defun ewc-denote-new-note (title)
  "Create a Denote note, with spoken TITLE, if any, filled in."
  (earwig-with-input title #'denote))

(defun ewc-denote-find-note (name)
  "Find a Denote note, starting from spoken NAME, if any."
  (require 'denote)
  (if name
      (consult-find (car (denote-directories)) (earwig-downcase-first-word name))
    (call-interactively #'consult-denote-find)))

(phony-defun ewc-say-new-note ("new note" (? (? (| "about" "called")) (title earwig-text)))
  "Make a Denote note, with TITLE filled in."
  (ewc-denote-new-note title))

(phony-defun ewc-say-find-note ((| "find" "fine") "note" (? (name earwig-text)))
  "Find a Denote note, starting from NAME."
  (ewc-denote-find-note name))

(provide 'ewc-denote)
;;; ewc-denote.el ends here
