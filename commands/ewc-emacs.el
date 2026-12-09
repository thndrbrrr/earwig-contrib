;;; ewc-emacs.el --- Buffers, margins, Lisp and Magit by voice  -*- lexical-binding: t; -*-

;;; Commentary:

;; Small Emacs commands by voice:
;;
;;   toggle [the] margins     olivetti's margins
;;   new buffer               an empty buffer, Untitled, with margins
;;   messages                 the *Messages* buffer
;;   eval | evaluate [the] [buffer | region]
;;                            the region if active, else the buffer
;;   git                      Magit's status ("get" works too, as "git"
;;                            alone is often heard as "get")
;;
;; "toggle margins" needs olivetti, "git" needs Magit.

;;; Code:

(require 'earwig)
(require 'phony)

(declare-function olivetti-mode "olivetti" (&optional arg))
(declare-function magit-status "magit-status" (&optional directory cache))

(defun ewc-emacs-new-buffer ()
  "Make an empty buffer, Untitled, with olivetti's margins if there's olivetti."
  (interactive)
  (let ((buffer (generate-new-buffer "Untitled")))
    (with-current-buffer buffer
      (fundamental-mode)
      (when (fboundp 'olivetti-mode)
        (olivetti-mode 1)))
    (switch-to-buffer buffer)))

(phony-defun ewc-say-toggle-margins ("toggle" (? "the") (| "margin" "margins"))
  "Toggle olivetti's margins."
  (call-interactively #'olivetti-mode))

(phony-defun ewc-say-new-buffer "new buffer"
  "Make an empty buffer."
  (ewc-emacs-new-buffer))

(phony-defun ewc-say-messages "messages"
  "Show the *Messages* buffer."
  (call-interactively #'view-echo-area-messages))

(phony-defun ewc-say-eval ((| "eval" "evaluate")
                           (? (? "the") (target (| "buffer" "region"))))
  "Evaluate Emacs Lisp: the region if active, else the buffer.
\"eval buffer\" or \"eval region\" says which; \"eval region\" refuses
without an active region."
  (pcase (or target (if (use-region-p) "region" "buffer"))
    ("buffer" (call-interactively #'eval-buffer))
    (_ (unless (use-region-p)
         (user-error "No active region"))
       (call-interactively #'eval-region))))

(phony-defun ewc-say-git-status ((| "git" "get"))
  "Show Magit's status."
  (call-interactively #'magit-status))

(provide 'ewc-emacs)
;;; ewc-emacs.el ends here
