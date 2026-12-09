;;; ewc-macos-capture.el --- Capture web pages, selections and screenshots to Org (macOS)  -*- lexical-binding: t; -*-

;;; Commentary:

;; Capturing from other apps to the Org inbox of ewc-org-capture.el, by
;; voice, while Emacs or another app is in front:
;;
;;   save this page [as TITLE] [MODIFIERS]
;;       Chrome's front tab, as a link
;;   clip that [MODIFIERS]
;;       the text selected in the app in front, else the clipboard's,
;;       in a quote block, with the page or app it's from
;;   [full] screenshot [note] [[about] TITLE] [MODIFIERS]
;;       a part of the screen you pick (Escape cancels), or with "full"
;;       or "full screen" the whole main display, as an image file
;;       linked from the entry
;;
;; MODIFIERS are as for "inbox" (ewc-org-capture.el): "tagged work due
;; Friday", "with note TEXT".  Each kind of entry is tagged too, see
;; `ewc-capture-page-tags', `ewc-capture-clip-tags' and
;; `ewc-capture-screenshot-tags'.
;;
;; macOS only: osascript (Chrome's front tab, the clipboard), pbpaste
;; and screencapture.  Copying the selection in another app needs Emacs
;; allowed in System Settings > Privacy & Security > Accessibility, the
;; screenshot needs it in Screen & System Audio Recording.

;;; Code:

(require 'earwig)
(require 'phony)
(require 'subr-x)
(require 'ewc-macos)
(require 'ewc-org-capture)

(defvar org-directory)
(declare-function org-link-make-string "ol" (link &optional description))

(defgroup ewc-macos-capture nil
  "Capture web pages, selections and screenshots to Org."
  :group 'earwig)

(defcustom ewc-capture-page-tags '("link")
  "Tags \"save this page\" gives the entry, besides the ones said."
  :type '(repeat string))

(defcustom ewc-capture-clip-tags '("clip")
  "Tags \"clip that\" gives the entry, besides the ones said."
  :type '(repeat string))

(defcustom ewc-capture-clip-heading-width 120
  "Characters at most of the heading \"clip that\" makes; more are cut, with \"…\"."
  :type 'integer)

(defcustom ewc-capture-screenshot-tags '("screenshot")
  "Tags \"screenshot\" gives the entry, besides the ones said."
  :type '(repeat string))

(defcustom ewc-capture-screenshot-directory nil
  "Directory voice screenshots go in; nil is \"screenshots\" in `org-directory'."
  :type '(choice (const :tag "screenshots in org-directory" nil) directory))

(defun ewc-capture--with-tags (tags props)
  "Return PROPS, a plist for `ewc-org-capture', with TAGS added to its :tags."
  (let ((all (seq-uniq (append tags (plist-get props :tags)))))
    (if all (plist-put (copy-sequence props) :tags all) props)))

;;;; Chrome's page

(defun ewc-capture-chrome-page ()
  "Return the page of Chrome's front tab as an Org link, or nil.
Its description is the page's title.  Nil when Chrome isn't running or
has no window."
  (when (ewc-macos-app-running-p "Google Chrome")
    (let ((page (ewc-macos-osascript "tell application \"Google Chrome\"
  if (count of windows) is 0 then return \"\"
  set theTab to active tab of front window
  return (URL of theTab) & linefeed & (title of theTab)
end tell")))
      (when (string-match "\\`\\([^\n]+\\)\n?\\(.*\\)" page)
        (require 'ol)
        (let ((title (string-trim (match-string 2 page))))
          (org-link-make-string (match-string 1 page)
                                (unless (string-empty-p title) title)))))))

(defun ewc-capture-page (title props)
  "Capture the page of Chrome's front tab to the inbox, as a link, with PROPS.
The heading is the link, after \"TITLE: \" when there's a TITLE.  PROPS
as for `ewc-org-capture'; its :note goes in the body.  The entry is
tagged `ewc-capture-page-tags' and the tags in PROPS."
  (let ((link (or (ewc-capture-chrome-page) (user-error "No page open in Chrome")))
        (title (and title
                    (let ((title (string-trim (replace-regexp-in-string
                                               "[.?!,;:]+\\'" "" title))))
                      (unless (string-empty-p title) title)))))
    (ewc-org-capture-inbox (if title (concat (ewc-org--capitalize title) ": " link) link)
                           (ewc-capture--with-tags ewc-capture-page-tags props))))

;;;; The selection and the clipboard

(defun ewc-capture-clipboard-text ()
  "Return the text on the clipboard, or nil when there's none."
  (let ((text (with-temp-buffer
                (let ((coding-system-for-read 'utf-8)
                      (process-environment (cons "LANG=en_US.UTF-8" process-environment)))
                  (call-process "pbpaste" nil t nil))
                (buffer-string))))
    (unless (string-blank-p text) text)))

(defconst ewc-capture--clipboard-save-script "ObjC.import('AppKit');
function run(argv) {
  const dir = argv[0], pb = $.NSPasteboard.generalPasteboard;
  const items = pb.pasteboardItems, manifest = [];
  for (let i = 0; i < items.count; i++) {
    const item = items.objectAtIndex(i), types = item.types, entry = [];
    for (let j = 0; j < types.count; j++) {
      const type = types.objectAtIndex(j), data = item.dataForType(type);
      if (data.isNil()) continue;
      const file = dir + '/' + i + '-' + j;
      data.writeToFileAtomically(file, true);
      entry.push([ObjC.unwrap(type), file]);
    }
    manifest.push(entry);
  }
  $(JSON.stringify(manifest)).writeToFileAtomicallyEncodingError(
    dir + '/manifest.json', true, $.NSUTF8StringEncoding, null);
  return String(Number(pb.changeCount));
}"
  "JavaScript for osascript that saves the clipboard in a directory, its argument.
Every type of every item, for `ewc-capture--clipboard-restore-script'.
Its output is the clipboard's change count.")

(defconst ewc-capture--clipboard-restore-script "ObjC.import('AppKit');
function run(argv) {
  const dir = argv[0], before = Number(argv[1]), pb = $.NSPasteboard.generalPasteboard;
  const count = () => Number(pb.changeCount);
  for (let i = 0; i < 20 && count() === before; i++) delay(0.05);
  if (count() === before) return 'none';
  delay(0.1);                   // The app may still be writing it
  const text = pb.stringForType($.NSPasteboardTypeString);
  const manifest = JSON.parse(ObjC.unwrap($.NSString.stringWithContentsOfFileEncodingError(
    dir + '/manifest.json', $.NSUTF8StringEncoding, null)));
  pb.clearContents;
  const restore = $.NSMutableArray.array;
  for (const entry of manifest) {
    const item = $.NSPasteboardItem.alloc.init;
    for (const [type, file] of entry) item.setDataForType($.NSData.dataWithContentsOfFile(file), type);
    restore.addObject(item);
  }
  if (manifest.length) pb.writeObjects(restore);
  return text.isNil() ? 'empty' : 'text:' + ObjC.unwrap(text);
}"
  "JavaScript for osascript that returns what was copied, and puts back the clipboard.
Its arguments are the directory `ewc-capture--clipboard-save-script'
saved it in and the change count it returned.  It waits a second at
most for the clipboard to change.  Its output is \"text:\" and the
text, \"none\" when nothing was copied (nothing selected), \"empty\"
when what was copied isn't text.  Unchanged, the clipboard isn't
touched.")

(defun ewc-capture-selected-text ()
  "Return the text selected in the app in front, or nil when nothing is.
In Emacs, the region, if active.  Elsewhere it's copied with Command-C,
the clipboard saved first and put back after, see
`ewc-capture--clipboard-save-script'."
  (if (equal (ewc-macos-front-app) "Emacs")
      (and (use-region-p) (buffer-substring-no-properties (region-beginning) (region-end)))
    (let ((dir (make-temp-file "ewc-clipboard-" t)))
      (unwind-protect
          (let* ((before (ewc-macos-osascript-js ewc-capture--clipboard-save-script dir))
                 (_ (ewc-macos-keystroke "keystroke \"c\" using command down"))
                 (result (ewc-macos-osascript-js ewc-capture--clipboard-restore-script
                                                 dir before)))
            (cond ((string-prefix-p "text:" result) (substring result 5))
                  ((equal result "empty") (user-error "What's selected isn't text"))))
        (delete-directory dir t)))))

(defun ewc-capture--quote-block (text)
  "Return TEXT in an Org quote block.
Lines starting with \"*\" or \"#+\", which would be a heading or end the
block, get a zero-width space in front, which doesn't show."
  (concat "#+begin_quote\n"
          (replace-regexp-in-string "^\\([*]\\|#\\+\\)" "​\\1" text t)
          "\n#+end_quote"))

(defun ewc-capture-clip (props)
  "Capture the selected text to the inbox, with PROPS as for `ewc-org-capture'.
That's the text selected in the app in front, else what's on the
clipboard, see `ewc-capture-selected-text'.  The heading is \"Clip: \"
and its first line, cut at `ewc-capture-clip-heading-width'; the body
all of it, in a quote block, with the page it's from when Chrome is in
front, else the app's name.  The entry is tagged
`ewc-capture-clip-tags' and the tags in PROPS."
  (let* ((text (or (ewc-capture-selected-text) (ewc-capture-clipboard-text)
                   (user-error "Nothing selected, and no text on the clipboard")))
         (first (string-trim (car (split-string (string-trim text) "\n"))))
         (app (ewc-macos-front-app))
         (source (or (and (equal app "Google Chrome") (ewc-capture-chrome-page))
                     (and app (concat "From " app)))))
    (ewc-org-capture-inbox (truncate-string-to-width (concat "Clip: " first)
                                                     ewc-capture-clip-heading-width
                                                     nil nil "…")
                           (append (and source (list :link source))
                                   (ewc-capture--with-tags ewc-capture-clip-tags props)
                                   (list :body (ewc-capture--quote-block
                                                (string-trim-right text)))))))

;;;; Screenshots

(defun ewc-capture-screenshot (title props &optional full)
  "Take a screenshot of a part of the screen picked, and capture it to the inbox.
With FULL, of the whole main display (the one with the menu bar), at
once.  The entry is TITLE, or \"Screenshot\", with a link to the image,
and PROPS as for `ewc-org-capture', tagged `ewc-capture-screenshot-tags'
and the tags in PROPS.  Escape while picking cancels it."
  (require 'org)
  (let* ((dir (or ewc-capture-screenshot-directory
                  (expand-file-name "screenshots" org-directory)))
         (file (expand-file-name (format-time-string "screenshot-%Y%m%dT%H%M%S.png") dir))
         (props (ewc-capture--with-tags ewc-capture-screenshot-tags props)))
    (make-directory dir t)
    (make-process
     :name "ewc-screenshot" :command (list "screencapture" (if full "-m" "-i") file) :noquery t
     :sentinel (lambda (process _event)
                 (when (memq (process-status process) '(exit signal))
                   (if (file-exists-p file)
                       (ewc-org-capture-inbox (or title "Screenshot")
                                              (append (list :link (concat "[[file:"
                                                                          (abbreviate-file-name file)
                                                                          "]]"))
                                                      props))
                     (message "Screenshot cancelled")))))))

;;;; Voice commands

(phony-defun ewc-say-save-page ((| "save" "bookmark") (| "this" "the") "page"
                                (? (| "as" "called" "titled") (title earwig-text))
                                (? (mods (+ ewc--org-modifier))))
  "Capture the page of Chrome's front tab to the inbox, as a link.
save | bookmark this page [as | called | titled TITLE] [MODIFIERS]: the
heading is \"TITLE: \" and the link, which says the page's title.
MODIFIERS as for \"inbox\", \"with note TEXT\" for the body too."
  (ewc-capture-page title (apply #'append mods)))

(phony-defun ewc-say-clip ("clip" (| "that" "this" "it")
                           (? (mods (+ ewc--org-modifier))))
  "Capture the selected text, else the clipboard's, to the inbox, with where it's from.
MODIFIERS as for \"inbox\"."
  (ewc-capture-clip (apply #'append mods)))

(phony-defun ewc-say-screenshot ((? (full (| "full" "whole" "full screen")))
                                 (| "screenshot" "screen shot")
                                 (? (full2 (| "full screen" "whole screen"
                                              "of the screen" "of the whole screen")))
                                 (? "note")
                                 (? (? (| "about" "called")) (title earwig-text))
                                 (? (mods (+ ewc--org-modifier))))
  "Take a screenshot, of a part of the screen picked, to the inbox.
[full] screenshot [full screen] [note] [[about] TITLE] [MODIFIERS]: with
\"full\" or \"full screen\", of the whole main display, at once."
  (ewc-capture-screenshot title (apply #'append mods) (or full full2)))

(provide 'ewc-macos-capture)
;;; ewc-macos-capture.el ends here
