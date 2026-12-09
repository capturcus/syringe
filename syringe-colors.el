;;; syringe-colors.el --- The colors of syringe  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; Every color and every look of text that syringe chooses is in this
;; file.  To change one, change it here and load the file again, with
;; M-x load-file or with M-x eval-buffer in it: what is on the screen
;; changes at once.
;;
;; Each entry is a face: its name, what it is for, and its look.  The
;; look is a list of attributes:
;;
;;   :foreground "orange"     the color of the letters
;;   :background "gray30"     the color behind them
;;   :weight bold             bold letters
;;   :underline t             underlined letters
;;   :extend t                the background goes on to the edge of
;;                            the window, after the end of the line
;;   :inherit shadow          look as another face does
;;
;; M-x list-colors-display shows the colors and their names.  An entry
;; with no look at all leaves the text as it is.

;;; Code:

(defmacro syringe--face (name doc &rest look)
  "Define the face NAME, which DOC describes, with the attributes LOOK.
A face that exists already gets its new look too, which `defface'
alone would not give it: so loading this file again shows a change."
  (declare (indent 1) (doc-string 2))
  `(progn
     (defface ,name '((t ,@look)) ,doc :group 'syringe)
     (face-spec-set ',name '((t ,@look)) 'face-defface-spec)))

;;;; Conversations with the robot

(syringe--face syringe-user
  "Face of your messages in a conversation."
  :inherit font-lock-keyword-face)

(syringe--face syringe-robot
  "Face of the robot's messages in a conversation."
  :inherit font-lock-string-face)

(syringe--face syringe-error
  "Face of an error message in a conversation."
  :inherit error)

(syringe--face syringe-prompt
  "Face of the prompt in a conversation and in a thread."
  :inherit minibuffer-prompt)

(syringe--face syringe-link
  "Face of a link to a file or to a line of code.
A link also keeps the look of the text that it is in."
  :inherit button)

;;;; Dots

(syringe--face syringe-dot
  "Face of a dot whose conversation has nothing new."
  :foreground "DodgerBlue" :weight bold)

(syringe--face syringe-dot-thinking
  "Face of a dot whose conversation the robot is thinking about."
  :foreground "orange" :weight bold)

(syringe--face syringe-dot-unread
  "Face of a dot whose conversation has an answer you have not gone to."
  :foreground "green3" :weight bold)

(syringe--face syringe-dot-error
  "Face of a dot whose last message failed."
  :foreground "red" :weight bold)

(syringe--face syringe-dot-lost
  "Face of a dot whose line is not found in the code any more."
  :foreground "gray50" :weight bold)

(syringe--face syringe-pinned
  "Face of the border around a conversation that is pinned.
Only the color of its letters and its background are used.  A
window system, which draws the border as a line, gives the line the
color of the letters."
  :foreground "gold")

;;;; The code

(syringe--face syringe-jump
  "Face of the line of code that a jump has just come to.
It goes away with the next key."
  :inherit pulse-highlight-start-face)

;;;; The pull request

(syringe--face syringe-pull-request
  "Face of the line about the pull request above the diff."
  :background "gold" :foreground "black" :weight bold :extend t)

(syringe--face syringe-thread-folded
  "Face of the one line that shows a folded thread under a line of code.
Its background is behind the whole line.  The color of the letters
comes from the state of the thread, or from `syringe-dim'."
  :background "gray30" :extend t)

(syringe--face syringe-thread-author
  "Face of the name of who wrote a comment of a pull request."
  :weight bold)

(syringe--face syringe-thread-resolved
  "Face of a thread of a pull request that is resolved."
  :foreground "SeaGreen")

(syringe--face syringe-thread-outdated
  "Face of a thread of a pull request that GitHub calls outdated."
  :foreground "gray50")

(syringe--face syringe-thread-pending
  "Face of the word that marks a comment of yours as not submitted yet."
  :foreground "orange")

(syringe--face syringe-thread-local
  "Face of the words that mark a comment of yours that is not submitted yet,
when only this computer has it: Swarm keeps no pending comments."
  :foreground "LimeGreen")

(syringe--face syringe-thread-news
  "Face of what tells of a change of a pull request that you have not seen."
  :foreground "magenta" :weight bold)

(syringe--face syringe-dim
  "Face of what matters less in a thread and in the view.
That is a change that you have seen, the age of a comment, the line
of a folded thread, and the line under the title of the view."
  :inherit shadow)

;;;; The view of the pull request

(syringe--face syringe-title
  "Face of a title in the view: of the pull request, a commit, a thread."
  :weight bold)

(syringe--face syringe-rule
  "Face of the line of = signs before each comment and thread of the view.")

(syringe--face syringe-hunk-added
  "Face of an added line in the part of the diff that the view shows."
  :inherit diff-added)

(syringe--face syringe-hunk-removed
  "Face of a removed line in the part of the diff that the view shows."
  :inherit diff-removed)

(syringe--face syringe-hunk-context
  "Face of an unchanged line in the part of the diff that the view shows."
  :inherit diff-context)

(provide 'syringe-colors)
;;; syringe-colors.el ends here
