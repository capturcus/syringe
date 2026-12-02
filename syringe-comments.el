;;; syringe-comments.el --- Writing comments on a pull request  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part writes to GitHub: comments, and what is done with a thread.

;;; Code:

(require 'syringe-core)
(require 'syringe-gh)
(require 'syringe-github)
(require 'syringe-threads)

;;;; GitHub: writing

;; Nothing here reaches other people: a comment is saved in your
;; pending review, which GitHub shows only to you.  After everything
;; that is written, the pull request is loaded again.

(defun syringe--pending-review ()
  "Return the name of your pending review, starting one if you have none."
  (or (plist-get syringe--pull-request :review)
      (let ((review (syringe-github-start-review
                     syringe--root (plist-get syringe--pull-request :id))))
        (setq syringe--pull-request
              (plist-put syringe--pull-request :review review))
        review)))

(defun syringe-github-save ()
  "Save the text that is typed after the prompt at point as a pending comment.
It becomes a reply in its thread.  GitHub keeps it in your pending
review, which only you see.  If GitHub refuses, the text stays where
it is and the reason is shown."
  (interactive)
  (pcase-let* ((`(,thread ,start ,end)
                (or (syringe--input)
                    (user-error "Type a comment after a prompt first")))
               (text (string-trim (buffer-substring-no-properties start end)))
               (id (syringe-thread-id thread)))
    (when (string-empty-p text)
      (user-error "Type a comment first"))
    (syringe-github-reply syringe--root (syringe--pending-review) id text)
    (delete-region start end)
    (syringe--github-load)))

(provide 'syringe-comments)
;;; syringe-comments.el ends here
