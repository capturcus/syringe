;;; syringe-view.el --- The view of a pull request  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has the view that shows a whole pull request in one buffer.

;;; Code:

(require 'syringe-core)
(require 'syringe-popup)
(require 'syringe-chat)
(require 'syringe-diff)
(require 'syringe-github)
(require 'syringe-threads)

;;;; GitHub: the view of the pull request

(defun syringe--view-threads ()
  "Return the threads that the view shows, in the order of the code.
That is by commit, as the pull request has its commits, then by file
and then by line.  The view of the pending comments shows the threads
with a comment of yours that is not submitted and the drafts, and
the view of the unseen changes the threads with news."
  (let ((commits (mapcar #'car (plist-get syringe--pull-request :commits))))
    (sort (seq-filter
           (lambda (thread)
             (pcase syringe--filter
               ('pending (or (syringe--draft-p thread)
                             (seq-some (lambda (comment)
                                         (eq (syringe-comment-state comment)
                                             'pending))
                                       (syringe-thread-comments thread))))
               ('unseen (syringe--thread-changes thread))
               (_ t)))
           (syringe--threads))
          :key (lambda (thread)
                 (list (or (seq-position commits (syringe-thread-commit thread))
                           (length commits))
                       (syringe-thread-path thread)
                       (or (syringe-thread-line thread) 0))))))

(defvar-local syringe--view-width nil
  "How many columns wide the view was drawn.
The lines between its comments and threads are that long.")

(defun syringe--view-window-width ()
  "Return how long a line can be in the window of the view, in columns.
If several windows show the view, that is in the narrowest of them.
The value may be a few columns less than what fits, never more: a
line that is too long would go on in the next line."
  (let ((windows (or (get-buffer-window-list nil nil t)
                     (list (selected-window))))
        ;; Line numbers take columns of the window: the widest number
        ;; and a column on each side of it.  How wide the number is
        ;; depends on the lines that are on the screen, so allow for
        ;; five digits.
        (numbers (if display-line-numbers
                     (+ 2 (max 5 (if (integerp display-line-numbers-width)
                                     display-line-numbers-width
                                   0)))
                   0)))
    ;; A terminal keeps the last column for the mark of a line that
    ;; goes on.
    (max 1 (- (apply #'min (mapcar #'window-body-width windows))
              (if (display-graphic-p) 0 1)
              numbers))))

(defun syringe--view-fit ()
  "Draw the view again if its window has got another width.
This runs when the windows change: the lines between the comments
and threads of the view go from one edge of its window to the other."
  ;; An error here would make Emacs drop this function from the hook.
  (with-demoted-errors "Syringe: %S"
    (when (and syringe--pull-request
               (not (eql syringe--view-width (syringe--view-window-width))))
      (syringe--redraw))))

(defun syringe--insert-view (typed)
  "Insert the view of the pull request, as `syringe--filter' says.
First comes what concerns the whole pull request, then the threads;
see `syringe--view-threads'.  A line of = signs across the window
stands before every comment that is in no thread and before every
thread.  TYPED is as for `syringe--insert-thread'."
  (setq syringe--view-width (syringe--view-window-width))
  (let* ((pull syringe--pull-request)
         (dim (eq syringe--filter 'unseen))
         (rule (propertize (make-string syringe--view-width ?=)
                           'syringe-rule t))
         (whole (lambda (text &optional face change)
                  (syringe--insert (propertize (concat text "\n") 'face face)
                                   'syringe-item "pull request"
                                   'syringe-change change)))
         (commit nil))
    (funcall whole (format "Pull request #%d: %s"
                           syringe--pull-number (plist-get pull :title))
             'syringe-title)
    (funcall whole (format "%s  by %s  %s"
                           (plist-get pull :state) (plist-get pull :author)
                           (plist-get pull :url))
             'syringe-dim)
    (dolist (change syringe--changes)
      (unless (or (plist-get change :thread)
                  (memq (plist-get change :kind) '(comment review edited
                                                           dismissed)))
        (funcall whole (syringe--change-label change)
                 (syringe--news-face change) change)))
    (unless syringe--filter
      (funcall whole "")
      (let ((start (point)))
        (dolist (line (split-string (syringe--shown-text
                                     (or (plist-get pull :body) ""))
                                    "\n"))
          (funcall whole line))
        (syringe--add-links start (point) t)))
    (dolist (comment (plist-get pull :comments))
      (let ((change (seq-find
                     (lambda (change)
                       (equal (plist-get change :id)
                              (syringe-comment-id comment)))
                     syringe--changes)))
        (when (pcase syringe--filter
                ('pending nil)
                ('unseen change)
                (_ t))
          (funcall whole rule 'syringe-rule)
          (syringe--insert-comment comment nil change nil))))
    (dolist (thread (syringe--view-threads))
      (let ((id (syringe-thread-id thread)))
        (unless (equal commit (syringe-thread-commit thread))
          (setq commit (syringe-thread-commit thread))
          (funcall whole "")
          (funcall whole (concat "commit " (syringe--commit-name commit))
                   'syringe-title))
        (syringe--insert (propertize (concat rule "\n") 'face 'syringe-rule)
                         'syringe-item id 'syringe-thread thread)
        (syringe--insert (propertize (concat (syringe--thread-title thread)
                                             "\n")
                                     'face 'syringe-title)
                         'syringe-item id 'syringe-thread thread)
        ;; The first line of the part of the diff says only where it is.
        (dolist (line (last (cdr (split-string (or (syringe-thread-hunk thread)
                                                   "")
                                               "\n" t))
                            (1+ syringe--context)))
          (syringe--insert (propertize (concat line "\n")
                                       'face (pcase (aref line 0)
                                               (?+ 'syringe-hunk-added)
                                               (?- 'syringe-hunk-removed)
                                               (_ 'syringe-hunk-context)))
                           'syringe-item id 'syringe-thread thread))
        (syringe--insert-thread thread dim typed)))))

(defun syringe--show-view (filter)
  "Show the view of the pull request in the selected window, with FILTER.
See `syringe--filter'."
  (unless syringe--pull-request
    (user-error "No pull request is loaded"))
  (pop-to-buffer-same-window (get-buffer-create syringe--view-buffer))
  (unless (derived-mode-p 'syringe-github-mode)
    (syringe-github-mode))
  (add-hook 'window-configuration-change-hook #'syringe--view-fit nil t)
  (setq syringe--filter filter)
  (syringe--redraw))

(defun syringe-pull-request ()
  "Show the whole pull request of the review in a view of its own.
The view has the description, the general comments and the summaries
of the reviews, and then every thread with the part of the diff that
GitHub keeps with it, in the order of the code.  RET on a thread goes
to its line in the code, and q leaves the view.  A dot can sit on any
line."
  (interactive)
  (syringe--show-view nil))

(defun syringe-pending-comments ()
  "Show your comments that are not submitted yet, each in its thread.
This is the view of `syringe-pull-request' with only those threads.
`syringe-submit-review' submits them all."
  (interactive)
  (syringe--show-view 'pending))

(defun syringe-unseen-changes ()
  "Show what has changed in the pull request since you last saw it.
This is the view of `syringe-pull-request' with only the threads and
comments that have news.  What you have seen is dimmed and the news
is marked.  A change is seen once the cursor has been on it;
`syringe-mark-all-seen' sees them all."
  (interactive)
  (syringe--show-view 'unseen))

(defun syringe-mark-all-seen ()
  "Note every change of the pull request as seen."
  (interactive)
  (mapc #'syringe--see (syringe--unseen))
  (syringe--github-show)
  (syringe--save))

(defun syringe-github-quit ()
  "Leave the view of the pull request, or the window of a thread."
  (interactive)
  (if syringe--thread
      (syringe-open-thread)
    (quit-window)))

(defun syringe-github-refresh ()
  "Load the pull request of the review from GitHub again."
  (interactive)
  (syringe--github-load))

(defun syringe--thread-in-code (thread)
  "Return where the line of THREAD is in the code, as (BUFFER . POSITION).
BUFFER visits the file of the thread, or is the diff for a line that
only the diff has.  Return nil if the code that is checked out does
not have the line."
  (let* ((path (expand-file-name (syringe-thread-path thread) syringe--root))
         (candidates (list (and (eq (syringe-thread-side thread) 'right)
                                (file-regular-p path)
                                (find-file-noselect path))
                           (get-buffer syringe--diff-buffer))))
    (seq-some (lambda (buffer)
                (when-let* ((buffer)
                            (position (with-current-buffer buffer
                                        (syringe--thread-position thread))))
                  (cons buffer position)))
              candidates)))

(defun syringe--go-to-code (place)
  "Go to PLACE in the code; see `syringe--thread-in-code'."
  (when (frame-parent)
    (select-frame-set-input-focus (frame-parent)))
  (if (equal (buffer-name (car place)) syringe--diff-buffer)
      (progn
        (syringe--show-diff-buffer)
        (goto-char (cdr place)))
    (syringe--show-code (car place) (cdr place) t)))

(defun syringe-github-visit ()
  "Go to the line in the code that the thread at point is about.
If the code that is checked out does not have the line, say which
commit the thread was started on.  On a link, go where it leads."
  (interactive)
  (if (button-at (point))
      (push-button)
    (let* ((thread (or (syringe--thread-here)
                       (user-error "There is no thread here")))
           (place (syringe--thread-in-code thread)))
      (unless place
        (user-error "The code that is checked out does not have the line of \
this thread; the thread was started on commit %s"
                    (syringe--commit-name (syringe-thread-commit thread))))
      (syringe--go-to-code place))))

(defun syringe--thread-label (thread)
  "Return the line that shows THREAD in the list of threads."
  (let ((first (car (syringe-thread-comments thread))))
    (format "%-10s %-28s %s: %s"
            (cond ((syringe-thread-resolved thread) "resolved")
                  ((syringe-thread-outdated thread) "outdated")
                  ((syringe--thread-changes thread) "news")
                  (t ""))
            (syringe--thread-title thread)
            (if first (syringe-comment-author first) "you")
            (truncate-string-to-width
             (string-replace "\n" " " (if first
                                          (syringe--shown-text
                                           (syringe-comment-body first))
                                        ""))
             60 nil nil t))))

(defun syringe-list-threads ()
  "Choose a thread of the pull request from a list and go to it.
Go to its line in the code if the code that is checked out has the
line, and else to the thread in the view of the pull request."
  (interactive)
  (let ((thread (syringe--choose
                 "Thread: "
                 (or (syringe--threads)
                     (user-error "The pull request has no threads"))
                 #'syringe--thread-label)))
    (when thread
      (if-let* ((place (syringe--thread-in-code thread)))
          (syringe--go-to-code place)
        (syringe--show-view nil)
        (when-let* ((match (save-excursion
                             (goto-char (point-min))
                             (text-property-search-forward 'syringe-thread
                                                           thread #'eq))))
          (goto-char (prop-match-beginning match)))))))

(provide 'syringe-view)
;;; syringe-view.el ends here
