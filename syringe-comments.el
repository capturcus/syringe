;;; syringe-comments.el --- Writing comments on a pull request  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part writes to GitHub, and to Swarm in a review of a Perforce
;; workspace: comments, and what is done with a thread.

;;; Code:

(require 'syringe-core)
(require 'syringe-git)
(require 'syringe-gh)
(require 'syringe-popup)
(require 'syringe-chat)
(require 'syringe-diff)
(require 'syringe-github)
(require 'syringe-threads)

;;;; GitHub: writing

;; Nothing here reaches other people before `syringe-submit-review':
;; a comment is saved in your pending review, which GitHub shows only
;; to you.  Resolving a thread is the exception, and so is a change of
;; a task on Swarm.  After everything that is written, the pull request
;; is loaded again.

(defun syringe--pending-review ()
  "Return the name of your pending review, starting one if you have none.
Only GitHub has pending reviews.  A review on Swarm always has a name
here, its number."
  (or (plist-get syringe--pull-request :review)
      (let ((review (syringe--forge 'start-review syringe--root
                                    (plist-get syringe--pull-request :id))))
        (setq syringe--pull-request
              (plist-put syringe--pull-request :review review))
        review)))

(defun syringe--map-line (file line &rest revisions)
  "Return where LINE of FILE is on the new side of a diff, as (LINE . CHANGED).
The diff is the one that `git diff' prints for REVISIONS, and LINE is
counted on its old side.  CHANGED is non-nil if the diff changes the
line.  The line that is returned is then the one that came in its
place, or the line before the place if nothing came."
  (with-temp-buffer
    (insert (syringe--git-diff syringe--root
                               (append '("-U0") revisions (list "--" file))))
    (goto-char (point-min))
    (let ((shift 0)
          (landed nil))
      (while (re-search-forward
              "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \
\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
              nil t)
        (let* ((count (lambda (group)
                        (if (match-string group)
                            (string-to-number (match-string group))
                          1)))
               (start (string-to-number (match-string 1)))
               (old (funcall count 2))
               (new-start (string-to-number (match-string 3)))
               (new (funcall count 4))
               ;; A hunk without old lines adds its lines after START.
               (last (if (zerop old) start (+ start old -1))))
          (cond ((< last line)
                 (setq shift (+ shift (- new old))))
                ((and (> old 0) (<= start line))
                 (setq landed
                       (if (zerop new)
                           ;; A hunk without new lines names the line
                           ;; before the place.
                           (max new-start 1)
                         (+ new-start (min (- line start) (1- new)))))))))
      (if landed
          (cons landed t)
        (cons (+ line shift) nil)))))

(defun syringe-github-shows (path line side)
  "Return what the changes of the pull request show of LINE of PATH.
That is `line' if they show the line, `file' if they show only other
lines of the file, and nil if they do not change the file.  GitHub
takes a comment on a line, or on a file, only if the changes show it;
see `syringe-github-add-thread'.  LINE is counted in the newest commit
of the pull request, and with SIDE `left' in the code that the pull
request started from.

The changes are counted as GitHub shows them: all that the branch of
the pull request did since it left the branch that it goes into, with
three lines around each change.  If they cannot be had here, because
that branch is not in this repository, the value is `line': GitHub is
then the one to say."
  (let* ((pull syringe--pull-request)
         (head (plist-get pull :head))
         (start (syringe--git syringe--root "merge-base"
                              (plist-get pull :base) head))
         (diff (and start
                    (ignore-errors
                      (syringe--git-diff syringe--root
                                         (list "-U3" start head "--" path))))))
    (if (not diff)
        'line
      (with-temp-buffer
        (insert diff)
        (goto-char (point-min))
        (let ((shows nil)
              (left (eq side 'left)))
          (while (and (not (eq shows 'line))
                      (re-search-forward
                       "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \
\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
                       nil t))
            (let ((first (string-to-number (match-string (if left 1 3))))
                  (count (if-let* ((count (match-string (if left 2 4))))
                             (string-to-number count)
                           1)))
              (setq shows (if (and (<= first line) (< line (+ first count)))
                              'line
                            'file))))
          shows)))))

(defun syringe-github-line (thread)
  "Return where the comment of THREAD, a draft, goes on GitHub.
The value is (LINE SIDE OUTDATED).  GitHub counts a line in the
newest commit of the pull request, and a removed line in the code
that the pull request started from; SIDE is `left' for such a line.
OUTDATED is non-nil if the newest commit does not have the line as it
is here, because a later commit changed it: the comment then goes
where the line has gone, or next to where it was.  Signal an error
that says why if the line cannot take a comment at all."
  (let* ((pull syringe--pull-request)
         (head (plist-get pull :head))
         (path (syringe-thread-path thread))
         (kind (plist-get syringe--about :kind))
         (position (lambda ()
                     (or (syringe--thread-position thread)
                         (user-error "This line is not there any more")))))
    (unless (syringe--git syringe--root "cat-file" "-e"
                          (concat head "^{commit}"))
      (user-error "The newest commit of the pull request is not in this \
repository; fetch it first"))
    (if (eq (syringe-thread-side thread) 'left)
        (let* ((line (with-current-buffer syringe--diff-buffer
                       (save-excursion
                         (goto-char (funcall position))
                         (nth 1 (syringe--diff-line-info)))))
               (start (or (syringe--git syringe--root "merge-base"
                                        (plist-get pull :base) head)
                          (user-error "The branch that the pull request goes \
into is not in this repository; fetch it first")))
               (before (syringe--map-line path line kind start)))
          (if (cdr before)
              ;; The pull request did not start with this line: one of
              ;; its commits added the line and a later one removed it.
              (list (car (syringe--map-line path line kind head)) 'right t)
            (list (car before) 'left nil)))
      (let* ((line (with-current-buffer (find-file-noselect
                                         (expand-file-name path syringe--root))
                     (when (buffer-modified-p)
                       (user-error "Save %s first: GitHub counts the lines \
of the file as it is on disk"
                                   path))
                     (line-number-at-pos (funcall position) t)))
             (committed (syringe--map-line path line "-R" "HEAD")))
        (when (cdr committed)
          (user-error "This line is not committed, so the pull request does \
not have it"))
        (let ((newest (syringe--map-line path (car committed) "HEAD" head)))
          (list (car newest) 'right (cdr newest)))))))

(defun syringe--save-draft (thread text)
  "Save THREAD, a draft, on GitHub with TEXT as its first comment.
A comment that goes where its line has gone since starts by saying
so, with the line as it was.  If GitHub refuses the line, say why and
offer to make it a comment on the whole file.  A draft that was
started as a comment on the whole file is saved as one."
  (if (syringe-thread-whole thread)
      (syringe--forge 'add-thread syringe--root (syringe--pending-review)
                      (syringe-thread-path thread) nil nil text)
    (pcase-let ((`(,line ,side ,outdated) (syringe--forge 'line thread))
                (path (syringe-thread-path thread)))
      (condition-case err
          (syringe--forge
           'add-thread syringe--root (syringe--pending-review) path line side
           (if outdated
               (format "(Outdated: this is about a line %s: `%s`)\n\n%s"
                       (format (if (eq (syringe-thread-side thread) 'left)
                                   "that commit %s removed"
                                 "of commit %s")
                               (substring (syringe-thread-commit thread) 0 7))
                       (string-trim (syringe-thread-text thread))
                       text)
             text))
        (error
         (unless (y-or-n-p (format "%s  Comment on the whole file instead? "
                                   (error-message-string err)))
           (signal (car err) (cdr err)))
         (syringe--forge 'add-thread syringe--root (syringe--pending-review)
                         path nil nil text))))))

(defun syringe-add-comment ()
  "Start a comment on the current line of the diff or of a file of the review.
An empty thread appears under the line, with the cursor on its input
line.  Type the comment and save it with \\[syringe-github-save]; it
is then pending.  A thread that you leave without typing is given up.

Whether the line can take a comment is found out before anything is
typed.  A line that is not committed cannot: the pull request does
not have it, and so a review of the changes that are not committed
takes no comments at all.  If a later commit of the pull request
changed the line, the comment goes where the line has gone in the
newest code, and says that it is outdated.

GitHub takes a comment only on a line that the changes of the pull
request show: a changed line, or one of the three lines on each side
of a change.  On any other line of a changed file you are asked
whether to go on with a comment on the whole file.  That one is
pending like any other, and once it is saved it sits under the first
line of the file.  A file that the pull request does not change takes
no comment at all.

Swarm takes a comment on every line of a file of the review, and on
its newest version only.  So the file must be as that version has
it: with an older version unshelved, or with changes of your own in
the file, the line takes no comment.  A removed line that only an
earlier version has takes none either; see `syringe-diff-against'."
  (interactive)
  (syringe--pull-loaded)
  (when (eq (plist-get syringe--about :kind) 'unstaged)
    (user-error "A comment goes on a commit of the pull request, and this \
review is of changes that are not committed"))
  (let ((thread
         (cond ((derived-mode-p 'syringe-diff-mode)
                (pcase (syringe--diff-line-info)
                  (`(,file ,number ,kind)
                   (syringe--thread-create
                    :path file
                    :line number
                    :side (if (eq kind ?-) 'left 'right)
                    :text (buffer-substring-no-properties (1+ (pos-bol))
                                                          (pos-eol))))
                  (_ (user-error "This line of the diff is not a line of \
a file"))))
               ((syringe--in-review-p)
                (syringe--thread-create
                 :path (file-relative-name buffer-file-name syringe--root)
                 :line (line-number-at-pos nil t)
                 :side 'right
                 :text (buffer-substring-no-properties (pos-bol) (pos-eol))))
               (t (user-error "A comment goes on a line of the diff or of \
a file of the review")))))
    (pcase-let* ((`(,line ,side ,outdated) (syringe--forge 'line thread))
                 (shows (syringe--forge 'shows (syringe-thread-path thread)
                                        line side)))
      (cond
       ((not shows)
        (user-error "GitHub takes no comment in this file: the pull \
request does not change it"))
       ((and (eq shows 'file)
             (not (y-or-n-p "GitHub takes no comment on this line: the \
changes of the pull request do not show it.  Comment on the whole file \
instead? ")))
        (message "No comment was started"))
       (t
        (setf (syringe-thread-id thread)
              (format "draft %d" (cl-incf syringe--draft-count))
              ;; A review of a Perforce workspace belongs to no commit;
              ;; there the comment is on the newest version.
              (syringe-thread-commit thread)
              (or (plist-get syringe--about :commit)
                  (format "%s" (plist-get syringe--pull-request :head)))
              (syringe-thread-whole thread) (eq shows 'file)
              ;; A comment on the whole file has no line to be out of
              ;; date.
              (syringe-thread-outdated thread) (and (eq shows 'line)
                                                    outdated))
        (when (syringe-thread-outdated thread)
          (message "A later commit changed this line.  The comment goes \
on line %d of the newest code and says that it is outdated."
                   line))
        (setq syringe--drafts (append syringe--drafts (list thread)))
        (syringe--put-all-threads)
        (syringe--enter-thread thread))))))

(defun syringe-github-save ()
  "Save the text that is typed after the prompt at point as a pending comment.
It becomes a reply in its thread, or the first comment of a thread
that you started with `syringe-add-comment', or the new text of a comment
that you are editing.  GitHub keeps it in your pending review, which
only you see, until `syringe-submit-review'.  If GitHub refuses, the
text stays where it is and the reason is shown.  Swarm has no pending
reviews: in a review on Swarm the comment is kept on this computer
until then."
  (interactive)
  (pcase-let* ((`(,thread ,start ,end)
                (or (syringe--input)
                    (user-error "Type a comment after a prompt first")))
               (text (string-trim (buffer-substring-no-properties start end)))
               (id (syringe-thread-id thread))
               (editing (cdr (assoc id syringe--editing))))
    (when (string-empty-p text)
      (user-error "Type a comment first"))
    (cond (editing
           (syringe--forge 'edit syringe--root (syringe-comment-id editing)
                           text))
          ((syringe--draft-p thread)
           (syringe--save-draft thread text))
          (t
           (syringe--forge 'reply syringe--root (syringe--pending-review)
                           id text)))
    (delete-region start end)
    (setq syringe--editing (assoc-delete-all id syringe--editing)
          syringe--drafts (delq thread syringe--drafts))
    (syringe--github-load)))

(defun syringe-edit-comment ()
  "Put the text of your pending comment at point into the input line.
Change it there; \\[syringe-github-save] then saves the new text in
place of the old.  Call this again in the thread to give the change
up."
  (interactive)
  (let* ((thread (or (syringe--thread-here)
                     (user-error "There is no thread here")))
         (id (syringe-thread-id thread))
         (comment (get-text-property (pos-bol) 'syringe-comment))
         (text (cond ((assoc id syringe--editing)
                      (setq syringe--editing
                            (assoc-delete-all id syringe--editing))
                      "")
                     ((and comment
                           (eq (syringe-comment-state comment) 'pending))
                      (push (cons id comment) syringe--editing)
                      (syringe-comment-body comment))
                     (t (user-error "Only a pending comment of yours can \
be edited")))))
    (syringe--go-to-input thread)
    (pcase-let ((`(,_ ,start ,end) (syringe--input)))
      (delete-region start end)
      (insert text))
    ;; The prompt says whether a comment is being edited.
    (syringe--redraw)
    (syringe--go-to-input thread)))

(defun syringe-delete-comment ()
  "Delete your pending comment at point.
On a thread that is not saved yet, give the thread up."
  (interactive)
  (let ((thread (syringe--thread-here))
        (comment (get-text-property (pos-bol) 'syringe-comment)))
    (cond ((and thread (syringe--draft-p thread))
           (setq syringe--drafts (delq thread syringe--drafts))
           (syringe--github-show))
          ((not (and comment (eq (syringe-comment-state comment) 'pending)))
           (user-error "Only a pending comment of yours can be deleted"))
          ((y-or-n-p "Delete this pending comment? ")
           (syringe--forge 'delete syringe--root (syringe-comment-id comment))
           (syringe--github-load)))))

(defun syringe-resolve-thread ()
  "Resolve the thread at point or under the current line, or reopen it.
This takes effect on GitHub at once.  Swarm has no resolved threads;
see `syringe-advance-task'."
  (interactive)
  (let* ((thread (or (syringe--thread-here)
                     (user-error "There is no thread here")))
         (resolve (not (syringe-thread-resolved thread))))
    (when (syringe--draft-p thread)
      (user-error "This thread is not saved yet"))
    (when (syringe--thread-task thread)
      (user-error "On Swarm a thread has a task in place of this; see \
`syringe-advance-task'"))
    (syringe--forge 'resolve syringe--root (syringe-thread-id thread) resolve)
    ;; GitHub does not tell who reopened a thread; note here that it
    ;; was you, so that it is no news.
    (syringe--see (list :slot :threads
                        :id (syringe-thread-id thread)
                        :value (list resolve (syringe-thread-outdated thread))
                        :seen nil))
    (syringe--github-load)))

(defun syringe--set-task (next)
  "Give the comment at point the task state that the function NEXT chooses.
That is the comment at point, or the first comment of the thread at
point or under the current line.  NEXT gets the state that the task
has, see `syringe-comment', and returns the new one.  This takes
effect on Swarm at once."
  (let* ((thread (syringe--thread-here))
         (comment (or (and (derived-mode-p 'syringe-github-mode)
                           (get-text-property (pos-bol) 'syringe-comment))
                      (and thread (car (syringe-thread-comments thread)))
                      (user-error "There is no comment here")))
         (state (funcall next
                         (or (syringe-comment-task comment)
                             (user-error "Only Swarm has tasks; see \
`syringe-resolve-thread'")))))
    (syringe--forge 'task syringe--root (syringe-comment-id comment) state)
    ;; Swarm does not tell who changed a task; note here that it was
    ;; you, so that it is no news.
    (when (and thread (eq comment (car (syringe-thread-comments thread))))
      (syringe--see (list :slot :threads
                          :id (syringe-thread-id thread)
                          :value (list state (syringe-thread-outdated thread))
                          :seen nil)))
    (syringe--github-load)))

(defun syringe-advance-task ()
  "Move the task of the comment at point a step on, on Swarm.
A comment that is no task becomes an open one, an open task becomes
addressed, and an addressed one verified.  A thread whose first
comment is a verified task is folded and skipped as a resolved thread
is on GitHub.  See `syringe--set-task' for which comment is meant."
  (interactive)
  (syringe--set-task
   (lambda (task)
     (pcase task
       ('comment 'open)
       ('open 'addressed)
       ('addressed 'verified)
       (_ (user-error "This task is verified already"))))))

(defun syringe-reopen-task ()
  "Make the task of the comment at point an open one again, on Swarm.
See `syringe--set-task' for which comment is meant."
  (interactive)
  (syringe--set-task
   (lambda (task)
     (if (memq task '(addressed verified))
         'open
       (user-error "Only a task that is addressed or verified can be \
reopened")))))

(defun syringe-toggle-task ()
  "Make the comment at point a task, or a task a plain comment, on Swarm.
See `syringe--set-task' for which comment is meant."
  (interactive)
  (syringe--set-task (lambda (task) (if (eq task 'comment) 'open 'comment))))

(defun syringe-browse-thread ()
  "Open the comment at point in the browser.
Where there is no comment, open the thread at point or under the
current line, and where there is no thread the pull request."
  (interactive)
  (syringe--pull-loaded)
  (let* ((thread (syringe--thread-here))
         (comment (or (and (derived-mode-p 'syringe-github-mode)
                           (get-text-property (pos-bol) 'syringe-comment))
                      (and thread (car (syringe-thread-comments thread))))))
    (browse-url (if comment
                    (syringe-comment-url comment)
                  (plist-get syringe--pull-request :url)))))

(defvar-local syringe--verdict nil
  "The verdict of the review whose summary is typed in this buffer.")

(defvar-keymap syringe-summary-mode-map
  "C-c C-c" #'syringe-summary-done
  "C-c C-k" #'syringe-summary-give-up)

(define-derived-mode syringe-summary-mode nil "Syringe-Summary"
  "Major mode for the summary of a review, which is typed in the popup.
\\[syringe-summary-done] goes on with what is typed, which may be
nothing; \\[syringe-summary-give-up] gives the review up."
  (setq header-line-format
        (substitute-command-keys
         " The summary of your review.  \\[syringe-summary-done] goes on, \
\\[syringe-summary-give-up] gives up.")
        mode-line-format nil)
  (add-hook 'post-command-hook #'syringe--chat-fit nil t)
  (add-hook 'kill-buffer-hook #'syringe--leave-popup nil t))

(defun syringe--verdict-words (verdict)
  "Return VERDICT as it is shown: `request-changes' is \"request changes\"."
  (string-replace "-" " " (symbol-name verdict)))

(defun syringe-submit-review ()
  "Submit your pending comments to GitHub as one review.
Ask for the verdict, then open the popup for a summary, which may
stay empty.  This sends nothing yet.  In the popup, \
\\<syringe-summary-mode-map>\\[syringe-summary-done]
goes on and \\[syringe-summary-give-up] gives the review up.

Until then the popup shows the summary wherever the cursor goes,
`syringe-open-conversation' goes in and out of it, the conversations
of dots do not open and no new dot can be made.

If a summary is being typed already, it keeps its text and gets the
new verdict.

On Swarm the verdict is a vote, and the summary becomes a comment on
the review.  Your pending comments, which only this computer has
until now, are sent first; see `syringe-swarm-submit'."
  (interactive)
  (syringe--pull-loaded)
  ;; The command ends here and the keys of the popup do the rest.  It
  ;; does not wait for the summary in a recursive edit: other packages
  ;; hook into those and expect an ordinary frame, which the popup is
  ;; not.
  (let* ((verdict (syringe--choose "Verdict: "
                                   (syringe--forge 'verdicts)
                                   #'syringe--verdict-words))
         (buffer (get-buffer-create syringe--summary-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'syringe-summary-mode)
        (syringe-summary-mode))
      (setq syringe--verdict verdict))
    (syringe--popup-enter (syringe--popup-display buffer))))

(defun syringe-summary-done ()
  "Go on with the review whose summary is typed in this buffer.
Close the popup and ask once more before anything is sent.  From then
on other people see the comments."
  (interactive)
  (let ((verdict syringe--verdict)
        (summary (string-trim (buffer-string)))
        (count (length (syringe--pending-comments))))
    (kill-buffer)
    (when (y-or-n-p (format "Submit %d comment%s as \"%s\"? "
                            count (if (= count 1) "" "s")
                            (syringe--verdict-words verdict)))
      ;; What was sent before a failure is on the site all the same.
      (unwind-protect
          (progn
            (syringe--forge 'submit syringe--root
                            (plist-get syringe--pull-request :id)
                            (plist-get syringe--pull-request :review)
                            verdict summary)
            ;; On Swarm, this is the version to take the next diff
            ;; against; see `syringe-diff-against'.
            (when-let* ((have (plist-get syringe--pull-request :have)))
              (setq syringe--seen (plist-put syringe--seen :reviewed have))))
        (syringe--github-load)))))

(defun syringe-summary-give-up ()
  "Give up the review whose summary is typed in this buffer.
Nothing is sent, and your comments stay pending."
  (interactive)
  (kill-buffer)
  (message "Nothing was submitted"))

(provide 'syringe-comments)
;;; syringe-comments.el ends here
