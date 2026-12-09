;;; syringe.el --- Review a diff next to the live code, with a robot in a popup  -*- lexical-binding: t; -*-

;; Version: 0.1
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:

;; Syringe helps you understand a change by reading it yourself.
;; A review uses two windows and a popup:
;;
;;   diff          what changed, under the messages of its commits; RET
;;                 goes to that place in the live code
;;   live code     the real files, to read around in and to edit
;;   conversation  a chat with the robot about one line, in a popup
;;                 that floats over the windows
;;
;; A dot in the left margin marks a line that has a conversation.  A
;; line that is both in the diff and in the live code has a dot in both
;; places, and the two dots share one conversation.  When point comes
;; to a line with a dot, the popup opens with that conversation, beside
;; the window you are in and as high as the conversation, and when
;; point leaves the line it closes.  The cursor stays in the code;
;; `syringe-open-conversation' takes it into the popup and back.  The
;; color of a dot tells the state of its conversation:
;;
;;   blue    nothing new
;;   orange  the robot is thinking
;;   green   the robot has answered and you have not gone there yet
;;   red     the last message failed
;;   gray    the line is lost: it was deleted or rewritten beyond recognition
;;
;; A review is alive.  You edit the code, and so may other programs.
;; The diff is taken again whenever a file of the repository is saved
;; or read again from disk, and the conversations stay.  A dot follows
;; its line: a conversation remembers the text of its line and of the
;; lines around it, and looks for the line again when the code changes.
;;
;; The robot is a coding agent that can read the repository but not
;; change it, except for syringe-notes.md in its root: there it notes
;; what you ask it to write down.  When a review starts, one robot
;; session reads the diff.
;; All the conversations are held in that session, so in each of them
;; the robot knows what was said in the others.  It answers one message
;; at a time; a message that is sent meanwhile waits for its turn.
;; In an answer, a reference such as src/main.c:42 is a link: move the
;; cursor onto it and press RET to go to that line in the live code.
;; The conversation is then pinned: it stays on the screen beside the
;; code until `syringe-pin-conversation' lets it go.
;;
;; The windows are recognized by what they show, not by where they are:
;; resize them, move buffers between them, close and reopen them.  The
;; popup is a child frame, which a terminal can show since Emacs 31.
;;
;; A review can show the pull request on GitHub that its commit belongs
;; to.  That needs the GitHub CLI, gh, signed in.  A review thread sits
;; under its line, in the diff and in the live code, in a small window
;; of its own.  The keys that move the cursor up and down a line take it
;; through a thread that is not folded, line by line;
;; `syringe-open-thread' takes it straight in, to the first news, and
;; back.  In there you read the comments, type a reply on the
;; input line and save it with C-c C-c, and put dots on comments to ask
;; the robot about them.  What you save is a pending comment: GitHub
;; keeps it in your pending review, which only you see, until
;; `syringe-submit-review'.  A view shows the whole pull request, your
;; pending comments, or what has changed since you last looked.  The
;; robot may read GitHub, and is told never to write there.
;;
;; The code can also be in a Perforce workspace, and its review on
;; Swarm.  That needs the p4 program, logged in, and curl; Swarm is
;; reached with your Perforce login and no password.  `syringe-start'
;; then takes the number of a review on Swarm, which you have unshelved
;; into the workspace yourself, or of a pending changelist.  The diff
;; shows the open files against what the workspace has of the depot.
;; A review on Swarm is shown as a pull request is, and the same
;; commands work on it, with these differences:
;;
;;   - Swarm keeps no pending comments.  Yours are kept on this
;;     computer until `syringe-submit-review' sends them, and are
;;     marked "pending (local)".
;;   - A comment goes on the newest version of the review, so the
;;     workspace must have that version.
;;   - Swarm has tasks where GitHub has resolved threads; a thread
;;     whose first comment is a verified task counts as resolved.
;;   - The verdict of a review is a vote.
;;   - A review has versions.  One saved review follows them all, and
;;     `syringe-diff-against' shows what has changed since an earlier
;;     one.
;;
;; Commands.  None of them is bound to a key; bind them in your init file.
;;
;;   syringe-start              start a review of what has changed since a
;;                              revision, such as HEAD~1 for the last commit,
;;                              or with no revision of what is not staged
;;   syringe-toggle-dot         put a dot on this line and open its
;;                              conversation, or remove the dot that is there
;;   syringe-open-conversation  take the cursor into the conversation that
;;                              is open, or back out of it
;;   syringe-pin-conversation   keep the conversation that is open on the
;;                              screen wherever the cursor goes, or let go
;;   syringe-next-dot           jump to the next dot
;;   syringe-previous-dot       jump to the previous dot
;;   syringe-list-dots          choose a dot from a list and jump to it
;;   syringe-next-link          in a conversation, a thread or the view, go
;;                              to the next link
;;   syringe-previous-link      go to the previous link
;;   syringe-chat-abort         in a conversation, stop the robot's work on
;;                              your last message
;;   syringe-restore            open a saved review
;;
;; For the pull request:
;;
;;   syringe-open-thread        go into the thread under this line, or
;;                              come back from a thread
;;   syringe-goto-relative-line go to the line a relative line number
;;                              away, or with a dot, as in 3.2, to a
;;                              line of a thread
;;   syringe-next-thread        go to the next thread that is not resolved;
;;                              in the view, to the next comment or thread
;;   syringe-previous-thread    go to the previous one
;;   syringe-list-threads       choose a thread from a list and go to it
;;   syringe-fold-thread        fold a thread into one line, or unfold it
;;   syringe-add-comment        start a comment on this line
;;   syringe-edit-comment       change a pending comment of yours
;;   syringe-delete-comment     delete a pending comment of yours
;;   syringe-resolve-thread     resolve a thread, or reopen it
;;   syringe-browse-thread      open a comment or a thread in the browser
;;   syringe-pull-request       show the whole pull request in a view
;;   syringe-pending-comments   show your pending comments in the view
;;   syringe-unseen-changes     show what has changed since you last looked
;;   syringe-mark-all-seen      note every change as seen
;;   syringe-submit-review      submit your pending comments as one review
;;   syringe-choose-pull-request
;;                              show another pull request, or none
;;
;; For a review on Swarm:
;;
;;   syringe-diff-against       take the diff against an earlier version of
;;                              the review, or against its base again
;;   syringe-advance-task       make a comment a task, an open task
;;                              addressed, an addressed one verified
;;   syringe-reopen-task        make a task open again
;;   syringe-toggle-task        make a comment a task, or a task a comment
;;
;; A review is saved as you go, in the directory syringe inside the
;; repository's .git, so it is never committed.  A review belongs to
;; the commit that was checked out when it started: starting a review
;; on a commit that already has a saved review opens that one again.
;; What is kept about a pull request is in the directory github next to
;; the saved reviews.  A Perforce workspace has no such place: its
;; reviews are in `syringe-p4-reviews', and a review there belongs to
;; no commit.  What is kept about a review on Swarm is in the directory
;; swarm next to them, with your pending comments.

;;; Code:

;; The parts of syringe are in the files next to this one.  This lets
;; Emacs find them also when this file is loaded by its name.
(eval-and-compile
  (add-to-list 'load-path
               (file-name-directory (or load-file-name
                                        (bound-and-true-p
                                         byte-compile-current-file)
                                        buffer-file-name))))

(require 'syringe-colors)
(require 'syringe-core)
(require 'syringe-git)
(require 'syringe-p4)
(require 'syringe-engine)
(require 'syringe-gh)
(require 'syringe-popup)
(require 'syringe-dots)
(require 'syringe-chat)
(require 'syringe-diff)
(require 'syringe-robot)
(require 'syringe-swarm)
(require 'syringe-reviews)
(require 'syringe-github)
(require 'syringe-threads)
(require 'syringe-view)
(require 'syringe-comments)

(defun syringe--locate (directory)
  "Return what holds the code in DIRECTORY and its root, as (SYSTEM . ROOT).
SYSTEM is `git' or `p4'.  If DIRECTORY is in a git repository and in
a Perforce workspace at once, ask which of the two is meant."
  (let ((found (cl-loop for system in '(git p4)
                        for root = (syringe--vc system 'root directory)
                        when root collect (cons system root))))
    (cond ((null found)
           (user-error "No git repository and no Perforce workspace at %s"
                       directory))
          ((cdr found)
           (syringe--choose "Review the code of: " found
                            (pcase-lambda (`(,system . ,root))
                              (format "the %s at %s"
                                      (pcase system
                                        ('git "git repository")
                                        ('p4 "Perforce workspace"))
                                      root))))
          (t (car found)))))

(defun syringe--read-location ()
  "Return what holds the code to review and its root; see `syringe--locate'.
That is of the current directory, or of one that the user names if
the current directory is in no git repository and in no Perforce
workspace."
  (syringe--locate
   (if (seq-some (lambda (system)
                   (syringe--vc system 'root default-directory))
                 '(git p4))
       default-directory
     (read-directory-name "Git repository or Perforce workspace: "))))

(defun syringe--start (root kind)
  "Start a review of KIND in the repository or workspace at ROOT.
See `syringe--vc' for KIND.  Show the diff in the selected window, or
in the window that already shows a diff.  The code window appears
when it is first needed.

In git a review belongs to the commit that is checked out.  If the
open review is this one already, only take its diff again.  If a
review of this kind and commit is saved, open it, with its
conversations.  Else start a new one and have the robot read the
diff.  The review that was open is saved and closed.

The review is saved as you go, and its diff follows the code: see
`syringe--refresh-diff'."
  (let* ((system (syringe--system kind))
         (commit (syringe--vc system 'commit root))
         (this (lambda (about)
                 (and (equal kind (plist-get about :kind))
                      (equal commit (plist-get about :commit)))))
         (saved nil))
    (cond ((and syringe--file
                (equal root syringe--root)
                (funcall this syringe--about)
                (get-buffer syringe--diff-buffer))
           (syringe--refresh-diff))
          ((setq saved
                 (seq-find (lambda (file)
                             (funcall this (plist-get
                                            (ignore-errors
                                              (read (syringe--read-text file)))
                                            :about)))
                           (syringe--review-files system root)))
           (syringe--open-review saved root)
           (syringe--refresh-diff)
           (message "Syringe: opened the saved review of this %s"
                    (if commit "commit" (car kind))))
          (t
           (let ((diff (syringe--vc system 'changes root kind nil)))
             (when (string-empty-p diff)
               (user-error "Nothing to review: %s"
                           (syringe--vc system 'nothing kind)))
             (syringe--new-review root diff kind commit))))
    (syringe--show-diff-buffer)))

;;;###autoload
(defun syringe-start (directory &optional revision system)
  "Start a review of the changes since REVISION in the repository of DIRECTORY.
The diff shows everything between REVISION and the files as they are
now: the commits that came after it, and on top of them your work
that is not committed, with the new files that git does not track.
It is what `git diff REVISION' prints, and it is taken again whenever
a file changes.  REVISION can be anything that names a commit, and
the commit need not be an ancestor of the one that is checked out.
HEAD~1 reviews the last commit; to review the commits of a branch
one by one, check out each in turn and run this.

With REVISION nil or empty, review the unstaged changes: what `git
diff' prints without a revision, and the new files.  What you have
staged is then left out.

In a Perforce workspace, REVISION is a number.  The number of a
review on Swarm reviews the open files of the workspace that belong
to that review, which you have unshelved yourself; see
`syringe-p4-kind'.  The number of a pending changelist with open
files reviews those files, and no number the files of the default
changelist; these two have no comments.

Interactively, ask for the revision.  RET alone takes none, and in
a git repository M-n brings up HEAD~1.

SYSTEM non-nil says that DIRECTORY is the root of a git repository,
if it is `git', or of a Perforce workspace, if it is `p4'.  Without
it that is found out, and asked where DIRECTORY is in both.

See `syringe--start' for what starting a review does."
  (interactive
   (pcase-let ((`(,system . ,root) (syringe--read-location)))
     (list root (syringe--vc system 'ask) system)))
  (pcase-let ((`(,system . ,root) (if system
                                      (cons system directory)
                                    (syringe--locate directory))))
    (syringe--start root (syringe--vc system 'kind root
                                      (string-trim (or revision ""))))))

;;;###autoload
(defun syringe-restore (directory)
  "Open a saved review of the repository or workspace that contains DIRECTORY.
Choose it from a list, the newest first.  A line shows when the
review started, what it reviews, the commit that was checked out and
the number of conversations.  The review that was open is saved and
closed.

The review shows the diff as it was saved.  If the commit it belongs
to is checked out, the diff is then taken again; if not, it stays,
and `g' in the diff offers to carry the review over to the commit
that is checked out.  The dots go to where their lines are now."
  (interactive (list default-directory))
  (pcase-let* ((`(,system . ,root) (syringe--locate directory))
               (file (syringe--choose
                      "Review: "
                      (or (syringe--review-files system root)
                          (user-error "No review is saved for %s" root))
                      #'syringe--review-label)))
    (when file
      (syringe--open-review file root)
      (syringe--show-diff-buffer)
      (syringe--refresh-soon))))

(provide 'syringe)
;;; syringe.el ends here
