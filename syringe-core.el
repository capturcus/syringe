;;; syringe-core.el --- The state of a review, and what every part needs  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part holds the state of the open review and of its pull
;; request, saves it, and has the small functions that the other parts
;; share.

;;; Code:

(require 'cl-lib)
(require 'syringe-colors)
(require 'seq)
(require 'subr-x)

(defgroup syringe nil
  "Review a diff next to the live code, with a robot in a popup."
  :group 'tools)

;;;; The open review

(cl-defstruct (syringe-conversation
               (:constructor syringe--conversation-create)
               (:copier nil))
  "A conversation about one line.
It is marked by up to two dots: one on the line in the diff and one
on the same line in the live code."
  title            ; where the line is, a string such as "src/main.rs:42"
  messages         ; (ROLE . TEXT) pairs, oldest first; see `syringe--say'
  buffer           ; the buffer that shows the conversation, or nil
  diff-dot         ; the dot in the diff, or nil
  code-dot         ; the dot in the live code, or nil
  ;; The line as it was last seen in the code, to find it again when
  ;; the code has changed; see `syringe--find-code-line'.
  code-file        ; its file, relative to the root, or nil
  code-line        ; its line number
  code-text        ; its text
  code-above       ; the lines above it, the nearest first
  code-below       ; the lines below it, the nearest first
  ;; The line as it was last seen in the diff, for a line that is not
  ;; in the code, such as a removed line.
  diff-file        ; the file whose part of the diff it is in, or nil
  diff-text        ; the line of the diff, with its first character
  diff-number      ; its line number in that file
  ;; For a conversation about a comment on GitHub, which belongs to the
  ;; pull request and not to the review.
  item             ; what its line is part of; see `syringe--item-url'
  item-text        ; the line
  session          ; the robot session that last answered in it
  lost             ; non-nil when the line is not found any more
  told             ; (PLACE . TEXT): what the robot last heard about the line
  (state 'read)    ; `read', `thinking', `unread' or `error': the dot's color
  activity)        ; what the robot is doing while it thinks, a string or nil

(defvar syringe--conversations nil
  "Every conversation, newest first.")

(defvar syringe--file nil
  "The file that the current review is saved in, or nil without a review.")

(defvar syringe--about nil
  "Facts about the current review, a property list.
:created is when it started and :kind what it reviews; see
`syringe-git-kind' and `syringe-p4-kind'.  :commit is the commit the
review belongs to and :head its short name and subject.  :changed is
non-nil once the diff has changed since the robot read it, and :notes
is what the robot is to hear with the next message, each (ABOUT .
TEXT); see `syringe--tell-robot'.

A review on Swarm has versions.  :against is nil while its diff shows
the whole change, and (VERSION . CHANGELIST) while it shows what
changed since an earlier version, which that changelist keeps.")

(defvar syringe--root nil
  "Root directory of the repository under review.")

(defvar syringe--session nil
  "The robot session that read the diff when the review started.
Every conversation is held in it.")

(defvar syringe--session-state nil
  "State of `syringe--session': `preparing', `ready', `failed', or nil.")

(defvar syringe--session-process nil
  "The robot process that is at work in `syringe--session', or nil.
It reads the diff or works on a message; there is never more than one.")

(defvar syringe--session-error nil
  "Why `syringe--session' failed, a string.")

(defvar syringe--asking nil
  "The conversation whose message the robot is working on, or nil.")

(defvar syringe--stopping nil
  "The conversation whose message the robot was told to stop, or nil.
It is set until the robot has stopped.")

(defvar syringe--asked-last nil
  "The conversation that the robot answered in last, or nil.
A message in another conversation says that the subject changes.")

(defvar syringe--waiting nil
  "The messages that wait for the robot to be free, the oldest first.
Each is (CONVERSATION . TEXT).")

(defconst syringe--diff-buffer "*syringe-diff*"
  "Name of the buffer that shows the diff under review.")

;;;; Its pull request

(cl-defstruct (syringe-comment
               (:constructor syringe--comment-create)
               (:copier nil))
  "A comment of a pull request.
It is a comment in a review thread, a general comment, or the summary
of a review."
  id               ; GitHub's name for it, a string
  author           ; the login of who wrote it
  body             ; its text
  time             ; when it was written, as GitHub prints times
  ;; `pending' or `submitted' in a thread, the verdict of a review, and
  ;; nil for a general comment.  On Swarm, `pending', `archived' or nil.
  state
  ;; On Swarm any comment can be a task: `open', `addressed' or
  ;; `verified', and `comment' for a comment that is none.  It is nil
  ;; on GitHub, which has no tasks.
  task
  note             ; a few words about what it is on or answers, or nil
  url)             ; its page on GitHub

(cl-defstruct (syringe-thread
               (:constructor syringe--thread-create)
               (:copier nil))
  "A review thread: the comments about one line, or about one file."
  ;; GitHub's name for it, a string.  A draft, which GitHub does not
  ;; have yet, has a name that is made up here.
  id
  path             ; the file, relative to the root
  side             ; `left' for a removed line, else `right'
  ;; The number of the line when the thread was started, or nil for a
  ;; thread about the whole file.  A thread about several lines sits
  ;; under the last of them, and this is that one.
  line
  start            ; the number of the first of several lines, or nil
  text             ; the line itself
  above            ; the lines above it, the nearest first
  hunk             ; the part of the diff that GitHub keeps with it
  ;; The commit that the thread was started on.  On Swarm, the number
  ;; of the version of the review, as a string.
  commit
  ;; The login of who resolved it, or nil.  On Swarm, t for a thread
  ;; whose first comment is a verified task.
  resolved
  ;; Non-nil when GitHub calls it outdated.  On Swarm, when the code
  ;; does not have its line any more.
  outdated
  ;; Non-nil for a draft that is to be a comment on the whole file,
  ;; though it was started on a line and sits under it until it is
  ;; saved: GitHub takes no comment on that line.
  whole
  comments)        ; its comments, the oldest first

(defvar syringe--pull-number nil
  "The number of the pull request of the open review, or nil without one.")

(defvar syringe--pull-request nil
  "The pull request of the open review as GitHub last described it, or nil.
A property list; see `syringe-github--pull-request'.")

(defvar syringe--seen nil
  "What you have seen of the pull request, a property list.
:head is its newest commit, :state its state and :text a digest of
its title and description, each as you last saw it.  :comments has
(ID AUTHOR DIGEST THREAD) for every comment that you have seen, and
:threads has (ID RESOLVED OUTDATED) for every thread.")

(defvar syringe--changes nil
  "What the pull request has that you had not seen when it was last loaded.
A list of changes; see `syringe--find-changes'.  A change that you
have seen since stays in the list, marked, until the next load.")

(defvar syringe--folds nil
  "The threads that you folded or unfolded by hand, as (ID . FOLDED).")

(defvar syringe--drafts nil
  "The threads that you started and that GitHub does not have yet.")

(defvar syringe--draft-count 0
  "How many drafts were started; it makes their names differ.")

(defvar syringe--said nil
  "What the last submit could not do, a sentence, or nil.
The submit of a site sets it, and it is shown when the pull request
has been loaded again.")

(defconst syringe--view-buffer "*syringe-pull-request*"
  "Name of the buffer that shows the view of the pull request.")

(defconst syringe--summary-buffer "*syringe-summary*"
  "Name of the buffer in which the summary of a review is typed.")

;;;; Where the code is kept, and where it is reviewed

;; The code of a review is in a git repository or in a Perforce
;; workspace, and it is reviewed on GitHub or on Swarm.  What differs
;; between them is in four files: syringe-git.el and syringe-p4.el,
;; syringe-gh.el and syringe-swarm.el.  Everything else reaches them
;; through the two functions below, which find a function by its name,
;; as Emacs's own vc does: `syringe-git-changes' or
;; `syringe-p4-changes', `syringe-github-load' or `syringe-swarm-load'.
;; Git goes with GitHub, and Perforce with Swarm.

(defun syringe--system (&optional kind)
  "Return what holds the code of a review of KIND: `git' or `p4'.
Without KIND, that is the open review.  The kind of a review of a
Perforce workspace is a cons; see `syringe-p4-kind'."
  (if (consp (or kind (plist-get syringe--about :kind))) 'p4 'git))

(defun syringe--vc (system operation &rest args)
  "Call OPERATION of SYSTEM, `git' or `p4', with ARGS.
The operations, each a function syringe-git-OPERATION and a function
syringe-p4-OPERATION:

  (root DIRECTORY)
      Return the root of the repository or workspace that holds
      DIRECTORY, or nil.
  (directory ROOT)
      Return the directory with the saved reviews.
  (ask)
      Ask what to review, and return what was typed.
  (kind ROOT TYPED)
      Return the kind of the review that TYPED asks for, or signal an
      error.  A kind says what a review reviews.
  (commit ROOT)
      Return the commit that is checked out, which a review belongs
      to, or nil where a review belongs to none.
  (head ROOT KIND)
      Return a line that names what is under review.
  (changes ROOT KIND AGAINST)
      Return the diff that a review of KIND shows.  AGAINST is as in
      `syringe--about'.
  (description KIND AGAINST)
      Return sentences that tell the robot how to see the change.
  (label KIND)
      Return a few words that say what a review of KIND reviews.
  (nothing KIND)
      Return the words that say why a review of KIND has no changes."
  (apply (intern (format "syringe-%s-%s" system operation)) args))

(defun syringe--code (operation &rest args)
  "Call OPERATION of what holds the code of the open review, with ARGS.
See `syringe--vc'."
  (apply #'syringe--vc (syringe--system) operation args))

(defun syringe--site ()
  "Return where the open review is reviewed: \"github\" or \"swarm\"."
  (if (eq (syringe--system) 'p4) "swarm" "github"))

(defun syringe--forge (operation &rest args)
  "Call OPERATION of the site that the open review is reviewed on, with ARGS.
The operations, each a function syringe-github-OPERATION and a
function syringe-swarm-OPERATION; DIRECTORY is the root of the review:

  (name NUMBER)
      Return what the thing under review is called there, with its
      NUMBER, or without if NUMBER is nil.
  (words)
      Return the other words that differ between the sites, as a
      property list; see `syringe-github-words'.
  (chosen)
      Return what the open review shows of the site: (:number NUMBER)
      for a pull request or review, (:off t) for none, and nil if
      that is to be looked for.
  (load DIRECTORY NUMBER ON-DONE)
      Load pull request or review NUMBER.  Return at once.  Call
      ON-DONE later with t and a property list, see
      `syringe-github--pull-request', or with nil and the reason for
      the failure.
  (line THREAD)
      Return where the comment of THREAD, a draft, goes, as (LINE
      SIDE OUTDATED), or signal an error that says why it cannot go
      anywhere.
  (shows PATH LINE SIDE)
      Return `line' if the site takes a comment on LINE of PATH,
      `file' if it takes one only on the whole file, else nil.
  (add-thread DIRECTORY REVIEW PATH LINE SIDE TEXT)
  (reply DIRECTORY REVIEW THREAD TEXT)
  (edit DIRECTORY COMMENT TEXT)
  (delete DIRECTORY COMMENT)
      Add a pending comment, change one or delete one.
  (verdicts)
      Return the verdicts that a review can be submitted with, or
      signal an error that says why nothing can be submitted now.
  (submit DIRECTORY PULL REVIEW VERDICT SUMMARY)
      Submit the pending comments.  If a part of that cannot be done
      and the rest can, say which in `syringe--said'.
  (description NUMBER)
      Return sentences that tell the robot how to read what people
      wrote there.
  (rule)
      Return the rule of the robot about the site.

GitHub alone has (find DIRECTORY COMMIT ON-DONE), which looks for the
pull requests that a commit is in, (start-review DIRECTORY PULL) and
\(resolve DIRECTORY THREAD RESOLVE).  Swarm alone has (task DIRECTORY
COMMENT STATE)."
  (apply (intern (format "syringe-%s-%s" (syringe--site) operation)) args))

;;;; Files

(defun syringe--diff-file (file)
  "Return the file with the diff of the review saved in FILE."
  (concat (file-name-sans-extension file) ".diff"))

(defun syringe--github-file (name)
  "Return the file NAME among the files that are kept about GitHub.
In a review of a Perforce workspace they are about Swarm, and in a
directory of their own."
  (expand-file-name name (expand-file-name (syringe--site)
                                           (syringe--code 'directory
                                                          syringe--root))))

(defun syringe--pull-file ()
  "Return the file with what is kept about the pull request of the review."
  (syringe--github-file (format "pull-%d.eld" syringe--pull-number)))

;; `utf-8-emacs' writes any text that a buffer can hold, also the bytes
;; of a file in the diff that is not valid UTF-8, and reads it back the same.

(defun syringe--read-text (file)
  "Return the contents of FILE as a string."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-emacs))
      (insert-file-contents file))
    (buffer-string)))

(defun syringe--write-text (file text)
  "Write the string TEXT to FILE."
  (let ((coding-system-for-write 'utf-8-emacs))
    (with-temp-file file
      (insert text))))

(defun syringe--read-data (file)
  "Return the Lisp data that is saved in FILE, or nil if FILE does not exist."
  (and (file-exists-p file)
       (read (syringe--read-text file))))

(defun syringe--write-data (file data)
  "Save the Lisp DATA in FILE, whose directory is made if it is not there."
  (let ((new (concat file ".new"))
        (print-length nil)
        (print-level nil))
    (make-directory (file-name-directory file) t)
    ;; Write a new file and put it in place of the old one, so that a
    ;; crash in the middle leaves the old one whole.
    (syringe--write-text new (prin1-to-string data))
    (rename-file new file t)))

;;;; Saving

(defconst syringe--saved-slots
  '(title
    state
    told
    lost
    code-file
    code-line
    code-text
    code-above
    code-below
    diff-file
    diff-text
    diff-number
    item
    item-text
    session
    messages)
  "The slots of a conversation that are saved, in the order of the file.")

(defun syringe--conversation-data (conversation)
  "Return what is saved of CONVERSATION, as a property list."
  (cl-loop for slot in syringe--saved-slots
           collect (intern (format ":%s" slot))
           collect (cl-struct-slot-value 'syringe-conversation slot
                                         conversation)))

(defun syringe--conversation-from-data (data)
  "Return the conversation that the property list DATA describes."
  (let ((conversation (syringe--conversation-create)))
    (dolist (slot syringe--saved-slots)
      (setf (cl-struct-slot-value 'syringe-conversation slot conversation)
            (plist-get data (intern (format ":%s" slot)))))
    ;; The review was closed while the robot was thinking.
    (when (eq (syringe-conversation-state conversation) 'thinking)
      (setf (syringe-conversation-state conversation) 'error
            (syringe-conversation-messages conversation)
            (append (syringe-conversation-messages conversation)
                    (list (cons 'error "The robot was stopped before it \
answered.  Send your message again.")))))
    conversation))

(defvar syringe--save-timer nil
  "The timer that saves the review once Emacs is idle, or nil.")

(defconst syringe--save-delay 1
  "How long Emacs must be idle before a changed review is saved, in seconds.")

(defun syringe--save ()
  "Save the current review, if there is one, to its file.
What is kept about its pull request goes to a file of its own, with
the conversations about comments on GitHub: they belong to the pull
request and not to the review."
  (when (timerp syringe--save-timer)
    (cancel-timer syringe--save-timer)
    (setq syringe--save-timer nil))
  (when syringe--file
    (let ((data (lambda (conversations)
                  (mapcar #'syringe--conversation-data conversations))))
      (syringe--write-data
       syringe--file
       (list :about syringe--about
             :session syringe--session
             :session-ready (eq syringe--session-state 'ready)
             :conversations (funcall data
                                     (seq-remove #'syringe-conversation-item
                                                 syringe--conversations))))
      (when syringe--pull-number
        (syringe--write-data
         (syringe--pull-file)
         (list :seen syringe--seen
               :folds syringe--folds
               :conversations (funcall data
                                       (seq-filter #'syringe-conversation-item
                                                   syringe--conversations))))))))

(defun syringe--save-soon ()
  "Save the current review once Emacs is idle.
That is how a change to the review is saved: writing the files takes
long enough to be felt in the key that made the change, above all
where the files are on the network.  Whatever closes the review or
reads its files saves it first with `syringe--save', which does not
wait."
  (unless (timerp syringe--save-timer)
    (setq syringe--save-timer
          (run-with-idle-timer syringe--save-delay nil #'syringe--save))))

(add-hook 'kill-emacs-hook #'syringe--save)

;;;; Small things

(defconst syringe--context 3
  "How many lines above and below a line are remembered with it.")

(defun syringe--json (text)
  "Return the JSON in TEXT as Lisp data: objects as alists, arrays as lists."
  (json-parse-string text :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun syringe--run-later (program args directory on-done)
  "Run PROGRAM with ARGS in DIRECTORY and return at once.
When it has ended, call ON-DONE with its exit status and what it
printed.  If PROGRAM is not installed, call ON-DONE at once with nil
and a sentence that says so."
  (if (not (executable-find program))
      (funcall on-done nil (format "Cannot find the program `%s'" program))
    (let ((default-directory (file-name-as-directory directory))
          (output (generate-new-buffer (format " *%s*" program) t)))
      (make-process
       :name program
       :buffer output
       :command (cons program args)
       :connection-type 'pipe
       :coding 'utf-8
       :noquery t
       :sentinel
       (lambda (process _event)
         (unless (process-live-p process)
           (let ((text (with-current-buffer output (buffer-string))))
             (kill-buffer output)
             (funcall on-done (process-exit-status process) text))))))))

(defun syringe--hunk-lines (hunk side)
  "Return the lines that SIDE of the diff has in HUNK, the last one first.
HUNK is a part of a diff as GitHub and Swarm keep it with a thread,
under a first line that is not one of its lines.  SIDE is `left' for
the old file, else `right'.  The lines come without the character
that says whether they were added or removed."
  (let ((other (if (eq side 'left) ?+ ?-)))
    (cl-loop for line in (reverse (cdr (split-string hunk "\n")))
             unless (memq (string-to-char line) (list other ?\\))
             collect (if (string-empty-p line) "" (substring line 1)))))

(defun syringe--thread-memory (thread)
  "Return what a dot would remember of the line of THREAD, as a conversation.
With it the line is found again as a dot finds its line; see
`syringe--find-code-line'."
  (syringe--conversation-create
   :code-file (syringe-thread-path thread)
   :code-text (syringe-thread-text thread)
   :code-line (syringe-thread-line thread)
   :code-above (syringe-thread-above thread)))

(defvar syringe--last-lines nil
  "What `syringe--lines' returned last: (BUFFER TICK . LINES), or nil.
TICK counts the changes that the text of BUFFER had seen by then.")

(defun syringe--lines ()
  "Return the lines of the current buffer as a vector of strings.
The vector must not be changed: the same one is returned for as long
as the same buffer is asked and its text stays as it is."
  ;; Every dot and every thread of a file asks for the lines of its
  ;; buffer, one after the other, and a long file takes long to split.
  (let ((tick (buffer-chars-modified-tick)))
    (unless (and (eq (car syringe--last-lines) (current-buffer))
                 (eql (cadr syringe--last-lines) tick))
      (setq syringe--last-lines
            (cons (current-buffer)
                  (cons tick
                        (save-restriction
                          (widen)
                          (vconcat (split-string
                                    (buffer-substring-no-properties
                                     (point-min) (point-max))
                                    "\n")))))))
    (cddr syringe--last-lines)))

(defun syringe--line-start (index)
  "Return the position where line INDEX of the current buffer starts.
The first line is line 0."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line index)
      (point))))

(defun syringe--in-review-p ()
  "Return non-nil if the current buffer visits a file of the open review."
  (and syringe--file
       buffer-file-name
       (file-in-directory-p buffer-file-name syringe--root)))

(defun syringe--choose (prompt things label)
  "Let the user choose one of THINGS in the minibuffer; return it.
PROMPT is the prompt.  LABEL is a function that returns the line to
show for a thing.  The lines are shown in the order of THINGS.  With
`helm-mode' the list looks like the other Helm lists."
  (let ((choices nil))
    (dolist (thing things)
      (let ((line (funcall label thing))
            (count 1))
        ;; Two things may read the same; number the later ones.
        (while (assoc line choices)
          (setq line (format "%s (%d)" (funcall label thing) (cl-incf count))))
        (push (cons line thing) choices)))
    (setq choices (nreverse choices))
    (cdr (assoc (completing-read
                 prompt
                 (lambda (string predicate action)
                   (if (eq action 'metadata)
                       ;; Keep the order instead of sorting by name.
                       '(metadata (display-sort-function . identity)
                                  (cycle-sort-function . identity))
                     (complete-with-action action choices string predicate)))
                 nil t)
                choices))))

(provide 'syringe-core)
;;; syringe-core.el ends here
