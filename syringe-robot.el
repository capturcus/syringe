;;; syringe-robot.el --- What the robot is told, and what becomes of its answers  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part decides what the robot is told and what is done with its
;; answers.

;;; Code:

(require 'syringe-core)
(require 'syringe-engine)
(require 'syringe-dots)
(require 'syringe-chat)
(require 'syringe-diff)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--item-comment "syringe-github" (item))
(declare-function syringe--item-url "syringe-github" (item))
(declare-function syringe--pull-description "syringe-github" ())

(defcustom syringe-brief "\
You are helping me review a code change in this repository.  %s

Help me think, don't think for me.  I want to understand this code
myself, so:
- Answer the question I ask.  Explain what the code does and why, and
  tell me where to read.
- Do not judge the change as a whole, and do not list problems I did
  not ask about.
- Do not write replacement code unless I ask for it.
- When you are not sure, say so, and say what you would check.

Rules:
- Never modify a file, with one exception: syringe-notes.md in the
  root of the repository holds my notes.  When I ask you to note
  something or to write it down, add it to the end of that file, and
  create the file if it is not there.  You may read any file and run
  read-only commands to find things out.
- %s
- Refer to code as path:line, for example src/main.c:42, with the path
  relative to the root of the repository and the line numbers of the
  files as they are now.  I can jump to such a reference.
- Be brief.  Write plain text: no headings and no tables.
- I edit the code while we talk.  Before you rely on something you
  read earlier, read the file again.
- Never use sentences like 'it's X, not Y' or 'it's not Y, it's X'.
  Never tell me what something is NOT. Tell me what something IS.
  You can use examples or clearly differentiate oppositions.

The review has several conversations, each about one line, and all of
them are held here, one message at a time.  A message of mine says so
when it starts a new conversation, when it goes back to an earlier
one, and when the line of its conversation has moved or changed.
Otherwise it continues the conversation of the message before it.
What was said in one conversation may be used in the others.

Now read the change and the code around it, so that you are ready for
questions.  Read all of the change, in several steps if it is long.
Then reply with the single word: ready"
  "What the robot is told when a review starts.
The first %s stands for the sentences that say how to see the change
under review, and the second for the rule about the site that the
change is reviewed on; see `syringe--vc' and `syringe--forge'.
Every conversation is held in the robot session that read this, so
it works as the system prompt.  A change here applies to the next
review, not to the running one."
  :type 'string
  :group 'syringe)

;;;; Talking to the robot

;; This part decides what to tell the robot and what to do with its
;; answers.  It reaches the robot only through the three functions of
;; the engine, in syringe-engine.el.

(defun syringe--start-session ()
  "Start the robot session that reads the diff; see `syringe--session'."
  (let ((session (syringe-engine-new-session)))
    (setq syringe--session session
          syringe--session-state 'preparing
          syringe--session-error nil)
    (condition-case err
        (setq syringe--session-process
              (syringe-engine-send
               session
               (format syringe-brief
                       (concat (syringe--code 'description
                                              (plist-get syringe--about :kind)
                                              (plist-get syringe--about
                                                         :against))
                               (syringe--pull-description))
                       (syringe--forge 'rule))
               syringe--root
               #'ignore
               (lambda (ok text)
                 (when (equal session syringe--session)
                   (syringe--session-started ok text)))))
      (error (syringe--session-started nil (error-message-string err))))))

(defun syringe--session-started (ok text)
  "Note that the robot has finished reading the diff.
OK is non-nil if that worked; if not, TEXT says why.  Then the robot
is free for the first message that waited for it."
  (setq syringe--session-state (if ok 'ready 'failed)
        syringe--session-error (unless ok
                                 (format "The robot could not read the diff: %s"
                                         text)))
  (message "Syringe: %s"
           (if ok "the robot has read the diff" syringe--session-error))
  (force-mode-line-update t)
  (syringe--save-soon)
  (syringe--ask-next))

(defun syringe--session-indicator ()
  "Return what the mode line of the diff says about the robot."
  (pcase syringe--session-state
    ('preparing " [robot: reading the diff]")
    ('ready " [robot: ready]")
    ('failed " [robot: failed]")))

(defun syringe--where (conversation)
  "Return where the line of CONVERSATION is now and how it reads.
The value is (PLACE . TEXT), with PLACE a string such as
\"src/main.c:42\", or nil if the line is lost.  For a line of a
comment on GitHub, PLACE says whose comment it is and names its page,
and TEXT is the whole comment."
  (let ((dot (syringe--live-dot (syringe-conversation-code-dot conversation)))
        (item (syringe-conversation-item conversation)))
    (cond (item
           (cons (format "%s on %s (%s)"
                         (syringe-conversation-title conversation)
                         (plist-get (syringe--forge 'words) :site)
                         (or (syringe--item-url item)
                             "it is not there any more"))
                 (if-let* ((comment (syringe--item-comment item)))
                     (syringe-comment-body comment)
                   (syringe-conversation-item-text conversation))))
          ((syringe-conversation-lost conversation) nil)
          ;; The dot knows best: it follows edits that are not saved yet.
          ((and dot (< (overlay-start dot) (overlay-end dot)))
           (with-current-buffer (overlay-buffer dot)
             (save-excursion
               (goto-char (overlay-start dot))
               (cons (if (syringe-conversation-code-file conversation)
                         (format "%s:%d"
                                 (syringe-conversation-code-file conversation)
                                 (line-number-at-pos nil t))
                       (syringe-conversation-title conversation))
                     (buffer-substring-no-properties (pos-bol) (pos-eol))))))
          ((syringe-conversation-code-file conversation)
           (cons (syringe-conversation-title conversation)
                 (syringe-conversation-code-text conversation)))
          (t
           (cons (syringe-conversation-title conversation)
                 (or (syringe-conversation-diff-text conversation) ""))))))

(defun syringe--tell-robot (about text)
  "Have the robot hear TEXT with the next message that it is sent.
ABOUT is a symbol that says what TEXT is about.  Of two texts about
the same thing, the robot hears only the later one."
  (setq syringe--about
        (plist-put syringe--about :notes
                   (append (assq-delete-all
                            about
                            (copy-sequence (plist-get syringe--about :notes)))
                           (list (cons about text))))))

(defun syringe--prompt (conversation text where)
  "Return what to send to the robot for your message TEXT in CONVERSATION.
Before the message comes what the robot needs to place it.  In a
conversation that it has not answered in yet, that is which line the
conversation is about.  A conversation about a comment on GitHub may
have been held with the robot of another review; this robot has not
answered in it either, and is told what was said.  Later it is that
the conversation is taken up again, if the robot answered in another
one in between, and a sentence when the line has moved, changed or
got lost since the robot last heard of it.  WHERE is where the line
is now; see `syringe--where'.  Before all that comes what
`syringe--tell-robot' has for the robot."
  (let* ((told (syringe-conversation-told conversation))
         (title (syringe-conversation-title conversation))
         (messages (syringe-conversation-messages conversation))
         (about
          (if (not (and (assq 'robot messages)
                        (equal syringe--session
                               (syringe-conversation-session conversation))))
              (concat
               (if where
                   (format "This is a new conversation, about %s.  The line \
is:\n%s"
                           (car where) (cdr where))
                 (format "This is a new conversation, about %s, a line that \
is no longer in the code: it was deleted or rewritten."
                         title))
               (and (plist-get syringe--about :changed)
                    "\nThe code has been edited since you read the change; \
look at the files as they are now.")
               (and (assq 'robot messages)
                    (concat
                     "\nWe talked about it before, in another review.  \
This was said:\n"
                     (mapconcat
                      (pcase-lambda (`(,role . ,text))
                        (format "%s: %s" (if (eq role 'user) "Me" "You") text))
                      (seq-remove (lambda (message) (eq (car message) 'error))
                                  ;; The last message is the new one.
                                  (butlast messages))
                      "\n"))))
            (string-join
             (delq nil
                   (list
                    (unless (eq conversation syringe--asked-last)
                      (format "Back to the conversation about %s."
                              (or (car told) title)))
                    (cond ((equal where told) nil)
                          ((null where)
                           "The line this conversation is about is no \
longer in the code: it was deleted or rewritten.")
                          ((equal (cdr where) (cdr told))
                           (format "The line this conversation is about has \
moved: it is now %s."
                                   (car where)))
                          (t
                           (format "The line this conversation is about has \
changed.  It is now %s and reads:\n%s"
                                   (car where) (cdr where))))))
             "  ")))
         (before (string-join (append (mapcar #'cdr
                                              (plist-get syringe--about :notes))
                                      (and (not (string-empty-p about))
                                           (list about)))
                              "\n")))
    (if (string-empty-p before)
        text
      (concat before "\n\nMy message:\n" text))))

(defun syringe--ask (conversation text)
  "Send your message TEXT in CONVERSATION to the robot.
The answer comes later, through `syringe--answer'.  The robot does
one thing at a time: while it reads the diff or works on another
message, this one waits for its turn."
  (let ((busy (cond ((eq syringe--session-state 'preparing)
                     "waiting for the robot to finish reading the diff")
                    (syringe--asking
                     (format "waiting for the robot to answer in %s"
                             (syringe-conversation-title syringe--asking))))))
    (if (not busy)
        (syringe--ask-now conversation text)
      (syringe--set-state conversation 'thinking busy)
      (setq syringe--waiting
            (append syringe--waiting (list (cons conversation text)))))))

(defun syringe--ask-next ()
  "Send the oldest message that waits for the robot, if the robot is free.
It is free when it is neither reading the diff nor working on the
message of a conversation that still exists."
  (unless (memq syringe--asking syringe--conversations)
    (setq syringe--asking nil))
  (unless (or syringe--asking
              (eq syringe--session-state 'preparing)
              (null syringe--waiting))
    (let ((next (pop syringe--waiting)))
      (syringe--ask-now (car next) (cdr next)))))

(defun syringe--ask-now (conversation text)
  "Run the robot on your message TEXT in CONVERSATION."
  (setq syringe--asking conversation)
  (syringe--set-state conversation 'thinking)
  (condition-case err
      (let ((where (syringe--where conversation))
            (session syringe--session)
            (notes (plist-get syringe--about :notes)))
        (unless (eq syringe--session-state 'ready)
          (error "%s" (or syringe--session-error
                          "No review is running; start one with \
M-x syringe-start")))
        (setq syringe--session-process
              (syringe-engine-send
               session
               (syringe--prompt conversation text where)
               syringe--root
               (lambda (activity)
                 (when (eq (syringe-conversation-state conversation)
                           'thinking)
                   (syringe--set-state conversation 'thinking activity)))
               (lambda (ok answer)
                 (when ok
                   ;; The robot now knows where the line is, and this is
                   ;; the conversation it was in last.
                   (setf (syringe-conversation-told conversation) where
                         (syringe-conversation-session conversation) session)
                   (setq syringe--asked-last conversation)
                   ;; It has heard these, and none that came since.  The
                   ;; review may have been closed in the meantime.
                   (when (equal session syringe--session)
                     (setq syringe--about
                           (plist-put syringe--about :notes
                                      (seq-difference
                                       (plist-get syringe--about :notes)
                                       notes)))))
                 (syringe--answer conversation ok answer)))))
    (error (syringe--answer conversation nil (error-message-string err)))))

(defun syringe--answer (conversation ok text)
  "Take the robot's reply to the last message in CONVERSATION.
OK is non-nil if the robot answered; TEXT is then its answer, and
otherwise the reason it failed.  A robot that was told to stop
fails too, but then the conversation says that you interrupted the
message.  After that the robot is free for the next message that
waits."
  (when (eq conversation syringe--asking)
    (setq syringe--asking nil))
  (cond ((not (memq conversation syringe--conversations)))
        ((and (not ok) (eq conversation syringe--stopping))
         (syringe--say-interrupted conversation))
        (t
         (syringe--say conversation (if ok 'robot 'error) text)
         (cond ((not ok)
                (syringe--set-state conversation 'error))
               ;; You are in the conversation right now.
               ((eq (window-buffer) (syringe-conversation-buffer conversation))
                (syringe--set-state conversation 'read))
               (t
                (syringe--set-state conversation 'unread)
                (message "Syringe: the robot answered in %s"
                         (syringe-conversation-title conversation))))
         (syringe--save-soon)))
  (when (eq conversation syringe--stopping)
    (setq syringe--stopping nil))
  (syringe--ask-next))

(defun syringe--interrupt (conversation)
  "Stop your message in CONVERSATION that the robot has not answered yet.
A message that waits for the robot is not sent.  If the robot is
working on the message, tell it to stop.  It is not free for the
next message before it has stopped, so the rest is done then, by
`syringe--answer'."
  (cond ((not (eq conversation syringe--asking))
         (setq syringe--waiting
               (assq-delete-all conversation syringe--waiting))
         (syringe--say-interrupted conversation))
        ;; Telling the robot twice could cut short how it ends.
        ((not (eq conversation syringe--stopping))
         (setq syringe--stopping conversation)
         (syringe--set-state conversation 'thinking "stopping")
         (when (process-live-p syringe--session-process)
           (syringe-engine-stop syringe--session-process)))))

(defun syringe--say-interrupted (conversation)
  "Say in CONVERSATION that you interrupted its last message.
That is written as an error is, but it is no failure and nothing
new, so the dot turns blue."
  (syringe--set-state conversation 'read)
  (syringe--say conversation 'error "Interrupted before the robot answered."))

(provide 'syringe-robot)
;;; syringe-robot.el ends here
