;;; syringe-dots.el --- Dots, and the lines that they mark  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has the dots: how they are drawn, how they find their lines
;; again, and the commands that add them and move between them.

;;; Code:

(require 'syringe-core)
(require 'syringe-popup)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--ask-next "syringe-robot" ())
(declare-function syringe--diff-line-info "syringe-diff" ())
(declare-function syringe--diff-position "syringe-diff" (conversation))
(declare-function syringe--github-buffers "syringe-github" ())
(declare-function syringe--item-line "syringe-github" (item text))
(declare-function syringe--item-title "syringe-github" ())
(declare-function syringe--open-chat "syringe-chat" (conversation))
(declare-function syringe--popup-show "syringe-chat" (conversation))
(declare-function syringe--put-threads "syringe-threads" ())
(declare-function syringe--refresh-soon "syringe-diff" ())
(declare-function syringe--show-prompt "syringe-chat" ())
(declare-function syringe--show-view "syringe-view" (filter))

;;;; Conversations and their dots

;; A conversation is the data: a title and the messages.  A dot is an
;; overlay on one line that draws the dot in the left margin and points
;; to its conversation.

(defvar-local syringe--margin-added nil
  "Non-nil when this buffer's left margin has a column added for dots.")

(defun syringe--dots ()
  "Return the dots of the current buffer, from top to bottom."
  (sort (seq-filter (lambda (ov) (overlay-get ov 'syringe-conversation))
                    (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun syringe--dot-at-line ()
  "Return the dot on the current line, or nil."
  (seq-find (lambda (ov) (overlay-get ov 'syringe-conversation))
            (overlays-in (pos-bol) (pos-bol 2))))

(defun syringe--conversation-at-line ()
  "Return the conversation of the dot on the current line, or nil."
  (when-let* ((dot (syringe--dot-at-line)))
    (overlay-get dot 'syringe-conversation)))

(defun syringe--live-dot (dot)
  "Return DOT if it still marks a line in a live buffer, else nil."
  (and dot (overlay-buffer dot) dot))

(defun syringe--sync ()
  "Adapt the current buffer to whether it has dots.
While it has dots, the left margin gets one more column to draw them
in.  Other packages draw in the left margin too, so the column is
added to the width they asked for, and given back when the last dot
goes."
  (let ((want (and (syringe--dots) t)))
    (unless (eq want syringe--margin-added)
      (setq left-margin-width (max 0 (+ left-margin-width (if want 1 -1)))
            syringe--margin-added want)
      (dolist (win (get-buffer-window-list nil nil t))
        (set-window-margins win left-margin-width
                            (cdr (window-margins win)))))))

;; Changing the major mode resets the margin; set it again.
(add-hook 'after-change-major-mode-hook #'syringe--sync 90)

(defun syringe--make-dot (conversation buffer position)
  "Mark the line at POSITION in BUFFER with a dot for CONVERSATION.
Do nothing if that line already has a dot."
  (with-current-buffer buffer
    (save-excursion
      (goto-char position)
      (unless (syringe--dot-at-line)
        ;; The fourth argument keeps text typed at the start of the line
        ;; out of the overlay, so that the dot follows its line when you
        ;; open a new line above it.
        (let ((dot (make-overlay (pos-bol) (pos-bol 2) nil t nil)))
          (overlay-put dot 'syringe-conversation conversation)
          (cond ((derived-mode-p 'syringe-diff-mode)
                 (setf (syringe-conversation-diff-dot conversation) dot))
                ((not (derived-mode-p 'syringe-github-mode))
                 (setf (syringe-conversation-code-dot conversation) dot)))
          (syringe--draw-dot dot)
          (syringe--sync))))))

;;;; Finding a line again

;; While you type, a dot moves with its line by itself.  That is not
;; enough: a line can be killed and yanked somewhere else, and a file
;; can be read again from disk after another program changed it, which
;; leaves every dot of its buffer in the wrong place.  So a
;; conversation remembers its line, with a few lines around it, and
;; looks for it again:
;;
;; - when you save the file: a dot that is still on a line is believed,
;;   and what is remembered is brought up to date; a dot whose line was
;;   killed is looked for;
;; - when the file is read again from disk or visited: every line is
;;   looked for.
;;
;; What is remembered changes only when the line is found.  A line that
;; is not found is lost: its dot turns gray and stays near where the
;; line was, and the line is looked for again the next time.

(defconst syringe--reach 30
  "How far from its old place a rewritten line is looked for, in lines.")

(defconst syringe--telling-length 4
  "How long a line must be, without the space at its ends, to tell a place.")

(defconst syringe--likeness-needed 0.6
  "How alike a rewritten line must be to the remembered one, from 0 to 1.")

(defconst syringe--likeness-margin 0.15
  "By how much the most alike line must beat every other line near it.")

(defun syringe--retitle (conversation title)
  "Give CONVERSATION the TITLE, and its buffer the name that goes with it."
  (unless (equal title (syringe-conversation-title conversation))
    (setf (syringe-conversation-title conversation) title)
    (let ((buffer (syringe-conversation-buffer conversation)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (rename-buffer (format "*syringe: %s*" title) t)
          (force-mode-line-update))))))

(defun syringe--remember-code-line (conversation lines index)
  "Remember line INDEX of LINES as the line of CONVERSATION.
LINES are the lines of the current buffer, which visits a file of
the review.  The conversation is then not lost, and its title says
where the line is."
  (let ((file (file-relative-name buffer-file-name syringe--root))
        (count (length lines)))
    (setf (syringe-conversation-code-file conversation) file
          (syringe-conversation-code-line conversation) (1+ index)
          (syringe-conversation-code-text conversation) (aref lines index)
          (syringe-conversation-code-above conversation)
          (cl-loop for k from 1 to syringe--context
                   when (>= (- index k) 0)
                   collect (aref lines (- index k)))
          (syringe-conversation-code-below conversation)
          (cl-loop for k from 1 to syringe--context
                   when (< (+ index k) count)
                   collect (aref lines (+ index k)))
          (syringe-conversation-lost conversation) nil)
    (syringe--retitle conversation (format "%s:%d" file (1+ index)))))

(defun syringe--telling-p (text)
  "Return non-nil if the line TEXT says enough to know a place by.
A blank line or a closing brace is everywhere."
  (>= (length (string-trim text)) syringe--telling-length))

(defun syringe--likeness (a b)
  "Return how alike the lines A and B are, from 0 to 1.
The space at their ends does not count, so a line that was only
indented differently is 1."
  (let* ((a (string-trim a))
         (b (string-trim b))
         (longest (max (length a) (length b))))
    (if (zerop longest)
        0.0
      (- 1.0 (/ (float (string-distance a b)) longest)))))

(defun syringe--find-code-line (conversation lines)
  "Return the index in LINES of the line of CONVERSATION, or nil.
LINES are the lines of its file as they are now.  The line is looked
for with what the conversation remembers of it, from strict to loose:

1. the line where it was, with the same lines around it;
2. a line that reads the same: the one with the most remembered
   neighbours around it, then the one nearest to where it was;
3. a line that has remembered neighbours on both sides, when the line
   itself was rewritten;
4. the line most like it, near where it was, if no other line there
   is nearly as much like it.

A short line, such as a closing brace, is found only by its
neighbours, and short neighbours do not count."
  (let* ((text (syringe-conversation-code-text conversation))
         (was (1- (syringe-conversation-code-line conversation)))
         (count (length lines))
         ;; How many of NEIGHBOURS are in their places next to line
         ;; INDEX, going in DIRECTION: -1 is up, 1 is down.  With EVERY,
         ;; short neighbours count too.
         (beside
          (lambda (index neighbours direction &optional every)
            (cl-loop for neighbour in neighbours
                     for place = (+ index direction) then (+ place direction)
                     count (and (or every (syringe--telling-p neighbour))
                                (< -1 place count)
                                (equal neighbour (aref lines place))))))
         (above (lambda (index &optional every)
                  (funcall beside index
                           (syringe-conversation-code-above conversation)
                           -1 every)))
         (below (lambda (index &optional every)
                  (funcall beside index
                           (syringe-conversation-code-below conversation)
                           1 every)))
         (around (lambda (index)
                   (+ (funcall above index) (funcall below index))))
         ;; Of the lines CANDIDATES, the one with the most neighbours,
         ;; then the one nearest to where the line was.
         (best
          (lambda (candidates)
            (car (sort candidates
                       (lambda (a b)
                         (let ((around-a (funcall around a))
                               (around-b (funcall around b)))
                           (or (> around-a around-b)
                               (and (= around-a around-b)
                                    (< (abs (- a was)) (abs (- b was)))))))))))
         (same (cl-loop for index below count
                        when (equal text (aref lines index))
                        collect index)))
    (or
     ;; 1. Nothing has changed around the line.
     (and (memq was same)
          (= (funcall above was t)
             (length (syringe-conversation-code-above conversation)))
          (= (funcall below was t)
             (length (syringe-conversation-code-below conversation)))
          was)
     ;; 2. A line that reads the same.
     (funcall best
              (if (syringe--telling-p text)
                  same
                (seq-filter (lambda (index) (> (funcall around index) 0))
                            same)))
     ;; 3. A rewritten line between its old neighbours.  Neighbours on
     ;; one side only are what a killed line leaves behind.
     (funcall best
              (cl-loop for index below count
                       when (and (> (funcall above index) 0)
                                 (> (funcall below index) 0))
                       collect index))
     ;; 4. The line most like it, near where it was.  In code that
     ;; repeats itself many lines are alike, and the line may as well
     ;; have been killed; so the line must stand out from the rest.
     (and (syringe--telling-p text)
          (let ((found nil)
                (most 0.0)
                (next 0.0))
            (cl-loop for index from (max 0 (- was syringe--reach))
                     to (min (1- count) (+ was syringe--reach))
                     for likeness = (syringe--likeness text (aref lines index))
                     do (cond ((> likeness most)
                               (setq next most
                                     most likeness
                                     found index))
                              ((> likeness next)
                               (setq next likeness))))
            (and (> most syringe--likeness-needed)
                 (> (- most next) syringe--likeness-margin)
                 found))))))

(defun syringe--settle-buffer (&optional reloaded)
  "Bring the dots of the current buffer in line with its text.
This concerns every conversation whose line is in this file.  If its
dot is still on a line, that line is its line, however it reads now,
and is remembered afresh.  If its dot has no line left, because the
line was killed, or if it has no dot here, the line is looked for
with `syringe--find-code-line'.  A line that is found gets the dot.
A line that is not found is lost: the dot stays near where the line
was and turns gray, and what is remembered is kept.

RELOADED non-nil means that the buffer has just been read from its
file.  Then no dot is where it belongs, and every line is looked for."
  (when (and buffer-file-name syringe--root)
    (let ((file (file-relative-name buffer-file-name syringe--root))
          (lines nil))
      (dolist (conversation syringe--conversations)
        (when (equal file (syringe-conversation-code-file conversation))
          (unless lines
            (setq lines (syringe--lines)))
          (let* ((dot (syringe--live-dot
                       (syringe-conversation-code-dot conversation)))
                 (dot (and dot (eq (overlay-buffer dot) (current-buffer)) dot))
                 ;; The line under the dot, unless the dot is out of place.
                 (under (and dot (not reloaded)
                             (1- (line-number-at-pos (overlay-start dot) t))))
                 (index (if (and under
                                 (not (syringe-conversation-lost conversation))
                                 ;; An empty dot is all that is left of a
                                 ;; killed line.
                                 (< (overlay-start dot) (overlay-end dot)))
                            under
                          (syringe--find-code-line conversation lines))))
            (when dot
              (delete-overlay dot))
            (if index
                (syringe--remember-code-line conversation lines index)
              (setf (syringe-conversation-lost conversation) t))
            (syringe--make-dot
             conversation (current-buffer)
             (syringe--line-start
              (or index under
                  (min (1- (length lines))
                       (1- (syringe-conversation-code-line conversation)))))))))
      (when lines
        (syringe--sync)
        (syringe--save)))))

(defun syringe--file-saved ()
  "Follow the saving of the current buffer, if its file is in the review.
Its dots are settled, the threads of the pull request are put under
their lines again, and the diff is taken again."
  (when (syringe--in-review-p)
    (syringe--settle-buffer)
    (syringe--put-threads)
    (syringe--refresh-soon)))

(defun syringe--file-reloaded ()
  "Follow the reading of the current buffer from its file again.
That happens when another program has changed the file."
  (when (syringe--in-review-p)
    (syringe--settle-buffer t)
    (syringe--put-threads)
    (syringe--refresh-soon)))

(defun syringe--file-visited ()
  "Give the current buffer, whose file was just visited, its dots and threads."
  (when (syringe--in-review-p)
    (syringe--settle-buffer t)
    (syringe--put-threads)))

(add-hook 'after-save-hook #'syringe--file-saved)

(add-hook 'after-revert-hook #'syringe--file-reloaded)

(add-hook 'find-file-hook #'syringe--file-visited)

(defun syringe--dot-face (conversation)
  "Return the face of the dots of CONVERSATION.
It is gray if the line is lost, and else has the color of the state."
  (if (syringe-conversation-lost conversation)
      'syringe-dot-lost
    (pcase (syringe-conversation-state conversation)
      ('thinking 'syringe-dot-thinking)
      ('unread 'syringe-dot-unread)
      ('error 'syringe-dot-error)
      (_ 'syringe-dot))))

(defun syringe--draw-dot (dot)
  "Draw DOT in the left margin, in the color of its conversation."
  (let ((face (syringe--dot-face (overlay-get dot 'syringe-conversation))))
    (overlay-put dot 'before-string
                 (propertize "x" 'display
                             (list '(margin left-margin)
                                   (propertize "●" 'face face))))))

(defun syringe--live-dots (conversation)
  "Return the dots of CONVERSATION that still mark a line.
A conversation about a comment on GitHub has a dot wherever the
comment is drawn."
  (if (syringe-conversation-item conversation)
      (seq-filter (lambda (dot)
                    (eq conversation (overlay-get dot 'syringe-conversation)))
                  (mapcan (lambda (buffer)
                            (with-current-buffer buffer (syringe--dots)))
                          (syringe--github-buffers)))
    (delq nil (list (syringe--live-dot
                     (syringe-conversation-diff-dot conversation))
                    (syringe--live-dot
                     (syringe-conversation-code-dot conversation))))))

(defun syringe--set-state (conversation state &optional activity)
  "Put CONVERSATION in STATE and show it.
STATE is `read', `thinking', `unread' or `error'; it colors the dots.
ACTIVITY says what the robot is doing; the conversation's header
line shows it."
  (setf (syringe-conversation-state conversation) state
        (syringe-conversation-activity conversation) activity)
  (mapc #'syringe--draw-dot (syringe--live-dots conversation))
  (let ((buffer (syringe-conversation-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (syringe--show-prompt)
        (force-mode-line-update)))))

(defun syringe--mark-read (conversation)
  "Note that you have gone to CONVERSATION: a green dot turns blue."
  (when (eq (syringe-conversation-state conversation) 'unread)
    (syringe--set-state conversation 'read)
    (syringe--save)))

(defun syringe--drop (conversation)
  "Take CONVERSATION off the screen.
That is its dots and its buffer.  If it is pinned, the pin ends."
  (when (eq conversation syringe--pinned)
    (syringe--unpin))
  (dolist (dot (syringe--live-dots conversation))
    (with-current-buffer (overlay-buffer dot)
      (delete-overlay dot)
      (syringe--sync)))
  (when (buffer-live-p (syringe-conversation-buffer conversation))
    (kill-buffer (syringe-conversation-buffer conversation))))

(defun syringe--delete-conversation (conversation)
  "Delete CONVERSATION for good.
A message of it that waits for the robot is not sent, and the robot
is stopped if it is working on one.  What the robot has heard in the
conversation, it still knows."
  ;; First, so that the robot's reply to a killed process is ignored.
  (setq syringe--conversations (delq conversation syringe--conversations)
        syringe--waiting (assq-delete-all conversation syringe--waiting))
  (when (and (eq conversation syringe--asking)
             (process-live-p syringe--session-process))
    (delete-process syringe--session-process))
  (syringe--drop conversation)
  (syringe--ask-next)
  (syringe--save))

(defun syringe--file-title ()
  "Return the current buffer's file relative to its repository, or its name."
  (let ((root (and buffer-file-name
                   (locate-dominating-file buffer-file-name ".git"))))
    (if root
        (file-relative-name buffer-file-name root)
      (buffer-name))))

(defun syringe--line-title ()
  "Return a name for the current line, such as \"src/main.c:42\"."
  (cond
   ((derived-mode-p 'syringe-github-mode)
    (syringe--item-title))
   ((derived-mode-p 'diff-mode)
    (pcase (syringe--diff-line-info)
      (`(,file ,line ?-) (format "%s:%d (removed)" file line))
      (`(,file ,line ,_) (format "%s:%d" file line))
      ;; A line of the diff that is not part of a hunk: a line of the
      ;; commit message, which is above the first file, or a header.
      (_ (if (save-excursion (re-search-backward "^diff --git " nil t))
             (format "diff line %d" (line-number-at-pos nil t))
           "the commit message"))))
   (t (format "%s:%d" (syringe--file-title) (line-number-at-pos nil t)))))

(defun syringe--closest-dot ()
  "Return the dot the fewest lines away from the current line, or nil."
  (let ((here (pos-bol))
        closest distance)
    (dolist (dot (syringe--dots) closest)
      (let* ((there (overlay-start dot))
             (lines (count-lines (min here there) (max here there))))
        (when (or (null distance) (< lines distance))
          (setq closest dot
                distance lines))))))

(defun syringe--place ()
  "Return where point is: its buffer, its line and the visit to its window.
The line is told by where it starts.  The visit is the use time of
the selected window: a window gets a new one whenever it is selected,
which tells a new visit to the window from the one before."
  (list (current-buffer) (pos-bol) (window-use-time)))

(defun syringe--keep-pinned ()
  "Keep the pinned conversation on the screen.
It sits beside the window that the cursor is in, so it moves when
the cursor goes to another window.  It also comes back after the
popup was used for something else."
  (unless (and (syringe--popup-open-p)
               (syringe--pinned-shown-p)
               (eq (frame-parameter syringe--popup 'syringe-beside)
                   (frame-selected-window (syringe--main-frame))))
    (syringe--popup-show syringe--pinned)))

(defun syringe--follow ()
  "Open the popup with the conversation of point's line, or close it.
This runs after every command.  It acts only when point has come to
a line: by moving there, or by its window being selected while it is
on the line.  If the line has a dot, the popup opens beside the
window and the cursor stays where it is; on any other line the popup
closes.  Nothing happens while the cursor is in the popup or in the
minibuffer.

While a conversation is pinned, the popup shows that one whatever
line point is on; see `syringe-pin-conversation'."
  (unless (or (syringe--in-popup-p) (minibufferp))
    ;; An error here would make Emacs drop this function from the hook.
    (with-demoted-errors "Syringe: %S"
      (if syringe--pinned
          (syringe--keep-pinned)
        (let ((place (syringe--place)))
          (unless (equal place syringe--followed)
            (setq syringe--followed place)
            (let ((conversation (syringe--conversation-at-line)))
              (if (not conversation)
                  (syringe--popup-hide)
                (syringe--popup-show conversation)
                (syringe--mark-read conversation)))))))))

(add-hook 'post-command-hook #'syringe--follow)

(defun syringe--remember-diff-line (conversation)
  "Remember the line of the diff at point as the line of CONVERSATION.
This is for a line that is not in the code, such as a removed line."
  (pcase-let ((`(,file ,number ,_) (syringe--diff-line-info)))
    (setf (syringe-conversation-diff-file conversation) file
          (syringe-conversation-diff-number conversation) number
          (syringe-conversation-diff-text conversation)
          (buffer-substring-no-properties (pos-bol) (pos-eol)))))

(defun syringe--add-code-dot (conversation)
  "Give CONVERSATION, started on the line of the diff at point, a code dot.
Return non-nil if that worked: the line is an added or unchanged
line, and it is found in its file.  This visits the file."
  (pcase (syringe--diff-line-info)
    (`(,file ,number ,(or ?\s ?+))
     (let ((path (expand-file-name file syringe--root))
           (text (buffer-substring-no-properties (1+ (pos-bol)) (pos-eol))))
       (when (file-regular-p path)
         (with-current-buffer (find-file-noselect path)
           (let ((lines (syringe--lines)))
             ;; Look for the line as if the diff had been remembered.
             (setf (syringe-conversation-code-file conversation) file
                   (syringe-conversation-code-line conversation) number
                   (syringe-conversation-code-text conversation) text)
             (let ((index (if (and (<= number (length lines))
                                   (equal text (aref lines (1- number))))
                              ;; The diff is fresh: the line is where it says.
                              (1- number)
                            (syringe--find-code-line conversation lines))))
               (if (not index)
                   (setf (syringe-conversation-code-file conversation) nil)
                 (syringe--remember-code-line conversation lines index)
                 (syringe--make-dot conversation (current-buffer)
                                    (syringe--line-start index))
                 t)))))))))

(defun syringe--add-dot ()
  "Start a conversation about the current line and return it.
Put a dot on the line.  If the line is in the diff and in the live
code, put a dot in both places.  A line of a comment on GitHub gets
a dot wherever the comment is drawn."
  (let ((conversation (syringe--conversation-create
                       :title (syringe--line-title))))
    (push conversation syringe--conversations)
    (syringe--make-dot conversation (current-buffer) (point))
    (cond ((derived-mode-p 'syringe-github-mode)
           (let ((item (get-text-property (pos-bol) 'syringe-item))
                 (text (buffer-substring-no-properties (pos-bol) (pos-eol))))
             (setf (syringe-conversation-item conversation) item
                   (syringe-conversation-item-text conversation) text)
             ;; The comment may be drawn in other places too.
             (dolist (buffer (syringe--github-buffers))
               (with-current-buffer buffer
                 (when-let* ((position (syringe--item-line item text)))
                   (syringe--make-dot conversation buffer position))))))
          ((derived-mode-p 'syringe-diff-mode)
           (unless (syringe--add-code-dot conversation)
             (syringe--remember-diff-line conversation)))
          ((syringe--in-review-p)
           (syringe--remember-code-line conversation (syringe--lines)
                                        (1- (line-number-at-pos nil t)))
           (when-let* ((position (syringe--diff-position conversation)))
             (syringe--make-dot conversation (get-buffer syringe--diff-buffer)
                                position))))
    (syringe--save)
    conversation))

(defun syringe-toggle-dot ()
  "Put a dot on the current line, or remove the dot that is on it.
A new dot starts a conversation and opens it.  If the line is both
in the diff and in the live code, it gets a dot in both places, with
the same conversation.

Removing a dot removes its twin and their conversation; this asks
first when the conversation has messages.  In the popup, remove the
conversation that it shows: that is how to get rid of one whose line
is lost and has no dot."
  (interactive)
  (let ((conversation (if (derived-mode-p 'syringe-chat-mode)
                          (buffer-local-value 'syringe--conversation
                                              (current-buffer))
                        (syringe--conversation-at-line))))
    (cond ((and (null conversation) syringe--pinned)
           (user-error "A conversation is pinned; unpin it first, with \
`syringe-pin-conversation'"))
          ((null conversation)
           (syringe--open-chat (syringe--add-dot)))
          ((or (null (syringe-conversation-messages conversation))
               (y-or-n-p "Delete this dot and its conversation? "))
           (syringe--delete-conversation conversation)))))

(defun syringe-next-dot ()
  "Jump to the next dot below the current line."
  (interactive)
  (let ((dot (seq-find (lambda (dot) (> (overlay-start dot) (pos-eol)))
                       (syringe--dots))))
    (goto-char (overlay-start (or dot (user-error "No dot below this line"))))))

(defun syringe-previous-dot ()
  "Jump to the previous dot above the current line."
  (interactive)
  (let ((dot (seq-find (lambda (dot) (< (overlay-start dot) (pos-bol)))
                       (reverse (syringe--dots)))))
    (goto-char (overlay-start (or dot (user-error "No dot above this line"))))))

(defun syringe-open-conversation ()
  "Go to the conversation of the dot closest to the current line, or leave it.
Jump to that dot and put the cursor in the popup that shows its
conversation.  With the cursor in the popup, close the popup: the
cursor goes back to where it came from.

While a conversation is pinned, go to that one from wherever the
cursor is, and leave it without closing it.  See
`syringe-pin-conversation'."
  (interactive)
  (cond ((and (syringe--in-popup-p) (syringe--pinned-shown-p))
         (syringe--popup-leave))
        ((syringe--in-popup-p)
         (syringe--popup-hide)
         ;; Coming back to a line with a dot must not open the popup again.
         (setq syringe--followed (syringe--place)))
        (syringe--pinned
         (syringe--open-chat syringe--pinned))
        (t
         (let ((dot (or (syringe--closest-dot)
                        (user-error "No dots in this buffer"))))
           (goto-char (overlay-start dot))
           (syringe--open-chat (overlay-get dot 'syringe-conversation))))))

(defun syringe-pin-conversation ()
  "Pin the conversation that is open, or unpin the one that is pinned.
A pinned conversation stays on the screen wherever the cursor goes,
beside the window that the cursor is in, and its border has another
color.  Only one conversation can be pinned.  While one is,
`syringe-open-conversation' goes to it from anywhere and leaves it
without closing it, the conversations of other dots do not open, and
no new dot can be made.

With the cursor on the line of a dot or in a conversation, pin that
conversation; if another one was pinned, it is not any more.  On the
pinned conversation itself and anywhere else, unpin.  After that the
conversation closes, unless the cursor is in it or on the line of
its dot."
  (interactive)
  (let ((here (if (derived-mode-p 'syringe-chat-mode)
                  (buffer-local-value 'syringe--conversation (current-buffer))
                (syringe--conversation-at-line))))
    (cond ((and here (not (eq here syringe--pinned)))
           (setq syringe--pinned here)
           (syringe--popup-show here)
           (message "Pinned: %s" (syringe-conversation-title here)))
          (syringe--pinned
           (syringe--unpin)
           (setq syringe--followed nil)
           (syringe--follow)
           (message "Unpinned"))
          (t
           (user-error "No conversation is open here, and none is pinned")))))

(defun syringe--dot-label (conversation)
  "Return the line that shows CONVERSATION in the list of dots.
That is its dot, its state unless there is nothing new, its place
and your first message."
  (format "%s %-8s %-28s %s"
          (propertize "●" 'face (syringe--dot-face conversation))
          ;; In words too: the selected line of a list loses its colors.
          (cond ((syringe-conversation-lost conversation) "lost")
                (t (pcase (syringe-conversation-state conversation)
                     ('unread "unread")
                     ('thinking "thinking")
                     ('error "failed")
                     (_ ""))))
          (syringe-conversation-title conversation)
          (truncate-string-to-width
           (string-replace "\n" " "
                           (or (cdr (assq 'user (syringe-conversation-messages
                                                 conversation)))
                               ""))
           60 nil nil t)))

(defun syringe--goto-conversation (conversation)
  "Go to the dot of CONVERSATION, with the conversation in the popup.
From the diff, go to its dot in the diff; from anywhere else, to its
dot in the live code.  If it has only one dot, go to that one.  If
it is about a comment on GitHub, go to the comment in the view of the
pull request.  If it has no dot, because its line is lost, go to the
conversation."
  ;; A dot in a file that is not open comes back when the file is visited.
  (let ((file (syringe-conversation-code-file conversation)))
    (when (and file
               (not (syringe--live-dot
                     (syringe-conversation-code-dot conversation)))
               (file-regular-p (expand-file-name file syringe--root)))
      (find-file-noselect (expand-file-name file syringe--root))))
  (let* ((diff-dot (syringe--live-dot
                    (syringe-conversation-diff-dot conversation)))
         (code-dot (syringe--live-dot
                    (syringe-conversation-code-dot conversation)))
         ;; A comment on GitHub is gone to in the view of the pull request.
         (item-dot (and (syringe-conversation-item conversation)
                        syringe--pull-request
                        (progn
                          (syringe--show-view nil)
                          (seq-find (lambda (dot)
                                      (eq (overlay-buffer dot)
                                          (current-buffer)))
                                    (syringe--live-dots conversation)))))
         (dot (cond (item-dot)
                    ((eq (syringe--window-role (selected-window)) 'diff)
                     (or diff-dot code-dot))
                    (t (or code-dot diff-dot)))))
    (cond ((null dot)
           (syringe--open-chat conversation))
          ((eq dot item-dot))
          ((eq dot code-dot)
           (let ((win (syringe--code-window)))
             (set-window-buffer win (overlay-buffer dot))
             (select-window win)))
          (t
           (when-let* ((win (syringe--window 'diff)))
             (select-window win))
           (switch-to-buffer (overlay-buffer dot))))
    (when dot
      (goto-char (overlay-start dot))
      (syringe--popup-show conversation)
      (syringe--mark-read conversation))))

(defun syringe-list-dots ()
  "Choose a dot from a list of all the dots and jump to it.
The dots with an answer you have not gone to come first, then the
failed ones, then the ones the robot is thinking about, then the
rest.  A line shows the dot, its state, its place and your first
message; type to narrow the list."
  (interactive)
  (unless syringe--conversations
    (user-error "There are no dots yet"))
  (let* ((order '(unread error thinking read))
         (rank (lambda (conversation)
                 (seq-position order
                               (syringe-conversation-state conversation))))
         (conversation
          (syringe--choose "Dot: "
                           (sort (copy-sequence syringe--conversations)
                                 (lambda (a b)
                                   (< (funcall rank a) (funcall rank b))))
                           #'syringe--dot-label)))
    (when conversation
      (syringe--goto-conversation conversation))))

(provide 'syringe-dots)
;;; syringe-dots.el ends here
