;;; syringe-github.el --- The pull request of a review  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has what is kept of the pull request of a review: what you
;; have seen of it and when it is loaded.

;;; Code:

(require 'syringe-core)
(require 'syringe-gh)
(require 'syringe-dots)
(require 'syringe-robot)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--forget-pull-request "syringe-threads" ())
(declare-function syringe--github-show "syringe-threads" ())

;;;; GitHub: the pull request

;; A review can show the pull request that its commit belongs to.  What
;; GitHub knows about the pull request is loaded as a whole, and loaded
;; again after everything that is changed from here; the functions that
;; talk to GitHub are in syringe-gh.el.  Three things are kept
;; on this side, for the whole pull request and not for one review:
;; what you have seen of it, which threads you folded or unfolded by
;; hand, and the conversations with the robot about its comments.
;;
;; A review of a Perforce workspace shows a review on Swarm in the same
;; way.  This part and the ones after it say pull request and GitHub
;; for both, and reach either through `syringe--forge'.  A version of a
;; review on Swarm stands where a commit of a pull request does.

(defvar-local syringe--thread nil
  "The thread that this buffer shows in a window of its own.")

(defvar-local syringe--filter nil
  "What the view of the pull request shows: nil, `pending' or `unseen'.")

(defvar-local syringe--editing nil
  "The pending comments whose text is being edited, as (THREAD-ID . COMMENT).
The text is in the input line of the thread.")

(defvar-local syringe--rows nil
  "How many lines this buffer takes in a window, as (WIDTH . LINES) pairs.
There is a pair for every width that the lines were counted for.")

(defun syringe--viewer ()
  "Return your login on GitHub."
  (plist-get syringe--pull-request :viewer))

(defun syringe--pull-loaded ()
  "Signal an error if the pull request of the review is not loaded."
  (unless syringe--pull-request
    (user-error "No %s is loaded" (syringe--forge 'name nil))))

(defun syringe--pull-title ()
  "Return the name of the pull request of the review, as a line starts with it."
  (let ((name (syringe--forge 'name syringe--pull-number)))
    (concat (upcase (substring name 0 1)) (substring name 1))))

(defun syringe--threads ()
  "Return the threads of the pull request, the drafts last."
  (append (plist-get syringe--pull-request :threads) syringe--drafts))

(defun syringe--draft-p (thread)
  "Return non-nil if THREAD is a draft: GitHub does not have it yet."
  (memq thread syringe--drafts))

(defun syringe--all-comments ()
  "Return every comment of the pull request, each as (COMMENT . THREAD).
THREAD is nil for a general comment and for the summary of a review."
  (append (mapcar #'list (plist-get syringe--pull-request :comments))
          (cl-loop for thread in (plist-get syringe--pull-request :threads)
                   append (mapcar (lambda (comment) (cons comment thread))
                                  (syringe-thread-comments thread)))))

(defun syringe--pending-comments ()
  "Return your comments that are not submitted yet."
  (cl-loop for (comment . nil) in (syringe--all-comments)
           when (eq (syringe-comment-state comment) 'pending)
           collect comment))

(defun syringe--thread-task (thread)
  "Return the task state of the first comment of THREAD, or nil.
It is nil on GitHub, which has no tasks, and for a draft."
  (and-let* ((first (car (syringe-thread-comments thread))))
    (syringe-comment-task first)))

(defun syringe--thread-state (thread)
  "Return the words for the state of THREAD, or nil if it is only open."
  (cond ((memq (syringe--thread-task thread) '(open addressed verified))
         (format "task: %s" (syringe--thread-task thread)))
        ((syringe-thread-resolved thread) "resolved")
        ((syringe-thread-outdated thread) "outdated")))

(defun syringe--commit-name (commit)
  "Return what COMMIT of the pull request is, its short name and its subject."
  (format "%s %s %s"
          (plist-get (syringe--forge 'words) :step)
          (substring commit 0 (min 7 (length commit)))
          (or (cdr (assoc commit (plist-get syringe--pull-request :commits)))
              "(not a commit of the pull request any more)")))

(defun syringe--pull-description ()
  "Return sentences that tell the robot of the pull request of the review.
Return an empty string if the review has none."
  (if syringe--pull-number
      (syringe--forge 'description syringe--pull-number)
    ""))

(defun syringe--thread-title (thread)
  "Return where THREAD is, such as \"src/main.c:42\".
For a thread about several lines that is \"src/main.c:40-42\"."
  (concat (syringe-thread-path thread)
          (and (syringe-thread-start thread)
               (format ":%d-" (syringe-thread-start thread)))
          (and (syringe-thread-line thread)
               (format (if (syringe-thread-start thread) "%d" ":%d")
                       (syringe-thread-line thread)))
          (and (eq (syringe-thread-side thread) 'left) " (removed)")))

(defun syringe--github-buffers ()
  "Return the buffers that show a thread or the view of the pull request."
  (seq-filter (lambda (buffer)
                (with-current-buffer buffer
                  (derived-mode-p 'syringe-github-mode)))
              (buffer-list)))

;;;; GitHub: what you have seen

;; When a pull request is loaded, it is compared with what you have
;; seen of it.  Each difference is a change.  A change becomes seen
;; when the cursor reaches it, and what you have seen is then brought
;; up to date, so that the next load does not report it again.

(defun syringe--comment-digest (comment)
  "Return a string that differs when the text or the state of COMMENT does."
  (md5 (format "%s %s"
               (syringe-comment-state comment)
               (syringe-comment-body comment))))

(defun syringe--find-changes ()
  "Return how the pull request differs from what you have seen of it.
The value is a list of changes.  A change is a property list:

  :kind    what happened: `thread', `reply', `comment' or `review' for
           something new, `edited', `deleted', `dismissed', `resolved',
           `reopened', `outdated', `commits', `described', or the new
           state of the pull request, such as `merged'; on Swarm also
           `task', for a task that changed its state, and `stale', for
           your vote when a newer version has come
  :who     the login of who did it, if GitHub tells
  :thread  the thread that it happened in, or nil
  :slot, :id and :value
           what to put into `syringe--seen' once you have seen the
           change; see `syringe--see'
  :seen    non-nil once you have seen it

What you have never seen anything of is noted as seen without a
change: the newest commit, the state and the description of a pull
request that is loaded for the first time, and the state of a thread
that is new."
  (let* ((pull syringe--pull-request)
         (changes nil)
         (change (lambda (kind who slot id value &optional thread)
                   (push (list :kind kind :who who :thread thread
                               :slot slot :id id :value value :seen nil)
                         changes))))
    (pcase-dolist (`(,slot ,kind ,value ,who)
                   `((:head commits ,(plist-get pull :head)
                            ,(plist-get pull :author))
                     (:state ,(plist-get pull :state) ,(plist-get pull :state)
                             nil)
                     (:text described
                            ,(md5 (concat (plist-get pull :title) "\n"
                                          (plist-get pull :body)))
                            ,(plist-get pull :author))))
      (cond ((not (plist-get syringe--seen slot))
             (setq syringe--seen (plist-put syringe--seen slot value)))
            ((not (equal value (plist-get syringe--seen slot)))
             (funcall change kind who slot nil value))))
    ;; A vote that is given or taken back is no news; you did that.
    (let ((vote (plist-get pull :vote)))
      (cond ((equal vote (plist-get syringe--seen :vote)))
            ((nth 2 vote)
             (funcall change 'stale nil :vote nil vote))
            (t
             (setq syringe--seen (plist-put syringe--seen :vote vote)))))
    (let ((now (syringe--all-comments)))
      (pcase-dolist (`(,comment . ,thread) now)
        (let* ((id (syringe-comment-id comment))
               (digest (syringe--comment-digest comment))
               (seen (cdr (assoc id (plist-get syringe--seen :comments))))
               (kind (cond ((equal digest (nth 1 seen)) nil)
                           ((eq (syringe-comment-state comment) 'dismissed)
                            'dismissed)
                           (seen 'edited)
                           ((null thread)
                            (if (syringe-comment-state comment)
                                'review
                              'comment))
                           ((eq comment (car (syringe-thread-comments thread)))
                            'thread)
                           (t 'reply))))
          (when kind
            (funcall change kind (syringe-comment-author comment) :comments id
                     (list (syringe-comment-author comment) digest
                           (and thread (syringe-thread-id thread)))
                     thread))))
      (pcase-dolist (`(,id ,author ,_digest ,thread)
                     (plist-get syringe--seen :comments))
        (unless (seq-some (lambda (pair)
                            (equal id (syringe-comment-id (car pair))))
                          now)
          (funcall change 'deleted author :comments id nil
                   (seq-find (lambda (this)
                               (equal thread (syringe-thread-id this)))
                             (plist-get pull :threads))))))
    (dolist (thread (plist-get pull :threads))
      (let* ((id (syringe-thread-id thread))
             (seen (assoc id (plist-get syringe--seen :threads)))
             (resolved (syringe-thread-resolved thread))
             (task (syringe--thread-task thread))
             (value (list (or task (and resolved t))
                          (syringe-thread-outdated thread))))
        (cond ((null seen)
               (setq syringe--seen
                     (plist-put syringe--seen :threads
                                (cons (cons id value)
                                      (plist-get syringe--seen :threads)))))
              ((eq (nth 1 seen) (car value))
               (when (and (nth 1 value) (not (nth 2 seen)))
                 (funcall change 'outdated nil :threads id value thread)))
              ;; Swarm does not tell who changed a task.
              (task
               (funcall change 'task nil :threads id value thread))
              (t
               (funcall change (if resolved 'resolved 'reopened) resolved
                        :threads id value thread)))))
    (nreverse changes)))

(defun syringe--see (change)
  "Note that you have seen CHANGE, so that it is no news any more."
  (let* ((slot (plist-get change :slot))
         (id (plist-get change :id))
         (value (plist-get change :value))
         (old (plist-get syringe--seen slot)))
    (setq syringe--seen
          (plist-put syringe--seen slot
                     (if id
                         ;; A deleted comment has no value: it is forgotten.
                         (append (and value (list (cons id value)))
                                 (assoc-delete-all id old))
                       value)))
    (plist-put change :seen t)))

(defun syringe--note-changes ()
  "Work out what is news in the pull request that was just loaded.
What you did yourself is no news and is noted as seen.  A thread that
has news which the load before did not have is not kept folded by
hand any more.  The robot hears of a new version of a review on
Swarm."
  (let ((before syringe--changes))
    (setq syringe--changes nil)
    (dolist (change (syringe--find-changes))
      (if (equal (plist-get change :who) (syringe--viewer))
          (syringe--see change)
        (push change syringe--changes)
        (unless (seq-some (lambda (old)
                            (and (eq (plist-get old :kind)
                                     (plist-get change :kind))
                                 (equal (plist-get old :id)
                                        (plist-get change :id))))
                          before)
          (when-let* ((thread (plist-get change :thread)))
            (setq syringe--folds
                  (assoc-delete-all (syringe-thread-id thread)
                                    syringe--folds)))
          (when-let* (((eq (plist-get change :kind) 'commits))
                      (told (plist-get (syringe--forge 'words) :told)))
            (syringe--tell-robot 'version told)))))
    (setq syringe--changes (nreverse syringe--changes))))

(defun syringe--unseen ()
  "Return the changes that you have not seen yet."
  (seq-remove (lambda (change) (plist-get change :seen)) syringe--changes))

(defun syringe--thread-changes (thread)
  "Return the changes that happened in THREAD."
  (seq-filter (lambda (change) (eq thread (plist-get change :thread)))
              syringe--changes))

(defun syringe--change-label (change)
  "Return the words that say what CHANGE is."
  (let ((who (plist-get change :who)))
    (pcase (plist-get change :kind)
      ('thread "new thread")
      ('reply "new reply")
      ('comment "new comment")
      ('review "new review")
      ('edited "edited")
      ('dismissed "dismissed")
      ('deleted (format "a comment of %s was deleted" who))
      ('resolved (format "resolved by %s" who))
      ('reopened "reopened")
      ('outdated "outdated")
      ('task (pcase (car (plist-get change :value))
               ('comment "not a task any more")
               (task (format "task: %s" task))))
      ('stale "your vote is stale: a newer version came")
      ('commits (plist-get (syringe--forge 'words) :news))
      ('described "the title or the description was edited")
      (state (format "the %s is %s now" (syringe--forge 'name nil) state)))))

(defun syringe--folded-p (thread)
  "Return non-nil if THREAD is shown folded, in one line.
That is as you left it by hand.  Else a resolved thread is folded,
unless the last load brought news of it."
  (let ((by-hand (assoc (syringe-thread-id thread) syringe--folds)))
    (if by-hand
        (cdr by-hand)
      (and (syringe-thread-resolved thread)
           (not (syringe--thread-changes thread))))))

;;;; GitHub: loading the pull request

(defun syringe--item-comment (item)
  "Return the comment that ITEM names, or the first comment of its thread.
ITEM names a comment, a thread or the pull request, as the property
`syringe-item' of a line does.  Return nil for the pull request, and
if GitHub does not have ITEM any more."
  (cl-loop for (comment . thread) in (syringe--all-comments)
           when (or (equal item (syringe-comment-id comment))
                    (and thread (equal item (syringe-thread-id thread))))
           return comment))

(defun syringe--item-url (item)
  "Return the page on GitHub of ITEM, or nil if GitHub does not have ITEM.
See `syringe--item-comment' for ITEM."
  (if (equal item "pull request")
      (plist-get syringe--pull-request :url)
    (when-let* ((comment (syringe--item-comment item)))
      (syringe-comment-url comment))))

(defun syringe--item-line (item text)
  "Return where the line of ITEM that reads TEXT starts in this buffer.
If ITEM has no such line, return where its first line starts, and
nil if this buffer does not show ITEM."
  (save-excursion
    (goto-char (point-min))
    (let ((first nil)
          (found nil))
      (while (not (or found (eobp)))
        (when (equal item (get-text-property (point) 'syringe-item))
          (unless first
            (setq first (point)))
          (when (equal text (buffer-substring-no-properties (point) (pos-eol)))
            (setq found (point))))
        (forward-line 1))
      (or found first))))

(defun syringe--item-title ()
  "Return a name for what the current line of a thread or of the view is.
Signal an error on a line that is being typed."
  (let ((comment (get-text-property (pos-bol) 'syringe-comment))
        (thread (get-text-property (pos-bol) 'syringe-thread)))
    (cond (comment
           (format "%s on %s"
                   (syringe-comment-author comment)
                   (if thread
                       (syringe--thread-title thread)
                     (concat "the " (syringe--forge 'name nil)))))
          (thread
           (format "the thread on %s" (syringe--thread-title thread)))
          ((get-text-property (pos-bol) 'syringe-item)
           (syringe--forge 'name syringe--pull-number))
          (t (user-error "A dot cannot sit on a line that you are typing")))))

(defun syringe--versions-line ()
  "Return a line about the versions of the review on Swarm, or an empty string.
It says which version the workspace has, what the diff is taken
against and how you voted.  A pull request has no versions."
  (let ((pull syringe--pull-request)
        (against (plist-get syringe--about :against)))
    (if (not (plist-member pull :have))
        ""
      (let ((head (plist-get pull :head))
            (have (plist-get pull :have)))
        (concat
         (string-join
          (delq nil
                (list
                 (cond ((null have)
                        (format "Your files are of none of its %d versions"
                                head))
                       ;; Which version they started as is then a guess.
                       ((plist-get pull :differ)
                        (format "Your files are not as any version has them; \
the nearest is version %d of %d"
                                have head))
                       ((< have head)
                        (format "You have version %d of %d: unshelve the \
newest"
                                have head))
                       (t (format "You have version %d of %d" have head)))
                 (if against
                     (format "The diff shows what changed since version %d"
                             (car against))
                   "The diff shows the whole change")
                 (pcase (plist-get pull :vote)
                   (`(,value ,_ ,stale)
                    (format "You voted %s%s"
                            (if (> value 0) "up" "down")
                            (if stale ", on an older version" ""))))))
          ".  ")
         ".\n")))))

(defun syringe--show-status ()
  "Show the line about the pull request above the diff.
It stands under the messages of the commits.  It has the title of
the pull request and says how many changes you have not seen and how
many of your comments are pending.  A review on Swarm has a second
line; see `syringe--versions-line'."
  (when-let* ((buffer (get-buffer syringe--diff-buffer)))
    (with-current-buffer buffer
      (save-excursion
        (let ((inhibit-read-only t))
          (goto-char (point-min))
          (when-let* ((status (text-property-search-forward 'syringe-status)))
            (delete-region (prop-match-beginning status)
                           (prop-match-end status)))
          (when syringe--pull-request
            (goto-char (point-min))
            (when (re-search-forward "^diff --git " nil 'move)
              (goto-char (pos-bol)))
            (insert (propertize
                     (format "%s: %s  (%d unseen, %d pending)\n%s"
                             (syringe--pull-title)
                             (plist-get syringe--pull-request :title)
                             (length (syringe--unseen))
                             (length (syringe--pending-comments))
                             (syringe--versions-line))
                     'face 'syringe-pull-request
                     ;; The diff is fontified, which takes `face' away.
                     'font-lock-face 'syringe-pull-request
                     'syringe-status t))))))))

(defun syringe--shown-diff ()
  "Return the diff that the current buffer shows.
That is its text without the lines about the pull request."
  (save-restriction
    (widen)
    (let ((status (text-property-any (point-min) (point-max)
                                     'syringe-status t)))
      (concat (buffer-substring-no-properties (point-min)
                                              (or status (point-max)))
              (and status
                   (buffer-substring-no-properties
                    (next-single-property-change status 'syringe-status
                                                 nil (point-max))
                    (point-max)))))))

(defun syringe--take-pull-request (number)
  "Make pull request NUMBER the one of the open review.
What is kept about it comes back: what you have seen, what you folded
and the conversations about its comments."
  (setq syringe--pull-number number)
  (let ((data (syringe--read-data (syringe--pull-file))))
    (setq syringe--seen (plist-get data :seen)
          syringe--folds (plist-get data :folds)
          syringe--conversations
          (append syringe--conversations
                  (mapcar #'syringe--conversation-from-data
                          (plist-get data :conversations))))))

(defun syringe--github-load ()
  "Load the pull request of the review from GitHub, in the background.
When it has arrived, show it, and say how many changes are unseen,
and what the last submit could not do."
  (when syringe--pull-number
    (let ((file syringe--file)
          (number syringe--pull-number))
      (syringe--forge
       'load syringe--root number
       (lambda (ok pull)
         ;; The review may have been closed in the meantime.
         (when (and (equal file syringe--file)
                    (eql number syringe--pull-number))
           (if (not ok)
               (message "Syringe: %s could not be loaded: %s"
                        (syringe--forge 'name number) pull)
             (setq syringe--pull-request pull)
             (syringe--note-changes)
             (setq syringe--seen
                   (plist-put syringe--seen :commits
                              (mapcar #'car (plist-get pull :commits))))
             (syringe--github-show)
             (syringe--save-soon)
             (message "Syringe: %s has %d unseen changes%s"
                      (syringe--forge 'name number) (length (syringe--unseen))
                      (if syringe--said (concat ".  " syringe--said) ""))
             (setq syringe--said nil))))))))

(defun syringe--github-find ()
  "Ask GitHub which pull requests have the commit of the review; take one.
Of several, keep the one that the review has already; if it has none
of them, ask which one to take.  If GitHub knows none, keep the one
that the review has.  The answer comes in the background."
  (let* ((file syringe--file)
         (take (lambda (number)
                 (when (and number (equal file syringe--file))
                   (unless (eql number syringe--pull-number)
                     (syringe--choose-pull-request number))
                   (syringe--github-load)))))
    (syringe--forge
     'find syringe--root (plist-get syringe--about :commit)
     (lambda (found)
       (cond ((or (null found) (assq syringe--pull-number found))
              (funcall take syringe--pull-number))
             ((null (cdr found))
              (funcall take (caar found)))
             (t
              ;; Not from within the process that brought the answer:
              ;; this asks a question.
              (run-at-time
               0 nil
               (lambda ()
                 (funcall take
                          (car (syringe--choose
                                "Pull request: " found
                                (lambda (pull)
                                  (format "#%d %s"
                                          (car pull) (cdr pull))))))))))))))

(defun syringe--choose-pull-request (number)
  "Show pull request NUMBER in this repository from now on, or none with nil.
The conversations about the comments of the pull request that was
shown go away with it; they are kept on disk."
  (syringe--save)
  (dolist (conversation (copy-sequence syringe--conversations))
    (when (syringe-conversation-item conversation)
      (setq syringe--conversations (delq conversation syringe--conversations))
      (syringe--drop conversation)))
  (syringe--forget-pull-request)
  (syringe--write-data (syringe--github-file "chosen.eld")
                       (if number (list :number number) (list :off t)))
  (when number
    (syringe--take-pull-request number)))

(defun syringe-choose-pull-request (number)
  "Show pull request NUMBER in the reviews of this repository, and load it.
With NUMBER nil, show none and do not look for one any more.
Interactively, ask for the number; RET alone means none."
  (interactive
   (list (let ((typed (read-string
                       "Pull request number (none: turn GitHub off): ")))
           (unless (string-blank-p typed)
             (string-to-number typed)))))
  (unless syringe--file
    (user-error "No review is open"))
  (when (eq (syringe--system) 'p4)
    (user-error "A review of a Perforce workspace shows the review on Swarm \
that it was started with"))
  (syringe--choose-pull-request number)
  (syringe--github-load))

(defun syringe--github-open ()
  "Take up the pull request of the review that was just opened.
That is the pull request that this repository last showed, if the
commit of the review is known to be one of its commits.  Else GitHub
is asked which pull requests have the commit.  A review of a Perforce
workspace belongs to no commit: it says itself which review on Swarm
it shows, and nothing is looked for."
  (let* ((chosen (syringe--forge 'chosen))
         (number (plist-get chosen :number))
         (commit (plist-get syringe--about :commit)))
    (unless (plist-get chosen :off)
      (when number
        (syringe--take-pull-request number))
      (if (or (null commit)
              (member commit (plist-get syringe--seen :commits)))
          (syringe--github-load)
        (syringe--github-find)))))

(defun syringe--github-refresh ()
  "Load the pull request of the review again, or look for one if it has none."
  (if syringe--pull-number
      (syringe--github-load)
    (syringe--github-open)))

(provide 'syringe-github)
;;; syringe-github.el ends here
