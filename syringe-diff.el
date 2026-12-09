;;; syringe-diff.el --- The diff under review  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has the buffer with the diff, and takes the diff again when
;; the code changes.

;;; Code:

(require 'diff-mode)
(require 'syringe-core)
(require 'syringe-popup)
(require 'syringe-dots)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--arrange-threads "syringe-threads" ())
(declare-function syringe--github-refresh "syringe-github" ())
(declare-function syringe--put-threads "syringe-threads" ())
(declare-function syringe--show-status "syringe-github" ())
(declare-function syringe--shown-diff "syringe-github" ())
(declare-function syringe-pull-request "syringe-view" ())

(defcustom syringe-diff-visit-selects-code t
  "Non-nil means RET in the diff also moves the cursor to the code window.
When nil, the code window shows the place but the cursor stays in the diff."
  :type 'boolean
  :group 'syringe)

(defvar syringe--refresh-timer nil
  "The timer that takes the diff again once Emacs is idle, or nil.")

(defconst syringe--refresh-delay 0.5
  "How long Emacs must be idle before the diff is taken again, in seconds.")

;;;; The diff

(defun syringe--each-diff-line (function)
  "Call FUNCTION on the lines of the hunks of the diff, from the top.
The current buffer is the diff.  FUNCTION is called with point at the
start of a line and with three arguments: the file that the hunk is
about, the first character of the line, and the number of the line
in that file.  The character is a space for an unchanged line, `+'
for an added one and `-' for a removed one; a removed line is
numbered as in the old file, the others as in the new file.  Stop
when FUNCTION returns non-nil, and return that value."
  (save-excursion
    (goto-char (point-min))
    (let (file old new result)
      (while (not (or result (eobp)))
        (cond
         ;; The two lines that name the file of the hunks that follow.
         ((looking-at "--- \\(?:a/\\)?\\(.*\\)\n\\+\\+\\+ \\(?:b/\\)?\\(.*\\)$")
          ;; A deleted file has no new name.
          (setq file (if (equal (match-string 2) "/dev/null")
                         (match-string-no-properties 1)
                       (match-string-no-properties 2))
                old nil)
          (forward-line 1))
         ;; The header of a hunk gives the first line number on each side.
         ((looking-at "@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)")
          (setq old (string-to-number (match-string 1))
                new (string-to-number (match-string 2))))
         ;; A line of a hunk.
         ((and old (memq (char-after) '(?\s ?+ ?-)))
          (let ((kind (char-after)))
            (setq result (funcall function file kind
                                  (if (eq kind ?-) old new)))
            (unless (eq kind ?-)
              (setq new (1+ new)))
            (unless (eq kind ?+)
              (setq old (1+ old)))))
         ;; Anything else, but for the note about a missing last
         ;; newline, ends the hunk.
         ((and old (not (eq (char-after) ?\\)))
          (setq old nil)))
        (forward-line 1))
      result)))

(defun syringe--diff-line-info ()
  "Return (FILE LINE KIND) for the diff line at point, or nil outside a hunk.
KIND is the first character of the line: a space for an unchanged
line, `+' for an added one, `-' for a removed one.  LINE counts in
the new file, or in the old file for a removed line."
  (let ((target (pos-bol)))
    (syringe--each-diff-line
     (lambda (file kind number)
       (and (= (point) target)
            (list file number kind))))))

;; The next three functions find the lines of the conversations in the
;; diff and draw their dots there.

(defun syringe--diff-find (file text removed number)
  "Return the start of the line of the diff that shows line TEXT of FILE.
With REMOVED non-nil that is a removed line, and else a line of the
file as it is now.  Of several such lines, return the one whose line
number in the file is nearest to NUMBER.  Return nil if there is
none.  The current buffer is the diff."
  (let (found distance)
    (syringe--each-diff-line
     (lambda (this kind line)
       (when (and (equal this file)
                  (eq (eq kind ?-) (and removed t))
                  (equal text (buffer-substring-no-properties
                               (1+ (point)) (pos-eol))))
         (let ((far (abs (- line (or number line)))))
           (when (or (null distance) (< far distance))
             (setq found (point)
                   distance far))))
       ;; Go on to the end: a later line may be nearer.
       nil))
    found))

(defun syringe--diff-find-code-line (conversation)
  "Return the start of the line of the diff that shows the line of CONVERSATION.
That is a line of the file as it is now, which CONVERSATION remembers
in its `code-' slots.  Return nil if the diff does not show the line.
The current buffer is the diff.

The line is looked for in the file as it is on disk, which the diff
was taken from; see `syringe--find-code-line'.  Then the diff shows
that line of the file or it does not.  A line of the diff that only
reads the same is another line: a closing brace reads the same all
over a file."
  (let* ((file (syringe-conversation-code-file conversation))
         (path (expand-file-name file syringe--root))
         (lines (and (file-regular-p path)
                     (with-temp-buffer
                       (insert-file-contents path)
                       (syringe--lines))))
         (index (and lines (syringe--find-code-line conversation lines))))
    (when index
      (syringe--each-diff-line
       (lambda (this kind number)
         (and (equal this file)
              (not (eq kind ?-))
              (= number (1+ index))
              ;; A diff that is older than the file may have another
              ;; line under this number.
              (equal (aref lines index)
                     (buffer-substring-no-properties (1+ (point)) (pos-eol)))
              (point)))))))

(defun syringe--diff-position (conversation)
  "Return the position in the diff of the line of CONVERSATION, or nil.
Return nil if there is no diff, or if the diff does not have the line."
  (let ((buffer (get-buffer syringe--diff-buffer))
        (text (syringe-conversation-diff-text conversation)))
    (when buffer
      (with-current-buffer buffer
        (cond ((syringe-conversation-code-file conversation)
               ;; A line that is lost in the code has no place here either.
               (unless (syringe-conversation-lost conversation)
                 (syringe--diff-find-code-line conversation)))
              ;; A line that is only in the diff.
              ((syringe-conversation-diff-file conversation)
               (syringe--diff-find
                (syringe-conversation-diff-file conversation)
                (substring text 1)
                (eq (aref text 0) ?-)
                (syringe-conversation-diff-number conversation)))
              ;; A line outside the hunks, such as the header of a file.
              (text
               (save-excursion
                 (goto-char (point-min))
                 (and (re-search-forward (concat "^" (regexp-quote text) "$")
                                         nil t)
                      (pos-bol)))))))))

(defun syringe--place-diff-dots ()
  "Draw the dots of the diff afresh.
Every conversation gets a dot on the line of the diff that shows its
line, if the diff has that line.  A conversation about a line that
is only in the diff is lost when the diff does not have the line."
  (when-let* ((buffer (get-buffer syringe--diff-buffer)))
    (with-current-buffer buffer
      (mapc #'delete-overlay (syringe--dots))
      (dolist (conversation syringe--conversations)
        (let ((position (syringe--diff-position conversation)))
          (setf (syringe-conversation-diff-dot conversation) nil)
          (when (and (syringe-conversation-diff-text conversation)
                     (not (syringe-conversation-code-file conversation)))
            (setf (syringe-conversation-lost conversation) (null position)))
          (when position
            (syringe--make-dot conversation buffer position))))
      (syringe--sync))))

(defun syringe--at-pull-request-p ()
  "Return non-nil if point is on the line about the pull request or above it.
Above that line are the messages of the commits.  Return nil if the
diff has no such line, which is when the review has no pull request."
  (when-let* ((status (text-property-any (point-min) (point-max)
                                         'syringe-status t)))
    (<= (pos-bol) status)))

(defun syringe-diff-visit ()
  "Show the live code for the diff line at point in the code window.
The line is found by its text, so this still works after the file
has been edited.  On the line about the pull request, and on the
messages of the commits above it, show the pull request instead."
  (interactive)
  (if (syringe--at-pull-request-p)
      (syringe-pull-request)
    (pcase-let* ((removed (save-excursion (beginning-of-line)
                                          (looking-at "-")))
                 (`(,buffer ,_ ,pos ,src . ,_)
                  (condition-case err
                      (diff-find-source-location nil (not removed) t)
                    ;; For example a line of a file that was deleted.
                    (error (user-error "No live code for this line: %s"
                                       (error-message-string err))))))
      (syringe--show-code buffer (+ (car pos) (cdr src))
                          syringe-diff-visit-selects-code))))

;; In a read-only diff, RET comes from `diff-mode-shared-map', which wins
;; over the keymap of a major mode.  Hence the remap as well as RET.
(defvar-keymap syringe-diff-mode-map
  "RET" #'syringe-diff-visit
  "<remap> <diff-goto-source>" #'syringe-diff-visit)

(define-derived-mode syringe-diff-mode diff-mode "Syringe-Diff"
  "Major mode for the diff under review.
RET goes to the live code for the line at point.  On the messages of
the commits and the line about the pull request, it goes to the pull
request."
  (setq buffer-read-only t
        diff-mode-read-only t
        mode-line-process '(:eval (syringe--session-indicator)))
  ;; `g' takes the diff of the review again.
  (setq-local revert-buffer-function
              (lambda (&rest _) (syringe--refresh-by-hand))))

(defun syringe--fill-diff-buffer (diff root)
  "Make the diff buffer show DIFF, a diff of the repository at ROOT.
If the review has a pull request, the line about it and its threads
are put into the diff too."
  (with-current-buffer (get-buffer-create syringe--diff-buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert diff))
    ;; File names in the diff are relative to the root of the repository.
    (setq default-directory root)
    (syringe-diff-mode)
    (syringe--show-status)
    (syringe--put-threads)
    (goto-char (point-min))))

(defun syringe--show-diff-buffer ()
  "Show the diff buffer, in the window that shows a diff if there is one."
  (when-let* ((win (syringe--window 'diff)))
    (select-window win))
  (switch-to-buffer syringe--diff-buffer))

(defun syringe--repository (directory)
  "Return the root of the git repository that contains DIRECTORY."
  (expand-file-name
   (or (locate-dominating-file directory ".git")
       (user-error "No git repository at %s" directory))))

(defun syringe--untracked-diff (root)
  "Return a diff that adds every file in ROOT that git does not track.
Files that git ignores are left out."
  (mapconcat
   (lambda (file)
     (with-temp-buffer
       (setq default-directory root)
       ;; Against /dev/null, the empty file, a file is all additions.
       ;; Git exits with 1 here, which only says that the two differ.
       (call-process "git" nil t nil
                     "--no-pager" "diff" "--no-color" "--no-ext-diff"
                     "--no-index" "--" "/dev/null" file)
       (buffer-string)))
   (split-string (or (syringe--git root "ls-files" "--others"
                                   "--exclude-standard" "-z")
                     "")
                 "\0" t)
   ""))

;; The kind of a review in a git repository is `unstaged' for the
;; changes that are not staged, or a revision, a string as it was
;; typed, for everything that has changed since that revision.

(defun syringe-git-commit (root)
  "Return the commit that is checked out in the repository at ROOT."
  (syringe--git root "rev-parse" "HEAD"))

(defun syringe-git-head (root _kind)
  "Return the short name and the subject of the commit checked out at ROOT."
  (syringe--git root "log" "-1" "--format=%h %s"))

(defun syringe-git-changes (root kind _against)
  "Return the diff that a review of KIND shows for the repository at ROOT.
It shows the code as it is now: the work that is not committed and
the files that git does not track are part of it.  A review of the
unstaged changes starts from what is staged, a review since a
revision from that revision.

A review since a revision has the messages of the commits that came
after it above the diff, as `git log' prints them."
  (concat (pcase kind
            ('unstaged "")
            (_ (let ((log (syringe--git root "--no-pager" "log" "--no-color"
                                        "--format=medium"
                                        (concat kind "..HEAD"))))
                 ;; No commit came after the one that is checked out.
                 (if (member log '(nil ""))
                     ""
                   (concat log "\n\n")))))
          (syringe--git-diff root (pcase kind
                                    ('unstaged nil)
                                    (_ (list kind))))
          (syringe--untracked-diff root)))

(defun syringe-git-description (kind _against)
  "Return a sentence that tells the robot how to see the change of KIND."
  (pcase kind
    ('unstaged "The change is my work that is not committed: what the \
command \"git diff\" prints, run from the root of the repository, together \
with the new files that git does not track yet; the command \"git ls-files \
--others --exclude-standard\" lists those.")
    (_ (format "The change is everything between the revision %s and the \
files as they are now, my work that is not committed included: what the \
command \"git diff %s\" prints, run from the root of the repository, \
together with the new files that git does not track yet; the command \"git \
ls-files --others --exclude-standard\" lists those.  The command \"git log \
%s..HEAD\" prints the messages of the commits that came after the revision; \
read them too."
               kind kind kind))))

(defun syringe-git-label (kind)
  "Return a few words that say what a review of KIND reviews."
  (pcase kind
    ('unstaged "unstaged")
    (_ (format "since %s" kind))))

(defun syringe-git-nothing (kind)
  "Return the words that say why a review of KIND has no changes."
  (pcase kind
    ('unstaged "no unstaged changes and no new files")
    (_ (format "nothing has changed since %s" kind))))

(defun syringe--current-p ()
  "Return non-nil if the open review is of the commit that is checked out."
  (and syringe--file
       (equal (plist-get syringe--about :commit)
              (syringe--code 'commit syringe--root))))

(defun syringe--refresh-diff ()
  "Take the diff of the open review again and show it.
The conversations stay: their dots are drawn again in the new diff.
Do nothing if the diff has not changed."
  (when (and syringe--file (get-buffer syringe--diff-buffer))
    (let ((diff (syringe--code 'changes syringe--root
                               (plist-get syringe--about :kind)
                               (plist-get syringe--about :against))))
      (with-current-buffer syringe--diff-buffer
        (unless (equal diff (syringe--shown-diff))
          ;; Keep the buffer and every window that shows it on the line
          ;; they were on.
          (let ((line (line-number-at-pos nil t))
                (places
                 (mapcar (lambda (win)
                           (list win
                                 (line-number-at-pos (window-point win) t)
                                 (line-number-at-pos (window-start win) t)))
                         (get-buffer-window-list nil nil t))))
            (syringe--fill-diff-buffer diff syringe--root)
            (goto-char (syringe--line-start (1- line)))
            (pcase-dolist (`(,win ,point ,start) places)
              (set-window-point win (syringe--line-start (1- point)))
              (set-window-start win (syringe--line-start (1- start)))))
          (syringe--place-diff-dots)
          (syringe--arrange-threads)
          ;; From now on a new conversation tells the robot that the
          ;; code is not what it read.
          (setq syringe--about (plist-put syringe--about :changed t))
          (syringe--write-text (syringe--diff-file syringe--file) diff)
          (syringe--save))))))

(defun syringe--refresh-if-current ()
  "Take the diff again if the review is of the commit that is checked out.
After a `git checkout' of another commit the review keeps its diff:
that commit has a review of its own."
  (with-demoted-errors "Syringe: %S"
    (when (syringe--current-p)
      (syringe--refresh-diff))))

(defun syringe--refresh-soon ()
  "Take the diff again once Emacs is idle.
Several files that change at once then cost one diff."
  (when (timerp syringe--refresh-timer)
    (cancel-timer syringe--refresh-timer))
  (setq syringe--refresh-timer
        (run-with-idle-timer syringe--refresh-delay nil
                             #'syringe--refresh-if-current)))

(defun syringe--refresh-by-hand ()
  "Take the diff of the open review again, because you asked for it.
If another commit is checked out than the one the review belongs to,
offer to carry the review over to that commit.  Load the pull request
of the review again too."
  (unless syringe--file
    (user-error "No review is open"))
  (if (syringe--current-p)
      (syringe--refresh-diff)
    (unless (y-or-n-p "This review is of another commit.  Carry it over to \
the commit that is checked out? ")
      (user-error "The review stays with its commit"))
    (let ((before syringe--about))
      (setq syringe--about
            (plist-put (plist-put (copy-sequence before)
                                  :commit (syringe--code 'commit syringe--root))
                       :head (syringe--code 'head syringe--root
                                            (plist-get before :kind))))
      ;; If the diff cannot be taken, the review stays where it was.
      (condition-case err
          (syringe--refresh-diff)
        (error (setq syringe--about before)
               (signal (car err) (cdr err))))))
  (syringe--github-refresh)
  (syringe--save))

(provide 'syringe-diff)
;;; syringe-diff.el ends here
