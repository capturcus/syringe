;;; syringe-swarm.el --- Swarm, through the curl program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part reaches Swarm, where a change in a Perforce workspace is
;; reviewed; see `syringe--forge'.  Swarm has no pending comments:
;; whatever it has, everybody sees.  So your pending comments are kept
;; here, in a file next to the saved reviews, and go to Swarm when you
;; submit them.

;;; Code:

(require 'syringe-core)
(require 'syringe-dots)
(require 'syringe-p4)

(defcustom syringe-curl-program "curl"
  "The curl program, which talks to Swarm."
  :type 'string
  :group 'syringe)

(defvar syringe-swarm--page-size 100
  "How many comments Swarm is asked for at a time.")

(defvar syringe-swarm--servers nil
  "The Swarm of each workspace that was asked, as (ROOT URL USER).")

;;;; Swarm: the curl program

(defun syringe-swarm--server (directory)
  "Return the Swarm of the workspace at DIRECTORY and your login, as (URL USER).
The Perforce server knows both.  Swarm takes the login without a
password, which is all that an account without one needs."
  (cdr (or (assoc directory syringe-swarm--servers)
           (let ((url (alist-get 'value
                                 (car (syringe-p4--records
                                       directory "property" "-l"
                                       "-n" "P4.Swarm.URL"))))
                 (user (alist-get 'userName
                                  (car (syringe-p4--records directory
                                                            "info")))))
             (unless (and url user)
               (error "Perforce does not say where its Swarm is"))
             (car (push (list directory (string-trim-right url "/+") user)
                        syringe-swarm--servers))))))

(defun syringe-swarm--args (directory method path data)
  "Return the arguments of curl for a request to the Swarm of DIRECTORY.
METHOD is the method of the request, such as \"GET\", and PATH what
comes after the address of Swarm.  DATA is nil, or a string, which is
sent as JSON from the standard input, or a list of fields, each a
string NAME=VALUE.  Curl prints the status of the answer in a line
after it."
  (pcase-let ((`(,url ,user) (syringe-swarm--server directory)))
    (append (list "-sS" "-u" (concat user ":") "-X" method
                  "-H" "Accept: application/json" "-w" "\n%{http_code}")
            (if (stringp data)
                (list "-H" "Content-Type: application/json"
                      "--data-binary" "@-")
              (mapcan (lambda (field) (list "--data-urlencode" field)) data))
            (list (concat url path)))))

(defun syringe-swarm--answer (text)
  "Return the JSON that Swarm answered in TEXT, which curl printed.
Signal an error with the reason if Swarm refused or did not answer."
  (let* ((end (string-match "\n\\([0-9]+\\)\\'" text))
         (status (and end (string-to-number (match-string 1 text))))
         (answer (and end (ignore-errors
                            (syringe--json (substring text 0 end))))))
    ;; When nothing answers, curl says why and prints the status 000.
    (cond ((or (not status) (< status 200))
           (error "Swarm did not answer: %s"
                  (string-trim (substring text 0 end))))
          ((>= status 300)
           (error "Swarm refused: %s"
                  (let-alist answer
                    (string-join
                     (cons (or .error (format "status %d" status))
                           (and (consp .details)
                                (mapcar (lambda (detail)
                                          (format "%s" (cdr detail)))
                                        .details)))
                     "  "))))
          (t answer))))

(defun syringe-swarm--call (directory method path &optional data)
  "Send a request to the Swarm of DIRECTORY and return the JSON of the answer.
See `syringe-swarm--args' for METHOD, PATH and DATA.  Signal an error
with the reason if Swarm refuses."
  (with-temp-buffer
    (when (stringp data)
      (insert data))
    (let ((coding-system-for-write 'utf-8)
          (coding-system-for-read 'utf-8))
      (apply #'call-process-region (point-min) (point-max)
             syringe-curl-program t t nil
             (syringe-swarm--args directory method path data)))
    (syringe-swarm--answer (buffer-string))))

(defun syringe-swarm--later (directory path on-done)
  "Ask the Swarm of DIRECTORY for PATH and return at once.
When the answer is there, call ON-DONE with t and its JSON, or with
nil and the reason: Swarm refused, Perforce does not say where it
is, or curl is not installed."
  (pcase (condition-case err
             (syringe-swarm--args directory "GET" path nil)
           (error (error-message-string err)))
    ((and (pred stringp) reason)
     (funcall on-done nil reason))
    (args
     (syringe--run-later
      syringe-curl-program args directory
      (lambda (status text)
        (pcase (and status
                    (condition-case err
                        (list t (syringe-swarm--answer text))
                      (error (list nil (error-message-string err)))))
          (`(,ok ,answer) (funcall on-done ok answer))
          (_ (funcall on-done nil text))))))))

;;;; Swarm: reading a review

(defun syringe-swarm--digest (file)
  "Return the digest of the contents of FILE as Perforce prints one, or nil.
It is nil if there is no such file."
  (and (file-regular-p file)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file)
         (upcase (md5 (current-buffer) nil nil 'binary)))))

(defun syringe-swarm--find (file thread)
  "Return the number of the line of FILE that is the line of THREAD, or nil.
The line is found as a dot finds its line, see
`syringe--find-code-line', and it must read as it did."
  (with-temp-buffer
    (insert-file-contents file)
    (let* ((lines (syringe--lines))
           (index (syringe--find-code-line (syringe--thread-memory thread)
                                           lines)))
      (and index
           (equal (aref lines index) (syringe-thread-text thread))
           (1+ index)))))

(defun syringe-swarm--held (directory versions paths)
  "Return which version of a review the workspace at DIRECTORY has.
VERSIONS are the changelists that keep the versions of the review,
the first version first, and PATHS the open files of the workspace,
each (DEPOT-FILE . PATH).  The value is (VERSION . DIFFER).  VERSION
is the number of the newest version whose files all are as the open
files are, and DIFFER is nil.  If there is no such version, VERSION
is the one that has the most files in common with the workspace, and
DIFFER is t.  Return nil if the workspace has no file of any version."
  (let* ((digests nil)
         ;; Only the files of the review are read, and each once.
         (digest (lambda (path)
                   (cdr (or (assoc path digests)
                            (car (push (cons path
                                             (syringe-swarm--digest
                                              (expand-file-name path
                                                                directory)))
                                       digests))))))
         (best nil)
         (most 0))
    (cl-loop
     for version downfrom (length versions) to 1
     for files = (cdr (syringe-p4--described directory
                                             (nth (1- version) versions)))
     for same = (seq-count (lambda (file)
                             (let-alist file
                               (and-let* ((open (assoc .depotFile paths)))
                                 ;; A file that is deleted has no digest.
                                 (equal .digest (funcall digest (cdr open))))))
                           files)
     if (and files (= same (length files))) return (cons version nil)
     else do (when (> same most)
               (setq best version
                     most same))
     finally return (and best (cons best t)))))

(defun syringe-swarm--comment (data url)
  "Return the comment that DATA, Swarm's description of one, stands for.
URL is the page of its review."
  (let-alist data
    (syringe--comment-create
     :id (number-to-string .id)
     :author .user
     ;; A comment that was typed into Swarm's page has the line ends
     ;; of the network.
     :body (string-replace "\r" "" .body)
     :time (format-time-string "%FT%TZ" .time t)
     :state (and (member "closed" .flags) 'archived)
     :task (intern .taskState)
     :note (and (equal .context.attribute "description")
                "on the description")
     :url url)))

(defun syringe-swarm--groups (comments)
  "Return COMMENTS, Swarm's descriptions of comments, in groups.
A group is a comment that answers no other, and after it every
comment that answers it or one of its answers, the oldest first.  On
Swarm an answer can have answers of its own; here they are all in one
row.  The groups are in the order of their first comments."
  (let* ((parent (lambda (comment)
                   (and-let* ((id (let-alist comment .context.comment)))
                     ;; Swarm keeps the number as it was sent, and that
                     ;; may be as a string.
                     (seq-find (lambda (other)
                                 (equal (format "%s" id)
                                        (format "%s" (alist-get 'id other))))
                               comments))))
         (first (lambda (comment)
                  (let (above)
                    (while (setq above (funcall parent comment))
                      (setq comment above))
                    (alist-get 'id comment))))
         (age (lambda (comment)
                (let-alist comment (list .time .id)))))
    (sort (mapcar #'cdr (seq-group-by first (sort comments :key age)))
          :key (lambda (group) (funcall age (car group))))))

(defun syringe-swarm--thread (group paths head url)
  "Return the thread that GROUP makes; see `syringe-swarm--groups'.
Its first comment is about a file.  PATHS says where the files of the
depot are in the workspace, each (DEPOT-FILE . PATH).  HEAD is the
newest version of the review, and URL the page of the review."
  (let-alist (car group)
    (let* ((side (if .context.leftLine 'left 'right))
           (number (or .context.leftLine .context.rightLine))
           ;; The line with the lines above it, as a part of a diff.
           (hunk (and .context.content
                      (concat "@@\n" (string-join .context.content "\n"))))
           (lines (and number hunk (syringe--hunk-lines hunk side))))
      (syringe--thread-create
       :id (number-to-string .id)
       :path (or (cdr (assoc .context.file paths)) .context.file)
       :side side
       ;; Swarm keeps this number too as it was sent.
       :line (and lines (string-to-number (format "%s" number)))
       :text (car lines)
       :above (seq-take (cdr lines) syringe--context)
       :hunk hunk
       :commit (format "%s" (or .context.version head))
       :resolved (equal .taskState "verified")
       :comments (mapcar (lambda (comment)
                           (syringe-swarm--comment comment url))
                         group)))))

(defun syringe-swarm--general (group url)
  "Return the comments that GROUP makes; see `syringe-swarm--groups'.
Its first comment is about no file.  Each answer says whom it
answers, for they stand in one row with the other comments."
  (let ((comments (mapcar (lambda (comment)
                            (syringe-swarm--comment comment url))
                          group)))
    (dolist (answer (cdr comments))
      (setf (syringe-comment-note answer)
            (format "answers %s" (syringe-comment-author (car comments)))))
    comments))

(defun syringe-swarm--review (directory review comments)
  "Return the review that REVIEW and COMMENTS, Swarm's descriptions, stand for.
It is a property list as `syringe-github--pull-request' returns one,
for the workspace at DIRECTORY.  :id and :review are its number,
:head is the number of its newest version, and each of :commits is
a version, (NUMBER . WHO) with the number as a string.  The comments
on its description are among :comments, and your pending comments
are in it.  It has these properties too:

  :versions  the changelists that keep its versions, the first
             version first
  :files     the files of the newest version, as the records of
             `syringe-p4--described', each with the field `path' if
             the file is open in the workspace
  :paths     the open files of the workspace, each (DEPOT-FILE . PATH)
  :have      the number of the version that the workspace has, or nil
  :differ    non-nil if the files of the workspace differ from it
  :vote      your vote, as (VALUE VERSION STALE), or nil without one"
  (let-alist review
    (pcase-let*
        ((`(,server ,user) (syringe-swarm--server directory))
         (url (format "%s/reviews/%d/#comments" server .id))
         (versions (mapcar (lambda (version)
                             (let-alist version
                               (or .archiveChange .change)))
                           .versions))
         (head (length versions))
         (paths (mapcar (lambda (file)
                          (let-alist file (cons .depotFile .path)))
                        (syringe-p4--opened directory)))
         (`(,have . ,differ) (syringe-swarm--held directory versions paths))
         (groups (seq-group-by (lambda (group)
                                 (and (let-alist (car group) .context.file)
                                      t))
                               (syringe-swarm--groups comments)))
         (lines (split-string (string-trim .description) "\n"))
         (pull
          (list
           :id .id
           :title (car lines)
           :body (string-trim (string-join (cdr lines) "\n"))
           :url url
           :author .author
           :state (intern (downcase .stateLabel))
           :head head
           :commits (cl-loop for version in .versions
                             for number from 1
                             collect (cons (number-to-string number)
                                           (format "by %s"
                                                   (alist-get 'user version))))
           :viewer user
           :review .id
           :versions versions
           :files (mapcar (lambda (file)
                            (cons (cons 'path
                                        (cdr (assoc (alist-get 'depotFile file)
                                                    paths)))
                                  file))
                          (cdr (syringe-p4--described directory
                                                      (car (last versions)))))
           :paths paths
           :have have
           :differ differ
           :vote (let-alist (alist-get (intern user) .participants)
                   (and .vote.value
                        (/= .vote.value 0)
                        (list .vote.value .vote.version .vote.isStale)))
           :comments (mapcan (lambda (group)
                               (syringe-swarm--general group url))
                             (alist-get nil groups))
           :threads (mapcar (lambda (group)
                              (syringe-swarm--thread group paths head url))
                            (alist-get t groups)))))
      (syringe-swarm--put-pending directory pull)
      ;; A thread is outdated when its line is gone.  A thread of a
      ;; version that the workspace does not have yet is not: its line
      ;; has not come yet.
      (dolist (thread (plist-get pull :threads))
        (setf (syringe-thread-outdated thread)
              (and have
                   (syringe-thread-line thread)
                   (eq (syringe-thread-side thread) 'right)
                   (<= (string-to-number (syringe-thread-commit thread)) have)
                   (let ((file (expand-file-name (syringe-thread-path thread)
                                                 directory)))
                     (not (and (file-regular-p file)
                               (syringe-swarm--find file thread)))))))
      pull)))

(defun syringe-swarm--comments (directory number after before on-done)
  "Load the comments of review NUMBER that Swarm has after the comment AFTER.
AFTER nil is for all of them.  Swarm gives them a page at a time.
BEFORE are the comments of the pages before.  Return at once.  Call
ON-DONE later with t and all the comments, or with nil and the reason
for the failure."
  (syringe-swarm--later
   directory
   (format "/api/v9/comments?topic=reviews/%d&max=%d%s"
           number syringe-swarm--page-size
           (if after (format "&after=%d" after) ""))
   (lambda (ok answer)
     (if (not ok)
         (funcall on-done nil answer)
       (let-alist answer
         (let ((all (append before .comments)))
           (if (< (length .comments) syringe-swarm--page-size)
               (funcall on-done t all)
             (syringe-swarm--comments directory number .lastSeen all
                                      on-done))))))))

;;;; Swarm: your pending comments

(defun syringe-swarm--pending-file (directory)
  "Return the file with your pending comments in the workspace at DIRECTORY."
  (expand-file-name "pending.eld"
                    (expand-file-name "swarm"
                                      (syringe-p4-directory directory))))

(defun syringe-swarm--pending (directory &optional review)
  "Return your pending comments in the workspace at DIRECTORY, the oldest first.
With REVIEW, return only those of that review.  Each is a property
list:

  :id      a name that is made up here; it starts with \"pending\"
  :review  the number of its review
  :body    its text
  :time    when it was written
  :task    `open' if it is to be a task
  :thread  the name of the thread that it answers, or nil if it
           starts a thread

One that starts a thread has also :path, :side and :line, the place
as `syringe-thread' has it, :reads and :above, the line as it reads
and the lines above it, and :version, the version of the review that
it was written on."
  (let ((all (syringe--read-data (syringe-swarm--pending-file directory))))
    (if review
        (seq-filter (lambda (comment) (eql review (plist-get comment :review)))
                    all)
      all)))

(defun syringe-swarm--keep (directory comments)
  "Save COMMENTS as your pending comments in the workspace at DIRECTORY."
  (syringe--write-data (syringe-swarm--pending-file directory) comments))

(defun syringe-swarm--add (directory comment)
  "Add COMMENT to your pending comments in the workspace at DIRECTORY.
COMMENT is a property list that has no :id and no :time yet."
  (syringe-swarm--keep
   directory
   (append (syringe-swarm--pending directory)
           (list (append (list :id (format-time-string "pending %s.%6N")
                               :time (format-time-string "%FT%TZ" nil t))
                         comment)))))

(defun syringe-swarm--update (directory comment change)
  "Put your pending comment with the name COMMENT through the function CHANGE.
CHANGE gets the comment and returns what to keep in its place, or
nil to keep it no longer."
  (syringe-swarm--keep
   directory
   (delq nil (mapcar (lambda (this)
                       (if (equal comment (plist-get this :id))
                           (funcall change this)
                         this))
                     (syringe-swarm--pending directory)))))

(defun syringe-swarm--put-pending (directory pull)
  "Put your pending comments into PULL, a review of the workspace at DIRECTORY.
An answer goes to the end of its thread, and a comment that starts a
thread becomes a thread with the name of the comment.  An answer
whose thread Swarm has no more stands with the comments on the review."
  (dolist (pending (syringe-swarm--pending directory (plist-get pull :id)))
    (let* ((id (plist-get pending :id))
           (comment (syringe--comment-create
                     :id id
                     :author (plist-get pull :viewer)
                     :body (plist-get pending :body)
                     :time (plist-get pending :time)
                     :state 'pending
                     :task (or (plist-get pending :task) 'comment)
                     :url (plist-get pull :url)))
           (left (eq (plist-get pending :side) 'left)))
      (if-let* ((answers (plist-get pending :thread)))
          (if-let* ((thread (seq-find (lambda (thread)
                                        (equal answers
                                               (syringe-thread-id thread)))
                                      (plist-get pull :threads))))
              (setf (syringe-thread-comments thread)
                    (append (syringe-thread-comments thread) (list comment)))
            (setf (syringe-comment-note comment)
                  "answers a thread that is gone")
            (plist-put pull :comments
                       (append (plist-get pull :comments) (list comment))))
        (plist-put
         pull :threads
         (append
          (plist-get pull :threads)
          (list (syringe--thread-create
                 :id id
                 :path (plist-get pending :path)
                 :side (plist-get pending :side)
                 :line (plist-get pending :line)
                 :text (plist-get pending :reads)
                 :above (plist-get pending :above)
                 :hunk (and (plist-get pending :line)
                            (string-join
                             (append '("@@")
                                     (mapcar (lambda (line) (concat " " line))
                                             (reverse
                                              (plist-get pending :above)))
                                     (list (concat (if left "-" " ")
                                                   (plist-get pending :reads))))
                             "\n"))
                 :commit (number-to-string (plist-get pending :version))
                 :comments (list comment)))))))))

(defun syringe-swarm--side (directory file side)
  "Return the file that has SIDE of FILE in the workspace at DIRECTORY, or nil.
FILE is one of the :files of a review; see `syringe-swarm--review'.
For the side `left' that is a copy of the revision that the newest
version of the review changes, and else the file of the workspace."
  (let-alist file
    (if (eq side 'left)
        (syringe-p4--copy directory (format "%s#%s" .depotFile .rev))
      (and .path (expand-file-name .path directory)))))

(defun syringe-swarm--place (directory pull thread)
  "Return the number that the line of THREAD has in the newest version of PULL.
PULL is a review of the workspace at DIRECTORY.  Swarm counts the
lines of a file as the newest version of the review has it, and a
removed line as the revision before it has it.  Signal an error that
says why if the line cannot take a comment: its file is not in the
review, the file of the workspace is not as the newest version has
it, or the line is not there."
  (let* ((path (syringe-thread-path thread))
         (side (syringe-thread-side thread))
         (file (or (seq-find (lambda (file) (equal path (alist-get 'path file)))
                             (plist-get pull :files))
                   (user-error "Swarm takes a comment only in a file of the \
review, and %s is none"
                               path)))
         (copy (syringe-swarm--side directory file side)))
    (unless (or (eq side 'left)
                (equal (alist-get 'digest file) (syringe-swarm--digest copy)))
      (user-error "%s is not as version %d of the review has it, and a \
comment goes on that version: unshelve it, or take your own changes out of \
the file"
                  path (plist-get pull :head)))
    (or (and copy (syringe-swarm--find copy thread))
        (user-error "The newest version of the review does not have this \
line"))))

;;;; Swarm: what a review needs of it

(defun syringe-swarm-name (number)
  "Return what Swarm calls a review, with its NUMBER if that is non-nil."
  (if number (format "review %d" number) "review"))

(defun syringe-swarm-words ()
  "Return the words of Swarm, as `syringe-github-words' returns those of GitHub.
A pending comment is marked as one that only this computer has."
  '(:site "Swarm" :step "version" :news "new version"
          :told "The review on Swarm has a new version.  Once I have \
unshelved it, the files are as that version has them."
          :pending "pending (local)" :pending-face syringe-thread-local))

(defun syringe-swarm-chosen ()
  "Return what the open review shows of Swarm, as `syringe-github-chosen' does.
A review of a review on Swarm shows that one, and a review of a
changelist shows nothing."
  (pcase (plist-get syringe--about :kind)
    (`(review . ,number) (list :number number))
    (_ (list :off t))))

(defun syringe-swarm-load (directory number on-done)
  "Load review NUMBER from the Swarm of the workspace at DIRECTORY, all of it.
Return at once.  Call ON-DONE later with t and the review, see
`syringe-swarm--review', or with nil and the reason for the failure."
  (syringe-swarm--later
   directory (format "/api/v9/reviews/%d" number)
   (lambda (ok answer)
     (if (not ok)
         (funcall on-done nil answer)
       (syringe-swarm--comments
        directory number nil nil
        (lambda (ok comments)
          (funcall on-done ok
                   (if ok
                       (syringe-swarm--review directory
                                              (alist-get 'review answer)
                                              comments)
                     comments))))))))

(defun syringe-swarm-line (thread)
  "Return where the comment of THREAD, a draft, goes on Swarm.
The value is (LINE SIDE nil), as `syringe-github-line' returns it.  A
comment goes on the newest version of the review only; see
`syringe-swarm--place'.  A removed line of a diff that is taken
against an earlier version is in that version alone, so it takes no
comment."
  (when-let* ((against (plist-get syringe--about :against))
              ((eq (syringe-thread-side thread) 'left)))
    (user-error "Only version %d of the review has this line, and a comment \
goes on the newest version"
                (car against)))
  (list (syringe-swarm--place syringe--root syringe--pull-request thread)
        (syringe-thread-side thread)
        nil))

(defun syringe-swarm-shows (_path _line _side)
  "Return `line': Swarm takes a comment on every line of a file of a review.
`syringe-swarm-line' has refused the other files by then."
  'line)

(defun syringe-swarm-add-thread (directory review path line side text)
  "Keep the comment TEXT as a pending one that starts a thread in REVIEW.
The thread is about LINE of PATH on SIDE of the diff, as
`syringe-swarm-line' counts it, or about the whole file if LINE is
nil.  DIRECTORY is the root of the workspace."
  (let* ((pull syringe--pull-request)
         (lines (and line
                     (with-temp-buffer
                       (insert-file-contents
                        (syringe-swarm--side
                         directory
                         (seq-find (lambda (file)
                                     (equal path (alist-get 'path file)))
                                   (plist-get pull :files))
                         side))
                       (syringe--lines)))))
    (syringe-swarm--add
     directory
     (list :review review :body text :path path :side side :line line
           :reads (and line (aref lines (1- line)))
           :above (and line
                       (cl-loop for index from (- line 2)
                                downto (max 0 (- line 1 syringe--context))
                                collect (aref lines index)))
           :version (plist-get pull :head)))))

(defun syringe-swarm-reply (directory review thread text)
  "Keep the comment TEXT as a pending answer in THREAD of REVIEW.
DIRECTORY is the root of the workspace."
  (syringe-swarm--add directory (list :review review :thread thread
                                      :body text)))

(defun syringe-swarm-edit (directory comment text)
  "Give COMMENT, a pending comment in the workspace at DIRECTORY, the text TEXT."
  (syringe-swarm--update directory comment
                         (lambda (this) (plist-put this :body text))))

(defun syringe-swarm-delete (directory comment)
  "Delete COMMENT, a pending comment in the workspace at DIRECTORY.
With a comment that starts a thread, delete the pending answers to it."
  (syringe-swarm--keep
   directory
   (seq-remove (lambda (this)
                 (member comment (list (plist-get this :id)
                                       (plist-get this :thread))))
               (syringe-swarm--pending directory))))

(defun syringe-swarm-task (directory comment state)
  "Give COMMENT the task state STATE, from the workspace at DIRECTORY.
STATE is `comment', for no task, `open', `addressed' or `verified'.
This takes effect on Swarm at once.  A pending comment, which Swarm
does not have, can only be made an open task or none."
  (if (not (string-prefix-p "pending" comment))
      (syringe-swarm--call directory "PATCH"
                           (format "/api/v9/comments/%s" comment)
                           (list (format "taskState=%s" state)))
    (unless (memq state '(comment open))
      (user-error "This comment is not submitted yet, so nobody can have \
addressed it"))
    (syringe-swarm--update directory comment
                           (lambda (this) (plist-put this :task state)))))

(defun syringe-swarm--newest ()
  "Signal an error if the workspace does not have the newest version.
That is the newest version of the review on Swarm that is loaded.
Nothing is submitted on another version."
  (let ((head (plist-get syringe--pull-request :head)))
    (unless (eql head (plist-get syringe--pull-request :have))
      (user-error "The review is at version %d, and your files are not: \
unshelve that version, take the diff again, and then submit"
                  head))))

(defun syringe-swarm-verdicts ()
  "Return the verdicts that a review on Swarm can be submitted with.
A verdict is a vote.  The state of a review is for its author to change.
Signal an error if nothing can be submitted now; see
`syringe-swarm--newest'."
  (syringe-swarm--newest)
  '(vote-up vote-down no-vote))

(defun syringe-swarm--context (pull thread line version answers)
  "Return where a comment in THREAD of the review PULL is, as Swarm wants it.
The value is a property list for JSON.  LINE is the number of the
line, or nil for a comment on the whole file, VERSION the version of
the review, and ANSWERS the number of the comment that this one
answers, or nil."
  (let ((path (syringe-thread-path thread)))
    (append (list :file (or (car (rassoc path (plist-get pull :paths))) path)
                  :version version)
            (and line
                 (list (if (eq (syringe-thread-side thread) 'left)
                           :leftLine
                         :rightLine)
                       line))
            (and answers (list :comment answers)))))

(defun syringe-swarm-submit (directory _pull review verdict summary)
  "Send your pending comments of REVIEW to Swarm, then your vote and SUMMARY.
DIRECTORY is the root of the workspace.  VERDICT is one of
`syringe-swarm-verdicts'.  SUMMARY becomes a comment on the review,
unless it is empty.  Refuse if the workspace does not have the newest
version of the review.

A comment that starts a thread goes on its line as the newest version
has it; see `syringe-swarm--place'.  If the line is gone, the comment
stays pending, and so do the answers to it.  An answer is sent as an
answer to the first comment of its thread, never to another answer.
A comment is pending until Swarm has said that it has it, so what a
failure leaves unsent is sent by the next submit.

Swarm answers a vote that it drops as one that it takes, so the
review is read again to see whether it has the vote.  What stayed
pending, and a vote that Swarm did not take, is said in
`syringe--said'."
  (let* ((pull syringe--pull-request)
         (head (plist-get pull :head))
         (user (nth 1 (syringe-swarm--server directory)))
         (post (lambda (text context task)
                 (let-alist (syringe-swarm--call
                             directory "POST" "/api/v9/comments/"
                             (json-serialize
                              (append (list :topic (format "reviews/%d" review)
                                            :body text)
                                      (and task (list :taskState "open"))
                                      (and context (list :context context)))))
                   (or .comment.id
                       (error "Swarm did not say that it has the comment")))))
         (thread (lambda (id)
                   (seq-find (lambda (thread)
                               (equal id (syringe-thread-id thread)))
                             (plist-get pull :threads))))
         ;; Where each thread is that was sent, as (NAME . CONTEXT).
         (sent nil)
         (kept 0)
         (unvoted nil))
    ;; A version may have come while the summary was typed.
    (syringe-swarm--newest)
    (dolist (pending (syringe-swarm--pending directory review))
      (let* ((id (plist-get pending :id))
             (answers (plist-get pending :thread))
             (context
              (cond ((assoc answers sent)
                     (cdr (assoc answers sent)))
                    (answers
                     (and-let* ((thread (funcall thread answers))
                                ((not (string-prefix-p "pending" answers))))
                       (syringe-swarm--context
                        pull thread (syringe-thread-line thread)
                        (string-to-number (syringe-thread-commit thread))
                        (string-to-number answers))))
                    (t
                     (and-let* ((thread (funcall thread id)))
                       (condition-case nil
                           (syringe-swarm--context
                            pull thread
                            (and (syringe-thread-line thread)
                                 (syringe-swarm--place directory pull thread))
                            head nil)
                         (user-error nil)))))))
        (if (not context)
            (setq kept (1+ kept))
          (let ((number (funcall post (plist-get pending :body) context
                                 (eq (plist-get pending :task) 'open))))
            (syringe-swarm--update directory id #'ignore)
            (unless answers
              (push (cons id (append context (list :comment number))) sent)
              ;; Should a later comment fail, the answers to this one
              ;; know their thread at the next submit.
              (syringe-swarm--keep
               directory
               (mapcar (lambda (this)
                         (if (equal id (plist-get this :thread))
                             (plist-put this :thread (number-to-string number))
                           this))
                       (syringe-swarm--pending directory))))))))
    (when-let* ((value (pcase verdict ('vote-up 1) ('vote-down -1))))
      (condition-case nil
          (progn
            ;; The vote is not a part of what Swarm documents; its own
            ;; page sends this.
            (syringe-swarm--call directory "POST"
                                 (format "/reviews/%d/vote/%s"
                                         review (if (> value 0) "up" "down"))
                                 (list (concat "user=" user)
                                       (format "version=%d" head)))
            (let-alist (syringe-swarm--call directory "GET"
                                            (format "/api/v9/reviews/%d"
                                                    review))
              (let-alist (alist-get (intern user) .review.participants)
                (setq unvoted (not (eql value .vote.value))))))
        (error (setq unvoted t))))
    (unless (string-empty-p summary)
      (funcall post summary nil nil))
    (setq syringe--said
          (and (or unvoted (> kept 0))
               (string-join
                (delq nil
                      (list
                       (and (> kept 0)
                            (format "%d of your comments stayed pending: the \
newest version does not have their lines"
                                    kept))
                       (and unvoted
                            "Swarm did not take your vote: vote on its page")))
                ".  ")))))

(defun syringe-swarm-description (number)
  "Return sentences that tell the robot of review NUMBER of the open review.
Return an empty string if Perforce does not say where Swarm is."
  (pcase (ignore-errors (syringe-swarm--server syringe--root))
    (`(,url ,user)
     (format "  The change is review %d on Swarm, %s/reviews/%d.  The \
commands \"curl -s -u %s: %s/api/v9/reviews/%d\" and \"curl -s -u %s: \
'%s/api/v9/comments?topic=reviews/%d&max=500'\" print the review and what \
people wrote there, as JSON.  My comments that are not submitted yet are \
not on Swarm; only I have them."
             number url number user url number user url number))
    (_ "")))

(defun syringe-swarm-rule ()
  "Return the rule of the robot about Perforce and Swarm.
Nothing but this rule keeps the robot from writing there."
  "Never change anything in Perforce or on Swarm.  You may read the
  workspace and the depot with the p4 program, and the review with
  curl.  Run no p4 command that changes a file, the workspace or the
  server: no edit, add, delete, revert, sync, unshelve, shelve,
  resolve, submit, change or client.  With curl, send GET requests
  only: do not post, edit or archive a comment, do not change a task,
  do not vote, and do not change the state of a review.")

(provide 'syringe-swarm)
;;; syringe-swarm.el ends here
