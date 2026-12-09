;;; syringe-swarm.el --- Swarm, through the curl program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part reaches Swarm, where a change in a Perforce workspace is
;; reviewed; see `syringe--forge'.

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
on its description are among :comments.  It has these properties
too:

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

;;;; Swarm: what a review needs of it

(defun syringe-swarm-name (number)
  "Return what Swarm calls a review, with its NUMBER if that is non-nil."
  (if number (format "review %d" number) "review"))

(defun syringe-swarm-words ()
  "Return the words of Swarm, as `syringe-github-words' returns those of GitHub."
  '(:site "Swarm" :step "version" :news "new version"))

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

(defun syringe-swarm-description (number)
  "Return sentences that tell the robot of review NUMBER of the open review.
Return an empty string if Perforce does not say where Swarm is."
  (pcase (ignore-errors (syringe-swarm--server syringe--root))
    (`(,url ,user)
     (format "  The change is review %d on Swarm, %s/reviews/%d.  The \
commands \"curl -s -u %s: %s/api/v9/reviews/%d\" and \"curl -s -u %s: \
'%s/api/v9/comments?topic=reviews/%d&max=500'\" print the review and what \
people wrote there, as JSON."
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
