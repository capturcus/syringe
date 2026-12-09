;;; syringe-gh.el --- GitHub, through the gh program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part reaches GitHub.

;;; Code:

(require 'syringe-core)

;;;; GitHub: the gh program

;; The rest of syringe reaches GitHub through the functions of this
;; file only, by way of `syringe--forge', which lists them.  They
;; reach GitHub through the GitHub CLI.  The ones that change
;; something on GitHub return when it is done, and signal an error
;; with what GitHub said if it refused.  There is one that only GitHub
;; needs:
;;
;;   (syringe-github-start-review DIRECTORY PULL)
;;
;; DIRECTORY is in the repository; gh works out from it which
;; repository on GitHub is meant.

(defcustom syringe-gh-program "gh"
  "The GitHub CLI program."
  :type 'string
  :group 'syringe)

(defvar syringe-github--page-size 100
  "How many items of a list GitHub is asked for at a time.")

(defconst syringe-github--lists
  '((commits . "commit{oid messageHeadline}")
    (comments . "id author{login} body createdAt url")
    (reviews . "id author{login} body state submittedAt url"))
  "The lists of a pull request, and what is asked of each of their items.
The review threads are a list too; see `syringe-github--query'.")

(defconst syringe-github--thread-comment
  "id author{login} body createdAt state url diffHunk originalCommit{oid}"
  "What is asked of each comment of a review thread.")

(defun syringe-github--list (field items &optional paged)
  "Return the part of a question that asks for the list FIELD.
ITEMS says what is asked of each item.  GitHub gives a list a page at
a time, and says whether more follows.  With PAGED non-nil, the page
after the one that the variable endCursor names is asked for."
  (format "%s(first:%d%s){pageInfo{hasNextPage endCursor} nodes{%s}}"
          field syringe-github--page-size
          (if paged ",after:$endCursor" "")
          items))

(defun syringe-github--query ()
  "Return the question that loads a pull request, a page of threads at a time.
The threads come first in it: gh goes on to the next page of the
first list that an answer has.  The other lists come with their first
page; see `syringe-github--complete' for the rest."
  (format "query($owner:String!,$name:String!,$number:Int!,$endCursor:String){\
viewer{login} repository(owner:$owner,name:$name){pullRequest(number:$number){\
%s id title body state url headRefOid baseRefOid author{login} %s}}}"
          (syringe-github--list
           "reviewThreads"
           (concat "id isResolved isOutdated path originalLine \
originalStartLine diffSide subjectType resolvedBy{login} "
                   (syringe-github--list "comments"
                                         syringe-github--thread-comment))
           t)
          (mapconcat (pcase-lambda (`(,field . ,items))
                       (syringe-github--list (symbol-name field) items))
                     syringe-github--lists " ")))

(defun syringe-github--rest (directory type id field items cursor on-done)
  "Load what the list FIELD of the thing ID, a TYPE, has after CURSOR.
ITEMS says what is asked of each item.  Return at once.  Call ON-DONE
later with t and the items, or with nil and the reason for the
failure."
  (syringe-github--later
   directory
   (lambda (ok pages)
     (funcall on-done ok
              (if ok
                  (mapcan (lambda (page)
                            (let-alist page
                              (copy-sequence
                               (alist-get 'nodes (cdar .data.node)))))
                          pages)
                pages)))
   "api" "graphql" "--paginate" "--slurp"
   "-f" (concat "id=" id) "-f" (concat "endCursor=" cursor)
   "-f" (format "query=query($id:ID!,$endCursor:String){node(id:$id){\
... on %s{%s}}}"
                type (syringe-github--list field items t))))

(defun syringe-github--complete (directory pages on-done)
  "Load the rest of every list in PAGES of which GitHub gave only a page.
PAGES are the answers to `syringe-github--query'.  The rest of a list
is put after what PAGES have of it.  Return at once.  Call ON-DONE
later with t once every list is whole, or with nil and the reason as
soon as one of them cannot be loaded."
  (let* ((pull (let-alist (car pages) .data.repository.pullRequest))
         (cut (seq-filter
               (lambda (list) (let-alist (car list) .pageInfo.hasNextPage))
               (append
                (mapcar (pcase-lambda (`(,field . ,items))
                          (list (alist-get field pull) "PullRequest"
                                (alist-get 'id pull) (symbol-name field)
                                items))
                        syringe-github--lists)
                (mapcan
                 (lambda (page)
                   (let-alist page
                     (mapcar
                      (lambda (thread)
                        (list (alist-get 'comments thread)
                              "PullRequestReviewThread" (alist-get 'id thread)
                              "comments" syringe-github--thread-comment))
                      .data.repository.pullRequest.reviewThreads.nodes)))
                 pages))))
         (waiting (length cut))
         (failed nil))
    (if (null cut)
        (funcall on-done t nil)
      (pcase-dolist (`(,list ,type ,id ,field ,items) cut)
        (syringe-github--rest
         directory type id field items (let-alist list .pageInfo.endCursor)
         (lambda (ok rest)
           (cond (failed)
                 ((not ok)
                  (setq failed t)
                  (funcall on-done nil rest))
                 (t
                  (nconc (assq 'nodes list) rest)
                  (when (zerop (setq waiting (1- waiting)))
                    (funcall on-done t nil))))))))))

(defun syringe-github--why (output)
  "Return the reason for a failure of gh, which printed OUTPUT."
  (string-trim (if (string-match "^gh: \\(.*\\)" output)
                   (match-string 1 output)
                 output)))

(defun syringe-github--call (directory &rest args)
  "Run gh with ARGS in DIRECTORY and return the JSON that it prints.
Signal an error with the reason if gh fails."
  (with-temp-buffer
    (setq default-directory (file-name-as-directory directory))
    (if (eq 0 (apply #'call-process syringe-gh-program nil t nil args))
        (syringe--json (buffer-string))
      (error "GitHub refused: %s" (syringe-github--why (buffer-string))))))

(defun syringe-github--later (directory on-done &rest args)
  "Run gh with ARGS in DIRECTORY and return at once.
When gh has ended, call ON-DONE with t and the JSON that it printed,
or with nil and the reason if it failed or is not installed."
  (syringe--run-later
   syringe-gh-program args directory
   (lambda (status text)
     (cond ((eq status 0) (funcall on-done t (syringe--json text)))
           (status (funcall on-done nil (syringe-github--why text)))
           (t (funcall on-done nil text))))))

(defun syringe-github--change (directory change &rest variables)
  "Ask GitHub from DIRECTORY for CHANGE and return what it answers.
CHANGE is the text of a GraphQL mutation without its variables, and
the answer is the data of the mutation.  VARIABLES are its variables,
a property list of names such as :path, with their GraphQL types, and
values.  A variable whose value is nil is declared and given no
value: GitHub then reads CHANGE as if the field that the variable
stands in were not there."
  (let ((variables (cl-loop for (name type value) on variables by #'cdddr
                            collect (list (substring (symbol-name name) 1)
                                          type value))))
    (cdar (alist-get
           'data
           (apply #'syringe-github--call directory "api" "graphql"
                  "-f" (format "query=mutation(%s){%s}"
                               (mapconcat (pcase-lambda (`(,name ,type ,_))
                                            (format "$%s:%s" name type))
                                          variables ",")
                               change)
                  (cl-loop for (name _type value) in variables
                           ;; -F would read a text that starts with @
                           ;; from a file.
                           when value
                           append (list (if (integerp value) "-F" "-f")
                                        (format "%s=%s" name value))))))))

(defun syringe-github--made (answer what why)
  "Return ANSWER, what GitHub answered to a change, if the change was made.
GitHub does not call every change that it does not make a failure.
It may answer as if all were well, with nothing where the thing that
it was to make or to change would be.  WHAT is the name of that thing
in ANSWER.  If it is empty, signal an error that says WHY."
  (if (alist-get what answer)
      answer
    (error "GitHub refused: %s" why)))

(defun syringe-github--comment (data)
  "Return the comment that DATA, GitHub's description of one, stands for."
  (let-alist data
    (syringe--comment-create
     :id .id
     :author (or .author.login "ghost")
     :body .body
     :time (or .createdAt .submittedAt)
     :state (and .state (intern (downcase (string-replace "_" "-" .state))))
     :url .url)))

(defun syringe-github--thread (data)
  "Return the thread that DATA, GitHub's description of one, stands for."
  (let-alist data
    (let* ((first (car .comments.nodes))
           (side (if (equal .diffSide "LEFT") 'left 'right))
           (hunk (alist-get 'diffHunk first))
           (lines (and (equal .subjectType "LINE")
                       (syringe--hunk-lines hunk side))))
      (syringe--thread-create
       :id .id
       :path .path
       :side side
       :line (and lines .originalLine)
       :start (and lines .originalStartLine)
       :text (car lines)
       :above (seq-take (cdr lines) syringe--context)
       :hunk hunk
       :commit (alist-get 'oid (alist-get 'originalCommit first))
       :resolved (and .isResolved (or .resolvedBy.login "someone"))
       :outdated .isOutdated
       :comments (mapcar #'syringe-github--comment .comments.nodes)))))

(defun syringe-github--pull-request (pages)
  "Return the pull request that PAGES describe, as a property list.
PAGES are the answers to `syringe-github--query', one for every page
of threads.  The properties:

  :id        GitHub's name for the pull request
  :title, :body, :url, :author
  :state     `open', `closed' or `merged'
  :head      its newest commit
  :base      the newest commit of the branch that it is to go into
  :commits   its commits, the oldest first, each (COMMIT . SUBJECT)
  :viewer    your login
  :review    the name of your pending review, or nil
  :comments  the general comments and the summaries of the submitted
             reviews, the oldest first
  :threads   the review threads"
  (let-alist (car pages)
    (let* ((reviews (mapcar #'syringe-github--comment
                            .data.repository.pullRequest.reviews.nodes))
           (pending (seq-find (lambda (review)
                                (eq (syringe-comment-state review) 'pending))
                              reviews)))
      (list :id .data.repository.pullRequest.id
            :title .data.repository.pullRequest.title
            :body .data.repository.pullRequest.body
            :url .data.repository.pullRequest.url
            :author .data.repository.pullRequest.author.login
            :state (intern (downcase .data.repository.pullRequest.state))
            :head .data.repository.pullRequest.headRefOid
            :base .data.repository.pullRequest.baseRefOid
            :commits (mapcar (lambda (node)
                               (let-alist node
                                 (cons .commit.oid .commit.messageHeadline)))
                             .data.repository.pullRequest.commits.nodes)
            :viewer .data.viewer.login
            :review (and pending (syringe-comment-id pending))
            :comments
            (sort (append
                   (mapcar #'syringe-github--comment
                           .data.repository.pullRequest.comments.nodes)
                   ;; Every comment that is posted alone makes a review
                   ;; that says nothing.
                   (seq-remove (lambda (review)
                                 (or (eq review pending)
                                     (and (eq (syringe-comment-state review)
                                              'commented)
                                          (string-empty-p
                                           (syringe-comment-body review)))))
                               reviews))
                  :key #'syringe-comment-time)
            :threads
            (mapcan (lambda (page)
                      (let-alist page
                        (mapcar
                         #'syringe-github--thread
                         .data.repository.pullRequest.reviewThreads.nodes)))
                    pages)))))

(defun syringe-github-name (number)
  "Return what GitHub calls a pull request, with its NUMBER if that is non-nil."
  (if number (format "pull request #%d" number) "pull request"))

(defun syringe-github-words ()
  "Return the words that differ between GitHub and Swarm, as a property list.
:site is the name of the site.  :step is what a pull request is made
of, and :news says that it has more of them; :told is what the robot
hears of that, or nil.  :pending marks a comment that is not
submitted yet, in the face :pending-face."
  '(:site "GitHub" :step "commit" :news "new commits"
          :pending "pending" :pending-face syringe-thread-pending))

(defun syringe-github-chosen ()
  "Return what the reviews of this repository show of GitHub.
That is (:number NUMBER) for the pull request that was shown last,
\(:off t) if you turned GitHub off, and nil if nothing is known yet."
  (syringe--read-data (syringe--github-file "chosen.eld")))

(defun syringe-github-find (directory commit on-done)
  "Look for the pull requests that have COMMIT, from DIRECTORY.
Return at once.  Call ON-DONE later with a list of (NUMBER . TITLE).
The list is empty also when GitHub could not be asked."
  (syringe-github--later
   directory
   (lambda (ok found)
     (funcall on-done
              (and ok
                   (mapcar (lambda (pull)
                             (let-alist pull (cons .number .title)))
                           found))))
   "api" (format "repos/{owner}/{repo}/commits/%s/pulls" commit)))

(defun syringe-github-load (directory number on-done)
  "Load pull request NUMBER of the repository of DIRECTORY, all of it.
Return at once.  Call ON-DONE later with t and the pull request, see
`syringe-github--pull-request', or with nil and the reason for the
failure."
  (syringe-github--later
   directory
   (lambda (ok pages)
     (if (not ok)
         (funcall on-done nil pages)
       (syringe-github--complete
        directory pages
        (lambda (ok why)
          (funcall on-done ok (if ok
                                  (syringe-github--pull-request pages)
                                why))))))
   "api" "graphql" "--paginate" "--slurp"
   "-F" "owner={owner}" "-F" "name={repo}" "-F" (format "number=%d" number)
   "-f" (concat "query=" (syringe-github--query))))

(defun syringe-github-start-review (directory pull)
  "Start a pending review of the pull request PULL; return its name.
PULL is GitHub's name for the pull request."
  (let-alist (syringe-github--made
              (syringe-github--change
               directory
               "addPullRequestReview(input:{pullRequestId:$pull}){\
pullRequestReview{id}}"
               :pull "ID!" pull)
              'pullRequestReview "it started no review")
    .pullRequestReview.id))

(defun syringe-github-add-thread (directory review path line side text)
  "Start a thread with the comment TEXT in the pending review REVIEW.
The thread is about LINE of PATH on SIDE of the diff, `left' or
`right', or about the whole file if LINE is nil.  Signal an error if
GitHub starts no thread."
  (syringe-github--made
   (syringe-github--change
    directory
    "addPullRequestReviewThread(input:{pullRequestReviewId:$review,\
path:$path,line:$line,side:$side,subjectType:$type,body:$text}){thread{id}}"
    :review "ID!" review
    :path "String!" path
    :line "Int" line
    :side "DiffSide" (and line (upcase (symbol-name side)))
    :type "PullRequestReviewThreadSubjectType" (if line "LINE" "FILE")
    :text "String!" text)
   ;; This is what GitHub answers for a line of a changed file that is
   ;; too far from a change, and for a file that is not changed.
   'thread
   (if line
       "it takes a comment only on a line that the changes of the pull \
request show"
     "the pull request does not change this file")))

(defun syringe-github-reply (directory review thread text)
  "Add the comment TEXT to THREAD, as a part of the pending review REVIEW.
Signal an error if GitHub adds no comment."
  (syringe-github--made
   (syringe-github--change
    directory
    "addPullRequestReviewThreadReply(input:{pullRequestReviewId:$review,\
pullRequestReviewThreadId:$thread,body:$text}){comment{id}}"
    :review "ID!" review
    :thread "ID!" thread
    :text "String!" text)
   'comment "it added no reply to the thread"))

(defun syringe-github-edit (directory comment text)
  "Give COMMENT, a comment of a review thread, the new text TEXT.
Signal an error if GitHub does not change the comment."
  (syringe-github--made
   (syringe-github--change
    directory
    "updatePullRequestReviewComment(input:{pullRequestReviewCommentId:$comment,\
body:$text}){pullRequestReviewComment{id}}"
    :comment "ID!" comment
    :text "String!" text)
   'pullRequestReviewComment "it did not change the comment"))

(defun syringe-github-delete (directory comment)
  "Delete COMMENT, a comment of a review thread."
  (syringe-github--change
   directory
   "deletePullRequestReviewComment(input:{id:$comment}){clientMutationId}"
   :comment "ID!" comment))

(defun syringe-github-resolve (directory thread resolve)
  "Resolve THREAD, or reopen it if RESOLVE is nil."
  (syringe-github--change
   directory
   (format "%s(input:{threadId:$thread}){thread{id}}"
           (if resolve "resolveReviewThread" "unresolveReviewThread"))
   :thread "ID!" thread))

(defun syringe-github-verdicts ()
  "Return the verdicts that a review on GitHub can be submitted with."
  '(comment approve request-changes))

(defun syringe-github-submit (directory pull review verdict summary)
  "Submit the pending review REVIEW of the pull request PULL.
VERDICT is one of `syringe-github-verdicts', and SUMMARY the text
that goes with it, which may be empty.  With REVIEW nil there are no
pending comments, and a review is made that has only the verdict and
the summary."
  (let ((event (upcase (string-replace "-" "_" (symbol-name verdict))))
        (summary (and (not (string-empty-p summary)) summary)))
    (syringe-github--made
     (if review
         (syringe-github--change
          directory
          "submitPullRequestReview(input:{pullRequestReviewId:$review,\
event:$event,body:$summary}){pullRequestReview{id}}"
          :review "ID!" review
          :event "PullRequestReviewEvent!" event
          :summary "String" summary)
       (syringe-github--change
        directory
        "addPullRequestReview(input:{pullRequestId:$pull,event:$event,\
body:$summary}){pullRequestReview{id}}"
        :pull "ID!" pull
        :event "PullRequestReviewEvent!" event
        :summary "String" summary))
     'pullRequestReview "it submitted no review")))

(defun syringe-github-description (number)
  "Return sentences that tell the robot of pull request NUMBER."
  (format "  The change is part of pull request #%d on GitHub.  The \
commands \"gh pr view %d --comments\" and \"gh api \
repos/{owner}/{repo}/pulls/%d/comments\" print what people wrote there.  My \
comments that are not submitted yet are in my pending review, which only I \
see; \"gh api repos/{owner}/{repo}/pulls/%d/reviews\" lists the reviews."
          number number number number))

(defun syringe-github-rule ()
  "Return the rule of the robot about GitHub."
  "Never change anything on GitHub.  You may read the pull request and
  its comments with the gh program.  Do not post, edit, resolve or
  delete a comment, and do not approve or merge.")

(provide 'syringe-gh)
;;; syringe-gh.el ends here
