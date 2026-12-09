;;; syringe-p4.el --- Perforce, through the p4 program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has what a review needs of a Perforce workspace; see
;; `syringe--vc'.  It only reads: you unshelve a review and sync the
;; workspace yourself.

;;; Code:

(require 'syringe-core)
(require 'syringe-git)

(defcustom syringe-p4-program "p4"
  "The Perforce command-line program."
  :type 'string
  :group 'syringe)

(defcustom syringe-p4-reviews "~/syringe-reviews"
  "The directory that the reviews of Perforce workspaces are saved in.
A workspace has no place of its own for them, as a git repository
has in its directory .git."
  :type 'directory
  :group 'syringe)

;;;; Perforce: the p4 program

(defun syringe-p4--run (root &rest args)
  "Run p4 with ARGS in ROOT.
Return what it prints, without its complaints, or nil if it failed."
  (with-temp-buffer
    (setq default-directory (file-name-as-directory root))
    (and (eq 0 (apply #'call-process syringe-p4-program nil '(t nil) nil args))
         (buffer-string))))

(defun syringe-p4--records (root &rest args)
  "Run p4 with ARGS in ROOT and return the records that it prints.
A record is an alist of (FIELD . VALUE), with FIELD a symbol and
VALUE a string.  The first record has what p4 prints before the
first file, and each of the others is about one file: it starts with
the field `depotFile'.  The number that p4 puts after the fields of
the files of a changelist, as in depotFile0, is left out.  Where p4
fails there is only the first record, and it is empty."
  (let ((records (list nil)))
    (dolist (line (split-string (or (apply #'syringe-p4--run root "-ztag" args)
                                    "")
                                "\n"))
      (if (string-match "\\`\\.\\.\\. \\([a-zA-Z]+\\)[0-9]*\\(?: \\(.*\\)\\)?\\'"
                        line)
          (let ((field (intern (match-string 1 line))))
            (when (eq field 'depotFile)
              (push nil records))
            (push (cons field (or (match-string 2 line) "")) (car records)))
        ;; One more line of a value of several lines, a description.
        (when-let* ((last (caar records)))
          (setcdr last (concat (cdr last) "\n" line)))))
    ;; The empty line that ends a record is no line of a value.
    (dolist (record records)
      (dolist (field record)
        (setcdr field (string-trim-right (cdr field) "\n+"))))
    (nreverse records)))

(defun syringe-p4--opened (root)
  "Return the files that are open in the workspace at ROOT, as records.
See `syringe-p4--records'.  Each has one more field, `path': the name
of the file relative to ROOT."
  (mapcar (lambda (file)
            (cons (cons 'path
                        (replace-regexp-in-string
                         "\\`//[^/]+/" "" (alist-get 'clientFile file)))
                  file))
          (cdr (syringe-p4--records root "opened"))))

(defun syringe-p4--described (root change)
  "Return what the workspace at ROOT can know of the changelist CHANGE.
The value is the records of `syringe-p4--records': the first has the
field `desc', its description, and the others are its shelved files,
each with the action that it is open for, the revision that it was
taken from and a digest of its contents."
  (syringe-p4--records root "describe" "-S" "-s" (format "%s" change)))

(defun syringe-p4--copy (root file)
  "Return a file with the contents that Perforce has for FILE, or nil.
FILE names a file of the depot at a revision, as in //depot/a.c#3, or
in a shelf, as in //depot/a.c@=12.  Return nil if Perforce has no
such file.  A revision never changes, and neither does a shelf that
Swarm keeps a version of a review in, so the contents are fetched
once and kept, next to the saved reviews of the workspace at ROOT."
  (let ((copy (expand-file-name (md5 file)
                                (expand-file-name "perforce"
                                                  (syringe-p4-directory root)))))
    (unless (file-exists-p copy)
      (make-directory (file-name-directory copy) t)
      (syringe-p4--run root "print" "-q" "-o" copy file))
    (and (file-exists-p copy) copy)))

;;;; Perforce: what a review needs of it

(defun syringe-p4-root (directory)
  "Return the root of the Perforce workspace that holds DIRECTORY, or nil.
The Perforce server knows, and it is asked only where a workspace may
be: where git has no repository, or below a file with the name that
the variable P4CONFIG of the environment has."
  (when (and (executable-find syringe-p4-program)
             (or (not (syringe-git-root directory))
                 (and-let* ((config (getenv "P4CONFIG")))
                   (locate-dominating-file directory config))))
    (when-let* ((root (alist-get 'clientRoot
                                 (car (syringe-p4--records directory "info"))))
                ((file-in-directory-p directory root)))
      (file-name-as-directory (expand-file-name root)))))

(defun syringe-p4-directory (root)
  "Return the directory with the saved reviews of the workspace at ROOT.
It is in `syringe-p4-reviews' and has the name of ROOT, with an
exclamation mark for every slash."
  (expand-file-name (string-replace "/" "!" (directory-file-name root))
                    syringe-p4-reviews))

(defun syringe-p4-ask ()
  "Ask for the number of what to review, and return what is typed."
  (read-string "Review the Swarm review or the changelist with number \
\(none: the default changelist): "))

;; The kind of a review in a Perforce workspace is a cons.  It is
;; (review . NUMBER) for a review on Swarm, and (changelist . NAME) for
;; the files that are open in a pending changelist, where NAME is its
;; number as a string, or "default".

(defun syringe-p4-kind (root typed)
  "Return the kind of the review that TYPED asks for in the workspace at ROOT.
Nothing typed is the default changelist.  A number is a pending
changelist of the workspace if files are open in it, and else a
review on Swarm, whose number is also the changelist that holds its
newest version."
  (cond ((string-empty-p typed) '(changelist . "default"))
        ((not (string-match-p "\\`[0-9]+\\'" typed))
         (user-error "A review and a changelist have a number, and %s is none"
                     typed))
        ((cdr (syringe-p4--records root "opened" "-c" typed))
         (cons 'changelist typed))
        (t (cons 'review (string-to-number typed)))))

(defun syringe-p4-commit (_root)
  "Return nil: a review of a workspace belongs to no commit.
One review is kept through all the versions of a review on Swarm."
  nil)

(defun syringe-p4-head (root kind)
  "Return the first line of the description of what KIND names at ROOT."
  (car (split-string
        (or (alist-get 'desc (car (syringe-p4--described root (cdr kind))))
            "")
        "\n")))

(defvar syringe-p4--diffs (make-hash-table :test #'equal)
  "The diffs of files that `syringe-p4-changes' has taken.
The key is the file, and the value (STAMP . DIFF): the diff is still
right while what it was taken against and the size and the time of
the file make the same STAMP.")

(defun syringe-p4--file-diff (root file earlier)
  "Return the diff of FILE, a record of an open file of the workspace at ROOT.
It is taken against the revision that the workspace has of the file.
EARLIER non-nil is a changelist that has the file shelved, as an
earlier version of the review has it: the diff is taken against that."
  (let-alist file
    (let* ((before (cond (earlier
                          (syringe-p4--copy
                           root (format "%s@=%s" .depotFile earlier)))
                         ;; A file that is new has nothing before it.
                         ((not (equal .haveRev "none"))
                          (syringe-p4--copy
                           root (format "%s#%s" .depotFile .haveRev)))))
           (attributes (file-attributes (expand-file-name .path root)))
           (stamp (list before
                        (file-attribute-size attributes)
                        (file-attribute-modification-time attributes)))
           (key (expand-file-name .path root))
           (known (gethash key syringe-p4--diffs)))
      (if (equal stamp (car known))
          (cdr known)
        (let ((diff (syringe--file-diff root before .path)))
          (puthash key (cons stamp diff) syringe-p4--diffs)
          diff)))))

(defun syringe-p4-changes (root kind against)
  "Return the diff that a review of KIND shows for the workspace at ROOT.
It shows the open files as they are now, each against the revision
that the workspace has of it: for a changelist the files that are
open in it, and for a review on Swarm the open files that the newest
version of the review has, in whatever changelist they are open.
With AGAINST, see `syringe--about', a file that the earlier version
has is shown against that version.  The description of the review or
of the changelist stands above the diff.  Without a file the value
is empty."
  (let* ((name (cdr kind))
         (described (and (not (equal name "default"))
                         (syringe-p4--described root name)))
         (shelved (lambda (records)
                    (mapcar (lambda (file) (alist-get 'depotFile file))
                            (cdr records))))
         (wanted (if (eq (car kind) 'review)
                     (let ((files (funcall shelved described)))
                       (lambda (file)
                         (member (alist-get 'depotFile file) files)))
                   (lambda (file) (equal (alist-get 'change file) name))))
         (files (sort (seq-filter wanted (syringe-p4--opened root))
                      :key (lambda (file) (alist-get 'path file))))
         (earlier (and against
                       (funcall shelved
                                (syringe-p4--described root (cdr against)))))
         (description (string-trim
                       (or (alist-get 'desc (car described)) ""))))
    (if (null files)
        ""
      (concat (if (string-empty-p description)
                  ""
                (format "%s %s\n\n%s\n\n"
                        (capitalize (symbol-name (car kind))) name
                        (replace-regexp-in-string "^\\(.\\)" "    \\1"
                                                  description)))
              (mapconcat (lambda (file)
                           (syringe-p4--file-diff
                            root file
                            (and (member (alist-get 'depotFile file) earlier)
                                 (cdr against))))
                         files "")))))

(defun syringe-p4-description (kind against)
  "Return sentences that tell the robot how to see the change of KIND.
AGAINST is as in `syringe--about'."
  (concat
   (pcase kind
     (`(review . ,number)
      (format "The code is in a Perforce workspace, and the change is a \
review on Swarm that I unshelved into it: the files that are open here and \
that the shelved changelist %d has.  The command \"p4 describe -S -s %d\" \
prints the description of the review and lists its files, and \"p4 opened\" \
lists the files that are open."
              number number))
     (`(changelist . ,name)
      (format "The code is in a Perforce workspace, and the change is my \
work that is open in it: the command \"p4 opened -c %s\" lists the files."
              name)))
   "  The command \"p4 diff -du FILE\" prints what an open file changes; \
it prints nothing for a file that is new, which you read as it is."
   (pcase against
     (`(,version . ,change)
      (format "  I look only at what has changed since version %d of the \
review, which the shelved changelist %d keeps: \"p4 diff -du FILE@=%d\" \
prints that for a file."
              version change change)))))

(defun syringe-p4-label (kind)
  "Return a few words that say what a review of KIND reviews."
  (format "%s %s" (car kind) (cdr kind)))

(defun syringe-p4-nothing (kind)
  "Return the words that say why a review of KIND has no changes."
  (pcase kind
    (`(review . ,number)
     (format "no open file of this workspace belongs to review %d; \
unshelve the review first"
             number))
    (`(changelist . ,name)
     (format "no file is open in the changelist %s" name))))

(provide 'syringe-p4)
;;; syringe-p4.el ends here
