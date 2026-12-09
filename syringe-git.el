;;; syringe-git.el --- Git, through the git program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has what a review needs of a git repository; see
;; `syringe--vc'.  The diff of every review is in the form of git, so
;; the part for Perforce takes its diffs from here too.

;;; Code:

(require 'syringe-core)

(defvar syringe--revision-history nil
  "The revisions that were typed to start a review, the newest first.")

;;;; Git: the git program

(defun syringe--git (root &rest args)
  "Run git with ARGS in ROOT.
Return its output without the final newline, or nil if git failed."
  (with-temp-buffer
    (setq default-directory root)
    (and (eq 0 (apply #'call-process "git" nil t nil args))
         (string-trim-right (buffer-string)))))

(defun syringe--git-diff (root args)
  "Return what `git diff' with ARGS prints in the git repository at ROOT."
  (with-temp-buffer
    (setq default-directory root)
    (let ((status (apply #'call-process "git" nil t nil
                         "--no-pager" "diff" "--no-color" "--no-ext-diff"
                         args)))
      (unless (eq status 0)
        (user-error "Git diff failed: %s" (string-trim (buffer-string))))
      (buffer-string))))

(defun syringe--file-diff (root before path)
  "Return the diff that turns the file BEFORE into the file PATH of ROOT.
It is in the form of git.  PATH is relative to ROOT, and the diff
calls the file PATH on both sides, whatever the name of BEFORE is.
BEFORE nil stands for no file: all of PATH is then added.  If ROOT
has no file PATH, all of BEFORE is removed.  This needs no git
repository."
  (with-temp-buffer
    (setq default-directory root)
    ;; Against /dev/null, the empty file, a file is all additions.
    ;; Git exits with 1 here, which only says that the two differ.
    (call-process "git" nil t nil
                  "--no-pager" "diff" "--no-color" "--no-ext-diff"
                  "--no-index" "--"
                  (or before "/dev/null")
                  (if (file-attributes path) path "/dev/null"))
    (when before
      ;; Git names each file as it was given, without the slash at the
      ;; start, in the lines above the first hunk.
      (goto-char (point-min))
      (save-restriction
        (narrow-to-region (point-min)
                          (if (re-search-forward "^@@ " nil t)
                              (pos-bol)
                            (point-max)))
        (goto-char (point-min))
        (while (re-search-forward (concat "\\([ab]\\)" (regexp-quote before))
                                  nil t)
          (replace-match (concat (match-string 1) "/" path) t t))))
    (buffer-string)))

;;;; Git: what a review needs of it

(defun syringe-git-root (directory)
  "Return the root of the git repository that holds DIRECTORY, or nil."
  (and-let* ((root (locate-dominating-file directory ".git")))
    (expand-file-name root)))

(defun syringe-git-directory (root)
  "Return the directory with the saved reviews of the repository at ROOT.
It is in the directory .git of the repository, so a review is never
committed."
  (expand-file-name "syringe"
                    (or (syringe--git root "rev-parse" "--absolute-git-dir")
                        (user-error "No git repository at %s" root))))

(defun syringe-git-ask ()
  "Ask for the revision to review the changes since, and return what is typed.
RET alone takes none, and M-n brings up HEAD~1."
  (read-from-minibuffer
   "Review the changes since revision (none: the unstaged changes): "
   nil nil nil 'syringe--revision-history "HEAD~1"))

;; The kind of a review in a git repository is `unstaged' for the
;; changes that are not staged, or a revision, a string as it was
;; typed, for everything that has changed since that revision.

(defun syringe-git-kind (root typed)
  "Return the kind of the review that TYPED asks for in the repository at ROOT.
That is `unstaged' if TYPED is empty, and else TYPED, which must name
a commit."
  (cond ((string-empty-p typed) 'unstaged)
        ((syringe--git root "rev-parse" "--verify" "--quiet"
                       (concat typed "^{commit}"))
         typed)
        (t (user-error "No commit is called %s" typed))))

(defun syringe-git-commit (root)
  "Return the commit that is checked out in the repository at ROOT."
  (syringe--git root "rev-parse" "HEAD"))

(defun syringe-git-head (root _kind)
  "Return the short name and the subject of the commit checked out at ROOT."
  (syringe--git root "log" "-1" "--format=%h %s"))

(defun syringe--untracked-diff (root)
  "Return a diff that adds every file in ROOT that git does not track.
Files that git ignores are left out."
  (mapconcat (lambda (file) (syringe--file-diff root nil file))
             (split-string (or (syringe--git root "ls-files" "--others"
                                             "--exclude-standard" "-z")
                               "")
                           "\0" t)
             ""))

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

(provide 'syringe-git)
;;; syringe-git.el ends here
