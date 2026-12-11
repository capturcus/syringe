;;; syringe-reviews.el --- Saved reviews  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part starts, opens and closes reviews, which are saved as you go.

;;; Code:

(require 'syringe-core)
(require 'syringe-dots)
(require 'syringe-diff)
(require 'syringe-robot)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--forget-pull-request "syringe-threads" ())
(declare-function syringe--github-open "syringe-github" ())

;;;; Saved reviews

;; A review is two files: NAME.eld holds the conversations as Lisp
;; data, and NAME.diff the diff as it was last shown.  NAME is the time
;; the review started.  The files are written after every change.  They
;; are in the directory syringe inside the .git of a git repository;
;; see `syringe-p4-directory' for a Perforce workspace.

(defun syringe--review-files (system root)
  "Return the files of the saved reviews of the repository at ROOT.
SYSTEM is what holds its code, `git' or `p4'.  The newest comes first."
  ;; The files are about to be read, and the open review, which has
  ;; one of them, may still wait to be saved.
  (when syringe--save-timer
    (syringe--save))
  (let ((directory (syringe--vc system 'directory root)))
    (and (file-directory-p directory)
         ;; The name of a file is the time its review started.
         (sort (directory-files directory t "\\.eld\\'")
               (lambda (a b)
                 (string> (file-name-sans-extension a)
                          (file-name-sans-extension b)))))))

(defun syringe--close-review ()
  "Save the current review, if there is one, and take it off the screen."
  (syringe--save)
  (let ((conversations syringe--conversations)
        (process syringe--session-process))
    ;; Forget the review first, so that what its robot still reports
    ;; when it is stopped is ignored.
    (setq syringe--conversations nil
          syringe--file nil
          syringe--about nil
          syringe--session nil
          syringe--session-state nil
          syringe--session-process nil
          syringe--session-error nil
          syringe--asking nil
          syringe--stopping nil
          syringe--asked-last nil
          syringe--waiting nil)
    (when (process-live-p process)
      (delete-process process))
    (mapc #'syringe--drop conversations)
    (syringe--forget-pull-request)))

(defun syringe--new-review (root diff kind commit)
  "Start a review of DIFF, a diff of the repository at ROOT.
KIND is the kind of the review; see `syringe--vc'.  COMMIT is the
commit that is checked out, which the review belongs to."
  (syringe--close-review)
  (let* ((system (syringe--system kind))
         (directory (syringe--vc system 'directory root))
         (name (format-time-string "%Y%m%d-%H%M%S"))
         (file (expand-file-name (concat name ".eld") directory))
         (count 1))
    ;; Two reviews can start in the same second; do not write over one.
    (while (file-exists-p file)
      (setq file (expand-file-name (format "%s-%d.eld" name (cl-incf count))
                                   directory)))
    (make-directory directory t)
    (syringe--write-text (syringe--diff-file file) diff)
    (setq syringe--file file
          syringe--root root
          syringe--about
          (list :created (format-time-string "%F %R")
                :kind kind
                :commit commit
                :head (syringe--vc system 'head root kind)))
    (syringe--fill-diff-buffer diff root)
    (syringe--github-open)
    (syringe--start-session)
    (syringe--save)))

(defun syringe--open-review (file root)
  "Make the review saved in FILE the current one.
ROOT is the root of its repository.  The diff is shown as it was
saved; the dots are put where the lines of the conversations are now."
  ;; Read first: if that fails, the current review stays open.
  (let ((data (read (syringe--read-text file)))
        (diff (syringe--read-text (syringe--diff-file file))))
    (syringe--close-review)
    (setq syringe--file file
          syringe--root root
          syringe--about (plist-get data :about)
          syringe--session (plist-get data :session)
          syringe--session-state (and (plist-get data :session-ready) 'ready)
          syringe--conversations (mapcar #'syringe--conversation-from-data
                                         (plist-get data :conversations)))
    (syringe--fill-diff-buffer diff root)
    (syringe--place-diff-dots)
    ;; The dots in the code come back now in the files that are open,
    ;; and in the others when they are visited.
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (syringe--in-review-p)
          (syringe--settle-buffer t))))
    (syringe--github-open)
    ;; The robot had not finished reading the diff when the review closed.
    (unless (eq syringe--session-state 'ready)
      (syringe--start-session))))

(defun syringe--review-label (file)
  "Return the line that shows the review saved in FILE in a list.
That is when it started, what it reviews, the commit that was
checked out and the number of conversations."
  (let* ((data (read (syringe--read-text file)))
         (about (plist-get data :about)))
    (format "%s  %-18s  %s  %d conversations"
            (plist-get about :created)
            (let ((kind (plist-get about :kind)))
              (truncate-string-to-width
               (syringe--vc (syringe--system kind) 'label kind)
               18 nil nil t))
            (truncate-string-to-width (or (plist-get about :head) "")
                                      50 nil nil t)
            (length (plist-get data :conversations)))))

(provide 'syringe-reviews)
;;; syringe-reviews.el ends here
