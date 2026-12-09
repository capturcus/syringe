;;; syringe-swarm.el --- Swarm, through the curl program  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part reaches Swarm, where a change in a Perforce workspace is
;; reviewed; see `syringe--forge'.

;;; Code:

(require 'syringe-core)
(require 'syringe-p4)

;;;; Swarm: what a review needs of it

(defun syringe-swarm-name (number)
  "Return what Swarm calls a review, with its NUMBER if that is non-nil."
  (if number (format "review %d" number) "review"))

(defun syringe-swarm-chosen ()
  "Return what the open review shows of Swarm, as `syringe-github-chosen' does.
A review of a review on Swarm shows that one, and a review of a
changelist shows nothing."
  (pcase (plist-get syringe--about :kind)
    (`(review . ,number) (list :number number))
    (_ (list :off t))))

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
