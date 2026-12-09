;;; syringe-engine.el --- The robot: GitHub Copilot CLI  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part runs the robot.

;;; Code:

(require 'syringe-core)

;;;; The engine: GitHub Copilot CLI

;; The rest of syringe reaches the robot through three functions only:
;;
;;   (syringe-engine-new-session)
;;       Return a new session.  A session is a string that names one
;;       conversation with the robot.
;;   (syringe-engine-send SESSION PROMPT DIRECTORY ON-ACTIVITY ON-DONE)
;;       Send PROMPT in SESSION, with the robot working in DIRECTORY.
;;       Return at once with the process.  While the robot works, call
;;       ON-ACTIVITY with a few words about what it is doing.  At the
;;       end call ON-DONE with t and the answer, or with nil and the
;;       reason for the failure.
;;   (syringe-engine-stop PROCESS)
;;       Tell the robot that runs as PROCESS to stop working on its
;;       prompt.  Return at once.  The robot ends soon after, in such
;;       a way that the session can be used again, and ON-DONE is then
;;       called with nil.
;;
;; To use another coding agent, rewrite these three functions.

(defcustom syringe-copilot-program "copilot"
  "The GitHub Copilot CLI program."
  :type 'string
  :group 'syringe)

(defcustom syringe-copilot-args
  '("--no-ask-user"
    "--allow-tool=write(syringe-notes.md)"
    "--allow-tool=shell(git diff)" "--allow-tool=shell(git log)"
    "--allow-tool=shell(git show)" "--allow-tool=shell(git blame)"
    "--allow-tool=shell(git status)" "--allow-tool=shell(git grep)"
    "--allow-tool=shell(git ls-files)" "--allow-tool=shell(rg)"
    "--allow-tool=shell(grep)" "--allow-tool=shell(ls)"
    "--allow-tool=shell(cat)" "--allow-tool=shell(head)"
    "--allow-tool=shell(tail)" "--allow-tool=shell(wc)"
    "--allow-tool=shell(gh:*)"
    "--model" "gpt-6.2-astra")
  "Arguments for every run of Copilot.
The default lets the robot write one file and no other: its notes,
syringe-notes.md, which `syringe-brief' tells it of.  The only
commands it may run without asking are the ones listed.
Copilot cannot ask for permission here, so it refuses the rest.
To choose the model, add \"--model\" and its name."
  :type '(repeat string)
  :group 'syringe)

(defcustom syringe-copilot-perforce-args
  '("--allow-tool=shell(p4:*)" "--allow-tool=shell(curl)")
  "More arguments for a run of Copilot in a review of a Perforce workspace.
The default lets the robot run p4 and curl, which is how it reads the
workspace and the review on Swarm.  Both programs can also write:
that the robot does not is a rule of `syringe-brief' only."
  :type '(repeat string)
  :group 'syringe)

(defun syringe-engine-new-session ()
  "Return a new session: a random UUID, which Copilot wants as the name."
  (format "%08x-%04x-4%03x-%04x-%06x%06x"
          (random #x100000000) (random #x10000) (random #x1000)
          (+ #x8000 (random #x4000))
          (random #x1000000) (random #x1000000)))

(defun syringe-copilot--activity (data directory)
  "Describe the tool call DATA of a Copilot event in a few words.
File names are shown relative to DIRECTORY."
  (or (ignore-errors
        (let-alist data
          (let ((what (or .arguments.path .arguments.command
                          .arguments.pattern .arguments.query "")))
            (when (file-name-absolute-p what)
              (setq what (file-relative-name what directory)))
            (truncate-string-to-width
             (string-replace "\n" " "
                             (string-trim (format "%s %s"
                                                  (or .toolTitle .toolName)
                                                  what)))
             70 nil nil t))))
      "working"))

(defun syringe-engine-send (session prompt directory on-activity on-done)
  "Send PROMPT to Copilot in SESSION, working in DIRECTORY.
Return the process.  Call ON-ACTIVITY with a string whenever Copilot
starts to use a tool.  When it ends, call ON-DONE with t and its
answer, or with nil and the reason it failed."
  (unless (executable-find syringe-copilot-program)
    (error "Cannot find the program `%s'" syringe-copilot-program))
  (let* ((default-directory (file-name-as-directory directory))
         (answer nil)                   ; the last text Copilot wrote
         (errors "")                    ; output that is not JSON
         (rest "")                      ; an incomplete last line
         (process
          (make-process
           :name "syringe-copilot"
           :command (append (list syringe-copilot-program
                                  "--session-id" session
                                  "--output-format" "json")
                            syringe-copilot-args
                            (and (eq (syringe--system) 'p4)
                                 syringe-copilot-perforce-args)
                            (list "-p" prompt))
           :connection-type 'pipe
           :coding 'utf-8
           :noquery t
           :filter
           (lambda (_process chunk)
             ;; Copilot prints one JSON object per line, and a chunk
             ;; can end in the middle of a line.
             (let ((lines (split-string (concat rest chunk) "\n")))
               (setq rest (car (last lines)))
               (dolist (line (butlast lines))
                 (let ((event (ignore-errors
                                (json-parse-string line :object-type 'alist
                                                   :null-object nil
                                                   :false-object nil))))
                   (if (not (consp event))
                       ;; Copilot prints its error messages as plain text.
                       (setq errors (concat errors line "\n"))
                     (let-alist event
                       (pcase .type
                         ("tool.execution_start"
                          (funcall on-activity
                                   (syringe-copilot--activity .data directory)))
                         ;; Copilot writes several messages while it
                         ;; works; the last one with text is the answer.
                         ("assistant.message"
                          (when (and (stringp .data.content)
                                     (not (string-blank-p .data.content)))
                            (setq answer .data.content))))))))))
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (if (and answer (eq (process-exit-status process) 0))
                   (funcall on-done t (string-trim answer))
                 (let ((why (string-trim (concat errors rest))))
                   (funcall on-done nil (if (string-empty-p why)
                                            "Copilot gave no answer"
                                          why)))))))))
    ;; Copilot gets the prompt as an argument; do not let it wait for input.
    (process-send-eof process)
    process))

(defun syringe-engine-stop (process)
  "Tell Copilot, which runs as PROCESS, to stop working on its prompt.
Copilot takes an interrupt as you stopping it: it notes in the session
that the prompt was interrupted, stops the command that it is running
and exits with a status that is not 0.  The next prompt can then go on
in the session.  A killed Copilot would do none of that."
  (interrupt-process process))

(provide 'syringe-engine)
;;; syringe-engine.el ends here
