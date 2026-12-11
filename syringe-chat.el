;;; syringe-chat.el --- The buffer of a conversation with the robot  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part has the buffer that shows a conversation in the popup.

;;; Code:

(require 'syringe-core)
(require 'syringe-popup)
(require 'syringe-dots)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--ask "syringe-robot" (conversation text))
(declare-function syringe--interrupt "syringe-robot" (conversation))

;;;; The conversation buffer

;; Every conversation has its own buffer.  It holds the old messages,
;; which are read-only, then a prompt, then the text being typed.  The
;; messages are stored in the conversation, so the buffer can be killed
;; and drawn again.

(defconst syringe--prompt "> "
  "The prompt shown before the text being typed.")

(defconst syringe--prompt-thinking "..."
  "What is shown in place of the prompt while the robot thinks.")

(defvar-local syringe--conversation nil
  "The conversation that this buffer shows.")

(defvar-local syringe--input-start nil
  "Marker at the start of the text being typed, just after the prompt.")

(defvar-keymap syringe-chat-mode-map
  "RET" #'syringe-chat-send)

(define-derived-mode syringe-chat-mode nil "Syringe-Chat"
  "Major mode for a syringe conversation.
Type after the prompt and press RET to send the message.  While the
robot thinks, the prompt shows ... and nothing can be typed;
`syringe-chat-abort' stops the robot."
  (setq-local word-wrap t)
  (setq-local truncate-lines nil)
  ;; When the end of a conversation is out of sight, bring it to the
  ;; last line of the window, not to the middle.
  (setq-local scroll-conservatively 101)
  (add-hook 'post-command-hook #'syringe--chat-fit nil t)
  (add-hook 'kill-buffer-hook #'syringe--leave-popup nil t)
  (add-hook 'window-selection-change-functions #'syringe--chat-selected nil t))

(defun syringe--chat-fit ()
  "Fit the popup to the conversation of this buffer, if it shows it.
This runs after every command in a conversation: what is typed there
may need another line, and the popup may have lent itself to a list."
  ;; An error here would make Emacs drop this function from the hook.
  (with-demoted-errors "Syringe: %S"
    (when (and (syringe--popup-open-p)
               (eq (syringe--popup-buffer) (current-buffer)))
      (syringe--popup-fit))))

(defun syringe--chat-selected (window)
  "Mark the conversation in WINDOW as read when WINDOW becomes selected."
  (when (eq window (selected-window))
    (let ((conversation (buffer-local-value 'syringe--conversation
                                            (window-buffer window))))
      (when conversation
        (syringe--mark-read conversation)))))

(defun syringe--show-prompt ()
  "Make the prompt and this buffer fit the state of the conversation.
While the robot thinks, the prompt shows ... and the buffer is
read-only, so that nothing can be typed.  The text of the prompt
stays as it is; a `display' property shows the dots in its place."
  (when (markerp syringe--input-start)
    (let ((thinking (eq (syringe-conversation-state syringe--conversation)
                        'thinking))
          (inhibit-read-only t))
      (setq buffer-read-only thinking)
      (put-text-property (- syringe--input-start (length syringe--prompt))
                         syringe--input-start
                         'display
                         (and thinking
                              (propertize syringe--prompt-thinking
                                          'face 'syringe-prompt))))))

(defun syringe--chat-header ()
  "Return the header line of a conversation buffer.
It shows the title and, while the robot thinks, what it is doing."
  (let ((conversation syringe--conversation))
    (when conversation
      ;; A % would be read as a mode line construct.
      (string-replace
       "%" "%%"
       (concat " " (syringe-conversation-title conversation)
               (pcase (syringe-conversation-state conversation)
                 ('thinking
                  (concat "  —  "
                          (or (syringe-conversation-activity conversation)
                              "thinking")))
                 ('error "  —  failed")))))))

(defun syringe--leave-popup ()
  "Close the popup if it shows this buffer, which is being killed."
  (when (eq (syringe--popup-buffer) (current-buffer))
    (syringe--popup-hide)))

(defun syringe--render-message (role text)
  "Insert the message TEXT, written by ROLE, just above the prompt.
The color tells who wrote it.  In a message of the robot, references
to lines of code become links."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (- syringe--input-start (length syringe--prompt)))
      (let ((start (point)))
        (insert (propertize (concat text "\n")
                            'face (pcase role
                                    ('user 'syringe-user)
                                    ('robot 'syringe-robot)
                                    (_ 'syringe-error))
                            'read-only t
                            'front-sticky '(read-only)))
        (when (eq role 'robot)
          (syringe--add-links start (point)))))
    (syringe--chat-fit)))

(defun syringe--add-links (start end &optional files)
  "Turn references such as src/main.c:42 between START and END into links.
RET on a link goes to that line in the live code, and pins the
conversation that the link is in.  With FILES non-nil, the name of a
file without a line is a link too, to the file."
  (when syringe--root
    (save-excursion
      (goto-char start)
      ;; A name does not end in a dot: that dot ends a sentence.
      (while (re-search-forward
              "\\([[:alnum:]_./-]*[[:alnum:]_]\\)\\(?::\\([0-9]+\\)\\)?" end t)
        (let* ((name (match-string 1))
               (line (and (match-end 2) (string-to-number (match-string 2))))
               (file (expand-file-name name syringe--root))
               (face (get-text-property (match-beginning 0) 'face)))
          ;; Only what names a real file is a reference.  A word
          ;; without a dot or a slash is not looked up: that would be
          ;; every word of the text.
          (when (and (or line (and files (string-match-p "[./]" name)))
                     (file-regular-p file))
            (make-text-button (match-beginning 0) (match-end 0)
                              'face (if face (list 'syringe-link face) 'syringe-link)
                              'help-echo (if line
                                             "RET: go to this line"
                                           "RET: go to this file")
                              'follow-link t
                              'action (lambda (_button)
                                        (syringe--visit file line)))))))))

(defun syringe--visit (file line)
  "Go to LINE of FILE in the code window.
With LINE nil, go to FILE, where the cursor last was in it.

From a conversation, pin the conversation too; see
`syringe-pin-conversation'.  It would close as the cursor leaves it
for a line without a dot, and it is what says why to look there."
  (let ((conversation syringe--conversation)
        (buffer (find-file-noselect file)))
    ;; From the popup or the frame of a thread.  A window system leaves
    ;; the keyboard in the frame that has it until it is told to move
    ;; it, and the next key would bring the cursor back there.
    (when (frame-parent)
      (select-frame-set-input-focus (frame-parent)))
    (syringe--show-code buffer
                        (with-current-buffer buffer
                          (if line (syringe--line-start (1- line)) (point)))
                        t)
    ;; Last, so that the popup goes beside the window of the code.
    (when (and conversation (not (eq conversation syringe--pinned)))
      (syringe--pin conversation))))

(defun syringe-next-link ()
  "Move to the next link in the conversation, the thread or the view.
A link is a reference to a line of code in an answer of the robot, or
to a file or a line of code in a comment of the pull request.  RET on
it goes there; from a conversation, that pins the conversation, so
that it stays on the screen.  After the last link comes the first."
  (interactive)
  (or (forward-button 1 t nil t)
      (user-error "There are no links here")))

(defun syringe-previous-link ()
  "Move to the previous link in the conversation, the thread or the view.
Before the first link comes the last.  See `syringe-next-link'."
  (interactive)
  (or (forward-button -1 t nil t)
      (user-error "There are no links here")))

(defun syringe--say (conversation role text)
  "Add the message TEXT, written by ROLE, to CONVERSATION.
ROLE is `user', `robot' or `error'."
  (setf (syringe-conversation-messages conversation)
        (append (syringe-conversation-messages conversation)
                (list (cons role text))))
  (let ((buffer (syringe-conversation-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (syringe--render-message role text))))
  (syringe--save-soon))

(defun syringe-chat-send ()
  "Send the text typed after the prompt to the robot.
The answer arrives in the background."
  (interactive)
  (let ((conversation syringe--conversation)
        (text (string-trim (buffer-substring-no-properties
                            syringe--input-start (point-max)))))
    (when (eq (syringe-conversation-state conversation) 'thinking)
      (user-error "The robot is still thinking about your last message"))
    (when (string-empty-p text)
      (user-error "Type a message first"))
    (delete-region syringe--input-start (point-max))
    (syringe--say conversation 'user text)
    (goto-char (point-max))
    (syringe--ask conversation text)))

(defun syringe-chat-abort ()
  "Stop the robot's work on your last message in this conversation.
The conversation then says that the message was interrupted, and you
can send another one.  A message that still waits for the robot is
not sent at all.  One that the robot was working on it may remember:
stopping the robot does not take the message back."
  (interactive)
  (unless (derived-mode-p 'syringe-chat-mode)
    (user-error "This is not a conversation"))
  (unless (eq (syringe-conversation-state syringe--conversation) 'thinking)
    (user-error "No message of this conversation waits for an answer"))
  (syringe--interrupt syringe--conversation))

(defun syringe--chat-buffer (conversation)
  "Return the buffer that shows CONVERSATION, creating it if needed."
  (let ((buffer (syringe-conversation-buffer conversation))
        (title (syringe-conversation-title conversation)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (format "*syringe: %s*" title)))
      (setf (syringe-conversation-buffer conversation) buffer)
      (with-current-buffer buffer
        (syringe-chat-mode)
        ;; Line numbers make no sense in a chat.  This has to come after
        ;; the mode: `global-display-line-numbers-mode' turns them on then.
        (display-line-numbers-mode -1)
        (setq syringe--conversation conversation
              header-line-format '(:eval (syringe--chat-header))
              ;; The header line says all that a popup has to say.
              mode-line-format nil)
        ;; `rear-nonsticky' lets you type after the prompt even though
        ;; the prompt is read-only.  `field' makes C-a stop after it.
        (insert (propertize syringe--prompt
                            'face 'syringe-prompt
                            'field 'prompt
                            'read-only t
                            'front-sticky '(read-only)
                            'rear-nonsticky t))
        (setq syringe--input-start (point-marker))
        (pcase-dolist (`(,role . ,text)
                       (syringe-conversation-messages conversation))
          (syringe--render-message role text))
        (syringe--show-prompt)))
    buffer))

(defun syringe--popup-show (conversation)
  "Show CONVERSATION in the popup; see `syringe--popup-display'."
  (syringe--popup-display (syringe--chat-buffer conversation)))

(defun syringe--open-chat (conversation)
  "Show CONVERSATION in the popup and go there."
  (syringe--popup-enter (syringe--popup-show conversation))
  (goto-char (point-max))
  (syringe--mark-read conversation))

(provide 'syringe-chat)
;;; syringe-chat.el ends here
