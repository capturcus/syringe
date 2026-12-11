;;; syringe-popup.el --- Windows, and the popup that floats over them  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part finds the windows of a review and has the popup, a frame
;; that floats over them.

;;; Code:

(require 'pulse)
(require 'syringe-core)

;;;; Windows

;; A window is recognized by what it shows right now, not by where it
;; is.  So you can resize the windows, move buffers between them and
;; close them; a window that is needed and missing is made again.

(defun syringe--main-frame ()
  "Return the frame with the diff and the code.
That is the selected frame, or its parent while the cursor is in the
popup or in the frame of a thread."
  (or (frame-parent) (selected-frame)))

(defun syringe--window-role (window)
  "Return what WINDOW shows: `diff', `code', or nil.
`code' is any ordinary window that shows neither the diff nor the
view of the pull request."
  (cond ((equal (buffer-name (window-buffer window)) syringe--diff-buffer)
         'diff)
        ((or (window-dedicated-p window)
             (window-parameter window 'window-side)
             (equal (buffer-name (window-buffer window)) syringe--view-buffer))
         nil)
        (t 'code)))

(defun syringe--window (role)
  "Return the window of the main frame that shows ROLE, or nil.
Of several such windows, return the most recently used one."
  (car (sort (seq-filter (lambda (window)
                           (eq (syringe--window-role window) role))
                         (window-list (syringe--main-frame) 'no-minibuffer))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun syringe--code-window ()
  "Return the window that shows live code, making one if there is none.
A new one goes to the right of the diff.  Without a diff window, the
selected window of the main frame is split."
  (or (syringe--window 'code)
      (split-window (or (syringe--window 'diff)
                        (frame-selected-window (syringe--main-frame)))
                    nil 'right)))

(defun syringe--show-code (buffer position select)
  "Show POSITION of BUFFER in the code window.
The line is marked until the next key press, to make it easy to find.
With SELECT non-nil, go to that window too."
  (let ((win (syringe--code-window)))
    (set-window-buffer win buffer)
    (with-selected-window win
      (goto-char position)
      (recenter)
      (pulse-momentary-highlight-one-line (point) 'syringe-jump))
    (when select
      (select-window win))))

;;;; The popup

;; A conversation is shown in a popup: a frame that floats over the
;; windows, a child of the frame they are in.  There is one popup.  It
;; is made when it is first needed, and closing it hides it.

(defcustom syringe-popup-width 0.55
  "How wide the popup of a conversation is, as a part of its frame's width."
  :type 'float
  :group 'syringe)

(defcustom syringe-popup-max-height 0.9
  "How high the popup of a conversation gets, as a part of its frame's height.
The popup is as high as its conversation, up to this.  Its border
is part of the height."
  :type 'float
  :group 'syringe)

(defvar syringe--popup nil
  "The frame that shows a conversation over the windows, or nil.")

(defvar syringe--popup-from nil
  "The frame that the cursor was in before it last went into the popup.")

(defvar syringe--pinned nil
  "The conversation that is pinned, or nil.
The popup shows it wherever the cursor goes, until it is unpinned.")

(defvar syringe--followed nil
  "Where point was when `syringe--follow' last looked; see `syringe--place'.")

(defun syringe--in-popup-p ()
  "Return non-nil if the cursor is in the popup."
  (and syringe--popup (eq (selected-frame) syringe--popup)))

(defun syringe--popup-open-p ()
  "Return non-nil if the popup is on the screen."
  (and (frame-live-p syringe--popup)
       ;; For a frame that is an icon, this is `icon'.
       (eq (frame-visible-p syringe--popup) t)))

(defun syringe--popup-buffer ()
  "Return the buffer that the popup shows, or nil if there is no popup."
  (and (frame-live-p syringe--popup)
       ;; The root window is no live window once another program has
       ;; split it.
       (window-live-p (frame-root-window syringe--popup))
       (window-buffer (frame-root-window syringe--popup))))

(defun syringe--pinned-shown-p ()
  "Return non-nil if the popup shows the conversation that is pinned."
  (and syringe--pinned
       (eq (syringe--popup-buffer)
           (syringe-conversation-buffer syringe--pinned))))

(defun syringe--popup-outline ()
  "Give the border of the popup the look of what the popup shows.
Around the pinned conversation it has the colors of the face
`syringe-pinned', and around anything else those of every border."
  (when (frame-live-p syringe--popup)
    (let ((pinned (and (syringe--pinned-shown-p) t)))
      (unless (eq pinned (frame-parameter syringe--popup 'syringe-pinned))
        (set-frame-parameter syringe--popup 'syringe-pinned pinned)
        (dolist (attribute '(:foreground :background))
          (set-face-attribute 'border syringe--popup attribute
                              (if pinned
                                  (face-attribute 'syringe-pinned attribute
                                                  nil t)
                                'unspecified)))
        ;; A window system does not draw the border with characters in
        ;; that face.  It fills it with the background of this one.
        (set-face-attribute 'child-frame-border syringe--popup :background
                            (if pinned
                                (face-attribute 'syringe-pinned :foreground
                                                nil t)
                              'unspecified))
        ;; A terminal draws the border with a face that Emacs has
        ;; worked out before.  Without this the border keeps the look
        ;; that it was first drawn with.
        (clear-face-cache)))))

(defun syringe--unpin ()
  "Forget which conversation is pinned; the popup gets its plain border."
  (setq syringe--pinned nil)
  (syringe--popup-outline))

(defun syringe--popup-fit ()
  "Make the popup as high as its conversation and put it half way down.
The same goes for the summary of a review that is typed in the popup.
The conversation is counted in lines as the popup shows them, so a
long line that is wrapped counts as often as it is wrapped.  A
conversation that needs more than `syringe-popup-max-height' gets
that much, and shows its end.  So does whatever else is shown in the
popup for a while, such as the list of Helm."
  (let* ((frame (frame-parent syringe--popup))
         (lines (frame-total-lines frame))
         ;; A terminal draws the border of the popup around it, in the
         ;; line above and the line below.
         (most (- (round (* syringe-popup-max-height lines)) 2))
         (buffer (syringe--popup-buffer))
         (window (frame-root-window syringe--popup))
         (needed (and buffer
                      (with-current-buffer buffer
                        (and (derived-mode-p '(syringe-chat-mode
                                               syringe-summary-mode))
                             ;; One more for the header line.  Only
                             ;; the first lines of the text are
                             ;; counted, as many as the popup may have:
                             ;; they tell whether the conversation
                             ;; fits, and counting all of a long one
                             ;; after every command takes long.
                             (1+ (count-screen-lines
                                  nil
                                  (save-excursion
                                    (goto-char (point-min))
                                    (forward-line most)
                                    (point))
                                  nil window))))))
         (height (min (or needed most) most))
         ;; A place is counted in pixels.  In a terminal a character is
         ;; one pixel wide and high.
         (top (* (/ (- lines height) 2) (frame-char-height frame))))
    ;; This runs after every command in the popup.
    (unless (and (= height (frame-height syringe--popup))
                 (equal top (frame-parameter syringe--popup 'top)))
      (modify-frame-parameters syringe--popup
                               `((height . ,height) (top . ,top))))
    ;; A conversation that fits is shown from its first line, also
    ;; after the popup was too small for it.
    (when (eql height needed)
      (set-window-start window (with-current-buffer buffer (point-min))))))

(defun syringe--popup-place ()
  "Give the popup its size and put it beside the window the cursor is in.
That window is the selected one of the main frame.  The popup goes
to the side of it where the frame has more room, against the edge of
the frame, and is made narrower if that keeps it out of the window.
Where the room is not even half the width the popup should have, as
with a single window, the popup keeps its width and covers the right
part of the window.  For its height, see `syringe--popup-fit'."
  (let* ((frame (frame-parent syringe--popup))
         (columns (frame-total-cols frame))
         (width (round (* syringe-popup-width columns)))
         (edges (window-edges (frame-selected-window frame)))
         (room-left (nth 0 edges))
         (room-right (- columns (nth 2 edges)))
         ;; A terminal draws the border of the popup around it, in the
         ;; column and the line next to it.
         (room (- (max room-left room-right) 2))
         (beside (>= room (/ width 2)))
         (width (if beside (min width room) width))
         (left (if (and beside (> room-left room-right))
                   1
                 (- columns width 1))))
    (modify-frame-parameters
     syringe--popup
     `((width . ,width)
       (left . ,(* left (frame-char-width frame)))
       ;; A pinned conversation moves when the cursor goes to another
       ;; window.
       (syringe-beside . ,(frame-selected-window frame))))
    ;; The width comes first: it decides where the lines are wrapped.
    (syringe--popup-fit)))

(defun syringe--make-child-frame (frame &optional parameters)
  "Return a new frame that floats over FRAME and is not on the screen yet.
PARAMETERS are parameters that the frame gets besides those of every
such frame."
  ;; Perspective gives every new frame perspectives of its own.  When
  ;; the frame is deleted it kills them with their buffers, and Emacs
  ;; deletes this frame when the buffer that it shows is killed.
  (let ((after-make-frame-functions
         (remq 'persp-init-frame after-make-frame-functions)))
    ;; Making a frame may select it.
    (with-selected-frame frame
      (make-frame
       `(,@parameters
         (parent-frame . ,frame)
         (minibuffer . ,(minibuffer-window frame))
         (visibility . nil)
         ;; The frame comes on the screen while the cursor is somewhere
         ;; else.  A window system may give the keyboard to a frame that
         ;; is shown, as macOS does, and the cursor goes after it.
         (no-focus-on-map . t)
         (no-other-frame . t)
         (unsplittable . t)
         ;; A terminal draws a border around a child frame that is
         ;; decorated.  A window system would give it a title.
         (undecorated . ,(display-graphic-p frame))
         (child-frame-border-width . 1)
         ;; A window system may give a new frame bars of its own, and
         ;; keeps a frame at least four lines high unless it is told
         ;; that less will do.
         (menu-bar-lines . 0)
         (tool-bar-lines . 0)
         (tab-bar-lines . 0)
         (min-height . 1))))))

(defun syringe--border-inside (frame)
  "Return how many pixels the border of FRAME takes inside it, on each side.
FRAME is a frame that floats over another.  On a window system its
border is a part of it: its text starts that far from its corner.  A
terminal draws the border around the frame, in the column and the
line next to it."
  (if (display-graphic-p frame)
      (frame-parameter frame 'child-frame-border-width)
    0))

(defun syringe--frame-show (frame buffer)
  "Make FRAME, which has one window, show BUFFER.
Return non-nil if it showed another buffer before."
  (let ((window (frame-root-window frame)))
    (unless (eq (window-buffer window) buffer)
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer)
      ;; Whatever else is shown from the frame goes to another window.
      (set-window-dedicated-p window t))))

(defun syringe--frame-hide (frame)
  "Take FRAME off the screen, if it is on it."
  ;; Emacs draws all its windows anew after a frame was made invisible,
  ;; also when the frame was invisible before.
  (when (frame-visible-p frame)
    (make-frame-invisible frame)))

(defun syringe--popup-raise ()
  "Put the popup on the screen, over the frames of the threads.
The cursor stays where it is."
  ;; macOS gives the keyboard to a frame that is raised, and the cursor
  ;; goes after it.  A frame that says it takes no keyboard is spared.
  (let ((elsewhere (not (syringe--in-popup-p))))
    (when elsewhere
      (set-frame-parameter syringe--popup 'no-accept-focus t))
    (raise-frame syringe--popup)
    (when elsewhere
      (set-frame-parameter syringe--popup 'no-accept-focus nil))))

(defun syringe--popup-display (buffer)
  "Show BUFFER in the popup, beside the window the cursor is in.
The cursor stays where it is.  Return the popup."
  (let ((frame (syringe--main-frame)))
    (unless (and (frame-live-p syringe--popup)
                 (eq (frame-parent syringe--popup) frame))
      (when (frame-live-p syringe--popup)
        (delete-frame syringe--popup))
      (setq syringe--popup (syringe--make-child-frame frame)))
    (when (syringe--frame-show syringe--popup buffer)
      (set-window-point (frame-root-window syringe--popup)
                        (with-current-buffer buffer (point-max))))
    (syringe--popup-outline)
    (syringe--popup-place)
    (syringe--popup-raise)
    syringe--popup))

(defun syringe--popup-keep (buffer)
  "Keep BUFFER on the screen, in the popup.
The popup sits beside the window that the cursor is in, so it moves
when the cursor goes to another window.  BUFFER also comes back
after the popup was used for something else."
  (unless (and (syringe--popup-open-p)
               (eq (syringe--popup-buffer) buffer)
               (eq (frame-parameter syringe--popup 'syringe-beside)
                   (frame-selected-window (syringe--main-frame))))
    (syringe--popup-display buffer)))

(defun syringe--popup-enter (popup)
  "Put the cursor into POPUP, the popup, and note where it comes from."
  (unless (syringe--in-popup-p)
    (setq syringe--popup-from (selected-frame)))
  (select-frame-set-input-focus popup)
  ;; If the cursor was in the popup already, this is what makes the
  ;; buffer that the popup shows the current one.
  (select-window (frame-root-window popup)))

(defun syringe--popup-leave ()
  "Take the cursor out of the popup, which stays on the screen.
The cursor goes back to the frame that it came from: the main frame,
or the frame of a thread."
  (when (syringe--in-popup-p)
    (select-frame-set-input-focus
     (if (and (frame-live-p syringe--popup-from)
              (frame-visible-p syringe--popup-from))
         syringe--popup-from
       (frame-parent syringe--popup)))))

(defun syringe--popup-hide ()
  "Take the popup off the screen.
If the cursor is in it, it leaves first; see `syringe--popup-leave'."
  (when (frame-live-p syringe--popup)
    (syringe--popup-leave)
    (syringe--frame-hide syringe--popup)))

(defun syringe--popup-yield ()
  "Close the popup when the minibuffer is entered from outside of it.
What the minibuffer asks for may need the screen: a list to choose
from is shown in a window, which the popup would cover.  The popup
comes back after the command, if point is still on a line with a dot."
  (when (syringe--popup-open-p)
    (if (eq (window-frame (minibuffer-selected-window)) syringe--popup)
        (syringe--popup-fit)
      (syringe--popup-hide)
      (setq syringe--followed nil))))

(add-hook 'minibuffer-setup-hook #'syringe--popup-yield)

(defun syringe--draw-message ()
  "Have Emacs draw what the echo area says while the cursor floats.
This runs after every command.  In a terminal the echo area belongs
to the frame under the one that the cursor is in, and Emacs draws
only the frame of the cursor when nothing else has changed.  What a
command says with `message' is drawn all the same, but not what
Emacs says of an error: without this, a command that refuses in the
popup or in a thread would seem to do nothing."
  (when (and (frame-parent)
             (not (display-graphic-p))
             (current-message))
    (force-window-update (minibuffer-window))))

(add-hook 'post-command-hook #'syringe--draw-message)

(provide 'syringe-popup)
;;; syringe-popup.el ends here
