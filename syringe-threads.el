;;; syringe-threads.el --- Review threads under their lines  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of syringe; see syringe.el.
;;
;; This part draws a review thread, and puts the threads of a pull
;; request under their lines in the diff and in the live code.

;;; Code:

(require 'syringe-core)
(require 'syringe-popup)
(require 'syringe-dots)
(require 'syringe-chat)
(require 'syringe-diff)
(require 'syringe-github)

;; These are defined in parts that are loaded after this one.
(declare-function syringe--insert-view "syringe-view" (typed))
(declare-function syringe-github-quit "syringe-view" ())
(declare-function syringe-github-refresh "syringe-view" ())
(declare-function syringe-github-save "syringe-comments" ())
(declare-function syringe-github-visit "syringe-view" ())

;;;; GitHub: how a thread and the view are drawn

;; A thread is drawn in a buffer of its own, which a small window under
;; the line of the thread shows.  The view of the pull request is one
;; buffer with everything, each thread drawn in the same way.  All of
;; the text is read-only but for the input line of each thread: a
;; prompt, then what you type, up to a line end that cannot be changed.

(defvar-keymap syringe-github-text-map
  :doc "Keys on the text of a thread or of the view that cannot be changed.
On the text that you type, these keys do what they do everywhere."
  "RET" #'syringe-github-visit
  "q" #'syringe-github-quit
  "g" #'syringe-github-refresh)

(defvar-keymap syringe-github-mode-map
  "C-c C-c" #'syringe-github-save
  "<remap> <next-line>" #'syringe-next-line
  "<remap> <previous-line>" #'syringe-previous-line)

(define-derived-mode syringe-github-mode nil "Syringe-GitHub"
  "Major mode for what GitHub says about a pull request.
It is the mode of the window of a thread and of the view of the pull
request.  Type after a prompt and press \\[syringe-github-save] to
save the text as a pending comment; RET starts a new line there.  On
any other text, RET goes to the line of the thread in the code, and
on a link to what the link names."
  (setq-local truncate-lines nil)
  (buffer-enable-undo)
  (add-hook 'after-change-functions
            (lambda (&rest _) (setq syringe--rows nil)) nil t)
  (add-hook 'post-command-hook #'syringe--github-after-command nil t))

(defun syringe--age (time)
  "Return how long ago TIME was, in words such as \"2 days ago\".
TIME is a time as GitHub prints it."
  (let* ((seconds (float-time (time-since (date-to-time time))))
         (count (floor (cond ((< seconds 3600) (/ seconds 60))
                             ((< seconds 86400) (/ seconds 3600))
                             (t (/ seconds 86400)))))
         (unit (cond ((< seconds 3600) "minute")
                     ((< seconds 86400) "hour")
                     (t "day"))))
    (format "%d %s%s ago" count unit (if (= count 1) "" "s"))))

(defun syringe--insert (text &rest properties)
  "Insert TEXT with PROPERTIES as text that cannot be changed."
  (insert (apply #'propertize text
                 'read-only t
                 'front-sticky '(read-only)
                 'keymap syringe-github-text-map
                 properties)))

(defun syringe--thread-face (thread)
  "Return the face that tells the state of THREAD, or nil for an open one."
  (cond ((syringe-thread-resolved thread) 'syringe-thread-resolved)
        ((syringe-thread-outdated thread) 'syringe-thread-outdated)))

(defun syringe--news-face (change)
  "Return the face of the words that tell of CHANGE."
  (if (plist-get change :seen) 'syringe-dim 'syringe-thread-news))

(defconst syringe--html-rules
  `(("<a[ \t\n][^<>]*href=\"\\([^\"]*\\)\"[^<>]*>\\(.*?\\)</a>" . "[\\2](\\1)")
    ("<img[ \t\n][^<>]*alt=\"\\([^\"]*\\)\"[^<>]*>" . "\\1")
    ("<br[ \t]*/?>\n?" . "\n")
    ("</?\\(?:strong\\|b\\)>" . "**")
    ("</?\\(?:em\\|i\\)>" . "*")
    ("</?code>" . "`")
    ("<li\\(?:[ \t\n][^<>]*\\)?>" . "- ")
    ;; Any other <word> is left as it is written: it is more likely
    ;; code than HTML.
    (,(concat "</?"
              (regexp-opt
               '("a" "abbr" "b" "blockquote" "br" "caption" "cite" "code"
                 "dd" "del" "details" "dfn" "div" "dl" "dt" "em" "figcaption"
                 "figure" "h1" "h2" "h3" "h4" "h5" "h6" "hr" "i" "img" "ins"
                 "kbd" "li" "mark" "ol" "p" "picture" "pre" "q" "s" "samp"
                 "small" "source" "span" "strike" "strong" "sub" "summary"
                 "sup" "table" "tbody" "td" "tfoot" "th" "thead" "tr" "tt"
                 "ul" "var" "wbr"))
              "\\(?:[ \t\n][^<>]*\\)?/?>")
     . "")
    ("&nbsp;" . " ")
    ("&lt;" . "<")
    ("&gt;" . ">")
    ("&quot;" . "\"")
    ("&#39;" . "'")
    ("&amp;" . "&")
    ("[ \t]+\n" . "\n")
    ("\n\n\n+" . "\n\n"))
  "What takes the HTML out of the text of a comment, as (REGEXP . REPLACEMENT).
The rules are applied in this order.  What HTML has a mark for in
Markdown becomes that mark, an image becomes its label, and the other
tags go.")

(defun syringe--strip-html (start end)
  "Take the HTML out of the text between START and END, which has no code."
  (save-restriction
    (narrow-to-region start end)
    (pcase-dolist (`(,regexp . ,replacement) syringe--html-rules)
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (replace-match replacement t)))))

(defun syringe--shown-text (text)
  "Return TEXT, the text of a comment as it was written, as it is shown.
A comment on GitHub is Markdown, which may have HTML in it, and the
tools that write comments use a lot of it.  The HTML is taken out and
the Markdown stays as it was written.  Code, which is between
backquotes, is left alone."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    ;; Line ends as some tools write them, and the zero-width spaces
    ;; that they put into the names of files.
    (while (re-search-forward "[\r\u200b]" nil t)
      (replace-match ""))
    (goto-char (point-min))
    (let ((case-fold-search nil)
          (prose (point-min)))
      (while (re-search-forward "<!--\\|`+" nil t)
        (let ((start (match-beginning 0))
              (mark (match-string 0)))
          (cond ((equal mark "<!--")
                 (delete-region start (if (search-forward "-->" nil t)
                                          (point)
                                        (point-max))))
                ;; Backquotes that are not closed are not code.
                ((search-forward mark nil t)
                 (let ((end (point-marker)))
                   (syringe--strip-html prose start)
                   (setq prose (marker-position end))
                   (set-marker end nil)
                   (goto-char prose))))))
      (syringe--strip-html prose (point-max)))
    (string-trim (buffer-string))))

(defun syringe--insert-comment (comment thread change dim)
  "Insert COMMENT: a line with its author, age and state, then its text.
On Swarm the line says also whether the comment is a task, and what
a comment that is in no thread is on or answers.
THREAD is its thread, or nil.  CHANGE is what is news about it, or
nil; the line then says so.  DIM non-nil means to dim a comment
without news."
  (let* ((face (cond ((and dim (not change)) 'syringe-dim)
                     (thread (syringe--thread-face thread))))
         (state (syringe-comment-state comment))
         (properties (list 'syringe-item (syringe-comment-id comment)
                           'syringe-comment comment
                           'syringe-thread thread
                           'syringe-change change)))
    (apply #'syringe--insert
           (concat (propertize (syringe-comment-author comment)
                               'face (list 'syringe-thread-author face))
                   (propertize (format "  %s"
                                       (syringe--age
                                        (syringe-comment-time comment)))
                               'face (or face 'syringe-dim))
                   (pcase state
                     ((or 'nil 'submitted) nil)
                     ;; Where the comment is kept until it is submitted
                     ;; differs, and so does the mark.
                     ('pending
                      (let ((words (syringe--forge 'words)))
                        (propertize (concat "  " (plist-get words :pending))
                                    'face (plist-get words :pending-face))))
                     (_ (propertize (format "  %s" state) 'face face)))
                   (when (memq (syringe-comment-task comment)
                               '(open addressed verified))
                     (propertize (format "  task: %s"
                                         (syringe-comment-task comment))
                                 'face face))
                   (when (syringe-comment-note comment)
                     (propertize (concat "  " (syringe-comment-note comment))
                                 'face (or face 'syringe-dim)))
                   (when change
                     (propertize (concat "  " (syringe--change-label change))
                                 'face (syringe--news-face change)))
                   "\n")
           properties)
    (let ((start (point)))
      (dolist (line (split-string (syringe--shown-text
                                   (syringe-comment-body comment))
                                  "\n"))
        (apply #'syringe--insert
               (propertize (concat "  " line "\n") 'face face)
               properties))
      (syringe--add-links start (point) t))))

(defun syringe--insert-thread (thread dim typed)
  "Insert THREAD: its lines if several, its state, its comments, an input line.
DIM non-nil means to dim the comments without news.  TYPED is what
was typed after the prompts before, as (THREAD-ID . TEXT) pairs; the
text for this thread is put after its prompt again."
  (let* ((id (syringe-thread-id thread))
         (face (syringe--thread-face thread))
         (changes (syringe--thread-changes thread))
         (of (lambda (&rest kinds)
               (seq-find (lambda (change)
                           (memq (plist-get change :kind) kinds))
                         changes)))
         (say (lambda (text change)
                (syringe--insert
                 (propertize (concat text "\n")
                             'face (if change
                                       (syringe--news-face change)
                                     face))
                 'syringe-item id
                 'syringe-thread thread
                 'syringe-change change))))
    (when (syringe-thread-start thread)
      (funcall say (format "about lines %d to %d"
                           (syringe-thread-start thread)
                           (syringe-thread-line thread))
               nil))
    (when (syringe-thread-whole thread)
      (funcall say "about the whole file" nil))
    ;; Swarm does not tell who verified a task; the first comment of
    ;; the thread shows the state of its task.
    (cond ((stringp (syringe-thread-resolved thread))
           (funcall say (format "resolved by %s"
                                (syringe-thread-resolved thread))
                    (funcall of 'resolved)))
          ((funcall of 'reopened)
           (funcall say "reopened" (funcall of 'reopened)))
          ((funcall of 'task)
           (funcall say (syringe--change-label (funcall of 'task))
                    (funcall of 'task))))
    (when-let* ((have (plist-get syringe--pull-request :have))
                ((> (string-to-number (syringe-thread-commit thread)) have)))
      (funcall say (format "on version %s, which you do not have yet"
                           (syringe-thread-commit thread))
               nil))
    (when (syringe-thread-outdated thread)
      (funcall say "outdated" (funcall of 'outdated)))
    (dolist (change changes)
      (when (eq (plist-get change :kind) 'deleted)
        (funcall say (syringe--change-label change) change)))
    (dolist (comment (syringe-thread-comments thread))
      (syringe--insert-comment
       comment thread
       (seq-find (lambda (change)
                   (equal (plist-get change :id) (syringe-comment-id comment)))
                 changes)
       dim))
    (syringe--insert (if (assoc id syringe--editing) "edit> " "> ")
                     'face 'syringe-prompt
                     'rear-nonsticky t
                     'syringe-item id
                     'syringe-thread thread
                     'syringe-input thread)
    (insert (or (cdr (assoc id typed)) ""))
    ;; Not `syringe--insert': text can be typed in front of this line end.
    (insert (propertize "\n" 'read-only t
                        'syringe-item id
                        'syringe-thread thread))))

(defun syringe--input ()
  "Return (THREAD START END) for the text that is typed where point is.
START and END are the ends of the text after the prompt of THREAD.
Return nil if point is not after a prompt."
  (let ((start (point))
        (end (point)))
    (while (and (> start (point-min))
                (not (get-text-property (1- start) 'read-only)))
      (setq start (1- start)))
    (while (and (< end (point-max))
                (not (get-text-property end 'read-only)))
      (setq end (1+ end)))
    (when-let* (((> start (point-min)))
                (thread (get-text-property (1- start) 'syringe-input)))
      (list thread start end))))

(defun syringe--typed ()
  "Return what is typed after the prompts of this buffer.
The value is a list of (THREAD-ID . TEXT)."
  (save-excursion
    (goto-char (point-min))
    (let ((typed nil))
      (while (text-property-search-forward 'syringe-input)
        (pcase-let ((`(,thread ,start ,end) (syringe--input)))
          (unless (= start end)
            (push (cons (syringe-thread-id thread)
                        (buffer-substring-no-properties start end))
                  typed))))
      typed)))

(defun syringe--thread-here ()
  "Return the thread that point is in, or the first one under its line."
  (if (derived-mode-p 'syringe-github-mode)
      (or (get-text-property (pos-bol) 'syringe-thread)
          (car (syringe--input)))
    (car (syringe--threads-at-line))))

(defun syringe--place-at (position)
  "Return what tells POSITION of this buffer apart when it is drawn again.
That is (THREAD-ID . OFFSET) in the text that is typed for a thread,
and else (ITEM LINE . COLUMN): the comment or thread that the line
belongs to, the number of the line among its lines, and the column."
  (save-excursion
    (goto-char position)
    (pcase (syringe--input)
      (`(,thread ,start ,_)
       (cons (syringe-thread-id thread) (- position start)))
      (_ (let ((item (get-text-property (pos-bol) 'syringe-item))
               (column (current-column))
               (line 0))
           (while (and (not (bobp))
                       (equal item (get-text-property (pos-bol 0)
                                                      'syringe-item)))
             (forward-line -1)
             (setq line (1+ line)))
           (cons item (cons line column)))))))

(defun syringe--position-of (place)
  "Return the position of this buffer that PLACE tells; see `syringe--place-at'.
If what PLACE names is gone, return the start of the buffer."
  (save-excursion
    (goto-char (point-min))
    (pcase place
      (`(,item ,line . ,column)
       (when-let* ((match (text-property-search-forward 'syringe-item item t)))
         (goto-char (prop-match-beginning match))
         (forward-line line)
         (move-to-column column)))
      (`(,id . ,offset)
       (while (and (text-property-search-forward 'syringe-input)
                   (not (equal id (syringe-thread-id
                                   (car (syringe--input)))))))
       (goto-char (min (+ (point) offset)
                       (or (nth 2 (syringe--input)) (point))))))
    (point)))

(defun syringe--redraw ()
  "Draw this buffer, a thread or the view, afresh.
What is typed after the prompts stays, and so does the place of point
in the buffer and in every window that shows it."
  (let ((typed (syringe--typed))
        (place (syringe--place-at (point)))
        (places (mapcar (lambda (window)
                          (cons window
                                (syringe--place-at (window-point window))))
                        (get-buffer-window-list nil nil t)))
        (inhibit-read-only t))
    (mapc #'delete-overlay (syringe--dots))
    (erase-buffer)
    (if syringe--thread
        (syringe--insert-thread syringe--thread nil typed)
      (syringe--insert-view typed))
    (goto-char (syringe--position-of place))
    (pcase-dolist (`(,window . ,place) places)
      (set-window-point window (syringe--position-of place)))
    (dolist (conversation syringe--conversations)
      (when-let* ((item (syringe-conversation-item conversation))
                  (position (syringe--item-line
                             item
                             (syringe-conversation-item-text conversation))))
        (syringe--make-dot conversation (current-buffer) position)))
    (syringe--sync)))

(defun syringe--github-after-command ()
  "Follow point in a thread or in the view; this runs after every command.
Point does not stay on a prompt, where nothing can be typed: it goes
to the text after the prompt.  The change that point has come to, if
any, is noted as seen."
  ;; An error here would make Emacs drop this function from the hook.
  (with-demoted-errors "Syringe: %S"
    (when (get-text-property (point) 'syringe-input)
      (goto-char (next-single-property-change (point) 'syringe-input)))
    (syringe--see-at-point)))

(defun syringe--dim (start end)
  "Dim the text between START and END.  A link in it still looks like one."
  (put-text-property start end 'face 'syringe-dim)
  (let ((button (next-button start t)))
    (while (and button (< (button-start button) end))
      (put-text-property (button-start button) (button-end button)
                         'face '(syringe-link syringe-dim))
      (setq button (next-button (button-end button) t)))))

(defun syringe--see-at-point ()
  "Note that you have seen the change that point is on, if any.
What tells of the change is dimmed, wherever it is drawn."
  (when-let* ((change (get-text-property (point) 'syringe-change))
              ((not (plist-get change :seen))))
    (syringe--see change)
    (dolist (buffer (syringe--github-buffers))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-min))
          (let ((inhibit-read-only t)
                (match nil))
            (while (setq match (text-property-search-forward
                                'syringe-change change #'eq))
              (syringe--dim (prop-match-beginning match)
                            (prop-match-end match)))))))
    (syringe--show-status)
    (syringe--save-soon)))

;;;; GitHub: threads under their lines

;; In the diff and in the live code a thread sits under its line.  The
;; text of a file cannot hold the thread, and text that is only drawn
;; cannot take the cursor.  So blank lines are drawn under the line,
;; and a small frame is kept exactly over them: a child of the main
;; frame, as the popup is, that shows the buffer of the thread.  A
;; folded thread needs no frame; its one line is drawn.

(defvar syringe--thread-frames nil
  "The frames that show threads.
A frame that is in use names its thread and the window that the
thread is under in its parameters `syringe-thread' and `syringe-window'.")

(defun syringe--thread-overlays (&optional start end)
  "Return the overlays of the current buffer that hold threads, from the top.
Each holds the threads under one line, in its property `syringe-threads'.
With START and END, return only those that have text between the two."
  (sort (seq-filter (lambda (overlay) (overlay-get overlay 'syringe-threads))
                    (overlays-in (or start (point-min)) (or end (point-max))))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun syringe--threads-at-line ()
  "Return the threads under the current line, the one started first first."
  (seq-some (lambda (overlay) (overlay-get overlay 'syringe-threads))
            (overlays-in (pos-bol) (pos-bol 2))))

(defun syringe--thread-position (thread)
  "Return where the line of THREAD starts in the current buffer, or nil.
The current buffer is the diff or visits a file of the review.  The
line is found by how it reads, as a dot finds its line: the thread
may have been started on another commit than the one that is checked
out.  The diff has the line only if it shows that very line of the
file, not one that reads the same; a removed line, which no file has,
is found in the diff by how it reads alone, and so is the line of an
outdated thread that the code has lost: the thread then sits under
the removed line, next to what came in its place.  A thread about a
whole file sits under the first line of the file, and in the diff
under the line that names the file."
  (let* ((path (syringe-thread-path thread))
         (text (syringe-thread-text thread))
         (left (eq (syringe-thread-side thread) 'left))
         (line (and text (syringe--thread-memory thread))))
    (cond ((derived-mode-p 'syringe-diff-mode)
           (cond ((null text)
                  (save-excursion
                    (goto-char (point-min))
                    (and (re-search-forward
                          (format "^\\+\\+\\+ b/%s$" (regexp-quote path))
                          nil t)
                         (pos-bol))))
                 ((or left (syringe-thread-outdated thread))
                  (or (and (not left) (syringe--diff-find-code-line line))
                      (syringe--diff-find path text t
                                          (syringe-thread-line thread))))
                 (t (syringe--diff-find-code-line line))))
          ((or left
               (not (equal path (file-relative-name buffer-file-name
                                                    syringe--root))))
           nil)
          ((null text) (point-min))
          (t (when-let* ((index (syringe--find-code-line line
                                                         (syringe--lines))))
               (syringe--line-start index))))))

(defvar-keymap syringe-thread-lines-mode-map
  "<remap> <next-line>" #'syringe-next-line
  "<remap> <previous-line>" #'syringe-previous-line)

(define-minor-mode syringe-thread-lines-mode
  "Minor mode of a buffer that has threads of a pull request under its lines.
In it the keys that move the cursor up and down by a line take it
through the threads; see `syringe-next-line'.  Syringe turns this
mode on and off by itself, as threads come under the lines of a
buffer and go."
  :lighter nil)

(defun syringe--put-threads ()
  "Put the threads of the pull request under their lines in this buffer.
The current buffer is the diff or visits a file of the review."
  (mapc #'delete-overlay (syringe--thread-overlays))
  (syringe--reading-once
    (dolist (thread (syringe--threads))
      (when-let* ((position (syringe--thread-position thread)))
        (save-excursion
          (goto-char position)
          (let ((overlay (or (seq-find (lambda (overlay)
                                         (overlay-get overlay
                                                      'syringe-threads))
                                       (overlays-in (pos-bol) (pos-bol 2)))
                             (make-overlay (pos-bol) (pos-bol 2) nil t nil))))
            (overlay-put overlay 'evaporate t)
            (overlay-put overlay 'syringe-threads
                         (append (overlay-get overlay 'syringe-threads)
                                 (list thread))))))))
  (let ((threads (and (syringe--thread-overlays) t)))
    (unless (eq threads syringe-thread-lines-mode)
      (syringe-thread-lines-mode (if threads 1 -1)))))

(defun syringe--put-all-threads ()
  "Put the threads under their lines in the diff and in every open file."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or (equal (buffer-name) syringe--diff-buffer)
                (syringe--in-review-p))
        (syringe--put-threads)))))

(defvar syringe--thread-buffers (make-hash-table :test #'equal)
  "The buffers that show threads, by the id of the thread.")

(defun syringe--thread-buffer (thread)
  "Return the buffer that shows THREAD, creating it if needed."
  ;; The threads are arranged after every command, and that asks for
  ;; the buffer of each thread many times.  Going through all buffers
  ;; for each made every key slow once Emacs had a hundred of them.  A
  ;; thread is found by its id: loading the pull request again makes
  ;; the threads anew, and their buffers are kept.
  (let ((buffer (gethash (syringe-thread-id thread) syringe--thread-buffers)))
    (if (buffer-live-p buffer)
        buffer
      (with-current-buffer (generate-new-buffer
                            (format " *syringe-thread %s*"
                                    (syringe--thread-title thread)))
        (syringe-github-mode)
        (setq syringe--thread thread
              mode-line-format nil
              ;; A window system marks where point is in every window
              ;; that the cursor is not in, so in every thread on the
              ;; screen.  A terminal shows the cursor alone.
              cursor-in-non-selected-windows nil)
        (puthash (syringe-thread-id thread) (current-buffer)
                 syringe--thread-buffers)
        (syringe--redraw)
        (current-buffer)))))

(defun syringe--make-thread-frame ()
  "Return a new frame for a thread, which is not on the screen yet.
The frame is its text and its border and nothing else, so that it
can be counted in columns and lines on a window system as in a
terminal, and fits the room that is drawn for it."
  (let ((frame (syringe--make-child-frame
                (syringe--main-frame)
                ;; A window system gives a frame these by itself.
                '((left-fringe . 0)
                  (right-fringe . 0)
                  (vertical-scroll-bars . nil)
                  (horizontal-scroll-bars . nil)))))
    ;; A terminal draws the border with letters, in the face `border'.
    ;; A window system draws a line, which it fills with the background
    ;; of another face; that face has none, and the line would not
    ;; show.  It gets the color that a terminal draws the border in.
    (when (display-graphic-p frame)
      (set-face-attribute 'child-frame-border frame :background
                          (face-attribute 'border :foreground frame
                                          'default)))
    frame))

(defun syringe--free-thread-frame (&optional taken)
  "Return a frame for a thread that is not among the frames TAKEN.
Prefer one that is not on the screen, and make one if there is none."
  (let ((free (seq-remove (lambda (frame) (memq frame taken))
                          syringe--thread-frames)))
    (or (seq-find (lambda (frame) (not (frame-visible-p frame))) free)
        (car free)
        (car (push (syringe--make-thread-frame) syringe--thread-frames)))))

(defun syringe--thread-rows (thread width)
  "Return how many lines THREAD takes in a frame that is WIDTH columns wide."
  (with-current-buffer (syringe--thread-buffer thread)
    ;; Lines are counted as a window shows them, so in a frame that shows
    ;; the thread in the width.  A terminal draws the whole screen again
    ;; when a frame changes its size, also one that is not on the screen.
    ;; A thread under a line of the diff and of a file is asked for the
    ;; widths of both windows after every command, and while it is typed
    ;; in, its lines are counted again after every key.  So each width
    ;; is counted once, and in a frame of the thread that has the width
    ;; if there is one: nothing changes there.  Only for a width that no
    ;; frame of the thread has is a frame that is not on the screen made
    ;; to show it, because the cursor may be in one that is.  The frame
    ;; of another thread would not do even with the width: a thread with
    ;; a dot has a margin, and the window of another would not have it.
    (or (alist-get width syringe--rows)
        (let ((frame (seq-find
                      (lambda (frame)
                        (and (frame-live-p frame)
                             (eq (window-buffer (frame-root-window frame))
                                 (current-buffer))
                             (= (frame-width frame) width)))
                      syringe--thread-frames)))
          (unless frame
            (setq frame (syringe--free-thread-frame
                         (seq-filter #'frame-visible-p
                                     syringe--thread-frames)))
            (set-frame-width frame width)
            (syringe--frame-show frame (current-buffer)))
          (setf (alist-get width syringe--rows)
                (count-screen-lines nil nil nil
                                    (frame-root-window frame)))))))

(defun syringe--thread-width (window)
  "Return how many columns the frame of a thread is wide under a line of WINDOW.
That leaves a column on each side of it, for the border of the frame."
  (- (window-body-width window) 2))

(defun syringe--thread-height (thread window)
  "Return how many lines the frame of THREAD is high under a line of WINDOW.
That is as many as the thread takes, and at most what leaves WINDOW a
line of code and the border of the frame."
  (min (- (window-body-height window) 3)
       (syringe--thread-rows thread (syringe--thread-width window))))

(defun syringe--folded-line (thread)
  "Return the line that shows THREAD while it is folded.
It has who started the thread, its state, how many comments it has
and how the first one begins, and a dot if a conversation with the
robot is about one of its comments."
  (let* ((comments (syringe-thread-comments thread))
         (ids (cons (syringe-thread-id thread)
                    (mapcar #'syringe-comment-id comments)))
         (dotted (seq-find (lambda (conversation)
                             (member (syringe-conversation-item conversation)
                                     ids))
                           syringe--conversations)))
    (concat
     (if dotted
         (propertize "● " 'face (syringe--dot-face dotted))
       "  ")
     (propertize
      (format "▸ %s  %s  %d comment%s  %s"
              (if comments (syringe-comment-author (car comments)) "you")
              (or (syringe--thread-state thread) "open")
              (length comments)
              (if (= (length comments) 1) "" "s")
              (string-replace
               "\n" " " (if comments
                            (syringe--shown-text
                             (syringe-comment-body (car comments)))
                          "")))
      'face (or (syringe--thread-face thread) 'syringe-dim)))))

(defun syringe--folded-room (thread window)
  "Return what is drawn for THREAD, which is folded, under a line of WINDOW.
That is its line, as long as a line of WINDOW can be, and a line end.
All of it has the background of a folded thread, to tell it from
the code."
  (let ((room (concat (truncate-string-to-width
                       (syringe--folded-line thread)
                       (window-max-chars-per-line window) nil ?\s t)
                      "\n")))
    (add-face-text-property 0 (length room) 'syringe-thread-folded t room)
    room))

(defun syringe--thread-line-count (thread)
  "Return how many lines the text of THREAD has.
A line that is too long for the frame of the thread counts once, as
it does for the line numbers of a window."
  (with-current-buffer (syringe--thread-buffer thread)
    (count-lines (point-min) (point-max))))

(defun syringe--number-threads (windows)
  "Number the lines of the threads under the lines that WINDOWS show.
The numbers are the ones that `syringe-goto-relative-line' takes after
the dot: they start at 1 under each line of the code, and with several
threads under one line they go on from one thread to the next.  A
thread shows them if a window that it is under shows line numbers."
  (let ((wanted nil))
    ;; A thread may be under a line of two of WINDOWS: one of the diff
    ;; and one of a file.  The window that shows line numbers tells.
    (dolist (window windows)
      (with-current-buffer (window-buffer window)
        (let ((shown (and display-line-numbers t)))
          (dolist (overlay (syringe--thread-overlays))
            (let ((above 0))
              (dolist (thread (seq-remove
                               #'syringe--folded-p
                               (overlay-get overlay 'syringe-threads)))
                (let ((lines (syringe--thread-line-count thread))
                      (known (assq thread wanted)))
                  (cond ((null known)
                         (push (list thread shown above lines) wanted))
                        ((and shown (not (nth 1 known)))
                         (setcdr known (list shown above lines))))
                  (setq above (+ above lines)))))))))
    (pcase-dolist (`(,thread ,shown ,above ,lines) wanted)
      ;; The width is said outright: Emacs would tell it from the
      ;; numbers that a window happens to show.
      (let ((width (and shown
                        (max 2 (length (number-to-string (+ above lines)))))))
        (with-current-buffer (syringe--thread-buffer thread)
          (unless (and (eq display-line-numbers shown)
                       (eql display-line-numbers-offset above)
                       (eql display-line-numbers-width width))
            (setq display-line-numbers shown
                  display-line-numbers-offset above
                  display-line-numbers-width width
                  ;; The numbers take columns from the text.
                  syringe--rows nil)))))))

(defun syringe--lay-out-threads (window)
  "Draw the room for the threads under the lines of WINDOW's buffer.
A folded thread gets one line, which shows it.  Any other thread gets
blank lines: as many as its frame is high, and one above and one
below for the border of the frame."
  (with-current-buffer (window-buffer window)
    (dolist (overlay (syringe--thread-overlays))
      (let ((room (concat
                   ;; The room starts on a line of its own, also under a
                   ;; last line that has no line end.
                   (and (= (overlay-end overlay) (point-max))
                        (not (eq (char-before (point-max)) ?\n))
                        "\n")
                   (mapconcat
                    (lambda (thread)
                      (if (syringe--folded-p thread)
                          (syringe--folded-room thread window)
                        (make-string (+ 2 (syringe--thread-height thread
                                                                  window))
                                     ?\n)))
                    (overlay-get overlay 'syringe-threads)))))
        (unless (equal-including-properties
                 room (overlay-get overlay 'after-string))
          (overlay-put overlay 'after-string room))))))

(defun syringe--window-row (position window)
  "Return the line of the text of WINDOW that shows POSITION, or nil.
The first line of the text is line 0.  Return nil if WINDOW does not
show POSITION."
  ;; Emacs says where a position is on the screen in pixels, counted
  ;; from the top of the window: what the window has above its text, a
  ;; header line or a tab line, is in that count.  A terminal has one
  ;; pixel to a line, a window system as many as a line is high.
  (when-let* ((place (pos-visible-in-window-p position window t)))
    (/ (- (nth 1 place)
          (- (nth 1 (window-body-pixel-edges window))
             (nth 1 (window-pixel-edges window))))
       (window-default-line-height window))))

(defun syringe--wanted-thread-frames (window)
  "Return the frames that the threads under the lines of WINDOW need now.
Each is (THREAD WINDOW LEFT TOP WIDTH HEIGHT WHOLE): where the text
of the frame starts, in pixels of the main frame, and how many
columns and lines the frame has.  In a terminal a letter is one
pixel wide and high.  WHOLE is non-nil if the frame shows all of the
thread: a thread near the bottom of WINDOW gets only the lines that
are left there, and none if not even one is left."
  (pcase-let* ((`(,left ,top . ,_) (window-body-pixel-edges window))
               (lines (window-body-height window))
               (line-height (window-default-line-height window))
               (wanted nil))
    (with-current-buffer (window-buffer window)
      ;; This runs after every command.  To say where a line below the
      ;; window is, Emacs lays out the window all the way down, and a
      ;; long diff has many lines with threads there.  A thread has a
      ;; frame only if the window shows its line or the line after its
      ;; room, so only the lines with threads from the line above the
      ;; window to its end are asked about.
      (dolist (overlay (syringe--thread-overlays
                        (max (point-min) (1- (window-start window)))
                        (min (point-max) (1+ (window-end window t)))))
        (let* ((room (overlay-get overlay 'after-string))
               (below (syringe--window-row (overlay-end overlay) window))
               (line (syringe--window-row (overlay-start overlay) window))
               ;; The first line of the room, counted from the first
               ;; line of text of the window.  It is told by the line
               ;; above the room.  The line below tells it only if that
               ;; line is out of sight: when the room runs out of the
               ;; window, Emacs says that the line below is on the last
               ;; line.
               (row (cond (line (+ line
                                   (max 1 (count-screen-lines
                                           (overlay-start overlay)
                                           (save-excursion
                                             (goto-char
                                              (overlay-start overlay))
                                             (pos-eol))
                                           nil window))))
                          (below (- below
                                    (seq-count (lambda (char) (eq char ?\n))
                                               room))))))
          (when row
            (dolist (thread (overlay-get overlay 'syringe-threads))
              (if (syringe--folded-p thread)
                  (setq row (1+ row))
                (let* ((height (syringe--thread-height thread window))
                       (shown (min height (- lines row 2))))
                  (when (and (>= row 0) (> shown 0))
                    ;; The text starts a column and a line into the
                    ;; room, which leaves the border its place.
                    (push (list thread window
                                (+ left (frame-char-width
                                         (window-frame window)))
                                (+ top (* (1+ row) line-height))
                                (syringe--thread-width window)
                                shown (= shown height))
                          wanted))
                  (setq row (+ row height 2)))))))))
    wanted))

(defun syringe--place-thread-frames ()
  "Put a frame over the room of every unfolded thread that is on the screen.
A frame that shows a thread already stays with it.  The frames that
are not needed are taken off the screen; if the cursor is in one, it
goes back to the main frame."
  (let* ((main (syringe--main-frame))
         (wanted (mapcan #'syringe--wanted-thread-frames
                         (window-list main 'no-minibuffer)))
         (shows (lambda (frame want)
                  (and (equal (frame-parameter frame 'syringe-thread)
                              (syringe-thread-id (car want)))
                       (eq (frame-parameter frame 'syringe-window)
                           (nth 1 want)))))
         (taken (seq-filter (lambda (frame)
                              (seq-some (lambda (want)
                                          (funcall shows frame want))
                                        wanted))
                            syringe--thread-frames)))
    (pcase-dolist (`(,thread ,window ,left ,top ,width ,height ,whole) wanted)
      (let* ((want (list thread window))
             (frame (or (seq-find (lambda (frame) (funcall shows frame want))
                                  taken)
                        (car (push (syringe--free-thread-frame taken) taken))))
             (border (syringe--border-inside frame))
             (x (- left border))
             (y (- top border)))
        (syringe--frame-show frame (syringe--thread-buffer thread))
        (cond ((not (and (= width (frame-width frame))
                         (= height (frame-height frame))))
               (modify-frame-parameters frame `((left . ,x)
                                                (top . ,y)
                                                (width . ,width)
                                                (height . ,height))))
              ;; A frame moves whenever the lines above it do, so with
              ;; every line that its window scrolls.  A terminal draws
              ;; the whole screen again when a frame gets a new place
              ;; through its parameters.  Moved like this, the frame
              ;; costs only what has changed on the screen, but Emacs
              ;; has to be told to look at it.
              ((not (equal (cons x y) (frame-position frame)))
               (set-frame-position frame x y)
               (force-window-update (frame-root-window frame))))
        (set-frame-parameter frame 'syringe-thread (syringe-thread-id thread))
        (set-frame-parameter frame 'syringe-window window)
        ;; This runs after every command, and mostly the frame shows
        ;; its thread from the top already.  Emacs draws a window anew
        ;; when it is told where to start, whatever it is told.
        (when (and whole (/= (window-start (frame-root-window frame)) 1))
          (set-window-start (frame-root-window frame) 1))
        (make-frame-visible frame)))
    (dolist (frame syringe--thread-frames)
      (unless (memq frame taken)
        (when (eq frame (selected-frame))
          (select-frame-set-input-focus main))
        (set-frame-parameter frame 'syringe-thread nil)
        (syringe--frame-hide frame)))
    ;; A frame that is put on the screen goes over the others.
    (when (syringe--popup-open-p)
      (syringe--popup-raise))))

(defun syringe--arrange-threads ()
  "Bring what shows the threads under their lines in line with the windows.
This runs after every command.  The room is drawn first and the
windows are shown, because only then is it known where the room is;
then the frames are put over it.  While the minibuffer is in use no
frame is on the screen: what the minibuffer shows may need the place."
  ;; An error here would make Emacs drop this function from the hook.
  (with-demoted-errors "Syringe: %S"
    (let* ((main (syringe--main-frame))
           (windows (seq-filter (lambda (window)
                                  (with-current-buffer (window-buffer window)
                                    (syringe--thread-overlays)))
                                (window-list main 'no-minibuffer))))
      (setq syringe--thread-frames
            (seq-filter (lambda (frame)
                          (and (frame-live-p frame)
                               (or (eq (frame-parent frame) main)
                                   (ignore (delete-frame frame)))))
                        syringe--thread-frames))
      (cond ((active-minibuffer-window)
             (mapc #'syringe--frame-hide syringe--thread-frames))
            (windows
             (syringe--number-threads windows)
             (mapc #'syringe--lay-out-threads windows)
             (redisplay)
             (syringe--place-thread-frames))
            ;; No window shows a thread any more.
            (syringe--thread-frames
             (syringe--place-thread-frames))))))

(add-hook 'post-command-hook #'syringe--arrange-threads)

(add-hook 'minibuffer-setup-hook #'syringe--arrange-threads)

(defun syringe--go-to-input (thread)
  "Move point to the end of what is typed for THREAD in this buffer."
  (goto-char (syringe--position-of (cons (syringe-thread-id thread) 0)))
  (goto-char (nth 2 (syringe--input))))

(defun syringe--scroll-room-in (window rows)
  "Scroll WINDOW until it shows ROWS lines of room under the line of point.
WINDOW is the selected one.  It is scrolled by whole lines of its
buffer and by as few as it takes, and at most until the line of point
is its first line."
  ;; `recenter' is of no use here: it counts back from point, and that
  ;; count leaves out the room of the threads further up.  What a
  ;; window shows from a given start is counted right.
  (let* ((height (window-body-height window))
         (line (pos-bol))
         (end (pos-eol))
         (start (window-start window)))
    (while (and (< start line)
                (let ((row (syringe--window-row end window)))
                  (or (null row)
                      (> (+ row 1 rows) height))))
      (setq start (save-excursion
                    (goto-char start)
                    (forward-line 1)
                    (point)))
      (set-window-start window start))))

(defun syringe--enter-thread (thread &optional edge)
  "Put the cursor into the frame of THREAD, which is under the current line.
A folded thread is unfolded first.  A thread that the window does not
show all of is scrolled into it.  The cursor goes to the first news
of the thread that you have not seen, or else to its input line.
With EDGE `top' it goes to the first line of the thread instead, with
EDGE `bottom' to the last, and with a number to the line of the
thread that has the number, counted from 1."
  (let ((id (syringe-thread-id thread))
        (window (selected-window)))
    (when (syringe--folded-p thread)
      (setf (alist-get id syringe--folds nil nil #'equal) nil)
      (syringe--save-soon))
    (let* ((shown (lambda ()
                    (syringe--arrange-threads)
                    (seq-find (lambda (frame)
                                (and (frame-visible-p frame)
                                     (equal id (frame-parameter
                                                frame 'syringe-thread))
                                     (eq window (frame-parameter
                                                 frame 'syringe-window))))
                              syringe--thread-frames)))
           (frame (funcall shown)))
      (unless (and frame
                   (= (frame-height frame)
                      (syringe--thread-height thread window)))
        ;; The thread is below the end of the window, or a part of it
        ;; is.  Bring in the room of the threads under this line, down
        ;; to this one.
        (syringe--scroll-room-in
         window
         (cl-loop for other in (syringe--threads-at-line)
                  sum (if (syringe--folded-p other)
                          1
                        (+ 2 (syringe--thread-height other window)))
                  until (eq other thread)))
        (setq frame (or (funcall shown)
                        (user-error "This window has no room for the thread"))))
      (select-frame-set-input-focus frame)
      (select-window (frame-root-window frame))
      (goto-char (point-min))
      (pcase edge
        ('top nil)
        ;; The line end after the input line is the end of the buffer.
        ('bottom (goto-char (max (point-min) (1- (point-max)))))
        ((pred integerp) (forward-line (1- edge)))
        (_ (if-let* ((news (text-property-search-forward
                            'syringe-change nil
                            (lambda (_ change)
                              (and change (not (plist-get change :seen)))))))
               (goto-char (prop-match-beginning news))
             (syringe--go-to-input thread))))
      (syringe--see-at-point))))

(defun syringe--leave-thread ()
  "Take the cursor out of the frame of a thread, back to the line above it.
A draft that nothing was typed for is given up."
  (let ((thread syringe--thread))
    (select-frame-set-input-focus (frame-parent))
    (when (and (syringe--draft-p thread)
               (not (syringe--typed-for thread)))
      (setq syringe--drafts (delq thread syringe--drafts))
      (syringe--github-show))))

(defun syringe--typed-for (thread)
  "Return what is typed for THREAD in the buffer of its frame, or nil."
  (cdr (assoc (syringe-thread-id thread)
              (with-current-buffer (syringe--thread-buffer thread)
                (syringe--typed)))))

(defun syringe-open-thread ()
  "Go into the thread under the current line, or come back from a thread.
In the diff or in a file, put the cursor into the small window that
shows the thread under the line; there it moves as in any buffer, and
a dot can sit on any comment.  With several threads under the line,
go into the first one; `syringe-next-thread' goes on to the others
from there.  In a thread, go back to the line that it is under."
  (interactive)
  (cond (syringe--thread
         (syringe--leave-thread))
        ((derived-mode-p 'syringe-github-mode)
         (user-error "In the view, RET goes to the code of a thread"))
        (t
         (syringe--enter-thread
          (or (car (syringe--threads-at-line))
              (user-error "There is no thread under this line"))))))

;; The room of a thread is only drawn, so a move by a line goes from
;; the line above it to the line below it.  The next commands stand in
;; for `next-line' and `previous-line' and take the cursor through the
;; frame that is over the room, as if the thread were lines of the
;; buffer.

(defun syringe--unfolded-threads-at-line ()
  "Return the threads under the current line that are not folded."
  (seq-remove #'syringe--folded-p (syringe--threads-at-line)))

(defun syringe--goal-column ()
  "Return the column that the cursor keeps to while it moves up and down.
It is counted in the line as the window shows it.  A run of moves up
and down keeps to the column that it started in, as with `next-line',
also over the edge of a thread."
  (unless (memq last-command '(next-line previous-line))
    (let ((column (- (current-column)
                     (save-excursion
                       (vertical-motion 0)
                       (current-column)))))
      (setq temporary-goal-column (if line-move-visual
                                      (cons (float column) (window-hscroll))
                                    column))))
  (truncate (if (consp temporary-goal-column)
                (car temporary-goal-column)
              temporary-goal-column)))

(defun syringe--to-column (column)
  "Move point to COLUMN of the line that it is on, as the window shows the line."
  (vertical-motion 0)
  (move-to-column (+ (current-column) column)))

(defun syringe--at-thread-edge-p (down)
  "Return non-nil if point is on the last line of this thread, as it is drawn.
With DOWN nil, return non-nil if it is on the first one."
  (save-excursion
    (if down
        ;; The line end after the input line is the end of the buffer.
        (or (zerop (vertical-motion 1)) (eobp))
      (zerop (vertical-motion -1)))))

(defun syringe--step-into (threads edge column)
  "Put the cursor into the first of THREADS that the window has room for.
THREADS are under the current line.  The cursor goes to the first
line of the thread if EDGE is `top' and to the last if it is `bottom',
and there to COLUMN.  Return non-nil if it has gone into a thread."
  (seq-some (lambda (thread)
              (condition-case nil
                  (progn
                    (syringe--enter-thread thread edge)
                    (syringe--to-column column)
                    t)
                (user-error nil)))
            threads))

(defun syringe--step-out-of-thread (down column)
  "Take the cursor out of this thread: past its last line, or its first.
DOWN non-nil means past the last one.  The cursor goes into the next
thread under the same line that is not folded, or into the one
before.  If there is none it goes into the code, to COLUMN of the
line below the threads or of the line that they are under."
  (let* ((thread syringe--thread)
         (window (frame-parameter (selected-frame) 'syringe-window))
         ;; This comes first: leaving a draft that nothing was typed
         ;; for removes it.
         (beside (with-current-buffer (window-buffer window)
                   (save-excursion
                     (goto-char (window-point window))
                     (syringe--unfolded-threads-at-line))))
         (rest (cdr (memq thread (if down beside (reverse beside))))))
    (syringe--leave-thread)
    (unless (syringe--step-into rest (if down 'top 'bottom) column)
      (if down
          (forward-line 1)
        (end-of-line))
      (syringe--to-column column))))

(defun syringe--step-over-edge (down)
  "Take the cursor over the edge of a thread, one line DOWN or up.
That is from the code into a thread, from a thread into another one
under the same line, or from a thread into the code.  Return nil,
and do nothing, if the next line in that direction is no such edge."
  (cond
   (syringe--thread
    (when (syringe--at-thread-edge-p down)
      (syringe--step-out-of-thread down (syringe--goal-column))
      t))
   ;; The view has its threads in its text.
   ((derived-mode-p 'syringe-github-mode) nil)
   (down
    (when-let* (((let ((end (pos-eol)))
                   ;; On the last line that the screen shows of this one.
                   (save-excursion
                     (or (zerop (vertical-motion 1)) (> (point) end)))))
                (threads (syringe--unfolded-threads-at-line)))
      (syringe--step-into threads 'top (syringe--goal-column))))
   (t
    (when-let* (((let ((start (pos-bol)))
                   ;; On the first line that the screen shows of this one.
                   (save-excursion
                     (vertical-motion 0)
                     (= (point) start))))
                (threads (save-excursion
                           (and (zerop (forward-line -1))
                                (syringe--unfolded-threads-at-line)))))
      (let ((column (syringe--goal-column))
            (from (point)))
        ;; While the cursor is in a thread, point stays on the line
        ;; that the thread is under.
        (forward-line -1)
        (end-of-line)
        (syringe--to-column column)
        (or (syringe--step-into (reverse threads) 'bottom column)
            (progn
              (goto-char from)
              nil)))))))

(defun syringe--step-line (down)
  "Move the cursor one line DOWN or up, through the threads on the way.
See `syringe-next-line'."
  ;; The next move up or down keeps to the column of this one.
  (setq this-command (if down 'next-line 'previous-line))
  (unless (and (not current-prefix-arg)
               (not this-command-keys-shift-translated)
               (not (region-active-p))
               (syringe--step-over-edge down))
    (call-interactively this-command)))

(defun syringe-next-line ()
  "Move the cursor down one line, through the threads of the pull request.
This stands in for `next-line', on the keys of that command, in a
buffer with threads under its lines and in a thread.  From the line
that a thread is under, the cursor goes into the thread, to its first
line.  From the last line of a thread it goes into the next thread
under the same line, or else to the code below.  A folded thread is
passed over.

With a prefix argument, and while the region is active, the cursor
moves as `next-line' moves it: it does not go into a thread."
  (interactive)
  (syringe--step-line t))

(defun syringe-previous-line ()
  "Move the cursor up one line, through the threads of the pull request.
From the line below a thread the cursor goes into the thread, to its
last line, and from the first line of a thread to the thread above it
or to the line that the threads are under.  See `syringe-next-line'."
  (interactive)
  (syringe--step-line nil))

;; A relative line number takes the cursor to a line of the code that
;; is in sight.  The lines of a thread are no lines of the code, so
;; the code cannot number them.  They have numbers of their own, and a
;; number in two parts names one of them: the line of the code, a dot,
;; the line of the thread.

(defun syringe--numbered-line (number)
  "Return (THREAD . LINE) for line NUMBER of the threads under the current line.
The lines are counted as `syringe--number-threads' numbers them.
Return nil if the threads under the line have no such line."
  (let ((left number))
    (and (> number 0)
         (seq-some (lambda (thread)
                     (let ((lines (syringe--thread-line-count thread)))
                       (if (<= left lines)
                           (cons thread left)
                         (setq left (- left lines))
                         nil)))
                   (syringe--unfolded-threads-at-line)))))

(defun syringe--relative-line (text)
  "Return (LINES . PART) for TEXT, a relative line number as it is typed.
LINES is the number before the dot, 0 if there is none.  PART is the
number after the dot, and nil if TEXT has no dot."
  (unless (string-match (rx bos (* blank)
                            (group (? (any "+-")) (* digit))
                            (? "." (group (+ digit)))
                            (* blank) eos)
                        text)
    (user-error "Not a relative line number: %s" text))
  (let ((lines (match-string 1 text))
        (part (match-string 2 text)))
    (unless (or part (string-match-p "[0-9]" lines))
      (user-error "Not a relative line number: %s" text))
    (cons (string-to-number lines)
          (and part (string-to-number part)))))

(defun syringe-goto-relative-line (number)
  "Go to the line that is NUMBER lines away; it may be a line of a thread.
NUMBER is read as text.  A plain number moves by so many lines of the
code, down, or up with a minus sign, as `forward-line' does and as
the relative line numbers of the window count: the lines of the
threads on the way do not count.

A number with a dot names a line of a thread.  \"3.2\" is the second
line of the thread under the line of the code that is three lines
down, and \".2\" is the second line of the thread under the current
line.  The lines of a thread are numbered from 1.  With several
threads under one line the numbers go on from one thread to the next.
A thread shows these numbers if the window of the code shows line
numbers.  A folded thread has no lines.

In a thread, the lines of the code are counted from the line that the
thread is under; the window of the code numbers them so while the
cursor is in the thread.  So there a plain number leaves the thread
for the code, and \".2\" goes to the second line of the threads under
the same line."
  (interactive "sRelative line number: ")
  (pcase-let* ((`(,lines . ,part) (syringe--relative-line number))
               (thread syringe--thread)
               (window (and thread (frame-parameter nil 'syringe-window)))
               ;; Where the line of the code starts, and the thread and
               ;; the line in it.  They are found before anything
               ;; moves: leaving a draft that nothing was typed for
               ;; removes it, and the numbers count its line.
               (`(,position . ,target)
                (with-current-buffer (if window
                                         (window-buffer window)
                                       (current-buffer))
                  (save-excursion
                    (when window
                      (goto-char (window-point window)))
                    (forward-line lines)
                    (cons (point)
                          (and part
                               (or (syringe--numbered-line part)
                                   (user-error "No thread there has a line %d"
                                               part))))))))
    (if (and thread (eq (car target) thread))
        (progn
          (goto-char (point-min))
          (forward-line (1- (cdr target))))
      (when window
        (syringe--leave-thread)
        (select-window window))
      (let ((from (point)))
        (goto-char position)
        (when target
          (condition-case err
              (syringe--enter-thread (car target) (cdr target))
            ;; The window has no room for the thread.
            (user-error
             (goto-char from)
             (signal (car err) (cdr err)))))))))

(defun syringe--view-starts ()
  "Return where each comment and thread of the view starts, from the top.
That is the line after each line of = signs."
  (save-excursion
    (goto-char (point-min))
    (let ((starts nil))
      (while (text-property-search-forward 'syringe-rule t t)
        (forward-line 1)
        (push (point) starts))
      (nreverse starts))))

(defun syringe--step-thread (forward)
  "Go to the next thread that is not resolved.
With FORWARD nil, go to the one before.
In the diff or in a file, go to the line that the thread is under.
In the frame of a thread, go into the next thread under the same
line, and after the last one go on from the line that they are under.
The view shows everything, so there go to the next thing that it
shows: a thread, resolved or not, or a comment that is in no thread."
  (let ((open (lambda (thread) (not (syringe-thread-resolved thread)))))
    (cond (syringe--thread
           (let ((thread syringe--thread))
             (syringe--leave-thread)
             (let* ((beside (syringe--threads-at-line))
                    (next (seq-find open
                                    (cdr (memq thread (if forward
                                                          beside
                                                        (reverse beside)))))))
               (if next
                   (syringe--enter-thread next)
                 (syringe--step-thread forward)))))
          ((derived-mode-p 'syringe-github-mode)
           (let ((starts (syringe--view-starts)))
             (goto-char
              (or (if forward
                      (seq-find (lambda (start) (> start (point))) starts)
                    (seq-find (lambda (start) (< start (point)))
                              (reverse starts)))
                  (user-error "No more comments")))))
          (t
           (let ((overlay (seq-find
                           (lambda (overlay)
                             (and (if forward
                                      (> (overlay-start overlay) (pos-eol))
                                    (< (overlay-start overlay) (pos-bol)))
                                  (seq-some open (overlay-get
                                                  overlay 'syringe-threads))))
                           (if forward
                               (syringe--thread-overlays)
                             (reverse (syringe--thread-overlays))))))
             (goto-char (overlay-start
                         (or overlay
                             (user-error "No more threads that are not \
resolved")))))))))

(defun syringe-next-thread ()
  "Go to the next thread of the pull request that is not resolved.
In the view, go to the next comment or thread of any kind.  See
`syringe--step-thread' for where that is."
  (interactive)
  (syringe--step-thread t))

(defun syringe-previous-thread ()
  "Go to the previous thread of the pull request that is not resolved.
In the view, go to the previous comment or thread of any kind.  See
`syringe--step-thread' for where that is."
  (interactive)
  (syringe--step-thread nil))

(defun syringe-fold-thread ()
  "Fold the thread at point or under the current line, or unfold it.
A folded thread takes one line.  What you fold or unfold by hand
stays so until the thread has news."
  (interactive)
  (let ((thread (or (syringe--thread-here)
                    (user-error "There is no thread here"))))
    (setf (alist-get (syringe-thread-id thread) syringe--folds nil nil #'equal)
          (not (syringe--folded-p thread)))
    (when syringe--thread
      (select-frame-set-input-focus (frame-parent)))
    (syringe--save-soon)
    (syringe--arrange-threads)))

(defun syringe--github-show ()
  "Draw everything that shows the pull request afresh.
That is the buffers of the threads and the view, the threads under
their lines, and the line above the diff.  The buffer of a thread
that is gone is killed.  A conversation about a comment that is gone
is lost."
  (dolist (conversation syringe--conversations)
    (when-let* ((item (syringe-conversation-item conversation)))
      (setf (syringe-conversation-lost conversation)
            (not (syringe--item-url item)))))
  (dolist (buffer (syringe--github-buffers))
    (let* ((old (buffer-local-value 'syringe--thread buffer))
           (thread (and old
                        (seq-find (lambda (thread)
                                    (equal (syringe-thread-id thread)
                                           (syringe-thread-id old)))
                                  (syringe--threads)))))
      (if (and old (not thread))
          (progn
            ;; Without this, the cursor could end up in the frame of
            ;; another thread.
            (when (eq buffer (window-buffer (selected-window)))
              (select-frame-set-input-focus (syringe--main-frame)))
            (kill-buffer buffer))
        (with-current-buffer buffer
          (setq syringe--thread thread)
          (syringe--redraw)))))
  (syringe--put-all-threads)
  (syringe--show-status)
  (syringe--arrange-threads))

(defun syringe--forget-pull-request ()
  "Take the pull request of the review off the screen and forget it."
  (setq syringe--pull-number nil
        syringe--pull-request nil
        syringe--seen nil
        syringe--changes nil
        syringe--folds nil
        syringe--drafts nil)
  (mapc #'kill-buffer (syringe--github-buffers))
  ;; A summary that is being typed is of a review of this pull request.
  (when (get-buffer syringe--summary-buffer)
    (kill-buffer syringe--summary-buffer))
  (mapc #'delete-frame (seq-filter #'frame-live-p syringe--thread-frames))
  (setq syringe--thread-frames nil)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (mapc #'delete-overlay (syringe--thread-overlays))
      (when syringe-thread-lines-mode
        (syringe-thread-lines-mode -1))))
  (syringe--show-status))

(provide 'syringe-threads)
;;; syringe-threads.el ends here
