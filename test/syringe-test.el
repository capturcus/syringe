;;; syringe-test.el --- Tests for syringe  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run the tests with `make check'.
;;
;; A test that needs a repository makes a scratch one and removes it
;; again.  There the robot is a fake that records what it is sent and
;; answers when the test tells it to: no test runs Copilot.
;;
;; Such a test runs in a frame on a terminal that Emacs opens for it;
;; see `syringe-test-terminal'.  A batch Emacs has no terminal, and
;; without one it cannot make a child frame.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'syringe)

;;;; Finding a line again

(defconst syringe-test-file "\
use std::fmt;

fn alpha(x: i32) -> i32 {
    let doubled = x * 2;
    doubled + 1
}

fn beta(name: &str) -> String {
    let greeting = format!(\"hello {}\", name);
    greeting
}

fn gamma() {
    println!(\"gamma\");
}
"
  "The file whose lines the tests of `syringe--find-code-line' remember.")

(defun syringe-test-edit (from to)
  "Return `syringe-test-file' with the text FROM replaced by TO."
  (string-replace from to syringe-test-file))

(defun syringe-test-find (line new-text &optional old-text)
  "Remember LINE of `syringe-test-file' and look for it in NEW-TEXT.
Return the number of the line it is found on, or nil if it is lost.
Lines are counted from 1.  With OLD-TEXT, remember the line of that
text instead."
  (let ((syringe--root "/repository/")
        (buffer-file-name "/repository/file.rs")
        (conversation (syringe--conversation-create))
        (lines (lambda (text) (vconcat (split-string text "\n")))))
    (syringe--remember-code-line conversation
                                 (funcall lines
                                          (or old-text syringe-test-file))
                                 (1- line))
    (when-let* ((index (syringe--find-code-line conversation
                                                (funcall lines new-text))))
      (1+ index))))

(ert-deftest syringe-test-find-edited-line ()
  "A line is found again after an edit, or is lost when it is gone."
  (pcase-dolist
      (`(,what ,line ,new-text ,expected)
       `(("nothing changed" 4 ,syringe-test-file 4)
         ("the line reworded between its neighbours"
          4
          ,(syringe-test-edit "let doubled = x * 2;"
                              "let doubled = x.checked_mul(2).unwrap();")
          4)
         ("the line reworded and a line added above"
          9
          ,(concat "// new\n"
                   (syringe-test-edit "format!(\"hello {}\", name)"
                                      "format!(\"hi {name}\")"))
          10)
         ("the line killed"
          4
          ,(syringe-test-edit "    let doubled = x * 2;\n" "")
          nil)
         ("the line moved into another function"
          14
          ,(string-replace
            "fn gamma() {\n    println!(\"gamma\");\n"
            "fn gamma() {\n"
            (syringe-test-edit "    greeting\n}"
                               "    println!(\"gamma\");\n    greeting\n}"))
          10)
         ("a closing brace whose function was rewritten"
          11
          ,(syringe-test-edit
            "    let greeting = format!(\"hello {}\", name);\n    greeting\n"
            "    name.to_uppercase()\n")
          10)
         ("the line and its neighbours indented, a neighbour reworded"
          9
          ,(syringe-test-edit
            "    let greeting = format!(\"hello {}\", name);\n    greeting"
            "        let greeting = format!(\"hello {}\", name);\n\
        greeting.clone()")
          9)
         ("the whole file replaced"
          9
          "struct Other;\n\nimpl Other {\n    fn new() -> Self { Other }\n}\n"
          nil)
         ("the same line twice: the one with its neighbours"
          14
          ,(concat syringe-test-file
                   "\nfn delta() {\n    println!(\"gamma\");\n}\n")
          14)
         ("a variable renamed in the line and in a neighbour"
          4
          ,(syringe-test-edit "    let doubled = x * 2;\n    doubled + 1"
                              "    let twice = x * 2;\n    twice + 1")
          4)))
    (ert-info (what)
      (should (equal (syringe-test-find line new-text) expected)))))

(ert-deftest syringe-test-find-shifted-line ()
  "Every line is found again when lines are added above it.
That includes the blank lines and the closing braces, which only
their neighbours tell apart."
  (let ((count (1- (length (split-string syringe-test-file "\n")))))
    (dotimes (added 5)
      (let ((new-text (concat (apply #'concat (make-list added "// new\n"))
                              syringe-test-file)))
        (dotimes (index count)
          (ert-info ((format "line %d, %d added above" (1+ index) added))
            (should (equal (syringe-test-find (1+ index) new-text)
                           (+ 1 index added)))))))))

(ert-deftest syringe-test-find-look-alike ()
  "A line that only looks like the remembered one must stand out to be it."
  (let ((old-text "\
fn sum() -> i32 {
    let a = load(1);
    let b = load(2);
    let c2 = load(33);
    a + b + c2
}
"))
    ;; The line was killed.  Its neighbours look like it, one more than
    ;; the other, but not by much.
    (should-not (syringe-test-find
                 3
                 (string-replace "    let b = load(2);\n" "" old-text)
                 old-text))
    ;; The line and all around it was reworded.  One line still looks
    ;; like it, and no other comes near.
    (should (equal (syringe-test-find 3 "\
fn total() -> i64 {
    let x = fetch();
    let b = load(2)?;
    let y = fetch();
    x + b + y
}
"
                                      old-text)
                   3))))

(ert-deftest syringe-test-likeness ()
  "The likeness of two lines is 1 for the same text and less otherwise."
  (should (= (syringe--likeness "let x = 1;" "let x = 1;") 1.0))
  ;; The space at the ends does not count.
  (should (= (syringe--likeness "    let x = 1;" "let x = 1;  ") 1.0))
  (should (= (syringe--likeness "" "   ") 0.0))
  (dolist (pair '(("let x = 1;" . "let x = 2;")
                  ("let x = 1;" . "fn main() {")
                  ("a" . "")))
    (let ((likeness (syringe--likeness (car pair) (cdr pair))))
      (should (<= 0.0 likeness))
      (should (< likeness 1.0))
      ;; It does not matter which line is the old one.
      (should (= likeness (syringe--likeness (cdr pair) (car pair))))))
  (should (> (syringe--likeness "let x = 1;" "let x = 2;")
             (syringe--likeness "let x = 1;" "fn main() {"))))

;;;; A scratch repository and a fake robot

(defvar syringe-test-root nil
  "The root of the scratch repository of the running test.")

(defvar syringe-test-sent nil
  "What the fake robot was sent and has not answered yet, oldest first.
Each element is (SESSION PROMPT ON-ACTIVITY ON-DONE), the arguments
of `syringe-engine-send' without the directory.")

(defvar syringe-test-yes t
  "What the fake `y-or-n-p' answers.")

(defvar syringe-test-asked nil
  "The questions that the fake `y-or-n-p' was asked, newest first.")

(defvar syringe-test-terminal nil
  "The frame that the tests with a repository run in, or nil before the first.")

(defun syringe-test-terminal ()
  "Return a frame of 120 columns and 40 lines on a terminal of its own.
The first call makes it: Emacs opens a pseudo terminal, which nobody
looks at, and puts a frame on it."
  (unless (frame-live-p syringe-test-terminal)
    (let ((process (make-process :name "syringe-test-terminal"
                                 :command '("cat")
                                 :connection-type 'pty
                                 :noquery t)))
      (set-process-window-size process 40 120)
      (setq syringe-test-terminal
            ;; With the type xterm, Emacs hangs here; a vt100 it only
            ;; writes to.
            (make-frame `((tty . ,(process-tty-name process))
                          (tty-type . "vt100"))))))
  syringe-test-terminal)

(defun syringe-test-git (&rest args)
  "Run git with ARGS in the scratch repository and return its output."
  (let ((default-directory syringe-test-root))
    (with-temp-buffer
      (unless (eq 0 (apply #'call-process "git" nil t nil args))
        (error "Git %s failed: %s" (string-join args " ") (buffer-string)))
      (buffer-string))))

(defun syringe-test-path (file)
  "Return the full name of FILE of the scratch repository."
  (expand-file-name file syringe-test-root))

(defun syringe-test-write (file text &optional append)
  "Write TEXT to FILE of the scratch repository, behind the back of Emacs.
With APPEND non-nil, add TEXT to the end of the file."
  (make-directory (file-name-directory (syringe-test-path file)) t)
  (write-region text nil (syringe-test-path file) append 'silent))

(defun syringe-test-line (number &optional says)
  "Return line NUMBER of src/main.rs as it is in the first commit.
With SAYS, return the line with that text in place of its own."
  (format "fn function_%d() { println!(\"%s\"); }"
          number (or says (format "line %d" number))))

(defun syringe-test-make-repository ()
  "Fill the scratch repository with two commits.
The first has src/main.rs with 60 lines, see `syringe-test-line'.
The second, which the reviews are of, rewords line 10 and removes
line 40 of it, adds a line to notes.txt and deletes src/gone.rs."
  (let ((lines (mapcar #'syringe-test-line (number-sequence 1 60))))
    (syringe-test-git "init" "-q")
    (syringe-test-write ".gitignore" "*.log\n")
    (syringe-test-write "notes.txt" "first note\nsecond note\n")
    (syringe-test-write "src/gone.rs" "// not needed any more\n")
    (syringe-test-write "src/main.rs" (concat (string-join lines "\n") "\n"))
    (syringe-test-git "add" ".")
    (syringe-test-git "commit" "-q" "-m" "one")
    (setf (nth 9 lines) (syringe-test-line 10 "CHANGED ten"))
    (syringe-test-write "src/main.rs"
                        (concat (string-join (append (seq-take lines 39)
                                                     (nthcdr 40 lines))
                                             "\n")
                                "\n"))
    (syringe-test-write "notes.txt" "third note\n" t)
    (delete-file (syringe-test-path "src/gone.rs"))
    (syringe-test-git "add" "--all")
    (syringe-test-git "commit" "-q" "-m" "two\n\nWhy the second commit.")))

(defun syringe-test-add-braces ()
  "Add two commits about src/braces.rs, a file with two functions.
The first adds the file.  The second, which is the last commit then,
changes the body of the first function.  Its diff shows the closing
brace of that function and not the one of the second, which reads
the same."
  (let ((file (lambda (call)
                (format "fn one() {\n    %s\n}\n\nfn two() {\n    second();\n}\n"
                        call))))
    (syringe-test-write "src/braces.rs" (funcall file "first();"))
    (syringe-test-git "add" "--all")
    (syringe-test-git "commit" "-q" "-m" "three")
    (syringe-test-write "src/braces.rs" (funcall file "first(1);"))
    (syringe-test-git "add" "--all")
    (syringe-test-git "commit" "-q" "-m" "four")))

(defun syringe-test-clean-up ()
  "Close the review of the running test and remove its repository."
  (syringe--close-review)
  (when (timerp syringe--refresh-timer)
    (cancel-timer syringe--refresh-timer))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or (equal (buffer-name) syringe--diff-buffer)
                (and buffer-file-name
                     (file-in-directory-p buffer-file-name
                                          syringe-test-root)))
        (set-buffer-modified-p nil)
        (kill-buffer))))
  (when (frame-live-p syringe--popup)
    (delete-frame syringe--popup))
  (setq syringe--popup nil
        syringe--followed nil)
  (delete-directory syringe-test-root t))

(defun syringe-test-call-with-repository (function)
  "Call FUNCTION in a scratch repository, with a fake robot.
It runs in the frame of `syringe-test-terminal'.
Git sees no configuration but that of the repository, and every
question of `y-or-n-p' is answered with `syringe-test-yes'."
  (let* ((syringe-test-root
          (file-name-as-directory
           (file-truename (make-temp-file "syringe-test" t))))
         (syringe-test-sent nil)
         (syringe-test-yes t)
         (syringe-test-asked nil)
         (sessions 0)
         (process-environment
          (append '("GIT_CONFIG_GLOBAL=/dev/null"
                    "GIT_CONFIG_NOSYSTEM=1"
                    "GIT_AUTHOR_NAME=Tester"
                    "GIT_AUTHOR_EMAIL=tester@example.com"
                    "GIT_COMMITTER_NAME=Tester"
                    "GIT_COMMITTER_EMAIL=tester@example.com")
                  process-environment))
         ;; Should a test get past the fake robot, it must not find Copilot.
         (syringe-copilot-program "syringe-test-no-such-program")
         ;; Nor does a test ask GitHub about its scratch repository.
         (syringe-gh-program "syringe-test-no-such-program")
         ;; Nor Perforce, which is asked where git has no repository.
         (syringe-p4-program "syringe-test-no-such-program")
         ;; A review of a Perforce workspace is saved here, and gone
         ;; with the scratch repository.
         (syringe-p4-reviews (expand-file-name ".reviews" syringe-test-root))
         (inhibit-message t))
    (cl-letf (((symbol-function 'syringe-engine-new-session)
               (lambda () (format "session-%d" (cl-incf sessions))))
              ((symbol-function 'syringe-engine-send)
               (lambda (session prompt _directory on-activity on-done)
                 (setq syringe-test-sent
                       (append syringe-test-sent
                               (list (list session prompt
                                           on-activity on-done))))
                 nil))
              ((symbol-function 'y-or-n-p)
               (lambda (question)
                 (push question syringe-test-asked)
                 syringe-test-yes)))
      (unwind-protect
          (with-selected-frame (syringe-test-terminal)
            (save-window-excursion
              (syringe-test-make-repository)
              (funcall function)))
        (syringe-test-clean-up)))))

(defmacro syringe-test-with-repository (&rest body)
  "Run BODY in a scratch repository, with a fake robot.
See `syringe-test-call-with-repository'."
  (declare (indent 0) (debug t))
  `(syringe-test-call-with-repository (lambda () ,@body)))

(defun syringe-test-answer (text &optional failed)
  "Have the fake robot answer the oldest message it was sent with TEXT.
With FAILED non-nil the robot fails instead, and TEXT says why."
  (let ((message (pop syringe-test-sent)))
    (funcall (nth 3 message) (not failed) text)))

(defun syringe-test-start ()
  "Start a review of the last commit and let the robot read the change."
  (syringe-start syringe-test-root "HEAD~1")
  (syringe-test-answer "ready"))

(defun syringe-test-diff ()
  "Return the text of the diff buffer."
  (with-current-buffer syringe--diff-buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defun syringe-test-in-diff (text)
  "Go to the diff window and there to the first line that has TEXT."
  (select-window (syringe--window 'diff))
  (goto-char (point-min))
  (search-forward text)
  (beginning-of-line))

;;;; Starting a review

(ert-deftest syringe-test-last-commit ()
  "A review of the last commit shows its message, its changes and new work."
  (syringe-test-with-repository
    (syringe-test-write "notes.txt" "not committed\n" t)
    (syringe-test-write "fresh.txt" "a new file\n")
    (syringe-test-write "build.log" "a file that git ignores\n")
    (syringe-start syringe-test-root "HEAD~1")
    (should (equal (buffer-name) syringe--diff-buffer))
    (should (derived-mode-p 'syringe-diff-mode))
    (should buffer-read-only)
    (let ((diff (syringe-test-diff)))
      ;; The message of the commit comes before the first file.
      (should (< (string-search "Why the second commit." diff)
                 (string-search "diff --git" diff)))
      (dolist (line (list (concat "+" (syringe-test-line 10 "CHANGED ten"))
                          (concat "-" (syringe-test-line 10))
                          (concat "-" (syringe-test-line 40))
                          "+third note"
                          "+not committed"
                          "+a new file"
                          "--- a/src/gone.rs"))
        (ert-info (line)
          (should (string-search (concat "\n" line "\n") diff))))
      (should-not (string-search "build.log" diff)))))

(ert-deftest syringe-test-since ()
  "A review since a revision shows everything that came after it."
  (syringe-test-with-repository
    (syringe-test-write "notes.txt" "fourth note\n" t)
    (syringe-test-git "commit" "-q" "--all" "-m"
                      "three\n\nWhy the third commit.")
    (syringe-test-write "notes.txt" "not committed\n" t)
    (let ((has (lambda (text)
                 (string-search text (syringe-test-diff)))))
      ;; Two commits back: the messages of both, the newer first, then
      ;; what they changed and the work on top of them.
      (syringe-start syringe-test-root "HEAD~2")
      (should (< (funcall has "Why the third commit.")
                 (funcall has "Why the second commit.")
                 (funcall has "diff --git")))
      (dolist (line '("+third note" "+fourth note" "+not committed"))
        (should (funcall has (concat "\n" line "\n"))))
      (should (funcall has (concat "\n+" (syringe-test-line 10 "CHANGED ten")
                                   "\n")))
      ;; The commit that is checked out: no message, and only the work
      ;; that is not committed.
      (syringe-start syringe-test-root "HEAD")
      (should (string-prefix-p "diff --git" (syringe-test-diff)))
      (should (funcall has "\n+not committed\n"))
      (should-not (funcall has "\n+fourth note\n"))
      ;; A commit that is not an ancestor: it has the files of the first
      ;; commit and comes after the second.  All that differs from it is
      ;; shown, under the message of the one commit that is not behind it.
      (syringe-test-git "branch" "side"
                        (string-trim
                         (syringe-test-git "commit-tree" "HEAD~2^{tree}"
                                           "-p" "HEAD~1" "-m" "side")))
      (syringe-start syringe-test-root "side")
      (should (funcall has "Why the third commit."))
      (should-not (funcall has "Why the second commit."))
      (dolist (line '("+third note" "+fourth note" "+not committed"))
        (should (funcall has (concat "\n" line "\n"))))
      ;; The robot is told the revision.
      (should (string-search "\"git diff side\""
                             (nth 1 (car (last syringe-test-sent))))))))

(ert-deftest syringe-test-start-asks ()
  "The command asks for the revision; none is the unstaged changes."
  (syringe-test-with-repository
    (syringe-test-write "notes.txt" "not committed\n" t)
    (let ((default-directory syringe-test-root)
          (answer "")
          (offered nil))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (_prompt _initial _keymap _read _history default
                                  &rest _)
                   (setq offered default)
                   answer)))
        ;; RET alone.
        (call-interactively #'syringe-start)
        (should (eq (plist-get syringe--about :kind) 'unstaged))
        (should-not (string-search "Why the second commit."
                                   (syringe-test-diff)))
        ;; M-n would have brought up the last commit.
        (should (equal offered "HEAD~1"))
        ;; A revision, with a space typed by accident.
        (setq answer " HEAD~1 ")
        (call-interactively #'syringe-start)
        (should (equal (plist-get syringe--about :kind) "HEAD~1"))
        (should (string-search "Why the second commit."
                               (syringe-test-diff)))))
    ;; A name that is no commit is refused, and the review stays open.
    (let ((file syringe--file))
      (should-error (syringe-start syringe-test-root "no-such-commit")
                    :type 'user-error)
      (should (equal syringe--file file)))))

(ert-deftest syringe-test-unstaged ()
  "A review of the unstaged changes shows them and the new files only."
  (syringe-test-with-repository
    ;; A clean tree has nothing to review.
    (should-error (syringe-start syringe-test-root)
                  :type 'user-error)
    (syringe-test-write "notes.txt" "staged\n" t)
    (syringe-test-git "add" "notes.txt")
    (syringe-test-write "src/main.rs" "// not staged\n" t)
    (syringe-test-write "fresh.txt" "a new file\n")
    (syringe-start syringe-test-root)
    (let ((diff (syringe-test-diff)))
      (should (string-prefix-p "diff --git" diff))
      (should (string-search "\n+// not staged\n" diff))
      (should (string-search "\n+a new file\n" diff))
      (should-not (string-search "+staged" diff))
      (should-not (string-search "CHANGED ten" diff)))))

(ert-deftest syringe-test-visit-code ()
  "RET in the diff shows the line in its file and goes there."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-diff "CHANGED ten")
    (syringe-diff-visit)
    (should (file-equal-p buffer-file-name (syringe-test-path "src/main.rs")))
    (should (= (line-number-at-pos) 10))
    (should (eq (syringe--window-role (selected-window)) 'code))
    ;; With the option off the cursor stays in the diff.
    (let ((syringe-diff-visit-selects-code nil))
      (syringe-test-in-diff "+third note")
      (syringe-diff-visit)
      (should (equal (buffer-name) syringe--diff-buffer))
      (with-selected-window (syringe--window 'code)
        (should (file-equal-p buffer-file-name
                              (syringe-test-path "notes.txt")))
        (should (= (line-number-at-pos) 3))))))

;;;; Dots

(defun syringe-test-in-code (file line)
  "Show FILE of the scratch repository in the code window; go to its LINE."
  (let ((win (syringe--code-window)))
    (set-window-buffer win (find-file-noselect (syringe-test-path file)))
    (select-window win))
  (goto-char (syringe--line-start (1- line))))

(defun syringe-test-main ()
  "Return the buffer that visits src/main.rs of the scratch repository."
  (find-buffer-visiting (syringe-test-path "src/main.rs")))

(defun syringe-test-dot (line)
  "Put a dot on LINE of src/main.rs and return its conversation.
The cursor is in the popup afterwards, as the command leaves it."
  (syringe-test-in-code "src/main.rs" line)
  (syringe-toggle-dot)
  (car syringe--conversations))

(defun syringe-test-dots (buffer)
  "Return the numbers of the lines of BUFFER that have a dot, from the top."
  (with-current-buffer buffer
    (mapcar (lambda (dot) (line-number-at-pos (overlay-start dot) t))
            (syringe--dots))))

(defun syringe-test-popup ()
  "Return the conversation that the popup shows, or nil if it is closed."
  (and (syringe--popup-open-p)
       (buffer-local-value 'syringe--conversation
                           (window-buffer (frame-root-window syringe--popup)))))

(defun syringe-test-say (text)
  "Type TEXT in the conversation that the current buffer shows and send it."
  (goto-char (point-max))
  (insert text)
  (syringe-chat-send))

(ert-deftest syringe-test-diff-lines ()
  "Every line of a hunk knows its file and its line number there."
  (syringe-test-with-repository
    (syringe-test-write "src/main.rs" "// not committed\n" t)
    (syringe-test-write "fresh.txt" "a new file\nof two lines\n")
    (syringe-test-start)
    (let* ((now (lambda (file)
                  (with-temp-buffer
                    (insert-file-contents (syringe-test-path file))
                    (split-string (buffer-string) "\n"))))
           (before (lambda (file)
                     (split-string
                      (syringe-test-git "show" (concat "HEAD~1:" file))
                      "\n")))
           (diff (syringe-test-diff))
           (in-hunks (seq-count
                      (lambda (line)
                        (and (string-match-p "\\`[-+ ]" line)
                             (not (string-match-p "\\`\\(?:---\\|\\+\\+\\+\\) "
                                                  line))))
                      (split-string (substring diff (string-search "\n@@" diff))
                                    "\n")))
           (checked 0))
      (goto-char (point-min))
      (while (not (eobp))
        (pcase (syringe--diff-line-info)
          (`(,file ,number ,kind)
           (cl-incf checked)
           (should (equal (buffer-substring-no-properties (1+ (point))
                                                          (pos-eol))
                          (nth (1- number)
                               (funcall (if (eq kind ?-) before now)
                                        file))))))
        (forward-line 1))
      ;; All the lines of the hunks were looked at, and no other line.
      (should (= checked in-hunks)))))

(ert-deftest syringe-test-diff-find ()
  "A line is found in the diff by its file, its text and whether it is removed."
  (with-temp-buffer
    (insert "\
diff --git a/one.txt b/one.txt
--- a/one.txt
+++ b/one.txt
@@ -1,3 +1,3 @@
-same
 keep
+same
 last
@@ -10,2 +10,3 @@
 ten
+same
 eleven
diff --git a/two.txt b/two.txt
--- a/two.txt
+++ b/two.txt
@@ -1 +1,2 @@
 first
+same
")
    ;; Each case is the file, the text, whether the line is removed, a
    ;; line number in the file to be near to, and the line of the diff
    ;; that is expected.
    (pcase-dolist (`(,file ,text ,removed ,number ,expected)
                   '(("one.txt" "same" t 2 5)
                     ("one.txt" "same" nil 1 7)
                     ("one.txt" "same" nil 6 7)
                     ("one.txt" "same" nil 7 11)
                     ("one.txt" "same" nil nil 7)
                     ("one.txt" "keep" nil 1 6)
                     ("one.txt" "keep" t 2 nil)
                     ("two.txt" "same" nil 2 18)
                     ("two.txt" "same" t 2 nil)
                     ("three.txt" "same" nil 2 nil)))
      (ert-info ((format "%S" (list file text removed number)))
        (let ((found (syringe--diff-find file text removed number)))
          (should (equal (and found (line-number-at-pos found))
                         expected)))))))

(ert-deftest syringe-test-dot-in-diff ()
  "A dot on a line of the diff has a twin on that line of its file."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-diff "CHANGED ten")
    (let ((line (line-number-at-pos)))
      (syringe-toggle-dot)
      (let ((conversation (car syringe--conversations)))
        ;; The new conversation is open and named after its line.
        (should (eq syringe--conversation conversation))
        (should (equal (syringe-conversation-title conversation)
                       "src/main.rs:10"))
        (should (equal (syringe-test-dots syringe--diff-buffer) (list line)))
        (should (equal (syringe-test-dots (syringe-test-main)) '(10)))
        (with-current-buffer (syringe-test-main)
          (goto-char (syringe--line-start 9))
          (should (eq (syringe--conversation-at-line) conversation)))
        ;; Removing the dot in the diff removes its twin and the
        ;; conversation.
        (syringe-test-in-diff "CHANGED ten")
        (syringe-toggle-dot)
        (should-not syringe--conversations)
        (should-not (syringe-test-dots syringe--diff-buffer))
        (should-not (syringe-test-dots (syringe-test-main)))
        (should-not (buffer-live-p
                     (syringe-conversation-buffer conversation)))))))

(ert-deftest syringe-test-dot-in-code ()
  "A dot on a line of a file has a twin in the diff if the diff has the line."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((changed (syringe-test-dot 10))
          (unchanged (syringe-test-dot 9))
          (elsewhere (syringe-test-dot 30)))
      (should (equal (syringe-test-dots (syringe-test-main)) '(9 10 30)))
      (should (equal (syringe-conversation-title elsewhere) "src/main.rs:30"))
      (should-not (syringe-conversation-diff-dot elsewhere))
      (with-current-buffer syringe--diff-buffer
        (pcase-dolist (`(,conversation . ,text)
                       `((,changed
                          . ,(concat "+" (syringe-test-line 10 "CHANGED ten")))
                         (,unchanged . ,(concat " " (syringe-test-line 9)))))
          (goto-char (overlay-start
                      (syringe-conversation-diff-dot conversation)))
          (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                         text)))))))

(ert-deftest syringe-test-dot-on-common-line ()
  "A dot has no twin on a line of the diff that only reads as its line does."
  (syringe-test-with-repository
    (syringe-test-add-braces)
    (syringe-test-start)
    ;; The diff does not show the closing brace of the second function.
    (syringe-test-in-code "src/braces.rs" 7)
    (syringe-toggle-dot)
    (should-not (syringe-test-dots (get-buffer syringe--diff-buffer)))
    ;; It shows the one of the first function, which gets its twin.
    (syringe-test-in-code "src/braces.rs" 3)
    (syringe-toggle-dot)
    (with-current-buffer syringe--diff-buffer
      (should (equal (mapcar (lambda (dot)
                               (save-excursion
                                 (goto-char (overlay-start dot))
                                 (buffer-substring-no-properties
                                  (pos-bol) (pos-eol))))
                             (syringe--dots))
                     '(" }")))
      (should (eq (overlay-get (car (syringe--dots)) 'syringe-conversation)
                  (car syringe--conversations))))))

(ert-deftest syringe-test-dot-outside-code ()
  "A line that is only in the diff gets a dot there and a name that says so."
  (syringe-test-with-repository
    (syringe-test-start)
    (pcase-dolist (`(,text . ,title)
                   '(("-fn function_40" . "src/main.rs:40 (removed)")
                     ("Why the second commit." . "the commit message")
                     ("+++ b/notes.txt" . "diff line %d")))
      (syringe-test-in-diff text)
      (let ((line (line-number-at-pos)))
        (syringe-toggle-dot)
        (let ((conversation (car syringe--conversations)))
          (should (equal (syringe-conversation-title conversation)
                         (format title line)))
          (should (syringe-conversation-diff-dot conversation))
          (should-not (syringe-conversation-code-dot conversation)))))
    (should (= (length (syringe-test-dots syringe--diff-buffer)) 3))))

(ert-deftest syringe-test-remove-dot ()
  "Removing a dot asks first if its conversation has messages."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-say "why?")
      (syringe-test-answer "because")
      (setq syringe-test-yes nil)
      (syringe-test-in-code "src/main.rs" 30)
      (syringe-toggle-dot)
      (should (= (length syringe-test-asked) 1))
      (should (equal syringe--conversations (list conversation)))
      (setq syringe-test-yes t)
      (syringe-toggle-dot)
      (should (= (length syringe-test-asked) 2))
      (should-not syringe--conversations))
    ;; A conversation without messages goes without a question.
    (syringe-test-dot 30)
    (syringe-test-in-code "src/main.rs" 30)
    (syringe-toggle-dot)
    (should (= (length syringe-test-asked) 2))
    (should-not syringe--conversations)))

(ert-deftest syringe-test-margin ()
  "A buffer with dots has one more column in its left margin, and no more."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    ;; As if another package had asked for two columns.
    (setq left-margin-width 2)
    (syringe-test-dot 5)
    (syringe-test-dot 6)
    (with-current-buffer (syringe-test-main)
      (should (= left-margin-width 3)))
    (syringe-test-in-code "src/main.rs" 5)
    (syringe-toggle-dot)
    (should (= left-margin-width 3))
    (forward-line 1)
    (syringe-toggle-dot)
    (should (= left-margin-width 2))))

(ert-deftest syringe-test-next-and-previous ()
  "The next and previous commands walk the dots and stop at the ends."
  (syringe-test-with-repository
    (syringe-test-start)
    (mapc #'syringe-test-dot '(20 5 50))
    (syringe-test-in-code "src/main.rs" 1)
    (dolist (line '(5 20 50))
      (syringe-next-dot)
      (should (= (line-number-at-pos) line)))
    (should-error (syringe-next-dot) :type 'user-error)
    (dolist (line '(20 5))
      (syringe-previous-dot)
      (should (= (line-number-at-pos) line)))
    (should-error (syringe-previous-dot) :type 'user-error)))

(ert-deftest syringe-test-in-and-out ()
  "The command for a conversation moves the cursor, and nothing else."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (dotimes (_ 2)
        (should (syringe--in-popup-p))
        (should (eq syringe--conversation conversation))
        ;; Out: the cursor is back on the line of the dot, and the
        ;; popup stays.
        (syringe-open-conversation)
        (run-hooks 'post-command-hook)
        (should-not (syringe--in-popup-p))
        (should (eq (current-buffer) (syringe-test-main)))
        (should (= (line-number-at-pos) 30))
        (should (eq (syringe-test-popup) conversation))
        ;; In again.
        (syringe-open-conversation))
      ;; Where no conversation is open there is nothing to go into: the
      ;; command does not look for a dot.
      (syringe-open-conversation)
      (syringe-test-in-code "src/main.rs" 31)
      (run-hooks 'post-command-hook)
      (should-not (syringe-test-popup))
      (should-error (syringe-open-conversation) :type 'user-error)
      (should (= (line-number-at-pos) 31))
      (should-not (syringe-test-popup)))))

(ert-deftest syringe-test-follow ()
  "The popup shows the conversation of the line point is on."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((first (syringe-test-dot 5))
          (second (syringe-test-dot 50)))
      ;; On the line between the two, which has no dot, the popup closes.
      (pcase-dolist (`(,line . ,conversation)
                     `((5 . ,first) (50 . ,second) (20 . nil) (50 . ,second)))
        (syringe-test-in-code "src/main.rs" line)
        (run-hooks 'post-command-hook)
        (should (eq (syringe-test-popup) conversation))
        ;; The cursor stays in the code.
        (should (eq (syringe--window-role (selected-window)) 'code)))
      ;; So it does in a buffer that has no dots at all.
      (syringe-test-in-code "notes.txt" 1)
      (run-hooks 'post-command-hook)
      (should-not (syringe-test-popup)))))

(ert-deftest syringe-test-popup-leaves-keyboard ()
  "The popup that opens by itself does not ask for the keyboard."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 5)
    (syringe-test-in-code "src/main.rs" 20)
    (run-hooks 'post-command-hook)
    ;; A terminal has one keyboard for all its frames.  A window system
    ;; gives it to a frame, and may do so when the frame is shown or
    ;; raised.  All that can be seen here is what the popup tells it.
    (should (frame-parameter syringe--popup 'no-focus-on-map))
    (let* ((told nil)
           (raise (symbol-function 'raise-frame))
           (set (symbol-function 'set-frame-parameter)))
      (cl-letf (((symbol-function 'raise-frame)
                 (lambda (frame)
                   (push 'raise told)
                   (funcall raise frame)))
                ((symbol-function 'set-frame-parameter)
                 (lambda (frame parameter value)
                   (when (eq parameter 'no-accept-focus)
                     (push value told))
                   (funcall set frame parameter value))))
        (syringe-test-in-code "src/main.rs" 5)
        (run-hooks 'post-command-hook))
      (should (syringe-test-popup))
      ;; It takes no keyboard while it is raised.  After that it does
      ;; again, so the cursor can still be sent there.
      (should (equal (reverse told) '(t raise nil))))))

(ert-deftest syringe-test-popup-error-message ()
  "What Emacs says of an error is drawn while the cursor is in the popup.
A terminal Emacs draws only the frame of the cursor when nothing else
has changed, and the echo area is not in that frame."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 10)
    (should (syringe--in-popup-p))
    (let* ((update (symbol-function 'force-window-update))
           (said nil)
           (drawn 0))
      (cl-letf (((symbol-function 'current-message)
                 (lambda () said))
                ((symbol-function 'force-window-update)
                 (lambda (&optional object)
                   (when (eq object (minibuffer-window))
                     (cl-incf drawn))
                   (funcall update object))))
        ;; Nothing is said.
        (run-hooks 'post-command-hook)
        (should (= drawn 0))
        ;; A command has failed.
        (setq said "End of buffer")
        (run-hooks 'post-command-hook)
        (should (= drawn 1))
        ;; In the main frame Emacs draws the echo area by itself.
        (syringe--popup-leave)
        (run-hooks 'post-command-hook)
        (should (= drawn 1))))))

(ert-deftest syringe-test-popup-hidden-once ()
  "A popup that is off the screen is not taken off it again.
The popup closes whenever the cursor comes to a line without a dot.
After a frame was made invisible Emacs goes through all its windows,
whether or not the frame was on the screen."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 10)
    (should (syringe--popup-open-p))
    (let ((hide (symbol-function 'make-frame-invisible))
          (hidden 0))
      (cl-letf (((symbol-function 'make-frame-invisible)
                 (lambda (&rest arguments)
                   (cl-incf hidden)
                   (apply hide arguments))))
        (syringe--popup-hide)
        (should-not (syringe--popup-open-p))
        (syringe--popup-hide)
        (syringe--popup-hide))
      (should (= hidden 1)))))

(ert-deftest syringe-test-popup-without-perspectives ()
  "Perspective is not told of the popup, which is no frame to work in."
  (syringe-test-with-repository
    (let ((told nil))
      ;; Perspective is not loaded here; this stands in for the function
      ;; that it runs for every new frame.
      (cl-letf (((symbol-function 'persp-init-frame)
                 (lambda (frame) (push frame told))))
        (let ((after-make-frame-functions
               (cons 'persp-init-frame after-make-frame-functions)))
          (syringe-test-start)
          (syringe-test-dot 5)
          (should (syringe--in-popup-p))
          (should-not told)
          ;; Any other frame is still its business.
          (delete-frame (make-frame '((visibility . nil))))
          (should (= (length told) 1)))))))

(ert-deftest syringe-test-pin ()
  "A pinned conversation stays on the screen wherever the cursor goes."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((first (syringe-test-dot 5))
          (second (syringe-test-dot 50)))
      ;; The cursor is in the conversation of the second dot.
      (syringe-pin-conversation)
      (should (eq syringe--pinned second))
      (should (frame-parameter syringe--popup 'syringe-pinned))
      ;; A terminal draws the border in one face, a window system in
      ;; another.
      (dolist (colored '((border . :foreground)
                         (child-frame-border . :background)))
        (should (equal (face-attribute (car colored) (cdr colored)
                                       syringe--popup)
                       (face-attribute 'syringe-pinned :foreground))))
      ;; Leaving a pinned conversation does not close it.
      (syringe-open-conversation)
      (should-not (syringe--in-popup-p))
      (should (eq (syringe-test-popup) second))
      ;; It stays on a line without a dot and on the line of another dot.
      (dolist (line '(20 5))
        (syringe-test-in-code "src/main.rs" line)
        (run-hooks 'post-command-hook)
        (should (eq (syringe-test-popup) second)))
      ;; The key for a conversation goes to the pinned one, not to the
      ;; one of the line, and comes back to where the cursor was.
      (syringe-open-conversation)
      (should (syringe--in-popup-p))
      (should (eq syringe--conversation second))
      (syringe-open-conversation)
      (should (equal (line-number-at-pos nil t) 5))
      (should (eq (syringe-test-popup) second))
      ;; A new dot is refused.
      (syringe-test-in-code "src/main.rs" 20)
      (should-error (syringe-toggle-dot) :type 'user-error)
      (should (= (length syringe--conversations) 2))
      ;; On the line of another dot, that conversation is pinned instead.
      (syringe-test-in-code "src/main.rs" 5)
      (syringe-pin-conversation)
      (should (eq syringe--pinned first))
      (should (eq (syringe-test-popup) first))
      ;; Anywhere else the command unpins.  The conversation then
      ;; closes, as it does on any line without a dot.
      (syringe-test-in-code "src/main.rs" 20)
      (syringe-pin-conversation)
      (should-not syringe--pinned)
      (should-not (syringe-test-popup))
      (should-not (frame-parameter syringe--popup 'syringe-pinned))
      (dolist (colored '((border . :foreground)
                         (child-frame-border . :background)))
        (should (eq (face-attribute (car colored) (cdr colored)
                                    syringe--popup)
                    'unspecified)))
      (should-error (syringe-pin-conversation) :type 'user-error)
      ;; The pin ends when the dot of its conversation is removed.
      (syringe-test-in-code "src/main.rs" 5)
      (syringe-pin-conversation)
      (syringe-toggle-dot)
      (should-not syringe--pinned)
      (should (equal syringe--conversations (list second))))))

(ert-deftest syringe-test-follow-selected-window ()
  "Going to a window whose point is on a dot opens that conversation."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((in-code (syringe-test-dot 30))
          (in-diff (progn
                     (syringe-test-in-diff "-fn function_40")
                     (syringe-toggle-dot)
                     (car syringe--conversations))))
      ;; Point stays on its dot in both windows and only the selected
      ;; window changes, as it does with windmove.
      (pcase-dolist (`(,role . ,conversation)
                     `((code . ,in-code) (diff . ,in-diff)
                       (code . ,in-code) (diff . ,in-diff)))
        (select-window (syringe--window role))
        (run-hooks 'post-command-hook)
        (ert-info ((format "In the %s window" role))
          (should (eq (syringe-test-popup) conversation))))
      ;; A command that leaves point where it is leaves the popup alone:
      ;; once closed, it stays closed.
      (syringe--popup-hide)
      (run-hooks 'post-command-hook)
      (should-not (syringe-test-popup)))))

(ert-deftest syringe-test-popup-place ()
  "The popup opens beside the window the cursor is in, not over it."
  (syringe-test-with-repository
    (syringe-test-start)
    ;; Line 10 has a dot in the code and one in the diff.
    (syringe-test-dot 10)
    (syringe-test-in-diff "CHANGED ten")
    (let ((columns (frame-total-cols))
          (left (lambda () (frame-parameter syringe--popup 'left)))
          (right (lambda () (+ (frame-parameter syringe--popup 'left)
                               (frame-width syringe--popup)))))
      (dolist (role '(code diff))
        (select-window (syringe--window role))
        (run-hooks 'post-command-hook)
        (ert-info ((format "In the %s window" role))
          (should (syringe-test-popup))
          ;; The diff is on the left and the code on the right.
          (if (eq role 'diff)
              (should (> (funcall left) (nth 2 (window-edges))))
            (should (< (funcall right) (nth 0 (window-edges)))))))
      ;; A window as wide as the frame has no room beside it.  The
      ;; popup then has its full width and covers the right of the window.
      (delete-other-windows)
      (syringe-test-in-diff "CHANGED ten")
      (run-hooks 'post-command-hook)
      (should (= (frame-width syringe--popup)
                 (round (* syringe-popup-width columns))))
      ;; The last column is for the border.
      (should (= (funcall right) (1- columns))))))

(ert-deftest syringe-test-popup-height ()
  "The popup is as high as its conversation, up to a part of the frame."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (let ((lines (frame-total-lines (frame-parent syringe--popup)))
          (type (lambda (text)
                  (goto-char (point-max))
                  (insert text)
                  (run-hooks 'post-command-hook)))
          (height (lambda () (frame-height syringe--popup))))
      ;; A new conversation is its header line and its prompt.
      (should (= (funcall height) 2))
      ;; A window system keeps a frame four lines high and may give it
      ;; bars of its own, unless the frame says otherwise.
      (should (eql (frame-parameter syringe--popup 'min-height) 1))
      (dolist (bar '(menu-bar-lines tool-bar-lines tab-bar-lines))
        (should (eql (frame-parameter syringe--popup bar) 0)))
      ;; What is typed counts, and a line that is wrapped counts as
      ;; often as it is wrapped: this one takes three lines.
      (funcall type "one\ntwo")
      (should (= (funcall height) 3))
      (funcall type (make-string (* 2 (frame-width syringe--popup)) ?x))
      (should (= (funcall height) 5))
      ;; The popup stays half way down the frame.
      (should (= (frame-parameter syringe--popup 'top) (/ (- lines 5) 2)))
      (delete-region syringe--input-start (point-max))
      (run-hooks 'post-command-hook)
      (should (= (funcall height) 2))
      ;; A message counts too, also one that arrives.
      (syringe-test-say "why?")
      (should (= (funcall height) 3))
      (syringe-test-answer "one\ntwo\nthree")
      (should (= (funcall height) 6))
      ;; A conversation that is too long for the frame stops growing.
      (syringe-test-say "more?")
      (syringe-test-answer (string-join (make-list (* 2 lines) "more") "\n"))
      (should (= (funcall height)
                 (- (round (* syringe-popup-max-height lines)) 2))))))

(ert-deftest syringe-test-popup-long-conversation ()
  "Fitting the popup to a long conversation goes through its first lines only.
The popup is fitted after every command in a conversation.  One
that has more lines than the popup may have gets the greatest height
however long it is."
  (syringe-test-with-repository
    (syringe-test-start)
    (let* ((conversation (syringe-test-dot 30))
           (count (symbol-function 'count-screen-lines))
           (counted (lambda ()
                      ;; How much text is gone through to fit the popup.
                      (let ((size nil))
                        (cl-letf (((symbol-function 'count-screen-lines)
                                   (lambda (&optional start end &rest rest)
                                     (setq size (- (or end (point-max))
                                                   (or start (point-min))))
                                     (apply count start end rest))))
                          (syringe--popup-fit))
                        size)))
           (grow (lambda ()
                   (dotimes (_ 100)
                     (syringe--say conversation 'robot "A line.")))))
      (funcall grow)
      (let ((size (funcall counted))
            (height (frame-height syringe--popup)))
        (should (= height
                   (- (round (* syringe-popup-max-height
                                (frame-total-lines
                                 (frame-parent syringe--popup))))
                      2)))
        (funcall grow)
        (should (= (funcall counted) size))
        (should (= (frame-height syringe--popup) height))))))

;;;; Dots that follow their lines

(defun syringe-test-edit-main (function)
  "Call FUNCTION at the start of the buffer of src/main.rs, then save it."
  (with-current-buffer (syringe-test-main)
    (goto-char (point-min))
    (funcall function)
    (save-buffer)))

(ert-deftest syringe-test-line-edited ()
  "A dot stays with its line through edits, and so does the name."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-edit-main (lambda () (insert "// one\n// two\n")))
      (should (equal (syringe-test-dots (syringe-test-main)) '(32)))
      (should (= (syringe-conversation-code-line conversation) 32))
      (should (equal (syringe-conversation-title conversation)
                     "src/main.rs:32"))
      (should (equal (buffer-name (syringe-conversation-buffer conversation))
                     "*syringe: src/main.rs:32*"))
      ;; A line that is reworded under its dot is still the line.
      (syringe-test-edit-main (lambda ()
                                (search-forward "line 30")
                                (replace-match "another text")))
      (should (equal (syringe-test-dots (syringe-test-main)) '(32)))
      (should (equal (syringe-conversation-code-text conversation)
                     (syringe-test-line 30 "another text")))
      (should-not (syringe-conversation-lost conversation)))))

(ert-deftest syringe-test-line-moved ()
  "A line that is cut and pasted elsewhere takes its dot along."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-edit-main
       (lambda ()
         (forward-line 29)
         (let ((line (delete-and-extract-region (pos-bol) (pos-bol 2))))
           (goto-char (point-min))
           (forward-line 4)
           (insert line))))
      (should (equal (syringe-test-dots (syringe-test-main)) '(5)))
      (should (= (syringe-conversation-code-line conversation) 5))
      (should-not (syringe-conversation-lost conversation)))))

(ert-deftest syringe-test-line-lost ()
  "A dot whose line is deleted turns gray, until the line is back."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-edit-main (lambda ()
                                (forward-line 29)
                                (delete-region (pos-bol) (pos-bol 2))))
      (should (syringe-conversation-lost conversation))
      (should (eq (syringe--dot-face conversation) 'syringe-dot-lost))
      ;; The dot stays where the line was, and the line is not forgotten.
      (should (equal (syringe-test-dots (syringe-test-main)) '(30)))
      (should (equal (syringe-conversation-code-text conversation)
                     (syringe-test-line 30)))
      (syringe-test-edit-main (lambda ()
                                (forward-line 29)
                                (insert (syringe-test-line 30) "\n")))
      (should-not (syringe-conversation-lost conversation))
      (should (eq (syringe--dot-face conversation) 'syringe-dot))
      (should (equal (syringe-test-dots (syringe-test-main)) '(30))))))

(ert-deftest syringe-test-file-changed-on-disk ()
  "After a file is read again from disk, its dots are on their lines."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((kept (syringe-test-dot 10))
          (deleted (syringe-test-dot 30))
          (text (with-current-buffer (syringe-test-main) (buffer-string))))
      (syringe-test-write "src/main.rs"
                          (concat "// one\n// two\n// three\n"
                                  (string-replace
                                   (concat (syringe-test-line 30) "\n") ""
                                   text)))
      (with-current-buffer (syringe-test-main)
        (revert-buffer t t))
      (should (= (syringe-conversation-code-line kept) 13))
      (should-not (syringe-conversation-lost kept))
      (should (syringe-conversation-lost deleted))
      (should (equal (syringe-test-dots (syringe-test-main)) '(13 30))))))

(ert-deftest syringe-test-file-visited-again ()
  "The dots of a file are back when the file is visited again."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversations (mapcar #'syringe-test-dot '(10 30))))
      (kill-buffer (syringe-test-main))
      (dolist (conversation conversations)
        (should-not (syringe--live-dot
                     (syringe-conversation-code-dot conversation))))
      (find-file-noselect (syringe-test-path "src/main.rs"))
      (should (equal (syringe-test-dots (syringe-test-main)) '(10 30))))))

;;;; Saved reviews

(defun syringe-test-saved ()
  "Return what the file of the open review holds once Emacs has been idle.
A review that changed is saved then, and a test does not wait."
  (when (timerp syringe--save-timer)
    (timer-event-handler syringe--save-timer))
  (read (syringe--read-text syringe--file)))

(defun syringe-test-choose (choice function)
  "Call FUNCTION and answer the completion that it asks for with CHOICE.
CHOICE is the number of a choice, counted from 0, or a text that
the choice has.  Return the choices that were offered, in order."
  (let ((offered nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq offered (all-completions "" table))
                 (if (numberp choice)
                     (nth choice offered)
                   (seq-find (lambda (line) (string-search choice line))
                             offered)))))
      (funcall function))
    offered))

(ert-deftest syringe-test-saved-as-you-go ()
  "A review is on disk, in the git directory, after every change to it."
  (syringe-test-with-repository
    (syringe-test-start)
    (should (file-in-directory-p syringe--file
                                 (syringe-test-path ".git/syringe")))
    (should (equal (syringe--read-text (syringe--diff-file syringe--file))
                   (syringe-test-diff)))
    (should-not (plist-get (syringe-test-saved) :conversations))
    (syringe-test-dot 30)
    (syringe-test-say "why?")
    (let ((saved (car (plist-get (syringe-test-saved) :conversations))))
      (should (equal (plist-get saved :title) "src/main.rs:30"))
      (should (equal (plist-get saved :code-text) (syringe-test-line 30)))
      (should (equal (plist-get saved :messages) '((user . "why?")))))
    ;; Git does not see the saved review.
    (should (equal (syringe-test-git "status" "--porcelain") ""))))

(ert-deftest syringe-test-saved-when-idle ()
  "A change waits for Emacs to be idle, but not when the file is needed.
Writing the files takes long where they are on the network, so the
key that changes the review does not write them."
  (syringe-test-with-repository
    (syringe-test-start)
    (let* ((file syringe--file)
           (on-disk (lambda ()
                      (length (plist-get (read (syringe--read-text file))
                                         :conversations)))))
      (syringe-test-saved)
      (should-not syringe--save-timer)
      (syringe-test-dot 10)
      (should (= (funcall on-disk) 0))
      (should (memq syringe--save-timer timer-idle-list))
      ;; The saved reviews are listed to be read.
      (syringe--review-files 'git syringe-test-root)
      (should (= (funcall on-disk) 1))
      (should-not syringe--save-timer)
      ;; A review that is closed has nothing left to save.
      (syringe-test-dot 30)
      (should (= (funcall on-disk) 1))
      (syringe--close-review)
      (should (= (funcall on-disk) 2))
      (should-not syringe--save-timer))))

(ert-deftest syringe-test-restore ()
  "A saved review is opened from the list, with its conversations and dots."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-diff "CHANGED ten")
    (syringe-toggle-dot)
    (syringe-test-say "why ten?")
    (syringe-test-answer "because")
    (syringe-test-in-diff "-fn function_40")
    (syringe-toggle-dot)
    (let ((in-diff (syringe-test-dots syringe--diff-buffer)))
      (should (= (length in-diff) 2))
      (syringe--close-review)
      (should-not syringe--conversations)
      (should-not (syringe-test-dots syringe--diff-buffer))
      (should-not (syringe-test-dots (syringe-test-main)))
      (let ((offered (syringe-test-choose
                      0 (lambda () (syringe-restore syringe-test-root)))))
        (should (= (length offered) 1))
        (should (string-search "since HEAD~1" (car offered)))
        (should (string-search "2 conversations" (car offered))))
      (should (equal (mapcar #'syringe-conversation-title
                             syringe--conversations)
                     '("src/main.rs:40 (removed)" "src/main.rs:10")))
      (should (equal (syringe-conversation-messages
                      (cadr syringe--conversations))
                     '((user . "why ten?") (robot . "because"))))
      (should (equal (syringe-test-dots syringe--diff-buffer) in-diff))
      (should (equal (syringe-test-dots (syringe-test-main)) '(10)))
      ;; The robot has read the change and is not asked to read it again.
      (should-not syringe-test-sent))))

(ert-deftest syringe-test-start-again ()
  "Starting a review of a commit that has a review opens that review."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (let ((file syringe--file))
      ;; While the review is open:
      (syringe-start syringe-test-root "HEAD~1")
      (should (equal syringe--file file))
      (should (= (length syringe--conversations) 1))
      ;; And after it was closed:
      (syringe--close-review)
      (syringe-start syringe-test-root "HEAD~1")
      (should (equal syringe--file file))
      (should (= (length syringe--conversations) 1))
      (should (equal (syringe-test-dots (syringe-test-main)) '(30)))
      (should-not syringe-test-sent)
      ;; A review of the unstaged changes is another review.
      (syringe-test-write "notes.txt" "not committed\n" t)
      (syringe-start syringe-test-root)
      (syringe-test-answer "ready")
      (should-not (equal syringe--file file))
      (should (eq (plist-get syringe--about :kind) 'unstaged))
      (should-not syringe--conversations)
      (syringe-start syringe-test-root "HEAD~1")
      (should (equal syringe--file file))
      (should (= (length syringe--conversations) 1))
      ;; So is a review since another revision, on the same commit.
      (syringe-start syringe-test-root "HEAD")
      (should-not (equal syringe--file file))
      (should (equal (plist-get syringe--about :kind) "HEAD"))
      (should-not syringe--conversations))))

(ert-deftest syringe-test-diff-follows-code ()
  "The diff is taken again after an edit, and the conversations stay."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-diff "CHANGED ten")
    (syringe-toggle-dot)
    (let ((conversation (car syringe--conversations)))
      (syringe-test-edit-main (lambda () (insert "// new\n")))
      ;; Saving asks for the diff once Emacs is idle; do not wait for that.
      (should (timerp syringe--refresh-timer))
      (syringe--refresh-if-current)
      (should (string-search "\n+// new\n" (syringe-test-diff)))
      (should (equal (syringe--read-text (syringe--diff-file syringe--file))
                     (syringe-test-diff)))
      (should (equal (syringe-conversation-title conversation)
                     "src/main.rs:11"))
      (with-current-buffer syringe--diff-buffer
        (goto-char (overlay-start
                    (syringe-conversation-diff-dot conversation)))
        (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                       (concat "+" (syringe-test-line 10 "CHANGED ten"))))))))

(ert-deftest syringe-test-other-commit ()
  "A review keeps its diff when its commit is left, until it is carried over."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (let ((commit (plist-get syringe--about :commit)))
      (syringe-test-write "notes.txt" "fourth note\n" t)
      (syringe-test-git "commit" "-q" "--all" "-m" "three")
      (syringe--refresh-if-current)
      (should (string-search "CHANGED ten" (syringe-test-diff)))
      ;; `g' in the diff offers to carry the review over.
      (setq syringe-test-yes nil)
      (with-current-buffer syringe--diff-buffer
        (should-error (revert-buffer) :type 'user-error))
      (should (equal (plist-get syringe--about :commit) commit))
      (should (string-search "CHANGED ten" (syringe-test-diff)))
      (setq syringe-test-yes t)
      (with-current-buffer syringe--diff-buffer
        (revert-buffer))
      (should (equal (plist-get syringe--about :commit)
                     (string-trim (syringe-test-git "rev-parse" "HEAD"))))
      (should-not (string-search "CHANGED ten" (syringe-test-diff)))
      (should (string-search "\n+fourth note\n" (syringe-test-diff)))
      (should (= (length syringe--conversations) 1))
      (should (equal (plist-get (syringe-test-saved) :about)
                     syringe--about)))))

;;;; Conversations with the robot

(defun syringe-test-prompt ()
  "Return the oldest prompt that the fake robot has not answered yet."
  (nth 1 (car syringe-test-sent)))

(defun syringe-test-header (conversation)
  "Return the header line of the buffer of CONVERSATION."
  (with-current-buffer (syringe-conversation-buffer conversation)
    (syringe--chat-header)))

(defun syringe-test-dot-color (dot)
  "Return the face that DOT is drawn in."
  (get-text-property
   0 'face (cadr (get-text-property 0 'display
                                    (overlay-get dot 'before-string)))))

(ert-deftest syringe-test-robot-reads-change ()
  "When a review starts, one robot session is told to read the change."
  (syringe-test-with-repository
    (syringe-start syringe-test-root "HEAD~1")
    (should (= (length syringe-test-sent) 1))
    (should (equal (caar syringe-test-sent) syringe--session))
    (should (string-search "\"git diff HEAD~1\"" (syringe-test-prompt)))
    (should (string-search "Help me think, don't think for me."
                           (syringe-test-prompt)))
    (should (equal (syringe--session-indicator) " [robot: reading the diff]"))
    (syringe-test-answer "ready")
    (should (equal (syringe--session-indicator) " [robot: ready]"))
    ;; A review of the unstaged changes names another command.
    (syringe-test-write "notes.txt" "not committed\n" t)
    (syringe-start syringe-test-root)
    (should (string-search "\"git diff\"" (syringe-test-prompt)))
    (should-not (string-search "HEAD~1" (syringe-test-prompt)))))

(ert-deftest syringe-test-first-message ()
  "The first message of a conversation says which line it is about."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-say "why?")
      ;; It goes to the session that read the change.
      (should (equal (caar syringe-test-sent) syringe--session))
      (should (equal (syringe-test-prompt)
                     (concat "This is a new conversation, about "
                             "src/main.rs:30.  The line is:\n"
                             (syringe-test-line 30)
                             "\n\nMy message:\nwhy?")))
      (syringe-test-answer "because")
      (should (equal (syringe-conversation-messages conversation)
                     '((user . "why?") (robot . "because"))))
      ;; The next message of the conversation goes there as it is.
      (syringe-test-say "and then?")
      (should (equal (seq-take (car syringe-test-sent) 2)
                     (list syringe--session "and then?"))))))

(ert-deftest syringe-test-states ()
  "A conversation is thinking, read, unread or failed, and its dot shows it."
  (syringe-test-with-repository
    (syringe-test-start)
    (let* ((conversation (syringe-test-dot 30))
           (state (lambda () (syringe-conversation-state conversation)))
           (color (lambda ()
                    (syringe-test-dot-color
                     (syringe-conversation-code-dot conversation)))))
      (should (eq (funcall color) 'syringe-dot))
      (syringe-test-say "why?")
      (should (eq (funcall state) 'thinking))
      (should (eq (funcall color) 'syringe-dot-thinking))
      (should (string-search "thinking"
                             (syringe-test-header conversation)))
      ;; While the robot thinks, nothing can be typed or sent.
      (should buffer-read-only)
      (should-error (syringe-chat-send) :type 'user-error)
      ;; What the robot is doing shows in the header line.
      (funcall (nth 2 (car syringe-test-sent)) "reading src/main.rs")
      (should (string-search "reading src/main.rs"
                             (syringe-test-header conversation)))
      ;; An answer that arrives while you are in the conversation is read.
      (syringe-test-answer "because")
      (should (eq (funcall state) 'read))
      (should (eq (funcall color) 'syringe-dot))
      (should-not buffer-read-only)
      ;; One that arrives while you are elsewhere is unread until you go
      ;; to the conversation.
      (syringe-test-say "and then?")
      (syringe-test-in-code "src/main.rs" 1)
      (syringe-test-answer "nothing")
      (should (eq (funcall state) 'unread))
      (should (eq (funcall color) 'syringe-dot-unread))
      (syringe-test-in-code "src/main.rs" 30)
      (syringe-open-conversation)
      (should (eq (funcall state) 'read))
      ;; A failure is shown in the conversation.
      (syringe-test-say "once more?")
      (syringe-test-answer "no network" t)
      (should (eq (funcall state) 'error))
      (should (eq (funcall color) 'syringe-dot-error))
      (should (string-search "failed" (syringe-test-header conversation)))
      (should (equal (car (last (syringe-conversation-messages conversation)))
                     '(error . "no network"))))))

(ert-deftest syringe-test-first-message-fails ()
  "After a first message that failed, the conversation starts over."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (syringe-test-say "why?")
    (syringe-test-answer "no network" t)
    ;; The robot may never have heard what the conversation is about.
    (syringe-test-say "why, again?")
    (should (string-prefix-p "This is a new conversation, about src/main.rs:30."
                             (syringe-test-prompt)))))

(ert-deftest syringe-test-message-waits ()
  "A message that is sent while the robot reads the change waits for that."
  (syringe-test-with-repository
    (syringe-start syringe-test-root "HEAD~1")
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-say "why?")
      ;; Only the reading of the change is on its way.
      (should (= (length syringe-test-sent) 1))
      (should (eq (syringe-conversation-state conversation) 'thinking))
      (should (string-search "waiting" (syringe-test-header conversation)))
      (syringe-test-answer "ready")
      (should (= (length syringe-test-sent) 1))
      (should (string-suffix-p "My message:\nwhy?" (syringe-test-prompt))))))

(ert-deftest syringe-test-robot-cannot-read-change ()
  "If the robot could not read the change, a message fails and says why."
  (syringe-test-with-repository
    (syringe-start syringe-test-root "HEAD~1")
    (syringe-test-answer "no network" t)
    (should (equal (syringe--session-indicator) " [robot: failed]"))
    (let ((conversation (syringe-test-dot 30)))
      (syringe-test-say "why?")
      (should-not syringe-test-sent)
      (should (eq (syringe-conversation-state conversation) 'error))
      (pcase-let ((`(,role . ,text)
                   (car (last (syringe-conversation-messages conversation)))))
        (should (eq role 'error))
        (should (string-search "no network" text))))))

(ert-deftest syringe-test-conversations-in-turn ()
  "A message says so when it goes to another conversation than the last."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((first (syringe-test-dot 5))
          (second (syringe-test-dot 30)))
      (syringe--open-chat first)
      (syringe-test-say "what is five?")
      (syringe-test-answer "a function")
      ;; Another conversation, in the same session.
      (syringe--open-chat second)
      (syringe-test-say "and thirty?")
      (should (equal (caar syringe-test-sent) syringe--session))
      (should (string-prefix-p
               "This is a new conversation, about src/main.rs:30."
               (syringe-test-prompt)))
      (syringe-test-answer "another function")
      ;; A message that goes on where the last one was says nothing more.
      (syringe-test-say "sure?")
      (should (equal (syringe-test-prompt) "sure?"))
      (syringe-test-answer "yes")
      ;; Back in the first conversation.
      (syringe--open-chat first)
      (syringe-test-say "more?")
      (should (equal (syringe-test-prompt)
                     (concat "Back to the conversation about src/main.rs:5."
                             "\n\nMy message:\nmore?")))
      ;; A message that failed may not have reached the robot, so the
      ;; next one says again where it belongs.
      (syringe-test-answer "no network" t)
      (syringe-test-say "more, please?")
      (should (string-prefix-p "Back to the conversation about src/main.rs:5."
                               (syringe-test-prompt)))
      (syringe-test-answer "there is no more")
      ;; Back in the second one, whose line has moved in the meantime.
      (syringe-test-edit-main (lambda () (insert "// one\n// two\n")))
      (syringe--open-chat second)
      (syringe-test-say "still sure?")
      (should (equal (syringe-test-prompt)
                     (concat "Back to the conversation about src/main.rs:30."
                             "  The line this conversation is about has "
                             "moved: it is now src/main.rs:32."
                             "\n\nMy message:\nstill sure?"))))))

(ert-deftest syringe-test-one-message-at-a-time ()
  "The robot works on one message, and the others wait for their turn."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((first (syringe-test-dot 5))
          (second (syringe-test-dot 30))
          (third (syringe-test-dot 50))
          (stale nil))
      (pcase-dolist (`(,conversation . ,text)
                     `((,first . "one?") (,second . "two?") (,third . "three?")))
        (syringe--open-chat conversation)
        (syringe-test-say text))
      ;; Only the first message is with the robot.
      (should (= (length syringe-test-sent) 1))
      (should (string-suffix-p "one?" (syringe-test-prompt)))
      (dolist (conversation (list second third))
        (should (eq (syringe-conversation-state conversation) 'thinking))
        (should (string-search "waiting for the robot to answer in \
src/main.rs:5"
                               (syringe-test-header conversation))))
      ;; A conversation that is removed while it waits is never sent.
      (syringe--delete-conversation second)
      (syringe-test-answer "the first answer")
      (should (= (length syringe-test-sent) 1))
      (should (string-suffix-p "three?" (syringe-test-prompt)))
      (should-not (string-search "waiting"
                                 (syringe-test-header third)))
      ;; Removing the conversation that the robot is working on frees
      ;; the robot for the message that waits.
      (syringe--open-chat first)
      (syringe-test-say "one more?")
      (should (= (length syringe-test-sent) 1))
      (setq stale (pop syringe-test-sent))
      (syringe--delete-conversation third)
      (should (= (length syringe-test-sent) 1))
      (should (string-suffix-p "one more?" (syringe-test-prompt)))
      ;; What the stopped robot still says about the removed one changes
      ;; nothing.
      (funcall (nth 3 stale) t "too late")
      (should (eq (syringe-conversation-state first) 'thinking))
      (should (= (length syringe-test-sent) 1))
      (syringe-test-answer "the last answer")
      (should (equal (car (last (syringe-conversation-messages first)))
                     '(robot . "the last answer"))))))

(ert-deftest syringe-test-abort ()
  "A message that you stop gets a note in place of an answer, not a failure."
  (syringe-test-with-repository
    (syringe-test-start)
    (let* ((conversation (syringe-test-dot 30))
           (state (lambda () (syringe-conversation-state conversation)))
           (last-message
            (lambda ()
              (car (last (syringe-conversation-messages conversation))))))
      ;; There is nothing to stop yet.
      (should-error (syringe-chat-abort) :type 'user-error)
      (syringe-test-say "why?")
      (syringe-chat-abort)
      ;; The robot is not free before it has stopped.
      (should (eq (funcall state) 'thinking))
      (should (string-search "stopping" (syringe-test-header conversation)))
      (should buffer-read-only)
      ;; The engine reports a robot that has stopped as one that failed.
      (syringe-test-answer "Copilot gave no answer" t)
      (should (equal (syringe-conversation-messages conversation)
                     '((user . "why?")
                       (error . "Interrupted before the robot answered."))))
      (should (eq (funcall state) 'read))
      (should (eq (syringe-test-dot-color
                   (syringe-conversation-code-dot conversation))
                  'syringe-dot))
      (should-not (string-search "failed" (syringe-test-header conversation)))
      (should-not buffer-read-only)
      ;; The note is written as an error is.
      (goto-char (point-min))
      (search-forward "Interrupted")
      (should (eq (get-text-property (point) 'face) 'syringe-error))
      ;; The robot may never have heard the message.
      (syringe-test-say "why, again?")
      (should (string-prefix-p "This is a new conversation, about src/main.rs:30."
                               (syringe-test-prompt)))
      ;; An answer that comes although the robot was told to stop is an
      ;; answer.
      (syringe-chat-abort)
      (syringe-test-answer "because")
      (should (equal (funcall last-message) '(robot . "because")))
      ;; After that a failure is a failure again.
      (syringe-test-say "and then?")
      (syringe-test-answer "no network" t)
      (should (eq (funcall state) 'error))
      (should (equal (funcall last-message) '(error . "no network"))))))

(ert-deftest syringe-test-abort-waiting ()
  "A message that you stop while it waits for the robot is never sent."
  (syringe-test-with-repository
    (syringe-test-start)
    (let ((first (syringe-test-dot 5))
          (second (syringe-test-dot 30)))
      (syringe--open-chat first)
      (syringe-test-say "one?")
      (syringe--open-chat second)
      (syringe-test-say "two?")
      (syringe-chat-abort)
      (should (equal (syringe-conversation-messages second)
                     '((user . "two?")
                       (error . "Interrupted before the robot answered."))))
      (should (eq (syringe-conversation-state second) 'read))
      ;; The robot goes on with the message that it is working on.
      (should (eq (syringe-conversation-state first) 'thinking))
      (should (= (length syringe-test-sent) 1))
      (syringe-test-answer "the first answer")
      (should (equal (car (last (syringe-conversation-messages first)))
                     '(robot . "the first answer")))
      (should-not syringe-test-sent))))

(ert-deftest syringe-test-line-told ()
  "A message says so when its line has moved, changed or got lost."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (syringe-test-say "why?")
    (syringe-test-answer "because")
    (pcase-dolist
        (`(,edit ,told)
         `((,(lambda () (insert "// one\n// two\n"))
            "The line this conversation is about has moved: it is now \
src/main.rs:32.")
           ;; Nothing has happened to the line since the last message.
           (ignore nil)
           (,(lambda ()
               (search-forward "line 30")
               (replace-match "another text"))
            ,(concat "The line this conversation is about has changed.  \
It is now src/main.rs:32 and reads:\n"
                     (syringe-test-line 30 "another text")))
           (,(lambda ()
               (search-forward "another text")
               (delete-region (pos-bol) (pos-bol 2)))
            "The line this conversation is about is no longer in the \
code: it was deleted or rewritten.")))
      (syringe-test-edit-main edit)
      (syringe-test-say "and now?")
      (should (equal (syringe-test-prompt)
                     (if told
                         (concat told "\n\nMy message:\nand now?")
                       "and now?")))
      (syringe-test-answer "I see"))))

(ert-deftest syringe-test-links ()
  "A reference to a line of a file in an answer is a link to that line."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    ;; A conversation without an answer has no links.
    (should-error (syringe-next-link) :type 'user-error)
    (syringe-test-say "where? src/main.rs:20 maybe")
    (syringe-test-answer
     "Look at src/main.rs:10 and notes.txt:2, not at nowhere.rs:3 or 12:30.")
    ;; Only what names a file of the repository is a link, and only in
    ;; what the robot wrote.
    (goto-char (point-min))
    (let ((links nil))
      (while (forward-button 1 nil nil t)
        (push (button-label (button-at (point))) links))
      (should (equal (nreverse links) '("src/main.rs:10" "notes.txt:2"))))
    ;; After the last link comes the first.
    (goto-char (point-max))
    (syringe-next-link)
    (should (equal (button-label (button-at (point))) "src/main.rs:10"))
    (syringe-previous-link)
    (should (equal (button-label (button-at (point))) "notes.txt:2"))
    ;; A link leads out of the popup and pins the conversation, which
    ;; so stays on the screen, beside the window of the code.  The
    ;; keyboard is sent after the cursor: a terminal has one for all
    ;; its frames, but a window system would leave it with the popup.
    (should (syringe--in-popup-p))
    (should-not syringe--pinned)
    (let* ((main (frame-parent))
           (sent nil)
           (send (symbol-function 'select-frame-set-input-focus)))
      (cl-letf (((symbol-function 'select-frame-set-input-focus)
                 (lambda (frame &rest rest)
                   (push frame sent)
                   (apply send frame rest))))
        (push-button))
      (should (equal sent (list main))))
    (should (file-equal-p buffer-file-name (syringe-test-path "notes.txt")))
    (should (= (line-number-at-pos) 2))
    (should (eq (syringe--window-role (selected-window)) 'code))
    (run-hooks 'post-command-hook)
    (let ((conversation (car syringe--conversations)))
      (should (eq syringe--pinned conversation))
      (should (eq (syringe-test-popup) conversation))
      (should (frame-parameter syringe--popup 'syringe-pinned))
      (should (eq (frame-parameter syringe--popup 'syringe-beside)
                  (selected-window)))
      ;; A link in a conversation that is pinned already leaves it so.
      (syringe-open-conversation)
      (syringe-next-link)
      (push-button)
      (run-hooks 'post-command-hook)
      (should (file-equal-p buffer-file-name (syringe-test-path "src/main.rs")))
      (should (= (line-number-at-pos) 10))
      (should (eq syringe--pinned conversation))
      (should (eq (syringe-test-popup) conversation))
      ;; The command that pins lets the conversation go.  It then
      ;; closes, as it does on any line without a dot.
      (syringe-pin-conversation)
      (should-not syringe--pinned)
      (should-not (syringe-test-popup)))))

(ert-deftest syringe-test-closed-while-thinking ()
  "A review that is closed while the robot thinks opens with a failure."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 30)
    (syringe-test-say "why?")
    (let ((answer-late (nth 3 (car syringe-test-sent))))
      (syringe--close-review)
      ;; What the stopped robot still says is ignored.
      (funcall answer-late t "too late")
      (should-not syringe--conversations)
      (syringe-start syringe-test-root "HEAD~1")
      (let ((conversation (car syringe--conversations)))
        (should (eq (syringe-conversation-state conversation) 'error))
        (should (equal (mapcar #'car
                               (syringe-conversation-messages conversation))
                       '(user error)))))))

;;;; The engine

;; These tests run the real functions of the engine, with a shell
;; script in the place of Copilot.

(defun syringe-test-run-engine (script &optional when-busy)
  "Send a prompt with `syringe-engine-send' to SCRIPT in place of Copilot.
SCRIPT is the text of a shell script.  Wait until it has ended and
return (ARGUMENTS ACTIVITIES OK TEXT): the arguments it was run
with, what `syringe-engine-send' reported as activity, and what it
reported at the end.  The script runs in a scratch directory, which
it can name as $PWD.  WHEN-BUSY, if given, is called once with the
process, as soon as an activity of the script has been reported."
  (ert-with-temp-directory directory
    (let* ((syringe-copilot-program (expand-file-name "copilot" directory))
           (arguments (expand-file-name "arguments" directory))
           (activities nil)
           (result nil))
      (write-region (concat "#!/bin/sh\n"
                            "printf '%s\\n' \"$@\" > arguments\n"
                            script)
                    nil syringe-copilot-program nil 'silent)
      (set-file-modes syringe-copilot-program #o700)
      (let ((process (syringe-engine-send
                      "the-session" "the prompt" directory
                      (lambda (activity) (push activity activities))
                      (lambda (ok text) (setq result (list ok text))))))
        (with-timeout (30 (error "The script has not ended"))
          (while (not result)
            (accept-process-output process 0.1)
            (when (and when-busy activities)
              (funcall (prog1 when-busy (setq when-busy nil)) process)))))
      (cons (split-string (with-temp-buffer
                            (insert-file-contents arguments)
                            (buffer-string))
                          "\n" t)
            (cons (nreverse activities) result)))))

(ert-deftest syringe-test-engine-send ()
  "The engine runs Copilot read-only and takes its last message as the answer."
  (skip-unless (executable-find "sh"))
  (pcase-let ((`(,arguments ,activities ,ok ,text)
               (syringe-test-run-engine "cat <<END
{\"type\":\"tool.execution_start\",\"data\":{\"toolName\":\"view\",\
\"arguments\":{\"path\":\"$PWD/src/main.rs\"}}}
{\"type\":\"assistant.message\",\"data\":{\"content\":\"Let me look.\"}}
{\"type\":\"tool.execution_start\",\"data\":{\"toolName\":\"shell\",\
\"arguments\":{\"command\":\"git log -1\"}}}
{\"type\":\"assistant.message\",\"data\":{\"content\":\"\"}}
{\"type\":\"assistant.message\",\"data\":{\"content\":\"The answer.\\\\n\"}}
END
")))
    (should ok)
    (should (equal text "The answer."))
    (should (equal activities '("view src/main.rs" "shell git log -1")))
    ;; The session and the prompt are passed on.
    (should (equal (cadr (member "--session-id" arguments)) "the-session"))
    (should (equal (cadr (member "-p" arguments)) "the prompt"))
    ;; The robot may write its notes and no other file.
    (should (equal (seq-filter (lambda (argument)
                                 (string-match-p "write" argument))
                               arguments)
                   '("--allow-tool=write(syringe-notes.md)")))))

(ert-deftest syringe-test-engine-fails ()
  "The engine reports why Copilot failed, or that it gave no answer."
  (skip-unless (executable-find "sh"))
  (pcase-dolist (`(,script . ,why)
                 '(("echo 'Error: not logged in'\nexit 1\n"
                    . "Error: not logged in")
                   ;; It worked, by its exit status, but said nothing.
                   ("exit 0\n" . "Copilot gave no answer")))
    (pcase-let ((`(,_arguments ,_activities ,ok ,text)
                 (syringe-test-run-engine script)))
      (should-not ok)
      (should (equal text why))))
  ;; A program that is not there is an error at once.
  (let ((syringe-copilot-program "syringe-test-no-such-program"))
    (should-error (syringe-engine-send "the-session" "the prompt"
                                       temporary-file-directory
                                       #'ignore #'ignore))))

(ert-deftest syringe-test-engine-stop ()
  "A robot that is told to stop ends by itself, and that is a failure."
  (skip-unless (executable-find "sh"))
  (pcase-let ((`(,_arguments ,_activities ,ok ,text)
               (syringe-test-run-engine "trap 'echo stopped; exit 130' INT
cat <<END
{\"type\":\"assistant.message\",\"data\":{\"content\":\"Let me look.\"}}
{\"type\":\"tool.execution_start\",\"data\":{\"toolName\":\"shell\"}}
END
while :; do sleep 1; done
"
                                        #'syringe-engine-stop)))
    (should-not ok)
    ;; The script was not killed: it had the time to say this.  What it
    ;; wrote before it was stopped is no answer.
    (should (equal text "stopped"))))

(ert-deftest syringe-test-engine-sessions ()
  "A new session has a name of its own, in the form of a UUID."
  (let ((sessions (cl-loop repeat 200 collect (syringe-engine-new-session))))
    (dolist (session sessions)
      (should (string-match-p
               (rx bos (= 8 hex) "-" (= 4 hex) "-4" (= 3 hex) "-"
                   (any "89ab") (= 3 hex) "-" (= 12 hex) eos)
               session)))
    (should (= (length (delete-dups sessions)) 200))))

(ert-deftest syringe-test-engine-activity ()
  "What the robot is doing is told in a few words, on one line."
  (pcase-dolist
      (`(,data . ,activity)
       '((((toolName . "view") (arguments (path . "/repo/src/main.rs")))
          . "view src/main.rs")
         ;; A title is better than a name.
         (((toolTitle . "Read") (toolName . "view")
           (arguments (path . "/repo/notes.txt")))
          . "Read notes.txt")
         (((toolName . "shell") (arguments (command . "git log\n  -1")))
          . "shell git log   -1")
         (((toolName . "grep") (arguments (pattern . "fn main")))
          . "grep fn main")
         (((toolName . "think")) . "think")))
    (should (equal (syringe-copilot--activity data "/repo/") activity)))
  ;; A long command is cut short.
  (should (<= (length (syringe-copilot--activity
                       `((toolName . "shell")
                         (arguments (command . ,(make-string 200 ?x))))
                       "/repo/"))
              70)))

;;;; The list of dots

(ert-deftest syringe-test-list ()
  "The list of dots has what needs attention first and jumps to the choice."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 5)
    (syringe-test-say "what is five?")
    (syringe-test-answer "a function")
    (syringe-test-dot 20)
    (syringe-test-say "what is twenty?")
    (syringe-test-answer "no network" t)
    (let ((unread (syringe-test-dot 35)))
      (syringe-test-say "what is thirty-five?")
      (syringe-test-in-code "src/main.rs" 1)
      (syringe-test-answer "a function too")
      (syringe-test-dot 50)
      (syringe-test-say "what is fifty?")
      (syringe-test-in-code "src/main.rs" 1)
      (let ((offered (syringe-test-choose 0 #'syringe-list-dots)))
        (should (= (length offered) 4))
        (pcase-dolist (`(,line . ,parts)
                       (cl-mapcar
                        #'cons offered
                        '(("unread" "src/main.rs:35" "what is thirty-five?")
                          ("failed" "src/main.rs:20" "what is twenty?")
                          ("thinking" "src/main.rs:50" "what is fifty?")
                          ("src/main.rs:5" "what is five?"))))
          (dolist (part parts)
            (should (string-search part line)))))
      ;; The choice was the unread one: point is on its dot, the popup
      ;; shows its conversation, and it is read now.
      (should (eq (current-buffer) (syringe-test-main)))
      (should (= (line-number-at-pos) 35))
      (should (eq (syringe-test-popup) unread))
      (should (eq (syringe-conversation-state unread) 'read)))))

(ert-deftest syringe-test-list-from-diff ()
  "From the diff the list goes to the dot in the diff, else to the code."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-dot 10)
    (syringe-test-dot 30)
    (syringe-test-in-diff "+third note")
    (syringe-test-choose "src/main.rs:10" #'syringe-list-dots)
    (should (equal (buffer-name) syringe--diff-buffer))
    (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                   (concat "+" (syringe-test-line 10 "CHANGED ten"))))
    ;; A line that the diff does not have is gone to in its file.
    (syringe-test-choose "src/main.rs:30" #'syringe-list-dots)
    (should (eq (current-buffer) (syringe-test-main)))
    (should (= (line-number-at-pos) 30))
    ;; From the code, the line that is in both is gone to in the code.
    (syringe-test-choose "src/main.rs:10" #'syringe-list-dots)
    (should (eq (current-buffer) (syringe-test-main)))
    (should (= (line-number-at-pos) 10))))

(ert-deftest syringe-test-conversation-without-dot ()
  "A conversation whose line left the diff is reached and removed all the same."
  (syringe-test-with-repository
    (syringe-test-start)
    (syringe-test-in-diff "-fn function_40")
    (syringe-toggle-dot)
    (syringe-test-say "why removed?")
    (syringe-test-answer "nothing uses it")
    (let ((conversation (car syringe--conversations)))
      ;; Put the removed line back: the diff does not have it any more.
      (syringe-test-in-code "src/main.rs" 1)
      (syringe-test-edit-main (lambda ()
                                (forward-line 39)
                                (insert (syringe-test-line 40) "\n")))
      (syringe--refresh-if-current)
      (should (syringe-conversation-lost conversation))
      (should-not (syringe--live-dots conversation))
      (let ((offered (syringe-test-choose 0 #'syringe-list-dots)))
        (should (string-search "lost" (car offered))))
      ;; Without a dot to go to, the list goes to the conversation.
      (should (syringe--in-popup-p))
      (should (eq syringe--conversation conversation))
      ;; There the command that removes a dot removes the conversation,
      ;; and the popup goes with it.
      (syringe-toggle-dot)
      (should (= (length syringe-test-asked) 1))
      (should-not syringe--conversations)
      (should-not (syringe--popup-open-p))
      (should-not (syringe--in-popup-p)))))

;;;; The gh program

;; These tests run the real functions that reach GitHub, on what gh
;; would print or with a shell script in the place of gh.

(ert-deftest syringe-test-github-parse ()
  "What GitHub says of a pull request becomes comments and threads."
  (let* ((comment (lambda (id author body state)
                    `((id . ,id) (author (login . ,author)) (body . ,body)
                      (createdAt . "2026-11-30T09:00:00Z") (state . ,state)
                      (url . "u")
                      (diffHunk . "@@ -1,3 +1,3 @@\n one\n-old\n+two\n three")
                      (originalCommit (oid . "abc")))))
         (review (lambda (id body state when)
                   `((id . ,id) (author (login . "piodul")) (body . ,body)
                     (state . ,state) (submittedAt . ,when) (url . "u"))))
         (thread (lambda (id side resolved)
                   `((id . ,id) (isResolved . ,resolved) (isOutdated . nil)
                     (path . "a.c") (originalLine . 3)
                     (originalStartLine . ,(and resolved 2))
                     (diffSide . ,side)
                     (subjectType . "LINE")
                     (resolvedBy . ,(and resolved '((login . "anna"))))
                     (comments
                      (nodes ,(funcall comment "C1" "piodul" "Hm." "SUBMITTED")
                             ,(funcall comment "C2" "me" "Mine." "PENDING"))))))
         (page (lambda (threads)
                 `((data
                    (viewer (login . "me"))
                    (repository
                     (pullRequest
                      (id . "P") (title . "T") (body . "B") (state . "OPEN")
                      (url . "u") (headRefOid . "h") (baseRefOid . "b")
                      (author (login . "anna"))
                      (commits (nodes ((commit (oid . "h")
                                               (messageHeadline . "s")))))
                      (comments
                       (nodes ((id . "G") (author) (body . "General.")
                               (createdAt . "2026-11-30T10:00:00Z")
                               (url . "u"))))
                      (reviews
                       (nodes ,(funcall review "R1" "Good." "APPROVED"
                                        "2026-11-30T08:00:00Z")
                              ,(funcall review "R2" "" "COMMENTED"
                                        "2026-11-30T08:30:00Z")
                              ,(funcall review "R3" "" "PENDING" nil)))
                      (reviewThreads (nodes ,@threads))))))))
         (pull (syringe-github--pull-request
                (list (funcall page (list (funcall thread "T1" "RIGHT" nil)))
                      (funcall page (list (funcall thread "T2" "LEFT" t))))))
         (threads (plist-get pull :threads)))
    (should (equal (plist-get pull :state) 'open))
    (should (equal (plist-get pull :viewer) "me"))
    (should (equal (plist-get pull :commits) '(("h" . "s"))))
    ;; The pending review is yours; it is named and not listed.  A review
    ;; without words, which a lone comment makes, is not listed either.
    (should (equal (plist-get pull :review) "R3"))
    (should (equal (mapcar #'syringe-comment-id (plist-get pull :comments))
                   '("R1" "G")))
    (should (equal (syringe-comment-state (car (plist-get pull :comments)))
                   'approved))
    (should (equal (syringe-comment-author (cadr (plist-get pull :comments)))
                   "ghost"))
    ;; The threads of every page.
    (should (equal (mapcar #'syringe-thread-id threads) '("T1" "T2")))
    (let ((right (car threads))
          (left (cadr threads)))
      ;; The line of a thread is the last one of the part of the diff,
      ;; on the side of the thread.
      (should (equal (syringe-thread-text right) "three"))
      (should (equal (syringe-thread-above right) '("two" "one")))
      (should (equal (syringe-thread-text left) "three"))
      (should (equal (syringe-thread-above left) '("old" "one")))
      (should (equal (syringe-thread-line right) 3))
      (should-not (syringe-thread-start right))
      (should (equal (syringe-thread-start left) 2))
      (should (equal (syringe-thread-commit right) "abc"))
      (should-not (syringe-thread-resolved right))
      (should (equal (syringe-thread-resolved left) "anna"))
      (should (equal (mapcar #'syringe-comment-state
                             (syringe-thread-comments right))
                     '(submitted pending))))))

(ert-deftest syringe-test-github-load ()
  "A pull request is loaded whole, also a list of which GitHub gives a page."
  (ert-with-temp-directory directory
    (let* ((syringe-gh-program (expand-file-name "gh" directory))
           (list (lambda (more &rest items)
                   `((pageInfo (hasNextPage . ,(or more :false))
                               (endCursor . "CURSOR"))
                     (nodes . ,(vconcat items)))))
           (review (lambda (id)
                     `((id . ,id) (author (login . "piodul")) (body . "Good.")
                       (state . "APPROVED")
                       (submittedAt . ,(concat "2026-11-30T0" id)) (url . "u"))))
           (result nil))
      (write-region
       (json-serialize
        `[((data
            (viewer (login . "me"))
            (repository
             (pullRequest
              (reviewThreads . ,(funcall list nil))
              (id . "PULL") (title . "T") (body . "B") (state . "OPEN")
              (url . "u") (headRefOid . "h") (baseRefOid . "b")
              (author (login . "anna"))
              (commits . ,(funcall list nil))
              (comments . ,(funcall list nil))
              (reviews . ,(funcall list t (funcall review "1")))))))])
       nil (expand-file-name "main.json" directory) nil 'silent)
      (write-region
       (json-serialize
        `[((data (node (reviews . ,(funcall list t (funcall review "2"))))))
          ((data (node (reviews . ,(funcall list nil (funcall review "3"))))))])
       nil (expand-file-name "rest.json" directory) nil 'silent)
      (write-region "#!/bin/sh
case \"$*\" in
  *'node(id'*) printf '%s\\n' \"$@\" > arguments; cat rest.json;;
  *) cat main.json;;
esac
"
                    nil syringe-gh-program nil 'silent)
      (set-file-modes syringe-gh-program #o700)
      (let ((process (syringe-github-load
                      directory 7
                      (lambda (ok pull) (setq result (list ok pull))))))
        (with-timeout (30 (error "The pull request has not arrived"))
          (while (not result)
            (accept-process-output process 0.1))))
      (should (car result))
      ;; The reviews of the first page and of the two pages after it.
      (should (equal (mapcar #'syringe-comment-id
                             (plist-get (cadr result) :comments))
                     '("1" "2" "3")))
      ;; The rest was asked of the pull request, after the first page.
      (should (equal (split-string (with-temp-buffer
                                     (insert-file-contents
                                      (expand-file-name "arguments" directory))
                                     (buffer-string))
                                   "\n" t)
                     '("api" "graphql" "--paginate" "--slurp"
                       "-f" "id=PULL" "-f" "endCursor=CURSOR"
                       "-f" "query=query($id:ID!,$endCursor:String){node(id:$id)\
{... on PullRequest{reviews(first:100,after:$endCursor){pageInfo{hasNextPage \
endCursor} nodes{id author{login} body state submittedAt url}}}}}"))))))

(ert-deftest syringe-test-github-gh ()
  "A change is sent to gh as a GraphQL mutation; a failure of gh is an error."
  (ert-with-temp-directory directory
    (let ((syringe-gh-program (expand-file-name "gh" directory))
          (arguments (expand-file-name "arguments" directory)))
      (write-region "#!/bin/sh
printf '%s\\n' \"$@\" > arguments
case \"$*\" in
  *resolveReviewThread*) echo '{\"errors\":[]}'; echo 'gh: no such thread' >&2; exit 1;;
  *'addPullRequestReviewThread(input'*) echo '{\"data\":{\"addPullRequestReviewThread\":{\"thread\":null}}}';;
  *submitPullRequestReview*) echo '{\"data\":{\"submitPullRequestReview\":{\"pullRequestReview\":{\"id\":\"R\"}}}}';;
  *) echo '{\"data\":{\"addPullRequestReviewThreadReply\":{\"comment\":{\"id\":\"C9\"}}}}';;
esac
"
                    nil syringe-gh-program nil 'silent)
      (set-file-modes syringe-gh-program #o700)
      (should (equal (syringe-github-reply directory "R" "T" "@file is not read")
                     '((comment (id . "C9")))))
      (should (equal (split-string (with-temp-buffer
                                     (insert-file-contents arguments)
                                     (buffer-string))
                                   "\n" t)
                     '("api" "graphql" "-f"
                       "query=mutation($review:ID!,$thread:ID!,$text:String!)\
{addPullRequestReviewThreadReply(input:{pullRequestReviewId:$review,\
pullRequestReviewThreadId:$thread,body:$text}){comment{id}}}"
                       "-f" "review=R" "-f" "thread=T"
                       "-f" "text=@file is not read")))
      ;; A variable without a value is declared all the same: the
      ;; mutation names it, and GitHub refuses a name that is not declared.
      (syringe-github-submit directory "P" "R" 'request-changes "")
      (should (equal (split-string (with-temp-buffer
                                     (insert-file-contents arguments)
                                     (buffer-string))
                                   "\n" t)
                     '("api" "graphql" "-f"
                       "query=mutation($review:ID!,\
$event:PullRequestReviewEvent!,$summary:String)\
{submitPullRequestReview(input:{pullRequestReviewId:$review,\
event:$event,body:$summary}){pullRequestReview{id}}}"
                       "-f" "review=R" "-f" "event=REQUEST_CHANGES")))
      (should (equal (cadr (should-error
                            (syringe-github-resolve directory "T" t)))
                     "GitHub refused: no such thread"))
      ;; For a line that it takes no comment on, GitHub does not fail.
      ;; It answers that it made no thread.  That is an error all the
      ;; same: the comment would count as saved, and its text be lost.
      (should (equal (cadr (should-error
                            (syringe-github-add-thread
                             directory "R" "src/main.rs" 3 'right "Kept?")))
                     "GitHub refused: it takes a comment only on a line \
that the changes of the pull request show"))
      (should (equal (cadr (should-error
                            (syringe-github-add-thread
                             directory "R" "src/main.rs" nil nil "Kept?")))
                     "GitHub refused: the pull request does not change \
this file")))))

;;;; GitHub

;; These tests have a fake GitHub: the functions that reach GitHub are
;; replaced, and one made-up pull request is kept in a variable.

(defvar syringe-test-pull nil
  "The pull request that the fake GitHub has; see `syringe-github--pull-request'.")

(defvar syringe-test-wrote nil
  "What was written to the fake GitHub, newest first, each (WHAT . ARGUMENTS).")

(defvar syringe-test-refuse nil
  "If non-nil, the fake GitHub refuses to add a thread to a line, and says this.")

(defun syringe-test-comment (id author body &optional state)
  "Return a comment with ID, AUTHOR, BODY and STATE, written a day ago."
  (syringe--comment-create
   :id id :author author :body body :state (or state 'submitted)
   :time (format-time-string "%FT%TZ" (time-subtract nil 86400) t)
   :url (concat "https://example.com/" id)))

(defun syringe-test-thread (id line text comments &rest slots)
  "Return a thread ID about LINE of src/main.rs, which reads TEXT.
COMMENTS are its comments.  SLOTS are more of its slots; with :side
`left' there, it is about a removed line."
  (apply #'syringe--thread-create
         ;; Of a slot that is given twice, the first one counts.
         (append slots
                 (list :id id :path "src/main.rs" :side 'right :line line
                       :text text :commit "c0ffee" :comments comments
                       :hunk (concat "@@ -1 +1 @@\n"
                                     (if (eq (plist-get slots :side) 'left)
                                         "-"
                                       "+")
                                     text)))))

(defun syringe-test-make-pull ()
  "Return the pull request that the fake GitHub starts with.
Thread T1 is on the reworded line 10, which the diff and the code
have.  T2 is on line 20, which only the code has.  T3 is on the
removed line 40.  T4 is on a line that is nowhere."
  (list :id "PULL" :title "Rework" :body "Why." :state 'open
        :url "https://example.com/pull" :author "anna" :viewer "me"
        :head (string-trim (syringe-test-git "rev-parse" "HEAD"))
        :base (string-trim (syringe-test-git "rev-parse" "HEAD~1"))
        :commits (list (cons (string-trim (syringe-test-git "rev-parse" "HEAD"))
                             "two"))
        :review nil
        :comments (list (syringe--comment-create
                         :id "G1" :author "bob" :body "A general comment."
                         :time "2026-11-29T10:00:00Z"
                         :url "https://example.com/G1")
                        (syringe-test-comment "R1" "piodul" "Fine." 'approved))
        :threads
        (list (syringe-test-thread
               "T1" 10 (syringe-test-line 10 "CHANGED ten")
               (list (syringe-test-comment "C1" "piodul" "Why ten?")
                     (syringe-test-comment "C2" "anna" "Because.")))
              (syringe-test-thread
               "T2" 20 (syringe-test-line 20)
               (list (syringe-test-comment "C3" "piodul" "And twenty?")))
              (syringe-test-thread
               "T3" 40 (syringe-test-line 40)
               (list (syringe-test-comment "C4" "bob" "Why remove it?"))
               :side 'left)
              (syringe-test-thread
               "T4" 30 "fn nowhere() {}"
               (list (syringe-test-comment "C5" "piodul" "Gone."))
               :outdated t))))

(defun syringe-test-find-thread (id)
  "Return thread ID of the fake GitHub."
  (seq-find (lambda (thread) (equal id (syringe-thread-id thread)))
            (plist-get syringe-test-pull :threads)))

(defun syringe-test-call-with-pull-request (function)
  "Call FUNCTION in a scratch repository whose commit is in a pull request.
The pull request is number 12 of the fake GitHub."
  (syringe-test-with-repository
    (let ((syringe-test-pull (syringe-test-make-pull))
          (syringe-test-wrote nil)
          (syringe-test-refuse nil)
          (count 0))
      (cl-letf* ((wrote (lambda (&rest what) (push what syringe-test-wrote)))
                 (mine (lambda (text)
                         (syringe-test-comment (format "NEW%d" (cl-incf count))
                                               "me" text 'pending)))
                 (comments (lambda ()
                             (mapcan (lambda (thread)
                                       (copy-sequence
                                        (syringe-thread-comments thread)))
                                     (plist-get syringe-test-pull :threads))))
                 ;; Nobody reads the terminal of the tests; drawing the
                 ;; frame on it again and again would fill it up.
                 ((symbol-function 'redisplay) #'ignore)
                 ((symbol-function 'syringe-github-find)
                  (lambda (_directory commit on-done)
                    (funcall wrote 'find commit)
                    (funcall on-done '((12 . "Rework")))))
                 ((symbol-function 'syringe-github-load)
                  (lambda (_directory _number on-done)
                    (funcall on-done t (copy-sequence syringe-test-pull))))
                 ((symbol-function 'syringe-github-start-review)
                  (lambda (_directory pull)
                    (funcall wrote 'start-review pull)
                    (plist-put syringe-test-pull :review "REVIEW")
                    "REVIEW"))
                 ((symbol-function 'syringe-github-add-thread)
                  (lambda (_directory review path line side text)
                    (funcall wrote 'add-thread review path line side text)
                    (when (and line syringe-test-refuse)
                      (error "GitHub refused: %s" syringe-test-refuse))
                    (let* ((left (eq side 'left))
                           (reads (and line
                                       (nth (1- line)
                                            (split-string
                                             (syringe-test-git
                                              "show"
                                              (concat (if left "HEAD~1:" "HEAD:")
                                                      path))
                                             "\n"))))
                           (comment (funcall mine text)))
                      (plist-put
                       syringe-test-pull :threads
                       (append (plist-get syringe-test-pull :threads)
                               (list (syringe--thread-create
                                      :id (concat "T-" (syringe-comment-id
                                                        comment))
                                      :path path :side side :line line
                                      :text reads :commit "c0ffee"
                                      :comments (list comment))))))))
                 ((symbol-function 'syringe-github-reply)
                  (lambda (_directory review thread text)
                    (funcall wrote 'reply review thread text)
                    (let ((thread (syringe-test-find-thread thread)))
                      (setf (syringe-thread-comments thread)
                            (append (syringe-thread-comments thread)
                                    (list (funcall mine text)))))))
                 ((symbol-function 'syringe-github-edit)
                  (lambda (_directory comment text)
                    (funcall wrote 'edit comment text)
                    (setf (syringe-comment-body
                           (seq-find (lambda (this)
                                       (equal comment (syringe-comment-id this)))
                                     (funcall comments)))
                          text)))
                 ((symbol-function 'syringe-github-delete)
                  (lambda (_directory comment)
                    (funcall wrote 'delete comment)
                    (dolist (thread (plist-get syringe-test-pull :threads))
                      (setf (syringe-thread-comments thread)
                            (seq-remove (lambda (this)
                                          (equal comment
                                                 (syringe-comment-id this)))
                                        (syringe-thread-comments thread))))
                    (plist-put syringe-test-pull :threads
                               (seq-filter #'syringe-thread-comments
                                           (plist-get syringe-test-pull
                                                      :threads)))))
                 ((symbol-function 'syringe-github-resolve)
                  (lambda (_directory thread resolve)
                    (funcall wrote 'resolve thread resolve)
                    (setf (syringe-thread-resolved
                           (syringe-test-find-thread thread))
                          (and resolve "me"))))
                 ((symbol-function 'syringe-github-submit)
                  (lambda (_directory pull review verdict summary)
                    (funcall wrote 'submit pull review verdict summary)
                    (dolist (comment (funcall comments))
                      (setf (syringe-comment-state comment) 'submitted))
                    (plist-put syringe-test-pull :review nil))))
        (funcall function)))))

(defmacro syringe-test-with-pull-request (&rest body)
  "Run BODY in a scratch repository whose commit is in a pull request.
See `syringe-test-call-with-pull-request'."
  (declare (indent 0) (debug t))
  `(syringe-test-call-with-pull-request (lambda () ,@body)))

(defun syringe-test-threads (buffer)
  "Return where the threads are in BUFFER, as (LINE ID...) from the top."
  (with-current-buffer buffer
    (mapcar (lambda (overlay)
              (cons (line-number-at-pos (overlay-start overlay) t)
                    (mapcar #'syringe-thread-id
                            (overlay-get overlay 'syringe-threads))))
            (syringe--thread-overlays))))

(defun syringe-test-thread-frame (id)
  "Return the frame that shows thread ID under the selected window, or nil."
  (seq-find (lambda (frame)
              (and (frame-visible-p frame)
                   (equal id (frame-parameter frame 'syringe-thread))
                   (eq (frame-selected-window (syringe--main-frame))
                       (frame-parameter frame 'syringe-window))))
            syringe--thread-frames))

(defmacro syringe-test-in-pixels (&rest body)
  "Run BODY as on a window system, where a letter is 8 pixels wide and 17 high.
The terminal of the tests has one pixel to a letter.  Here whatever
tells where something is in pixels answers as a window system does."
  (declare (indent 0) (debug t))
  `(let ((place (symbol-function 'pos-visible-in-window-p))
         (scale (lambda (edges)
                  (pcase-let ((`(,left ,top ,right ,bottom) edges))
                    (list (* 8 left) (* 17 top) (* 8 right) (* 17 bottom))))))
     (cl-letf (((symbol-function 'pos-visible-in-window-p)
                (lambda (&rest arguments)
                  (pcase (apply place arguments)
                    (`(,x ,y . ,rest) `(,(* 8 x) ,(* 17 y) . ,rest))
                    (other other))))
               ((symbol-function 'window-pixel-edges)
                (lambda (&optional window)
                  (funcall scale (window-edges window))))
               ((symbol-function 'window-body-pixel-edges)
                (lambda (&optional window)
                  (funcall scale (window-body-edges window))))
               ((symbol-function 'window-default-line-height)
                (lambda (&optional _window) 17))
               ((symbol-function 'frame-char-width)
                (lambda (&optional _frame) 8)))
       ,@body)))

(defun syringe-test-text ()
  "Return the text of the current buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(defun syringe-test-reload ()
  "Load the pull request from the fake GitHub again."
  (with-current-buffer syringe--diff-buffer
    (syringe-github-refresh)))

(ert-deftest syringe-test-map-line ()
  "A line is counted on the other side of a diff; a changed line lands near."
  (syringe-test-with-repository
    (let ((syringe--root syringe-test-root))
      ;; The second commit rewords line 10 and removes line 40.
      (should (equal (syringe--map-line "src/main.rs" 9 "HEAD~1" "HEAD") '(9)))
      (should (equal (syringe--map-line "src/main.rs" 39 "HEAD~1" "HEAD")
                     '(39)))
      (should (equal (syringe--map-line "src/main.rs" 41 "HEAD~1" "HEAD")
                     '(40)))
      ;; A reworded line lands on the line that came in its place, and
      ;; a removed line on the line before the place.
      (should (equal (syringe--map-line "src/main.rs" 10 "HEAD~1" "HEAD")
                     '(10 . t)))
      (should (equal (syringe--map-line "src/main.rs" 40 "HEAD~1" "HEAD")
                     '(39 . t)))
      ;; A line that is added does not change the line it comes after.
      (should (equal (syringe--map-line "src/main.rs" 39 "HEAD" "HEAD~1")
                     '(39)))
      (should (equal (syringe--map-line "src/main.rs" 40 "HEAD" "HEAD~1")
                     '(41))))))

(ert-deftest syringe-test-pull-request-found ()
  "A review shows the pull request of its commit, with a line above the diff."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (should (equal syringe--pull-number 12))
    (should (equal (assq 'find syringe-test-wrote)
                   (list 'find (string-trim
                                (syringe-test-git "rev-parse" "HEAD")))))
    (with-current-buffer syringe--diff-buffer
      ;; The line stands under the message of the commit.  Nothing of
      ;; you is pending, and everything of the others is unseen: five
      ;; comments in threads, a general comment and a review.
      (should (string-match-p
               "Why the second commit\\.\n\nPull request #12: Rework  \
(7 unseen, 0 pending)\ndiff --git "
               (syringe-test-text)))
      ;; It is not a part of the diff.
      (should-not (string-search "Pull request" (syringe--shown-diff)))
      (goto-char (point-min))
      (search-forward "Pull request")
      (syringe-diff-visit)
      (should (equal (buffer-name) syringe--view-buffer)))
    ;; RET on the message of the commit, which is above the line, shows
    ;; the pull request too.
    (dolist (text '("commit " "Why the second commit."))
      (syringe--show-diff-buffer)
      (goto-char (point-min))
      (search-forward text)
      (syringe-diff-visit)
      (should (equal (buffer-name) syringe--view-buffer)))
    ;; Without a pull request it goes to the code of the first change,
    ;; as on any line of the diff that is not in a hunk.
    (syringe--show-diff-buffer)
    (syringe-choose-pull-request nil)
    (goto-char (point-min))
    (syringe-diff-visit)
    (should (file-equal-p buffer-file-name (syringe-test-path "notes.txt")))))

(ert-deftest syringe-test-pull-request-chosen ()
  "The pull request is remembered for the repository, and can be turned off."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-write "notes.txt" "more\n" t)
    ;; Another review of the same commit: GitHub is not asked again
    ;; which pull request has the commit.
    (setq syringe-test-wrote nil)
    (syringe-start syringe-test-root)
    (should (equal syringe--pull-number 12))
    (should (plist-get syringe--pull-request :title))
    (should-not (assq 'find syringe-test-wrote))
    ;; The brief of its robot names the pull request.
    (should (string-search "pull request #12" (syringe-test-prompt)))
    (syringe-choose-pull-request nil)
    (should-not syringe--pull-number)
    (should-not (string-search "Pull request" (syringe-test-diff)))
    (syringe-start syringe-test-root "HEAD~1")
    (should-not syringe--pull-number)
    (should-not (assq 'find syringe-test-wrote))))

(ert-deftest syringe-test-threads-under-lines ()
  "A thread sits under its line, wherever the checked-out code has the line."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 10 (syringe-test-line 10 "CHANGED ten")
                              (list (syringe-test-comment "C6" "bob" "Too.")))
                             (syringe-test-thread
                              "T6" nil nil
                              (list (syringe-test-comment "C7" "bob" "File."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    ;; In the code: the thread on the reworded line, with the second
    ;; thread on that line after it, and the thread on a line that the
    ;; commit did not touch.  The thread about the file is on its first
    ;; line.  The removed line and the line that is nowhere are missing.
    (should (equal (syringe-test-threads (syringe-test-main))
                   '((1 "T6") (10 "T1" "T5") (20 "T2"))))
    ;; In the diff: the lines that it has, the removed one too.
    (with-current-buffer syringe--diff-buffer
      (should (equal (mapcar (lambda (place)
                               (save-excursion
                                 (goto-char (syringe--line-start
                                             (1- (car place))))
                                 (cons (buffer-substring-no-properties
                                        (pos-bol) (pos-eol))
                                       (cdr place))))
                             (syringe-test-threads (current-buffer)))
                     `(("+++ b/src/main.rs" "T6")
                       (,(concat "+" (syringe-test-line 10 "CHANGED ten"))
                        "T1" "T5")
                       (,(concat "-" (syringe-test-line 40)) "T3")))))
    ;; A thread follows its line when the file changes.
    (syringe-test-edit-main (lambda ()
                              (goto-char (point-min))
                              (insert "// new\n")))
    (should (equal (syringe-test-threads (syringe-test-main))
                   '((1 "T6") (11 "T1" "T5") (21 "T2"))))))

(ert-deftest syringe-test-thread-on-common-line ()
  "A thread is not put under a line that only reads as its line does."
  (syringe-test-with-pull-request
    (syringe-test-add-braces)
    ;; A thread on each closing brace, started on a commit that had the
    ;; braces two lines further down.
    (plist-put syringe-test-pull :threads
               (list (syringe-test-thread
                      "B1" 5 "}"
                      (list (syringe-test-comment "C1" "bob" "One."))
                      :path "src/braces.rs"
                      :above '("    first(1);" "fn one() {"))
                     (syringe-test-thread
                      "B2" 9 "}"
                      (list (syringe-test-comment "C2" "bob" "Two."))
                      :path "src/braces.rs"
                      :above '("    second();" "fn two() {" ""))))
    (syringe-test-start)
    (syringe-test-in-code "src/braces.rs" 1)
    ;; The code has both braces, and each has its thread.
    (should (equal (syringe-test-threads (current-buffer))
                   '((3 "B1") (7 "B2"))))
    ;; The diff shows the first brace only.  The thread on the second
    ;; one has no line there; it does not join the other thread.
    (with-current-buffer syringe--diff-buffer
      (should (equal (mapcar (lambda (place)
                               (save-excursion
                                 (goto-char (syringe--line-start
                                             (1- (car place))))
                                 (cons (buffer-substring-no-properties
                                        (pos-bol) (pos-eol))
                                       (cdr place))))
                             (syringe-test-threads (current-buffer)))
                     '((" }" "B1")))))))

(ert-deftest syringe-test-thread-frames ()
  "A thread is shown in a frame over the blank lines under its line."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe--arrange-threads)
    (let* ((window (selected-window))
           (top (nth 1 (window-body-edges window)))
           (left (nth 0 (window-body-edges window)))
           (frame (syringe-test-thread-frame "T1"))
           (overlay (car (with-current-buffer (syringe-test-main)
                           (syringe--thread-overlays)))))
      ;; Two comments of two lines each and the input line, and a line
      ;; above and below for the border.
      (should (equal (overlay-get overlay 'after-string)
                     (make-string 7 ?\n)))
      (should (equal (frame-height frame) 5))
      ;; The frame is its text alone.  A window system would give it
      ;; fringes and a scroll bar, which the room has no place for.
      (dolist (fringe '(left-fringe right-fringe))
        (should (eql (frame-parameter frame fringe) 0)))
      (dolist (bars '(vertical-scroll-bars horizontal-scroll-bars))
        (should-not (frame-parameter frame bars)))
      ;; Nor does it mark where point is while the cursor is elsewhere.
      (should-not (buffer-local-value 'cursor-in-non-selected-windows
                                      (window-buffer
                                       (frame-root-window frame))))
      ;; Line 10 is the tenth line of the window; the border is under
      ;; it and the frame under the border.
      (should (equal (frame-position frame) (cons (1+ left) (+ top 11))))
      (should (equal (frame-width frame) (- (window-body-width window) 2)))
      (should (equal (with-current-buffer (window-buffer
                                           (frame-root-window frame))
                       (syringe-test-text))
                     "piodul  1 day ago  new thread\n  Why ten?\n\
anna  1 day ago  new reply\n  Because.\n> \n"))
      ;; The thread on line 20 comes after seven more lines.
      (should (equal (cdr (frame-position (syringe-test-thread-frame "T2")))
                     (+ top 28)))
      ;; A folded thread is one line, and has no frame.
      (goto-char (syringe--line-start 9))
      (syringe-fold-thread)
      (should-not (syringe-test-thread-frame "T1"))
      (let ((room (overlay-get overlay 'after-string)))
        (should (string-match-p
                 "\\`  ▸ piodul  open  2 comments  Why ten\\? *\n\\'" room))
        ;; It goes from one edge of the window to the other, with a
        ;; background of its own, and does not go on in the next line.
        (should (= (length room) (1+ (window-max-chars-per-line window))))
        (should (eq (get-text-property (1- (length room)) 'face room)
                    'syringe-thread-folded)))
      (should (equal (cdr (frame-position (syringe-test-thread-frame "T2")))
                     (+ top 22)))
      ;; A thread whose line is out of sight has no frame on the screen.
      (goto-char (point-max))
      (recenter -1)
      (syringe--arrange-threads)
      (should-not (syringe-test-thread-frame "T2")))))

(ert-deftest syringe-test-thread-frames-header-line ()
  "A header line of the window does not move the frame of a thread."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    ;; As Breadcrumb gives the window of a file one.
    (setq header-line-format "src > main.rs")
    (syringe--arrange-threads)
    (let* ((window (selected-window))
           (top (nth 1 (window-body-edges window))))
      (should (= top (1+ (nth 1 (window-edges window)))))
      ;; Line 10 is still the tenth line of text; the border is under
      ;; it and the frame under the border.
      (should (equal (cdr (frame-position (syringe-test-thread-frame "T1")))
                     (+ top 11)))
      ;; The same when the line is out of sight above the window, and
      ;; the place is told by the line below the thread.
      (set-window-start window (syringe--line-start 10))
      (goto-char (syringe--line-start 14))
      (syringe--arrange-threads)
      (should (equal (cdr (frame-position (syringe-test-thread-frame "T1")))
                     (+ top 1))))))

(ert-deftest syringe-test-thread-frames-in-pixels ()
  "On a window system the frame of a thread is put in its place in pixels."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 59 (syringe-test-line 60)
                              (list (syringe-test-comment "C6" "bob" "Last."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (setq header-line-format "src > main.rs")
    (syringe--arrange-threads)
    (let* ((window (selected-window))
           (left (nth 0 (window-body-edges window)))
           (top (nth 1 (window-body-edges window)))
           (wanted (lambda (id)
                     (cddr (seq-find (lambda (want)
                                       (equal id (syringe-thread-id (car want))))
                                     (syringe-test-in-pixels
                                       (syringe--wanted-thread-frames
                                        window)))))))
      ;; Line 10 is the tenth line of text under the header line.  The
      ;; room starts under it, and the text of the frame a line and a
      ;; column into the room; the size is in lines and columns.
      (should (equal (funcall wanted "T1")
                     (list (* 8 (1+ left)) (* 17 (+ top 11))
                           (- (window-body-width window) 2) 5 t)))
      ;; The thread on line 20 comes after seven more lines.
      (should (equal (nth 1 (funcall wanted "T2")) (* 17 (+ top 28))))
      ;; The same when the line is out of sight above the window, and
      ;; the place is told by the line below the thread.
      (set-window-start window (syringe--line-start 10))
      (goto-char (syringe--line-start 14))
      (syringe--arrange-threads)
      (should (equal (nth 1 (funcall wanted "T1")) (* 17 (+ top 1))))
      ;; A thread whose line is the last one of the window is brought
      ;; in by as many lines as its room takes, not by as many pixels.
      (goto-char (syringe--line-start 58))
      (set-window-start window (syringe--line-start 21))
      (syringe--arrange-threads)
      (should-not (funcall wanted "T5"))
      (syringe-test-in-pixels
        (syringe--scroll-room-in window 5))
      (should (= (syringe--window-row (point) window)
                 (- (window-body-height window) 6)))
      (syringe--arrange-threads)
      (should (equal (nth 3 (funcall wanted "T5")) 3)))))

(ert-deftest syringe-test-thread-frames-two-widths ()
  "A thread under lines of two windows of different widths resizes no frame.
The threads are arranged after every command, and a terminal draws
the whole screen again when a frame changes its size, also a frame
that is not on the screen."
  (syringe-test-with-pull-request
    (syringe-test-start)
    ;; The diff on the left and the code on the right, side by side and
    ;; not equally wide.  Thread T1 is under a line of each.
    (select-window (syringe--window 'diff))
    (delete-other-windows)
    (set-window-buffer (split-window-right 50)
                       (find-file-noselect (syringe-test-path "src/main.rs")))
    (syringe--arrange-threads)
    (should (equal (sort (mapcar #'frame-width
                                 (seq-filter
                                  (lambda (frame)
                                    (and (frame-visible-p frame)
                                         (equal (frame-parameter
                                                 frame 'syringe-thread)
                                                "T1")))
                                  syringe--thread-frames))
                         #'<)
                   '(47 68)))
    (let ((resized 0)
          (resize (symbol-function 'set-frame-width)))
      (cl-letf (((symbol-function 'set-frame-width)
                 (lambda (&rest arguments)
                   (cl-incf resized)
                   (apply resize arguments))))
        (syringe--arrange-threads)
        (syringe--arrange-threads))
      (should (= resized 0)))))

(ert-deftest syringe-test-thread-arranging-many-buffers ()
  "Arranging the threads costs no more when Emacs has many more buffers.
It runs after every command and looks up the buffer of each thread
many times; a lookup that went through every buffer made each key
slow in a session with a hundred of them."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe--arrange-threads)
    (let ((consed (lambda ()
                    ;; Once to settle what the last command changed.
                    (syringe--arrange-threads)
                    (let ((before (car (memory-use-counts))))
                      (syringe--arrange-threads)
                      (- (car (memory-use-counts)) before))))
          (extra nil))
      (should (syringe-test-thread-frame "T1"))
      (let ((few (funcall consed)))
        (unwind-protect
            (progn
              (dotimes (_ 300)
                (push (generate-new-buffer " *syringe-test-extra*") extra))
              (should (= (funcall consed) few)))
          (mapc #'kill-buffer extra))))))

(ert-deftest syringe-test-thread-frames-out-of-sight ()
  "Lines with threads that a window does not show are not asked where they are.
The frames are put in their places after every command.  To say
where a line below a window is, Emacs lays out the window down to
its last line, and a long diff has many such lines."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe--arrange-threads)
    (let* ((window (selected-window))
           (row (symbol-function 'syringe--window-row))
           (asked (lambda ()
                    (let ((count 0))
                      (cl-letf (((symbol-function 'syringe--window-row)
                                 (lambda (&rest arguments)
                                   (cl-incf count)
                                   (apply row arguments)))
                                ;; An Emacs that runs without a screen
                                ;; does not work out where a window
                                ;; ends.  This one is 38 lines high and
                                ;; starts at the first line.
                                ((symbol-function 'window-end)
                                 (lambda (&rest _)
                                   (syringe--line-start 38))))
                        (syringe--wanted-thread-frames window))
                      count)))
           (few (funcall asked)))
      (should (> few 0))
      ;; Ten more threads, all under lines below the window.
      (plist-put syringe-test-pull :threads
                 (append (plist-get syringe-test-pull :threads)
                         (mapcar (lambda (line)
                                   (syringe-test-thread
                                    (format "B%d" line) line
                                    (syringe-test-line (1+ line))
                                    (list (syringe-test-comment
                                           (format "D%d" line) "bob"
                                           "Below."))))
                                 (number-sequence 50 59))))
      (syringe-test-reload)
      (syringe--arrange-threads)
      (should (= (length (syringe-test-threads (syringe-test-main))) 12))
      (should (= (funcall asked) few))
      ;; They get their frames when the window comes to them.
      (goto-char (syringe--line-start 49))
      (set-window-start window (syringe--line-start 45))
      (syringe--arrange-threads)
      (should (syringe-test-thread-frame "B50")))))

(ert-deftest syringe-test-lines-kept ()
  "A buffer is split into lines once for as long as its text stays the same."
  (with-temp-buffer
    (insert "one\ntwo\n")
    (let ((lines (syringe--lines)))
      (should (equal lines ["one" "two" ""]))
      (should (eq (syringe--lines) lines))
      ;; The lines are those of the whole buffer.
      (narrow-to-region 1 4)
      (should (eq (syringe--lines) lines))
      (widen)
      ;; A change that leaves the buffer as long as it was.
      (goto-char (point-min))
      (delete-char 3)
      (insert "ONE")
      (should (equal (syringe--lines) ["ONE" "two" ""]))
      ;; Another buffer in between.
      (with-temp-buffer
        (insert "other")
        (should (equal (syringe--lines) ["other"])))
      (should (equal (syringe--lines) ["ONE" "two" ""])))))

(ert-deftest syringe-test-diff-reads-file-once ()
  "A file is read once to find the lines of all its threads and dots in the diff.
The lines are looked for in the file as it is on disk.  A file that
the diff does not show is not read."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 1 "*.log"
                              (list (syringe-test-comment "C6" "bob" "Why?"))
                              :path ".gitignore"))))
    (syringe-test-start)
    (let* ((split (symbol-function 'syringe--lines))
           (reads (lambda (function)
                    ;; A file is read into a buffer of its own, which
                    ;; is then split into lines.
                    (let ((count 0))
                      (cl-letf (((symbol-function 'syringe--lines)
                                 (lambda ()
                                   (when (string-prefix-p " *temp*"
                                                          (buffer-name))
                                     (cl-incf count))
                                   (funcall split))))
                        (with-current-buffer syringe--diff-buffer
                          (funcall function)))
                      count)))
           (threads (syringe-test-threads syringe--diff-buffer)))
      ;; Three threads look for their lines in src/main.rs, and one
      ;; for its line in a file that the last commit left alone.
      (should (= (funcall reads #'syringe--put-threads) 1))
      (should (equal (syringe-test-threads syringe--diff-buffer) threads))
      ;; So do two dots.
      (syringe-test-dot 10)
      (syringe-test-dot 20)
      (let ((dots (syringe-test-dots syringe--diff-buffer)))
        (should (= (length dots) 1))
        (should (= (funcall reads #'syringe--place-diff-dots) 1))
        (should (equal (syringe-test-dots syringe--diff-buffer) dots)))
      ;; The file is read again the next time: it may have changed.
      (should (= (funcall reads #'syringe--put-threads) 1)))))

(ert-deftest syringe-test-thread-frames-left-alone ()
  "Arranging the threads tells Emacs nothing when nothing has changed.
It runs after every command.  Emacs goes through all its windows
after a frame was made invisible, and draws a window anew that was
told where to start, whether or not that changed anything."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe--arrange-threads)
    ;; A folded thread has no frame: the one that T1 had is spare.
    (goto-char (syringe--line-start 9))
    (syringe-fold-thread)
    (syringe--arrange-threads)
    (should-not (syringe-test-thread-frame "T1"))
    (should (syringe-test-thread-frame "T2"))
    (should (seq-remove #'frame-visible-p syringe--thread-frames))
    (let* ((told nil)
           (telling (lambda (name)
                      (let ((function (symbol-function name)))
                        (lambda (&rest arguments)
                          (push name told)
                          (apply function arguments))))))
      (cl-letf (((symbol-function 'make-frame-invisible)
                 (funcall telling 'make-frame-invisible))
                ((symbol-function 'set-window-start)
                 (funcall telling 'set-window-start)))
        (syringe--arrange-threads)
        (syringe--arrange-threads))
      (should-not told))))

(ert-deftest syringe-test-thread-frames-move ()
  "A frame that moves with its line is moved and gets no parameters.
The frames move with every line that the window scrolls, and a
terminal draws the whole screen again when a frame gets a new place
through its parameters."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe--arrange-threads)
    (let* ((window (selected-window))
           (frame (syringe-test-thread-frame "T1"))
           (place (frame-position frame))
           (size (cons (frame-width frame) (frame-height frame)))
           (modify (symbol-function 'modify-frame-parameters))
           (given nil))
      (cl-letf (((symbol-function 'modify-frame-parameters)
                 (lambda (frame parameters)
                   (setq given (append (seq-intersection
                                        (mapcar #'car parameters)
                                        '(left top width height))
                                       given))
                   (funcall modify frame parameters))))
        ;; The window scrolls by two lines.
        (goto-char (syringe--line-start 5))
        (set-window-start window (syringe--line-start 2))
        (syringe--arrange-threads))
      (should-not given)
      (should (eq (syringe-test-thread-frame "T1") frame))
      (should (equal (frame-position frame)
                     (cons (car place) (- (cdr place) 2))))
      (should (equal (cons (frame-width frame) (frame-height frame)) size)))))

(ert-deftest syringe-test-thread-typing-two-widths ()
  "Typing in a thread under lines of two windows of different widths.
What is typed may make the thread higher, so its lines are counted
again after every key, for both widths, and no frame is resized."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (select-window (syringe--window 'diff))
    (delete-other-windows)
    ;; The line of T1 near the top, so that all of the thread fits.
    (search-forward "CHANGED ten")
    (set-window-start nil (pos-bol 0))
    (select-window (split-window-right 50))
    (switch-to-buffer (find-file-noselect (syringe-test-path "src/main.rs")))
    (syringe--arrange-threads)
    (goto-char (syringe--line-start 9))
    (syringe-open-thread)
    (syringe--go-to-input syringe--thread)
    (let ((heights (lambda ()
                     (sort (mapcar
                            #'frame-height
                            (seq-filter
                             (lambda (frame)
                               (and (frame-visible-p frame)
                                    (equal (frame-parameter
                                            frame 'syringe-thread)
                                           "T1")))
                             syringe--thread-frames))
                           #'<)))
          (resized 0)
          (resize (symbol-function 'set-frame-width)))
      (should (equal (funcall heights) '(5 5)))
      (cl-letf (((symbol-function 'set-frame-width)
                 (lambda (&rest arguments)
                   (cl-incf resized)
                   (apply resize arguments))))
        ;; Sixty letters after the prompt take two lines in the frame
        ;; that is 47 columns wide, and one in the frame of 68.
        (dotimes (_ 60)
          (insert "x")
          (syringe--arrange-threads)))
      (should (= resized 0))
      (should (equal (funcall heights) '(5 6))))))

(ert-deftest syringe-test-thread-range ()
  "A thread about several lines names them."
  (let ((thread (syringe-test-thread
                 "T" 10 "x" (list (syringe-test-comment "C" "bob" "Hm."))
                 :start 8)))
    (should (equal (syringe--thread-title thread) "src/main.rs:8-10"))
    (with-temp-buffer
      (let ((inhibit-read-only t))
        (syringe--insert-thread thread nil nil))
      (should (string-prefix-p "about lines 8 to 10\nbob  1 day ago\n  Hm.\n"
                               (syringe-test-text))))))

(ert-deftest syringe-test-comment-html ()
  "A comment is shown without its HTML; its Markdown and its code stay."
  (pcase-dolist
      (`(,written . ,shown)
       '(;; What a tool that reviews writes.
         ("<!-- for the tool -->\n<details open>\n\
<summary><strong>Two issues</strong></summary>\n\n\
- <picture><source media=\"(prefers-color-scheme: dark)\" \
srcset=\"https://example.com/dark.svg\"><img src=\"https://example.com/l.png\" \
alt=\"High severity\" width=\"62\"></picture> [Pin it](https://example.com/1)\n\
</details>\n\n<sub>Effort: low</sub>"
          . "**Two issues**\n\n- High severity [Pin it](https://example.com/1)\
\n\nEffort: low")
         ;; Code is left alone, in a line and in a block.
         ("a `<b>` c <b>d</b>" . "a `<b>` c **d**")
         ("```c\nvector<int> v; <br>\n\n\n\nx\n```\n<p>after</p>"
          . "```c\nvector<int> v; <br>\n\n\n\nx\n```\nafter")
         ("a stray ` backquote, <i>then</i> HTML"
          . "a stray ` backquote, *then* HTML")
         ;; Only what is HTML goes.
         ("Vec<U> and Option<T>, a &lt; b &amp;&amp; c &amp;lt; d"
          . "Vec<U> and Option<T>, a < b && c &lt; d")
         ("see <a href=\"https://example.com/p\">the page</a><br>next"
          . "see [the page](https://example.com/p)\nnext")
         ("<ul>\n<li>one</li>\n<li>two</li>\n</ul>" . "- one\n- two")
         ("<!-- run `make check` first -->Done." . "Done.")
         ;; Line ends and spaces that cannot be seen.
         ("one  \r\ntwo `src/\u200bmain.rs`\r\n\r\n\r\n\r\nthree\r\n"
          . "one\ntwo `src/main.rs`\n\nthree")
         ("Plain." . "Plain.")
         ("" . "")))
    (should (equal (syringe--shown-text written) shown)))
  ;; A thread is drawn with what is shown, and so is its folded line.
  (let ((thread (syringe-test-thread
                 "T" 10 "x"
                 (list (syringe-test-comment "C" "bob" "<b>Hm.</b>\r\nTwo.")))))
    (with-temp-buffer
      (let ((inhibit-read-only t))
        (syringe--insert-thread thread nil nil))
      (should (string-prefix-p "bob  1 day ago\n  **Hm.**\n  Two.\n"
                               (syringe-test-text))))
    (should (string-suffix-p "1 comment  **Hm.** Two."
                             (syringe--folded-line thread)))))

(ert-deftest syringe-test-open-thread ()
  "The cursor goes into the thread under a line and comes back."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 59 (syringe-test-line 60)
                              (list (syringe-test-comment "C6" "bob" "Last."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 5)
    (should-error (syringe-open-thread) :type 'user-error)
    (goto-char (syringe--line-start 9))
    (syringe-open-thread)
    (should (eq (selected-frame) (syringe-test-thread-frame "T1")))
    (should (equal (syringe-thread-id syringe--thread) "T1"))
    ;; It is on the first news.
    (should (equal (line-number-at-pos) 1))
    (syringe-open-thread)
    (should (eq (selected-frame) (syringe--main-frame)))
    (should (equal (line-number-at-pos nil t) 10))
    ;; A thread without news is entered at its input line.
    (syringe-mark-all-seen)
    (syringe-open-thread)
    (should (equal (syringe--input)
                   (list syringe--thread (point) (point))))
    (syringe-open-thread)
    ;; A thread whose line is the last one of the window is out of
    ;; sight.  The window scrolls just far enough to show all of it:
    ;; its three lines and its border, under its line.
    (let ((row (lambda ()
                 (nth 1 (pos-visible-in-window-p (point) nil t))))
          (height (window-body-height)))
      (goto-char (syringe--line-start 58))
      (set-window-start nil (syringe--line-start 21))
      (should (= (funcall row) (- height 1)))
      (syringe-open-thread)
      (should (eq (selected-frame) (syringe-test-thread-frame "T5")))
      (should (= (frame-height) 3))
      (syringe-open-thread)
      (should (= (funcall row) (- height 6)))
      ;; So it does for a thread that it shows a part of.
      (set-window-start nil (syringe--line-start 24))
      (should (= (funcall row) (- height 4)))
      (syringe-open-thread)
      (should (= (frame-height) 3))
      (syringe-open-thread)
      (should (= (funcall row) (- height 6)))
      ;; A thread that it shows all of stays where it is.
      (set-window-start nil (syringe--line-start 40))
      (syringe-open-thread)
      (syringe-open-thread)
      (should (= (funcall row) 18)))))

(ert-deftest syringe-test-lines-through-threads ()
  "The keys that move up and down a line take the cursor through the threads."
  (syringe-test-with-pull-request
    ;; A second thread under line 10.
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 10 (syringe-test-line 10 "CHANGED ten")
                              (list (syringe-test-comment "C6" "bob" "Too."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 9)
    (should (eq (command-remapping 'next-line) 'syringe-next-line))
    (should (eq (command-remapping 'previous-line) 'syringe-previous-line))
    (let* ((unseen (length (syringe--unseen)))
           (where (lambda ()
                    (if syringe--thread
                        (list (syringe-thread-id syringe--thread)
                              (line-number-at-pos))
                      (line-number-at-pos nil t))))
           (steps (lambda (count command)
                    (let ((places nil))
                      (dotimes (_ count)
                        (funcall command)
                        ;; What follows every command of a key.
                        (run-hooks 'post-command-hook)
                        (setq last-command this-command)
                        (push (funcall where) places))
                      (nreverse places)))))
      ;; Down from line 9: line 10, the five lines of the first thread
      ;; under it, the three of the second, line 11.
      (move-to-column 8)
      (setq last-command nil)
      (should (equal (funcall steps 10 #'syringe-next-line)
                     '(10 ("T1" 1) ("T1" 2) ("T1" 3) ("T1" 4) ("T1" 5)
                          ("T5" 1) ("T5" 2) ("T5" 3) 11)))
      (should (eq (selected-frame) (syringe--main-frame)))
      ;; The cursor has kept to its column, past the short lines too.
      (should (= (current-column) 8))
      ;; What it has come to in the threads is seen: two comments of
      ;; the first thread, and the one of the second.
      (should (= (length (syringe--unseen)) (- unseen 3)))
      ;; Up, the same way back.
      (should (equal (funcall steps 10 #'syringe-previous-line)
                     '(("T5" 3) ("T5" 2) ("T5" 1)
                       ("T1" 5) ("T1" 4) ("T1" 3) ("T1" 2) ("T1" 1) 10 9)))
      (should (eq (selected-frame) (syringe--main-frame)))
      (should (= (current-column) 8))
      ;; In the code the keys of a thread are what they were: the mode
      ;; of the thread has them, not the file.
      (should (eq (command-remapping 'next-line) 'syringe-next-line))
      ;; With a number the cursor moves as it did before: it does not
      ;; go into a thread.
      (let ((current-prefix-arg 2))
        (syringe-next-line))
      (should (equal (funcall where) 11))
      ;; A folded thread is passed over.
      (goto-char (syringe--line-start 9))
      (syringe-fold-thread)
      (setq last-command nil)
      (should (equal (funcall steps 4 #'syringe-next-line)
                     '(("T5" 1) ("T5" 2) ("T5" 3) 11)))
      (should (equal (funcall steps 2 #'syringe-previous-line)
                     '(("T5" 3) ("T5" 2))))
      (should (equal (funcall steps 2 #'syringe-previous-line)
                     '(("T5" 1) 10))))
    ;; Without a pull request the keys are what they were.
    (syringe-choose-pull-request nil)
    (should-not syringe-thread-lines-mode)
    (should-not (command-remapping 'next-line))))

(ert-deftest syringe-test-relative-line ()
  "A relative line number in two parts goes to a line of a thread."
  (should (equal (syringe--relative-line "5") '(5)))
  (should (equal (syringe--relative-line " -12 ") '(-12)))
  (should (equal (syringe--relative-line "3.2") '(3 . 2)))
  (should (equal (syringe--relative-line ".4") '(0 . 4)))
  (should (equal (syringe--relative-line "-2.10") '(-2 . 10)))
  (dolist (text '("" "-" "." "3." "x" "1.2.3" "1 2"))
    (should-error (syringe--relative-line text) :type 'user-error))
  ;; Where there are no threads the number moves by lines.
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (goto-char (point-min))
    (syringe-goto-relative-line "2")
    (should (looking-at-p "three"))
    (syringe-goto-relative-line "-1")
    (should (looking-at-p "two"))
    (should-error (syringe-goto-relative-line "1.1") :type 'user-error)
    (should (looking-at-p "two")))
  (syringe-test-with-pull-request
    ;; A second thread under line 10.
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 10 (syringe-test-line 10 "CHANGED ten")
                              (list (syringe-test-comment "C6" "bob" "Too."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 9)
    (let* ((code (current-buffer))
           (unseen (length (syringe--unseen)))
           (where (lambda ()
                    (if syringe--thread
                        (list (syringe-thread-id syringe--thread)
                              (line-number-at-pos))
                      (line-number-at-pos nil t))))
           (go (lambda (number)
                 (syringe-goto-relative-line number)
                 ;; What follows every command of a key.
                 (run-hooks 'post-command-hook)
                 (funcall where)))
           (numbers (lambda (id)
                      (with-current-buffer
                          (syringe--thread-buffer
                           (seq-find (lambda (thread)
                                       (equal (syringe-thread-id thread) id))
                                     (syringe--threads)))
                        (list display-line-numbers
                              display-line-numbers-offset)))))
      ;; A plain number moves by lines of the code, past the threads
      ;; under line 10.
      (should (equal (funcall go "3") 12))
      (should (equal (funcall go "-3") 9))
      (should (eq (selected-frame) (syringe--main-frame)))
      ;; Line 10 is one line down.  The first thread under it has five
      ;; lines and the second one three, numbered 6 to 8.
      (should (equal (funcall go "1.2") '("T1" 2)))
      (should (= (current-column) 0))
      ;; In a thread, a number that starts with the dot is a line of
      ;; the threads under the same line.
      (should (equal (funcall go ".4") '("T1" 4)))
      (should (equal (funcall go ".6") '("T5" 1)))
      (should (equal (funcall go "0.1") '("T1" 1)))
      ;; What the cursor has come to is seen.
      (should (< (length (syringe--unseen)) unseen))
      ;; There a plain number counts the lines of the code from the
      ;; line that the thread is under.
      (should (equal (funcall go "2") 12))
      (should (eq (selected-frame) (syringe--main-frame)))
      (should (equal (funcall go "-2.8") '("T5" 3)))
      (should (equal (funcall go "0") 10))
      (should (eq (selected-frame) (syringe--main-frame)))
      ;; A line that no thread has leaves the cursor where it is, in
      ;; the code and in a thread.
      (should-error (syringe-goto-relative-line ".9") :type 'user-error)
      (should-error (syringe-goto-relative-line ".0") :type 'user-error)
      (should-error (syringe-goto-relative-line "1.1") :type 'user-error)
      (should (equal (funcall where) 10))
      (should (equal (funcall go ".3") '("T1" 3)))
      (should-error (syringe-goto-relative-line "1.1") :type 'user-error)
      (should (equal (funcall where) '("T1" 3)))
      (should (equal (funcall go "0") 10))
      ;; The threads show their numbers only if the code shows line
      ;; numbers.  They count on from one thread to the next.
      (should (equal (funcall numbers "T1") '(nil 0)))
      (with-current-buffer code
        (setq display-line-numbers 'relative))
      (syringe--arrange-threads)
      (should (equal (funcall numbers "T1") '(t 0)))
      (should (equal (funcall numbers "T5") '(t 5)))
      ;; A folded thread has no lines.
      (syringe-fold-thread)
      (syringe--arrange-threads)
      (should (equal (funcall numbers "T5") '(t 0)))
      (should (equal (funcall go ".1") '("T5" 1)))
      (should-error (syringe-goto-relative-line ".4") :type 'user-error)
      (should (equal (funcall where) '("T5" 1))))))

(ert-deftest syringe-test-typing-in-thread ()
  "The cursor stays in a thread while its frame grows with what is typed."
  (syringe-test-with-pull-request
    ;; One thread in one window: no other frame of a thread is around.
    (plist-put syringe-test-pull :threads
               (list (syringe-test-find-thread "T2")))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 20)
    (delete-other-windows)
    (syringe-open-thread)
    (let ((frame (selected-frame)))
      (should (eq frame (syringe-test-thread-frame "T2")))
      (goto-char (point-max))
      (forward-line -1)
      (syringe--github-after-command)
      (insert "One\ntwo\nthree")
      (syringe--arrange-threads)
      (should (eq (selected-frame) frame))
      (should (equal (frame-height frame) 5))
      (should (syringe--input)))))

(ert-deftest syringe-test-next-thread ()
  "The keys for threads go from thread to thread and skip the resolved ones."
  (syringe-test-with-pull-request
    (setf (syringe-thread-resolved (syringe-test-find-thread "T2")) "anna")
    (plist-put syringe-test-pull :threads
               (append (plist-get syringe-test-pull :threads)
                       (list (syringe-test-thread
                              "T5" 50 (syringe-test-line 51)
                              (list (syringe-test-comment "C6" "bob" "Fifty."))))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 1)
    (syringe-next-thread)
    (should (equal (line-number-at-pos nil t) 10))
    (syringe-next-thread)
    (should (equal (line-number-at-pos nil t) 50))
    (should-error (syringe-next-thread) :type 'user-error)
    (syringe-previous-thread)
    (should (equal (line-number-at-pos nil t) 10))
    ;; The view shows everything, so there the keys go to everything:
    ;; the comments that are in no thread and the resolved thread too.
    (syringe-pull-request)
    (let ((starts nil))
      (while (ignore-errors (syringe-next-thread) t)
        (push (car (split-string (buffer-substring-no-properties
                                  (pos-bol) (pos-eol))
                                 "  "))
              starts))
      (should (equal (nreverse starts)
                     '("bob" "piodul" "src/main.rs:10" "src/main.rs:20"
                       "src/main.rs:30" "src/main.rs:40 (removed)"
                       "src/main.rs:50"))))
    (syringe-previous-thread)
    (should (looking-at-p "src/main.rs:40 (removed)$"))))

(ert-deftest syringe-test-unseen ()
  "What others changed in a pull request is news until you have seen it."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (should (equal (mapcar (lambda (change) (plist-get change :kind))
                           syringe--changes)
                   '(comment review thread reply thread thread thread)))
    ;; The cursor comes to the first comment of the thread on line 10.
    (syringe-test-in-code "src/main.rs" 10)
    (syringe-open-thread)
    (should (equal (length (syringe--unseen)) 6))
    (should (equal (get-text-property (point) 'face) 'syringe-dim))
    (syringe-open-thread)
    ;; It stays in the list, seen, until the next load.
    (should (equal (length syringe--changes) 7))
    (syringe-test-reload)
    (should (equal (length syringe--changes) 6))
    (syringe-mark-all-seen)
    (syringe-test-reload)
    (should-not syringe--changes)
    ;; Others reply, resolve, edit and delete; the pull request gets a
    ;; commit and is merged.
    (let ((thread (syringe-test-find-thread "T1")))
      (setf (syringe-thread-comments thread)
            (append (syringe-thread-comments thread)
                    (list (syringe-test-comment "C9" "piodul" "Still."))))
      (setf (syringe-thread-resolved (syringe-test-find-thread "T2")) "anna")
      (setf (syringe-comment-body
             (car (syringe-thread-comments (syringe-test-find-thread "T3"))))
            "Why remove it, though?")
      (setf (syringe-thread-comments (syringe-test-find-thread "T4")) nil)
      (plist-put syringe-test-pull :head "newer")
      (plist-put syringe-test-pull :state 'merged))
    (syringe-test-reload)
    (should (equal (mapcar (lambda (change)
                             (cons (plist-get change :kind)
                                   (syringe--change-label change)))
                           syringe--changes)
                   '((commits . "new commits")
                     (merged . "the pull request is merged now")
                     (reply . "new reply")
                     (edited . "edited")
                     (deleted . "a comment of piodul was deleted")
                     (resolved . "resolved by anna"))))
    ;; What you do yourself is no news.
    (syringe-mark-all-seen)
    (setf (syringe-thread-resolved (syringe-test-find-thread "T1")) "me")
    (let ((thread (syringe-test-find-thread "T3")))
      (setf (syringe-thread-comments thread)
            (append (syringe-thread-comments thread)
                    (list (syringe-test-comment "C10" "me" "Mine.")))))
    (syringe-test-reload)
    (should-not syringe--changes)
    ;; What is seen is kept with the pull request, on disk.
    (syringe--close-review)
    (syringe-start syringe-test-root "HEAD~1")
    (should (equal syringe--pull-number 12))
    (should-not syringe--changes)))

(ert-deftest syringe-test-folding ()
  "A resolved thread is folded once it is seen, and news unfolds a thread."
  (syringe-test-with-pull-request
    (let ((thread (lambda () (syringe-test-find-thread "T1"))))
      (setf (syringe-thread-resolved (funcall thread)) "anna")
      (syringe-test-start)
      ;; On the first load everything is news.
      (should-not (syringe--folded-p (funcall thread)))
      (syringe-mark-all-seen)
      ;; Not under the cursor: at the next load.
      (should-not (syringe--folded-p (funcall thread)))
      (syringe-test-reload)
      (should (syringe--folded-p (funcall thread)))
      (should-not (syringe--folded-p (syringe-test-find-thread "T2")))
      ;; By hand, both ways.
      (syringe-test-in-code "src/main.rs" 10)
      (syringe-fold-thread)
      (should-not (syringe--folded-p (funcall thread)))
      (syringe-fold-thread)
      (goto-char (syringe--line-start 19))
      (syringe-fold-thread)
      (should (syringe--folded-p (syringe-test-find-thread "T2")))
      (syringe-test-reload)
      (should (syringe--folded-p (syringe-test-find-thread "T2")))
      ;; News unfolds a thread, also one that was folded by hand.
      (dolist (id '("T1" "T2"))
        (let ((thread (syringe-test-find-thread id)))
          (setf (syringe-thread-comments thread)
                (append (syringe-thread-comments thread)
                        (list (syringe-test-comment (concat "N" id) "bob"
                                                    "News."))))))
      (syringe-test-reload)
      (should-not (syringe--folded-p (funcall thread)))
      (should-not (syringe--folded-p (syringe-test-find-thread "T2")))
      ;; Going into a folded thread unfolds it.
      (syringe-mark-all-seen)
      (syringe-test-reload)
      (should (syringe--folded-p (funcall thread)))
      (goto-char (syringe--line-start 9))
      (syringe-open-thread)
      (should-not (syringe--folded-p (funcall thread)))
      (syringe-open-thread))))

(ert-deftest syringe-test-reply ()
  "A reply is typed in the thread and saved as a pending comment."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 10)
    (syringe-open-thread)
    ;; Nothing is typed yet.
    (goto-char (point-max))
    (should-error (syringe-github-save) :type 'user-error)
    ;; Point does not stay on the prompt.
    (forward-line -1)
    (syringe--github-after-command)
    (should (equal (buffer-substring-no-properties (pos-bol) (point)) "> "))
    (insert "Two\nlines.")
    ;; The frame grows with what is typed.
    (syringe--arrange-threads)
    (should (equal (frame-height) 6))
    (syringe-github-save)
    ;; A pending review is started for the first pending comment.
    (should (equal (reverse syringe-test-wrote)
                   `((find ,(plist-get syringe-test-pull :head))
                     (start-review "PULL")
                     (reply "REVIEW" "T1" "Two\nlines."))))
    (should (string-suffix-p "me  1 day ago  pending\n  Two\n  lines.\n> \n"
                             (syringe-test-text)))
    (should (equal (length (syringe--pending-comments)) 1))
    ;; Going into the thread, the cursor came to its first comment.
    (should (string-search "(6 unseen, 1 pending)" (syringe-test-diff)))
    ;; The second one goes to the same review.
    (goto-char (point-max))
    (forward-line -1)
    (syringe--github-after-command)
    (insert "More.")
    (syringe-github-save)
    (should (equal (car syringe-test-wrote) '(reply "REVIEW" "T1" "More.")))
    (syringe-open-thread)
    ;; In the view, the input line is under each thread.
    (syringe-pull-request)
    (syringe--go-to-input (syringe-test-find-thread "T2"))
    (insert "From the view.")
    (syringe-github-save)
    (should (equal (car syringe-test-wrote)
                   '(reply "REVIEW" "T2" "From the view.")))
    (should (string-search "  From the view.\n> \n" (syringe-test-text)))))

(ert-deftest syringe-test-new-comment ()
  "A new comment starts a thread under its line, on GitHub once it is saved."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 12)
    ;; A thread that is left with nothing typed is given up.
    (syringe-add-comment)
    (should (equal (syringe-test-text) "> \n"))
    (syringe-open-thread)
    (should-not syringe--drafts)
    (should (equal (syringe-test-threads (syringe-test-main))
                   '((10 "T1") (20 "T2"))))
    ;; GitHub counts the line in the newest commit: there the file has
    ;; a line more above line 12 than the file has here.
    (syringe-test-edit-main (lambda ()
                              (goto-char (point-min))
                              (kill-whole-line)))
    (goto-char (syringe--line-start 10))
    (syringe-add-comment)
    ;; A comment of several lines is saved whole, also from a line
    ;; in the middle of it.
    (insert "Why?\n\nAnd why so?")
    (forward-line -1)
    (syringe-github-save)
    (should (equal (car syringe-test-wrote)
                   '(add-thread "REVIEW" "src/main.rs" 12 right
                                "Why?\n\nAnd why so?")))
    (should-not syringe--drafts)
    (should (eq (selected-frame) (syringe--main-frame)))
    (should (equal (syringe-test-threads (syringe-test-main))
                   '((9 "T1") (11 "T-NEW1") (19 "T2"))))
    ;; A removed line is counted in the code that the pull request
    ;; started from.
    (syringe-test-in-diff (concat "-" (syringe-test-line 40)))
    (syringe-add-comment)
    (insert "Gone?")
    (syringe-github-save)
    (should (equal (car syringe-test-wrote)
                   '(add-thread "REVIEW" "src/main.rs" 40 left "Gone?")))))

(ert-deftest syringe-test-comment-refused ()
  "Whether a line can take a comment is said before anything is typed."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 30)
    ;; The file is not saved.
    (end-of-line)
    (insert " // edited")
    (should (string-match-p "\\`Save src/main.rs first"
                            (cadr (should-error (syringe-add-comment)
                                                :type 'user-error))))
    ;; The line is not committed.
    (save-buffer)
    (should (string-match-p "\\`This line is not committed"
                            (cadr (should-error (syringe-add-comment)
                                                :type 'user-error))))
    (should-not syringe--drafts)
    (should-not (assq 'add-thread syringe-test-wrote))
    ;; GitHub takes no comment on a line that the changes of the pull
    ;; request do not show: they show lines 7 to 13 and 37 to 42.  That
    ;; is asked about before anything is typed, and without a yes no
    ;; comment is started.
    (goto-char (syringe--line-start 19))
    (setq syringe-test-yes nil)
    (syringe-add-comment)
    (should (string-match-p "do not show it.*Comment on the whole file instead"
                            (car syringe-test-asked)))
    (should-not syringe--drafts)
    (should (eq (selected-frame) (syringe--main-frame)))
    ;; With a yes the comment is one on the whole file.  It is typed
    ;; under the line all the same, and saved without another question.
    (setq syringe-test-yes t)
    (syringe-add-comment)
    (should (equal (syringe-test-text) "about the whole file\n> \n"))
    (insert "Twenty.")
    (syringe-github-save)
    (should (equal (car syringe-test-wrote)
                   '(add-thread "REVIEW" "src/main.rs" nil nil "Twenty.")))
    (should (= (length syringe-test-asked) 2))
    ;; GitHub may still refuse a line that the changes show here.  The
    ;; text stays, and the comment can go on the whole file.
    (syringe-test-in-code "src/main.rs" 12)
    (syringe-add-comment)
    (should (= (length syringe-test-asked) 2))
    (insert "Twelve.")
    (setq syringe-test-refuse "the line must be part of the diff"
          syringe-test-yes nil)
    (should (equal (cadr (should-error (syringe-github-save)))
                   "GitHub refused: the line must be part of the diff"))
    (should (string-match-p "the line must be part of the diff.*\
Comment on the whole file instead"
                            (car syringe-test-asked)))
    (should (equal (syringe-test-text) "> Twelve.\n"))
    (setq syringe-test-yes t)
    (syringe-github-save)
    (should (equal (car syringe-test-wrote)
                   '(add-thread "REVIEW" "src/main.rs" nil nil "Twelve.")))
    ;; A file that the pull request does not change takes no comment.
    (syringe-test-in-code ".gitignore" 1)
    (should (string-match-p "the pull request does not change it"
                            (cadr (should-error (syringe-add-comment)
                                                :type 'user-error))))
    ;; A review of what is not committed takes no comments at all.
    (syringe-start syringe-test-root)
    (syringe-test-in-code "src/main.rs" 20)
    (should (string-match-p "this review is of changes that are not committed"
                            (cadr (should-error (syringe-add-comment)
                                                :type 'user-error))))))

(ert-deftest syringe-test-comment-outdated ()
  "A comment on a line that a later commit changed goes where the line went."
  (syringe-test-with-pull-request
    ;; The pull request gets a third commit, which rewords line 30.  The
    ;; second commit is checked out and reviewed.
    (let ((second (plist-get syringe-test-pull :head)))
      (syringe-test-write "src/main.rs"
                          (string-replace
                           (syringe-test-line 30) (syringe-test-line 30 "later")
                           (syringe-test-git "show" "HEAD:src/main.rs")))
      (syringe-test-git "commit" "-q" "-a" "-m" "three")
      (plist-put syringe-test-pull :head
                 (string-trim (syringe-test-git "rev-parse" "HEAD")))
      (syringe-test-git "checkout" "-q" "--detach" second)
      (syringe-test-start)
      (syringe-test-in-code "src/main.rs" 30)
      (syringe-add-comment)
      ;; The thread says so from the start.
      (should (equal (syringe-test-text) "outdated\n> \n"))
      (insert "Why?")
      (syringe-github-save)
      (should (equal (car syringe-test-wrote)
                     `(add-thread
                       "REVIEW" "src/main.rs" 30 right
                       ,(format "(Outdated: this is about a line of commit \
%s: `%s`)\n\nWhy?"
                                (substring second 0 7)
                                (syringe-test-line 30))))))))

(ert-deftest syringe-test-edit-delete-resolve ()
  "A pending comment can be edited and deleted; a thread resolved and reopened."
  (syringe-test-with-pull-request
    (let ((thread (syringe-test-find-thread "T1")))
      (setf (syringe-thread-comments thread)
            (append (syringe-thread-comments thread)
                    (list (syringe-test-comment "P1" "me" "Draft." 'pending)))))
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 10)
    (syringe-open-thread)
    ;; Only a pending comment of yours.
    (goto-char (point-min))
    (should-error (syringe-edit-comment) :type 'user-error)
    (should-error (syringe-delete-comment) :type 'user-error)
    (search-forward "Draft.")
    (syringe-edit-comment)
    (should (string-suffix-p "edit> Draft.\n" (syringe-test-text)))
    (insert " Better.")
    (syringe-github-save)
    (should (equal (car syringe-test-wrote) '(edit "P1" "Draft. Better.")))
    (should (string-suffix-p "  Draft. Better.\n> \n" (syringe-test-text)))
    ;; Calling it again gives the change up.
    (goto-char (point-min))
    (search-forward "Draft.")
    (syringe-edit-comment)
    (syringe-edit-comment)
    (should (string-suffix-p "  Draft. Better.\n> \n" (syringe-test-text)))
    (goto-char (point-min))
    (search-forward "Draft.")
    (syringe-delete-comment)
    (should (equal (car syringe-test-wrote) '(delete "P1")))
    (should-not (string-search "Draft." (syringe-test-text)))
    ;; Resolving works from the line above the thread too, and is no
    ;; news, nor is reopening.
    (syringe-open-thread)
    (syringe-mark-all-seen)
    (syringe-resolve-thread)
    (should (equal (car syringe-test-wrote) '(resolve "T1" t)))
    (syringe-resolve-thread)
    (should (equal (car syringe-test-wrote) '(resolve "T1" nil)))
    (should-not syringe--changes)))

(ert-deftest syringe-test-submit ()
  "The pending comments are submitted as one review, after a last question."
  (syringe-test-with-pull-request
    (let ((thread (syringe-test-find-thread "T1")))
      (setf (syringe-thread-comments thread)
            (append (syringe-thread-comments thread)
                    (list (syringe-test-comment "P1" "me" "Draft." 'pending))))
      (plist-put syringe-test-pull :review "REVIEW"))
    (syringe-test-start)
    (syringe-pending-comments)
    ;; The view of the pending comments has their threads only.
    (should (string-search "Draft." (syringe-test-text)))
    (should-not (string-search "And twenty?" (syringe-test-text)))
    ;; The command ends with the cursor in the popup.  It does not wait
    ;; there in a recursive edit, which this test could not get out of.
    (syringe-test-choose "request changes" #'syringe-submit-review)
    (should (syringe--in-popup-p))
    (should (equal (buffer-name) syringe--summary-buffer))
    (insert "All in all.")
    (setq syringe-test-yes nil)
    (call-interactively (key-binding (kbd "C-c C-c")))
    (should (equal (car syringe-test-asked)
                   "Submit 1 comment as \"request changes\"? "))
    (should-not (assq 'submit syringe-test-wrote))
    (should-not (syringe--popup-open-p))
    ;; A review that is given up asks nothing, and its summary is gone.
    (syringe-test-choose "comment" #'syringe-submit-review)
    (should (equal (syringe-test-text) ""))
    (insert "Never mind.")
    (call-interactively (key-binding (kbd "C-c C-k")))
    (should-not (syringe--popup-open-p))
    (should-not (get-buffer syringe--summary-buffer))
    (should (= (length syringe-test-asked) 1))
    (setq syringe-test-yes t)
    (syringe-test-choose "approve" #'syringe-submit-review)
    (insert "\nAll in all.\n")
    (call-interactively (key-binding (kbd "C-c C-c")))
    (should (equal (car syringe-test-wrote)
                   '(submit "PULL" "REVIEW" approve "All in all.")))
    (should-not (syringe--pending-comments))
    ;; A summary goes away with its pull request.
    (syringe-test-choose "comment" #'syringe-submit-review)
    (syringe-choose-pull-request nil)
    (should-not (get-buffer syringe--summary-buffer))
    (should-not (syringe--in-popup-p))))

(ert-deftest syringe-test-summary-stays ()
  "The summary of a review stays on the screen until it is finished."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (let ((conversation (syringe-test-dot 5)))
      (syringe-test-choose "comment" #'syringe-submit-review)
      (insert "Half a summary")
      (let ((summary (current-buffer)))
        ;; Leaving the popup does not close it.
        (syringe-open-conversation)
        (should-not (syringe--in-popup-p))
        ;; It stays on a line without a dot, and on the line of a dot,
        ;; whose conversation does not open.
        (dolist (line '(20 5))
          (syringe-test-in-code "src/main.rs" line)
          (run-hooks 'post-command-hook)
          (should (syringe--popup-open-p))
          (should (eq (syringe--popup-buffer) summary)))
        ;; A new dot is refused.
        (syringe-test-in-code "src/main.rs" 20)
        (should-error (syringe-toggle-dot) :type 'user-error)
        (should (equal syringe--conversations (list conversation)))
        ;; The key for a conversation goes to the summary, which has
        ;; what was typed, and not to the conversation of the line.
        (syringe-test-in-code "src/main.rs" 5)
        (syringe-open-conversation)
        (should (syringe--in-popup-p))
        (should (equal (syringe-test-text) "Half a summary"))
        ;; Once the review is given up, the usual rule holds again.
        (call-interactively (key-binding (kbd "C-c C-k")))
        ;; After a command, the buffer of the selected window is current.
        (set-buffer (window-buffer))
        (run-hooks 'post-command-hook)
        (should (eq (syringe-test-popup) conversation))
        (syringe-test-in-code "src/main.rs" 20)
        (run-hooks 'post-command-hook)
        (should-not (syringe-test-popup)))
      ;; A summary takes the popup from a pinned conversation, which
      ;; comes back after it.
      (syringe-test-in-code "src/main.rs" 5)
      (syringe-pin-conversation)
      (syringe-test-in-code "src/main.rs" 20)
      (syringe-test-choose "comment" #'syringe-submit-review)
      (should (equal (buffer-name) syringe--summary-buffer))
      (should-not (frame-parameter syringe--popup 'syringe-pinned))
      (call-interactively (key-binding (kbd "C-c C-k")))
      (set-buffer (window-buffer))
      (run-hooks 'post-command-hook)
      (should (eq (syringe-test-popup) conversation))
      (should (frame-parameter syringe--popup 'syringe-pinned)))))

(ert-deftest syringe-test-view ()
  "The view shows the whole pull request, in the order of the code."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :body "<!-- Say why. -->\r\n<b>Why.</b>")
    (syringe-test-start)
    (syringe-pull-request)
    (let ((text (syringe-test-text)))
      (should (string-prefix-p "Pull request #12: Rework\n" text))
      ;; The description is shown without its HTML.
      (should (string-search "\n\n**Why.**\n" text))
      (should-not (string-search "Say why." text))
      ;; A line across the window stands before every comment that is
      ;; in no thread and before every thread, and nowhere else.
      (let ((rule (concat "\n" (make-string (1- (window-body-width)) ?=) "\n")))
        (should (equal (mapcar (lambda (part)
                                 (car (split-string part "\n\\|  ")))
                               (cdr (split-string text rule)))
                       '("bob" "piodul" "src/main.rs:10" "src/main.rs:20"
                         "src/main.rs:30" "src/main.rs:40 (removed)"))))
      ;; Line numbers take columns of the window.  The lines leave
      ;; room for them, so that they do not go on in the next line.
      (setq-local display-line-numbers t)
      (syringe--redraw)
      (should (string-search (concat "\n"
                                     (make-string (- (window-body-width) 8) ?=)
                                     "\nbob  ")
                             (syringe-test-text)))
      (setq-local display-line-numbers nil)
      (syringe--redraw)
      ;; What concerns the whole pull request comes first, then the
      ;; threads by file and line; each has the part of the diff.
      (should (equal (mapcar (lambda (words) (string-search words text))
                             '("Why." "A general comment." "Fine." "Why ten?"
                               "And twenty?" "Gone." "Why remove it?"))
                     (sort (mapcar (lambda (words) (string-search words text))
                                   '("Why." "A general comment." "Fine."
                                     "Why ten?" "And twenty?" "Gone."
                                     "Why remove it?"))
                           #'<)))
      (should (string-search (concat "src/main.rs:40 (removed)\n-"
                                     (syringe-test-line 40))
                             text)))
    ;; RET goes to the line of a thread in the code.
    (search-forward "And twenty?")
    (syringe-github-visit)
    (should (eq (current-buffer) (syringe-test-main)))
    (should (equal (line-number-at-pos nil t) 20))
    ;; A removed line is in the diff only.
    (syringe-pull-request)
    (goto-char (point-min))
    (search-forward "Why remove it?")
    (syringe-github-visit)
    (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                   (concat "-" (syringe-test-line 40))))
    ;; The code that is checked out does not have the line.
    (syringe-pull-request)
    (goto-char (point-min))
    (search-forward "Gone.")
    (should (string-match-p
             "started on commit c0ffee"
             (cadr (should-error (syringe-github-visit) :type 'user-error))))
    ;; The view of the unseen changes has what is news only.
    (syringe-mark-all-seen)
    (syringe-test-reload)
    (let ((thread (syringe-test-find-thread "T2")))
      (setf (syringe-thread-comments thread)
            (append (syringe-thread-comments thread)
                    (list (syringe-test-comment "C9" "bob" "Me too.")))))
    (syringe-test-reload)
    (syringe-unseen-changes)
    (should (string-search "bob  1 day ago  new reply\n  Me too." (syringe-test-text)))
    (should-not (string-search "Why ten?" (syringe-test-text)))
    (should-not (string-search "A general comment." (syringe-test-text)))
    ;; The list of threads goes to the code, or to the view.
    (syringe-test-choose "src/main.rs:20" #'syringe-list-threads)
    (should (eq (current-buffer) (syringe-test-main)))
    (syringe-test-choose "src/main.rs:30" #'syringe-list-threads)
    (should (equal (buffer-name) syringe--view-buffer))
    (should (looking-at-p "=+\nsrc/main.rs:30\n"))
    (syringe-github-quit)
    (should-not (equal (buffer-name) syringe--view-buffer))))

(ert-deftest syringe-test-comment-links ()
  "The name of a file in a comment is a link, with a line or without one."
  (syringe-test-with-pull-request
    (plist-put syringe-test-pull :body "Start in notes.txt.")
    (setf (syringe-comment-body
           (car (syringe-thread-comments (syringe-test-find-thread "T1"))))
          "As in `src/\u200bmain.rs:20`.  See notes.txt, not nowhere.rs or \
src; e.g. <b>src/main.rs</b>.")
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 10)
    (syringe-open-thread)
    ;; Only what names a file of the repository is a link.
    (let ((links nil))
      (goto-char (point-min))
      (while (forward-button 1 nil nil t)
        (push (button-label (button-at (point))) links))
      (should (equal (nreverse links)
                     '("src/main.rs:20" "notes.txt" "src/main.rs"))))
    ;; The commands of a conversation move between the links.
    (goto-char (point-max))
    (syringe-next-link)
    (should (equal (button-label (button-at (point))) "src/main.rs:20"))
    (syringe-previous-link)
    (should (equal (button-label (button-at (point))) "src/main.rs"))
    ;; The comment has been seen now and is dimmed; a link in it still
    ;; looks like one.
    (should (equal (get-text-property (point) 'face) '(syringe-link syringe-dim)))
    ;; RET on a link leads out of the thread, to the line.
    (syringe-next-link)
    (syringe-github-visit)
    (should-not (frame-parent))
    (should (eq (current-buffer) (syringe-test-main)))
    (should (= (line-number-at-pos nil t) 20))
    ;; A link without a line leads to the file, where the cursor was
    ;; in it.  The description of the pull request has links too.
    (with-current-buffer (find-file-noselect (syringe-test-path "notes.txt"))
      (goto-char (syringe--line-start 1)))
    (syringe-pull-request)
    (goto-char (point-min))
    (syringe-next-link)
    (should (equal (button-label (button-at (point))) "notes.txt"))
    (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                   "Start in notes.txt."))
    (syringe-github-visit)
    (should (file-equal-p buffer-file-name (syringe-test-path "notes.txt")))
    (should (= (line-number-at-pos nil t) 2))
    (should (eq (syringe--window-role (selected-window)) 'code))))

(ert-deftest syringe-test-dot-on-comment ()
  "A dot on a comment of GitHub belongs to the pull request."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 10)
    (syringe-open-thread)
    (forward-line 1)
    (should-error (progn (goto-char (point-max)) (syringe-toggle-dot))
                  :type 'user-error)
    (goto-char (point-min))
    (forward-line 1)
    (syringe-toggle-dot)
    (let ((conversation (car syringe--conversations)))
      (should (equal (syringe-conversation-title conversation)
                     "piodul on src/main.rs:10"))
      (should (equal (syringe-conversation-item conversation) "C1"))
      (syringe-test-say "Is this right?")
      ;; The robot hears whose comment it is, where it is and all of it.
      (should (equal (syringe-test-prompt)
                     "This is a new conversation, about piodul on \
src/main.rs:10 on GitHub (https://example.com/C1).  The line is:
Why ten?

My message:
Is this right?"))
      (syringe-test-answer "Yes.")
      (syringe-open-conversation)
      ;; Back in the thread.
      (should (equal (syringe-thread-id syringe--thread) "T1"))
      (should (equal (syringe-test-dots (current-buffer)) '(2)))
      (syringe-open-thread)
      ;; The comment has its dot in the view too.
      (syringe-pull-request)
      (should (equal (mapcar (lambda (dot)
                               (with-current-buffer (overlay-buffer dot)
                                 (save-excursion
                                   (goto-char (overlay-start dot))
                                   (buffer-substring-no-properties
                                    (pos-bol) (pos-eol)))))
                             (syringe--live-dots conversation))
                     '("  Why ten?" "  Why ten?")))
      ;; It is saved with the pull request, not with the review.
      (should-not (plist-get (syringe-test-saved) :conversations))
      (should (equal (length (plist-get (syringe--read-data (syringe--pull-file))
                                        :conversations))
                     1)))
    ;; Another review, with another robot, has the conversation too; its
    ;; robot is told what was said.
    (syringe-test-write "notes.txt" "more\n" t)
    (syringe-start syringe-test-root)
    (syringe-test-answer "ready")
    (let ((conversation (car syringe--conversations)))
      (should (equal (syringe-conversation-item conversation) "C1"))
      (syringe-test-in-code "src/main.rs" 10)
      (syringe-open-thread)
      (should (equal (syringe-test-dots (current-buffer)) '(2)))
      (goto-char (syringe--line-start 1))
      (syringe-open-conversation)
      (syringe-test-say "And now?")
      (should (string-match-p
               "\\`This is a new conversation, about piodul on \
src/main.rs:10 on GitHub (.*)\\.  The line is:\nWhy ten\\?\n\
We talked about it before, in another review\\.  This was said:\n\
Me: Is this right\\?\nYou: Yes\\.\n\nMy message:\nAnd now\\?\\'"
               (syringe-test-prompt))))))

;;;; The p4 and curl programs

;; These tests run the real functions that reach Perforce and Swarm,
;; with shell scripts in the place of p4 and curl.

(defun syringe-test-script (directory name text)
  "Write the shell script TEXT as the program NAME in DIRECTORY; return its name.
The script runs in DIRECTORY, wherever it is called from."
  (let ((program (expand-file-name name directory)))
    (write-region (concat "#!/bin/sh\ncd \"$(dirname \"$0\")\"\n" text)
                  nil program nil 'silent)
    (set-file-modes program #o700)
    program))

(defun syringe-test-lines (file)
  "Return the lines of FILE that are not empty."
  (split-string (syringe--read-text file) "\n" t))

(ert-deftest syringe-test-p4-program ()
  "What p4 prints becomes records, and the contents of a file are fetched once."
  (ert-with-temp-directory directory
    (let* ((root (directory-file-name directory))
           (file (lambda (name) (expand-file-name name directory)))
           (syringe-p4-reviews (funcall file "reviews"))
           ;; A file with this name says that a workspace may be here.
           (process-environment (cons "P4CONFIG=p4config" process-environment))
           (syringe-p4-program
            (syringe-test-script directory "p4" "\
echo \"$*\" >> calls
case \"$*\" in
  '-ztag info') cat info;;
  '-ztag opened') cat opened;;
  '-ztag opened -c 5') cat opened;;
  '-ztag describe -S -s 7') cat described;;
  'print -q -o '*' //depot/trunk/a/one.c#9') echo before > \"$4\";;
  *) echo 'no such thing' >&2; exit 1;;
esac
")))
      (make-directory (funcall file "a"))
      (write-region "" nil (funcall file "p4config") nil 'silent)
      (write-region (format "\
... userName me
... clientRoot %s
... transportInfo retransmits 0
options timestamps

"
                            root)
                    nil (funcall file "info") nil 'silent)
      (write-region "\
... depotFile //depot/trunk/a/one.c
... clientFile //ws/a/one.c
... rev 9
... haveRev 9
... action edit
... change default
... type text

... depotFile //depot/trunk/two.c
... clientFile //ws/two.c
... rev 1
... haveRev none
... action add
... change 5
... type text

"
                    nil (funcall file "opened") nil 'silent)
      (write-region (concat "\
... change 7
... user swarm
... desc Title

More.

... status pending
"
                            ;; A field without a value.
                            "... shelved \n"
                            "\
... depotFile0 //depot/trunk/a/one.c
... action0 edit
... type0 text
... rev0 9
... fileSize0 4
... digest0 AB12
... depotFile1 //depot/trunk/two.c
... action1 add
... type1 text
... rev1 1
... fileSize1 5
... digest1 CD34

")
                    nil (funcall file "described") nil 'silent)
      (let ((records (syringe-p4--described directory 7)))
        (should (equal (alist-get 'desc (car records)) "Title\n\nMore."))
        (should (equal (alist-get 'shelved (car records)) ""))
        ;; The number after the name of a field is left out, and the
        ;; empty line at the end is no part of the last value.
        (should (equal (mapcar (lambda (record)
                                 (let-alist record
                                   (list .depotFile .action .digest)))
                               (cdr records))
                       '(("//depot/trunk/a/one.c" "edit" "AB12")
                         ("//depot/trunk/two.c" "add" "CD34")))))
      ;; The workspace need not have a file where the depot has it.
      (should (equal (mapcar (lambda (record)
                               (let-alist record (list .path .haveRev)))
                             (syringe-p4--opened directory))
                     '(("a/one.c" "9") ("two.c" "none"))))
      ;; Where p4 fails, there is one empty record.
      (should (equal (syringe-p4--described directory 8) '(nil)))
      (should (equal (syringe-p4-head directory '(review . 7)) "Title"))
      (should (equal (syringe-p4-kind directory "") '(changelist . "default")))
      (should (equal (syringe-p4-kind directory "5") '(changelist . "5")))
      (should (equal (syringe-p4-kind directory "7") '(review . 7)))
      (should-error (syringe-p4-kind directory "seven") :type 'user-error)
      (should (equal (syringe-p4-root (funcall file "a"))
                     (file-name-as-directory root)))
      (should-not (syringe-p4-root "/"))
      (let ((syringe-p4-program "syringe-test-no-such-program"))
        (should-not (syringe-p4-root directory)))
      (should (equal (syringe-p4-directory "/a/b/")
                     (expand-file-name "!a!b" syringe-p4-reviews)))
      (let ((copy (syringe-p4--copy directory "//depot/trunk/a/one.c#9")))
        (should (equal (syringe--read-text copy) "before\n"))
        (should (file-in-directory-p copy syringe-p4-reviews))
        (should (equal (syringe-p4--copy directory "//depot/trunk/a/one.c#9")
                       copy)))
      (should-not (syringe-p4--copy directory "//depot/trunk/a/none.c#1"))
      ;; A file that Perforce has was asked for once.
      (should (equal (seq-filter (lambda (call) (string-prefix-p "print" call))
                                 (syringe-test-lines (funcall file "calls")))
                     (list (format "print -q -o %s //depot/trunk/a/one.c#9"
                                   (syringe-p4--copy
                                    directory "//depot/trunk/a/one.c#9"))
                           (format "print -q -o %s //depot/trunk/a/none.c#1"
                                   (expand-file-name
                                    (md5 "//depot/trunk/a/none.c#1")
                                    (file-name-directory
                                     (syringe-p4--copy
                                      directory
                                      "//depot/trunk/a/one.c#9"))))))))))

(ert-deftest syringe-test-swarm-curl ()
  "A request goes to Swarm through curl; what Swarm refuses is an error."
  (ert-with-temp-directory directory
    (let* ((syringe-swarm--servers
            (list (list directory "https://swarm.example.com" "me")))
           (syringe-curl-program
            (syringe-test-script directory "curl" "\
printf '%s\\n' \"$@\" > arguments
case \"$*\" in
  *'-X GET'*) ;;
  *) cat > input;;
esac
case \"$*\" in
  */comments/8) printf '%s\\n400' '{\"error\":\"Bad Request\",\"details\":{\"taskState\":\"Invalid task state\"}}';;
  */reviews/9) echo 'curl: (6) Could not resolve host' >&2; printf '\\n000'; exit 6;;
  *) printf '%s\\n200' '{\"comment\":{\"id\":5,\"context\":[],\"flags\":[\"closed\"]}}';;
esac
"))
           (sent (lambda (&rest arguments)
                   (should (equal (syringe-test-lines
                                   (expand-file-name "arguments" directory))
                                  (append '("-sS" "-u" "me:" "-X")
                                          (list (car arguments))
                                          '("-H" "Accept: application/json"
                                            "-w" "%{http_code}")
                                          (cdr arguments))))))
           (answer '((comment (id . 5) (context) (flags "closed"))))
           (result nil)
           (later (lambda (path)
                    (setq result nil)
                    (let ((process (syringe-swarm--later
                                    directory path
                                    (lambda (&rest answer)
                                      (setq result answer)))))
                      (with-timeout (30 (error "Swarm has not answered"))
                        (while (not result)
                          (accept-process-output process 0.1))))
                    result)))
      ;; JSON goes in through the standard input.
      (should (equal (syringe-swarm--call directory "POST" "/api/v9/comments/"
                                          "{\"body\":\"Żółw\"}")
                     answer))
      (funcall sent "POST" "-H" "Content-Type: application/json"
               "--data-binary" "@-"
               "https://swarm.example.com/api/v9/comments/")
      (should (equal (syringe--read-text (expand-file-name "input" directory))
                     "{\"body\":\"Żółw\"}"))
      (syringe-swarm--call directory "PATCH" "/api/v9/comments/5"
                           '("taskState=open"))
      (funcall sent "PATCH" "--data-urlencode" "taskState=open"
               "https://swarm.example.com/api/v9/comments/5")
      (should (equal (cadr (should-error
                            (syringe-swarm--call directory "PATCH"
                                                 "/api/v9/comments/8"
                                                 '("taskState=done"))))
                     "Swarm refused: Bad Request  Invalid task state"))
      ;; Curl ends with a status of its own when nothing answers.
      (should (equal (cadr (should-error
                            (syringe-swarm--call directory "GET"
                                                 "/api/v9/reviews/9")))
                     "Swarm did not answer: curl: (6) Could not resolve host"))
      (should (equal (funcall later "/api/v9/reviews/7") (list t answer)))
      (funcall sent "GET" "https://swarm.example.com/api/v9/reviews/7")
      (should (equal (funcall later "/api/v9/reviews/9")
                     '(nil "Swarm did not answer: curl: (6) Could not \
resolve host")))
      (let ((syringe-curl-program "syringe-test-no-such-program"))
        (should (equal (funcall later "/api/v9/reviews/7")
                       '(nil "Cannot find the program \
`syringe-test-no-such-program'"))))
      ;; A Perforce server need not have a Swarm.
      (let ((syringe-swarm--servers nil))
        (cl-letf (((symbol-function 'syringe-p4--run) #'ignore))
          (should (equal (funcall later "/api/v9/reviews/7")
                         '(nil "Perforce does not say where its Swarm is")))
          (let ((syringe--root directory))
            (should (equal (syringe-swarm-description 7) ""))))))))

;;;; Perforce and Swarm

;; These tests have a fake Perforce and a fake Swarm.  The scratch
;; repository is the workspace: the files that its second commit
;; changed are open, and what its first commit has is what the
;; workspace has of the depot.  The fakes stand where syringe would
;; run p4 and curl, and answer with what those print.

(defvar syringe-test-open nil
  "The open files of the fake workspace, each (PATH ACTION CHANGELIST).")

(defvar syringe-test-shelves nil
  "The shelved changelists of the fake Perforce, each (NUMBER . FILES).
FILES are the open files as they were shelved, each (PATH . TEXT),
with TEXT nil for a file that is deleted.")

(defvar syringe-test-review nil
  "The review that the fake Swarm has, as the JSON of Swarm reads here.")

(defvar syringe-test-comments nil
  "The comments that the fake Swarm has, the oldest first, as its JSON reads.")

(defvar syringe-test-deaf nil
  "If non-nil, the fake Swarm drops a vote, as Swarm drops one of the author.")

(defun syringe-test-shelve (change &rest texts)
  "Shelve the open files of the fake workspace in CHANGE, as they are now.
TEXTS are files that the shelf has with another text, each (PATH . TEXT)."
  (setf (alist-get change syringe-test-shelves)
        (mapcar (pcase-lambda (`(,path ,action ,_))
                  (cons path
                        (cond ((assoc path texts)
                               (cdr (assoc path texts)))
                              ((not (equal action "delete"))
                               (syringe--read-text (syringe-test-path path))))))
                syringe-test-open)))

(defun syringe-test-new-version (&rest texts)
  "Give the review of the fake Swarm a new version, the work of anna.
It has the open files of the fake workspace as they are now, but for
TEXTS, which are as `syringe-test-shelve' takes them.  Swarm keeps
each version in a changelist of its own, and the changelist of the
review has the newest."
  (let* ((versions (alist-get 'versions syringe-test-review))
         (archive (+ 78 (length versions))))
    (apply #'syringe-test-shelve archive texts)
    (apply #'syringe-test-shelve 77 texts)
    (setf (alist-get 'versions syringe-test-review)
          (append versions
                  `(((change . 77) (user . "anna")
                     (archiveChange . ,archive)))))))

(defun syringe-test-post (user body &optional context task)
  "Have USER post a comment that says BODY on the fake Swarm; return its number.
CONTEXT says where the comment is, as a request to Swarm says it, and
TASK is its task state if it is a task.  As Swarm does, the fake adds
the line of the comment and the lines above it to CONTEXT."
  (let-alist context
    (let* ((id (1+ (length syringe-test-comments)))
           (path (and .file (string-remove-prefix "//depot/" .file)))
           (number (and-let* ((number (or .leftLine .rightLine)))
                     (string-to-number (format "%s" number))))
           (text (cond ((not number) nil)
                       (.leftLine
                        (syringe-test-git "show" (concat "HEAD~1:" path)))
                       (t
                        (let-alist (nth (1- .version)
                                        (alist-get 'versions
                                                   syringe-test-review))
                          (cdr (assoc path (alist-get .archiveChange
                                                      syringe-test-shelves)))))))
           (lines (and text
                       (seq-subseq (split-string text "\n")
                                   (max 0 (- number 5)) number))))
      (setq syringe-test-comments
            (append
             syringe-test-comments
             `(((id . ,id) (user . ,user) (body . ,body)
                (time . ,(+ (- (floor (float-time)) 86500) id))
                (flags) (taskState . ,(or task "comment"))
                (context
                 ,@context
                 ,@(and lines
                        `((content
                           ,@(mapcar (lambda (line) (concat " " line))
                                     (butlast lines))
                           ,(concat (if .leftLine "-" "+")
                                    (car (last lines)))))))))))
      id)))

(defun syringe-test-p4 (_root &rest args)
  "Return what p4 would print for ARGS in the fake workspace.
Return nil where p4 would fail."
  (pcase args
    ('("-ztag" "info")
     (format "... userName me\n... clientRoot %s\n\n"
             (directory-file-name syringe-test-root)))
    ('("-ztag" "property" "-l" "-n" "P4.Swarm.URL")
     "... name P4.Swarm.URL\n... value https://swarm.example.com/\n\
... time 1\n\n")
    (`("-ztag" "opened" . ,only)
     (mapconcat
      (pcase-lambda (`(,path ,action ,change))
        (if (and only (not (equal change (nth 1 only))))
            ""
          (format "... depotFile //depot/%s\n... clientFile //ws/%s\n\
... rev 3\n... haveRev %s\n... action %s\n... change %s\n... type text\n\n"
                  path path (if (equal action "add") "none" "3")
                  action change)))
      syringe-test-open ""))
    (`("-ztag" "describe" "-S" "-s" ,change)
     (and-let* ((shelf (assq (string-to-number change) syringe-test-shelves)))
       (concat
        (format "... change %s\n... user swarm\n... desc %s\n\
... status pending\n... shelved \n"
                change (alist-get 'description syringe-test-review))
        (cl-loop for (path . text) in (cdr shelf)
                 for number from 0
                 concat (format "... depotFile%d //depot/%s\n\
... action%d %s\n... type%d text\n... rev%d 3\n"
                                number path
                                number (nth 1 (assoc path syringe-test-open))
                                number number)
                 ;; A file that is deleted has no contents.
                 concat (if text
                            (format "... fileSize%d %d\n... digest%d %s\n"
                                    number (string-bytes text)
                                    number (upcase (md5 text)))
                          ""))
        "\n")))
    (`("print" "-q" "-o" ,copy ,file)
     (and-let* ((text
                 (cond ((string-match "\\`//depot/\\(.*\\)@=\\([0-9]+\\)\\'"
                                      file)
                        (cdr (assoc (match-string 1 file)
                                    (alist-get (string-to-number
                                                (match-string 2 file))
                                               syringe-test-shelves))))
                       ((string-match "\\`//depot/\\(.*\\)#[0-9]+\\'" file)
                        (ignore-errors
                          (syringe-test-git
                           "show" (concat "HEAD~1:" (match-string 1 file))))))))
       (write-region text nil copy nil 'silent)
       ""))))

(defun syringe-test-swarm (_directory method path &optional data)
  "Answer the request METHOD of PATH with DATA as Swarm would.
The answer is JSON as it reads here.  A request that changes
something is noted in `syringe-test-wrote', with its JSON read.  A
comment that says `syringe-test-refuse' is refused."
  (let ((data (if (stringp data) (syringe--json data) data)))
    (unless (equal method "GET")
      (push (list method path data) syringe-test-wrote))
    (cond
     ((equal (list method path) '("GET" "/api/v9/reviews/77"))
      `((review . ,(copy-tree syringe-test-review))))
     ((string-match "\\`/api/v9/comments\\?topic=reviews/77&max=\\([0-9]+\\)\
\\(?:&after=\\([0-9]+\\)\\)?\\'"
                    path)
      (let* ((after (string-to-number (or (match-string 2 path) "0")))
             (page (seq-take (seq-filter (lambda (comment)
                                           (> (alist-get 'id comment) after))
                                         syringe-test-comments)
                             (string-to-number (match-string 1 path)))))
        `((comments . ,(copy-tree page))
          (lastSeen . ,(alist-get 'id (car (last page)))))))
     ((equal (list method path) '("POST" "/api/v9/comments/"))
      (let-alist data
        (when (equal .body syringe-test-refuse)
          (error "Swarm refused: Bad Request"))
        `((comment (id . ,(syringe-test-post "me" .body .context
                                             .taskState))))))
     ((and (equal method "PATCH")
           (string-match "\\`/api/v9/comments/\\([0-9]+\\)\\'" path))
      (setf (alist-get 'taskState
                       (nth (1- (string-to-number (match-string 1 path)))
                            syringe-test-comments))
            (string-remove-prefix "taskState=" (car data)))
      nil)
     ((string-match "\\`/reviews/77/vote/\\(up\\|down\\)\\'" path)
      (unless syringe-test-deaf
        (setf (alist-get 'me (alist-get 'participants syringe-test-review))
              `((vote (value . ,(if (equal (match-string 1 path) "up") 1 -1))
                      (version . ,(length (alist-get 'versions
                                                     syringe-test-review)))
                      (isStale . nil)))))
      '((isValid . t)))
     (t (error "Swarm refused: Not Found")))))

(defun syringe-test-call-with-swarm (function)
  "Call FUNCTION in a scratch repository that is a Perforce workspace.
The files that its last commit changed are open in the default
changelist.  Review 77 of the fake Swarm has them as they are, in its
one version.  Its author is anna, and you are me."
  (syringe-test-with-repository
    (let ((syringe-p4--diffs (make-hash-table :test #'equal))
          (syringe-swarm--servers nil)
          (syringe--said nil)
          (syringe-test-open (list (list "notes.txt" "edit" "default")
                                   (list "src/gone.rs" "delete" "default")
                                   (list "src/main.rs" "edit" "default")))
          (syringe-test-shelves nil)
          (syringe-test-review
           (copy-tree '((id . 77) (author . "anna")
                        (description . "Rework\n\nWhy.\n")
                        (participants (anna) (me))
                        (stateLabel . "Needs Review") (versions))))
          (syringe-test-comments nil)
          (syringe-test-wrote nil)
          (syringe-test-refuse nil)
          (syringe-test-deaf nil))
      (cl-letf (((symbol-function 'redisplay) #'ignore)
                ((symbol-function 'syringe-p4--run) #'syringe-test-p4)
                ((symbol-function 'syringe-swarm--call) #'syringe-test-swarm)
                ((symbol-function 'syringe-swarm--later)
                 (lambda (directory path on-done)
                   (funcall on-done t
                            (syringe-test-swarm directory "GET" path)))))
        (syringe-test-new-version)
        (funcall function)))))

(defmacro syringe-test-with-swarm (&rest body)
  "Run BODY in a scratch repository that is a Perforce workspace.
See `syringe-test-call-with-swarm'."
  (declare (indent 0) (debug t))
  `(syringe-test-call-with-swarm (lambda () ,@body)))

(defun syringe-test-start-swarm ()
  "Start a review of review 77 of the fake Swarm and let the robot read it."
  (syringe-start syringe-test-root "77" 'p4)
  (syringe-test-answer "ready"))

(defun syringe-test-status ()
  "Return the lines about the pull request that stand above the diff."
  (with-current-buffer syringe--diff-buffer
    (let ((start (text-property-any (point-min) (point-max)
                                    'syringe-status t)))
      (buffer-substring-no-properties
       start (next-single-property-change start 'syringe-status nil
                                          (point-max))))))

(ert-deftest syringe-test-perforce-changelist ()
  "A review of a changelist shows its open files against what the workspace has."
  (syringe-test-with-swarm
    (syringe-test-write "src/new.rs" "fn new() {}\n")
    (push (list "src/new.rs" "add" "5") syringe-test-open)
    (should (equal (cadr (should-error (syringe-start syringe-test-root "6" 'p4)
                                       :type 'user-error))
                   "Nothing to review: no open file of this workspace \
belongs to review 6; unshelve the review first"))
    (syringe-start syringe-test-root "" 'p4)
    (should (equal (plist-get syringe--about :kind) '(changelist . "default")))
    (should-not (plist-get syringe--about :commit))
    ;; The diff is in the form of git.
    (let ((diff (syringe-test-diff)))
      (should (string-prefix-p "diff --git a/notes.txt b/notes.txt\n" diff))
      (dolist (line (list "+third note"
                          "deleted file mode 100644"
                          "--- a/src/gone.rs"
                          "+++ /dev/null"
                          "--- a/src/main.rs"
                          "+++ b/src/main.rs"
                          (concat "+" (syringe-test-line 10 "CHANGED ten"))
                          (concat "-" (syringe-test-line 40))))
        (ert-info (line)
          (should (string-search (concat "\n" line "\n") diff))))
      ;; A file of another changelist is not in it.
      (should-not (string-search "new.rs" diff)))
    ;; A workspace has no place for the review.
    (should (file-in-directory-p syringe--file syringe-p4-reviews))
    (let ((prompt (syringe-test-prompt)))
      (should (string-search "\"p4 opened -c default\" lists the files" prompt))
      (should (string-search "\n- Never change anything in Perforce or on \
Swarm.  "
                             prompt))
      (should-not (string-search "GitHub" prompt)))
    (syringe-test-answer "ready")
    ;; A changelist is in no review on Swarm.
    (should-not syringe--pull-number)
    (should-not syringe-test-wrote)
    (should (equal (cadr (should-error (syringe-add-comment)
                                       :type 'user-error))
                   "No review is loaded"))
    (should-error (syringe-choose-pull-request 77) :type 'user-error)
    ;; The dots are as in any review.
    (syringe-test-dot 5)
    (syringe-test-say "What is this?")
    (should (string-prefix-p "This is a new conversation, about src/main.rs:5."
                             (syringe-test-prompt)))
    (syringe-test-answer "A function.")
    ;; The diff follows the files.
    (syringe-test-write "notes.txt" "fourth note\n" t)
    (syringe--refresh-diff)
    (should (string-search "\n+fourth note\n" (syringe-test-diff)))
    ;; A changelist with a number, and a file that is new.
    (let ((file syringe--file))
      (syringe-start syringe-test-root "5" 'p4)
      (should-not (equal syringe--file file))
      (should (equal (plist-get syringe--about :kind) '(changelist . "5")))
      (should (string-search "\n--- /dev/null\n+++ b/src/new.rs\n\
@@ -0,0 +1 @@\n+fn new() {}\n"
                             (syringe-test-diff)))
      (should-not (string-search "notes.txt" (syringe-test-diff)))
      ;; The review of a changelist is opened again.
      (syringe-start syringe-test-root "" 'p4)
      (should (equal syringe--file file))
      (should (equal (length syringe--conversations) 1)))))

(ert-deftest syringe-test-swarm-review ()
  "A review of a review on Swarm shows its versions, comments and threads."
  (syringe-test-with-swarm
    (let* ((main "//depot/src/main.rs")
           ;; Swarm keeps the number of a line as it was sent.
           (ten (syringe-test-post
                 "piodul" "Why ten?"
                 `((file . ,main) (rightLine . "10") (version . 1))))
           (answer (syringe-test-post
                    "anna" "Because."
                    `((file . ,main) (rightLine . 10) (version . 1)
                      (comment . ,ten))))
           (general (syringe-test-post "bob" "A general comment."))
           ;; Swarm gives the comments a page at a time.
           (syringe-swarm--page-size 3))
      (syringe-test-post "bob" "Why remove it?"
                         `((file . ,main) (leftLine . 40) (version . 1))
                         "open")
      (syringe-test-post "bob" "This file."
                         '((file . "//depot/notes.txt") (version . 1)))
      ;; On Swarm an answer can have answers of its own.
      (syringe-test-post "piodul" "I see."
                         `((file . ,main) (rightLine . 10) (version . 1)
                           (comment . ,(number-to-string answer))))
      (syringe-test-post "anna" "Noted." `((comment . ,general)))
      (syringe-test-post "piodul" "Say more." '((attribute . "description")))
      (syringe-start syringe-test-root "77" 'p4)
      (should (equal (plist-get syringe--about :kind) '(review . 77)))
      ;; The robot is told of the workspace and of the review.
      (let ((prompt (syringe-test-prompt)))
        (dolist (words '("a review on Swarm that I unshelved into it"
                         "\"p4 describe -S -s 77\""
                         "The change is review 77 on Swarm, \
https://swarm.example.com/reviews/77."
                         "\"curl -s -u me: \
https://swarm.example.com/api/v9/reviews/77\""))
          (ert-info (words)
            (should (string-search words prompt)))))
      (syringe-test-answer "ready")
      ;; The description of the review stands where the messages of
      ;; the commits do.
      (should (string-prefix-p "Review 77\n\n    Rework\n\n    Why.\n\n\
Review 77: Rework  (8 unseen, 0 pending)\n\
You have version 1 of 1.  The diff shows the whole change.\n\
diff --git a/notes.txt b/notes.txt\n"
                               (syringe-test-diff)))
      (should (equal (plist-get syringe--pull-request :state) '\needs\ review))
      (should (equal (plist-get syringe--pull-request :commits)
                     '(("1" . "by anna"))))
      ;; The threads sit under their lines; a thread about a whole file
      ;; under its first line.
      (syringe-test-in-code "notes.txt" 1)
      (should (equal (syringe-test-threads (current-buffer)) '((1 "5"))))
      (syringe-test-in-code "src/main.rs" 10)
      (should (equal (syringe-test-threads (current-buffer)) '((10 "1"))))
      (should (equal (mapcar #'cdr (syringe-test-threads
                                    (get-buffer syringe--diff-buffer)))
                     '(("5") ("1") ("4"))))
      ;; The answers of a thread are in one row, the oldest first.
      (syringe-open-thread)
      (should (equal (syringe-test-text)
                     "piodul  1 day ago  new thread\n  Why ten?\n\
anna  1 day ago  new reply\n  Because.\n\
piodul  1 day ago  new reply\n  I see.\n> \n"))
      ;; Swarm has tasks where GitHub has resolved threads.
      (should-error (syringe-resolve-thread) :type 'user-error)
      (syringe-open-thread)
      (syringe-pull-request)
      (let ((view (syringe-test-text)))
        (dolist (words '("Review 77: Rework\nneeds review  by anna  "
                         "\nbob  1 day ago  new comment\n  A general comment.\n"
                         "\nanna  1 day ago  answers bob  new comment\n  \
Noted.\n"
                         "\npiodul  1 day ago  on the description  \
new comment\n  Say more.\n"
                         "\nversion 1 by anna\n"
                         "\nsrc/main.rs:40 (removed)\n"
                         "\nbob  1 day ago  task: open  new thread\n  \
Why remove it?\n"))
          (ert-info (words)
            (should (string-search words view))))))))

(ert-deftest syringe-test-swarm-comment ()
  "A comment on a review on Swarm is kept here until it is submitted."
  (syringe-test-with-swarm
    (let* ((main "//depot/src/main.rs")
           (pending (lambda ()
                      (mapcar (lambda (comment)
                                (list (plist-get comment :body)
                                      (plist-get comment :path)
                                      (plist-get comment :side)
                                      (plist-get comment :line)
                                      (plist-get comment :thread)))
                              (syringe-swarm--pending syringe-test-root 77))))
           (thread (lambda (text)
                     (seq-find (lambda (thread)
                                 (equal text
                                        (syringe-comment-body
                                         (car (syringe-thread-comments
                                               thread)))))
                               (syringe--threads)))))
      (syringe-test-post "piodul" "Why ten?"
                         `((file . ,main) (rightLine . 10) (version . 1)))
      (syringe-test-start-swarm)
      ;; A comment on a line of the code.
      (syringe-test-in-code "src/main.rs" 12)
      (syringe-add-comment)
      (insert "Why?")
      (syringe-github-save)
      (should (eq (selected-frame) (syringe--main-frame)))
      ;; A comment on a removed line of the diff.
      (syringe-test-in-diff (concat "-" (syringe-test-line 40)))
      (syringe-add-comment)
      (insert "Gone?")
      (syringe-github-save)
      ;; An answer in a thread of Swarm, and one to a comment of yours.
      (syringe-test-in-code "src/main.rs" 10)
      (syringe-open-thread)
      (syringe--go-to-input syringe--thread)
      (insert "Mine.")
      (syringe-github-save)
      (syringe-open-thread)
      (syringe-test-in-code "src/main.rs" 12)
      (syringe-open-thread)
      (syringe--go-to-input syringe--thread)
      (insert "And more.")
      (syringe-github-save)
      ;; Nothing of this has reached Swarm: it is kept in a file.
      (should-not syringe-test-wrote)
      (let ((mine (syringe-thread-id (funcall thread "Why?"))))
        (should (string-prefix-p "pending " mine))
        (should (equal (funcall pending)
                       `(("Why?" "src/main.rs" right 12 nil)
                         ("Gone?" "src/main.rs" left 40 nil)
                         ("Mine." nil nil nil "1")
                         ("And more." nil nil nil ,mine)))))
      (should (equal (length (syringe--pending-comments)) 4))
      (should (string-search "(0 unseen, 4 pending)" (syringe-test-status)))
      ;; A pending comment says that only this computer has it.
      (should (equal (syringe-test-text)
                     "me  0 minutes ago  pending (local)\n  Why?\n\
me  0 minutes ago  pending (local)\n  And more.\n> \n"))
      ;; It can be edited, made a task and deleted.
      (goto-char (point-min))
      (search-forward "And more.")
      (syringe-edit-comment)
      (insert "  Really.")
      (syringe-github-save)
      (goto-char (point-min))
      (syringe-toggle-task)
      (should (equal (syringe-test-text)
                     "me  0 minutes ago  pending (local)  task: open\n  Why?\n\
me  0 minutes ago  pending (local)\n  And more.  Really.\n> \n"))
      ;; Nobody can have addressed a task that nobody has seen.
      (should-error (syringe-advance-task) :type 'user-error)
      (syringe-open-thread)
      (syringe-test-in-diff (concat "-" (syringe-test-line 40)))
      (syringe-open-thread)
      (goto-char (point-min))
      (syringe-delete-comment)
      (should (equal (mapcar #'car (funcall pending))
                     '("Why?" "Mine." "And more.  Really.")))
      (should-not syringe-test-wrote)
      ;; Swarm refuses the second comment: the first is there, and the
      ;; others are still pending.
      (setq syringe-test-refuse "Mine.")
      (syringe-test-choose "vote up" #'syringe-submit-review)
      (should (equal (cadr (should-error
                            (call-interactively (key-binding (kbd "C-c C-c")))))
                     "Swarm refused: Bad Request"))
      (should (equal (car syringe-test-asked)
                     "Submit 3 comments as \"vote up\"? "))
      (should (equal (mapcar #'car (funcall pending))
                     '("Mine." "And more.  Really.")))
      (should (equal (length (syringe--pending-comments)) 2))
      ;; The answer to the comment that went out knows its thread.
      (should (equal (nth 4 (cadr (funcall pending))) "2"))
      (should (equal (mapcar #'syringe-comment-body
                             (syringe-thread-comments (funcall thread "Why?")))
                     '("Why?" "And more.  Really.")))
      ;; The next submit sends the rest, the vote, and the summary as a
      ;; comment on the review.
      (setq syringe-test-refuse nil
            syringe-test-wrote nil)
      (syringe-test-choose "vote up" #'syringe-submit-review)
      (insert "All in all.")
      (call-interactively (key-binding (kbd "C-c C-c")))
      (should (equal
               (reverse syringe-test-wrote)
               `(("POST" "/api/v9/comments/"
                  ((topic . "reviews/77") (body . "Mine.")
                   ;; An answer goes where its thread is.
                   (context (file . ,main) (version . 1) (rightLine . 10)
                            (comment . 1))))
                 ("POST" "/api/v9/comments/"
                  ((topic . "reviews/77") (body . "And more.  Really.")
                   (context (file . ,main) (version . 1) (rightLine . 12)
                            (comment . 2))))
                 ("POST" "/reviews/77/vote/up" ("user=me" "version=1"))
                 ("POST" "/api/v9/comments/"
                  ((topic . "reviews/77") (body . "All in all."))))))
      (should-not (funcall pending))
      (should-not (syringe--pending-comments))
      ;; The first comment went out as a task, on its line.
      (let-alist (nth 1 syringe-test-comments)
        (should (equal (list .body .taskState .context.file
                             .context.rightLine .context.version)
                       (list "Why?" "open" main 12 1))))
      (should (equal (syringe-test-status)
                     "Review 77: Rework  (0 unseen, 0 pending)\n\
You have version 1 of 1.  The diff shows the whole change.  You voted up.\n"))
      ;; That version is the one to take the next diff against.
      (should (equal (plist-get syringe--seen :reviewed) 1))
      ;; Swarm drops the vote of the author of a review without a word.
      (setq syringe-test-deaf t
            inhibit-message nil)
      (syringe-test-choose "vote down" #'syringe-submit-review)
      (ert-with-message-capture messages
        (call-interactively (key-binding (kbd "C-c C-c")))
        (should (string-search "Swarm did not take your vote: vote on its \
page"
                               messages)))
      (should (string-search "You voted up." (syringe-test-status))))))

(ert-deftest syringe-test-swarm-place ()
  "A comment goes on a line that the newest version of a review has."
  (syringe-test-with-swarm
    (syringe-test-start-swarm)
    ;; A file that is not in the review.
    (syringe-test-in-code ".gitignore" 1)
    (should (equal (cadr (should-error (syringe-add-comment)
                                       :type 'user-error))
                   "Swarm takes a comment only in a file of the review, and \
.gitignore is none"))
    (syringe-test-in-code "src/main.rs" 20)
    (syringe-add-comment)
    (insert "Twenty?")
    (syringe-github-save)
    (syringe-test-in-code "src/main.rs" 30)
    (syringe-add-comment)
    (insert "Thirty?")
    (syringe-github-save)
    (let* ((file (lambda (text)
                   (syringe-test-write "src/main.rs" text)
                   (with-current-buffer (syringe-test-main)
                     (revert-buffer t t))
                   (syringe--github-refresh)))
           (lines (lambda (&rest numbers)
                    (concat (mapconcat #'syringe-test-line numbers "\n")
                            "\n")))
           (original (syringe--read-text (syringe-test-path "src/main.rs")))
           ;; Version 2 is without line 20.
           (newer (apply lines (append (number-sequence 1 19)
                                       (number-sequence 21 60)))))
      ;; A file with changes of your own is not as Swarm has it.
      (funcall file (concat "// mine\n" original))
      (should (equal (syringe-test-status)
                     "Review 77: Rework  (0 unseen, 2 pending)\n\
Your files are not as any version has them; the nearest is version 1 of 1.  \
The diff shows the whole change.\n"))
      (syringe-test-in-code "src/main.rs" 5)
      (should (equal (cadr (should-error (syringe-add-comment)
                                         :type 'user-error))
                     "src/main.rs is not as version 1 of the review has it, \
and a comment goes on that version: unshelve it, or take your own changes out \
of the file"))
      ;; The other files still take comments.
      (syringe-test-in-code "notes.txt" 3)
      (syringe-add-comment)
      (syringe-open-thread)
      (funcall file original)
      ;; A new version comes, and the workspace does not have it yet.
      (syringe-test-new-version (cons "src/main.rs" newer))
      (syringe--github-refresh)
      (should (string-search "You have version 1 of 2: unshelve the newest.  "
                             (syringe-test-status)))
      ;; Nothing is submitted on an older version; that is said
      ;; before a summary is typed.
      (should (equal (cadr (should-error (syringe-submit-review)
                                         :type 'user-error))
                     "The review is at version 2, and your files are not: \
unshelve that version, take the diff again, and then submit"))
      (should-not (syringe--popup-open-p))
      (should-not syringe-test-wrote)
      ;; Now it has.
      (funcall file newer)
      (should (string-search "You have version 2 of 2.  The diff shows"
                             (syringe-test-status)))
      ;; The comment whose line is gone stays pending; the other one
      ;; goes where its line is now.
      (setq inhibit-message nil)
      (syringe-test-choose "no vote" #'syringe-submit-review)
      (ert-with-message-capture messages
        (call-interactively (key-binding (kbd "C-c C-c")))
        (should (string-search "1 of your comments stayed pending: the \
newest version does not have their lines"
                               messages)))
      (should (equal syringe-test-wrote
                     '(("POST" "/api/v9/comments/"
                        ((topic . "reviews/77") (body . "Thirty?")
                         (context (file . "//depot/src/main.rs") (version . 2)
                                  (rightLine . 29)))))))
      (should (equal (mapcar (lambda (comment) (plist-get comment :body))
                             (syringe-swarm--pending syringe-test-root 77))
                     '("Twenty?"))))))

(ert-deftest syringe-test-swarm-tasks ()
  "A comment on Swarm is made a task and taken through the states of one."
  (syringe-test-with-swarm
    (let* ((main "//depot/src/main.rs")
           (ten (syringe-test-post
                 "piodul" "Why ten?"
                 `((file . ,main) (rightLine . 10) (version . 1))))
           (state (lambda ()
                    (alist-get 'taskState (car syringe-test-comments))))
           (thread (lambda () (car (syringe--threads)))))
      (syringe-test-post "anna" "Because."
                         `((file . ,main) (rightLine . 10) (version . 1)
                           (comment . ,ten)))
      (syringe-test-start-swarm)
      (syringe-mark-all-seen)
      ;; From the line above the thread, the task is the first comment.
      (syringe-test-in-code "src/main.rs" 10)
      (should-error (syringe-reopen-task) :type 'user-error)
      (syringe-advance-task)
      (should (equal (car syringe-test-wrote)
                     '("PATCH" "/api/v9/comments/1" ("taskState=open"))))
      (should (equal (funcall state) "open"))
      (syringe-advance-task)
      (should (equal (funcall state) "addressed"))
      (should-not (syringe-thread-resolved (funcall thread)))
      (should (equal (syringe--thread-state (funcall thread))
                     "task: addressed"))
      ;; A verified task is what a resolved thread is on GitHub.
      (syringe-advance-task)
      (should (equal (funcall state) "verified"))
      (should (syringe-thread-resolved (funcall thread)))
      (should (syringe--folded-p (funcall thread)))
      (should-error (syringe-advance-task) :type 'user-error)
      (syringe-reopen-task)
      (should (equal (funcall state) "open"))
      (syringe-toggle-task)
      (should (equal (funcall state) "comment"))
      ;; What you do yourself is no news.
      (should-not (syringe--unseen))
      ;; In the thread, the task is the comment at point.
      (syringe-open-thread)
      (goto-char (point-min))
      (search-forward "Because.")
      (syringe-toggle-task)
      (should (equal (car syringe-test-wrote)
                     '("PATCH" "/api/v9/comments/2" ("taskState=open"))))
      (should (string-search "anna  1 day ago  task: open\n  Because.\n"
                             (syringe-test-text)))
      (syringe-open-thread)
      (should-not (syringe--unseen))
      ;; What others do with the task of a thread is.
      (setf (alist-get 'taskState (car syringe-test-comments)) "addressed")
      (syringe--github-refresh)
      (should (equal (mapcar (lambda (change)
                               (cons (plist-get change :kind)
                                     (syringe--change-label change)))
                             syringe--changes)
                     '((task . "task: addressed"))))
      (syringe-open-thread)
      (should (string-search "task: addressed" (syringe-test-text))))))

(ert-deftest syringe-test-github-is-not-swarm ()
  "A pull request has no tasks and no versions."
  (syringe-test-with-pull-request
    (syringe-test-start)
    (syringe-test-in-code "src/main.rs" 10)
    (should (string-prefix-p "Only Swarm has tasks"
                             (cadr (should-error (syringe-advance-task)
                                                 :type 'user-error))))
    (should (string-prefix-p "Only a review on Swarm has versions"
                             (cadr (should-error (syringe-diff-against)
                                                 :type 'user-error))))
    (should (equal (mapcar #'car syringe-test-wrote) '(find)))))

(ert-deftest syringe-test-swarm-versions ()
  "A new version of a review is news, and the diff can be taken against an old one."
  (syringe-test-with-swarm
    (let* ((main "//depot/src/main.rs")
           (newer (concat (string-join
                           (mapcar #'syringe-test-line
                                   (append (number-sequence 1 9)
                                           (number-sequence 11 39)
                                           (number-sequence 41 60)))
                           "\n")
                          "\n// the end\n")))
      (syringe-test-post "piodul" "Why ten?"
                         `((file . ,main) (rightLine . 10) (version . 1)))
      (syringe-test-start-swarm)
      (syringe-test-choose "vote up" #'syringe-submit-review)
      (call-interactively (key-binding (kbd "C-c C-c")))
      (syringe-mark-all-seen)
      ;; Version 2 is without line 10 and has a line more at the end.
      (syringe-test-new-version (cons "src/main.rs" newer))
      (setf (alist-get 'isStale
                       (alist-get 'vote
                                  (alist-get 'me
                                             (alist-get 'participants
                                                        syringe-test-review))))
            t)
      (syringe-test-post "anna" "See the end."
                         `((file . ,main) (rightLine . 59) (version . 2)))
      (syringe--github-refresh)
      (should (equal (mapcar (lambda (change)
                               (cons (plist-get change :kind)
                                     (syringe--change-label change)))
                             syringe--changes)
                     '((commits . "new version")
                       (stale . "your vote is stale: a newer version came")
                       (thread . "new thread"))))
      (should (equal (syringe-test-status)
                     "Review 77: Rework  (3 unseen, 0 pending)\n\
You have version 1 of 2: unshelve the newest.  The diff shows the whole \
change.  You voted up, on an older version.\n"))
      ;; The thread on line 10 is not outdated: the files have the line.
      (should-not (seq-some #'syringe-thread-outdated (syringe--threads)))
      ;; A thread of a version that the files are not of says so.
      (syringe-pull-request)
      (should (string-search "on version 2, which you do not have yet"
                             (syringe-test-text)))
      (should (string-search "\nversion 2 by anna\n" (syringe-test-text)))
      (quit-window)
      ;; The robot hears of the version with the next message.
      (syringe-test-dot 5)
      (syringe-test-say "What is this?")
      (should (string-prefix-p "The review on Swarm has a new version.  Once \
I have unshelved it, the files are as that version has them.\n\
This is a new conversation, about src/main.rs:5."
                               (syringe-test-prompt)))
      (syringe-test-answer "A function.")
      (syringe-test-say "And this?")
      (should (equal (syringe-test-prompt) "And this?"))
      (syringe-test-answer "The same.")
      (syringe-open-conversation)
      ;; The workspace gets version 2.
      (syringe-test-write "src/main.rs" newer)
      (with-current-buffer (syringe-test-main)
        (revert-buffer t t))
      (syringe--github-refresh)
      (should (string-search "You have version 2 of 2.  The diff shows the \
whole change.  You voted up, on an older version.\n"
                             (syringe-test-status)))
      (should (equal (mapcar (lambda (thread)
                               (cons (syringe-comment-body
                                      (car (syringe-thread-comments thread)))
                                     (syringe--thread-state thread)))
                             (syringe--threads))
                     '(("Why ten?" . "outdated") ("See the end."))))
      ;; The diff against the version that you reviewed.
      (should (equal (syringe-test-choose 0 #'syringe-diff-against)
                     '("version 1, which you reviewed last"
                       "the base: the whole change"
                       "version 2")))
      (should (equal (plist-get syringe--about :against) '(1 . 78)))
      (let ((diff (syringe-test-diff)))
        (should (string-search "The diff shows what changed since version 1."
                               (syringe-test-status)))
        (should (string-search (concat "\n-" (syringe-test-line 10
                                                                "CHANGED ten")
                                       "\n")
                               diff))
        (should (string-search "\n+// the end\n" diff))
        ;; What version 1 had already is no change.
        (should-not (string-search (syringe-test-line 40) diff))
        (should-not (string-search "notes.txt" diff)))
      ;; The outdated thread sits under the line that version 2 removed.
      (should (equal (syringe-test-threads (get-buffer syringe--diff-buffer))
                     (list (list (with-current-buffer syringe--diff-buffer
                                   (goto-char (point-min))
                                   (search-forward "\n-fn function_10")
                                   (line-number-at-pos))
                                 "1")
                           (list (with-current-buffer syringe--diff-buffer
                                   (goto-char (point-min))
                                   (search-forward "\n+// the end")
                                   (line-number-at-pos))
                                 "2"))))
      ;; A line that only version 1 has takes no comment.
      (syringe-test-in-diff "-fn function_10")
      (should (equal (cadr (should-error (syringe-add-comment)
                                         :type 'user-error))
                     "Only version 1 of the review has this line, and a \
comment goes on the newest version"))
      ;; The robot hears how you look at the change now.
      (syringe-test-in-code "src/main.rs" 5)
      (syringe-open-conversation)
      (syringe-test-say "And now?")
      (should (string-match-p "\\`From now on I look at the change in \
another way\\.  .*I look only at what has changed since version 1 of the \
review, which the shelved changelist 78 keeps: \"p4 diff -du FILE@=78\" \
prints that for a file\\.\n\nMy message:\nAnd now\\?\\'"
                              (syringe-test-prompt)))
      (syringe-test-answer "Fine.")
      (syringe-open-conversation)
      ;; The review is saved with what its diff is taken against.
      (should (equal (plist-get (plist-get (syringe-test-saved) :about)
                                :against)
                     '(1 . 78)))
      (syringe-test-choose "the base" #'syringe-diff-against)
      (should-not (plist-get syringe--about :against))
      (should (string-search (concat "\n-" (syringe-test-line 40) "\n")
                             (syringe-test-diff))))))

(ert-deftest syringe-test-locate ()
  "A directory in a git repository and in a Perforce workspace is asked about."
  (syringe-test-with-repository
    (should (equal (syringe--locate syringe-test-root)
                   (cons 'git syringe-test-root)))
    (cl-letf (((symbol-function 'syringe-p4-root)
               (lambda (_directory) syringe-test-root)))
      (let (place)
        (should (equal (syringe-test-choose
                        "Perforce"
                        (lambda ()
                          (setq place (syringe--locate syringe-test-root))))
                       (list (format "the git repository at %s"
                                     syringe-test-root)
                             (format "the Perforce workspace at %s"
                                     syringe-test-root))))
        (should (equal place (cons 'p4 syringe-test-root)))))
    (should-error (syringe--locate "/") :type 'user-error)))

(ert-deftest syringe-test-engine-perforce ()
  "In a review of a Perforce workspace the robot may run p4 and curl."
  (skip-unless (executable-find "sh"))
  (let ((script "echo '{\"type\":\"assistant.message\",\"data\":\
{\"content\":\"ready\"}}'\n")
        (allowed (lambda (arguments)
                   (seq-filter (lambda (argument)
                                 (string-match-p "p4\\|curl" argument))
                               arguments))))
    (should-not (funcall allowed (car (syringe-test-run-engine script))))
    (let ((syringe--about '(:kind (review . 77))))
      (should (equal (funcall allowed (car (syringe-test-run-engine script)))
                     '("--allow-tool=shell(p4:*)"
                       "--allow-tool=shell(curl)"))))))

(provide 'syringe-test)
;;; syringe-test.el ends here
