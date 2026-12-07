# syringe

Syringe is an Emacs tool for reading a code change yourself.  It shows
the diff next to the live code, lets you ask a robot about any line,
and shows the pull request on GitHub under the lines that it is about.
The robot answers questions.  It does not judge the change, and the
only file it may write is `syringe-notes.md` in the root of the
repository, where it notes what you ask it to write down.

## What you need

- Emacs 31.1 or newer.  A terminal is enough.
- The GitHub Copilot CLI (`copilot`), signed in.  It is the robot.
- For pull requests: the GitHub CLI (`gh`), signed in with `gh auth login`.

## Install

    (package-vc-install "https://github.com/capturcus/syringe")

From a clone, load `syringe.el`.  It finds the other files next to it.

Syringe binds no keys.  [Suggested keys](#keys) are at the end.

## A review

`M-x syringe-start` asks for a revision and shows what has changed
since it.

| You type      | You review                              |
|---------------|-----------------------------------------|
| `HEAD~1`      | the last commit                         |
| a branch name | everything since that branch            |
| nothing       | the changes that are not staged         |

- There are two windows: the diff, and the live code.  RET in the diff
  goes to that line in the code.
- The diff follows the code.  It is taken again when you save a file,
  and on `g` in the diff.
- A review is saved as you go, in `.git/syringe`.  It belongs to the
  commit that was checked out.  Starting again on that commit opens it.
  `M-x syringe-restore` opens an older one.

## Dots and the robot

A dot in the left margin marks a line that has a conversation with the
robot.  When the cursor comes to such a line, the conversation opens in
a popup beside the window, and when the cursor leaves the line it
closes.  The cursor stays in the code: it goes into the popup only when
you send it there, and after you have made a new dot.

| Command                     | What it does                                        |
|-----------------------------|-----------------------------------------------------|
| `syringe-toggle-dot`        | put a dot on the line and open its conversation, or remove the dot |
| `syringe-open-conversation` | take the cursor into the open conversation, or back out |
| `syringe-pin-conversation`  | keep the open conversation on the screen wherever the cursor goes, or let it go |
| `syringe-next-dot`, `syringe-previous-dot` | go to the next or previous dot      |
| `syringe-list-dots`         | choose a dot from a list                            |
| `syringe-chat-abort`        | in a conversation, stop the robot                   |

A pinned conversation stays open while you go elsewhere, for example
to write a reply with it beside you.  Its border is gold.  While one is
pinned, `syringe-open-conversation` goes to it from anywhere, other
dots do not open, and no new dot can be made.

In a conversation, RET sends what you typed.  A reference such as
`src/main.c:42` in an answer is a link: RET on it goes to that line
and pins the conversation, so that it stays beside the code.
`syringe-pin-conversation` lets it go again.

The colour of a dot is the state of its conversation: blue for nothing
new, orange while the robot thinks, green for an answer that you have
not read, red for a failure, gray when the line is gone.

## Pull requests

When the commit of a review belongs to a pull request, syringe finds
the pull request through `gh` and shows it:

- One gold line above the diff has its title and says how many changes
  you have not seen and how many of your comments are pending.  RET on
  it, or on the commit messages above it, opens the view of the whole
  pull request.  In the view, a line of `=` signs stands before every
  comment and every thread.
- Every review thread sits under its line, in the diff and in the live
  code, in a small window with a border.  The keys that move the
  cursor up and down a line take it through a thread that is not
  folded, line by line, as if the thread were lines of the file.
  `syringe-open-thread` goes straight in, to the first news, and comes
  back.
- When the window of the code shows line numbers, the lines of a
  thread have numbers too.  They start at 1 under each line of the
  code, and with several threads under one line they go on from one
  thread to the next.  `syringe-goto-relative-line` takes a relative
  line number as the window shows it, and with a dot a line of a
  thread: `3.2` is the second line of the thread under the line that
  is three lines down, `.2` the second line of the thread under this
  line.  In a thread a plain number goes back to the code, counted
  from the line that the thread is under.
- A resolved thread that you have seen is folded into one line, on a
  grey background.
- A comment is shown as it was written, but without its HTML: an image
  becomes its label, and the Markdown stays.
- The name of a file in a comment is a link, with a line
  (`src/main.c:42`) or without one.  RET on it goes there.
  `syringe-next-link` and `syringe-previous-link` move between the
  links, as in a conversation.

### A workflow

1. Get the pull request: `gh pr checkout 123`.  Then check out its
   first commit.
2. `M-x syringe-start`, and type `HEAD~1`.
3. `syringe-unseen-changes` shows what is new to you.  The first time,
   that is every comment.  A change counts as seen once the cursor has
   been on it; `syringe-mark-all-seen` sees them all.
4. Read the diff.  To comment on a line: `syringe-add-comment`, type,
   `C-c C-c`.  The comment is pending: only you see it.  GitHub takes
   a comment only on a line that the changes of the pull request show,
   so a changed line or one of the three lines on each side of a
   change.  On any other line of a changed file syringe asks, before
   you type, whether to go on with a comment on the whole file; that
   one is pending too, and sits under the first line of the file once
   it is saved.
5. To answer a thread: `syringe-open-thread`, type on the input line at
   its end, `C-c C-c`.  `syringe-toggle-dot` on a comment asks the robot
   about that comment, and `syringe-pin-conversation` keeps the answer
   beside you while you write the reply.
6. Check out the next commit and start again with `HEAD~1`.  Your
   pending comments and the dots on comments stay with the pull
   request.
7. At the end, `syringe-pending-comments` shows all your pending
   comments.  `syringe-submit-review` asks for the verdict and opens
   a popup for a summary.  `C-c C-c` there asks once more and sends
   them; `C-c C-k` gives the review up.  Until then the popup stays
   on the screen, and `syringe-open-conversation` goes in and out of
   it.
8. When you come back later, `g` in the diff loads the pull request
   again, and `syringe-unseen-changes` shows what happened meanwhile.

### Good to know

- Pending comments are kept on GitHub, in your pending review.  You see
  the same ones on GitHub's page, and can write them there too.
- A comment goes on its line as the newest commit of the pull request
  has it, so fetch before you comment.  If a later commit changed the
  line, the comment goes where the line has gone, and its text starts
  by saying that it is outdated.
- Only committed lines take a comment, and the file must be saved.
  Syringe says so when you start the comment, before you type.  A
  review of unstaged changes takes dots, not comments.
- Resolving a thread takes effect at once.  Everything else waits for
  `syringe-submit-review`.
- The robot may read the pull request with `gh`.  It is told never to
  write to GitHub; its permissions do not enforce that.
- Syringe remembers the pull request for the repository.
  `syringe-choose-pull-request` picks another one, or none.

### Commands

| Command                       | Key below | What it does                                  |
|-------------------------------|-----------|-----------------------------------------------|
| `syringe-open-thread`         | `C-M-o`   | go into the thread under this line, or come back |
| `syringe-goto-relative-line`  | `M-q`     | go to the line a relative line number away, or with a dot (`3.2`) to a line of a thread |
| `syringe-next-thread`         | `C-M-k`   | go to the next thread that is not resolved; in the view, to the next comment or thread |
| `syringe-previous-thread`     | `C-M-j`   | go to the previous one                        |
| `syringe-list-threads`        | `C-M-l`   | choose a thread from a list                   |
| `syringe-add-comment`         | `C-c g c` | start a comment on this line                  |
| `syringe-fold-thread`         | `C-c g f` | fold a thread into one line, or unfold it     |
| `syringe-resolve-thread`      | `C-c g r` | resolve a thread, or reopen it                |
| `syringe-edit-comment`        | `C-c g e` | change a pending comment of yours             |
| `syringe-delete-comment`      | `C-c g d` | delete a pending comment of yours             |
| `syringe-browse-thread`       | `C-c g b` | open the comment or thread in the browser     |
| `syringe-pull-request`        | `C-c g v` | the view of the whole pull request            |
| `syringe-pending-comments`    | `C-c g p` | the view with your pending comments           |
| `syringe-unseen-changes`      | `C-c g u` | the view with what you have not seen          |
| `syringe-mark-all-seen`       | `C-c g a` | note every change as seen                     |
| `syringe-submit-review`       | `C-c g s` | submit your pending comments as one review    |
| `syringe-next-link`           | `M-n`     | in a thread or the view, go to the next link  |
| `syringe-previous-link`       | `M-p`     | go to the previous link                       |
| `syringe-choose-pull-request` |           | show another pull request, or none            |

These keys are fixed, in a thread and in the view:

| Key       | What it does                                                    |
|-----------|-----------------------------------------------------------------|
| `C-c C-c` | save what you typed as a pending comment                        |
| RET       | in what you type, a new line; on a link, go where it leads; elsewhere, go to the line of the thread in the code |
| `q`       | leave the view or the thread                                    |
| `g`       | load the pull request again                                     |

And these in the popup for the summary of a review:

| Key       | What it does                                                    |
|-----------|-----------------------------------------------------------------|
| `C-c C-c` | go on: one more question, then the review is sent               |
| `C-c C-k` | give the review up; your comments stay pending                  |

## Colours

Every colour is a face in `syringe-colors.el`.  Change it there and
load the file again with `M-x load-file`: the change shows at once.

## Keys

The first block is the keys for dots.  The keys for threads are the
same keys with Control added, and the rest is behind `C-c g`.  In a
thread and in the view a dot can sit on a comment, so the keys for dots
stay what they are there, and the links get `M-n` and `M-p`.

```elisp
(with-eval-after-load 'syringe
  (global-set-key (kbd "C-j") #'syringe-toggle-dot)
  (global-set-key (kbd "C-o") #'syringe-open-conversation)
  (global-set-key (kbd "M-o") #'syringe-pin-conversation)
  (global-set-key (kbd "M-k") #'syringe-next-dot)
  (global-set-key (kbd "M-j") #'syringe-previous-dot)
  (global-set-key (kbd "M-l") #'syringe-list-dots)
  (keymap-set syringe-diff-mode-map "M-k" #'syringe-next-dot)
  (keymap-set syringe-diff-mode-map "M-j" #'syringe-previous-dot)
  (keymap-set syringe-chat-mode-map "M-k" #'syringe-next-link)
  (keymap-set syringe-chat-mode-map "M-j" #'syringe-previous-link)

  (global-set-key (kbd "C-M-o") #'syringe-open-thread)
  (global-set-key (kbd "M-q") #'syringe-goto-relative-line)
  (global-set-key (kbd "C-M-k") #'syringe-next-thread)
  (global-set-key (kbd "C-M-j") #'syringe-previous-thread)
  (global-set-key (kbd "C-M-l") #'syringe-list-threads)
  (global-set-key (kbd "C-c g c") #'syringe-add-comment)
  (global-set-key (kbd "C-c g f") #'syringe-fold-thread)
  (global-set-key (kbd "C-c g r") #'syringe-resolve-thread)
  (global-set-key (kbd "C-c g e") #'syringe-edit-comment)
  (global-set-key (kbd "C-c g d") #'syringe-delete-comment)
  (global-set-key (kbd "C-c g b") #'syringe-browse-thread)
  (global-set-key (kbd "C-c g v") #'syringe-pull-request)
  (global-set-key (kbd "C-c g p") #'syringe-pending-comments)
  (global-set-key (kbd "C-c g u") #'syringe-unseen-changes)
  (global-set-key (kbd "C-c g a") #'syringe-mark-all-seen)
  (global-set-key (kbd "C-c g s") #'syringe-submit-review)
  (keymap-set syringe-github-mode-map "M-n" #'syringe-next-link)
  (keymap-set syringe-github-mode-map "M-p" #'syringe-previous-link))
```

## More

- `CONTRIBUTING.md` says how the code is laid out and checked.
