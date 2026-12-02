# GitHub integration: UX decisions

This file records how the GitHub integration of syringe behaves for the
person who uses it.  It is the reference for building the feature.  It
holds decisions about the user experience only, not about the code.

## Goal

I work with GitHub reviews all day.  I want to see the comments of a
pull request in Emacs, and, more importantly, to put dots on them and
ask the robot about them, the same way I ask about code.  I talk about
three kinds of comments: other people's comments, my submitted comments
and my pending comments.  I collect pending comments, talk about them
with the robot, and then post them.

Nothing fancy is needed.

## How I review

- I review a pull request commit by commit.
- I review one pull request at a time.  Syringe works with that one
  pull request, not with every branch that happens to have one.

## Decided

### Finding the pull request

- Syringe finds the pull request by itself, through the `gh` program,
  in the background.  It says nothing when there is none.
- It finds the pull request from the commit that is checked out,
  because in a commit-by-commit review no branch may be checked out.
- It remembers the pull request for the repository.
- If the commit belongs to several pull requests, syringe asks once.
- One command picks another pull request or turns GitHub off.
- Syringe never checks anything out.

### Showing comments

- A review thread is shown inline, under the line that it is about, as
  on GitHub's page and in agent-notes.  It is not shown in the popup of
  the robot conversations.
- How a thread gets its place: syringe draws blank lines under the code
  line and puts a small window of its own, with a border, exactly over
  them.  The thread is shown in that window.  On the screen it looks
  like this:

      code line 3
      +------------------------------+
      | piodul  2 days ago           |
      |   this lock is taken twice   |
      +------------------------------+
      code line 4

- The blank lines are only drawn.  They are not part of the file, so
  the file, its line numbers and saving stay as they are.
- The cursor is either in the code or inside a thread.  When it moves
  through the code, it skips the threads.  One command goes into the
  thread under the cursor's line, and comes back.
- Inside a thread the cursor behaves as in any buffer.
- When several threads are under the same line, each has its own
  window.  The windows stand one under the other, in the order in which
  the threads were started.  The command that goes into a thread goes
  into the first one.  From inside it, the keys for the next and the
  previous thread move to the other ones.
- The diff and the live code show threads in this same way and behave
  exactly the same.
- Two costs of this are accepted.  A thread cannot be half scrolled out
  at the top edge of a window: it stays whole and then leaves in one
  jump.  And a search in the code does not look inside threads; a search
  inside a thread works.
- A thread can be expanded and collapsed.  A folded thread takes one
  line instead of its whole window.
- A resolved thread is folded once I have seen it.  All other threads
  are unfolded.
- A folded thread unfolds by itself when it has unseen news, such as a
  new reply or a thread that someone reopened.
- The same holds on the first load of a pull request, when everything
  is unseen: every thread is unfolded then, resolved threads included.
- A resolved thread that I have seen folds at the next refresh, not
  under the cursor.
- Syringe remembers what I folded and unfolded by hand, for the whole
  pull request.
- A folded thread is one line: author, state, number of comments, first
  words.  It shows a dot when a comment inside has a dot.
- A folded thread has a grey background from one edge of the window to
  the other, to tell it from the code.  The window of an open thread
  has no background of its own.
- In an unfolded thread each comment has a header line with the author,
  the age and the state, and its text below.
- The text of a comment is shown as it was written, but without its
  HTML: the tags go, an image becomes its label, and the Markdown stays
  as written.  The same holds for the description of the pull request
  and for review summaries.  Decided on 2026-12-02: the summary that a
  review bot writes is mostly HTML and could not be read as written.
  GitHub's own plain text was the other choice; it loses the severity
  labels, the links, the backquotes around code and the rows of a table.
- The name of a file in a comment is a link, with a line
  (`src/main.c:42`) or without one.  I move between the links with the
  same commands as in a robot conversation, and RET on a link goes to
  the file or the line in the code.
- An unseen comment is highlighted inside its thread window too, not
  only in the unseen changes view.
- A thread on a removed line sits under that line in the diff.  The
  live code does not have the line, so it shows nothing there.
- Another person's comment on several lines sits under the last of them
  and names the range.  A suggestion block is shown as plain text.
- The margin stays as it is today.  It shows robot dots only; threads
  get no mark there.
- Everything that has no line is read in the whole pull request view:
  the description of the pull request, general comments and review
  summaries.  A dot can sit on these lines.  This is crucial.
- Above the diff, under the commit messages, there is one status line
  only: the title of the pull request and the counts of unseen changes
  and pending comments.  RET on it opens the whole pull request view.
  The line is important, so it has a gold background.
  (At first this content itself was to stand above the diff.  That
  changed once the whole pull request view existed, because the block
  would have stood above the diff of every commit.)
- Resolved threads and outdated threads are shown too, each in its own
  colour.

### Threads and the robot

- A thread and a robot conversation are independent things.
- A robot dot can sit on a line of the code, on a line of the diff, and
  on a line inside a GitHub thread.
- When the cursor is on a dotted line inside a thread, the robot
  conversation opens in its popup beside the window, as it does for a
  dot in the code.
- A dot on a GitHub comment belongs to the pull request, not to the
  review of one commit.  The dot and its conversation appear wherever
  the comment appears: in the review of every commit and in the whole
  pull request view.
- When I continue such a conversation in the review of another commit,
  the robot of that review gets the earlier messages.
- A dot on a line of code stays as it is today: it belongs to the review
  of its commit.
- What syringe keeps about a pull request is saved on disk for the whole
  pull request, not for one commit: these dots with their conversations,
  and the state that I have seen.
- The robot never writes a comment.  This is strictly forbidden.  I
  write every comment myself.
- The robot reads the comments from GitHub by itself, with `gh`, pending
  comments included.  It keeps its permission to run `gh`.
- The rule that the robot never writes a comment is given to it in
  words.  Its permissions do not enforce the rule: a robot that may run
  `gh` to read is also able to post with it.  I accept this.
- I may also write pending comments on GitHub's page.  So syringe always
  loads the full state from GitHub, and never assumes that it knows the
  pending comments already.

### Pinning a conversation

Decided on 2026-12-02.  The problem: I talk to the robot on a dot on
the author's reply, and then want to write my own reply with that
conversation still on the screen.  The conversation closed as soon as
the cursor left the line of the dot.

- One command pins the conversation that is open, and unpins it.  A
  pinned conversation stays on the screen wherever the cursor goes.
- Only one conversation can be pinned at a time.
- The key that goes into a conversation always goes to the pinned one.
  Pressed inside a pinned conversation, it takes the cursor back to
  where it was and does not close the conversation.  That is the point
  of pinning.
- While a conversation is pinned, the line of another dot does nothing:
  the popup stays on the pinned conversation, and the other dots show
  only their colour.  To read another conversation I unpin, or pin that
  one instead.
- While a conversation is pinned, a new dot is refused: syringe says
  that a conversation is pinned and that I have to unpin it first.
- The command pins the conversation that is on the screen, whether the
  cursor is on the line of its dot or inside it.  If none is open and
  none is pinned, syringe says so.
- With one conversation pinned and the cursor on the line of another
  dot, the command pins that one instead.  Anywhere else it unpins.
- After unpinning, the usual rule holds again at once: the conversation
  closes unless the cursor is in it or on the line of its dot.
- A pinned conversation always sits beside the window that the cursor
  is in.  When I go to the other window, it moves to the other side.
- RET on a link in a pinned conversation goes to the code, and the
  conversation stays open.
- The pin ends by itself when its dot is removed, and when the review
  is closed or another one is started.  It is not saved with the review.
- The outline of a pinned conversation is gold; the colour is in
  `syringe-colors.el`.  The title line does not say "pinned".
- The command is `syringe-pin-conversation`.  Syringe binds no key; the
  suggested one is `M-o`, next to `C-o` and `C-M-o`.
- The outline of a pinned conversation looks different, so that I see
  that it is pinned.
- The pin is not only for replies: I can hold a conversation, go
  somewhere else and check things.

### Colours

- Every colour is in one file, `syringe-colors.el`, and I change it
  there myself.  Changing a colour must not need a prompt.

### Keys and lists

- Threads have their own keys for moving from one to the next, and their
  own list.  They are not mixed with the keys and the list of the dots.
- The keys for the next and the previous thread skip resolved threads.
- Choosing a thread from the list goes to the code when its line is
  checked out, and otherwise to the thread in the whole pull request
  view.
- Syringe binds none of the new commands to a key, as today.  I bind
  them myself.

### Writing comments

- My pending comments live in GitHub's own pending review.  Emacs and
  GitHub's page show the same pending comments.
- I type a reply inside the thread's own window.  Below the last comment
  there is an input line, as in a robot conversation.  I go into the
  thread, move to that line and type.  The window grows as I type.
  (At first a separate reply popup below the thread was planned.  That
  changed once a thread became a window that the cursor can enter.)
- For a new comment on a line of code, a command opens an empty thread
  window under the line, with only the input line.
- In the whole pull request view the input line sits under the thread
  in the same way.
- `C-c C-c` saves the text as a pending comment.  RET starts a new line.
- Nothing opens by itself.
- I edit a pending comment in the same place where I wrote it.
- I can edit or delete a pending comment in the code and in the pending
  comments view.
- When GitHub refuses a save, my text stays in the input line, and
  syringe shows the reason.
- A comment is about one line.  Comments on several lines are not
  supported for now, and suggestion blocks are ignored for now.
- When GitHub cannot take a comment on a line, syringe says why at once
  and offers a comment on the file instead.

### Comments and commits

- Other people may tie a comment to any commit, or to the pull request
  as a whole.  In the review of one commit, a thread is shown wherever
  its line is found in the checked-out code: in the diff when this
  commit touched the line, and otherwise only in the live code.
- A thread on a line that this commit does not have is not shown in
  that review.
- An outdated thread is placed by the same rule, in its own colour.
- A comment that I write goes on its line as the newest commit of the
  pull request has it.  (At first it was to be tied to the commit that
  is checked out.  GitHub offers no safe way to do that; see "Built
  differently from what was decided".)
- When a later commit changed the line, the comment goes where the line
  has gone in the newest code: on the line that came in its place, or
  on the line before the place if nothing came.  The comment is marked
  as outdated.  It is not taken back.
- Whether a line can take a comment is checked when I start the
  comment, before I type anything.  Syringe says why at once when it
  cannot.
- A comment only makes sense on a pull request.  So a line that is not
  committed takes no comment, and a review of unstaged changes takes no
  comments at all.  A dot goes there, not a comment.

### The whole pull request view

- One general view shows the whole pull request, like GitHub's
  "Conversation" page: the description, general comments, review
  summaries, and every thread with the hunk that GitHub stored for it.
- Everything in it is plain text, and a dot can sit on any line.
- A line of `=` signs from one edge of the window to the other stands
  before every general comment, every review summary and every thread.
  Without it, it was not clear where one comment ends and the next one
  starts.  The filtered views have the same lines.  Decided on
  2026-12-02.
- Such a line may end before the edge of the window, but it must never
  go on in the next line, also when the window shows line numbers.
- In the view the keys for the next and the previous thread go to every
  comment and every thread, resolved or not: the view shows them all.
  In the diff and the code they still skip resolved threads.
- A view opens in the window that I am in, and `q` leaves it.
- Its order: first what concerns the whole pull request (new commits, a
  merge, the description, general comments and reviews), then the
  threads in the order of the code: commit, then file, then line.  The
  filtered views use the same order.
- RET on a thread goes to its line in the code.  When the line belongs
  to a commit that is not checked out, syringe names the commit (hash
  and subject) and stays in the view.  I check the commit out myself.
- The view has four uses:
  - It is the place that a pointer goes to when the thread is not in
    the open review, for example from the thread list.
  - With a filter it is the pending comments view.
  - With a filter it is the unseen changes view.
  - Without a filter it is a summary of the pull request.

### The pending comments view

- This is the whole pull request view with a filter: it shows all my
  pending comments.
- I read them again there, and I can put dots on them to talk to the
  robot.
- From a comment in the view I can go to its place in the code.
- One command in the view submits all the pending comments.  It works
  in these steps:
  1. Syringe asks for the verdict: comment, approve, or request changes.
  2. A popup opens for the summary text, which may stay empty.
  3. Syringe asks once more, for example "Submit 7 comments as 'request
     changes'?", and then posts.

### The unseen changes view

- My problem: when I come back to a pull request, some threads are
  resolved, some have replies, some are open again, and I do not know
  what happened.
- Syringe keeps the state that I have seen.  When changes come in from
  GitHub, such as a thread resolved or reopened or a comment added, I
  can inspect all of them in a separate view.
- This is the whole pull request view with a filter: it shows what has
  changed.
- It is laid out by thread, not as a log in the order of time.  Each
  thread with news is shown whole, with its hunk.  The comments that I
  have seen are dimmed.  The news is highlighted and labelled, for
  example "new reply" or "resolved by piodul".
- These count as a change:
  1. A new thread.
  2. A new reply in a thread.
  3. A thread resolved or reopened, and by whom.
  4. A comment edited.
  5. A comment deleted.
  6. A new general comment.
  7. A review submitted: approved, changes requested, or commented.
  8. A review dismissed.
  9. New commits, or a force-push.
  10. A thread that became outdated.
  11. The pull request merged or closed.
  12. The title or the description edited.
- Syringe compares the state that I have seen with the state on GitHub
  now.  Something that happened and was undone between two refreshes is
  not shown.  I do not care about such changes.
- My own actions are never listed as changes, whether I did them in
  Emacs or on GitHub's page.
- The first time syringe loads a pull request, everything in it is
  unseen, and I go through all of it once.
- A change becomes seen when the cursor reaches it.  That happens in
  the view, or in the code when I go into its thread.
- A seen change stays in the view, dimmed, until the next refresh, so
  nothing disappears under the cursor.
- One command marks everything as seen.
- After each refresh the echo area says how many changes are unseen.
  The status line above the diff shows the same count.

### Actions on threads

- Reply.  The reply is pending, like any other comment of mine.
- Resolve a thread and reopen it.  This takes effect at once.
- Delete my pending comment.
- Open the thread in the browser.
- Not included: editing a submitted comment, and reactions.

### Refresh

- Syringe loads the state from GitHub when a review starts, on `g`, and
  after each thing that I write.
- There is no timer.

### Left out

- Lists of pull requests, and notifications.
- Checks, labels, reviewers and merging.
- Images and rendered Markdown.
- GitLab.

## Built differently from what was decided

One decision could not be built as it was made.

- **A comment tied to the commit that is checked out.**  GitHub's
  documented calls offer no safe way to do this.  The call that adds a
  comment to a pending review has no field for a commit.  The call that
  has one posts the comment at once, for everybody to see, when no
  pending review is open, and the documentation does not say what it
  does when one is open.
- What was decided in its place, on 2026-12-02: a comment goes on its
  line as the newest commit has it, and where a later commit changed
  the line it goes where the line has gone and is marked as outdated.
  See "Comments and commits".
- GitHub has no call that marks a comment as outdated.  So the mark is
  a first line in the text of the comment, which everybody sees on
  GitHub:

      (Outdated: this is about a line of commit abc1234: `the line`)

  For a removed line it reads "a line that commit abc1234 removed".
  The wording is Claude's; change it if it is wrong.

## Decided while building

These points were not covered by a decision.  Claude chose; change
them if they are wrong.

- A line can take a comment only when the file is saved.  Syringe says
  "save the file first" otherwise, because GitHub counts lines in the
  file as it is on disk.
- A line can take a comment only when the newest commit of the pull
  request is in the local repository.  Syringe says "fetch it first"
  otherwise.
- GitHub itself may still refuse a line when the comment is saved; only
  GitHub knows which lines of a file it takes.  Then the text stays in
  the input line, syringe shows the reason, and offers a comment on the
  whole file.
- A comment on a removed line is counted in the code that the pull
  request started from.  If that code never had the line, because one
  commit of the pull request added it and a later one removed it, the
  comment goes next to the place in the newest code and is marked as
  outdated.
- A new thread that is left without any text is given up.
- A thread about a whole file sits under the first line of the file,
  and in the diff under the line that names the file.
- The line of `=` signs in the view separates threads, not the replies
  inside one thread.
- Only the HTML tags that are common in comments are taken out.  Any
  other `<word>` stays, because in a comment about code it is more
  likely code.  What is between backquotes is never changed.
- The robot is told a comment as it was written, with its HTML.
- A name in a comment is a link only when the code that is checked out
  has the file, counted from the root of the repository.  A file name
  without its directory is not found.
- A link without a line goes to the file, where the cursor last was in
  it.
- A robot conversation still makes links only of names with a line.
- In a thread and in the view the suggested keys for the links are
  `M-n` and `M-p`.  The keys that move between links in a conversation
  are the keys for dots everywhere else, and a dot can sit on a comment.
- A thread window is at most as high as its code window minus three
  lines.  A longer thread scrolls inside its window.
- When the same file is shown in two windows, the threads have windows
  in both.  The blank lines are drawn for the width of one of them, so
  with two different widths a thread window may not fit its room.
- While the minibuffer is in use, the thread windows are off the
  screen, as the robot popup is, and blank lines show in their place.
- In the view and in a thread, `g` loads the pull request again, as it
  does in the diff.  `q` in a thread leaves the thread.
- A dot on the first line of a comment, or on any other line of it,
  gives the robot the whole comment and the address of its page.
- To edit a pending comment, one command puts its text into the input
  line of its thread, and the prompt changes to "edit>".  The same
  command gives the change up.
- The pull request that a repository remembers is used again when the
  commit of a review is one of its commits.  Otherwise GitHub is asked.
  If GitHub knows no pull request for the commit, the remembered one
  stays; that covers a commit that is not pushed yet.
- Two of your own actions can still show up as changes, because GitHub
  does not say who did them: reopening a thread on GitHub's page, and
  pushing commits to a pull request that is not yours.
- A thread is placed by the text of its line.  A line that was reworded
  only a little may still get its thread; a line that reads the same in
  several places gets it in the place nearest to its old line number.

## Tried and not tried

- Tried in a real terminal, with a stand-in for `gh` that kept a made-up
  pull request: finding and loading the pull request, threads in the
  diff and in the live code, going in and out, folding, a reply, a new
  comment, editing and deleting a pending comment, resolving, a dot on
  a comment with the robot popup over the thread windows, the three
  views, and submitting with a verdict and a summary.  Also the summary
  of a real review bot without its HTML, and following the links of a
  comment from a thread and from the view.
- Never run against GitHub itself by Claude: every call that writes.
  They are built from GitHub's documentation.
- I used the pull request part on a real pull request on 2026-12-02.
  Which of the calls that write I ran there is not recorded here.
- Reading was run against a public pull request, also with a page size
  of two, so that every list had to be loaded in several pages.
- Not tried: many threads on screen at once, flicker while scrolling,
  Helm, a session over SSH, and a window system.
