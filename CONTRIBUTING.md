# Contributing

A change is a series of commits that is read one commit at a time.
One commit does one thing, passes the check on its own, and says in
its message why it was made.  Three things are particular to this
repository.

## The check

    make check

It compiles `syringe.el` and the tests with warnings treated as errors,
fails if Emacs would indent a line differently, and runs the tests.
Every commit of a series must pass it, not only the last one:

    git rebase -x 'make check' <base>

The tests are in `test/syringe-test.el`.

## Areas

The subject of a commit starts with the part that it changes.  The
code is in `syringe.el` and in the files `syringe-*.el` next to it:

    core      syringe-core.el: the state of a review, and what every
              part needs
    colors    syringe-colors.el: every face
    diff      syringe-diff.el: the diff buffer
    dots      syringe-dots.el: the dots, the conversations behind them,
              finding a line again
    chat      syringe-chat.el and syringe-popup.el: the conversation
              buffer and the popup that shows it
    robot     syringe-robot.el: what the robot is told and what is done
              with its answers
    engine    syringe-engine.el: the three functions that run the robot
    reviews   syringe-reviews.el: saving reviews and opening them again
    git       syringe-git.el: what a review needs of a git repository
    p4        syringe-p4.el: what a review needs of a Perforce workspace
    github    syringe-github.el, syringe-threads.el, syringe-view.el,
              syringe-comments.el and syringe-gh.el: the pull request
              of a review, and the functions that reach GitHub
    swarm     syringe-swarm.el: the functions that reach Swarm, where
              a change in a Perforce workspace is reviewed

The parts under `github` show a review on Swarm too.  They reach git
or Perforce through `syringe--vc`, and GitHub or Swarm through
`syringe--forge`: a function that only one of them has belongs in its
own file, under the name that the dispatch looks for.

`syringe.el` loads the parts and has the commands that open a review.
It is `package`, as is what makes the files a package that can be
installed: the headers and the autoload cookies.

A part requires the parts that are loaded before it.  A function of a
part that is loaded later is declared with `declare-function`.

The other files are named by themselves: `build` for the Makefile and
`tools`, `test`, `doc`, `gitignore`.

## Merging

History is linear.  A series is rebased onto `master` and lands as its
commits, without a merge commit, so the commit messages are the only
record and each has to stand on its own.
