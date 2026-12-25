# Using swank-cli

swank-cli evaluates and debugs code in a Lisp that keeps running between
commands. The application stays loaded, so after changing a function,
redefine just that function; don't restart the Lisp.

## Find or start a Lisp

    swank-cli list
    swank-cli start --system my-app         # or --load FILE, --eval FORM
    swank-cli start --core my-app.core      # from a saved core

Commands use the session whose root contains the current directory. Use
`--session NAME` for others. Prefer an existing session. Only `stop`
sessions that you started: the user may be working in the others.

## Evaluate

Pass code on standard input, so that the shell doesn't touch it:

    swank-cli eval -p my-package <<'EOF'
    (defun greet (name)
      (format t "it's ~a~%" name))
    (greet "me")
    EOF

- Each command starts in the package given with `-p`, or else in CL-USER.
  Definitions remain, but `in-package` only lasts until the end of the
  command.
- Printed output comes first, then a line like `=> 42` for each value of
  the last form.
- To load a changed file: `swank-cli eval '(load "src/file.lisp")'`. Relative
  names are relative to the session's root.
- For local variables in the debugger, compile the code in question with
  `(declaim (optimize (debug 3)))`, or put `(declare (optimize (debug 3)))`
  in the function.
- `describe`, `apropos-list`, `documentation`, and `macroexpand-1` are good
  ways to explore.

The exit status is 0 if the job is finished, 1 for errors in the command or
its syntax, 2 if the job is stopped in the debugger, and 3 if it's still
running. Then use `swank-cli wait j7`; don't evaluate the code again.
`swank-cli interrupt j7` shows where a job is stuck.

## Debug

An error doesn't unwind the stack. The job waits, so look before you abort:

    $ swank-cli eval -p shop '(checkout nil)'
    j7 stopped: arithmetic error DIVISION-BY-ZERO signalled
       ...
    frames:
      1: (AVERAGE NIL)
      2: (CHECKOUT NIL)
    $ swank-cli frame j7 1                        # source and variables
    $ swank-cli eval --frame j7:1 '(length items)'

Then continue in one of these ways:

    swank-cli restart j7 0                # invoke restart number 0
    swank-cli restart j7 use-value 99     # by name, with a value
    swank-cli return j7 1 0               # return 0 from frame 1
    swank-cli abort j7

It's often possible to redefine the broken function and then choose a restart
that tries again, instead of repeating a long computation.

Abort jobs that you don't need any more. They may hold locks, and each
command mentions them until then. A note about a thread like `d3` means that
some thread of the application had an error; examine it in the same way.

## Work with the user

- If the user gives you a command like `swank-cli backtrace d3 --session ...`,
  they have the same debugger open in Emacs. You may look at frames and
  evaluate code in them, but be careful with side effects.
- Commands that would resume such a thread are refused. Tell the user exactly
  what you want to do, and use `--take-over N` only after they agree. That's
  for one action; ask again for the next one.
- To show the user a problem, `swank-cli handoff j7 -m "Why is the cart
  empty?"` opens the debugger in their Emacs. Afterwards the thread is
  theirs. `swank-cli wait j7` returns when they have dealt with it.
