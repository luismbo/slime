;; -*- lexical-binding: t; -*-
(require 'slime-cli)
(require 'slime-tests)

;; Some of the tests need the REPL.  This must also load it, because
;; `slime-setup' doesn't enable contribs that are already loaded.
(slime-setup '(slime-repl slime-cli))

;; These use real session files, below $HOME.

(defun slime-cli-tests--run (&rest args)
  "Run swank-cli.  Return its exit status and output.
Emacs continues to serve Lisp in the meantime."
  (with-temp-buffer
    (let ((process (apply #'start-process "swank-cli" (current-buffer)
                          slime-cli-program args)))
      (set-process-query-on-exit-flag process nil)
      (set-process-sentinel process #'ignore)
      (with-timeout (30 (error "swank-cli doesn't finish"))
        (while (process-live-p process)
          (accept-process-output nil 0.05)))
      ;; There may be some output left.
      (while (accept-process-output process 0.05))
      (list (process-exit-status process) (buffer-string)))))

(defun slime-cli-tests--session ()
  (plist-get (slime-eval '(swank-cli:serve)) :id))

(defun slime-cli-tests--check (status regexp args)
  (cl-destructuring-bind (actual output)
      (apply #'slime-cli-tests--run args)
    (slime-check ("swank-cli %S: status %S, output %S" args actual output)
      (and (equal status actual)
           (string-match-p regexp output)))
    output))

(defun slime-cli-tests--wait-for-sldb ()
  (slime-wait-condition "debugger" (lambda () (sldb-get-default-buffer)) 10)
  (sldb-get-default-buffer))

(def-slime-test slime-cli-share-debugger ()
  "Let swank-cli look at a debugger that is open in Emacs."
  '(())
  (slime-check-top-level)
  (let ((session (slime-cli-tests--session))
        (kill-ring '()))
    (slime-eval-async '(cl:error "an error"))
    (with-current-buffer (slime-cli-tests--wait-for-sldb)
      (slime-cli-share)
      (slime-wait-condition "command" (lambda () kill-ring) 10)
      (let ((command (current-kill 0)))
        (slime-check ("Command: %S" command)
          (string-match " backtrace \\(d[0-9]+\\) --session \\([0-9a-f]+\\)$"
                        command))
        (let ((thread (match-string 1 command)))
          (slime-check "Session is the right one"
            (equal session (match-string 2 command)))
          (let ((output (slime-cli-tests--check
                         0 "open in the user's Emacs): an error"
                         (list "backtrace" thread "-s" session))))
            (string-match "^stop \\([0-9]+\\)" output)
            (let ((stop (match-string 1 output)))
              (slime-cli-tests--check 1 "Ask the user"
                                      (list "abort" thread "-s" session))
              (slime-check "The debugger is still there"
                (sldb-get-default-buffer))
              (slime-cli-tests--check 0 "resumed"
                                      (list "abort" thread "-s" session
                                            "--take-over" stop)))))))
    (slime-wait-condition "debugger closed"
                          (lambda () (not (sldb-get-default-buffer))) 10)))

(def-slime-test slime-cli-handoff ()
  "Debug a job of swank-cli in Emacs."
  '(())
  (slime-check-top-level)
  (let* ((session (slime-cli-tests--session))
         (output (slime-cli-tests--check
                  2 "stopped: an error"
                  (list "eval" "-s" session
                        "(restart-case (error \"an error\") (go-on () 42))")))
         (job (and (string-match "^\\(j[0-9]+\\) stopped" output)
                   (match-string 1 output))))
    (slime-check "Not in Emacs yet" (not (sldb-get-default-buffer)))
    (slime-cli-tests--check 0 "is open in the user's Emacs now"
                            (list "handoff" job "-s" session "-m" "Help me!"))
    (with-current-buffer (slime-cli-tests--wait-for-sldb)
      (slime-check "The message is displayed"
        (string-match-p "Help me!\n\nan error" (buffer-string)))
      (slime-check "The stack is the original one"
        (string-match-p "  [01]: .*EVAL" (buffer-string)))
      ;; Waiting doesn't end while the user is thinking.
      (slime-cli-tests--check 2 "open in the user's Emacs"
                              (list "wait" job "-s" session "-t" "0.5"))
      (slime-cli-tests--check 1 "already open"
                              (list "handoff" job "-s" session))
      (sldb-invoke-restart 0))
    (slime-cli-tests--check 0 "=> 42" (list "wait" job "-s" session))
    (slime-wait-condition "debugger closed"
                          (lambda () (not (sldb-get-default-buffer))) 10)))

(def-slime-test slime-cli-debug-thread ()
  "Fetch a stopped thread from Emacs."
  '(())
  (slime-check-top-level)
  (let ((session (slime-cli-tests--session)))
    (slime-cli-tests--check 2 "stopped: an error"
                            (list "eval" "-s" session "(error \"an error\")"))
    (let ((threads (slime-eval '(swank-cli:stopped-threads))))
      (slime-check ("One thread: %S" threads) (= 1 (length threads)))
      (slime-cli-debug (cl-first (cl-first threads)))
      (with-current-buffer (slime-cli-tests--wait-for-sldb)
        (sldb-quit))
      (slime-cli-tests--check 1 "aborted"
                              (list "wait" (cl-first (cl-first threads))
                                    "-s" session)))
    (slime-wait-condition "debugger closed"
                          (lambda () (not (sldb-get-default-buffer))) 10)))

(def-slime-test slime-cli-connect-session ()
  "Connect to a server that has its own secret."
  '(())
  (let* ((id (slime-cli-tests--session))
         (session (cl-find id (slime-cli-sessions) :test #'equal
                           :key (lambda (s) (plist-get s :id))))
         (old-connection slime-default-connection)
         (slime-connected-hook nil))
    (slime-check "Session found" session)
    (unwind-protect
        (let ((slime-dispatching-connection (slime-connect-session session)))
          (slime-check "It's another connection"
            (not (eq slime-dispatching-connection old-connection)))
          (slime-sync-to-top-level 5)
          (slime-check "It works" (equal 3 (slime-eval '(cl:+ 1 2))))
          (slime-disconnect))
      (slime-select-connection old-connection))))

(defun slime-cli-tests--submit (&optional input)
  "Submit the REPL's current input, or INPUT, and wait for the result."
  (with-current-buffer (slime-output-buffer)
    (goto-char (point-max))
    (when input (insert input))
    (call-interactively 'slime-repl-return))
  (slime-sync-to-top-level 5))

(defun slime-cli-tests--input ()
  (with-current-buffer (slime-output-buffer)
    (buffer-substring-no-properties slime-repl-input-start-mark (point-max))))

(def-slime-test slime-cli-share-repl ()
  "Let swank-cli read the REPL, but only if it's shared."
  '(())
  (let ((session (slime-cli-tests--session))
        (kill-ring '()))
    (with-current-buffer (slime-output-buffer)
      (slime-repl-delete-current-input)
      (slime-cli-shared-repl-mode -1)
      (dolist (args '(("repl") ("repl" "propose" "(+ 1 2)")))
        (slime-cli-tests--check 1 "M-x slime-cli-share"
                                (append args (list "-s" session))))
      (slime-check "Nothing was inserted" (equal "" (slime-cli-tests--input)))
      (slime-cli-tests--submit "(list :first 1)")
      (slime-cli-share)
      (slime-wait-condition "command" (lambda () kill-ring) 10)
      (slime-check ("Command: %S" (current-kill 0))
        (string-suffix-p (concat " repl --session " session) (current-kill 0)))
      (slime-cli-tests--submit "(progn (princ \"some output\") (list :second 2 3))")
      (let ((output (slime-cli-tests--check
                     0 "(:FIRST 1)\n.*> (progn .*\nsome output\n(:SECOND 2 3)\n\\[package: COMMON-LISP-USER]"
                     (list "repl" "-s" session))))
        (slime-check "The current prompt is omitted"
          (not (string-match-p "> *\n\\[package" output))))
      (slime-check "Only the last one"
        (string-match-p "\\`[^\n]*> (progn "
                        (slime-cli-tests--check
                         0 ":SECOND" (list "repl" "--last" "1" "-s" session))))
      (slime-cli-tests--check 0 "characters omitted.*\n.*2 3)\n\\[package"
                              (list "repl" "--limit" "5" "-s" session))
      ;; The values themselves
      (slime-cli-tests--check 0 "=> (3 2)"
                              (list "eval" "-s" session
                                    "(list (length *) (length **))"))
      ;; Unfinished input is private.
      (goto-char (point-max))
      (insert "(unfinished")
      (slime-check "Unfinished input is omitted"
        (not (string-match-p "unfinished"
                             (slime-cli-tests--check
                              0 "SECOND" (list "repl" "-s" session)))))
      (slime-repl-delete-current-input)
      ;; While something is running
      (slime-eval '(cl:defvar cl-user::*go* nil))
      (insert "(loop until cl-user::*go* do (sleep 0.01))")
      (call-interactively 'slime-repl-return)
      (insert "(typed ahead")
      (let ((output (slime-cli-tests--check
                     0 "(loop until .*\n\\[package: .*still being evaluated"
                     (list "repl" "--last" "1" "-s" session))))
        (slime-check "Typeahead is omitted"
          (not (string-match-p "typed ahead" output))))
      (slime-cli-tests--check 1 "is busy"
                              (list "repl" "propose" "1" "-s" session))
      (slime-cli-tests--check 0 "=> T" (list "eval" "-s" session
                                             "(setq cl-user::*go* t)"))
      (slime-sync-to-top-level 5)
      (slime-repl-delete-current-input)
      (slime-cli-shared-repl-mode -1)
      (slime-sync-to-top-level 5)
      (slime-cli-tests--check 1 "hasn't shared" (list "repl" "-s" session))
      (slime-cli-tests--submit "(list :private)")
      (slime-cli-tests--check 0 "=> NIL" (list "eval" "-s" session "*")))))

(def-slime-test slime-cli-propose-input ()
  "Let swank-cli propose input for the REPL."
  '(())
  (let ((session (slime-cli-tests--session)))
    (with-current-buffer (slime-output-buffer)
      (slime-repl-delete-current-input)
      (slime-cli-shared-repl-mode 1)
      (cl-flet ((propose (status regexp &rest args)
                  (slime-cli-tests--check
                   status regexp
                   (append (list "repl" "propose" "-s" session) args))))
        (propose 0 "at the user's prompt" "(list 1\n      2)\n"
                 "-m" "Two\nlines")
        (slime-check "The form is there, but not evaluated"
          (and (equal "(list 1\n      2)" (slime-cli-tests--input))
               (not (slime-rex-continuations))))
        (slime-check "Point is at the end" (eobp))
        (slime-check "The message is before the prompt"
          (save-excursion
            (goto-char slime-repl-prompt-start-mark)
            (looking-back "^; \\[swank-cli\\] Two\n; lines\n" (point-min))))
        (slime-check "It's marked"
          (cl-some (lambda (overlay)
                     (equal "[swank-cli] " (overlay-get overlay 'before-string)))
                   (overlays-at slime-repl-input-start-mark)))
        (goto-char (point-max))
        ;; The agent can correct itself.
        (propose 0 "at the user's prompt" "(list 3)")
        (slime-check "It's replaced" (equal "(list 3)" (slime-cli-tests--input)))
        ;; But it can't touch what the user wrote.
        (goto-char (1- (point-max)))
        (insert " 4")
        (propose 1 "is typing" "(list 5)")
        (slime-check "The edit is still there"
          (equal "(list 3 4)" (slime-cli-tests--input)))
        (slime-cli-tests--submit)
        (slime-cli-tests--check 0 "> (list 3 4)\n(3 4)\n\\[package"
                                (list "repl" "--last" "1" "-s" session))
        (slime-check "It can be recalled"
          (equal "(list 3 4)" (car slime-repl-input-history)))
        ;; The old proposal doesn't confuse the next one.
        (propose 0 "at the user's prompt" "(list 6)")
        (slime-cli-tests--submit)
        (slime-check "It's evaluated"
          (equal '(6) (slime-eval 'cl:*))))
      (slime-cli-shared-repl-mode -1))))

(provide 'slime-cli-tests)
