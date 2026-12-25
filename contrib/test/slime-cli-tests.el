;; -*- lexical-binding: t; -*-
(require 'slime-cli)
(require 'slime-tests)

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

(provide 'slime-cli-tests)
