;;; slime-cli.el --- Cooperate with users of swank-cli  -*- lexical-binding: t; -*-

(require 'slime)
(require 'cl-lib)

(define-slime-contrib slime-cli
  "Share Lisps and debuggers with the command swank-cli.

swank-cli lets programs, such as LLM agents, evaluate and debug code
in a running Lisp.

 M-x slime-cli-serve         makes the current Lisp available.
 M-x slime-cli-share         in the debugger, lets an agent look at it.
 M-x slime-connect-session   connects to a Lisp that swank-cli uses.
 M-x slime-cli-debug         debugs a thread that is stopped in swank-cli."
  (:license "GPL")
  (:swank-dependencies swank-cli))

(defgroup slime-cli nil
  "Cooperation with users of swank-cli."
  :prefix "slime-cli-"
  :group 'slime)

(defcustom slime-cli-program
  (expand-file-name (if (eq system-type 'windows-nt)
                        "cli/swank-cli.cmd"
                      "cli/swank-cli")
                    slime-path)
  "The name of the swank-cli program, for use in a shell."
  :type 'string
  :group 'slime-cli)

(defvar slime-cli-sessions-directory "~/.slime/cli/sessions/"
  "The directory where running Lisps register themselves.")

(defun slime-cli-serve ()
  "Make the current Lisp available to swank-cli."
  (interactive)
  (slime-eval-async '(swank-cli:serve)
    (lambda (session)
      (message "Session %s, id %s, for %s"
               (plist-get session :name)
               (plist-get session :id)
               (plist-get session :root)))))

(defun slime-cli-share ()
  "Let an agent look at this debugger with swank-cli.
Put a command that shows the debugger into the kill ring, to be
pasted to the agent.  You can go on using the debugger, and the
agent is told to ask before it resumes the thread."
  (interactive)
  (unless (eq major-mode 'sldb-mode)
    (user-error "This isn't a debugger buffer"))
  ;; This is evaluated in the stopped thread.
  (slime-eval-async '(swank-cli:share-debugger)
    (lambda (info)
      (let ((command (format "%s backtrace %s --session %s"
                             (shell-quote-argument slime-cli-program)
                             (plist-get info :thread)
                             (plist-get info :id))))
        (kill-new command)
        (message "Copied: %s" command)))))

(defun slime-cli-debug (name)
  "Debug the stopped thread NAME, for instance \"j7\", in Emacs.
Interactively, choose one of those that aren't open in Emacs."
  (interactive
   (let ((threads (slime-eval '(swank-cli:stopped-threads))))
     (unless threads
       (user-error "No threads are stopped in swank-cli"))
     (let* ((choices (mapcar (lambda (thread)
                               (cons (format "%s  %s" (cl-first thread)
                                             (cl-second thread))
                                     (cl-first thread)))
                             threads))
            (choice (completing-read "Debug thread: " choices nil t nil nil
                                     (car (cl-first choices)))))
       (list (cdr (assoc choice choices))))))
  (slime-eval-async `(swank-cli:debug-in-emacs ,name)))

(defun slime-cli--read-session (file)
  "Return the plist in FILE, with keys in lower case, or nil."
  (ignore-errors
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8))
        (insert-file-contents file))
      (cl-loop for (key value) on (read (current-buffer)) by #'cddr
               append (list (intern (downcase (symbol-name key))) value)))))

(defun slime-cli-sessions ()
  "Return a list of plists that describe the registered Lisps."
  (let ((directory (file-name-as-directory slime-cli-sessions-directory)))
    (and (file-directory-p directory)
         (delq nil (mapcar #'slime-cli--read-session
                           (directory-files directory t "\\.sexp\\'"))))))

;;;###autoload
(defun slime-connect-session (session)
  "Connect to SESSION, a plist as returned by `slime-cli-sessions'.
Interactively, choose a Lisp that is available to swank-cli."
  (interactive
   (let ((sessions (slime-cli-sessions))
         (names '()))
     (unless sessions
       (user-error "There are no sessions"))
     (let* ((choices
             (mapcar (lambda (session)
                       (let ((name (plist-get session :name)))
                         ;; Names aren't necessarily unique.
                         (when (member name names)
                           (setq name (format "%s (%s)" name
                                              (plist-get session :id))))
                         (push name names)
                         (cons name session)))
                     sessions))
            (completion-extra-properties
             (list :annotation-function
                   (lambda (name)
                     (let ((session (cdr (assoc name choices))))
                       (format "  %s  %s" (plist-get session :lisp)
                               (plist-get session :root))))))
            (name (completing-read "Connect to session: " choices nil t nil nil
                                   (car (cl-first choices)))))
       (list (cdr (assoc name choices))))))
  (let ((slime-server-secret (plist-get session :secret)))
    (slime-connect "127.0.0.1" (plist-get session :port))))

(provide 'slime-cli)
