;;; slime-cli.el --- Cooperate with users of swank-cli  -*- lexical-binding: t; -*-

(require 'slime)
(require 'cl-lib)

(define-slime-contrib slime-cli
  "Share Lisps and debuggers with the command swank-cli.

swank-cli lets programs, such as LLM agents, evaluate and debug code
in a running Lisp.

 M-x slime-cli-serve         makes the current Lisp available.
 M-x slime-cli-share         in the debugger, lets an agent look at it.
                             In the REPL, lets an agent read the REPL and
                             propose input.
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
  "Let an agent look at this debugger or REPL with swank-cli.
Put a command that shows it into the kill ring, to be pasted to
the agent.

In the debugger, you can go on using it, and the agent is told to
ask before it resumes the thread.

In the REPL, this enables `slime-cli-shared-repl-mode', which see."
  (interactive)
  (cl-case major-mode
    (sldb-mode
     ;; This is evaluated in the stopped thread.
     (slime-eval-async '(swank-cli:share-debugger)
       (lambda (info)
         (slime-cli--copy-command (plist-get info :id)
                                  "backtrace" (plist-get info :thread)))))
    (slime-repl-mode
     (slime-cli-shared-repl-mode 1)
     (let ((slime-current-thread t))    ; The REPL's thread may be busy.
       (slime-eval-async '(swank-cli:serve)
         (lambda (session)
           (slime-cli--copy-command (plist-get session :id) "repl")))))
    (t (user-error "This is neither a debugger nor a REPL"))))

(defun slime-cli--copy-command (session &rest args)
  (let ((command (format "%s %s --session %s"
                         (shell-quote-argument slime-cli-program)
                         (mapconcat #'identity args " ")
                         session)))
    (kill-new command)
    (message "Copied: %s" command)))


;;;; The REPL

;; slime-repl is another contrib, which isn't necessarily loaded.
(defvar slime-repl-input-start-mark)
(defvar slime-repl-prompt-start-mark)
(defvar slime-repl-read-mode)
(defvar slime-output-start)
(defvar slime-output-end)
(declare-function slime-connection-output-buffer "slime-repl")
(declare-function slime-lisp-package "slime-repl")

(defface slime-cli-proposal-face
  '((t (:inherit font-lock-comment-face)))
  "Face for the label of forms that were proposed by swank-cli."
  :group 'slime-cli)

(define-minor-mode slime-cli-shared-repl-mode
  "Let users of swank-cli, such as LLM agents, use this REPL.

They can read what is in this buffer, including what was there
before this mode was enabled, but not the input that you haven't
submitted yet.  They can also use the values of *, **, and ***,
and propose input: it's inserted after the prompt, if there is no
other input, and you decide whether to edit, submit, or delete it."
  :lighter " Shared"
  (when (and slime-cli-shared-repl-mode
             (not (derived-mode-p 'slime-repl-mode)))
    (setq slime-cli-shared-repl-mode nil)
    (user-error "This isn't a REPL"))
  (dolist (hook '(kill-buffer-hook change-major-mode-hook))
    (if slime-cli-shared-repl-mode
        (add-hook hook #'slime-cli--unshare-values nil t)
      (remove-hook hook #'slime-cli--unshare-values t)))
  (slime-cli--share-values slime-cli-shared-repl-mode))

(defun slime-cli--share-values (flag)
  "Tell Lisp whether the values in this REPL are shared."
  (when (and (processp slime-buffer-connection)
             (eq (process-status slime-buffer-connection) 'open))
    (let ((slime-current-thread t))     ; The REPL's thread may be busy.
      (slime-eval-async `(swank-cli:share-repl ,(and flag t))))))

(defun slime-cli--unshare-values ()
  (slime-cli--share-values nil))

(defun slime-cli--shared-repl ()
  "Return the REPL buffer of this connection if it's shared, else nil."
  (let ((buffer (and (fboundp 'slime-connection-output-buffer)
                     (slime-connection-output-buffer))))
    (and (buffer-live-p buffer)
         (buffer-local-value 'slime-cli-shared-repl-mode buffer)
         buffer)))

(defun slime-cli--repl-state ()
  "Return :ready if there is a prompt, :reading, or :busy."
  (cond (slime-repl-read-mode :reading)
        ((and (> slime-repl-input-start-mark (point-min))
              (get-text-property (1- slime-repl-input-start-mark)
                                 'slime-repl-prompt))
         :ready)
        (t :busy)))

(defun slime-cli--interactions-start (end count)
  "Return the position of the COUNTth prompt before END."
  (let ((position end))
    (while (and (> count 0) (> position (point-min)))
      ;; The end of the prompt, and then its start.
      (dolist (in-prompt '(t nil))
        (while (and (> position (point-min))
                    (not (eq in-prompt
                             (and (get-text-property (1- position)
                                                     'slime-repl-prompt)
                                  t))))
          (setq position (previous-single-property-change
                          position 'slime-repl-prompt nil (point-min)))))
      (cl-decf count))
    position))

;; Lisp calls these two.  They must do nothing unless the user has
;; shared the REPL.

(defslimefun slime-cli-read-repl (count limit)
  "Return a plist with the text of the last COUNT interactions.
Only return the last LIMIT characters, if that isn't nil."
  (let ((buffer (slime-cli--shared-repl)))
    (if (not buffer)
        (list :state :not-shared)
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (let* ((state (slime-cli--repl-state))
                 (end (if (eq state :ready)
                          (marker-position slime-repl-prompt-start-mark)
                        ;; Don't return what is being typed.
                        (marker-position slime-repl-input-start-mark)))
                 (start (slime-cli--interactions-start end count))
                 (shown (if limit (max start (- end limit)) start)))
            (list :state state
                  :package (slime-lisp-package)
                  :omitted (- shown start)
                  :text (buffer-substring-no-properties shown end))))))))

(defvar-local slime-cli--proposal nil
  "An overlay for the most recent proposal, or nil.")

(defun slime-cli--unchanged-proposal-p ()
  "True if the current input is a proposal that the user hasn't touched."
  (let ((overlay slime-cli--proposal))
    (and overlay
         (eql (overlay-start overlay)
              (marker-position slime-repl-input-start-mark))
         (eql (overlay-end overlay) (point-max))
         (equal (overlay-get overlay 'slime-cli-proposal)
                (buffer-substring-no-properties slime-repl-input-start-mark
                                                (point-max))))))

(defslimefun slime-cli-propose-input (form message)
  "Insert the string FORM after the REPL's prompt, but don't submit it.
Display MESSAGE, a string or nil, before the prompt.  Return
:proposed, or else the reason why this can't be done now."
  (let ((buffer (slime-cli--shared-repl)))
    (if (not buffer)
        :not-shared
      (with-current-buffer buffer
        (save-restriction
          (widen)
          (let ((state (slime-cli--repl-state)))
            (cond ((not (eq state :ready)) state)
                  ((and (string-match-p
                         "[^ \t\n]" (buffer-substring-no-properties
                                     slime-repl-input-start-mark (point-max)))
                        (not (slime-cli--unchanged-proposal-p)))
                   :typing)
                  (t
                   (slime-cli--insert-proposal (slime-trim-whitespace form) message)
                   :proposed))))))))

(defun slime-cli--insert-before-prompt (string)
  ;; Further output of Lisp goes before this.
  (let ((output-start (marker-position slime-output-start))
        (output-end (marker-position slime-output-end))
        (inhibit-read-only t))
    (save-excursion
      (goto-char slime-repl-prompt-start-mark)
      (insert-before-markers (propertize string 'face 'slime-cli-proposal-face
                                         'rear-nonsticky '(face))))
    (set-marker slime-output-start output-start)
    (set-marker slime-output-end output-end)))

(defun slime-cli--insert-proposal (form message)
  (let ((windows (cl-remove-if-not
                  (lambda (window)
                    (>= (window-point window) slime-repl-input-start-mark))
                  (get-buffer-window-list nil nil t)))
        (at-input (>= (point) slime-repl-input-start-mark)))
    (when message
      (slime-cli--insert-before-prompt
       (concat "; [swank-cli] "
               (replace-regexp-in-string "\n" "\n; "
                                         (slime-trim-whitespace message))
               "\n")))
    (save-excursion
      (delete-region slime-repl-input-start-mark (point-max))
      (goto-char slime-repl-input-start-mark)
      (insert form)
      (let ((overlay (make-overlay slime-repl-input-start-mark (point-max))))
        (overlay-put overlay 'evaporate t)
        (overlay-put overlay 'slime-cli-proposal form)
        (overlay-put overlay 'help-echo "Proposed by swank-cli")
        (overlay-put overlay 'before-string
                     (propertize "[swank-cli] " 'face 'slime-cli-proposal-face))
        (setq slime-cli--proposal overlay)))
    ;; The user may be looking at older output; leave that alone.
    (when at-input
      (goto-char (point-max)))
    (dolist (window windows)
      (set-window-point window (point-max)))
    (message "swank-cli proposes input in %s" (buffer-name))))


;;;; Stopped threads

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
