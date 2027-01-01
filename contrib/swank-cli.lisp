;;; swank-cli.lisp --- Serve requests of the swank-cli command
;;
;; This code has been placed in the Public Domain.  All warranties
;; are disclaimed.
;;
;;; Commentary:
;;
;; swank-cli lets programs that can't hold a connection to Emacs's
;; server, such as shell scripts and LLM agents, evaluate and debug
;; code in a running Lisp.  Every request uses a connection of its own,
;; so everything that should outlast a request is kept here:
;;
;; - A job evaluates code in its own thread.  If there is an error, the
;;   thread waits in the debugger until some later request resumes it.
;;
;; - The session file tells clients how to find this Lisp, and the
;;   secret that they need to connect to it.
;;
;; Call (swank-cli:serve) to make the current Lisp available.
;;
;; After the greeting, see SWANK:*CLIENT-HANDLERS*, the client sends one
;; packet with a request (OPERATION . PLIST).  The reply is also a single
;; packet: (:ok . PLIST) or (:error MESSAGE).
;;
;; Stopped threads are named by strings: "j7" is the thread of job 7;
;; "d3" is debuggee 3, for threads that don't belong to a job.  Replies
;; describe a stop with a number, :STOP, which changes each time that a
;; thread stops.

(defpackage :swank-cli
  (:use :cl)
  (:import-from :swank/backend
                #:with-lock #:make-lock #:spawn #:current-thread
                #:thread-alive-p #:thread-name)
  (:import-from :swank
                #:debuggee.id #:debuggee.thread #:debuggee.level
                #:debuggee.condition #:debuggee-owner #:list-debuggees
                #:call-in-debugger)
  (:export #:serve
           #:stop-serving
           #:load-file
           #:load-system
           #:add-source-registry
           #:compile-and-load
           #:share-debugger
           #:stopped-threads
           #:debug-in-emacs
           #:share-repl
           #:*sessions-directory*
           #:*max-finished-jobs*
           #:*max-finished-size*))

(in-package :swank-cli)

(defconstant protocol-version 1)

(define-condition request-error (simple-error) ()
  (:documentation "An error that is the client's fault."))

(defun fail (control &rest args)
  (error 'request-error :format-control control :format-arguments args))


(defvar *session* nil
  "A plist that describes this session, or nil.")


;;;; File names

(defun native-name (pathname)
  "Return the name of PATHNAME that's used outside of Lisp."
  ;; SBCL's backend would escape wildcard characters.
  #+sbcl (sb-ext:native-namestring pathname)
  #-sbcl (swank/backend:pathname-to-filename pathname))


;;;; Printing

(defparameter *max-printed-length* 200000
  "Printed representations are truncated to this many characters.")

(defun print-to-string (object &optional (length *max-printed-length*))
  (swank::without-printing-errors (:object object :stream nil)
    (swank::with-string-stream (stream :length length)
      (let ((*print-readably* nil))
        (prin1 object stream)))))

(defun type-string (object)
  (let ((*package* (find-package :keyword)))
    (princ-to-string (type-of object))))

(defun truncated (string limit)
  (if (and limit (> (length string) limit))
      (subseq string 0 limit)
      string))


;;;; Output

(defparameter *max-output-length* 1000000
  "Only this many of the last characters written by a job are kept.")

(defstruct (output (:constructor %make-output))
  (lock (make-lock :name "swank-cli output"))
  (chunks '())                          ; most recent first
  (kept 0)                              ; total length of chunks
  (total 0)
  (sink nil))

(defun make-output ()
  (let ((output (%make-output)))
    (setf (output-sink output)
          (swank/backend:make-output-stream
           (lambda (string) (add-output output string))))
    output))

(defun add-output (output string)
  (with-lock (output-lock output)
    (push (copy-seq string) (output-chunks output))
    (incf (output-kept output) (length string))
    (incf (output-total output) (length string))
    ;; Consolidate only sometimes, to make this cheap on average.
    (when (> (output-kept output) (* 2 *max-output-length*))
      (let ((string (join-chunks output)))
        (setf string (subseq string (- (length string) *max-output-length*))
              (output-chunks output) (list string)
              (output-kept output) (length string))))))

(defun join-chunks (output)
  (let ((result (make-string (output-kept output)))
        (end (output-kept output)))
    (dolist (chunk (output-chunks output) result)
      (decf end (length chunk))
      (replace result chunk :start1 end))))

(defun output-plist (output &key start limit)
  "Describe LIMIT characters of OUTPUT from START or else at the end."
  (ignore-errors (finish-output (output-sink output)))
  (with-lock (output-lock output)
    (let* ((string (join-chunks output))
           (total (output-total output))
           (dropped (- total (length string)))
           (limit (or limit (length string)))
           (start (max dropped (min total (or start (- total limit)))))
           (end (min total (+ start limit))))
      (list :output (subseq string (- start dropped) (- end dropped))
            :output-start start
            :output-total total))))


;;;; Jobs

(defstruct job
  (id     (error "missing") :type integer :read-only t)
  (source (error "missing") :type string :read-only t)
  (output (make-output) :read-only t)
  (start-time (get-internal-real-time) :read-only t)
  (end-time nil)
  (thread nil)
  ;; :done, :failed (couldn't read the source), :aborted, or :running,
  ;; which includes being stopped in the debugger.
  (state :running)
  ;; Printed representations.
  (values '())
  ;; Explanation if :failed.
  (message nil))

(defvar *lock* (make-lock :name "swank-cli"))
(defvar *jobs* '() "All jobs that we know of, most recent first.")
(defvar *job-counter* 0)
(defparameter *max-finished-jobs* 100
  "Forget the oldest finished jobs if there are more than this.")
(defparameter *max-finished-size* 10000000
  "Forget the oldest finished jobs if the text that we keep for all of
them, mostly output, is longer than this many characters.")

(defun job-name (job)
  (format nil "j~d" (job-id job)))

(defun finished-p (job)
  (not (eq (job-state job) :running)))

(defun list-jobs ()
  (with-lock *lock* (copy-list *jobs*)))

(defun job-size (job)
  "Return the number of characters kept for JOB, which is finished."
  (+ (length (job-source job))
     (output-kept (job-output job))
     (length (job-message job))
     (reduce #'+ (job-values job) :key #'length)))

(defun forget-old-jobs ()
  "Enforce the limits for finished jobs, but keep the most recent one."
  (with-lock *lock*
    (let ((count 0)
          (size 0))
      (setf *jobs*
            (remove-if (lambda (job)
                         (and (finished-p job)
                              (progn (incf count)
                                     (incf size (job-size job))
                                     (and (> count 1)
                                          (or (> count *max-finished-jobs*)
                                              (> size *max-finished-size*))))))
                       *jobs*)))))

(defun start-job (source package readtable)
  (let ((job (with-lock *lock*
               (let ((job (make-job :id (incf *job-counter*) :source source)))
                 (push job *jobs*)
                 job))))
    (setf (job-thread job)
          (spawn (lambda () (run-job job package readtable))
                 :name (format nil "swank-cli ~a" (job-name job))))
    job))

(defvar *shared-repl* nil
  "The connection of the REPL that the user has shared, or nil.")

(defun shared-repl-values ()
  (let ((connection *shared-repl*))
    (cond ((member connection swank::*connections*)
           (swank::connection.repl-values connection))
          (t
           ;; Let the values of old connections be garbage.
           (setf *shared-repl* nil)))))

(defun run-job (job package readtable)
  (setf (job-thread job) (current-thread))
  (let* ((state :aborted)
         (values '())
         (message nil)
         (output (output-sink (job-output job)))
         ;; Nobody will ever answer, so don't wait.
         (io (make-two-way-stream (make-string-input-stream "") output))
         (*standard-output* output)
         (*error-output* output)
         (*trace-output* output)
         (*standard-input* io)
         (*query-io* io)
         (*debug-io* io)
         (*terminal-io* io)
         (*package* package)
         (*readtable* readtable)
         (swank:*park-debuggers* :always)
         ;; The last values in the user's REPL, if it's shared.
         (repl-values (shared-repl-values))
         (* (first repl-values))
         (** (second repl-values))
         (*** (third repl-values)))
    (unwind-protect
         (with-simple-restart (abort "Abort job ~a." (job-name job))
           (let ((swank:*sldb-quit-restart* (find-restart 'abort)))
             (swank/backend:call-with-debugger-hook
              #'swank:swank-debugger-hook
              (lambda ()
                (multiple-value-setq (state values message)
                  (eval-source (job-source job)))
                (setf values (mapcar #'print-to-string values))))))
      (ignore-errors (finish-output output))
      (setf (job-values job) values
            (job-message job) message
            (job-end-time job) (get-internal-real-time)
            ;; Others only look at the rest if this has changed.
            (job-state job) state)
      (forget-old-jobs))))

(defun eval-source (string)
  "Read and evaluate the forms in STRING, one at a time.
Return :done and the list of values of the last form, or :failed, nil,
and a message."
  (let ((position 0)
        (count 0)
        (values '()))
    (loop
      (multiple-value-bind (form end)
          (handler-case (read-from-string string nil string :start position)
            ((or reader-error end-of-file package-error) (c)
              (return (values :failed nil
                              (read-error-message c string position count)))))
        (when (eq form string)
          (return (if (zerop count)
                      (values :failed nil "There is nothing to evaluate.")
                      (values :done values nil))))
        (setf values (multiple-value-list (eval form))
              position end)
        (incf count)))))

(defun read-error-message (condition string position count)
  (let* ((start (or (position-if-not (lambda (c)
                                       (member c '(#\Space #\Tab #\Newline
                                                   #\Return #\Page)))
                                     string :start position)
                    position))
         (newline (position #\Newline string :end start :from-end t)))
    (format nil "~a~%in the form at line ~d, column ~d. ~
                 ~[Nothing was evaluated.~;The form before it was evaluated.~
                 ~:;The ~:*~d forms before it were evaluated.~]"
            (if (typep condition 'end-of-file)
                "End of input: unbalanced parentheses or quotes"
                (swank::safe-condition-message condition))
            (1+ (count #\Newline string :end start))
            (if newline (- start newline) (1+ start))
            count)))


;;;; Stopped threads

(defparameter *debugger-timeout* 10
  "How many seconds to wait for a stopped thread's cooperation.")

(defun thread-debuggee (thread)
  "Return the innermost debuggee for THREAD, or nil."
  (find thread (list-debuggees) :key #'debuggee.thread))

(defun job-debuggee (job)
  (and (not (finished-p job))
       (job-thread job)
       (thread-debuggee (job-thread job))))

(defun debuggee-name (debuggee)
  (let ((job (find (debuggee.thread debuggee) (list-jobs)
                   :key #'job-thread)))
    (if job
        (job-name job)
        (format nil "d~d" (debuggee.id debuggee)))))

(defun parse-name (name)
  "Return the kind, :job or :debuggee, and number."
  (let ((id (and (stringp name)
                 (> (length name) 1)
                 (every #'digit-char-p (subseq name 1))
                 (parse-integer name :start 1))))
    (cond ((and id (char-equal (char name 0) #\j)) (values :job id))
          ((and id (char-equal (char name 0) #\d)) (values :debuggee id))
          (t (fail "Not the name of a job or stopped thread: ~a" name)))))

(defun find-job (name)
  (multiple-value-bind (kind id) (parse-name name)
    (or (and (eq kind :job)
             (find id (list-jobs) :key #'job-id))
        (fail "There is no job ~a." name))))

(defun find-stopped (name stop)
  "Return the debuggee and, if there is one, the job named by NAME.
STOP, if non-nil, is the number of the stop that the client knows."
  (multiple-value-bind (kind id) (parse-name name)
    (let* ((job (and (eq kind :job) (find-job name)))
           (debuggee (if job
                         (job-debuggee job)
                         (swank:find-debuggee id))))
      (unless debuggee
        (fail "~a isn't stopped~@[; its state is ~(~a~)~]."
              name (and job (job-state job))))
      (let ((innermost (thread-debuggee (debuggee.thread debuggee))))
        (unless (or (null innermost) (eq innermost debuggee))
          (fail "~a is waiting for a nested debugger, ~a."
                name (debuggee-name innermost))))
      (when (and stop (/= stop (debuggee.id debuggee)))
        (fail "~a has moved on: it's at stop ~d now, not ~d."
              name (debuggee.id debuggee) stop))
      (values debuggee job))))

(defun check-owner (debuggee take-over)
  "Don't resume a thread that the user is debugging in Emacs.
TAKE-OVER should be the number of the stop if the user permits it."
  (when (and (debuggee-owner debuggee)
             (not (eql take-over (debuggee.id debuggee))))
    (fail "~a is open in the user's Emacs. Nothing was changed.~@
           Ask the user first. If they agree, repeat the request with ~
           --take-over ~d."
          (debuggee-name debuggee) (debuggee.id debuggee))))

(defun call-debuggee (debuggee function)
  "Like CALL-IN-DEBUGGER but return FUNCTION's values.
Return :EXITED if FUNCTION resumed the thread."
  (let ((name (debuggee-name debuggee)))
    (multiple-value-bind (state value)
        (call-in-debugger debuggee function :timeout *debugger-timeout*)
      (ecase state
        (:ok (values-list value))
        (:exited :exited)
        (:error (fail "~a~%   [Condition of type ~a]"
                      (swank::safe-condition-message value)
                      (type-string value)))
        (:gone (fail "~a has just been resumed by someone else." name))
        (:cancelled (fail "~a is busy; try again later." name))
        (:running (fail "~a is still working on this; it can't be cancelled."
                        name))))))

(defun find-frame (n)
  "Signal an error unless frame N exists.  For use in the debugger."
  (unless (and (integerp n) (<= 0 n)
               ;; Some backends signal an error.
               (ignore-errors (swank:backtrace n (1+ n))))
    (fail "There is no frame ~a." n)))

(defun stop-plist (start end)
  "Describe the current stop.  For use in the debugger."
  (list :condition (swank::safe-condition-message
                    swank::*swank-debugger-condition*)
        :condition-type (type-string swank::*swank-debugger-condition*)
        :restarts (swank::format-restarts-for-emacs)
        :frames (loop for (n string) in (swank:backtrace start end)
                      collect (list n string))))

(defun debuggee-plist (debuggee &key (start 0) (end 5))
  (list* :stop (debuggee.id debuggee)
         :level (debuggee.level debuggee)
         :thread (thread-name (debuggee.thread debuggee))
         :in-emacs (and (debuggee-owner debuggee) t)
         (multiple-value-bind (state value)
             (call-in-debugger debuggee (lambda () (stop-plist start end))
                               :timeout *debugger-timeout*)
           (case state
             (:ok (first value))
             (t (list :unavailable state))))))

(defun job-plist (job &key limit (details t))
  (let* ((state (job-state job))
         (debuggee (job-debuggee job)))
    (append
     (list :job (job-name job)
           :state (if debuggee :stopped state)
           :seconds (float (/ (- (or (job-end-time job)
                                     (get-internal-real-time))
                                 (job-start-time job))
                              internal-time-units-per-second)
                           1d0))
     (cond ((not details)
            (list :source (truncated (job-source job) 80)
                  :stop (and debuggee (debuggee.id debuggee))))
           (t
            (append
             (output-plist (job-output job) :limit limit)
             (ecase state
               (:running (and debuggee (debuggee-plist debuggee)))
               (:done
                (list :values (loop for value in (job-values job)
                                    collect (truncated value limit))
                      :values-total (loop for value in (job-values job)
                                          sum (length value))))
               (:failed (list :message (job-message job)))
               (:aborted '()))))))))

(defun other-stops (name)
  "Describe all stopped threads, except for the one called NAME."
  (let ((seen '()))
    (loop for debuggee in (list-debuggees)
          for thread = (debuggee.thread debuggee)
          for other = (debuggee-name debuggee)
          unless (or (member thread seen) (equal other name))
            collect (list :name other
                          :stop (debuggee.id debuggee)
                          :thread (thread-name thread)
                          :in-emacs (and (debuggee-owner debuggee) t)
                          :condition-type (type-string
                                           (debuggee.condition debuggee)))
          do (push thread seen))))


;;;; Waiting

(defun wait-until (predicate seconds)
  "Wait up to SECONDS for PREDICATE to become true.  Return its value."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop for delay = 1/1000 then (min 1/20 (* delay 3/2))
          for result = (funcall predicate)
          when (or result (>= (get-internal-real-time) deadline))
            return result
          do (sleep delay))))

(defun wait-for-job (job seconds &optional old-stop)
  "Wait until JOB is finished or stopped.
OLD-STOP is the number of a stop that doesn't count, because the thread
is about to leave it."
  (wait-until (lambda ()
                (or (finished-p job)
                    (let ((debuggee (job-debuggee job)))
                      (and debuggee
                           (not (eql old-stop (debuggee.id debuggee)))
                           ;; The user will do something about it.
                           (not (debuggee-owner debuggee))))
                    ;; Killed before it could do anything.
                    (and (job-thread job)
                         (not (thread-alive-p (job-thread job))))))
              (or seconds 0)))

(defun resumed (debuggee job wait limit)
  "Return the reply after DEBUGGEE was resumed."
  ;; Transfer of control may also have ended in the same debugger loop.
  (multiple-value-bind (state)
      (call-in-debugger debuggee (constantly t) :timeout *debugger-timeout*)
    (when job
      (wait-for-job job wait (and (not (eq state :ok))
                                  (debuggee.id debuggee))))
    (cond (job (job-plist job :limit limit))
          (t (list :name (format nil "d~d" (debuggee.id debuggee))
                   :state (if (eq state :ok) :stopped :resumed))))))


;;;; Operations

(defvar *operations* (make-hash-table)
  "Maps keywords to functions that return a plist.")

(defmacro define-operation (name (&rest args) &body body)
  `(setf (gethash ,name *operations*)
         (lambda (&key ,@args) ,@body)))

(defun parse-package (name)
  (cond ((null name) (find-package :cl-user))
        ((find-package name))
        ((find-package (string-upcase name)))
        (t (fail "There is no package named ~a." name))))

(define-operation :info ()
  (session-plist *session*))

(define-operation :eval (source package wait limit)
  (check-type source string)
  (let* ((package (parse-package package))
         (job (start-job source package
                         (swank::guess-buffer-readtable
                          (package-name package)))))
    (wait-for-job job wait)
    (job-plist job :limit limit)))

(define-operation :jobs ()
  (list :jobs (loop for job in (list-jobs)
                    collect (job-plist job :details nil))))

(define-operation :wait (name wait limit)
  (multiple-value-bind (kind id) (parse-name name)
    (cond ((eq kind :job)
           (let ((job (find-job name)))
             (wait-for-job job wait)
             (job-plist job :limit limit)))
          (t
           ;; Wait for the user, if the thread is open in Emacs.
           (flet ((debuggee () (swank:find-debuggee id)))
             (wait-until (lambda ()
                           (let ((debuggee (debuggee)))
                             (not (and debuggee (debuggee-owner debuggee)))))
                         (or wait 0))
             (let ((debuggee (debuggee)))
               (list* :name name
                      (if debuggee
                          (list* :state :stopped (debuggee-plist debuggee))
                          (list :state :resumed)))))))))

(defun hand-over (debuggee connection note)
  "Open DEBUGGEE in Emacs and return the new debuggee."
  (let ((name (debuggee-name debuggee))
        (thread (debuggee.thread debuggee)))
    (when (debuggee-owner debuggee)
      (fail "~a is already open in Emacs." name))
    (unless (eq :exited (swank:hand-over-debuggee
                         debuggee connection
                         :note note :timeout *debugger-timeout*))
      (fail "~a is busy; try again later." name))
    (or (wait-until (lambda ()
                      (let ((new (thread-debuggee thread)))
                        (and new (not (eq new debuggee)) new)))
                    *debugger-timeout*)
        (fail "~a was resumed." name))))

(defun user-connection ()
  "Return the connection to the user's Emacs."
  (or (swank::default-connection)
      (fail "The user's Emacs isn't connected to this Lisp. Ask them to use~%  ~
             M-x slime-connect-session RET ~a RET~%~
             and then repeat this command."
            (getf *session* :name))))

(define-operation :handoff (name stop message)
  (let ((debuggee (find-stopped name stop))
        (connection (user-connection)))
    (let ((new (hand-over debuggee connection
                          (format nil "[swank-cli] ~a"
                                  (or message "Please have a look at this.")))))
      (list :name (debuggee-name new)
            :stop (debuggee.id new)))))

;;; The contrib slime-cli implements these in Emacs, which also checks
;;; that the user has shared the REPL.

(defparameter *emacs-timeout* 10
  "Wait this many seconds for an answer from Emacs.")

(defun call-emacs (function &rest args)
  "Call FUNCTION, a string, in the user's Emacs and return its value.
This is like SWANK:ED-RPC, but doesn't wait forever."
  (let ((connection (user-connection))
        (tag (swank::make-tag)))
    (destructuring-bind (&optional (status :timeout) &rest values)
        (swank::with-connection (connection)
          (swank::send-to-emacs
           `(:ed-rpc ,(swank::current-thread-id) ,tag ,function ,@args))
          (third (wait-until (lambda ()
                               (values (swank::wait-for-event
                                        `(:emacs-return ,tag result) t)))
                             *emacs-timeout*)))
      (case status
        (:ok (first values))
        (:timeout (fail "The user's Emacs doesn't answer."))
        (:ed-rpc-forbidden
         (fail "The user's Emacs can't do that. Ask them to enable the ~
                contrib slime-cli, or a newer version of it."))
        (t (fail "Error in the user's Emacs:~{ ~a~}" values))))))

(defun check-repl (state)
  "Signal an error if the REPL can't be used."
  (case state
    (:not-shared
     (fail "The user hasn't shared a REPL. Ask them to use this command in ~
            the REPL, if they want to:~%  M-x slime-cli-share"))
    (:typing
     (fail "The user is typing something else. Try again later, or show them ~
            the form in another way."))
    (:busy (fail "The user's REPL is busy; try again later."))
    (:reading
     (fail "The user's REPL is waiting for input of the program; try again ~
            later."))
    (t state)))

(define-operation :read-repl ((last 5) limit)
  (check-type last (integer 0))
  (let ((reply (call-emacs "slime-cli-read-repl" last limit)))
    (when (eq (getf reply :state) :not-shared)
      (check-repl :not-shared))
    reply))

(define-operation :propose (source message)
  (check-type source string)
  (list :state (check-repl
                (call-emacs "slime-cli-propose-input" source message))))

(define-operation :output (name start limit)
  (output-plist (job-output (find-job name)) :start start :limit limit))

(define-operation :values (name)
  (let ((job (find-job name)))
    (list :values (job-values job))))

(define-operation :backtrace (name stop (start 0) (end 20))
  (list* :name name
         (debuggee-plist (find-stopped name stop) :start start :end end)))

(define-operation :frame (name stop (frame 0))
  (call-debuggee
   (find-stopped name stop)
   (lambda ()
     (find-frame frame)
     (list :frame frame
           :call (second (first (swank:backtrace frame (1+ frame))))
           :package (swank:frame-package-name frame)
           :locals (loop for local in (swank::frame-locals-for-emacs frame)
                         collect (list (getf local :name)
                                       (getf local :value)))
           :location (location-plist (swank:frame-source-location frame))))))

(defun read-one-form (source)
  (let ((position 0) (forms '()))
    (loop
      (multiple-value-bind (form end)
          (read-from-string source nil source :start position)
        (when (eq form source)
          (return))
        (push form forms)
        (setf position end)))
    (case (length forms)
      (0 (fail "There is nothing to evaluate."))
      (1 (first forms))
      (t `(progn ,@(nreverse forms))))))

(define-operation :eval-in-frame (name stop (frame 0) source package limit)
  (check-type source string)
  (let* ((output (make-string-output-stream))
         (debuggee (find-stopped name stop))
         (result
           (call-debuggee
            debuggee
            (lambda ()
              (find-frame frame)
              (let* ((*standard-output* output)
                     (*error-output* output)
                     (*trace-output* output)
                     (*package* (cond (package (parse-package package))
                                      ((swank/backend:frame-package frame))
                                      (t *package*)))
                     (form (read-one-form source)))
                (loop for value in (multiple-value-list
                                    (swank/backend:eval-in-frame
                                     (swank::wrap-sldb-vars form) frame))
                      collect (print-to-string value)))))))
    (append (if (eq result :exited)
                (list :name name :state :resumed)
                (list :values (loop for value in result
                                    collect (truncated value limit))
                      :values-total (reduce #'+ result :key #'length)))
            (let ((string (get-output-stream-string output)))
              (list :output (truncated string limit)
                    :output-start 0
                    :output-total (length string))))))

(defun find-nth-restart (restart)
  "RESTART is an index or name.  For use in the debugger."
  (or (typecase restart
        (integer (and (not (minusp restart))
                      (nth restart swank::*sldb-restarts*)))
        (string (find restart swank::*sldb-restarts*
                      :test #'string-equal
                      :key (lambda (r) (string (restart-name r))))))
      (fail "There is no restart ~a." restart)))

(define-operation :restart (name stop take-over restart arguments package
                                 wait limit)
  (multiple-value-bind (debuggee job) (find-stopped name stop)
    (check-owner debuggee take-over)
    (let ((result
            (call-debuggee
             debuggee
             (lambda ()
               (let* ((*package* (if package (parse-package package) *package*))
                      (restart (find-nth-restart restart))
                      (arguments (loop for source in arguments
                                       collect (eval (read-one-form source)))))
                 ;; Some Lisps would unwind before noticing the problem.
                 (when (and (null arguments)
                            (member (restart-name restart)
                                    '(use-value store-value)))
                   (fail "Restart ~a needs a value." (restart-name restart)))
                 (if arguments
                     (apply #'invoke-restart restart arguments)
                     (handler-case (invoke-restart-interactively restart)
                       (end-of-file ()
                         (fail "Restart ~a needs a value."
                               (restart-name restart))))))))))
      (unless (eq result :exited)
        (fail "The restart returned without resuming ~a." name))
      (resumed debuggee job wait limit))))

(define-operation :return-from-frame (name stop take-over (frame 0) source
                                           package wait limit)
  (check-type source string)
  (multiple-value-bind (debuggee job) (find-stopped name stop)
    (check-owner debuggee take-over)
    (let ((result (call-debuggee
                   debuggee
                   (lambda ()
                     (find-frame frame)
                     (let ((*package* (cond (package (parse-package package))
                                            ((swank/backend:frame-package frame))
                                            (t *package*))))
                       (swank/backend:return-from-frame
                        frame (read-one-form source)))))))
      (unless (eq result :exited)
        (fail "Can't return from frame ~d: ~a" frame result))
      (resumed debuggee job wait limit))))

(define-operation :interrupt (name wait limit)
  (let ((job (find-job name)))
    (when (or (finished-p job) (job-debuggee job))
      (fail "~a isn't running." name))
    (swank::queue-thread-interrupt (job-thread job)
                                   (lambda ()
                                     (swank:simple-break "Interrupted")))
    (wait-for-job job wait)
    (job-plist job :limit limit)))

(define-operation :abort (name stop take-over wait limit)
  (let ((job (and (eq (parse-name name) :job) (find-job name))))
    (cond ((and job (finished-p job))
           (fail "~a is already finished." name))
          ((and job (not (job-debuggee job)))
           (swank::queue-thread-interrupt (job-thread job)
                                          #'swank:throw-to-toplevel)
           (wait-for-job job wait)
           (job-plist job :limit limit))
          (t
           (let ((debuggee (find-stopped name stop)))
             (check-owner debuggee take-over)
             (let ((result (call-debuggee debuggee #'swank:throw-to-toplevel)))
               (unless (eq result :exited)
                 (fail "Can't abort ~a: ~a" name result)))
             (resumed debuggee job wait limit))))))

(define-operation :quit ()
  (unless (getf *session* :can-quit)
    (fail "This Lisp wasn't started by swank-cli, so it won't quit."))
  (spawn (lambda ()
           (sleep 1/2)                  ; Let the reply get through.
           (delete-session-file)
           (swank/backend:quit-lisp))
         :name "swank-cli quit")
  (list :state :quitting))


;;;; For Emacs

(defun share-debugger ()
  "Let swank-cli use the debugger that is calling this.
Return what a client needs to know to find it."
  (let ((session (serve))
        (debuggee (thread-debuggee (current-thread))))
    (list :id (getf session :id)
          :session (getf session :name)
          :thread (and debuggee (debuggee-name debuggee)))))

(defun stopped-threads ()
  "Return a list of (NAME DESCRIPTION) for threads that aren't open in Emacs."
  (loop for plist in (other-stops nil)
        unless (getf plist :in-emacs)
          collect (list (getf plist :name)
                        (format nil "~a ~a" (getf plist :thread)
                                (getf plist :condition-type)))))

(defun debug-in-emacs (name)
  "Open the thread called NAME in the Emacs that is calling this."
  (hand-over (find-stopped name nil) swank::*emacs-connection* nil)
  t)


(defun share-repl (flag)
  "Let jobs use the values of the REPL in the Emacs that is calling this.
If FLAG is false, don't let them.  Emacs itself decides about the text."
  (cond (flag
         (setf *shared-repl* swank::*emacs-connection*))
        ((eq *shared-repl* swank::*emacs-connection*)
         (setf *shared-repl* nil)))
  (and flag t))


;;;; Loading applications

(defun load-file (name)
  "Load the file with the native NAME."
  (load (swank/backend:filename-to-pathname name)))

(defun load-system (name)
  "Load the system NAME with Quicklisp, if it's available, or ASDF."
  (cond ((find-package :ql)
         (funcall (read-from-string "ql:quickload") name))
        (t
         (require-asdf)
         (funcall (read-from-string "asdf:load-system") name))))

(defun require-asdf ()
  (unless (find-package :asdf)
    ;; CLISP's compiler would try to load a constant module.
    (let ((module "asdf"))
      (declare (notinline require))
      (funcall 'require module))))

(defun add-source-registry (&rest entries)
  "Let ASDF search for systems in ENTRIES before other places.
Each entry is (:TREE DIRECTORY), which includes subdirectories, or
\(:DIRECTORY DIRECTORY).  DIRECTORY is a native name.  The existing
configuration remains in effect."
  (require-asdf)
  (let* ((initialize (read-from-string "asdf:initialize-source-registry"))
         ;; This is in different packages, depending on ASDF's version.
         (parameter (find-symbol "*SOURCE-REGISTRY-PARAMETER*"
                                 (symbol-package initialize)))
         (old (and parameter (boundp parameter) (symbol-value parameter)))
         (old (if (stringp old)
                  (funcall (find-symbol "PARSE-SOURCE-REGISTRY-STRING"
                                        (symbol-package initialize))
                           old)
                  old)))
    (funcall initialize
             `(:source-registry
               ,@(loop for (kind name) in entries
                       collect (list kind (existing-directory name)))
               ,@(if (and (consp old) (eq (first old) :source-registry))
                     (rest old)
                     '(:inherit-configuration)))))
  (values))

(defun existing-directory (name)
  (let ((pathname (swank/backend:filename-to-pathname
                   (format nil "~a/" (string-right-trim "/" name)))))
    (or (ignore-errors (probe-file pathname))
        (error "There is no directory ~a." name))))


;;;; Source locations

(defun location-plist (location)
  "Convert LOCATION, in the format for Emacs, or return nil."
  (when (eq (first location) :location)
    (let ((file (location-file location))
          (snippet (location-snippet location)))
      (multiple-value-bind (text offset) (location-text location)
        (append (and file
                     (list :file file
                           :line (and offset
                                      (1+ (count #\Newline text :end offset)))))
                (and snippet
                     (list :snippet (truncated snippet 200))))))))

(defun location-file (location)
  (let ((buffer (second location)))
    (case (first buffer)
      (:file (second buffer))
      (:buffer-and-file (third buffer)))))

(defun location-snippet (location)
  "Find the hint :SNIPPET.  Backends don't agree on the format."
  (or (second (find :snippet (cddr location)
                    :key (lambda (x) (and (consp x) (first x)))))
      (ignore-errors (getf (fourth location) :snippet))))

(defun location-text (location)
  "Return the text of LOCATION's file and the offset into it, or nil."
  (let ((file (location-file location))
        (position (third location)))
    (when file
      (ignore-errors
       (let* ((octets (file-octets file))
              (text (decode octets)))
         (case (first position)
           ;; Octets, starting with 1.
           (:position
            (let ((end (min (max 0 (1- (second position))) (length octets))))
              (values text (length (decode (subseq octets 0 end))))))
           ;; Characters.
           (:offset
            (values text (min (+ (1- (second position)) (third position))
                              (length text))))))))))

(defun file-octets (name)
  (with-open-file (stream (swank/backend:filename-to-pathname name)
                          :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream)
                              :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun decode (octets)
  "Return OCTETS as a string without carriage returns before newlines."
  (let ((string (swank/backend:utf8-to-string octets)))
    (if (search '(#\Return #\Newline) string)
        (with-output-to-string (out)
          (loop for i from 0 below (length string)
                for char = (char string i)
                unless (and (char= char #\Return)
                            (< (1+ i) (length string))
                            (char= (char string (1+ i)) #\Newline))
                  do (write-char char out)))
        string)))

(defun format-location (location)
  "Return LOCATION as FILE:LINE, or an explanation why there is none."
  (let ((plist (location-plist location)))
    (cond ((getf plist :file)
           (format nil "~a~@[:~d~]" (getf plist :file) (getf plist :line)))
          ((eq (first location) :error)
           (second location))
          (t "location unknown"))))

(defun location-definition (location)
  "Return the source code of the form at LOCATION, or nil."
  (multiple-value-bind (text offset) (location-text location)
    (or (and offset
             (ignore-errors
              (let ((*read-suppress* t)
                    (*readtable* (copy-readtable nil))
                    (start (position #\( text :start offset)))
                (subseq text start
                        (nth-value 1 (read-from-string text t nil
                                                       :start start))))))
        (location-snippet location))))


;;;; Compiling files

(defun compile-and-load (name &key debug (load t) notes)
  "Compile the file with the native NAME and print what the compiler says.
If there's no failure, load the result, unless LOAD is false.  If DEBUG
is true, preserve as much as possible for the debugger.  If NOTES is
true, print less important remarks, too.  Return true if everything
worked."
  (let* ((log (make-string-output-stream))
         (result
           (let ((swank::*buffer-package* *package*)
                 (swank::*buffer-readtable* *readtable*)
                 ;; We only want this if there's nothing better.
                 (*standard-output* log)
                 (*error-output* log))
             (handler-bind ((error
                              (lambda (c)
                                ;; There's nothing to debug if the syntax
                                ;; is wrong.
                                (when (or (typep c '(or reader-error
                                                     end-of-file))
                                          (undeleted-output-p c))
                                  (let ((restart (find-restart 'abort c)))
                                    (when restart
                                      (invoke-restart restart)))))))
               (swank:compile-file-for-emacs
                name nil
                :fasl-directory (compiled-directory name)
                :policy (and debug '((debug . 3)))))))
         (messages (swank::compilation-result-notes result))
         (success (swank::compilation-result-successp result))
         (fasl (swank::compilation-result-faslfile result))
         (counts '()))
    (dolist (message messages)
      (destructuring-bind (&key ((:message text)) severity location
                           &allow-other-keys)
          message
        (incf (getf counts severity 0))
        (when (or notes (member severity '(:error :read-error :warning
                                           :style-warning)))
          (format t "~a: ~(~a~): ~a~%" (format-location location) severity
                  (indent-lines (string-trim '(#\Newline #\Space) text))))))
    (when (and (not success) (null messages))
      (write-string (get-output-stream-string log)))
    (format t "~&~:[failed~;compiled~]~:[~;, not loaded~]~
               ~{; ~d ~(~a~)~:*~:*~[s~;~:;s~]~*~}~@[~a~]~%"
            success (not (and success load))
            (loop for (severity count) on counts by #'cddr
                  append (list count severity))
            (and (not notes)
                 (set-difference (loop for (severity) on counts by #'cddr
                                       collect severity)
                                 '(:error :read-error :warning :style-warning))
                 " [--notes shows all]"))
    (cond ((and success load)
           (load (swank/backend:filename-to-pathname fasl)))
          ((and fasl load (probe-file (swank/backend:filename-to-pathname
                                       fasl)))
           (format t "to load it anyway: (swank-cli:load-file ~s)~%" fasl)))
    success))

(defun undeleted-output-p (condition)
  "On Windows, SBCL can fail to delete the output of a failed compilation."
  (declare (ignorable condition))
  #+(and sbcl win32)
  (and (typep condition 'file-error)
       (search "Couldn't remove" (princ-to-string condition))
       (equal (pathname-type (file-error-pathname condition))
              (pathname-type (compile-file-pathname "x")))))

(defun indent-lines (string)
  (with-output-to-string (out)
    (loop for char across string
          do (write-char char out)
             (when (char= char #\Newline)
               (write-string "    " out)))))

(defun compiled-directory (name)
  "Return where to put the compiled version of the source file NAME.
Don't litter the source directory."
  (let* ((lisp (format nil "~a-~a" (lisp-implementation-type)
                       (lisp-implementation-version)))
         (directory (format nil "~a~a/~a"
                            (native-name
                             (merge-pathnames
                              (make-pathname :directory '(:relative ".slime" "cli"
                                                          "compiled"))
                              (user-homedir-pathname)))
                            (substitute-if-not
                             #\_ (lambda (c) (or (alphanumericp c) (find c ".-")))
                             lisp)
                            (string-left-trim
                             "/" (remove #\: (substitute #\/ #\\ name)))))
         (directory (subseq directory 0 (1+ (position #\/ directory
                                                      :from-end t)))))
    (ensure-directories-exist (swank/backend:filename-to-pathname directory))
    directory))

(define-operation :compile (file debug no-load notes wait limit)
  (check-type file string)
  (let* ((package (find-package :cl-user))
         (source (with-standard-io-syntax
                   (let ((*print-readably* nil)
                         (*print-case* :downcase)
                         (*package* package))
                     (prin1-to-string
                      `(compile-and-load ,file
                                         ,@(and debug '(:debug t))
                                         ,@(and no-load '(:load nil))
                                         ,@(and notes '(:notes t)))))))
         (job (start-job source package (copy-readtable nil))))
    (wait-for-job job wait)
    (job-plist job :limit limit)))


;;;; Looking things up

(defmacro with-query ((package) &body body)
  "Execute BODY in PACKAGE and return its output as plist."
  `(let* ((*package* (parse-package ,package))
          (swank::*buffer-package* *package*)
          (swank::*buffer-readtable* (swank::guess-buffer-readtable
                                      (package-name *package*))))
     (list :text (truncated (with-output-to-string (*standard-output*)
                              ,@body)
                            *max-printed-length*))))

(define-operation :describe (symbol package)
  (with-query (package)
    (write-string (swank:describe-symbol symbol))))

(define-operation :apropos (string package external)
  (with-query (nil)
    (let ((matches (swank:apropos-list-for-emacs
                    string external nil
                    (and package (package-name (parse-package package))))))
      (dolist (match matches)
        (destructuring-bind (&key designator &allow-other-keys) match
          (format t "~a~%" designator)
          (loop for (kind documentation) on match by #'cddr
                unless (eq kind :designator)
                  do (format t "  ~(~a~)~@[: ~a~]~%" kind
                             (and (stringp documentation) documentation)))))
      (unless matches
        (format t "Nothing found.~%")))))

(define-operation :xref (type name package)
  (with-query (package)
    ;; Don't let a typo look like an unused function.
    (unless (nth-value 1 (swank::parse-symbol name))
      (unless (find #\( name)
        (fail "There is no symbol ~a in package ~a." name
              (package-name *package*))))
    (let ((xrefs (swank:xref type name)))
      (cond ((eq xrefs :not-implemented)
             (fail "This Lisp can't tell."))
            ((null xrefs)
             (format t "None known.~%"))
            (t
             (loop for (name location) in xrefs
                   do (format t "~a  ~a~%" name (format-location location))))))))

(define-operation :source (name package)
  (with-query (package)
    (let ((definitions (swank:find-definitions-for-emacs name)))
      (unless definitions
        (fail "There are no definitions of ~a in package ~a." name
              (package-name *package*)))
      (loop for (name location) in definitions
            do (format t "~a  ~a~%~@[~a~%~]~%" name (format-location location)
                       (location-definition location))))))


;;;; Requests

(defun handle-client (stream)
  "Serve the single request of an authenticated client."
  (let ((reply (handler-case (handle-request (read-request stream))
                 (request-error (c)
                   (list :error (princ-to-string c)))
                 (serious-condition (c)
                   (list :error (format nil "~a~%   [Condition of type ~a]"
                                        (swank::safe-condition-message c)
                                        (type-string c)))))))
    (swank/rpc:write-message reply swank::*swank-io-package* stream)))

(defun read-request (stream)
  (let ((packet (swank/rpc:read-packet stream)))
    (with-standard-io-syntax
      (let ((*read-eval* nil)
            (*package* swank::*swank-io-package*))
        (read-from-string packet)))))

(defun handle-request (request)
  (destructuring-bind (operation &rest args) request
    (let ((function (gethash operation *operations*)))
      (unless function
        (fail "Unknown operation: ~s" operation))
      (let ((plist (apply function args)))
        `(:ok ,@plist
              :others ,(other-stops (or (getf plist :job)
                                        (getf args :name))))))))


;;;; Sessions

(defvar *sessions-directory* nil
  "Each running session has a file in this directory.
The files contain secrets, so only their owner may have access.
The default, nil, means ~/.slime/cli/sessions/.")

(defun sessions-directory ()
  ;; Don't compute this in advance: a saved core can have another user.
  (or *sessions-directory*
      (merge-pathnames (make-pathname :directory '(:relative ".slime" "cli"
                                                   "sessions"))
                       (user-homedir-pathname))))

(defvar *process* nil
  "The PID of the process that the session and jobs belong to.")

(defun forget-other-process ()
  "Clean up if we were started from a core that was saved after SERVE."
  (unless (eql *process* (swank/backend:getpid))
    (setf *process* (swank/backend:getpid)
          *session* nil
          *jobs* '()
          *job-counter* 0)))

#+sbcl
(defun forget-process ()
  "Called at startup, as the PID could be the same by chance."
  (setf *process* nil
        *session* nil))

(defun session-plist (session)
  "Return the parts of SESSION that aren't secret."
  (loop for (key value) on session by #'cddr
        unless (member key '(:secret :file))
          append (list key value)))

(defun random-hex-string (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce (random-octets octets) 'list)))

(defun random-octets (count)
  "Return a sequence of COUNT unpredictable octets."
  #+miser
  (miser-sys:os-random-bytes count)
  #+(and sbcl win32)
  ;; Seeded by the operating system.
  (let ((state (sb-ext:seed-random-state t)))
    (loop repeat count collect (random 256 state)))
  #-(or miser (and sbcl win32))
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (with-open-file (stream "/dev/urandom" :element-type '(unsigned-byte 8))
      (unless (= (read-sequence octets stream) count)
        (error "Not enough random data")))
    octets))

(defun restrict-access (pathname mode)
  "Set the Unix permissions of PATHNAME to MODE, an octal string.
On Windows, files in the home directory are private by default."
  (declare (ignorable pathname mode))
  #+(and sbcl (not win32))
  (sb-posix:chmod (sb-ext:native-namestring pathname)
                  (parse-integer mode :radix 8))
  #+(and miser (not windows))
  (let* ((file (string-right-trim "/" (miser-sys:native-namestring pathname)))
         (process (miser-sys:run-program (list "chmod" mode file)))
         (code (miser-sys:process-exit-code process)))
    (unless (eql code 0)
      (error "Can't set the permissions of ~a" file)))
  #-(or sbcl miser)
  (error "Don't know how to protect ~a in this Lisp." pathname))

(defun write-session-file (session)
  (let* ((file (getf session :file))
         (new (make-pathname :type "new" :defaults file)))
    (ensure-directories-exist file)
    ;; This protects the files in it from the start.
    (restrict-access (make-pathname :name nil :type nil :defaults file) "700")
    (with-open-file (stream new :direction :output
                                :if-exists :supersede
                                :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*package* swank::*swank-io-package*)
              (*print-readably* nil))
          (prin1 (loop for (key value) on session by #'cddr
                       unless (eq key :file)
                         append (list key value))
                 stream)
          (terpri stream))))
    (restrict-access new "600")
    ;; Clients should never see an incomplete file.
    (rename-file new file)))

(defun delete-session-file ()
  (let ((file (getf *session* :file)))
    ;; On Windows, this fails while a client is reading the file.
    (loop for tries from 20 downto 1
          while (and file (probe-file file))
          do (handler-case (delete-file file)
               (file-error (c)
                 (when (= tries 1)
                   (error c))
                 (sleep 0.05))))))

(defun directory-name (directory)
  "Return the last component of DIRECTORY, a string."
  (let* ((directory (string-right-trim "/\\" directory))
         (slash (position-if (lambda (c) (find c "/\\")) directory
                             :from-end t)))
    (if slash (subseq directory (1+ slash)) directory)))

(defun serve (&key name root (other-threads :fallback) can-quit)
  "Make this Lisp available to the swank-cli command.
NAME and ROOT, a directory, help clients to choose a session.  They
default to the current directory and its name.

OTHER-THREADS determines who gets errors in threads that aren't used by
Emacs or swank-cli.  With :FALLBACK, that's Emacs, or if it's not
connected, swank-cli; :ALWAYS means swank-cli.  See
SWANK:*PARK-DEBUGGERS*.

If CAN-QUIT is true, clients may ask this Lisp to quit.

Return a plist that describes the session."
  (check-type other-threads (member :fallback :always))
  (unless (eq (swank/backend:preferred-communication-style) :spawn)
    (error "swank-cli needs a Lisp with threads."))
  (with-lock *lock*
    (forget-other-process)
    (unless *session*
      (let* ((id (random-hex-string 4))
             (secret (random-hex-string 32))
             (root (if root
                       (native-name
                        (truename (if (stringp root)
                                      ;; It could contain wildcard characters.
                                      (swank/backend:filename-to-pathname root)
                                      root)))
                       (native-name (truename *default-pathname-defaults*))))
             (handler (cons "swank-cli" 'handle-client))
             (port (swank:create-server :port 0 :style :spawn :dont-close t
                                        :secret secret)))
        (pushnew handler swank:*client-handlers* :test #'equal)
        (setf *session*
              (list :version protocol-version
                    :id id
                    :name (or name (directory-name root))
                    :root root
                    :pid (swank/backend:getpid)
                    ;; Home directories can be shared between machines.
                    :host (machine-instance)
                    :port port
                    :lisp (format nil "~a ~a" (lisp-implementation-type)
                                  (lisp-implementation-version))
                    :start-time (get-universal-time)
                    :can-quit (and can-quit t)
                    :secret secret
                    :file (make-pathname :name id :type "sexp" :version nil
                                         :defaults (sessions-directory))))
        (handler-bind ((error (lambda (c)
                                (declare (ignore c))
                                (setf *session* nil)
                                (swank:stop-server port))))
          (write-session-file *session*))
        (setf swank:*park-debuggers* other-threads)
        (swank/backend:install-debugger-globally #'swank:swank-debugger-hook)
        (add-exit-hook)))
    (session-plist *session*)))

(defun stop-serving ()
  "Undo the effect of SERVE.  Jobs continue to run."
  (with-lock *lock*
    (when *session*
      (delete-session-file)
      (swank:stop-server (getf *session* :port))
      (setf *session* nil
            swank:*park-debuggers* nil)
      t)))

(defun add-exit-hook ()
  #+sbcl (pushnew 'delete-session-file sb-ext:*exit-hooks*)
  #+sbcl (pushnew 'forget-process sb-ext:*init-hooks*)
  #+miser (pushnew 'delete-session-file miser-sys:*exit-hooks*))

(provide :swank-cli)
