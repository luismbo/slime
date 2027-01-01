;;;; swank-cli-tests.lisp --- Tests for contrib/swank-cli.lisp.
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.
;;;
;;; Usage: see swank-server-tests.lisp

(cl:in-package :cl-user)

(load (merge-pathnames "util.lisp" *load-truename*))
(swank:swank-require :swank-cli)

(in-package :swank-server-tests)

;; Stay away from real sessions.
(setf swank-cli:*sessions-directory*
      (merge-pathnames (make-pathname
                        :directory `(:relative "test-sessions"
                                               ,(princ-to-string
                                                 (swank/backend:getpid))))
                       swank-loader:*fasl-directory*))

(defvar *info* nil)

(defun session-files ()
  (directory (merge-pathnames "*.*" swank-cli:*sessions-directory*)))

(defun read-session ()
  "Do what a client does to find the session."
  (with-open-file (stream (first (session-files)))
    (read stream)))

(defun request (&rest request)
  (let ((session (read-session)))
    (with-client (s (getf session :port)
                    (format nil ":swank-cli ~a" (getf session :secret)))
      (send-packet s (with-standard-io-syntax
                       (let ((*print-readably* nil))
                         (prin1-to-string request))))
      (with-standard-io-syntax
        (read-from-string (swank/rpc:read-packet s))))))

(defun get-ok (reply &rest keys)
  "Return the values for KEYS in REPLY."
  (unless (eq (first reply) :ok)
    (error "Unexpected reply: ~s" reply))
  (loop for key in keys collect (getf (rest reply) key)))

(defun ev (source &rest args)
  ;; The first one counts if there are duplicate keys.
  (apply #'request :eval :source source
         (append args '(:wait 5 :package "SWANK-SERVER-TESTS"))))

(defun failed-p (reply &optional (text ""))
  (and (eq (first reply) :error)
       (search text (second reply))))

(defun name (reply) (first (get-ok reply :job)))

(defmacro deftest-cli (name () &body body)
  `(deftest ,name ()
     (swank-cli:serve :name "test")
     (unwind-protect (progn ,@body)
       (dolist (d (swank:list-debuggees))
         (swank:call-in-debugger d #'swank:throw-to-toplevel :timeout 5))
       (check (no-debuggees-p))
       (handler-bind ((warning #'muffle-warning))
         (swank-cli:stop-serving)))))

(defun no-debuggees-p ()
  (wait-until (lambda () (null (swank:list-debuggees)))))

(defun buggy (x)
  (declare (optimize (debug 3) (speed 0)))
  (let ((y (* x 2)))
    (1+ (restart-case (error "bad ~a" y)
          (use-value (v) v)))))
(compile 'buggy)

(defun frame-of-buggy (reply)
  (first (find-if (lambda (frame) (search "BUGGY" (second frame)))
                  (first (get-ok reply :frames)))))


;;;; Sessions

(deftest-cli session-file ()
  (check (= 1 (length (session-files))))
  (let ((session (read-session)))
    (check (equal "test" (getf session :name)))
    (check (eql (swank/backend:getpid) (getf session :pid)))
    (check (= 64 (length (getf session :secret))))
    #+unix
    (flet ((mode (pathname)
             (let ((file (string-right-trim "/" (swank/backend:pathname-to-filename pathname))))
               (string-trim '(#\Newline)
                            #+sbcl (with-output-to-string (s)
                                     (sb-ext:run-program "stat" (list "-c" "%a" file)
                                                         :search t :output s))
                            #+miser (with-output-to-string (s)
                                      (miser-sys:run-program (list "stat" "-c" "%a" file)
                                                             :output s))))))
      (check (equal "600" (mode (first (session-files)))))
      (check (equal "700" (mode swank-cli:*sessions-directory*)))))
  ;; Serving twice doesn't start another session.
  (let ((port (getf (read-session) :port)))
    (check (eql port (getf (swank-cli:serve) :port))))
  (let ((info (request :info)))
    (check (equal '("test" nil nil) (get-ok info :name :secret :file))))
  (check (failed-p (request :quit) "wasn't started by swank-cli")))

(deftest stop-serving-removes-session ()
  (let ((port (getf (swank-cli:serve) :port)))
    (check (swank-cli:stop-serving))
    (check (null (session-files)))
    ;; The listener may need a moment to notice.
    (check (wait-until (lambda ()
                         (nth-value 1 (ignore-errors
                                       (close (connect port)))))))))

(deftest-cli bad-requests ()
  (check (failed-p (request :nonsense) "Unknown operation"))
  (check (failed-p (request :eval)))
  (check (failed-p (request :wait :name "j999") "no job"))
  (check (failed-p (request :wait :name "bogus") "Not the name"))
  (check (failed-p (request :eval :source "1" :package "NO-SUCH") "no package"))
  (check (equal '(:done) (get-ok (ev "1") :state))))


;;;; Evaluation

(deftest-cli evaluation ()
  (check (equal '(:done ("3")) (get-ok (ev "(+ 1 2)") :state :values)))
  (check (equal '(("1" "\"two\"")) (get-ok (ev "(values 1 \"two\")") :values)))
  (check (equal '(nil "hi é") (get-ok (ev "(write-string \"hi é\") (values)")
                                      :values :output)))
  (check (equal '("e") (get-ok (ev "(write-string \"e\" *error-output*)") :output)))
  ;; Forms are read after the previous ones have been evaluated.
  (check (equal '(("42"))
                (get-ok (ev "(defpackage :swank-cli-tmp (:use :cl))
                             (in-package :swank-cli-tmp)
                             (defvar foo 42)
                             swank-cli-tmp::foo")
                        :values)))
  (delete-package :swank-cli-tmp)
  ;; There's no input to wait for.
  (check (equal '(:done ("NIL")) (get-ok (ev "(values (read-line nil nil))")
                                         :state :values))))

(deftest-cli read-errors ()
  (destructuring-bind (state message)
      (get-ok (ev (format nil "(setq *info* 1)~%~%  (list 1")) :state :message)
    (check (eq state :failed))
    (check (search "line 3, column 3" message))
    (check (search "The form before it was evaluated" message))
    (check (eql *info* 1)))
  (check (equal '(:failed) (get-ok (ev "(no-such-package:foo)") :state)))
  (check (equal '(:failed) (get-ok (ev " ; nothing") :state)))
  (check (equal '(:failed) (get-ok (ev ")") :state))))

(deftest-cli long-output ()
  (let ((reply (ev "(dotimes (i 1000) (format t \"~4,'0d \" i))
                    (make-string 1000 :initial-element #\\x)"
                   :limit 10)))
    (check (equal '("0998 0999 " 4990 5000)
                  (get-ok reply :output :output-start :output-total)))
    (check (equal '(("\"xxxxxxxxx") 1002) (get-ok reply :values :values-total)))
    (check (equal '("0001 ")
                  (get-ok (request :output :name (name reply) :start 5 :limit 5)
                          :output)))
    (check (= 1002 (length (first (first (get-ok (request :values :name (name reply))
                                                 :values)))))))
  ;; Circular structure doesn't take forever.
  (check (equal '(:done) (get-ok (ev "(let ((x (list 1))) (setf (cdr x) x))"
                                     :limit 10
                                     ;; Miser needs 2 seconds, if it's idle.
                                     :wait 30)
                                 :state))))

(deftest-cli running-jobs ()
  (let* ((reply (ev "(progn (write-string \"hello\") (sleep 1) 7)" :wait 1/4)))
    (check (equal '(:running "hello") (get-ok reply :state :output)))
    (check (equal '(:done ("7"))
                  (get-ok (request :wait :name (name reply) :wait 10)
                          :state :values)))
    (check (equal (name reply)
                  (getf (first (first (get-ok (request :jobs) :jobs))) :job)))))

(deftest-cli old-jobs-are-forgotten ()
  (flet ((job-names ()
           (loop for job in (first (get-ok (request :jobs) :jobs))
                 collect (getf job :job))))
    (let ((running (name (ev "(sleep 100)" :wait 0))))
      (with-global (swank-cli:*max-finished-jobs* 2)
        (let ((names (loop repeat 3 collect (name (ev "1")))))
          (check (wait-until (lambda () (= 3 (length (job-names))))))
          (check (equal (list (third names) (second names) running)
                        (job-names)))
          (check (failed-p (request :wait :name (first names)) "no job"))))
      (with-global (swank-cli:*max-finished-size* 5000)
        (let ((names (loop repeat 3
                           collect (name (ev "(dotimes (i 2000) (write-char #\\x))")))))
          (check (wait-until (lambda () (= 3 (length (job-names))))))
          (check (equal (list (third names) (second names) running)
                        (job-names))))
        ;; The most recent one is kept in any case.
        (let ((big (name (ev "(dotimes (i 9000) (write-char #\\x))"))))
          (check (wait-until (lambda () (= 2 (length (job-names))))))
          (check (equal (list big running) (job-names)))))
      (request :abort :name running :wait 10))))

(deftest-cli abort-and-interrupt ()
  (let ((job (name (ev "(loop (sleep 1/100))" :wait 0))))
    (sleep 1/10)
    (let ((reply (request :interrupt :name job :wait 10)))
      (check (equal '(:stopped "Interrupted") (get-ok reply :state :condition)))
      ;; Continue.
      (check (equal '(:running)
                    (get-ok (request :restart :name job :restart "continue"
                                              :wait 1/4)
                            :state))))
    (check (equal '(:aborted) (get-ok (request :abort :name job :wait 10)
                                      :state)))
    (check (failed-p (request :abort :name job) "already finished"))
    (check (failed-p (request :interrupt :name job) "isn't running"))))


;;;; Debugging

(deftest-cli debugging ()
  (let* ((reply (ev "(buggy 5)"))
         (job (name reply)))
    (check (equal '(:stopped "bad 10" "SIMPLE-ERROR")
                  (progn
                    (setf (getf (rest reply) :condition-type)
                          (let ((type (first (get-ok reply :condition-type))))
                            (subseq type (1+ (or (position #\: type :from-end t)
                                                 -1)))))
                    (get-ok reply :state :condition :condition-type))))
    (check (search "USE-VALUE" (first (first (first (get-ok reply :restarts))))))
    (let* ((n (frame-of-buggy reply))
           (stop (first (get-ok reply :stop)))
           (frame (request :frame :name job :frame n)))
      (check (integerp n))
      (check (equal '("X" "5") (find "X" (first (get-ok frame :locals))
                                     :key #'first :test #'string-equal)))
      (check (equal '(("10") "out")
                    (get-ok (request :eval-in-frame
                                     :name job :frame n :stop stop
                                     :source "(write-string \"out\") y")
                            :values :output)))
      (check (failed-p (request :eval-in-frame :name job :frame n
                                               :source "(error \"oops\")")
                       "oops"))
      (check (failed-p (request :eval-in-frame :name job :frame 9999
                                               :source "1")
                       "no frame"))
      (check (failed-p (request :restart :name job :stop (1+ stop) :restart 0)
                       "moved on"))
      (check (failed-p (request :restart :name job :restart "bogus")
                       "no restart"))
      ;; Still stopped at the same place.
      (check (equal (list stop) (get-ok (request :backtrace :name job) :stop)))
      (check (equal '(:done ("100"))
                    (get-ok (request :restart :name job :stop stop :restart 0
                                              :arguments '("(+ 98 1)")
                                              :wait 10)
                            :state :values)))
      (check (failed-p (request :backtrace :name job) "isn't stopped")))))

(deftest-cli several-stops ()
  (let* ((reply (ev "(list (buggy 1) (buggy 2))"))
         (job (name reply))
         (next (request :restart :name job :restart 0 :arguments '("0")
                                 :wait 10)))
    (check (equal '(:stopped "bad 4") (get-ok next :state :condition)))
    (check (not (equal (get-ok reply :stop) (get-ok next :stop))))
    (check (equal '(:aborted) (get-ok (request :abort :name job :wait 10)
                                      :state)))))

(deftest-cli return-from-frame ()
  (let* ((reply (ev "(list (buggy 1))"))
         (result (request :return-from-frame
                          :name (name reply) :frame (frame-of-buggy reply)
                          :source "'(1 2)" :wait 10)))
    (check (equal '(:done ("((1 2))")) (get-ok result :state :values)))))

(deftest-cli other-threads ()
  (check (null (first (get-ok (ev "1") :others))))
  (spawn (lambda () (buggy 5)) :name "app thread")
  (check (wait-until #'swank:list-debuggees))
  (let ((others (first (get-ok (ev "1") :others))))
    (check (= 1 (length others)))
    (check (equal "app thread" (getf (first others) :thread)))
    (check (null (getf (first others) :in-emacs)))
    (let ((name (getf (first others) :name)))
      (check (equal '("bad 10") (get-ok (request :backtrace :name name)
                                        :condition)))
      (check (equal '(:resumed)
                    (get-ok (request :restart :name name :restart 0
                                              :arguments '("1"))
                            :state)))
      (check (no-debuggees-p)))))

(defun event-frames (event)
  "Return the frame descriptions of EVENT, (:debug THREAD LEVEL CONDITION ...)."
  (mapcar #'second (sixth (let ((*package* (find-package :keyword)))
                            (read-from-string event)))))

(deftest-cli handoff-keeps-the-stack ()
  (let* ((reply (ev "(list (buggy 5) 1)"))
         (job (name reply)))
    (check (failed-p (request :handoff :name job) "isn't connected"))
    (with-server (port :dont-close t :secret "sesame")
      (with-client (s port "sesame")
        (check (answers-p s))
        (let* ((handoff (request :handoff :name job :message "Look!"))
               (event (read-event s "(:debug ")))
          (check (equal (list job) (get-ok handoff :name)))
          (check (> (first (get-ok handoff :stop)) (first (get-ok reply :stop))))
          (check (search "Look!" event))
          (check (equal (mapcar #'second (first (get-ok reply :frames)))
                        (subseq (event-frames event) 0 5)))
          (check (failed-p (request :handoff :name job) "already open"))
          ;; The note is only for this debugger.
          (check (equal '("bad 10") (get-ok (request :backtrace :name job)
                                            :condition))))
        ;; It isn't stranded without Emacs.
        (close s)
        (check (wait-until (lambda () (null swank::*connections*))))
        (check (equal '(:stopped nil)
                      (get-ok (request :wait :name job :wait 5)
                              :state :in-emacs)))))
    (check (equal '(:done ("(100 1)"))
                  (get-ok (request :restart :name job :restart 0
                                            :arguments '("99") :wait 10)
                          :state :values)))))

(deftest-cli emacs-does-not-answer ()
  (check (failed-p (request :read-repl) "isn't connected"))
  (check (failed-p (request :propose :source "1") "isn't connected"))
  (let ((old swank-cli::*emacs-timeout*))
    (with-server (port :dont-close t :secret "sesame")
      (with-client (s port "sesame")
        (check (answers-p s))
        (unwind-protect
             (progn
               (setf swank-cli::*emacs-timeout* 0.2)
               (check (failed-p (request :read-repl) "doesn't answer"))
               (check (search "slime-cli-read-repl"
                              (read-event s "(:ed-rpc "))))
          (setf swank-cli::*emacs-timeout* old))
        (check (answers-p s))))))

(deftest-cli permission-for-emacs-debuggers ()
  (with-server (port :dont-close t :secret "sesame")
    (with-client (s port "sesame")
      (rex s "(swank-server-tests::buggy 21)" 7)
      (read-event s "(:debug ")
      (let* ((other (first (first (get-ok (ev "1") :others))))
             (name (getf other :name)))
        (check (eq t (getf other :in-emacs)))
        (let ((backtrace (request :backtrace :name name)))
          (check (equal '(t "bad 42") (get-ok backtrace :in-emacs :condition)))
          (check (equal '(("42"))
                        (get-ok (request :eval-in-frame
                                         :name name :source "y"
                                         :frame (frame-of-buggy backtrace)
                                         :package "SWANK-SERVER-TESTS")
                                :values))))
        (check (failed-p (request :restart :name name :restart 0
                                           :arguments '("1"))
                         "Ask the user"))
        (check (failed-p (request :abort :name name) "Ask the user"))
        (check (failed-p (request :return-from-frame :name name :source "1")
                         "Ask the user"))
        (check (failed-p (request :abort :name name
                                         :take-over (1+ (getf other :stop)))
                         "Ask the user"))
        (check (equal '(:resumed)
                      (get-ok (request :restart :name name :restart 0
                                                :arguments '("1")
                                                :take-over (getf other :stop))
                              :state)))
        (check (equal "(:return (:ok 2) 7)" (read-event s "(:return ")))))))

(run)
