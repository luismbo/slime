;;;; swank-server-tests.lisp --- Tests that need a server but no Emacs.
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.
;;;
;;; Usage: make check-swank LISP=sbcl
;;; Exits with status 0 if all tests pass, else 1.

(cl:in-package :cl-user)

(load (merge-pathnames "../swank-loader.lisp" *load-truename*))
(funcall (read-from-string "swank-loader:init") :setup nil)

(defpackage :swank-server-tests
  (:use :cl)
  (:import-from :swank/backend #:spawn #:thread-alive-p))

(in-package :swank-server-tests)


;;;; Harness

(defvar *tests* '())
(defvar *failures* 0)

(defmacro deftest (name () &body body)
  `(progn (defun ,name () ,@body)
          (setf *tests* (append (remove ',name *tests*) '(,name)))))

(defmacro check (form)
  "FORM should be true. If it's a call to a function, report arguments."
  (let ((args (gensym)))
    (if (and (consp form) (not (macro-function (car form)))
             (not (special-operator-p (car form))))
        `(let ((,args (list ,@(cdr form))))
           (report (apply #',(car form) ,args) ',form ,args))
        `(report ,form ',form nil))))

(defun report (ok form args)
  (unless ok
    (incf *failures*)
    (format t "~&  FAILED: ~s~@[~%    arguments: ~s~]~%" form args))
  ok)

(defun wait-until (predicate &optional (timeout 10))
  (loop repeat (* timeout 50)
        thereis (funcall predicate)
        do (sleep 1/50)))

(defun quit (code)
  (finish-output)
  #+sbcl (sb-ext:exit :code code :abort t)
  #+miser (miser-sys:exit :code code :abort t)
  #-(or sbcl miser) (error "Exit with code ~d" code))

(defun run ()
  (setf swank/backend:*log-output* (make-broadcast-stream))
  (dolist (test *tests*)
    (format t "~&~(~a~)~%" test)
    (finish-output)
    (handler-case (funcall test)
      (error (c) (report nil (list test :signalled (princ-to-string c)) nil))))
  (format t "~&~d test~:p, ~d failure~:p~%" (length *tests*) *failures*)
  (quit (if (zerop *failures*) 0 1)))


;;;; A minimal client

(defun connect (port)
  #+sbcl
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
    (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                              :element-type '(unsigned-byte 8)
                                              :buffering :full
                                              :timeout 10))
  #+miser
  (miser-socket:socket-stream
   (miser-socket:tcp-connect "127.0.0.1" port :element-type '(unsigned-byte 8)
                                              :receive-timeout 10)))

(defun send-octets (stream string)
  (write-sequence (swank/backend:string-to-utf8 string) stream)
  (finish-output stream))

(defun send-packet (stream string)
  (send-octets stream (format nil "~6,'0x~a"
                              (length (swank/backend:string-to-utf8 string))
                              string)))

(defun closed-p (stream)
  "True if the server closes the connection without sending anything."
  (handler-case (null (read-byte stream nil nil))
    ;; Closing with unread input resets the connection.
    #+sbcl (sb-sys:io-timeout () nil)
    #+miser (miser-socket:socket-timeout-error () nil)
    (error () t)))

(defun rex (stream string &optional (id 1) (thread "t"))
  (send-packet stream (format nil "(:emacs-rex ~a \"CL-USER\" ~a ~d)"
                              string thread id)))

(defun read-event (stream prefix)
  "Return the next packet that starts with PREFIX, as a string."
  (loop for packet = (swank/rpc:read-packet stream)
        when (eql (mismatch prefix packet) (length prefix))
          return packet))

(defun answers-p (stream)
  (rex stream "(cl:+ 1 2)")
  (equal (read-event stream "(:return ") "(:return (:ok 3) 1)"))

(defmacro with-server ((port &rest args) &body body)
  `(let ((,port (swank:create-server :port 0 ,@args)))
     (unwind-protect (progn ,@body)
       (handler-bind ((warning #'muffle-warning))
         (swank:stop-server ,port)))))

(defmacro with-client ((stream port &optional secret) &body body)
  `(let ((,stream (connect ,port)))
     (unwind-protect
          (progn ,(when secret `(send-packet ,stream ,secret))
                 ,@body)
       (ignore-errors (close ,stream)))))

(defmacro with-global ((var value) &body body)
  "Like LET, but visible in other threads."
  (let ((old (gensym)))
    `(let ((,old ,var))
       (unwind-protect (progn (setf ,var ,value) ,@body)
         (setf ,var ,old)))))


;;;; Authentication

(deftest secret-accepted ()
  (with-server (port :dont-close t :secret "sesame")
    (with-client (s port "sesame")
      (check (answers-p s)))))

(deftest bad-clients-rejected ()
  (with-server (port :dont-close t :secret "sesame")
    (flet ((rejected-p (string)
             (with-client (s port)
               (send-octets s string)
               (closed-p s))))
      (check (rejected-p (format nil "GET / HTTP/1.1~%~%")))
      (check (rejected-p "000006sesamo"))
      (check (rejected-p "000005sesam"))
      (check (rejected-p "000007sesame!"))
      (check (rejected-p "000000"))
      ;; Must be rejected before the payload arrives.
      (check (rejected-p "ffffff")))
    (with-client (s port)
      (rex s "(cl:+ 1 2)")
      (check (closed-p s)))
    ;; Still in service.
    (with-client (s port "sesame")
      (check (answers-p s)))))

(defvar *evaluated* nil)

(deftest unauthenticated-data-is-not-read ()
  (setf *evaluated* nil)
  (with-server (port :dont-close t :secret "sesame")
    (with-client (s port "#.(setf swank-server-tests::*evaluated* t)")
      (check (closed-p s))
      (check (null *evaluated*)))))

(deftest silent-client-does-not-block ()
  (with-server (port :dont-close t :secret "sesame")
    (with-client (silent port)
      (with-client (s port "sesame")
        (check (answers-p s))))))

(deftest silent-client-times-out ()
  (with-global (swank:*authentication-timeout* 1/2)
    (with-server (port :dont-close t :secret "sesame")
      (with-client (s port)
        (check (closed-p s)))
      ;; The timeout doesn't apply after authentication.
      (with-client (s port "sesame")
        (check (answers-p s))
        (sleep 1)
        (check (answers-p s))))))

(deftest single-connection-server-survives-bad-clients ()
  (with-global (swank:*authentication-timeout* 1/2)
    ;; Without DONT-CLOSE, :SPAWN may serve in the calling thread.
    (let* ((port nil)
           (thread
             (spawn (lambda ()
                      (swank::setup-server 0 (lambda (p) (setf port p))
                                           :spawn nil nil "sesame"))
                    :name "single server")))
      (check (wait-until (lambda () port)))
      (with-client (s port "wrong")
        (check (closed-p s)))
      (with-client (s port)             ; silent
        (check (closed-p s)))
      (with-client (s port "sesame")
        (check (answers-p s))
        (check (wait-until
                (lambda ()
                  (handler-case (progn (close (connect port)) nil)
                    (error () t))))))
      (when (thread-alive-p thread)
        (swank/backend:kill-thread thread)))))

(deftest no-secret ()
  (unless (swank::slime-secret)
    (with-server (port :dont-close t)
      (with-client (s port)
        (check (answers-p s))))))

(deftest invalid-secret-argument ()
  (check (nth-value 1 (ignore-errors
                       (swank:create-server :port 0 :secret "")))))


;;;; Other clients

(defun no-connections-p ()
  "Wait until the connections of previous tests are closed."
  (wait-until (lambda () (null swank::*connections*))))

(deftest client-handler ()
  (check (no-connections-p))
  (progn
    (with-global (swank:*client-handlers*
                  (list (cons "test"
                              (lambda (stream)
                                (let ((request (swank/rpc:read-packet stream)))
                                  (send-packet stream
                                               (format nil "~a ~d" request
                                                       (length swank::*connections*))))))
                        (cons "broken" (lambda (stream)
                                         (declare (ignore stream))
                                         (error "oops")))))
      (with-server (port :dont-close t :secret "sesame")
        (with-client (s port ":test sesame")
          (send-packet s "hello")
          (check (equal (swank/rpc:read-packet s)
                        "hello 0"))
          (check (closed-p s)))
        (with-client (s port ":test wrong")
          (check (closed-p s)))
        (with-client (s port ":unknown sesame")
          (check (closed-p s)))
        (with-client (s port ":broken sesame")
          (check (closed-p s)))
        (with-client (s port "sesame")
          (check (answers-p s)))))))


;;;; Sharing the debugger

(defun buggy (x)
  (declare (optimize (debug 3) (speed 0)))
  (let ((y (* x 2)))
    (1+ (restart-case (error "bad ~a" y)
          (use-value (v) v)))))
(compile 'buggy)

(defun wait-for-debuggee (&optional (test (constantly t)))
  (let ((debuggee nil))
    (wait-until (lambda ()
                  (setf debuggee (find-if test (swank:list-debuggees)))))
    debuggee))

(defun no-debuggees-p ()
  (wait-until (lambda () (null (swank:list-debuggees)))))

(defun locals ()
  "Evaluate in the frame of BUGGY."
  (let ((n (position-if (lambda (frame) (search "BUGGY" (second frame)))
                        (swank:backtrace 0 10))))
    (swank/backend:eval-in-frame '(list x y) n)))

(defun use-99 ()
  (invoke-restart (find 'use-value swank::*sldb-restarts* :key #'restart-name)
                  99))

(defun call (debuggee function &optional (timeout 10))
  (multiple-value-list
   (swank:call-in-debugger debuggee function :timeout timeout)))

(defmacro with-parked-thread ((debuggee result form) &body body)
  `(let ((,result nil))
     (spawn (lambda ()
              (let ((swank:*park-debuggers* :always)
                    (*package* (find-package :swank-server-tests)))
                (swank/backend:call-with-debugger-hook
                 #'swank:swank-debugger-hook
                 (lambda () (setf ,result ,form)))))
            :name "parked")
     (let ((,debuggee (wait-for-debuggee)))
       (check (not (null ,debuggee)))
       ,@body
       (check (no-debuggees-p)))))

(deftest parked-thread ()
  (with-parked-thread (d result (buggy 5))
    (check (null (swank:debuggee-owner d)))
    (check (equal "bad 10" (princ-to-string (swank:debuggee.condition d))))
    (check (equal '(:ok ((5 10))) (call d #'locals)))
    (check (equal '(:ok (1 2)) (call d (lambda () (values 1 2)))))
    (check (equal '(:exited nil) (call d #'use-99)))
    (check (wait-until (lambda () (eql result 100))))
    (check (equal '(:gone nil) (call d #'locals)))))

(deftest errors-in-calls-are-returned ()
  (with-parked-thread (d result (buggy 5))
    (destructuring-bind (state c) (call d (lambda () (error "oops")))
      (check (eq state :error))
      (check (equal "oops" (princ-to-string c))))
    (check (equal '(:ok ((5 10))) (call d #'locals)))
    (call d #'use-99)))

(deftest nested-debugger ()
  (with-parked-thread (d result (buggy 5))
    ;; Enter level 2 on purpose.
    (check (equal :running (first (call d (lambda ()
                                            (invoke-debugger
                                             (make-condition 'simple-error
                                                             :format-control "nested")))
                                        1/2))))
    (let ((inner (wait-for-debuggee
                  (lambda (d) (= 2 (swank:debuggee.level d))))))
      (check (> (swank:debuggee.id inner) (swank:debuggee.id d)))
      (check (eq (swank:debuggee.thread inner) (swank:debuggee.thread d)))
      ;; Only the inner one responds.
      (check (equal '(:cancelled nil) (call d (constantly 1) 1/4)))
      (check (equal '(:ok (1)) (call inner (constantly 1))))
      ;; Back to level 1.
      (check (equal '(:exited nil) (call inner #'swank:sldb-abort)))
      (check (wait-until (lambda ()
                           (null (swank:find-debuggee (swank:debuggee.id inner)))))))
    (check (equal '(:ok ((5 10))) (call d #'locals)))
    (call d #'use-99)
    (check (wait-until (lambda () (eql result 100))))))

(deftest cancelled-calls-do-not-run ()
  (with-parked-thread (d result (buggy 5))
    (let ((ran nil))
      (check (equal '(:running nil) (call d (lambda () (sleep 1)) 1/4)))
      (check (equal '(:cancelled nil) (call d (lambda () (setf ran t)) 1/4)))
      ;; Requests are processed in order, so this comes after the others.
      (check (equal '(:ok (1)) (call d (constantly 1))))
      (check (null ran)))
    (call d #'use-99)))

(defmacro with-emacs-debugger ((stream debuggee thread) &body body)
  "Execute BODY while a simulated Emacs is debugging (buggy 21)."
  `(with-server (port :dont-close t :secret "sesame")
     (with-client (,stream port "sesame")
       (rex ,stream "(swank-server-tests::buggy 21)" 7)
       (let* ((event (read-event ,stream "(:debug "))
              (,thread (subseq event 8 (position #\space event :start 8)))
              (,debuggee (wait-for-debuggee)))
         (declare (ignorable ,thread))
         ,@body))))

(deftest share-debugger-with-emacs ()
  (with-emacs-debugger (s d thread)
    (check (eq (swank:debuggee-owner d) (swank:debuggee.connection d)))
    (check (not (null (swank:debuggee-owner d))))
    (check (equal '(:ok ((21 42))) (call d #'locals)))
    (check (eq :error (first (call d (lambda () (error "oops"))))))
    ;; Emacs can go on.
    (rex s "(cl:first (swank-server-tests::locals))" 8 thread)
    (check (equal "(:return (:ok 21) 8)" (read-event s "(:return ")))
    ;; Emacs notices when somebody else invokes a restart.
    (check (equal '(:exited nil) (call d #'use-99)))
    (check (stringp (read-event s "(:debug-return ")))
    (check (equal "(:return (:ok 100) 7)" (read-event s "(:return ")))
    (check (no-debuggees-p))))

(deftest debugger-outlives-emacs ()
  (with-emacs-debugger (s d thread)
    (close s)
    (check (wait-until (lambda () (null (swank:debuggee-owner d)))))
    (check (equal '(:ok ((21 42))) (call d #'locals)))
    (check (equal '(:exited nil) (call d #'use-99)))
    (check (no-debuggees-p))))

(deftest routing-of-other-threads ()
  (flet ((fail (parking)
           (with-global (swank:*park-debuggers* parking)
             (spawn (lambda () (buggy 5)) :name "other")
             (let ((d (wait-for-debuggee)))
               (check (not (null d)))
               (prog1 (and d (swank:debuggee-owner d))
                 (when d (call d #'use-99))
                 (check (no-debuggees-p)))))))
    (check (no-connections-p))
    (swank/backend:install-debugger-globally #'swank:swank-debugger-hook)
    (check (null (fail :fallback)))
    (with-server (port :dont-close t :secret "sesame")
      (with-client (s port "sesame")
        (check (answers-p s))
        (check (not (null (fail nil))))
        (check (not (null (fail :fallback))))
        (check (null (fail :always)))))))

(run)
