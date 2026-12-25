;;;; util.lisp --- Support for tests that need a server but no Emacs.
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.

(cl:in-package :cl-user)

;; An error while loading is a failure too.  Without this, the debugger
;; would read the end of the input and exit, perhaps with status 0.
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (format t "~&FAILED to load the tests: ~a~%" condition)
        (finish-output)
        #+sbcl (sb-ext:exit :code 1 :abort t)
        #+miser (miser-sys:exit :code 1 :abort t)))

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
  (setf swank/backend:*log-output* (make-broadcast-stream)
        *debugger-hook* nil)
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
