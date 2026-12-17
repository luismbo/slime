;;; swank-sprof-demo.lisp --- A program to profile, for M-x slime-sprof-demo
;;
;; License: MIT
;;
;;; Commentary:
;;
;; This does nothing useful, but its profile has something for each of
;; slime-fancy-sprof's views to show: phases of different work, deep
;; recursion, sleeping, and threads that start, wait for others and end.
;; It is loaded the first time that the demo is run.
;;
;;; Code:

#-sbcl
(error "The profiler demo needs SBCL.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :asdf)                       ; for uiop:split-string
  (require :sb-concurrency))            ; for mailboxes

(defpackage :sprof-demo
  (:use :cl)
  (:export #:profile #:run))

(in-package :sprof-demo)

(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defun parse-numbers (s)
  (loop for w in (uiop:split-string s)
        when (parse-integer w :junk-allowed t) collect it))

(defun make-text ()
  (with-output-to-string (o)
    (dotimes (i 20000) (format o "~D " (random 100000)))))

(defun crunch () (reduce #'+ (parse-numbers (make-text))))

(defun sort-stuff () (sort (loop repeat 200000 collect (random 1.0)) #'<))

(defun hash-stuff ()
  (let ((h (make-hash-table :test 'equal)))
    (dotimes (i 200000)
      (setf (gethash (format nil "k~D" (mod i 5000)) h) i))
    h))

(declaim (notinline deep-walk))
(defun deep-walk (n) (if (zerop n) (fib 33) (1+ (deep-walk (1- n)))))

(defun wait-for-disk () (sleep 0.15))
(defun wait-for-network () (sleep 0.08))

(defun phase-1 () (dotimes (i 3) (fib 30)))
(defun phase-2 () (dotimes (i 3) (crunch) (sort-stuff) (wait-for-disk)))
(defun phase-3 () (dotimes (i 3) (hash-stuff) (deep-walk 60)))

(defun work ()
  (phase-1) (wait-for-disk) (phase-2) (phase-3) (wait-for-disk) (phase-1)
  nil)

(defun serve-requests ()
  "Mostly idle: a burst of work for each request."
  (dotimes (i 12) (wait-for-network) (fib 28)))

(defun consume (queue)
  "Blocked on QUEUE until there is a job."
  (loop for job = (sb-concurrency:receive-message queue)
        until (eq job :stop)
        do (sort-stuff)))

(defun run ()
  "Work in this thread, and in two others that mostly wait."
  (let* ((queue (sb-concurrency:make-mailbox))
         (server (sb-thread:make-thread #'serve-requests :name "server"))
         (consumer (sb-thread:make-thread #'consume :name "consumer"
                                                    :arguments (list queue))))
    (dotimes (i 4) (sb-concurrency:send-message queue i))
    (work)
    (dotimes (i 4) (sb-concurrency:send-message queue i))
    (sb-concurrency:send-message queue :stop)
    (sb-thread:join-thread server)
    (sb-thread:join-thread consumer)
    nil))

(defun profile ()
  "Run the demo, profiling wall-clock time."
  (swank:swank-sprof-start :mode :time)
  (unwind-protect (run)
    (swank:swank-sprof-stop)))

(provide :swank-sprof-demo)
