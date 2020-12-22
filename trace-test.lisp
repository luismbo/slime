(in-package :cl-user)

(declaim (optimize (debug 3)))

#+test
(progn
  (trace fact bar foo foo-around gfoo :methods t simple-flet (flet inner :in simple-flet))
  (fact 5)
  (bar)
  (gfoo 2.0d0)
  (simple-flet)
  (untrace))

(defun fact (x)
  (if (zerop x)
      1
      (* x (fact (1- x)))))

(defun mv-fact (x &optional (depth 0))
  (values (if (zerop x)
	      1
	      (* x (mv-fact (1- x) (1+ depth))))
	  depth))

(defun foo (x)
  (throw :foo (1+ x)))

(defun foo-around (x)
  (foo x))

(defun bar ()
  (catch :foo (foo-around 1))
  (catch :foo (foo 42))
  (catch :foo (foo-around 2)))

#+test
(progn
  (trace foo :encapsulate t :wherein foo-around)
  (trace foo :encapsulate nil :wherein foo-around)
  (bar))


(defgeneric gfoo (x)
  (:method (x)
    (swank:trace-format "printing a message here~%--> ~a" x)
    3))
(defmethod gfoo :around ((x fixnum))
  (1+ (call-next-method)))
(defmethod gfoo ((x integer))
  (* 2 (call-next-method)))
(defmethod gfoo ((x float))
  (* 3 (call-next-method)))
(defmethod gfoo :before ((x single-float))
  'single)
(defmethod gfoo :after ((x double-float))
  'double)
(defmethod gfoo ((x (eql :x)))
  :keyword)
(defmethod gfoo ((x (eql 'x)))
  'symbol)

(defun factorial (n)
  (labels ((rec (acc rem &key foo)
             (print foo)
	     (if (zerop rem)
		 acc
		 (rec (* rem acc) (1- rem)))))
    (rec 1 n)))

#+test
(progn
  (trace gfoo :encapsulate t :methods t)
  (trace gfoo :encapsulate nil :methods t)
  (trace (method gfoo :after (double-float)))
  (gfoo 2.0d0))



(defun a () (b) (c 'from-a))
(defun b () (c 'from-b))
(defun c (x) x)
#+test
(trace c :wherein b)

(defun outer ()
  (labels ((fact (x)
	     (break)
	     (if (zerop x)
		 1
		 (* x (fact (1- x))))))
    (fact 5)))

#+test
(trace (labels fact :in outer))

(defun simple-outer ()
  (labels ((inner (x)
	     (1+ x)))
    (inner 5)))

#+test
(trace (labels inner :in simple-outer))

(defun simple-flet ()
  (let ((ht (make-hash-table)))
    (flet ((inner (key value)
	     (setf (gethash key ht) value)))
      (inner :a "hello")
      (inner :b "world"))
    ht))

#+test
(trace (flet inner :in simple-flet))

;; (progn (trace fact bar gfoo :methods t simple-flet (flet inner :in simple-flet)) (fact 5) (bar) (gfoo 2.0d0) (simple-flet) (untrace))

(defgeneric generic-outer ()
  (:method ()
    (labels ((fact (x) ; FIXME: C-u C-c C-t here parses as (:labels (:defgeneric generic-outer) fact)
	       (break)
	       (if (zerop x)
		   1
		   (* x (fact (1- x))))))
      (fact 5))))

(defmethod generic-outer ()
  (labels ((fact (x)
	     (break)
	     (if (zerop x)
		 1
		 (* x (fact (1- x))))))
    (fact 5)))

(defun nested-labels ()
  (labels ((x (n)
	     (labels ((x (n) (1+ n)))
	       (x n))))
    (x 41)))

;;;; Tracing a macro

(defmacro mac () 42)
(defun expand-mac ()
  (macroexpand-1 '(mac)))

;;;; Tracing a compiler macro

(define-compiler-macro fn-with-cmac (&whole form)
  form)

(defun fn-with-cmac ()
  42)

;;;; complex lambda list

(defun complex-lambda-list (x y &optional z &rest args &key k1 ((:key2 k2)))
  (list x y z args k1 k2))

(defun complex-lambda-list/aok (x y &optional z &rest args &key k1 ((:key2 k2)) &allow-other-keys)
  (list x y z args k1 k2))

;;;; Testing incomplete trees

(defun sleepy-fact (n &optional (seconds 5))
  (sleep seconds)
  (if (zerop n)
      1
      (* n (sleepy-fact (1- n) seconds))))
