;;; swank-stepper-tests.lisp -- tests for the portable stepper
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; The important test here is semantic equivalence: for a corpus of
;; definitions, the instrumented version has to agree with the original
;; on the values it returns, how many of them there are, the order of its
;; side effects, and its non-local exits.  That is the property that
;; stops the walker from quietly breaking user code.
;;
;; The rest checks that step points land where they should, that step
;; over and step out mean what they say, and that a frontend can read and
;; evaluate in the lexical scope of a step point.
;;
;; Usage, from the top of the SLIME tree:
;;
;;   make -C contrib check-stepper

(defpackage swank/stepper-tests
  (:use cl)
  (:export #:run-tests #:run-tests-and-exit))

(in-package swank/stepper-tests)

(defvar *failures* 0)
(defvar *checks* 0)

(defun report (okp name detail)
  (incf *checks*)
  (unless okp (incf *failures*))
  (format t "~&~:[FAIL~;ok  ~]  ~A~@[~%        ~A~]~%" okp name (unless okp detail)))

(defmacro check (name expected form &key (test '#'equalp))
  (let ((got (gensym "GOT")) (want (gensym "WANT")))
    `(let ((,want ,expected)
           (,got (handler-case ,form
                   (error (condition)
                     (list :error (princ-to-string condition))))))
       (report (funcall ,test ,got ,want) ,name
               (format nil "expected ~S~%        got      ~S" ,want ,got)))))


;;;; A frontend that plays a script and records what it saw

(defclass scripted-frontend (swank/stepper:frontend)
  ((commands :initarg :commands :accessor commands :initform '())
   (visited :accessor visited :initform '())
   (visited-nodes :accessor visited-nodes :initform '())
   (values-seen :accessor values-seen :initform '())
   ;; (BEFORE-P . VALUES) for each stop, in reverse order.
   (stops :accessor stops :initform '())
   (contexts :accessor contexts :initform '())))

(defmethod swank/stepper:report-hit ((frontend scripted-frontend) node context)
  (push (swank/stepper:node-display-text node) (visited frontend))
  (push node (visited-nodes frontend))
  (push context (contexts frontend))
  (push (cons swank/stepper:*before-p* swank/stepper:*value*)
        (stops frontend))
  ;; What a variable read or a body gave back, when that is why we stopped.
  (when swank/stepper:*value*
    (push swank/stepper:*value* (values-seen frontend))))

(defmethod swank/stepper:read-command ((frontend scripted-frontend) node context)
  (declare (ignore node context))
  (if (commands frontend)
      (pop (commands frontend))
      :off))

(defun trace-of (form &rest commands)
  "Step through FORM answering COMMANDS, and return the forms visited."
  (let ((frontend (make-instance 'scripted-frontend :commands commands)))
    (swank/stepper:step-form form :frontend frontend)
    (reverse (visited frontend))))


;;;; Semantic equivalence

(defvar *effects* '()
  "Side effects recorded by the corpus definitions.")

(defun note (thing)
  (push thing *effects*)
  thing)

(defmacro corpus-macro (x)
  "A global macro for the corpus to shadow locally."
  `(list :expanded ,x))

(defparameter *corpus*
  '(("recursion"
     "(defun corpus-fib (n) (if (< n 2) n (+ (corpus-fib (- n 1)) (corpus-fib (- n 2)))))"
     (corpus-fib 7))
    ("multiple values"
     "(defun corpus-values () (values 1 2 3))"
     (corpus-values))
    ("no values"
     "(defun corpus-no-values () (values))"
     (corpus-no-values))
    ("optional and aux arguments"
     "(defun corpus-optional (a &optional (b 2) (c b supplied) &aux (d (list a b)))
        (list a b c supplied d))"
     (corpus-optional 1 20))
    ("keyword arguments"
     "(defun corpus-key (a &key (b 2) ((:see c) 3)) (list a b c))"
     (corpus-key 1 :see 30))
    ("rest arguments"
     "(defun corpus-rest (&rest arguments) (apply #'+ arguments))"
     (corpus-rest 1 2 3))
    ("docstring and declarations"
     "(defun corpus-declared (n)
        \"Doubles N.\"
        (declare (type integer n) (optimize (safety 3)))
        (* n 2))"
     (corpus-declared 21))
    ("ignored variables"
     "(defun corpus-ignored (a b) (declare (ignore b)) a)"
     (corpus-ignored 1 2))
    ("let and let*"
     "(defun corpus-let (x)
        (let ((a (note 1)) (b (note 2)))
          (let* ((c (+ a x)) (d (+ c 1)))
            (list a b c d))))"
     (corpus-let 10))
    ("side effect order"
     "(defun corpus-order ()
        (list (note 1) (note 2) (progn (note 3) (note 4))))"
     (corpus-order))
    ("block and return-from"
     "(defun corpus-block (n)
        (block done
          (note :before)
          (when (> n 0) (return-from done :positive))
          (note :after)
          :other))"
     (corpus-block 1))
    ("tagbody and go"
     "(defun corpus-tagbody (n)
        (let ((total 0))
          (tagbody
           top
             (when (> n 0)
               (incf total n)
               (decf n)
               (go top)))
          total))"
     (corpus-tagbody 4))
    ("catch and throw"
     "(defun corpus-catch ()
        (catch 'tag (note :in) (throw 'tag :thrown) (note :never)))"
     (corpus-catch))
    ("unwind-protect runs cleanups"
     "(defun corpus-unwind ()
        (catch 'tag
          (unwind-protect (throw 'tag (note :body))
            (note :cleanup))))"
     (corpus-unwind))
    ("flet and labels"
     "(defun corpus-flet (n)
        (flet ((double (x) (* x 2)))
          (labels ((countdown (i acc)
                     (if (zerop i) acc (countdown (1- i) (double acc)))))
            (countdown n 1))))"
     (corpus-flet 3))
    ("a local function shadowing a macro"
     "(defun corpus-shadow (x)
        (flet ((corpus-macro (a) (list :not-a-macro (note a))))
          (corpus-macro x)))"
     (corpus-shadow 5))
    ("macrolet"
     "(defun corpus-macrolet (x)
        (macrolet ((twice (form) `(list ,form ,form)))
          (twice (note x))))"
     (corpus-macrolet :m))
    ("symbol-macrolet"
     "(defun corpus-symbol-macrolet ()
        (let ((cell (list 1 2)))
          (symbol-macrolet ((head (car cell)))
            (setf head 10)
            cell)))"
     (corpus-symbol-macrolet))
    ("multiple-value-bind"
     "(defun corpus-mvb ()
        (multiple-value-bind (a b) (floor 17 5) (list a b)))"
     (corpus-mvb))
    ("destructuring-bind"
     "(defun corpus-dbind (list)
        (destructuring-bind (a (b . c) &key d) list (list a b c d)))"
     (corpus-dbind '(1 (2 3) :d 4)))
    ("case and cond"
     "(defun corpus-case (x)
        (cond ((eql x 1) (case x (1 :one) (t :other)))
              (t :none)))"
     (corpus-case 1))
    ("dolist and dotimes"
     "(defun corpus-iteration ()
        (let ((total 0))
          (dolist (x '(1 2 3)) (dotimes (i x) (incf total)))
          total))"
     (corpus-iteration))
    ("loop stays opaque but runs"
     "(defun corpus-loop (n) (loop for i from 1 to n sum i))"
     (corpus-loop 4))
    ("setq and places"
     "(defun corpus-setq ()
        (let ((a 1) (list (list 1 2)))
          (setq a 2)
          (setf (second list) a)
          (list a list)))"
     (corpus-setq))
    ("quoted data is left alone"
     "(defun corpus-quote () '(if (a) (b) (c)))"
     (corpus-quote))
    ("backquote"
     "(defun corpus-backquote (x) `(a ,x ,@(list x x)))"
     (corpus-backquote 9))
    ("the and locally"
     "(defun corpus-the (n)
        (locally (declare (optimize speed)) (the integer (+ n 1))))"
     (corpus-the 1))
    ("higher order functions"
     "(defun corpus-mapcar (list) (mapcar (lambda (x) (* x x)) list))"
     (corpus-mapcar '(1 2 3)))
    ("nested lambda closes over its scope"
     "(defun corpus-closure (n) (funcall (lambda (x) (+ x n)) 1))"
     (corpus-closure 41)))
  "Definition, and a call to it, for the equivalence test.")

(defun run-corpus-entry (name source call)
  (let ((package (find-package '#:swank/stepper-tests)))
    (flet ((run ()
             (let ((*effects* '()))
               (let ((values (multiple-value-list (eval call))))
                 (list values (reverse *effects*))))))
      ;; The original, then the instrumented version, run the same way.
      (let* ((*package* package)
             ;; Redefining each corpus function twice is the point here.
             (original (handler-bind ((warning #'muffle-warning))
                         (eval (read-from-string source))
                         (run)))
             (instrumented (handler-bind ((warning #'muffle-warning))
                             (swank/stepper:instrument-source
                              source :package package)
                             (run))))
        (report (equalp original instrumented)
                (format nil "~A: instrumented code behaves the same" name)
                (format nil "original     ~S~%        instrumented ~S"
                        original instrumented))))))

(defun test-equivalence ()
  (dolist (entry *corpus*)
    (destructuring-bind (name source call) entry
      (run-corpus-entry name source call)))
  (handler-bind ((warning #'muffle-warning))
    (swank/stepper:uninstrument-all)))


;;;; Step points

(defun test-step-points ()
  (let ((definition (swank/stepper:instrument-source
                     "(defun points-fib (n)
  (if (< n 2)
      n
      (+ (points-fib (- n 1)) (points-fib (- n 2)))))"
                     :package (find-package '#:swank/stepper-tests))))
    (check "every step point knows its source text"
           t
           (every (lambda (node) (stringp (swank/stepper:node-text node)))
                  (swank/stepper:definition-nodes definition)))
    (check "step points are the evaluated subforms and the variables read"
           '("(if (< n 2)
      n
      (+ (points-fib (- n 1)) (points-fib (- n 2))))"
             "(< n 2)"
             "n"                        ; the one in (< n 2)
             "n"                        ; the whole of the then branch
             "(+ (points-fib (- n 1)) (points-fib (- n 2)))"
             "(points-fib (- n 1))"
             "(- n 1)"
             "n"
             "(points-fib (- n 2))"
             "(- n 2)"
             "n")
           (map 'list #'swank/stepper:node-text
                (swank/stepper:definition-nodes definition)))
    (check "a node's range points back at the source"
           "(< n 2)"
           (let ((node (aref (swank/stepper:definition-nodes definition) 1)))
             (subseq (swank/stepper:definition-source definition)
                     (swank/stepper:node-start node)
                     (swank/stepper:node-end node)))))
  (let ((definition (swank/stepper:instrument-source
                     "(defun points-tags (n)
  (tagbody top (when (> n 0) (decf n) (go top))))"
                     :package (find-package '#:swank/stepper-tests))))
    (check "tags are not step points"
           nil
           (find "top" (swank/stepper:definition-nodes definition)
                 :key #'swank/stepper:node-text :test #'equal)))
  (let ((definition (swank/stepper:instrument-source
                     "(defun points-macro (n) (loop for i to n sum i))"
                     :package (find-package '#:swank/stepper-tests))))
    (check "an unknown macro call is one step point"
           '(:macro)
           (map 'list #'swank/stepper:node-kind
                (swank/stepper:definition-nodes definition))))
  (handler-bind ((warning #'muffle-warning))
    (swank/stepper:uninstrument-all)))


;;;; Stepping

(defun test-stepping ()
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun step-outer (x) (list (step-inner (+ x 1)) (identity :after)))"
     :package package)
    (swank/stepper:instrument-source
     "(defun step-inner (y) (* y 2))" :package package)
    (check "step into visits every form in evaluation order"
           ;; Every stop is after its form, so the order is the order the
           ;; values appear: innermost first, each form once.  :AFTER is a
           ;; constant, so there is nothing to stop for.
           '("x"
             "(+ x 1)"
             "y"
             "(* y 2)"                  ; STEP-INNER's body, and its value
             "(step-inner (+ x 1))"
             "(identity :after)"
             "(list (step-inner (+ x 1)) (identity :after))")
           (trace-of '(step-outer 1)
                     :into :into :into :into :into :into :into :into :into))
    (check "step over skips the subforms and the callee"
           ;; :NEXT after (+ X 1) skips everything nested deeper than it,
           ;; which is the whole of STEP-INNER.
           '("x"
             "(+ x 1)"
             "(step-inner (+ x 1))"
             "(identity :after)"
             "(list (step-inner (+ x 1)) (identity :after))")
           (trace-of '(step-outer 1) :into :next :into :into :into))
    (check "step out returns to the caller"
           ;; :OUT while inside STEP-INNER skips the rest of it -- its body
           ;; never gets its stop -- and picks up again in STEP-OUTER.
           '("x"
             "(+ x 1)"
             "y"
             "(step-inner (+ x 1))"
             "(identity :after)"
             "(list (step-inner (+ x 1)) (identity :after))")
           (trace-of '(step-outer 1) :into :into :out :into :into))
    (check "continue with no breakpoints runs to the end"
           '("x")
           (trace-of '(step-outer 1) :continue))
    (check "continue stops at a breakpoint"
           '("x" "(* y 2)")
           (let* ((definition (swank/stepper:find-definition 'step-inner))
                  (node (aref (swank/stepper:definition-nodes definition) 0)))
             (swank/stepper:set-breakpoint node)
             (unwind-protect (trace-of '(step-outer 1) :continue :continue)
               (swank/stepper:set-breakpoint node nil))))
    (check "quit abandons the computation"
           :quit
           (let ((frontend (make-instance 'scripted-frontend :commands '(:quit))))
             (swank/stepper:step-form '(step-outer 1) :frontend frontend)))
    (check "an instrumented function still works outside a session"
           '(4 :after)
           (funcall (find-symbol "STEP-OUTER" '#:swank/stepper-tests) 1))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))
    (check "uninstrumenting restores the original definition"
           '(4 :after)
           (funcall (find-symbol "STEP-OUTER" '#:swank/stepper-tests) 1))
    (check "and leaves nothing instrumented"
           '()
           (swank/stepper:instrumented-definitions))))


;;;; The value a definition gives back

(defun test-result-stop ()
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun result-demo (n) (list n) (* n 3))" :package package)
    (let* ((frontend (make-instance 'scripted-frontend
                                    :commands '(:into :into :into :into :into)))
           (visited (progn (swank/stepper:step-form '(result-demo 4)
                                                    :frontend frontend)
                           (reverse (visited frontend)))))
      (check "stepping ends on the form that produced the value"
             "(* n 3)"
             (car (last visited)))
      (check "and that stop carries the value"
             '((12))
             (last (reverse (values-seen frontend)))))
    ;; The stop must not flatten multiple values on the way out.
    (swank/stepper:instrument-source
     "(defun result-values (n) (values n (* n 2)))" :package package)
    (check "a definition returning several values still returns them all"
           '(3 6)
           (multiple-value-list
            (funcall (find-symbol "RESULT-VALUES" '#:swank/stepper-tests) 3)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Arming: a call to an instrumented function steps on its own

(defun test-arming ()
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun armed-twice (n) (* n 2))" :package package)
    (let* ((definition (swank/stepper:find-definition 'armed-twice))
           (node (aref (swank/stepper:definition-nodes definition) 0))
           (frontend (make-instance 'scripted-frontend :commands '(:into))))
      (swank/stepper:set-breakpoint node)
      (unwind-protect
           (progn
             (swank/stepper:arm frontend)
             (check "a plain call stops at a breakpoint, with no session around it"
                    ;; Only the breakpointed form: N is read first and has
                    ;; no breakpoint, and :RUN stops at nothing else.
                    '("(* n 2)")
                    (progn (funcall (find-symbol "ARMED-TWICE"
                                                 '#:swank/stepper-tests)
                                    3)
                           (reverse (visited frontend))))
             (check "and the mode chosen there does not outlive the call"
                    :run
                    swank/stepper::*mode*))
        (swank/stepper:disarm)
        (swank/stepper:set-breakpoint node nil)))
    (check "with no frontend armed, instrumented code just runs"
           6
           (funcall (find-symbol "ARMED-TWICE" '#:swank/stepper-tests) 3))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Locals and evaluation in context

(defun first-context (form &rest commands)
  "The outermost lexical context seen while stepping FORM."
  (let ((frontend (make-instance 'scripted-frontend :commands commands)))
    (swank/stepper:step-form form :frontend frontend)
    (find-if-not #'null (reverse (contexts frontend)))))

(defun all-contexts (form &rest commands)
  (let ((frontend (make-instance 'scripted-frontend :commands commands)))
    (swank/stepper:step-form form :frontend frontend)
    (remove nil (reverse (contexts frontend)))))

(defun test-locals ()
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun locals-sum (a b)
        (let ((total (+ a b)))
          (* total 2)))"
     :package package)
    (let ((context (first-context '(locals-sum 3 4) :into :into :into)))
      (check "a context offers the variables in scope"
             '(a b)
             (swank/stepper:context-names context))
      (check "a context reads them"
             '((a . 3) (b . 4))
             (swank/stepper:context-alist context))
      (check "a context evaluates a form in the lexical scope"
             14
             (swank/stepper:context-eval context '(* (+ a b) 2)))
      (check "a context sets a variable"
             99
             (progn (setf (swank/stepper:context-value context 'a) 99)
                    (swank/stepper:context-value context 'a))))
    ;; The inner LET's variable shows up once we are inside its body.
    (check "an inner scope adds its own variables"
           t
           (and (find-if (lambda (context)
                           (member 'total (swank/stepper:context-names context)))
                         (all-contexts '(locals-sum 3 4) :into :into :into :into))
                t))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Stepping the code the user wrote inside a macro call

(defun test-source-forms-in-macros ()
  (let ((package (find-package '#:swank/stepper-tests))
        (source "(defun looper (items)
  (let ((total 0))
    (loop for x in items
          when (plusp x)
            do (incf total x))
    total))"))
    (let ((definition (handler-bind ((warning #'muffle-warning))
                        (swank/stepper:instrument-source source :package package))))
      (check "the forms the user wrote inside a LOOP are step points"
             '("(let ((total 0))" "(loop for x in items" "(plusp x)" "x"
               "(incf total x)" "total")
             (map 'list (lambda (node)
                          (let ((text (swank/stepper:node-source-text node)))
                            (subseq text 0 (or (position #\Newline text)
                                               (length text)))))
                  (swank/stepper:definition-nodes definition)))
      (check "the ones inside the LOOP belong to its expansion's layer"
             '(0 0 1 1 1 0)
             (map 'list (lambda (node)
                          (swank/stepper:layer-id (swank/stepper:node-layer node)))
                  (swank/stepper:definition-nodes definition)))
      (check "the definition is on screen and no expansion of it is"
             '(t nil)
             (let ((shown (mapcar #'swank/stepper:layer-visible
                                  (swank/stepper:definition-layers definition))))
               (list (first shown) (some #'identity (rest shown)))))
      (check "each one covers the characters it says it does"
             t
             (every (lambda (node)
                      (string= (swank/stepper:node-source-text node)
                               (subseq source
                                       (swank/stepper:node-source-start node)
                                       (swank/stepper:node-source-end node))))
                    (swank/stepper:definition-nodes definition)))
      (check "stepping stops on them, once per iteration"
             ;; INCF is a macro, so it stops on both sides: before, where
             ;; the expansion could still be shown, and after, with what
             ;; it gave.  PLUSP is a function and stops only after.
             '("(plusp x)" "(incf total x)" "(incf total x)"
               "(plusp x)"
               "(plusp x)" "(incf total x)" "(incf total x)")
             (remove-if-not (lambda (text)
                              (member text '("(plusp x)" "(incf total x)")
                                      :test #'string=))
                            (trace-of '(looper '(1 -2 3))
                                      :into :into :into :into :into :into
                                      :into :into :into :into)))
      (check "the loop variable is in scope where the user's form is"
             ;; At the stop on the INCF the user wrote, inside the loop
             ;; body, LOOP's own variable is bound and offered.
             '(x total items)
             (let* ((frontend (make-instance 'scripted-frontend
                                             :commands '(:into :into :into)))
                    (pairs (progn (swank/stepper:step-form
                                   '(looper '(5)) :frontend frontend)
                                  (mapcar #'cons
                                          (reverse (contexts frontend))
                                          (reverse (visited-nodes frontend)))))
                    (pair (find-if
                           (lambda (pair)
                             ;; The INCF itself, not the LOOP whose text
                             ;; contains it.
                             (let ((text (and (cdr pair)
                                              (swank/stepper:node-text
                                               (cdr pair)))))
                               (and text (>= (length text) 5)
                                    (string-equal "(incf" text :end2 5))))
                           pairs)))
               (and pair (car pair)
                    (swank/stepper:visible-variables (car pair) (cdr pair)))))
      (check "the definition still behaves as it did"
             4
             (funcall (find-symbol "LOOPER" '#:swank/stepper-tests) '(1 -2 3))))
    ;; A macro whose expansion holds none of the user's forms is left
    ;; exactly as it was, so the compiled code only changes where the
    ;; change buys a step point.
    (let ((definition (handler-bind ((warning #'muffle-warning))
                        (swank/stepper:instrument-source
                         "(defun summing (n) (loop for i to n sum i))"
                         :package package))))
      (check "a macro call with no forms of the user's inside stays whole"
             '(:macro)
             (map 'list #'swank/stepper:node-kind
                  (swank/stepper:definition-nodes definition))))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Macro expansions as layers of their own

(defmacro corpus-twice (form)
  "A macro whose expansion is worth stepping through."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,form))
       (list ,value ,value))))

(defmacro corpus-outer (form)
  "A macro that expands into another macro, which is the usual case."
  `(corpus-twice (note ,form)))

(defun test-nested-expansion ()
  ;; Expanding one level reveals another macro call; expanding that one
  ;; has to work too, and it cannot be named by where it sits in the
  ;; text -- the text is printed afresh each time.
  (let* ((package (find-package '#:swank/stepper-tests))
         (source "(defun nested-fn (n) (corpus-outer (* n 2)))")
         (plain (handler-bind ((warning #'muffle-warning))
                  (swank/stepper:instrument-source source :package package)))
         (call (aref (swank/stepper:definition-nodes plain) 0))
         (outer-chain (list (swank/stepper:form-path
                             (swank/stepper:layer-form
                              (first (swank/stepper:definition-layers plain)))
                             (swank/stepper:node-object call)))))
    (check "the outer call is named by its path"
           '((3))
           outer-chain)
    (let* ((once (handler-bind ((warning #'muffle-warning))
                   (swank/stepper:instrument-source
                    source :package package
                           :expand (list outer-chain)
                           :expansion-depth 1)))
           (layer (second (swank/stepper:definition-layers once)))
           (inner (find :macro (swank/stepper:layer-nodes layer)
                        :key #'swank/stepper:node-kind)))
      (check "expanding it reveals another macro call"
             t
             (and inner t))
      (check "which is a step point of its own"
             'corpus-twice
             (first (read-from-string (swank/stepper:node-text inner))))
      ;; Now expand that one as well.
      ;; The nested call is the whole expansion here, so its path is the
      ;; empty one -- which has to be told apart from "not found".
      (multiple-value-bind (inner-path foundp)
          (swank/stepper:form-path (swank/stepper:layer-form layer)
                                   (swank/stepper:node-object inner))
        (check "a call that is the whole expansion has the empty path"
               '(nil t)
               (list inner-path foundp)))
      (let* ((inner-chain
               (append outer-chain
                       (list (swank/stepper:form-path
                              (swank/stepper:layer-form layer)
                              (swank/stepper:node-object inner)))))
             (twice (handler-bind ((warning #'muffle-warning))
                      (swank/stepper:instrument-source
                       source :package package
                              :expand (list outer-chain inner-chain)
                              :expansion-depth 2))))
        (check "expanding the nested call adds a third layer"
               3
               (length (swank/stepper:definition-layers twice)))
        (check "the layers are chained, each naming the call it expands"
               '(() ((3)) ((3) ()))
               (mapcar #'swank/stepper:layer-chain
                       (swank/stepper:definition-layers twice)))
        (check "the innermost layer is the inner macro's expansion"
               'let
               (first (read-from-string
                       (swank/stepper:layer-text
                        (third (swank/stepper:definition-layers twice))))))
        (check "and the definition still behaves as it did"
               '((6 6) (6))
               (let ((*effects* '()))
                 (list (funcall (find-symbol "NESTED-FN" '#:swank/stepper-tests) 3)
                       (reverse *effects*))))
        (check "stepping reaches the innermost expansion"
               t
               (let ((visited (trace-of '(nested-fn 3) :into :into :into :into)))
                 (and (find-if (lambda (text)
                                 (and text (search "NOTE" text)))
                               visited)
                      t)))))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-expansion-layers ()
  (let ((package (find-package '#:swank/stepper-tests))
        (source "(defun expanded-fn (n) (corpus-twice (note n)))"))
    ;; Left alone, a macro call is one step point and nothing more.
    (let ((definition (handler-bind ((warning #'muffle-warning))
                        (swank/stepper:instrument-source source :package package))))
      (check "a macro call keeps its own step point, plus the user's forms"
             '("(corpus-twice (note n))" "(note n)" "n")
             (map 'list #'swank/stepper:node-source-text
                  (swank/stepper:definition-nodes definition)))
      (check "the expansion is instrumented all the same, just not shown"
             '(t nil)
             (mapcar #'swank/stepper:layer-visible
                     (swank/stepper:definition-layers definition))))
    ;; Asked to expand, the call keeps its step point and gains a layer.
    (let* ((definition (handler-bind ((warning #'muffle-warning))
                         (swank/stepper:instrument-source
                          source :package package :expand t :expansion-depth 1)))
           (layers (swank/stepper:definition-layers definition))
           (expansion (second layers)))
      (check "asking to see it puts the layer on screen"
             '(t t)
             (mapcar #'swank/stepper:layer-visible layers))
      (check "the new layer is anchored to the macro call"
             "(corpus-twice (note n))"
             (swank/stepper:node-text (swank/stepper:layer-call expansion)))
      (check "the layer's text is the printed expansion"
             '(list value value)
             (let ((form (read-from-string (swank/stepper:layer-text expansion))))
               ;; (LET ((#:VALUE (NOTE N))) (LIST #:VALUE #:VALUE))
               (list (first (third form))
                     (if (second (third form)) 'value)
                     (if (third (third form)) 'value))))
      (check "every step point the printer placed knows its text"
             t
             (every (lambda (node)
                      (or (null (swank/stepper:node-start node)) ; an atom
                          (string= (swank/stepper:node-text node)
                                   (subseq (swank/stepper:layer-text expansion)
                                           (swank/stepper:node-start node)
                                           (swank/stepper:node-end node)))))
                    (swank/stepper:layer-nodes expansion)))
      (check "the expansion's own subforms became step points, in order"
             '(let note list)
             (loop for node in (swank/stepper:layer-nodes expansion)
                   for text = (swank/stepper:node-text node)
                   when text
                     collect (first (read-from-string text))))
      ;; And the instrumented definition still does what it did.
      (check "the expanded definition behaves like the original"
             '((3 3) (3))
             (let ((*effects* '()))
               (list (funcall (find-symbol "EXPANDED-FN" '#:swank/stepper-tests) 3)
                     (reverse *effects*))))
      ;; Stepping goes through the expansion, not over it.
      (check "stepping enters the expansion"
             ;; Both the call the user wrote and a form of the expansion
             ;; get their own stop, wherever they fall in the order.
             '("(NOTE N)" "(corpus-twice (note n))")
             (let ((visited (trace-of '(expanded-fn 3)
                                      :into :into :into :into :into
                                      :into :into :into)))
               (list (find "(NOTE N)" visited :test #'string=)
                     (find "(corpus-twice (note n))" visited
                           :test #'string=)))))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Definitions that use custom reader macros

(defun bracket-readtable ()
  "A readtable with a [a b c] macro, standing in for the reader macros
real code uses -- named-readtables, cl-interpol, and the like."
  (let ((readtable (copy-readtable)))
    (set-macro-character #\[ (lambda (stream char)
                               (declare (ignore char))
                               (cons 'list (read-delimited-list #\] stream t)))
                         nil readtable)
    (set-macro-character #\] (get-macro-character #\)) nil readtable)
    readtable))

(defun test-reader-macros ()
  (let ((*readtable* (bracket-readtable))
        (package (find-package '#:swank/stepper-tests))
        (source "(defun bracket-fn (x)
  (length [x (+ x 1) (note x)]))"))
    (let ((definition (handler-bind ((warning #'muffle-warning))
                        (swank/stepper:instrument-source source :package package))))
      (check "a definition using a custom reader macro can be instrumented"
             3
             (funcall (find-symbol "BRACKET-FN" '#:swank/stepper-tests) 1))
      (check "what the host reader produced is a single step point"
             '("(length [x (+ x 1) (note x)])" "[x (+ x 1) (note x)]")
             (map 'list #'swank/stepper:node-text
                  (swank/stepper:definition-nodes definition)))
      (check "and it is marked as opaque, like an unexpanded macro"
             '(:call :macro)
             (map 'list #'swank/stepper:node-kind
                  (swank/stepper:definition-nodes definition)))
      (check "its range is exactly the text the host reader consumed"
             "[x (+ x 1) (note x)]"
             (let ((node (aref (swank/stepper:definition-nodes definition) 1)))
               (subseq source (swank/stepper:node-start node)
                       (swank/stepper:node-end node)))))
    ;; And the instrumented version still behaves like the original.
    (let ((original (handler-bind ((warning #'muffle-warning))
                      (eval (read-from-string source))
                      (let ((*effects* '()))
                        (list (funcall (find-symbol "BRACKET-FN"
                                                    '#:swank/stepper-tests)
                                       2)
                              (reverse *effects*)))))
          (instrumented (handler-bind ((warning #'muffle-warning))
                          (swank/stepper:instrument-source source :package package)
                          (let ((*effects* '()))
                            (list (funcall (find-symbol "BRACKET-FN"
                                                        '#:swank/stepper-tests)
                                           2)
                                  (reverse *effects*))))))
      (check "and behaves exactly like the original" original instrumented))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; The text-mode frontend

(defun tty-transcript (script form)
  "Step through FORM feeding SCRIPT to the text-mode frontend."
  (let* ((input (make-string-input-stream script))
         (output (make-string-output-stream))
         (io (make-two-way-stream input output))
         (swank/stepper::*tty-frontend*
           (make-instance 'swank/stepper::tty-frontend :stream io)))
    (let ((result (swank/stepper:step-in-tty form)))
      (values (get-output-stream-string output) result))))

(defun test-tty ()
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun tty-fib (n)
  (if (< n 2)
      n
      (+ (tty-fib (- n 1)) (tty-fib (- n 2)))))"
     :package package)
    (multiple-value-bind (transcript result)
        (tty-transcript (format nil "s~%e (* n 100)~%c~%") '(tty-fib 4))
      (check "the text-mode stepper runs the computation" 3 result)
      (check "it marks the current form in the source"
             t
             (and (search "»(< n 2)" transcript) t))
      (check "it shows the locals"
             t
             (and (search "N = 4" transcript) t))
      (check "it evaluates in the lexical scope of the step point"
             t
             (and (search "=> 400" transcript) t))
      (check "it says where it stopped"
             t
             (and (search "TTY-FIB:2:" transcript) t)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))


;;;; Running everything

(defun test-expansion-keeps-step-points ()
  "Showing an expansion must not take step points away.

The tracking printer marks conses, never atoms, so a variable the user
wrote inside a macro call has no place of its own in the printed
expansion.  It is still on screen, inside the form that holds it, and
dropping it when the expansion is shown would mean asking to see more
and being shown less."
  (let* ((package (find-package '#:swank/stepper-tests))
         (definition (handler-bind ((warning #'muffle-warning))
                       (swank/stepper:instrument-source
                        "(defun keeps-demo (x) (loop repeat 2 do (note x)))"
                        :package package))))
    (flet ((kinds ()
             (let ((frontend (make-instance
                              'scripted-frontend
                              :commands (make-list 30 :initial-element :into))))
               (let ((*effects* '()))
                 (swank/stepper:step-form '(keeps-demo 7) :frontend frontend))
               (remove-duplicates
                (mapcar #'swank/stepper:node-kind
                        (remove nil (visited-nodes frontend)))))))
      (check "the variable inside the macro call is a step point"
             t
             (and (member :variable (kinds)) t))
      (setf (swank/stepper:layer-visible
             (second (swank/stepper:definition-layers definition)))
            t)
      (check "and still is once the expansion is on screen"
             t
             (and (member :variable (kinds)) t))
      (check "where it borrows the place of the form that holds it"
             "(NOTE X)"
             (let ((node (find :variable
                               (coerce (swank/stepper:definition-nodes
                                        definition)
                                       'list)
                               :key #'swank/stepper:node-kind)))
               (swank/stepper:node-display-text node))))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-stepping-over-a-macro-call ()
  "Stepping over a macro call keeps the forms the user wrote inside it.

The nesting that puts (PRINT X) five forms deep belongs to LOOP's
expansion, which is not on screen.  Stepping over the LOOP was not a
request to skip the one form in it the user wrote."
  (let ((package (find-package '#:swank/stepper-tests)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:instrument-source
       "(defun over-demo (x) (loop repeat 2 do (note x)) (note :done))"
       :package package))
    (let ((*effects* '()))
      (check "stepping over the macro call still stops at them"
             '("(loop repeat 2 do (note x))"
               "x" "(note x)" "x" "(note x)"
               "(loop repeat 2 do (note x))"
               "(note :done)")
             (trace-of '(over-demo 7)
                       :next :next :next :next :next :next :next)))
    ;; And once the expansion is on screen its nesting is real again,
    ;; so stepping over does skip it.
    (let ((definition (swank/stepper:find-definition 'over-demo))
          (*effects* '()))
      (setf (swank/stepper:layer-visible
             (second (swank/stepper:definition-layers definition)))
            t)
      (check "but once it is shown, stepping over skips the whole of it"
             '("(loop repeat 2 do (note x))"
               "(loop repeat 2 do (note x))"
               "(note :done)")
             (trace-of '(over-demo 7) :next :next :next)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-macro-stops-on-both-sides ()
  "A macro call stops before as well as after."
  (let ((package (find-package '#:swank/stepper-tests)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:instrument-source
       "(defun both-demo (n) (corpus-macro n))" :package package))
    (let ((frontend (make-instance
                     'scripted-frontend
                     :commands (make-list 20 :initial-element :into))))
      (swank/stepper:step-form '(both-demo 3) :frontend frontend)
      (check "the macro call is stopped at twice"
             2
             (count "(corpus-macro n)" (visited frontend) :test #'equal))
      ;; Before it runs there is nothing to show; after, its value.
      (check "with nothing to show the first time and a value the second"
             '((t . nil) (nil . ((:expanded 3))))
             (let ((node-and-stop (mapcar #'cons
                                          (reverse (visited frontend))
                                          (reverse (stops frontend)))))
               (mapcar #'cdr
                       (remove "(corpus-macro n)" node-and-stop
                               :key #'car :test-not #'equal)))))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-two-axes ()
  "Forms nest inside forms, frames inside frames, and the pairs differ.

NEXT and UP move by form, IN and OUT by frame.  A form's subforms are
evaluated in the frame the form is in, so a frame test cannot skip them;
a function's body is a whole nest of forms, so a form test cannot leave
it.  Neither pair can do the other's job."
  (let ((package (find-package '#:swank/stepper-tests)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:instrument-source
       "(defun axes-inner (k) (* k 10))" :package package)
      (swank/stepper:instrument-source
       "(defun axes-outer (x) (list (axes-inner (+ x 1)) x))"
       :package package))
    (check "stepping goes everywhere, innermost first"
           '("x" "(+ x 1)" "k" "(* k 10)" "(axes-inner (+ x 1))" "x"
             "(list (axes-inner (+ x 1)) x)")
           (trace-of '(axes-outer 3)
                     :into :into :into :into :into :into :into))
    ;; The same stop, the same key press apart, and the two axes part
    ;; company: UP goes out one form and is still inside AXES-INNER,
    ;; OUT leaves the function altogether.
    (check "up goes out of the form, and no further"
           '("x" "(+ x 1)" "k" "(* k 10)")
           (trace-of '(axes-outer 3) :into :into :up :off))
    (check "out goes out of the frame, which no form test could"
           '("x" "(+ x 1)" "k" "(axes-inner (+ x 1))")
           (trace-of '(axes-outer 3) :into :into :out :off))
    (check "in stops in the frame the call enters"
           '("x" "(+ x 1)" "k")
           (trace-of '(axes-outer 3) :into :in :off))
    (check "and falls back to next when nothing instrumented is called"
           ;; Nothing is called between X and (+ X 1), so :IN behaves as
           ;; :NEXT rather than running the session out.
           '("x" "(+ x 1)")
           (trace-of '(axes-outer 3) :in :off))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-here-inject-and-trace ()
  "Running to one form, replacing a value, and tracing instead of stopping."
  (let ((package (find-package '#:swank/stepper-tests)))
    (swank/stepper:instrument-source
     "(defun hit-demo (a b)
        (if (plusp a) (list (+ a 1) (* b 2)) (list :negative b)))"
     :package package)
    (flet ((node-named (text)
             (find text (coerce (swank/stepper:definition-nodes
                                 (swank/stepper:find-definition 'hit-demo))
                                'list)
                   :key #'swank/stepper:node-text :test #'equal)))
      ;; The first stop of a session comes before any command could have
      ;; been given, so it is in every trace here.
      (check "running to one form skips the stops between"
             '("a" "(* b 2)")
             (trace-of '(hit-demo 1 2)
                       (list :here (swank/stepper:node-id (node-named "(* b 2)")))
                       :off))
      (check "and a form the run never reaches stops nowhere"
             '("a")
             (trace-of '(hit-demo 1 2)
                       (list :here (swank/stepper:node-id
                                    (node-named "(list :negative b)")))
                       :off)))
    (check "injecting replaces the value the rest of the computation sees"
           ;; The third stop is the read of A inside (+ A 1); 99 goes in
           ;; its place, so the addition sees 99 and gives 100.
           '(100 4)
           (let ((frontend (make-instance
                            'scripted-frontend
                            :commands '(:into :into (:inject "99") :off))))
             (swank/stepper:step-form '(hit-demo 1 2) :frontend frontend)))
    (check "and the stop it makes afterwards shows what was injected"
           '(99)
           (let ((frontend (make-instance
                            'scripted-frontend
                            :commands '(:into :into (:inject "99") :off))))
             (swank/stepper:step-form '(hit-demo 1 2) :frontend frontend)
             (first (last (reverse (values-seen frontend))))))
    (let* ((frontend (make-instance 'scripted-frontend :commands '(:trace)))
           (result nil)
           (text (with-output-to-string (*trace-output*)
                   (setf result (swank/stepper:step-form
                                 '(hit-demo 1 2) :frontend frontend)))))
      (check "tracing runs to the end without ever asking"
             '(2 4)
             result)
      (check "and writes a line for each form it went past"
             t
             (and (search "=> 2" text)
                  (search "(* b 2)" text)
                  ;; It never blocked, so it never used a command.
                  (null (commands frontend))
                  t)))
    (handler-bind ((warning #'muffle-warning))
      (swank/stepper:uninstrument-all))))

(defun test-redefinition ()
  "Noticing that somebody else has replaced an instrumented definition."
  (let* ((package (find-package '#:swank/stepper-tests))
         (definition (swank/stepper:instrument-source
                      "(defun redefined-demo (n) (* n 2))"
                      :package package)))
    (check "a freshly instrumented definition is live"
           t
           (swank/stepper:definition-live-p definition))
    (check "and nothing is reported as redefined"
           '()
           (remove definition (swank/stepper:redefined-definitions)))
    ;; Anything at all that installs a new definition -- here the plain
    ;; DEFUN that C-c C-c or LOAD would compile -- takes the
    ;; instrumentation with it.
    (let ((*package* package))
      (eval (read-from-string "(defun redefined-demo (n) (* n 3))")))
    (check "redefining it is noticed"
           nil
           (swank/stepper:definition-live-p definition))
    (check "and it is named as lost"
           t
           (and (member definition (swank/stepper:redefined-definitions)) t))
    (check "the new definition is the one that runs"
           6
           (funcall (find-symbol "REDEFINED-DEMO" package) 2))
    (swank/stepper:forget-definition definition)
    (check "forgetting it takes it off the books"
           nil
           (and (member definition (swank/stepper:redefined-definitions)) t))
    (check "and leaves what is now defined alone"
           t
           (and (fboundp (find-symbol "REDEFINED-DEMO" package)) t)))
  ;; A macro is the same question asked of MACRO-FUNCTION.
  (let* ((package (find-package '#:swank/stepper-tests))
         (definition (swank/stepper:instrument-source
                      "(defmacro redefined-macro (x) `(list ,x))"
                      :package package)))
    (check "an instrumented macro is live"
           t
           (swank/stepper:definition-live-p definition))
    (let ((*package* package))
      (eval (read-from-string "(defmacro redefined-macro (x) `(cons ,x nil))")))
    (check "and redefining the macro is noticed too"
           nil
           (swank/stepper:definition-live-p definition))
    (swank/stepper:forget-definition definition)))

(defun run-tests ()
  "Run every check.  Returns true if they all passed."
  (let ((*failures* 0)
        (*checks* 0)
        (*package* (find-package '#:swank/stepper-tests))
        (*read-eval* t))
    (test-equivalence)
    (test-step-points)
    (test-stepping)
    (test-source-forms-in-macros)
    (test-expansion-layers)
    (test-nested-expansion)
    (test-reader-macros)
    (test-result-stop)
    (test-arming)
    (test-locals)
    (test-expansion-keeps-step-points)
    (test-macro-stops-on-both-sides)
    (test-stepping-over-a-macro-call)
    (test-two-axes)
    (test-here-inject-and-trace)
    (test-redefinition)
    (test-tty)
    (format t "~&~%~D check~:P, ~D failure~:P~%" *checks* *failures*)
    (zerop *failures*)))

(defun run-tests-and-exit ()
  "Run the tests, then exit with a status the shell can test."
  (let ((code (if (run-tests) 0 1)))
    (finish-output)
    #+sbcl      (sb-ext:exit :code code)
    #+clozure   (ccl:quit code)
    #+ecl       (ext:quit code)
    #+clasp     (core:quit code)
    #+clisp     (ext:exit code)
    #+armedbear (extensions:quit :status code)
    #+allegro   (excl:exit code :quiet t)
    #+lispworks (lispworks:quit :status code)
    #-(or sbcl clozure ecl clasp clisp armedbear allegro lispworks)
    (error "Don't know how to exit ~A." (lisp-implementation-type))))
