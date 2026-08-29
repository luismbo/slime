;;; swank-tracking-printer-tests.lisp -- tests for the tracking printer
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; slime-macrostep asks for the positions of a handful of macro calls;
;; the stepper asks for the position of every subform of an expansion,
;; which is a good deal more demanding.  These are the properties it
;; relies on.
;;
;; Usage, from the top of the SLIME tree:
;;
;;   make -C contrib check-tracking-printer

(defpackage swank/tracking-printer-tests
  (:use cl)
  (:export #:run-tests #:run-tests-and-exit))

(in-package swank/tracking-printer-tests)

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
                   (error (condition) (list :error (princ-to-string condition))))))
       (report (funcall ,test ,got ,want) ,name
               (format nil "expected ~S~%        got      ~S" ,want ,got)))))

(defun subform-conses (form)
  "FORM and, recursively, each of its elements that is a cons.

The tail conses of a list are deliberately left out: the pretty printer
dispatches on a list as a whole, so a cons that only ever appears as
somebody's cdr is never printed as an object and cannot be located.
Subforms of code always appear as elements, so this is the set that
matters."
  (let ((result '()))
    (labels ((walk (object)
               (when (consp object)
                 (push object result)
                 (loop for tail = object then (cdr tail)
                       while (consp tail)
                       do (walk (car tail))))))
      (walk form))
    (nreverse result)))

(defun text-of (string range)
  (when range (subseq string (car range) (cdr range))))

(defun tracked-texts (form objects)
  (multiple-value-bind (string ranges)
      (swank/tracking-printer:print-tracking form objects)
    (map 'list (lambda (range) (text-of string range)) ranges)))


;;;; The tests

(defun test-list-tails ()
  (check "a cons that is only ever a list tail cannot be located"
         '(nil)
         (let ((form '(a b c)))
           (tracked-texts form (list (cdr form))))))

(defun test-ranges ()
  (check "a tracked subform gets its own text"
         '("(B C)")
         (let ((form '(a (b c) d)))
           (tracked-texts form (list (second form)))))
  (check "several subforms at once"
         '("(A (B C) D)" "(B C)")
         (let ((form '(a (b c) d)))
           (tracked-texts form (list form (second form)))))
  (check "an atom is not tracked"
         '(nil)
         (let ((form '(a (b c) d)))
           (tracked-texts form (list (first form)))))
  (check "a form that is not in the output has no range"
         '(nil)
         (tracked-texts '(a b) (list (list 'not 'here)))))

(defun subform-with (operator form)
  "The first cons in FORM whose head is OPERATOR."
  (labels ((walk (object)
             (when (consp object)
               (when (eq (car object) operator)
                 (return-from subform-with object))
               (loop for tail = object then (cdr tail)
                     while (consp tail)
                     do (walk (car tail))))))
    (walk form)
    nil))

(defun test-evaluated-subforms ()
  ;; This is the property the stepper depends on: every form in
  ;; evaluated position -- everything it would make a step point of --
  ;; gets a range, and that range holds exactly that form.
  ;;
  ;; Structural lists are a different matter.  A lambda list, a LET
  ;; binding, a CASE clause may be printed by a routine of the standard
  ;; dispatch table that never dispatches on them, so they can have no
  ;; range.  The stepper never instruments those, and the init form
  ;; inside a binding or the body inside a clause does get one.
  (let* ((form '(defun demo (n)
                 (let ((half (floor n 2)))
                   (case half
                     ((0 1) (list n))
                     (t (cond ((plusp half) (demo half))
                              (t nil)))))))
         (operators '(let floor case list cond plusp demo))
         (targets (mapcar (lambda (operator) (subform-with operator form))
                          operators)))
    (multiple-value-bind (string ranges)
        (swank/tracking-printer:print-tracking form targets)
      (check "every evaluated subform gets a range"
             '()
             (loop for operator in operators
                   for range across ranges
                   unless range collect operator))
      (check "and the range holds exactly that form"
             '()
             (loop for target in targets
                   for range across ranges
                   for text = (text-of string range)
                   unless (and text (equal (read-from-string text) target))
                     collect target))
      (check "a subform's range sits inside its parent's"
             t
             (let ((outer (aref ranges (position 'let operators)))
                   (inner (aref ranges (position 'floor operators))))
               (and (<= (car outer) (car inner))
                    (<= (cdr inner) (cdr outer))))))))

(defun test-multiple-lines ()
  ;; Markers change where the pretty printer breaks lines, which is why
  ;; positions are counted in non-whitespace characters.
  (let* ((form (list 'progn
                     (loop repeat 12 collect 'a-fairly-long-symbol-name)
                     (list 'b (loop repeat 12 collect 'another-long-name))))
         (target (third form)))
    (multiple-value-bind (string ranges)
        (swank/tracking-printer:print-tracking form (list target))
      (check "the output really is multi-line" t
             (and (find #\Newline string) t))
      (check "a range spanning line breaks is still exact"
             target
             (read-from-string (text-of string (aref ranges 0)))))))

(defun test-repetition ()
  (let* ((shared (list 'shared 'structure))
         (form (list 'progn shared shared)))
    (check "an object printed twice gets its first appearance"
           "(SHARED STRUCTURE)"
           (first (tracked-texts form (list shared))))
    (check "and that appearance is the first one"
           t
           (multiple-value-bind (string ranges)
               (swank/tracking-printer:print-tracking form (list shared))
             (let ((range (aref ranges 0)))
               (= (car range) (search "(SHARED" string)))))))

(defun test-overflow ()
  (let* ((swank/tracking-printer:*marker-limit* 2)
         (form '((a) (b) (c) (d)))
         (conses (list (first form) (second form) (third form) (fourth form))))
    (check "beyond the marker limit, subforms get no range rather than an error"
           '("(A)" "(B)" nil nil)
           (tracked-texts form conses))))

(defun run-tests ()
  "Run every check.  Returns true if they all passed."
  (let ((*failures* 0)
        (*checks* 0)
        (*package* (find-package '#:swank/tracking-printer-tests)))
    (if (not (swank/tracking-printer:tracking-available-p))
        (format t "~&Tracking is not available on ~A; nothing to check.~%"
                (lisp-implementation-type))
        (progn
          (test-ranges)
          (test-list-tails)
          (test-evaluated-subforms)
          (test-multiple-lines)
          (test-repetition)
          (test-overflow)))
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
