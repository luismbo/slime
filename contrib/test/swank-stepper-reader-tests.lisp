;;; swank-stepper-reader-tests.lisp -- tests for the vendored reader
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; These are the contract contrib/eclector/ has to keep: what the stepper
;; assumes about reading, and what an update from upstream must not
;; break.  Run them after every tools/update-eclector.sh.
;;
;; Usage, from the top of the SLIME tree:
;;
;;   make -C contrib check-stepper-reader
;;
;; or by hand, in a Lisp that has loaded Swank:
;;
;;   (load "contrib/test/swank-stepper-reader-tests.lisp")
;;   (swank/stepper-reader-tests:run-tests)
;;
;; RUN-TESTS returns true when everything passed.  It deliberately uses
;; no test framework: Swank has no dependencies, and neither does this.

(defpackage swank/stepper-reader-tests
  (:use cl)
  (:export #:run-tests #:run-tests-and-exit))

(in-package swank/stepper-reader-tests)

(defvar *failures* 0)
(defvar *checks* 0)

(defun report (okp name detail)
  (incf *checks*)
  (unless okp (incf *failures*))
  (format t "~&~:[FAIL~;ok  ~]  ~A~@[~%        ~A~]~%" okp name (unless okp detail)))

(defmacro check (name expected form &key (test '#'equalp))
  "Evaluate FORM and compare it with EXPECTED under TEST."
  (let ((got (gensym "GOT")) (want (gensym "WANT")))
    `(let ((,want ,expected)
           (,got (handler-case ,form
                   (error (condition)
                     (list :error (princ-to-string condition))))))
       (report (funcall ,test ,got ,want) ,name
               (format nil "expected ~S, got ~S" ,want ,got)))))

(defun raw (string)
  (swank/stepper-reader:cst-raw
   (swank/stepper-reader:read-cst-from-string string)))

(defun cst-fn (name)
  (or (find-symbol (string name) '#:swank/concrete-syntax-tree)
      (error "No ~A in the vendored concrete-syntax-tree." name)))

(defun ranges (string)
  "Every (text . (start . end)) in STRING, depth first.
This is exactly what the walker will consume."
  (let ((cst (swank/stepper-reader:read-cst-from-string string))
        (result '()))
    (labels ((consp* (cst) (funcall (cst-fn '#:consp) cst))
             (null* (cst) (funcall (cst-fn '#:null) cst))
             (first* (cst) (funcall (cst-fn '#:first) cst))
             (rest* (cst) (funcall (cst-fn '#:rest) cst))
             (walk (cst)
               (let ((source (swank/stepper-reader:cst-source cst)))
                 (push (cons (when source
                               (subseq string (car source) (cdr source)))
                             source)
                       result))
               (when (consp* cst)
                 ;; Elements, then a dotted tail if there is one.
                 (loop for tail = cst then (rest* tail)
                       do (cond ((null* tail) (return))
                                ((consp* tail) (walk (first* tail)))
                                (t (walk tail) (return)))))))
      (walk cst))
    (nreverse result)))

(defun text-ranges (string)
  (mapcar #'car (ranges string)))

;;;; The tests

(defun test-loading ()
  (check "the reader loads on demand" t
         (progn (swank/stepper-reader:ensure-reader)
                (swank/stepper-reader:reader-available-p)))
  (check "ensure-reader is idempotent" t
         (swank/stepper-reader:ensure-reader)))

(defun test-ranges ()
  ;; Compound forms, atoms and the operator all get their own range.
  (check "every node of a call is ranged"
         '("(+ x 1)" "+" "x" "1")
         (text-ranges "(+ x 1)"))
  ;; The case an EQ-keyed source map cannot express: the same symbol
  ;; twice in one form, each occurrence with its own range.
  (check "repeated atoms are distinguished"
         '((0 . 7) (1 . 2) (3 . 4) (5 . 6))
         (mapcar #'cdr (ranges "(+ x x)")))
  (check "a dotted tail is ranged"
         '("(a . b)" "a" "b")
         (text-ranges "(a . b)"))
  ;; The case SWANK/SOURCE-PATH-PARSER cannot do off SBCL, because
  ;; INSTALL-SPECIAL-BACKQUOTE-READERS is a no-op there.
  (check "ranges inside backquote"
         '("`(a ,b ,@c)" "(a ,b ,@c)" "a" ",b" "b" ",@c" "c")
         (remove nil (text-ranges "`(a ,b ,@c)")))
  (check "ranges span newlines"
         (list (format nil "(if a~%    b)") "if" "a" "b")
         (text-ranges (format nil "(if a~%    b)"))))

(defun test-round-trip ()
  ;; What is read has to compile and run on the host, or instrumenting a
  ;; definition would change its meaning.
  (check "read, compile and call, backquote included"
         '(a 7 (b 7 7))
         (progn
           (eval (raw "(defun stepper-reader-test-bq (x) `(a ,x (b ,@(list x x))))"))
           (funcall (find-symbol "STEPPER-READER-TEST-BQ"
                                 '#:swank/stepper-reader-tests)
                    7)))
  (check "symbols intern in the ambient package"
         (find-package '#:swank/stepper-reader-tests)
         (symbol-package (raw "a-brand-new-symbol")))
  (check "sharpsign-dot is evaluated" 3 (raw "#.(+ 1 2)"))
  (check "assorted syntax survives"
         '(1 #\a #(1 2) "s" (a . b) :k)
         (raw "(1 #\\a #(1 2) \"s\" (a . b) :k)"))
  (check "circular structure is fixed up" t
         (let ((object (raw "#1=(a . #1#)")))
           (and (eq object (cdr object))
                (eq (car object) 'a)))))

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

(defun test-host-reader-macros ()
  (let ((*readtable* (bracket-readtable)))
    (check "a custom reader macro reads through the bridge"
           '(a (list b c))
           (swank/stepper-reader:cst-raw
            (swank/stepper-reader:read-cst-from-string "(a [b c])")))
    (check "the rest of the form keeps its exact ranges"
           '("(a [b c])" "a" "[b c]")
           ;; The insides of what the host read have no ranges at all --
           ;; which is why the walker treats such an object as one piece.
           (remove nil (text-ranges "(a [b c])")))
    (multiple-value-bind (cst index bridged)
        (swank/stepper-reader:read-cst-from-string "(a [b c])")
      (declare (ignore index))
      (let ((inner (funcall (cst-fn '#:first)
                            (funcall (cst-fn '#:rest) cst))))
        (check "what the host read is marked as opaque" t
               (and (swank/stepper-reader:bridged-p
                     (swank/stepper-reader:cst-raw inner) bridged)
                    t))
        (check "and the outer form is not"
               nil
               (swank/stepper-reader:bridged-p
                (swank/stepper-reader:cst-raw cst) bridged))))
    (check "a dispatch sub-character the host adds is bridged too"
           '(:host-read 42)
           (let ((readtable (copy-readtable)))
             (set-dispatch-macro-character
              #\# #\! (lambda (stream char parameter)
                        (declare (ignore char parameter))
                        (list :host-read (read stream t nil t)))
              readtable)
             (let ((*readtable* readtable))
               (swank/stepper-reader:cst-raw
                (swank/stepper-reader:read-cst-from-string "#!42")))))
    (let ((swank/stepper-reader:*bridge-host-readtable* nil))
      ;; Without the bridge Eclector has no idea [ is special: it reads
      ;; the brackets as parts of symbols, quietly producing something
      ;; else entirely.
      (check "with the bridge off, the same text reads as something else"
             '(a |[B| |C]|)
             (swank/stepper-reader:cst-raw
              (swank/stepper-reader:read-cst-from-string "(a [b c])"))))))

(defun test-agreement-with-host-reader ()
  ;; Read a real file both ways and compare.  Any vendored source will
  ;; do; this one exercises macro characters heavily.
  (let* ((file (merge-pathnames
                "eclector/ec-reader-macro-functions.lisp"
                (funcall (read-from-string "swank-loader::contrib-dir")
                         (symbol-value
                          (read-from-string "swank-loader::*source-directory*")))))
         (text (with-open-file (stream file :if-does-not-exist nil)
                 (when stream
                   (let ((buffer (make-string (file-length stream))))
                     (subseq buffer 0 (read-sequence buffer stream)))))))
    (if (null text)
        (report nil "vendored source is present for the agreement test" file)
        (let ((ours (handler-case
                        (with-input-from-string (stream text)
                          (loop for cst = (swank/stepper-reader:read-cst
                                           stream nil :eof)
                                until (eq cst :eof)
                                count t))
                      (error (condition) (princ-to-string condition))))
              (theirs (handler-case
                          (with-input-from-string (stream text)
                            (loop for form = (read stream nil :eof)
                                  until (eq form :eof)
                                  count t))
                        (error (condition) (princ-to-string condition)))))
          (report (and (integerp ours) (eql ours theirs))
                  "whole-file read agrees with the host reader"
                  (format nil "vendored ~S, host ~S" ours theirs))))))

(defun run-tests ()
  "Run every check.  Returns true if they all passed."
  (let ((*failures* 0)
        (*checks* 0)
        (*package* (find-package '#:swank/stepper-reader-tests))
        (*read-eval* t))
    (test-loading)
    (test-ranges)
    (test-round-trip)
    (test-host-reader-macros)
    (test-agreement-with-host-reader)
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
