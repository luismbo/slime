;;; swank-stepper-walk.lisp -- turning a definition into instrumented code
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; Read a definition into a concrete syntax tree, walk it, and rebuild it
;; with every evaluated subform wrapped in %STEP.  Because the tree
;; carries exact source ranges, each step point knows which characters of
;; the original text it stands for.
;;
;; The walk knows the twenty-five special operators and a handful of
;; standard macros.  Any other macro call is one step point that is not
;; descended into: correct everywhere, at the cost of LOOP being a single
;; step.  Expanding macros and instrumenting the expansion is possible --
;; every node would then point at the whole macro call -- but wants a user
;; interface that can show overlapping ranges first.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package '#:swank/stepper)
    (swank:swank-require :swank-stepper-run))
  (unless (find-package '#:swank/stepper-reader)
    (swank:swank-require :swank-stepper-reader)))

(in-package swank/stepper)


;;;; Definitions

(defstruct (definition (:constructor make-definition (name source package nodes form)))
  name
  ;; The original source text, kept so UNINSTRUMENT can put it back.
  source
  package
  ;; The step points of this definition, in source order.
  nodes
  ;; The instrumented form, for debugging the stepper itself.
  form)

(defvar *definitions* (make-hash-table :test #'equal)
  "Instrumented definitions, keyed by name.")

(defun find-definition (name)
  (gethash name *definitions*))

(defun instrumented-definitions ()
  (loop for definition being the hash-values of *definitions*
        collect definition))

(defvar *source-locator* nil
  "Function of a definition name returning its source text, or NIL.
Set by the Swank layer, which can find a definition's source; without it
INSTRUMENT-SOURCE is the way in.")

(defvar *capture-locals* t
  "Whether instrumented code should make its lexical variables available.
Turning this off makes for smaller code and no runtime COMPILE, at the
cost of a frontend being unable to show locals or evaluate in context.")


;;;; Walker state

(defvar *source* nil
  "The text being instrumented, for NODE-TEXT.")

(defvar *walked-nodes* '()
  "Nodes registered while instrumenting the current definition.")

(defvar *context-var* nil
  "Symbol naming the innermost emitted lexical context, or NIL.")

(defvar *bridged* nil
  "Objects the host's reader macros produced while reading this
definition.  We know where they start and end and nothing else, so they
are step points that the walk does not enter.")

;; WALK and the body walkers are mutually recursive.
(declaim (ftype function walk walk-each walk-lambda))

(defun raw (cst)
  (swank/stepper-reader:cst-raw cst))

(defun compoundp (cst)
  (swank/stepper-reader:cst-consp cst))

(defun children (cst)
  "The subforms of CST as a list of CSTs, and its dotted tail if any."
  (swank/stepper-reader:cst-list cst))

(defun cst-range (cst)
  (let ((source (swank/stepper-reader:cst-source cst)))
    (if (consp source)
        (values (car source) (cdr source))
        (values nil nil))))

(defun wrap (cst form kind)
  "Make FORM, read from CST, a step point."
  (multiple-value-bind (start end) (cst-range cst)
    (let ((node (register-node kind start end
                               (when (and *source* start end)
                                 (subseq *source* start end)))))
      (push node *walked-nodes*)
      `(%step ,(node-id node) ,*context-var* ,form))))


;;;; Lexical environment
;;;
;;; Ours, not the host's: the walk has to know which names it has bound
;;; so that a local function does not look like a global macro, and so
;;; that a context knows what to offer.

(defstruct (env (:constructor make-env (&key variables ignored functions macros)))
  (variables '())
  (ignored '())
  (functions '())
  (macros '()))

(defun augment (env &key variables ignored functions macros)
  (make-env :variables (append variables (env-variables env))
            :ignored (append ignored (env-ignored env))
            :functions (append functions (env-functions env))
            :macros (append macros (env-macros env))))

(defun local-function-p (name env)
  (member name (env-functions env) :test #'equal))

(defun local-macro-p (name env)
  (member name (env-macros env) :test #'equal))

(defun context-variables (env)
  "The variables a context should offer here: visible, not ignored, no
duplicates, innermost shadowing outermost."
  (remove-duplicates (set-difference (env-variables env) (env-ignored env))
                     :from-end t))


;;;; Lambda lists
;;;
;;; Default forms are not instrumented in this version; the variables
;;; they bind are still collected, so locals work.

(defun lambda-list-variables (lambda-list)
  "The variables an ordinary lambda list binds, in order."
  (let ((variables '()))
    (dolist (item lambda-list (nreverse variables))
      (cond ((member item lambda-list-keywords))
            ((symbolp item) (push item variables))
            ((consp item)
             (let ((name (first item)))
               (push (if (consp name) (second name) name) variables))
             ;; (var init supplied-p)
             (let ((supplied (third item)))
               (when (and supplied (symbolp supplied))
                 (push supplied variables))))))))

(defun flatten-lambda-list-variables (lambda-list)
  "The variables a destructuring lambda list binds, nesting included."
  (let ((variables '()))
    (labels ((walk (item)
               (cond ((null item))
                     ((member item lambda-list-keywords))
                     ((symbolp item) (push item variables))
                     ((consp item)
                      (walk (car item))
                      (walk (cdr item))))))
      (walk lambda-list))
    (nreverse variables)))


;;;; Bodies

(defun declaration-p (cst)
  (and (compoundp cst)
       (let ((elements (children cst)))
         (and elements
              (eq (raw (first elements)) 'declare)))))

(defun split-body (csts &key docstring)
  "Split leading declarations, and optionally a docstring, off CSTS.
Returns the prefix and the remaining body, both lists of CSTs."
  (loop with prefix = '()
        for tail on csts
        for cst = (car tail)
        while (or (declaration-p cst)
                  (and docstring (stringp (raw cst)) (cdr tail)))
        do (push cst prefix)
        finally (return (values (nreverse prefix) tail))))

(defun declared-ignored (prefix-csts)
  "The variables the declarations in PREFIX-CSTS declare IGNORE.
PREFIX-CSTS may also hold a docstring, which has nothing to say here."
  (loop for cst in prefix-csts
        when (declaration-p cst)
          append (loop for specifier in (rest (raw cst))
                       when (and (consp specifier)
                                 (eq (first specifier) 'ignore))
                         append (rest specifier))))

(defun context-constructor (variables)
  "Code making a CONTEXT over VARIABLES, to be evaluated where they are bound."
  (let ((name (gensym "NAME"))
        (value (gensym "VALUE"))
        (form (gensym "FORM")))
    `(make-context
      ',variables
      (lambda (,name)
        (ecase ,name ,@(mapcar (lambda (v) `((,v) ,v)) variables)))
      (lambda (,name ,value)
        (ecase ,name ,@(mapcar (lambda (v) `((,v) (setq ,v ,value))) variables)))
      ;; Compiling a lambda over the same variables is what lets a
      ;; frontend evaluate an arbitrary form in this lexical scope on
      ;; every implementation, with no debugger support at all.
      (lambda (,form)
        (funcall (compile nil (list 'lambda ',variables
                                    (list 'declare (cons 'ignorable ',variables))
                                    ,form))
                 ,@variables)))))

(defun walk-body (body-csts env)
  "Instrument BODY-CSTS, binding a context if this scope introduces
variables.  Returns a list of forms."
  (let* ((variables (context-variables env))
         (contextp (and *capture-locals* variables))
         (*context-var* (if contextp (gensym "CONTEXT") *context-var*))
         (forms (mapcar (lambda (cst) (walk cst env)) body-csts)))
    (if contextp
        `((let ((,*context-var* ,(context-constructor variables)))
            ,@forms))
        forms)))

(defun walk-scope (prefix-csts body-csts env &key variables framep)
  "The instrumented forms of a body that binds VARIABLES.
PREFIX-CSTS are its declarations and docstring, kept as they are."
  (let* ((env (augment env
                       :variables variables
                       :ignored (declared-ignored prefix-csts)))
         (forms (walk-body body-csts env)))
    (append (mapcar #'raw prefix-csts)
            (if framep `((%frame ,@forms)) forms))))

(defun walk-function-body (body-csts env variables &key (framep t))
  (multiple-value-bind (prefix body) (split-body body-csts :docstring t)
    (walk-scope prefix body env :variables variables :framep framep)))


;;;; The walk

(defvar *special-walkers* (make-hash-table :test #'eq))
(defvar *macro-walkers* (make-hash-table :test #'eq))

(defmacro define-walker (table names (cst elements env) &body body)
  "Define how to instrument the forms named by NAMES.
ELEMENTS is CST's subforms as a list of CSTs.  The body returns the
instrumented form and, as a second value, the node kind to record it
under -- or :NO-WRAP for a form that is not a step point."
  (let ((name (gensym "NAME")))
    `(dolist (,name ',names)
       (setf (gethash ,name ,table)
             (lambda (,cst ,elements ,env)
               (declare (ignorable ,cst ,elements ,env))
               ,@body)))))

(defmacro define-special-walker (names (cst elements env) &body body)
  `(define-walker *special-walkers* ,names (,cst ,elements ,env) ,@body))

(defmacro define-macro-walker (names (cst elements env) &body body)
  `(define-walker *macro-walkers* ,names (,cst ,elements ,env) ,@body))

(defun walk (cst env)
  "Instrument CST, which stands in a position whose value is used."
  (if (compoundp cst)
      (multiple-value-bind (form kind) (walk-compound cst env)
        (if (eq kind :no-wrap)
            form
            (wrap cst form kind)))
      (raw cst)))

(defun walk-each (csts env)
  (mapcar (lambda (cst) (walk cst env)) csts))

(defun walk-compound (cst env)
  (multiple-value-bind (elements tail) (children cst)
    (let ((head (first elements)))
      (cond
        ;; Nothing to do with (), or with a dotted form -- which is not
        ;; a valid call anyway, so leave it exactly as written.
        ((or (null elements) tail)
         (values (raw cst) :no-wrap))
        ;; A custom reader macro produced this.  Its range is exact, but
        ;; which of its parts are forms is anyone's guess.
        ((swank/stepper-reader:bridged-p (raw cst) *bridged*)
         (values (raw cst) :macro))
        ;; ((lambda (x) ...) argument)
        ((compoundp head)
         (values (cons (walk head env) (walk-each (rest elements) env)) :form))
        (t
         (let ((operator (raw head)))
           (cond
             ((not (symbolp operator))
              (values (raw cst) :no-wrap))
             ;; A local function shadows any macro or global function of
             ;; the same name, so this really is a call.
             ((local-function-p operator env)
              (values (walk-call elements env) :call))
             ((local-macro-p operator env)
              (values (raw cst) :macro))
             ((gethash operator *special-walkers*)
              (funcall (gethash operator *special-walkers*) cst elements env))
             ((gethash operator *macro-walkers*)
              (funcall (gethash operator *macro-walkers*) cst elements env))
             ;; A special operator we have no walker for: some
             ;; implementations have their own.  Leave it whole rather
             ;; than guess which subforms are evaluated.
             ((special-operator-p operator)
              (values (raw cst) :form))
             ((macro-function operator)
              (values (raw cst) :macro))
             (t
              (values (walk-call elements env) :call)))))))))

(defun walk-call (elements env)
  (cons (raw (first elements)) (walk-each (rest elements) env)))


;;;; Special operators

;;; Evaluated straight through: every subform is a form.
(define-special-walker (if progn catch throw multiple-value-call
                        multiple-value-prog1 unwind-protect progv)
    (cst elements env)
  (values (cons (raw (first elements)) (walk-each (rest elements) env)) :form))

(define-special-walker (locally) (cst elements env)
  (multiple-value-bind (prefix body) (split-body (rest elements))
    (values `(locally ,@(walk-scope prefix body env)) :form)))

;;; Not step points and not descended into.
(define-special-walker (quote go load-time-value declare) (cst elements env)
  (values (raw cst) :no-wrap))

(define-special-walker (function) (cst elements env)
  (let ((argument (second elements)))
    (values (if (and argument
                     (compoundp argument)
                     (eq (raw (first (children argument))) 'lambda))
                `(function ,(walk-lambda argument env))
                (raw cst))
            :no-wrap)))

(define-special-walker (lambda) (cst elements env)
  (values (walk-lambda cst env) :no-wrap))

(define-special-walker (the) (cst elements env)
  (values `(the ,(raw (second elements)) ,(walk (third elements) env)) :form))

(define-special-walker (setq) (cst elements env)
  (values `(setq ,@(loop for rest on (rest elements)
                         for cst = (car rest)
                         for placep = t then (not placep)
                         collect (if placep (raw cst) (walk cst env))))
          :form))

(define-special-walker (block) (cst elements env)
  (values `(block ,(raw (second elements)) ,@(walk-each (cddr elements) env))
          :form))

(define-special-walker (return-from) (cst elements env)
  (values `(return-from ,(raw (second elements))
             ,@(walk-each (cddr elements) env))
          :form))

(define-special-walker (tagbody) (cst elements env)
  ;; An atom in a tagbody is a tag, not a form, and must survive as one.
  (values `(tagbody ,@(mapcar (lambda (cst)
                                (if (compoundp cst) (walk cst env) (raw cst)))
                              (rest elements)))
          :form))

(define-special-walker (eval-when) (cst elements env)
  (values `(eval-when ,(raw (second elements)) ,@(walk-each (cddr elements) env))
          :form))

(define-special-walker (let let*) (cst elements env)
  (let* ((operator (raw (first elements)))
         (sequentialp (eq operator 'let*))
         (binding-csts (children (second elements)))
         (variables '())
         (bindings '()))
    (dolist (binding binding-csts)
      (if (compoundp binding)
          (let* ((parts (children binding))
                 (name (raw (first parts)))
                 ;; In LET* each initform sees the variables before it.
                 (init-env (if sequentialp
                               (augment env :variables variables)
                               env)))
            (push (if (rest parts)
                      (list name (walk (second parts) init-env))
                      (list name))
                  bindings)
            (push name variables))
          (let ((name (raw binding)))
            (push name bindings)
            (push name variables))))
    (multiple-value-bind (prefix body) (split-body (cddr elements))
      (values `(,operator ,(nreverse bindings)
                 ,@(walk-scope prefix body env :variables (nreverse variables)))
              :form))))

(define-special-walker (flet labels) (cst elements env)
  (let* ((operator (raw (first elements)))
         (definition-csts (children (second elements)))
         (names (mapcar (lambda (cst) (raw (first (children cst)))) definition-csts))
         ;; LABELS definitions can call each other; FLET's cannot.
         (definition-env (if (eq operator 'labels)
                             (augment env :functions names)
                             env))
         (definitions
           (mapcar (lambda (cst)
                     (let* ((parts (children cst))
                            (lambda-list (raw (second parts))))
                       `(,(raw (first parts))
                         ,lambda-list
                         ,@(walk-function-body
                            (cddr parts) definition-env
                            (lambda-list-variables lambda-list)))))
                   definition-csts)))
    (multiple-value-bind (prefix body) (split-body (cddr elements))
      (values `(,operator ,definitions
                 ,@(walk-scope prefix body (augment env :functions names)))
              :form))))

(define-special-walker (macrolet symbol-macrolet) (cst elements env)
  ;; The definitions are expander code, not code that runs here.  Keep
  ;; them, and remember the names so their calls stay opaque.
  (let* ((operator (raw (first elements)))
         (names (mapcar (lambda (cst) (raw (first (children cst))))
                        (children (second elements)))))
    (multiple-value-bind (prefix body) (split-body (cddr elements))
      (values `(,operator ,(raw (second elements))
                 ,@(walk-scope prefix body
                               (if (eq operator 'macrolet)
                                   (augment env :macros names)
                                   (augment env :ignored names))))
              :form))))

(defun walk-lambda (cst env &key (framep t))
  (let* ((elements (children cst))
         (lambda-list (raw (second elements))))
    `(lambda ,lambda-list
       ,@(walk-function-body (cddr elements) env
                             (lambda-list-variables lambda-list)
                             :framep framep))))


;;;; Standard macros
;;;
;;; Only the ones whose shape is fixed by the standard.  Everything else
;;; stays opaque, which is always correct.

(define-macro-walker (when unless and or return prog1 prog2) (cst elements env)
  (values (cons (raw (first elements)) (walk-each (rest elements) env)) :form))

(define-macro-walker (cond) (cst elements env)
  (values `(cond ,@(mapcar (lambda (clause) (walk-each (children clause) env))
                           (rest elements)))
          :form))

(define-macro-walker (case ecase ccase typecase etypecase ctypecase)
    (cst elements env)
  ;; The keys of a clause are data, not forms.
  (values `(,(raw (first elements))
            ,(walk (second elements) env)
            ,@(mapcar (lambda (clause)
                        (let ((parts (children clause)))
                          `(,(raw (first parts))
                            ,@(walk-each (rest parts) env))))
                      (cddr elements)))
          :form))

(define-macro-walker (dolist dotimes) (cst elements env)
  (let* ((spec (children (second elements)))
         (variable (raw (first spec))))
    (multiple-value-bind (prefix body) (split-body (cddr elements))
      (values `(,(raw (first elements))
                (,variable ,@(walk-each (rest spec) env))
                ,@(walk-scope prefix body env :variables (list variable)))
              :form))))

(define-macro-walker (multiple-value-bind) (cst elements env)
  (let ((variables (raw (second elements))))
    (multiple-value-bind (prefix body) (split-body (cdddr elements))
      (values `(multiple-value-bind ,variables ,(walk (third elements) env)
                 ,@(walk-scope prefix body env :variables variables))
              :form))))

(define-macro-walker (destructuring-bind) (cst elements env)
  (let ((lambda-list (raw (second elements))))
    (multiple-value-bind (prefix body) (split-body (cdddr elements))
      (values `(destructuring-bind ,lambda-list ,(walk (third elements) env)
                 ,@(walk-scope prefix body env
                               :variables (flatten-lambda-list-variables
                                           lambda-list)))
              :form))))

(define-macro-walker (defun) (cst elements env)
  (let* ((name (raw (second elements)))
         (lambda-list (raw (third elements))))
    (values `(defun ,name ,lambda-list
               ,@(walk-function-body (cdddr elements) env
                                     (lambda-list-variables lambda-list)))
            :no-wrap)))

(define-macro-walker (defmethod) (cst elements env)
  ;; (defmethod name qualifier* specialized-lambda-list . body)
  (let* ((rest (rest elements))
         (name (raw (first rest)))
         (qualifiers (loop for cst in (rest rest)
                           until (or (compoundp cst) (null (raw cst)))
                           collect cst))
         (tail (nthcdr (1+ (length qualifiers)) rest))
         (lambda-list-cst (first tail))
         (lambda-list (raw lambda-list-cst)))
    (values `(defmethod ,name ,@(mapcar #'raw qualifiers) ,lambda-list
               ,@(walk-function-body
                  (rest tail) env
                  (lambda-list-variables lambda-list)))
            :no-wrap)))


;;;; Entry points

(defun definition-name-from-form (form)
  "The registry key for a definition: a symbol, or a list naming a method."
  (when (consp form)
    (case (first form)
      ((defun defmacro) (second form))
      ((defmethod)
       (let* ((rest (cddr form))
              (qualifiers (loop for element in rest
                                until (listp element)
                                collect element))
              (lambda-list (nth (length qualifiers) rest)))
         (list* :method (second form)
                (append qualifiers
                        (list (loop for parameter in lambda-list
                                    until (member parameter lambda-list-keywords)
                                    collect (if (consp parameter)
                                                (second parameter)
                                                t)))))))
      (t nil))))

(defun node-precedes-p (a b)
  "Order nodes as a reader meets them: by start, outermost first.
The walk registers them innermost-first, which is of no use to anyone
looking at a definition."
  (let ((start-a (node-start a))
        (start-b (node-start b)))
    (cond ((null start-a) nil)
          ((null start-b) t)
          ((/= start-a start-b) (< start-a start-b))
          (t (> (or (node-end a) 0) (or (node-end b) 0))))))

(defun instrument-source (string &key (package *package*) name (evaluate t))
  "Instrument the definition in STRING and, unless EVALUATE is false,
install it.  Returns the DEFINITION."
  (swank/stepper-reader:ensure-reader)
  (let ((*package* package))
    (multiple-value-bind (cst index bridged)
        (swank/stepper-reader:read-cst-from-string string)
      (declare (ignore index))
      (let* ((*bridged* bridged)
             (*source* string)
             (*walked-nodes* '())
             (*context-var* nil)
             (form (let ((walked (walk cst (make-env))))
                     ;; A definition gets its frame from the lambda it
                     ;; expands to; anything else needs one here, so
                     ;; that stepping it has a session to keep its mode
                     ;; in.
                     (if (definition-name-from-form (raw cst))
                         walked
                         `(%frame ,walked))))
             (name (or name (definition-name-from-form (raw cst))))
             (nodes (sort (coerce *walked-nodes* 'vector) #'node-precedes-p))
             (definition (make-definition name string package nodes form)))
        (map nil (lambda (node) (setf (node-definition node) definition)) nodes)
        (when evaluate
          (eval form))
        (when name
          (setf (gethash name *definitions*) definition))
        definition))))

(defun instrument (name &key (package *package*))
  "Instrument the definition of NAME, if its source can be found.
Finding it needs *SOURCE-LOCATOR*, which the Swank layer provides."
  (let ((source (and *source-locator* (funcall *source-locator* name))))
    (unless source
      (error "Don't know where the source of ~S is.  Use INSTRUMENT-SOURCE, ~
              or set SWANK/STEPPER:*SOURCE-LOCATOR*." name))
    (instrument-source source :package package :name name)))

(defun uninstrument (name)
  "Put the original definition of NAME back."
  (let ((definition (find-definition name)))
    (when definition
      (let ((*package* (definition-package definition)))
        (eval (read-from-string (definition-source definition))))
      (map nil (lambda (node) (setf (node-breakpoint node) nil))
           (definition-nodes definition))
      (remhash name *definitions*)
      t)))

(defun uninstrument-all ()
  "Put every instrumented definition back."
  (mapc #'uninstrument (mapcar #'definition-name (instrumented-definitions))))

(provide :swank-stepper-walk)
