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
    (swank:swank-require :swank-stepper-reader))
  ;; Macro expansions get their source ranges from the tracking printer.
  (unless (find-package '#:swank/tracking-printer)
    (swank:swank-require :swank-tracking-printer)))

(in-package swank/stepper)


;;;; Definitions

(defstruct (definition
            (:constructor make-definition (name source package layers form)))
  name
  ;; The original source text, kept so UNINSTRUMENT can put it back.
  source
  package
  ;; The outermost layer first, then any macro expansions instrumented
  ;; inside it.
  layers
  ;; The instrumented form, for debugging the stepper itself.
  form
  ;; The node standing for the definition's own frame.  A breakpoint on
  ;; it means "stop the next time this is called".
  entry
  ;; What EVALing FORM installed -- the function, the macro function, or
  ;; the method object.  NIL when there is no way to tell.  See
  ;; DEFINITION-LIVE-P.
  installed)

(defun definition-nodes (definition)
  "The step points located in the definition's own text, in source order.

Not the same as the outermost layer's nodes: a form the user wrote
inside a macro call belongs to that expansion's layer and still has a
place in the definition, and stops there while the expansion is not on
screen."
  (let ((nodes '()))
    (dolist (layer (definition-layers definition))
      (dolist (node (layer-nodes layer))
        (when (and (node-source-start node)
                   ;; The stop that shows what a body gave back covers
                   ;; the same characters as the form that gave it, and
                   ;; would only be in the way here.
                   (not (eq (node-kind node) :result)))
          (push node nodes))))
    (coerce (sort nodes (lambda (a b)
                          (or (< (node-source-start a) (node-source-start b))
                              (and (= (node-source-start a) (node-source-start b))
                                   (> (or (node-source-end a) 0)
                                      (or (node-source-end b) 0))))))
            'vector)))

(defvar *definitions* (make-hash-table :test #'equal)
  "Instrumented definitions, keyed by name.")

(defun function-name-p (name)
  "Whether NAME is something FBOUNDP and FDEFINITION accept."
  (or (and name (symbolp name))
      (and (consp name)
           (eq (first name) 'setf)
           (consp (rest name))
           (symbolp (second name))
           (null (cddr name)))))

(defun installed-object (name value)
  "The object an instrumented definition installed, to recognise later.

VALUE is what evaluating the instrumented form returned, which for
DEFMETHOD is the method itself.  NIL means there is no way to tell what
was installed, and DEFINITION-LIVE-P then has to assume the best."
  (cond ((typep value 'method) value)
        ((not (function-name-p name)) nil)
        ((macro-function name) (macro-function name))
        ((fboundp name) (fdefinition name))
        (t nil)))

(defun definition-live-p (definition)
  "Whether DEFINITION's instrumented code is still what NAME runs.

This is the one question that covers every way a definition can be
replaced -- recompiling it, evaluating it, loading a file, a DEFUN typed
at the REPL, another thread -- without having to know about any of them:
either the object we installed is still there or it is not.

A method is out once it has been removed from its generic function,
which is what redefining it does.  A definition whose installed object
we could not name is assumed to be live, since saying otherwise on no
evidence would throw away a working session."
  (let ((installed (definition-installed definition))
        (name (definition-name definition)))
    (cond ((null installed) t)
          ((typep installed 'method)
           (and (swank-mop:method-generic-function installed) t))
          ((not (function-name-p name)) t)
          ((macro-function name) (eq installed (macro-function name)))
          ((fboundp name) (eq installed (fdefinition name)))
          (t nil))))

(defun redefined-definitions ()
  "Instrumented definitions that something else has redefined since.
Their instrumentation is gone: what runs is the new definition, and the
stepper will never stop in them again."
  (loop for definition being the hash-values of *definitions*
        unless (definition-live-p definition)
          collect definition))

(defun forget-definition (definition)
  "Drop DEFINITION from the registry, leaving whatever runs now alone.
UNINSTRUMENT is for putting the original back; this is for a definition
that somebody else has already replaced."
  (remhash (definition-name definition) *definitions*)
  t)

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

(defvar *layer* nil
  "The layer the nodes being made belong to.")

(defvar *layers* '()
  "Layers of the definition being instrumented, outermost first.")

(defvar *expansion-depth* 10
  "How far down to expand macro calls and instrument what comes out.

Every macro call gets its expansion walked, and so can be shown -- and
stepped through -- without instrumenting anything again.  Nothing of an
expansion stops until it is shown, so the price is compiling it, not
stepping through machinery nobody asked to see.

Deep rather than shallow because a macro often expands into another, and
the forms the user wrote can be several expansions down: (plusp x) is
one level inside a LOOP, but a macro of one's own may bury it further.
In practice this saturates after two or three levels, when the
expansions bottom out in special operators.")

(defvar *expand* nil
  "Which macro calls to expand: T for all of them, or a list of chains.

A chain names one call by the path to it: the path of a call in the
definition, then -- if the call to expand is inside that expansion --
the path of a call within it, and so on.  Paths rather than character
ranges, because an expansion is consed and printed afresh every time,
and even its text can shift as gensym names change length.")

(defvar *expand-prefix* '()
  "The chain of paths that led to the layer being walked.")

(defvar *expand-here* nil
  "The forms to expand in this layer, mapped to their paths.")

(defvar *step-source-forms* t
  "Whether to look inside a macro call for the code the user wrote.

A macro splices the subforms it was handed, so those conses are still
the ones the reader read and still have source ranges.  Walking the
expansion and instrumenting only those gives step points on (plusp x)
inside a LOOP without step points on the machinery around it.")

(defvar *in-source* t
  "True while inside a form the user wrote.
Reconstruction guesses at where an atom in an expansion came from, and
the guess is only trustworthy inside a form that was passed on whole --
there the nodes are the reader's own.")

(defvar *layer-cst* nil
  "The concrete syntax tree being walked, which an expansion of anything
inside it is reconstructed against.")

(defvar *printer* #'prin1-to-string
  "How to print an expansion.  The Swank layer sets this to TO-STRING so
that expansions print the way everything else Emacs sees does.")

;; WALK and the body walkers are mutually recursive.
(declaim (ftype function walk walk-each walk-lambda))

(defun raw (cst)
  "The Lisp object CST stands for."
  (swank/stepper-reader:cst-raw cst))

(defun compoundp (cst)
  (swank/stepper-reader:cst-consp cst))

(defun children (cst)
  "The subforms of CST, and its dotted tail if any."
  (swank/stepper-reader:cst-list cst))

(defun source-range (cst)
  "Where CST sits in the text it was read from, if anywhere.

A node of an expansion has a range exactly when the macro passed the
form on rather than building it: reconstruction reuses the reader's own
node in that case, and gives what the macro built no source at all."
  (let ((range (swank/stepper-reader:cst-source cst)))
    (if (consp range)
        (values (car range) (cdr range))
        (values nil nil))))

(defun source-form-p (cst)
  "True if CST is a form the user wrote, rather than one a macro made."
  (and (consp (swank/stepper-reader:cst-source cst)) t))

(defun wrap-value (cst)
  "Make CST a step point that stops after reading the variable.
There is nothing to see before reading a variable and something worth
seeing after, which is how Edebug treats them too."
  (multiple-value-bind (start end) (source-range cst)
    (let ((node (register-node :variable start end
                               (when (and *source* start end)
                                 (subseq *source* start end)))))
      (setf (node-layer node) *layer*
            (node-object node) (raw cst)
            (node-source-start node) start
            (node-source-end node) end
            (node-source-text node) (node-text node))
      (push node (layer-nodes *layer*))
      (push node *walked-nodes*)
      `(%step-value ,(node-id node) ,*context-var* ,(raw cst)))))

(defun wrap (source form kind)
  "Make FORM, read from SOURCE, a step point."
  (multiple-value-bind (start end) (source-range source)
    (let ((node (register-node kind start end
                               (when (and *source* start end)
                                 (subseq *source* start end)))))
      (setf (node-layer node) *layer*
            (node-object node) (raw source)
            ;; Where the user wrote it, if they did.  A layer's own
            ;; coordinates arrive later, from the printer.
            (node-source-start node) start
            (node-source-end node) end
            (node-source-text node) (node-text node))
      (push node (layer-nodes *layer*))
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
            (if framep
                `((%frame ,(node-id (register-entry-node))
                          ,@(result-step forms (car (last body-csts)))))
                forms))))

(defvar *entry-nodes* '()
  "The entry nodes of this walk, innermost first.
A body is walked before its frame is wrapped around it, so the
definition's own frame is the last one registered and the first here.")

(defun register-entry-node ()
  "A node standing for a frame, for a breakpoint that means \"on entry\".
It is not a step point: it has no place in the source, so nothing stops
at it and DEFINITION-NODES leaves it out."
  (let ((node (register-node :entry nil nil nil)))
    (setf (node-layer node) *layer*)
    (push node *entry-nodes*)
    (push node *walked-nodes*)
    node))

(defun value-form (form)
  "The form whose value FORM's value is.
Looks through the LET that binds a scope's context, which the walker put
there and which returns what its body returns."
  (if (and (consp form) (eq (first form) 'let))
      (value-form (car (last form)))
      form))

(defun stepped-p (form)
  "Whether FORM already ends in a step point, so its value gets shown."
  (let ((tail (value-form form)))
    (and (consp tail)
         (member (first tail) '(%step %step-value %step-result %step-macro))
         t)))

(defun result-step (forms last-cst)
  "FORMS, with a step point that stops after them to show what they gave.
Stepping through a definition otherwise ends with its value unseen.  The
stop points at the last form, which is the one that produced the value.

Usually that form is a step point already -- every stop is after its
form now, so the last one stops with exactly this value -- and then this
would be a second stop saying the same thing in the same place.  Only a
body ending in something that is not a step point, a literal say, needs
one of its own."
  (if (or (null forms) (stepped-p (car (last forms))))
      forms
    (multiple-value-bind (start end)
        (if last-cst (source-range last-cst) (values nil nil))
      (let ((node (register-node :result start end
                                 (when (and *source* start end)
                                   (subseq *source* start end)))))
        (setf (node-layer node) *layer*
              (node-object node) (and last-cst (raw last-cst))
              (node-source-start node) start
              (node-source-end node) end
              (node-source-text node) (node-text node))
        (push node (layer-nodes *layer*))
        (push node *walked-nodes*)
        `((%step-result ,(node-id node) ,*context-var* ,@forms))))))

(defun walk-function-body (body-csts env variables &key (framep t))
  (multiple-value-bind (prefix body) (split-body body-csts :docstring t)
    (walk-scope prefix body env :variables variables :framep framep)))


;;;; The walk

(defun expansion-targets (form prefix)
  "The forms PREFIX's chains say to expand in this layer, and their paths.
Resolving paths to objects once, before the walk, is what lets the walk
itself stay ignorant of where it is: it only has to ask whether the form
in front of it is one of these."
  (let ((table (make-hash-table :test #'eq))
        (depth (length prefix)))
    (dolist (chain (if (listp *expand*) *expand* '()) table)
      (when (and (> (length chain) depth)
                 (equal (subseq chain 0 depth) prefix))
        (let* ((path (nth depth chain))
               (target (form-at-path form path)))
          (when (consp target)
            (setf (gethash target table) path)))))))

(defun requested-p (source)
  "True if this call is one the user asked to see expanded.
Those layers start on screen; the ones instrumented on spec do not."
  (or (eq *expand* t)
      (and *expand-here*
           (nth-value 1 (gethash (raw source) *expand-here*)))))

(defun call-path (source)
  "Where this call sits in the layer being walked.
The empty path is a real answer -- a macro that expands into another
macro call puts that call at the root of the next layer -- so this asks
the table whether the form is there, not whether the path is non-nil."
  (multiple-value-bind (path foundp)
      (if *expand-here*
          (gethash (raw source) *expand-here*)
          (values nil nil))
    (if foundp
        path
        ;; Expanding everything: nothing named this call, so work out
        ;; where it is, to give its layer a name that survives.
        (values (form-path (layer-form *layer*) (raw source))))))

(defun expandable-p (source)
  "Should this macro call be expanded and walked rather than left whole?
Everything within the depth, plus anything named by a chain beyond it --
which is how asking to see a deeper expansion reaches the walk."
  (and (plusp *expansion-depth*)
       (or (< (layer-depth *layer*) *expansion-depth*)
           (and *expand-here*
                (nth-value 1 (gethash (raw source) *expand-here*))))))

(defun expansion-printer-bindings (thunk)
  ;; The same shape of output macrostep shows, so that what the stepper
  ;; recorded ranges for is what Emacs displays.
  (let ((*print-circle* nil)
        (*print-escape* t)
        (*print-lines* nil)
        (*print-level* nil)
        (*print-length* nil))
    (funcall thunk)))

(defun walk-expansion (expansion env call-node path requestedp)
  "Walk EXPANSION, what CALL-NODE's form expanded to, as a layer of its own.
PATH names the call within the layer it was found in, so that the new
layer can be named the same way next time; it may be the empty path,
when the call is the whole of its layer.  Returns the instrumented
expansion; the layer's text comes from printing the expansion
afterwards, which is also where its step points get their ranges, since
the expansion has no source to take them from."
  (let* ((chain (append *expand-prefix* (list path)))
         (layer (make-layer (length *layers*) *layer* call-node chain)))
    (setf (layer-visible layer) requestedp)
    ;; Before walking, not after: an expansion nested in this one adds
    ;; its layer during that walk, and layers should come out in the
    ;; order they are reached.
    (setf *layers* (append *layers* (list layer))
          (layer-form layer) expansion)
    (let ((instrumented
            (let* ((expansion-cst (swank/stepper-reader:cst-reconstruct
                                   expansion *layer-cst*))
                   (*layer* layer)
                   (*layer-cst* expansion-cst)
                   (*expand-prefix* chain)
                   (*expand-here* (expansion-targets expansion chain)))
              (walk expansion-cst env)))
          (nodes (reverse (layer-nodes layer))))
      (multiple-value-bind (text ranges)
          (expansion-printer-bindings
           (lambda ()
             (swank/tracking-printer:print-tracking
              expansion (mapcar #'node-object nodes) :printer *printer*)))
        (setf (layer-text layer) text
              (layer-nodes layer) nodes)
        (loop for node in nodes
              for range across ranges
              ;; The layer's own coordinates.  Where the printer could
              ;; not place a node -- an atom, which it does not locate --
              ;; the node has no text of its own in this layer.
              do (if range
                     (setf (node-start node) (car range)
                           (node-end node) (cdr range)
                           (node-text node) (subseq text (car range) (cdr range)))
                     (setf (node-start node) nil
                           (node-end node) nil
                           (node-text node) nil)))
        (assign-hosts nodes))
      instrumented)))

(defun assign-hosts (nodes)
  "Give each unplaceable node the smallest placed one around it.

The printer marks conses, not atoms, so a variable the user wrote inside
a macro call gets no place in the printed expansion.  It is still on
screen -- inside the form that holds it -- and still a step point, so it
borrows that form's place rather than dropping out of the layer while
the expansion is showing.  Containment is judged in the source, where
both have coordinates; NODE-DISPLAY-RANGE then reads the host's place in
the layer."
  (let ((placed (remove-if-not (lambda (node)
                                 (and (node-start node)
                                      (node-source-start node)
                                      (node-source-end node)))
                               nodes)))
    (dolist (node nodes)
      (unless (node-start node)
        (let ((start (node-source-start node))
              (end (node-source-end node))
              (best nil))
          (when (and start end)
            (dolist (other placed)
              (when (and (<= (node-source-start other) start)
                         (<= end (node-source-end other))
                         (or (null best)
                             (< (- (node-end other) (node-start other))
                                (- (node-end best) (node-start best)))))
                (setf best other)))
            (setf (node-host node) best)))))))

(defun walk-macro-call (source elements env)
  "A macro call the walker has no rule for.

Expanded and walked as a layer of its own, whether or not anyone has
asked to see it.  What that buys is that showing the expansion later --
in the middle of stepping, even -- is a matter of display alone: the
step points are already in the compiled code, waiting for the layer to
become visible.  The forms the user wrote inside it keep their place in
the definition as well, and stop whether or not the expansion is
showing."
  (declare (ignore elements))
  (if (not (expandable-p source))
      (values (raw source) :macro)
      (let ((expansion (handler-case (macroexpand-1 (raw source))
                         (error () nil))))
        (if (null expansion)
            (values (raw source) :macro)
            (multiple-value-bind (start end) (source-range source)
              (let ((call-node (register-node :macro start end
                                              (when (and *source* start end)
                                                (subseq *source* start end)))))
                (setf (node-layer call-node) *layer*
                      (node-object call-node) (raw source)
                      (node-source-start call-node) start
                      (node-source-end call-node) end
                      (node-source-text call-node) (node-text call-node))
                (push call-node (layer-nodes *layer*))
                (push call-node *walked-nodes*)
                ;; The call is the step point; the expansion is what it
                ;; runs.  WRAP is not used here because the node has to
                ;; exist before the expansion can point back at it.
                (values `(%step-macro ,(node-id call-node) ,*context-var*
                                      ,(walk-expansion expansion env call-node
                                                       (call-path source)
                                                       (requested-p source)))
                        :no-wrap)))))))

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

(defun variable-reference-p (object)
  "True if OBJECT, met where a value is wanted, reads a variable.
Constants are not worth stopping at: their value is on the screen."
  (and (symbolp object)
       object
       (not (keywordp object))
       (not (eq object t))
       (not (constantp object))))

(defun walk (cst env)
  "Instrument CST, which stands in a position whose value is used."
  (cond
    ((compoundp cst)
     ;; Inside a form the user wrote, the nodes below are the reader's
     ;; own, so what they say about themselves is exact.
     (multiple-value-bind (form kind)
         (let ((*in-source* (source-form-p cst)))
           (walk-compound cst env))
       (if (eq kind :no-wrap)
           form
           (wrap cst form kind))))
    ((and (variable-reference-p (raw cst))
          ;; Reconstruction guesses where an atom of an expansion came
          ;; from; only trust it inside a form that was passed on whole.
          *in-source*
          (source-form-p cst))
     (wrap-value cst))
    (t (raw cst))))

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
              ;; A MACROLET expander is not available to MACROEXPAND-1
              ;; here, so these stay whole whatever the policy says.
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
              (walk-macro-call cst elements env))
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

(defun instrument-source (string &key (package *package*) name (evaluate t)
                                      (expansion-depth *expansion-depth*)
                                      (expand *expand*))
  "Instrument the definition in STRING and, unless EVALUATE is false,
install it.  Returns the DEFINITION.

EXPAND says which macro calls to replace by their instrumented
expansions: NIL for none, T for all of them, or a list of (START . END)
ranges naming the calls the user asked to see expanded.  EXPANSION-DEPTH
bounds how far that nesting goes."
  (swank/stepper-reader:ensure-reader)
  (let ((*package* package))
    (multiple-value-bind (cst index bridged)
        (swank/stepper-reader:read-cst-from-string string)
      (declare (ignore index))
      (let* ((*bridged* bridged)
             (*source* string)
             (*layer-cst* cst)
             (*in-source* t)
             (*expansion-depth* expansion-depth)
             (*expand* expand)
             (*walked-nodes* '())
             (*entry-nodes* '())
             (*context-var* nil)
             (outermost (let ((layer (make-layer 0 nil nil '())))
                          ;; Set before the walk: expanding everything
                          ;; needs to find paths against it.
                          (setf (layer-form layer) (raw cst))
                          layer))
             (*layer* outermost)
             (*layers* (list outermost))
             (*expand-prefix* '())
             (*expand-here* (expansion-targets (raw cst) '()))
             (form (let ((walked (walk cst (make-env))))
                     ;; A definition gets its frame from the lambda it
                     ;; expands to; anything else needs one here, so
                     ;; that stepping it has a session to keep its mode
                     ;; in.
                     (if (definition-name-from-form (raw cst))
                         walked
                         `(%frame ,walked))))
             (name (or name (definition-name-from-form (raw cst))))
             (layers *layers*)
             (definition (make-definition name string package layers form)))
        (setf (definition-entry definition) (first *entry-nodes*))
        (setf (layer-text outermost) string
              (layer-visible outermost) t)
        (dolist (layer layers)
          (setf (layer-nodes layer)
                (sort (coerce (layer-nodes layer) 'list) #'node-precedes-p)))
        (dolist (node *walked-nodes*)
          (setf (node-definition node) definition))
        (when evaluate
          (setf (definition-installed definition)
                (installed-object name (eval form))))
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
      (dolist (layer (definition-layers definition))
        (dolist (node (layer-nodes layer))
          (setf (node-breakpoint node) nil)))
      (when (definition-entry definition)
        (setf (node-breakpoint (definition-entry definition)) nil))
      (remhash name *definitions*)
      t)))

(defun uninstrument-all ()
  "Put every instrumented definition back."
  (mapc #'uninstrument (mapcar #'definition-name (instrumented-definitions))))

(provide :swank-stepper-walk)
