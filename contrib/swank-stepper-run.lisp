;;; swank-stepper-run.lisp -- the stepper's runtime
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; Instrumented code is ordinary code with every evaluated subform
;; wrapped in %STEP.  This file is what %STEP calls: the node registry,
;; the rules deciding whether to stop, and the protocol a user interface
;; implements to be told about it.
;;
;; Nothing here knows about Swank or Emacs.  The text-mode frontend in
;; swank-stepper-tty.lisp and the scripted frontend the tests use are
;; both ordinary implementations of the same five generic functions.

(defpackage swank/stepper
  (:use cl)
  (:export
   ;; Instrumenting (swank-stepper-walk.lisp)
   #:*source-locator*
   #:*capture-locals*
   #:instrument
   #:instrument-source
   #:uninstrument
   #:uninstrument-all
   #:instrumented-definitions
   #:redefined-definitions
   #:forget-definition
   #:definition-live-p
   #:find-definition
   #:definition
   #:definition-name
   #:definition-package
   #:definition-source
   #:definition-nodes
   #:definition-entry
   ;; Nodes
   #:node
   #:node-id
   #:node-kind
   #:node-start
   #:node-end
   #:node-text
   #:node-definition
   #:node-breakpoint
   #:node-source-start
   #:node-source-end
   #:node-source-text
   #:node-located-p
   #:node-display-range
   #:node-display-text
   #:node-layer
   #:node-object
   #:layer
   #:layer-id
   #:layer-text
   #:layer-parent
   #:layer-call
   #:layer-chain
   #:layer-visible
   #:layer-form
   #:layer-nodes
   #:form-path
   #:form-at-path
   #:layer-depth
   #:definition-layers
   #:*printer*
   #:*expansion-depth*
   #:find-node
   #:set-breakpoint
   ;; Running
   #:with-stepping
   #:step-form
   #:steppingp
   #:*frontend*
   #:*initial-mode*
   #:arm
   #:disarm
   ;; The frontend protocol
   #:frontend
   #:tty-frontend
   #:step-in-tty
   #:report-hit
   #:read-command
   #:report-trace
   #:report-finished
   #:report-message
   ;; Lexical contexts handed to a frontend
   #:context
   #:context-names
   #:context-value
   #:context-alist
   #:context-eval
   #:visible-variables
   ;; Called by instrumented code
   #:%step
   #:%step-value
   #:%step-macro
   #:*before-p*
   #:%step-result
   #:%frame
   #:*value*))

(in-package swank/stepper)


;;;; Nodes
;;;
;;; A node is one step point: a subform of an instrumented definition,
;;; together with where it came from in the source text.  Instrumented
;;; code refers to nodes by index into *NODES*, so a step point costs
;;; one fixnum in the compiled code.

(defstruct (node (:constructor %make-node (id kind start end text))
                 (:print-object print-node))
  (id 0 :type fixnum)
  ;; :FORM for an ordinary subform, :CALL for a call to an instrumented
  ;; function, :MACRO for an unexpanded macro call, :BODY for the body
  ;; of a definition.
  (kind :form)
  ;; Where the node is in its layer's text, or NIL if the printer could
  ;; not place it.
  start
  end
  ;; Where the user wrote it, for a form a macro passed on rather than
  ;; built.  A node of the definition itself has both, the same.  Which
  ;; pair is in force depends on whether the layer is on screen.
  source-start
  source-end
  source-text
  ;; The source text itself, for frontends that do not have the file.
  text
  (breakpoint nil)
  (definition nil)
  ;; Which layer the range belongs to: the definition as the user wrote
  ;; it, or a macro expansion spliced into it.
  (layer nil)
  ;; The form this node was made from.  Only interesting for expansions,
  ;; where the printer has to be told which objects to locate.
  (object nil)
  ;; The smallest form around this one that the printer *could* place in
  ;; the layer, for a node it could not.  See NODE-DISPLAY-RANGE.
  (host nil))

(defun print-node (node stream)
  (print-unreadable-object (node stream :type t)
    (format stream "~D ~A ~@[~S~]" (node-id node) (node-kind node)
            (node-text node))))

(defvar *nodes* (make-array 256 :adjustable t :fill-pointer 0)
  "Every node of every definition instrumented in this image.")

(defun find-node (id)
  (when (< -1 id (fill-pointer *nodes*))
    (aref *nodes* id)))

(defun register-node (kind start end text)
  (let ((node (%make-node (fill-pointer *nodes*) kind start end text)))
    (vector-push-extend node *nodes*)
    node))

(defun set-breakpoint (node &optional (value t))
  "Make :CONTINUE stop at NODE, or stop it doing so when VALUE is NIL."
  (setf (node-breakpoint node) value))


;;;; Layers
;;;
;;; A definition is not always one piece of text.  Expanding a macro
;;; call gives a second piece -- the printed expansion -- with step
;;; points of its own, anchored to the range the call occupied in its
;;; parent.  Emacs shows a layer by splicing its text into the buffer
;;; where the call was, which is exactly what macrostep does.

(defstruct (layer (:constructor make-layer (id parent call chain)))
  (id 0 :type fixnum)
  ;; Whether this expansion's text is on screen.  Expansions are
  ;; instrumented whether or not anyone asks to see them, and this is
  ;; what decides if the stepper stops in one: showing an expansion and
  ;; stepping through it are the same act.
  (visible nil)
  ;; What names this layer no matter how often the definition is
  ;; instrumented again: the path of the macro call it expands, within
  ;; its parent, preceded by the paths that led to the parent.  Layer
  ;; numbers shift when an expansion is added in the middle; a chain
  ;; does not.
  (chain '() :type list)
  ;; The text this layer's ranges are offsets into.  For the outermost
  ;; layer that is the definition's source; for an expansion it is the
  ;; printed expansion, filled in once the walk knows what to print.
  (text nil)
  ;; The layer this one was expanded inside of, and the step point whose
  ;; form was expanded.  Both NIL for the outermost layer.
  parent
  call
  ;; The form this layer's text is a printing of, which paths are
  ;; resolved against.
  (form nil)
  ;; This layer's step points, in source order.
  (nodes '()))

(defun form-path (root object)
  "The path of element indices from ROOT to OBJECT.
The second value says whether it was found at all, because the empty
path is a real answer: a macro that expands into another macro call --
the usual case -- puts that call at the root of its layer.

Paths are how a form inside a macro expansion keeps its name: the
expansion is consed afresh every time the definition is instrumented, so
nothing about the objects survives, but the shape does."
  (labels ((search-in (form path)
             (when (consp form)
               (when (eq form object)
                 (return-from form-path (values (reverse path) t)))
               (loop for tail = form then (cdr tail)
                     for index from 0
                     while (consp tail)
                     do (search-in (car tail) (cons index path))))))
    (search-in root '())
    (values nil nil)))

(defun form-at-path (root path)
  "The form PATH leads to from ROOT, or NIL if it leads nowhere."
  (let ((form root))
    (dolist (index path form)
      (unless (and (consp form) (nthcdr index form))
        (return nil))
      (setf form (nth index form)))))

(defun layer-depth (layer)
  (if (or (null layer) (null (layer-parent layer)))
      0
      (1+ (layer-depth (layer-parent layer)))))


;;;; Lexical contexts
;;;
;;; The walker emits one of these per binding scope: closures over the
;;; variables visible there.  It is how a frontend can show locals, set
;;; them, and evaluate a form as if it stood at the step point -- which
;;; no portable backend interface can offer.

(defstruct (context (:constructor make-context (names getter setter evaluator)))
  (names '() :type list)
  getter
  setter
  evaluator)

(defun context-value (context name)
  "The value of the lexical variable NAME at the step point."
  (funcall (context-getter context) name))

(defun (setf context-value) (value context name)
  (funcall (context-setter context) name value)
  value)

(defun context-alist (context)
  "The visible lexical variables and their values, innermost first."
  (loop for name in (context-names context)
        collect (cons name (context-value context name))))

(defun visible-variables (context node)
  "The variables worth showing at NODE.
A macro's own variables are uninterned: the user cannot name them and
did not write them, so they are noise -- unless the expansion itself is
what is being looked at, where they are there on the screen."
  (when context
    (let ((expansionp (and node
                           (node-layer node)
                           (layer-visible (node-layer node))
                           (plusp (layer-id (node-layer node))))))
      (remove-if-not (lambda (name) (or expansionp (symbol-package name)))
                     (context-names context)))))

(defun context-eval (context form)
  "Evaluate FORM with the lexical variables of the step point in scope.
Assignments to those variables do not propagate back."
  (if context
      (funcall (context-evaluator context) form)
      (eval form)))


;;;; Frontends
;;;
;;; A frontend is anything that answers these.  READ-COMMAND must return
;;; one of :INTO, :NEXT, :OUT, :CONTINUE, :OFF (finish without stepping)
;;; or :QUIT (abandon the computation).

(defclass frontend () ()
  (:documentation "Base class for stepper user interfaces."))

(defgeneric report-hit (frontend node context)
  (:documentation "Tell the user the stepper stopped before NODE.")
  (:method ((frontend t) node context)
    (declare (ignore node context))))

(defgeneric read-command (frontend node context)
  (:documentation "Ask the user what to do next.")
  (:method ((frontend t) node context)
    (declare (ignore node context))
    :continue))

(defgeneric report-trace (frontend node values)
  (:documentation "Say that NODE produced VALUES, without stopping.
What :TRACE does at every step point: a run leaves a transcript instead
of a queue of prompts.  The default writes to *TRACE-OUTPUT*, which
Swank routes to the REPL, which is where a transcript belongs.")
  (:method ((frontend t) node values)
    (format *trace-output* "~&~@[~A ~]=> ~{~S~^, ~}~%"
            (node-display-text node) values)))

(defgeneric report-finished (frontend)
  (:documentation "Tell the user the call being stepped has finished.
Sent when a session that stopped at least once unwinds, so that a
frontend knows when to hand the buffer back.")
  (:method ((frontend t))))

(defgeneric report-message (frontend control &rest arguments)
  (:documentation "Show the user a message.")
  (:method ((frontend t) control &rest arguments)
    (declare (ignore control arguments))))


;;;; Session state
;;;
;;; A session is per-thread and lasts as long as the outermost
;;; instrumented call: entering one binds the mode, so a "step into" does
;;; not leak into the next call, or into another thread.  That is what
;;; makes instrumenting a definition enough on its own -- the next call
;;; to it steps, with no form to wrap it in, as in Edebug.

(defvar *frontend* nil
  "Where step points report to.  NIL means instrumented code runs
straight through, which is what it does until a user interface sets
this.")

(defvar *session* nil
  "True while this thread is inside an instrumented call.")

(defvar *mode* :run
  "One of :INTO, :OVER, :OUT, :RUN or :OFF.
The default, :RUN, stops only at breakpoints, so arming a definition is
a matter of setting one.")

(defvar *initial-mode* :run
  "The mode a session starts in.")

(defvar *depth* 0
  "How many instrumented function bodies this thread is inside.")

(defvar *form-depth* 0
  "How many instrumented forms this thread is inside.
Counting frames is not enough to step over a form: the subforms of the
form being stepped over are evaluated in the same frame it is.")

(defvar *stop-depth* 0
  "The frame depth at which the last :OUT command was given.")

(defvar *stop-form-depth* 0
  "The form depth at which the last :NEXT command was given.")

(defvar *stop-node* nil
  "The step point :HERE is running to.")

(defvar *value* nil
  "The values the form just stopped after produced, as a list.
Every stop is after a form, so there is always something to show.")

(defun inject-value (context string)
  "The values of STRING, read and evaluated in CONTEXT.
What a form produced is replaced by these on its way out."
  (handler-case (multiple-value-list
                 (context-eval context (read-from-string string)))
    (error (condition)
      (report-message *frontend* "Cannot inject: ~A" condition)
      *value*)))

(defvar *stopped* nil
  "Whether this session has stopped anywhere yet.
A session that never stopped has nothing to tell anyone when it ends.")

(defun steppingp ()
  "True if step points in this thread would report to anyone."
  (and *frontend* t))

(defun node-located-p (node)
  "Whether NODE has somewhere to point, as things stand.
A node of a macro expansion has a place in the expansion's text, and --
if the macro passed the form on rather than building it -- a place in
the definition the user wrote.  Which one counts depends on which text
is on screen."
  (multiple-value-bind (start end) (node-display-range node)
    (and start end t)))

(defun node-display-range (node)
  "Where NODE is, in the text that is on screen for it.
The expansion's own coordinates while the expansion is showing, the
definition's while it is not.

The tracking printer can only mark conses, so a variable the user wrote
inside a macro call has no place of its own in the printed expansion.
Showing the expansion must not make it stop being a step point -- asking
to see more should not show less -- so it borrows the place of the
smallest form around it that the printer did mark."
  (if (and (node-layer node) (layer-visible (node-layer node)))
      (let ((host (if (node-start node) node (node-host node))))
        (if host
            (values (node-start host) (node-end host))
            (values nil nil)))
      (values (node-source-start node) (node-source-end node))))

(defun node-display-text (node)
  "The text of NODE as it is on screen.

Taken from the layer through NODE-DISPLAY-RANGE, so that it always says
what that range points at.  A form the user wrote that a macro passed
into its expansion has both: NODE-TEXT is how the user wrote it, while
the expansion on screen is the printer's rendering of it."
  (let ((layer (node-layer node)))
    (if (and layer (layer-visible layer))
        (multiple-value-bind (start end) (node-display-range node)
          (let ((text (layer-text layer)))
            (if (and text start end (<= 0 start end (length text)))
                (subseq text start end)
                (or (node-text node) (node-source-text node)))))
        (node-source-text node))))

(defun entry-armed-p (id)
  "Whether the frame ID names is to be stepped from its first form."
  (let ((node (and *frontend* (find-node id))))
    (and node (node-breakpoint node) t)))

(defun user-form-in-hidden-expansion-p (node)
  "Whether NODE is a form the user wrote inside an expansion not on screen.

Such a form is nested deep inside the expansion -- (PRINT X) in a LOOP
sits under a BLOCK, a LET and a TAGBODY -- but none of that nesting is
on screen, and stepping over the LOOP was not a request to skip the one
form in it the user actually wrote.  Depth cannot tell the two apart;
whose form it is can.  Once the expansion is shown its nesting is real,
and depth governs again."
  (let ((layer (node-layer node)))
    (and layer
         (plusp (layer-id layer))
         (not (layer-visible layer))
         (node-source-start node)
         t)))

(defun stop-here-p (node)
  ;; The mode test first: it is a comparison, while finding out where a
  ;; node is can walk a layer.  Most step points a run goes past are
  ;; ruled out by the mode.
  (and (stop-for-mode-p node) (node-located-p node)))

(defun stop-for-mode-p (node)
  (ecase *mode*
    (:into t)
    ;; Trace: stop everywhere, but report instead of waiting.
    (:trace t)
    ;; Two axes, and they are not the same question.  Forms nest inside
    ;; forms; frames nest inside frames; a form's subforms are evaluated
    ;; in the frame it is in, so a frame test cannot skip them and a
    ;; form test cannot leave a function.

    ;; Next: no deeper than the form we are at, so its siblings and its
    ;; parents stop and its innards do not.  Except the forms the user
    ;; wrote inside a macro call, which are what stepping one is for.
    (:over (or (<= *form-depth* *stop-form-depth*)
               (user-form-in-hidden-expansion-p node)))
    ;; Up: shallower than the form we are at -- out of it altogether.
    ;; No exception here: "leave this form" means what it says, and
    ;; needs no view about which level we are on.
    (:up (< *form-depth* *stop-form-depth*))
    ;; In: the next stop in a frame deeper than this one.  If nothing
    ;; instrumented is called, this is NEXT, so that asking to step into
    ;; something that turns out not to be a call is not a way to lose
    ;; the rest of the session.
    (:in (or (> *depth* *stop-depth*)
             (<= *form-depth* *stop-form-depth*)))
    ;; Out: back in a caller of the frame we were in.
    (:out (< *depth* *stop-depth*))
    ;; Run to one particular form, wherever it turns up.
    (:here (eql (node-id node) *stop-node*))
    (:run (and (node-breakpoint node) t))
    (:off nil)))

(defun apply-command (command)
  "Set the session mode from a frontend's answer.

A command is a keyword, or a list of one and its argument: (:HERE id)
names the step point to run to, (:INJECT string) the form whose value
replaces the one on its way out."
  (let ((name (if (consp command) (first command) command))
        (argument (when (consp command) (second command))))
    (ecase name
      (:into (setf *mode* :into))
      (:next (setf *mode* :over *stop-form-depth* *form-depth*))
      (:up (setf *mode* :up *stop-form-depth* *form-depth*))
      (:in (setf *mode* :in
                 *stop-depth* *depth*
                 *stop-form-depth* *form-depth*))
      (:out (setf *mode* :out *stop-depth* *depth*))
      (:here (setf *mode* :here *stop-node* argument))
      (:trace (setf *mode* :trace))
      (:continue (setf *mode* :run))
      (:off (setf *mode* :off))
      (:quit (setf *mode* :off)
             (throw 'abort-stepping :quit))))
  command)

(defun stop-at (node context)
  "Hand NODE to the frontend and act on what it says."
  (setf *stopped* t)
  (restart-case
      (if (eq *mode* :trace)
          ;; Tracing: say what happened and carry on, so that a run
          ;; leaves a transcript rather than a queue of prompts.
          (report-trace *frontend* node *value*)
          (loop
            (report-hit *frontend* node context)
            (let ((command (read-command *frontend* node context)))
              ;; Injecting replaces the values on their way out and
              ;; stops again, so the new one can be seen before
              ;; deciding what to do with it.
              (if (and (consp command) (eq (first command) :inject))
                  (setf *value* (inject-value context (second command)))
                  (return (apply-command command))))))
    (step-into ()
      :report "Step into the next form."
      (apply-command :into))
    (step-next ()
      :report "Step over the next form."
      (apply-command :next))
    (step-up ()
      :report "Run until this form is done."
      (apply-command :up))
    (step-in ()
      :report "Step into the next function called."
      (apply-command :in))
    (step-out ()
      :report "Step out of this function."
      (apply-command :out))
    (step-continue ()
      :report "Continue to the next breakpoint."
      (apply-command :continue))
    (stop-stepping ()
      :report "Finish without stepping."
      (apply-command :off))))

;;; The stops
;;;
;;; Every step point stops *after* its form, with the value to show.
;;; Stopping before it as well would double the stops and say only what
;;; the buffer already says; the value is the part that cannot be read
;;; off the screen.  Edebug stops on both sides, CIDER only after, and
;;; after is the one worth copying.
;;;
;;; Before a call is still the natural place for a breakpoint that arms
;;; itself on entry, and reinstating that is a matter of emitting a call
;;; here for the nodes that ask for one.  Nothing asks yet, so nothing
;;; is emitted, and a wrapper costs one call instead of two.

(defmacro %step (id context form)
  "Wrap FORM as the step point ID, with CONTEXT as its lexical scope.
The stop comes after FORM, with the values it produced."
  (let ((values (gensym "VALUES")))
    ;; FORM appears once: writing this as (if *frontend* <instrumented>
    ;; <plain>) would double the code at every level of nesting, which
    ;; is exponential in the depth of the definition.  The price is that
    ;; an instrumented definition pays for the value list and the depth
    ;; binding even when no session is running.  Instrumentation is
    ;; opt-in and reversible, so that is the right side of the trade.
    `(let ((,values (let ((*form-depth* (1+ *form-depth*)))
                      (multiple-value-list ,form))))
       (when *frontend*
         (setf ,values (%after-values ,id ,context ,values)))
       (values-list ,values))))

(defvar *before-p* nil
  "True at the one kind of stop that comes before its form.
A macro call stops on both sides: before, because that is the only
moment at which showing the expansion still changes what gets stepped,
and after, for its value like any other form.")

(defun %before (id context)
  "Stop before a macro call, with nothing to show yet."
  (when *frontend*
    (let ((node (find-node id)))
      (when (and node (stop-here-p node))
        (let ((*value* nil)
              (*before-p* t))
          (stop-at node context)))))
  nil)

(defmacro %step-macro (id context form)
  "Wrap FORM, a macro call the user wrote, as a step point on both sides.

Only a macro call gets a stop before it.  For anything else the buffer
already says what is about to run; for a macro call it does not, and the
stop is the chance to expand it and step what comes out.  Afterwards the
expansion has already run, and expanding it then is too late."
  (let ((values (gensym "VALUES")))
    `(progn
       (when *frontend* (%before ,id ,context))
       (let ((,values (let ((*form-depth* (1+ *form-depth*)))
                        (multiple-value-list ,form))))
         (when *frontend*
           (setf ,values (%after-values ,id ,context ,values)))
         (values-list ,values)))))

(defun %after (id context value)
  "Stop after reading a variable, with its value to show.
Returns what the variable is to have produced, which is what was read
unless the stop injected something else."
  (when *frontend*
    (let ((node (find-node id)))
      (when (and node (stop-here-p node))
        (let ((*value* (list value)))
          (stop-at node context)
          (setf value (first *value*))))))
  value)

(defun %after-values (id context values)
  "Stop after a form produced VALUES, with them to show.
Returns the values the form is to have produced, as a list: the ones it
did, unless the stop injected others."
  (when *frontend*
    (let ((node (find-node id)))
      (when (and node (stop-here-p node))
        (let ((*value* values))
          (stop-at node context)
          (setf values *value*)))))
  values)

(defmacro %step-result (id context &body body)
  "Wrap BODY as a step point that stops after it, showing what it gave.
Used for the body of a definition, which otherwise finishes with nothing
to show: there is no later stop for its value to be reported at."
  (let ((values (gensym "VALUES")))
    `(let ((,values (multiple-value-list (progn ,@body))))
       (when *frontend*
         (setf ,values (%after-values ,id ,context ,values)))
       (values-list ,values))))

(defmacro %step-value (id context form)
  "Wrap FORM, a variable reference, as a step point that stops after it.
Nothing happens before reading a variable; its value is the whole of
what there is to see."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,form))
       (when *frontend*
         (setf ,value (%after ,id ,context ,value)))
       ,value)))

(defmacro %frame (entry &body body)
  "Mark BODY as the body of an instrumented function.
The outermost such frame in a thread starts a session, so that a mode
chosen while stepping lasts exactly as long as the call the user is
stepping through.

ENTRY names a node that stands for the frame itself rather than for any
form in it.  A breakpoint on it means \"start stepping when this is
called\": entry is a property of the call, not of a form, and there is
no stop before a form any more for one to hang on."
  `(if *session*
       ;; A callee's body runs inside the form that called it, so it is
       ;; deeper by both measures: *DEPTH* for stepping out of the
       ;; frame, *FORM-DEPTH* so that stepping over a call does not
       ;; wander into it.  Every stop is after its form now, and reports
       ;; the depth its form sat at, so without this a callee's body
       ;; would look like a sibling of the call.
       (let ((*depth* (1+ *depth*))
             (*form-depth* (1+ *form-depth*)))
         ;; Entered while running to breakpoints: this is the call it
         ;; was waiting for.  Only then -- an armed entry is a
         ;; breakpoint, and a user who has said "finish" or "step over"
         ;; is not asking to be stopped by one.
         (when (and (eq *mode* :run) (entry-armed-p ,entry))
           (setf *mode* :into))
         ,@body)
       (let ((*session* t)
             (*mode* (if (and (eq *initial-mode* :run) (entry-armed-p ,entry))
                         :into
                         *initial-mode*))
             (*depth* 1)
             (*form-depth* 0)
             (*stop-depth* 0)
             (*stop-form-depth* 0)
             (*stop-node* nil)
             (*stopped* nil))
         (unwind-protect
              (catch 'abort-stepping
                ,@body)
           ;; The call being stepped is over; say so, so that a frontend
           ;; can hand the buffer back.
           (when (and *frontend* *stopped*)
             (report-finished *frontend*))))))

(defun call-with-stepping (thunk frontend mode)
  (let ((*frontend* (or frontend *frontend*))
        (*session* t)
        (*mode* mode)
        (*initial-mode* mode)
        (*depth* 0)
        (*form-depth* 0)
        (*stop-depth* 0)
        (*stop-form-depth* 0)
        (*stopped* nil))
    (unwind-protect
         (catch 'abort-stepping
           (funcall thunk))
      (when (and *frontend* *stopped*)
        (report-finished *frontend*)))))

(defmacro with-stepping ((&key frontend (mode :into)) &body body)
  "Evaluate BODY with stepping active, reporting to FRONTEND.
Returns what BODY returns, or :QUIT if the user abandoned it."
  `(call-with-stepping (lambda () ,@body) ,frontend ,mode))

(defun arm (frontend &key (mode :run))
  "Make instrumented code report to FRONTEND from now on, in any thread.
With the default mode it stops only at breakpoints, so instrumenting a
definition and setting one is all it takes to step the next call."
  (setf *frontend* frontend
        *initial-mode* mode
        *mode* mode)
  frontend)

(defun disarm ()
  "Stop reporting to any frontend."
  (setf *frontend* nil))

(defun step-form (form &key frontend (mode :into))
  "Evaluate FORM with stepping active.
Only instrumented definitions have step points, so instrument something
first."
  (with-stepping (:frontend frontend :mode mode)
    (eval form)))

(provide :swank-stepper-run)
