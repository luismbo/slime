;;; swank-stepper.lisp -- the stepper's Emacs interface
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; A frontend for SWANK/STEPPER that talks to Emacs, plus the RPCs
;; slime-stepper.el calls.
;;
;; Stopping at a step point means blocking the thread that got there
;; while Emacs decides what to do.  That is what SLDB does too, so this
;; borrows its shape: send an event, then run a nested request loop so
;; the connection keeps working, and let an RPC from Emacs post the
;; answer back as an event.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (swank:swank-require '(:swank-stepper-reader :swank-stepper-run
                         :swank-stepper-walk)))

(defpackage swank-stepper
  (:use cl)
  (:import-from swank
                #:defslimefun
                #:with-buffer-syntax
                #:send-to-emacs
                #:send-event
                #:wait-for-event
                #:current-thread-id
                #:dcase
                #:eval-for-emacs
                #:invoke-slime-debugger
                #:encode-message
                #:current-socket-io
                #:to-string)
  (:import-from swank/backend #:current-thread)
  (:import-from swank/stepper
                #:frontend
                #:report-hit
                #:read-command
                #:report-finished
                #:report-message
                #:node-id
                #:node-kind
                #:node-start
                #:node-end
                #:node-source-start
                #:node-source-end
                #:node-display-text
                #:node-display-range
                #:layer-visible
                #:node-text
                #:node-breakpoint
                #:node-definition
                #:find-node
                #:set-breakpoint
                #:definition-name
                #:definition-package
                #:redefined-definitions
                #:forget-definition
                #:definition-nodes
                #:definition-entry
                #:definition-source
                #:definition-layers
                #:node-layer
                #:layer-id
                #:layer-text
                #:layer-call
                #:layer-parent
                #:layer-chain
                #:layer-form
                #:layer-nodes
                #:node-object
                #:form-path
                #:context-names
                #:context-value
                #:context-eval
                #:visible-variables)
  (:export #:instrument
           #:expand-node
           #:set-visible
           #:uninstrument
           #:uninstrument-all
           #:instrumented
           #:toggle-breakpoint
           #:stepper-command
           #:stepper-eval
           #:stepper-inspect
           #:stepper-locals
           #:stepper-debugger))

(in-package swank-stepper)


;;;; Definitions, as Emacs sees them
;;;
;;; Emacs holds a marker at the start of the text it sent us, so
;;; everything it needs to point at a subform is that text's id and the
;;; character offsets the reader recorded.

(defvar *definition-ids* (make-hash-table :test #'eq)
  "Definition to the id Emacs knows it by.")

(defvar *definitions-by-id* (make-hash-table :test #'eql))

(defvar *next-definition-id* 0)

(defvar *expanded* (make-hash-table :test #'eq)
  "For each definition, the (START . END) ranges of the macro calls the
user asked to see expanded.  Kept so that expanding a second call does
not collapse the first: instrumenting again has to be told about both.")

(defun definition-id (definition)
  (or (gethash definition *definition-ids*)
      (let ((id (incf *next-definition-id*)))
        (setf (gethash definition *definition-ids*) id
              (gethash id *definitions-by-id*) definition)
        id)))

(defun node-description (node)
  (list :id (node-id node)
        ;; Both coordinate systems: which one Emacs uses depends on
        ;; whether it is showing the expansion this node is in.
        :start (node-start node)
        :end (node-end node)
        :source-start (node-source-start node)
        :source-end (node-source-end node)
        :kind (node-kind node)
        :breakpoint (and (node-breakpoint node) t)))

(defun layer-description (layer)
  (list :id (layer-id layer)
        ;; What Emacs matches a layer by across re-instrumentation:
        ;; layer numbers shift when an expansion is added in the middle.
        :chain (layer-chain layer)
        :text (or (layer-text layer) "")
        ;; The step point whose expansion this is: where Emacs splices
        ;; the text in.
        :call (let ((call (layer-call layer)))
                (when call (node-id call)))
        :parent (let ((parent (layer-parent layer)))
                  (when parent (layer-id parent)))
        :nodes (mapcar #'node-description (layer-nodes layer))))

(defun definition-description (definition)
  (list :id (definition-id definition)
        :name (to-string (definition-name definition))
        ;; So Emacs can find the definition again if its buffer is
        ;; killed and the file visited afresh.
        :source (definition-source definition)
        :layers (mapcar #'layer-description (definition-layers definition))
        ;; The outermost layer's step points, where they always were.
        :nodes (map 'list #'node-description (definition-nodes definition))))


;;;; The frontend

(defclass emacs-frontend (frontend) ())

(defvar *frontend* (make-instance 'emacs-frontend))

(defvar *level* 0
  "Nesting depth of stepper stops, as SLDB counts its levels.")

(defvar *command* nil
  "Where STEPPER-COMMAND leaves the answer for the loop to pick up.")

(defvar *node* nil
  "The step point the stopped thread is at, for the RPCs to work on.")

(defvar *context* nil
  "The lexical context of *NODE*.")

(defun hit-description (node context)
  (let ((definition (node-definition node)))
    (list :thread (current-thread-id)
          :level *level*
          :definition (if definition (definition-id definition) 0)
          :name (if definition (to-string (definition-name definition)) "")
          :node (node-id node)
          :start (node-start node)
          :end (node-end node)
          :source-start (node-source-start node)
          :source-end (node-source-end node)
          :kind (node-kind node)
          ;; A macro call stops on both sides; this is the one before,
          ;; where there is no value yet and expanding still changes
          ;; what gets stepped.
          :before (and swank/stepper:*before-p* t)
          :layer (let ((layer (node-layer node)))
                   (if layer (layer-id layer) 0))
          :text (or (node-display-text node) "")
          ;; A variable stop happens after the read; its value is what
          ;; there is to show.
          :value (when swank/stepper:*value*
                   (handler-case (to-string (first swank/stepper:*value*))
                     (error () "<error printing value>")))
          :locals (locals-description context node))))

(defun locals-description (context &optional node)
  (when context
    (loop for name in (or (visible-variables context node)
                          (and (null node) (context-names context)))
          collect (list (to-string name)
                        (handler-case (to-string (context-value context name))
                          (error () "<error printing value>"))))))

(defmethod report-hit ((frontend emacs-frontend) node context)
  ;; Nothing to do: READ-COMMAND sends the hit, because Emacs has to
  ;; hear about it from inside the loop that will handle its reply.
  (declare (ignore node context)))

(defmethod report-finished ((frontend emacs-frontend))
  (send-to-emacs (list :stepper-finished)))

(defmethod report-message ((frontend emacs-frontend) control &rest arguments)
  (send-to-emacs (list :stepper-message (apply #'format nil control arguments))))

(defmethod read-command ((frontend emacs-frontend) node context)
  "Tell Emacs where we are, then serve requests until it answers."
  (let* ((*level* (1+ *level*))
         (*node* node)
         (*context* context)
         (*command* nil))
    (send-to-emacs (list :stepper-hit (hit-description node context)))
    (unwind-protect
         (loop
           (dcase (wait-for-event `(or (:emacs-rex . _)
                                       (:stepper-answer ,*level*)))
             ((:emacs-rex &rest arguments) (apply #'eval-for-emacs arguments))
             ((:stepper-answer _) (declare (ignore _)) (return *command*))))
      (send-to-emacs (list :stepper-done *level*)))))


;;;; Getting our events past the dispatcher
;;;
;;; SWANK::DISPATCH-EVENT forwards a fixed list of event types to Emacs
;;; and treats anything else as a protocol error, connection and all.
;;; *EVENT-HOOK* runs first, so that is where an event of our own goes.

(defparameter *events*
  '(:stepper-hit :stepper-done :stepper-message
    :stepper-finished :stepper-lost)
  "The events this contrib sends to Emacs.")

;;; Noticing that a definition has been replaced
;;;
;;; Instrumented code is ordinary code: recompiling the definition with
;;; C-c C-c, evaluating it with C-M-x, compiling the file, LOADing it,
;;; typing a DEFUN at the REPL, or another thread doing any of those,
;;; all replace it and take the instrumentation with it.  Emacs would go
;;; on showing the definition as instrumented, and stepping it would
;;; simply never stop.
;;;
;;; Hooking those commands one by one would be a list that is never
;;; finished.  Instead the question is asked where it has a single
;;; answer -- is the object we installed still the one that runs -- and
;;; asked after every request, so that a redefinition is reported before
;;; Emacs can act on what it thinks it knows.  A definition replaced by
;;; a thread of its own is noticed at the next request, which is still
;;; before anything could have shown it.
;;;
;;; The obvious place for this is *PRE-REPLY-HOOK*, where
;;; SYNC-INDENTATION-TO-EMACS keeps Emacs's idea of indentation up to
;;; date, and it is the wrong one: EVAL-FOR-EMACS rebinds that hook
;;; around each request so that a request can add a hook of its own for
;;; its own reply.  A contrib loaded at runtime is loaded *inside* such
;;; a request, so pushing there pushes onto a binding that is unwound as
;;; soon as the SWANK-REQUIRE returns.  *EVENT-HOOK* is not rebound, and
;;; sees the reply go past, which does just as well.

(defun definition-label (definition)
  "DEFINITION's name, printed for Emacs to show.

Not TO-STRING, which prints in *BUFFER-PACKAGE* and so only works inside
a request: this runs on the connection's own thread, where that is not
bound.  The definition knows the package it was read in, which is the
right one to print its name in anyway."
  (handler-case
      (let ((*package* (or (definition-package definition)
                           (find-package '#:common-lisp-user)))
            (*print-readably* nil)
            (*print-circle* nil)
            (*print-level* 3)
            (*print-length* 10))
        (prin1-to-string (definition-name definition)))
    (error () "a definition")))

(defun lost-event ()
  "The :STEPPER-LOST event for definitions that have since been replaced.
NIL when there are none.  Forgets them on the way out: their nodes point
at code that no longer runs.

Errors are swallowed rather than let out.  This runs on the thread that
serves the connection, where an error of ours would take the connection
down with it, and no bug in the stepper is worth that."
  (handler-case
      (let ((lost (redefined-definitions)))
        (when lost
          (let ((ids (mapcar #'definition-id lost))
                (names (mapcar #'definition-label lost)))
            (mapc #'forget-definition lost)
            (list :stepper-lost ids names))))
    (error () nil)))

(defun forward-event (connection event)
  (declare (ignore connection))
  (when (consp event)
    (cond ((member (car event) *events*)
           (encode-message event (current-socket-io))
           t)
          ((eq (car event) :return)
           ;; A request has just finished, so anything it redefined is
           ;; visible now.  NIL, so the reply itself still goes out.
           (let ((lost (lost-event)))
             (when lost (encode-message lost (current-socket-io))))
           nil))))

(pushnew 'forward-event swank::*event-hook*)



;;;; The RPCs Emacs calls

(defun carry-breakpoints (old new)
  "Put OLD's breakpoints back on the corresponding step points of NEW.
Instrumenting again makes new nodes with new ids, but a step point is
still the same one if it covers the same characters of the same layer --
naming the layer by its chain, since layer numbers shift."
  (when (and old (definition-entry old) (definition-entry new))
    (set-breakpoint (definition-entry new)
                    (node-breakpoint (definition-entry old))))
  (when old
    (let ((wanted '()))
      (dolist (layer (definition-layers old))
        (dolist (node (layer-nodes layer))
          (when (node-breakpoint node)
            (push (list (layer-chain layer) (node-start node) (node-end node)
                        (node-text node))
                  wanted))))
      (dolist (layer (definition-layers new))
        (dolist (node (layer-nodes layer))
          (when (member (list (layer-chain layer) (node-start node)
                              (node-end node) (node-text node))
                        wanted :test #'equal)
            (set-breakpoint node)))))))

(defun instrument-with (string expanded &key break-on-entry previous)
  "Instrument STRING with the macro calls named by EXPANDED expanded."
  (let* ((swank/stepper:*printer* #'to-string)
         (definition (swank/stepper:instrument-source
                      string :package *package*
                             :expand expanded
                             ;; One level always, so that any macro call
                             ;; the user wrote can be shown -- and
                             ;; stepped -- without instrumenting again.
                             ;; Deeper only where a chain asks for it.
                             :expansion-depth
                             (max swank/stepper:*expansion-depth*
                                  (reduce #'max expanded :key #'length
                                                         :initial-value 0)))))
    (setf (gethash definition *expanded*) expanded)
    (carry-breakpoints previous definition)
    (when (and break-on-entry (definition-entry definition))
      (set-breakpoint (definition-entry definition)))
    (swank/stepper:arm *frontend*)
    (definition-description definition)))

(defslimefun instrument (string buffer position &optional break-on-entry)
  "Instrument the definition in STRING, which Emacs took from BUFFER at
POSITION.  Returns what Emacs needs to mark up its step points."
  (declare (ignore buffer position))
  (with-buffer-syntax ()
    (handler-case (instrument-with string '() :break-on-entry break-on-entry)
      (error (condition)
        (list :error (princ-to-string condition))))))

(defun node-chain (node)
  "The chain of paths naming NODE's form, from the definition down.
This is what survives instrumenting again: the expansion is consed
afresh, so nothing about the objects does."
  (let ((layer (node-layer node)))
    (when (and layer (layer-form layer))
      (multiple-value-bind (path foundp)
          (form-path (layer-form layer) (node-object node))
        (when foundp
          (append (layer-chain layer) (list path)))))))

(defslimefun set-visible (visible)
  "Record which expansions are on screen; see SET-VISIBLE-LAYERS."
  (set-visible-layers visible)
  t)

(defun expansion-layer-of (definition node-id)
  "The layer holding the expansion of the step point NODE-ID, if there is one."
  (find node-id (definition-layers definition)
        :key (lambda (layer)
               (let ((call (layer-call layer)))
                 (and call (node-id call))))))

(defslimefun expand-node (definition-id node-id)
  "Show the expansion of the macro call NODE-ID.

Usually nothing has to be compiled: the expansion was instrumented when
the definition was, and showing it is a matter of saying so -- which is
why this works in the middle of stepping.  Only an expansion deeper than
the definition was instrumented for needs instrumenting again, and that
cannot reach a call already running."
  (with-buffer-syntax ()
    (handler-case
        (let ((definition (gethash definition-id *definitions-by-id*))
              (node (find-node node-id)))
          (cond
            ((null definition) (list :error "That definition is gone."))
            ((null node) (list :error "That form is gone."))
            ((expansion-layer-of definition node-id)
             (setf (layer-visible (expansion-layer-of definition node-id)) t)
             (definition-description definition))
            (t
             (let ((chain (node-chain node)))
               (if (null chain)
                   (list :error "Cannot find that form to expand it.")
                   (let ((expanded (adjoin chain (gethash definition *expanded*)
                                           :test #'equal)))
                     (instrument-with (definition-source definition) expanded
                                      :previous definition)))))))
      (error (condition)
        (list :error (princ-to-string condition))))))

(defslimefun uninstrument (name)
  "Put back the original definition of NAME, a printed symbol."
  (with-buffer-syntax ()
    (let ((symbol (swank::parse-symbol name)))
      (and symbol (swank/stepper:uninstrument symbol) t))))

(defslimefun uninstrument-all ()
  (swank/stepper:uninstrument-all)
  (swank/stepper:disarm)
  t)

(defslimefun instrumented ()
  "Every instrumented definition, for Emacs to list."
  (with-buffer-syntax ()
    (mapcar #'definition-description (swank/stepper:instrumented-definitions))))

(defslimefun toggle-breakpoint (node-id)
  "Turn the breakpoint on the step point NODE-ID on or off."
  (let ((node (find-node node-id)))
    (when node
      (set-breakpoint node (not (node-breakpoint node)))
      (and (node-breakpoint node) t))))

(defun set-visible-layers (visible)
  "Record which expansions are on screen, as VISIBLE says.
VISIBLE is a list of (DEFINITION-ID LAYER-ID).  Showing an expansion and
stepping through it are the same act, so this is what decides whether
the stepper stops inside one."
  (progn
    (dolist (definition (swank/stepper:instrumented-definitions))
      (let ((id (gethash definition *definition-ids*)))
        (dolist (layer (definition-layers definition))
          (setf (layer-visible layer)
                (or (zerop (layer-id layer))
                    (and id
                         (member (list id (layer-id layer)) visible
                                 :test #'equal)
                         t))))))))

(defslimefun stepper-command (command &optional (visible nil visiblep))
  "Answer the stopped thread's READ-COMMAND with COMMAND.
Posting the answer as an event rather than throwing lets this RPC return
normally, so Emacs still gets its reply.

VISIBLE carries which expansions are on screen at the moment the command
was given, so that expanding or collapsing one while stopped decides
where the very next step stops."
  ;; An empty list means nothing is on screen, which is different from
  ;; not being told; only the second leaves things as they were.
  (when visiblep
    (set-visible-layers visible))
  (setf *command* command)
  (send-event (current-thread) `(:stepper-answer ,*level*))
  t)

(defslimefun stepper-eval (string)
  "Evaluate STRING in the lexical scope of the step point."
  (with-buffer-syntax ()
    (handler-case
        (to-string (context-eval *context* (read-from-string string)))
      (error (condition) (princ-to-string condition)))))

(defslimefun stepper-inspect (&optional string)
  "Open the inspector on the value the step point produced.
With STRING, on the value of that form in the step point's scope.  Has
to run on the stopped thread: the value lives in its dynamic extent."
  (with-buffer-syntax ()
    (let ((object (if string
                      (context-eval *context* (read-from-string string))
                      (first swank/stepper:*value*))))
      (swank::inspect-in-emacs object))))

(defslimefun stepper-locals ()
  "The lexical variables visible at the step point."
  (with-buffer-syntax ()
    (locals-description *context* *node*)))

(defslimefun stepper-debugger ()
  "Enter SLDB from the step point, for a backtrace and the usual tools.
The frames above the stepped one are the stepper's own."
  (with-simple-restart (continue "Return to the stepper.")
    (invoke-slime-debugger
     (make-condition 'simple-condition
                     :format-control "Stepping ~A~@[: ~A~]"
                     :format-arguments
                     (list (if (and *node* (node-definition *node*))
                               (definition-name (node-definition *node*))
                               "a form")
                           (and *node* (node-text *node*)))))))

(provide :swank-stepper)
