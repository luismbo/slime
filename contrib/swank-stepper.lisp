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
                #:report-return
                #:report-message
                #:node-id
                #:node-kind
                #:node-start
                #:node-end
                #:node-text
                #:node-breakpoint
                #:node-definition
                #:find-node
                #:set-breakpoint
                #:definition-name
                #:definition-nodes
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
           #:uninstrument
           #:uninstrument-all
           #:instrumented
           #:toggle-breakpoint
           #:stepper-command
           #:stepper-eval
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
        :start (node-start node)
        :end (node-end node)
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
          :kind (node-kind node)
          :layer (let ((layer (node-layer node)))
                   (if layer (layer-id layer) 0))
          :text (or (node-text node) "")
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

(defmethod report-return ((frontend emacs-frontend) node values)
  (send-to-emacs
   (list :stepper-return (node-id node)
         (if (eq values :non-local-exit)
             "non-local exit"
             (format nil "~{~A~^, ~}"
                     (or (mapcar #'to-string values) '("no values")))))))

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
  '(:stepper-hit :stepper-done :stepper-return :stepper-message)
  "The events this contrib sends to Emacs.")

(defun forward-event (connection event)
  (declare (ignore connection))
  (when (and (consp event) (member (car event) *events*))
    (encode-message event (current-socket-io))
    t))

(pushnew 'forward-event swank::*event-hook*)


;;;; The RPCs Emacs calls

(defun carry-breakpoints (old new)
  "Put OLD's breakpoints back on the corresponding step points of NEW.
Instrumenting again makes new nodes with new ids, but a step point is
still the same one if it covers the same characters of the same layer --
naming the layer by its chain, since layer numbers shift."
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
                             :expansion-depth
                             (if expanded
                                 (reduce #'max expanded :key #'length
                                                        :initial-value 0)
                                 0))))
    (setf (gethash definition *expanded*) expanded)
    (carry-breakpoints previous definition)
    (when (and break-on-entry (plusp (length (definition-nodes definition))))
      (set-breakpoint (aref (definition-nodes definition) 0)))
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

(defslimefun expand-node (definition-id node-id)
  "Instrument the definition again with the macro call NODE-ID expanded.

The expansion has to be compiled into the definition rather than merely
shown, or stepping could not enter it, so this replaces the definition.
A call already running goes on running the code it was compiled with."
  (with-buffer-syntax ()
    (handler-case
        (let ((definition (gethash definition-id *definitions-by-id*))
              (node (find-node node-id)))
          (cond
            ((null definition) (list :error "That definition is gone."))
            ((null node) (list :error "That form is gone."))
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

(defslimefun stepper-command (command)
  "Answer the stopped thread's READ-COMMAND with COMMAND.
Posting the answer as an event rather than throwing lets this RPC return
normally, so Emacs still gets its reply."
  (setf *command* command)
  (send-event (current-thread) `(:stepper-answer ,*level*))
  t)

(defslimefun stepper-eval (string)
  "Evaluate STRING in the lexical scope of the step point."
  (with-buffer-syntax ()
    (handler-case
        (to-string (context-eval *context* (read-from-string string)))
      (error (condition) (princ-to-string condition)))))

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
