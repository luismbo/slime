;;; swank-stepper-tty.lisp -- a stepper you can drive from a bare REPL
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; The text-mode frontend.  It exists to be usable -- stepping works in
;; any Lisp with no Emacs attached -- and to keep the core honest: the
;; Emacs interface will be another implementation of these same generic
;; functions, not a special case inside them.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package '#:swank/stepper)
    (swank:swank-require :swank-stepper-run)))

(in-package swank/stepper)

(defclass tty-frontend (frontend)
  ((stream :initarg :stream :reader tty-stream :initform *query-io*)
   (context-lines :initarg :context-lines :reader tty-context-lines :initform 2
    :documentation "Source lines to show either side of the current form.")))

(defvar *tty-frontend* nil
  "The frontend STEP uses when none is given.")

(defun tty-frontend ()
  (or *tty-frontend* (setf *tty-frontend* (make-instance 'tty-frontend))))


;;;; Showing where we are

(defun line-and-column (source position)
  "The 1-based line and 0-based column of POSITION in SOURCE."
  (loop with line = 1
        with column = 0
        for index from 0 below (min position (length source))
        do (if (char= (char source index) #\Newline)
               (setf line (1+ line) column 0)
               (incf column))
        finally (return (values line column))))

(defun line-bounds (source line)
  "The start and end index of 1-based LINE in SOURCE."
  (loop with start = 0
        with current = 1
        for index from 0 below (length source)
        do (when (char= (char source index) #\Newline)
             (when (= current line)
               (return-from line-bounds (values start index)))
             (setf current (1+ current) start (1+ index)))
        finally (return (if (= current line)
                            (values start (length source))
                            (values 0 0)))))

(defun print-source-excerpt (stream node)
  "Show the source around NODE, with the form itself marked."
  (multiple-value-bind (start end) (node-display-range node)
    (let* ((layer (node-layer node))
           (source (if (and layer (layer-visible layer))
                       (layer-text layer)
                       (let ((definition (node-definition node)))
                         (and definition (definition-source definition))))))
    (if (not (and source start end))
        (format stream "~&  ~A~%" (or (node-display-text node) "<unknown form>"))
        (let ((first-line (line-and-column source start))
              (last-line (line-and-column source end))
              (context-lines (tty-context-lines (tty-frontend))))
          (loop for line from (max 1 (- first-line context-lines))
                  to (+ last-line context-lines)
                do (multiple-value-bind (line-start line-end)
                       (line-bounds source line)
                     (when (and (zerop line-start) (zerop line-end))
                       (return))
                     (format stream "~&~:[  ~;=>~] ~A~%"
                             (<= first-line line last-line)
                             (mark-line (subseq source line-start line-end)
                                        (when (= line first-line)
                                          (- start line-start))
                                        (when (= line last-line)
                                          (- end line-start)))))))))))

(defun mark-line (line start end)
  "LINE with a marker at START and another at END, either of which may
be NIL when the form does not begin or end on this line."
  (let ((result line))
    ;; Insert the later marker first, so the earlier index stays valid.
    (flet ((insert (index marker)
             (let ((index (max 0 (min index (length result)))))
               (setf result (concatenate 'string (subseq result 0 index) marker
                                         (subseq result index))))))
      (when end (insert end "«"))
      (when start (insert start "»")))
    result))

(defun to-display (object)
  (handler-case (prin1-to-string object)
    (error () "<error printing value>")))

(defun print-locals (stream context &optional node)
  (let ((alist (when context
                 (loop for name in (visible-variables context node)
                       collect (cons name (context-value context name))))))
    (when alist
      (format stream "~&  ~{~{~A = ~S~}~^, ~}~%"
              (mapcar (lambda (entry)
                        (list (car entry)
                              (handler-case (cdr entry)
                                (error () :unavailable))))
                      alist)))))

(defmethod report-hit ((frontend tty-frontend) node context)
  (let* ((stream (tty-stream frontend))
         (definition (node-definition node))
         (layer (node-layer node))
         (source (if (and layer (layer-visible layer))
                     (layer-text layer)
                     (and definition (definition-source definition)))))
    (multiple-value-bind (line column)
        (let ((start (node-display-range node)))
          (if (and source start)
              (line-and-column source start)
              (values nil nil)))
      (format stream "~&~%~@[~A~]~@[:~D~]~@[:~D~]  ~A~@[ => ~A~]~%"
              (and definition (definition-name definition))
              line column
              (case (node-kind node)
                (:macro "macro call")
                (:call "call")
                (:variable "variable")
                (t "form"))
              ;; A variable stop happens after the read, so its value is
              ;; the whole of what there is to say about it.
              (when *value* (to-display (first *value*)))))
    (print-source-excerpt stream node)
    (print-locals stream context node)))

(defmethod report-finished ((frontend tty-frontend))
  (format (tty-stream frontend) "~&  -- finished --~%"))

(defmethod report-message ((frontend tty-frontend) control &rest arguments)
  (format (tty-stream frontend) "~&~?~%" control arguments))


;;;; Reading a command

(defparameter *tty-commands*
  '((#\s :into "step into this form")
    (#\n :next "step over this form")
    (#\o :out "run until this function returns")
    (#\c :continue "run to the next breakpoint")
    (#\f :off "finish without stepping")
    (#\q :quit "abandon the computation")
    (#\t :trace "run on, printing each form and its value")
    (#\e :eval "evaluate a form here")
    (#\j :inject "replace this value with a form's")
    (#\l :locals "show the local variables")
    (#\b :breakpoint "set a breakpoint here")
    (#\? :help "show this list")))

(defun print-help (stream)
  (format stream "~&~:{  ~A  ~A~%~}"
          (mapcar (lambda (entry) (list (first entry) (third entry)))
                  *tty-commands*)))

(defmethod read-command ((frontend tty-frontend) node context)
  (let ((stream (tty-stream frontend)))
    (loop
      (format stream "~&[s]tep [n]ext [o]ut [c]ontinue [f]inish [e]val [q]uit [?] ")
      (finish-output stream)
      (let* ((line (or (read-line stream nil nil) "q"))
             (trimmed (string-left-trim " " line))
             (character (if (zerop (length trimmed)) #\s (char trimmed 0)))
             (entry (assoc (char-downcase character) *tty-commands*)))
        (case (second entry)
          ((nil) (format stream "~&Unknown command ~S.  Type ? for help.~%"
                         character))
          (:help (print-help stream))
          (:locals (print-locals stream context node)
                   (unless context
                     (format stream "~&  no locals here~%")))
          (:breakpoint
           (set-breakpoint node)
           (format stream "~&  breakpoint set on ~A~%" (node-text node)))
          (:eval
           (let ((form (handler-case (read-from-string (subseq trimmed 1) nil nil)
                         (error (condition)
                           (format stream "~&  ~A~%" condition)
                           nil))))
             (if (null form)
                 (format stream "~&  usage: e <form>~%")
                 (format stream "~&  => ~S~%"
                         (handler-case (context-eval context form)
                           (error (condition) condition))))))
          (:inject
           (let ((text (string-trim " " (subseq trimmed 1))))
             (if (zerop (length text))
                 (format stream "~&  usage: j <form>~%")
                 (return (list :inject text)))))
          (t (return (second entry))))))))


;;;; The entry point

(defun step-in-tty (form &key (mode :into))
  "Evaluate FORM with the text-mode stepper.
Instrument something first; only instrumented definitions have step
points."
  (step-form form :frontend (tty-frontend) :mode mode))

(provide :swank-stepper-tty)
