;;; swank-tracking-printer.lisp -- printing a form and where its subforms landed
;;
;; Authors: Jon Oddie <j.j.oddie@gmail.com>
;;          Luís Oliveira <luismbo@gmail.com>
;;
;; License: Public Domain
;;
;;; Description:
;;
;; Print a form, and say which characters of the output each of a set of
;; its subforms occupies.  slime-macrostep uses this to find the macro
;; calls inside an expansion it is about to show; the stepper uses it to
;; give every subform of an expansion a source range, so that stepping
;; through expanded code can highlight it.
;;
;; The trick, which came from swank-macrostep, is a pretty-print
;; dispatch table that writes a private-use character on either side of
;; each tracked subform.  Those markers change the pretty printer's
;; line-breaking decisions, so positions are counted in non-whitespace
;; characters, which are the same in both printings, and then mapped
;; back onto a clean second printing of the same form.
;;
;; Reading the printed text back is not an option, which is why this
;; exists: expansions are full of gensyms, and #:G1 read twice yields
;; two different symbols, so a re-read expansion is not the code that
;; runs.  Here the objects are never re-read -- only printed.

(defpackage swank/tracking-printer
  (:use cl)
  (:export #:print-tracking
           #:tracking-available-p
           #:*marker-limit*))

(in-package swank/tracking-printer)

(defparameter *marker-base* #xe000
  "First of the private-use characters used to mark subforms.")

(defparameter *marker-limit* #x900
  "How many subforms one printing can track: the size of the private-use
range this uses.  Beyond it, subforms simply get no position.")

(defun marker-char-p (char)
  (<= *marker-base* (char-code char) (+ *marker-base* *marker-limit* -1)))

(defparameter *whitespace* (mapcar #'code-char '(9 10 13 32)))

(defun whitespacep (char)
  (member char *whitespace*))

(defun tracking-available-p ()
  "False where the tracking pretty printer cannot be used.
The dispatch table below sends CLISP 2.49 into an infinite loop, so
there it is better to have no positions than no output."
  #+clisp nil
  #-clisp t)

(defun make-tracking-dispatch (ids)
  "A pprint dispatch table that marks the conses in the IDS table."
  (let ((original *print-pprint-dispatch*)
        (table (copy-pprint-dispatch)))
    (flet ((marker (object stream)
             (let ((id (gethash object ids)))
               (when id
                 (write-char (code-char (+ *marker-base* id)) stream)))))
      (set-pprint-dispatch 'cons
                           (lambda (stream cons)
                             (marker cons stream)
                             ;; Print as the original table would.
                             (funcall (pprint-dispatch cons original)
                                      stream cons)
                             (marker cons stream))
                           most-positive-fixnum
                           table))
    table))

(defun marker-positions (string count)
  "Where each id's markers are, counted in non-whitespace characters.
Returns a vector of lists, in the order the markers were written."
  (let ((positions (make-array count :initial-element '())))
    (loop with index = 0
          for char across string
          do (cond ((marker-char-p char)
                    (let ((id (- (char-code char) *marker-base*)))
                      (when (< id count)
                        (push index (aref positions id)))))
                   ((whitespacep char))
                   (t (incf index))))
    (map-into positions #'nreverse positions)))

(defun non-whitespace-index (string)
  "A vector mapping non-whitespace character number to index in STRING."
  (let ((index (make-array (length string) :fill-pointer 0)))
    (loop for position from 0
          for char across string
          unless (whitespacep char)
            do (vector-push position index))
    index))

(defun tracked-ids (objects)
  "An EQ table from object to marker id, for as many as can be marked."
  (let ((ids (make-hash-table :test #'eq))
        (id 0))
    (map nil (lambda (object)
               (when (and (consp object)
                          (< id *marker-limit*)
                          (not (nth-value 1 (gethash object ids))))
                 (setf (gethash object ids) id)
                 (incf id)))
         objects)
    ids))

(defun print-tracking (form objects &key (printer #'prin1-to-string))
  "Print FORM, and say where each of OBJECTS ended up in the output.

Returns the printed string and a vector of (START . END) character
ranges, one per element of OBJECTS, in that order.  A range is NIL when
the object was not printed, was printed more than can be tracked, or
when this implementation cannot track at all.

PRINTER does the printing and defaults to PRIN1-TO-STRING; pass
SWANK:TO-STRING to print the way the rest of Swank prints for Emacs.
Apart from *PRINT-PRETTY*, which has to be on for a dispatch table to be
consulted at all, no printer bindings are imposed here: the text is
exactly what the caller would have printed anyway.

Only conses can be tracked: the pretty printer dispatches on type, and
an atom shared between subforms could not be told apart in any case.  An
object printed more than once gets the range of its first appearance.

Two kinds of cons cannot be located.  One that only ever appears as the
tail of a list is never printed as an object of its own, since the
printer dispatches on the whole list.  And the standard dispatch table
has routines for DEFUN, LET, CASE and the like that print some of their
structure themselves without dispatching -- a lambda list, a binding, a
clause -- so those get no range either.  Forms in evaluated position,
which is what code walkers care about, always do."
  (let* ((*print-pretty* t)
         (clean (funcall printer form)))
    (if (not (tracking-available-p))
        (values clean (make-array (length objects) :initial-element nil))
        (let* ((ids (tracked-ids objects))
               (marked (let ((*print-pprint-dispatch*
                               (make-tracking-dispatch ids)))
                         (funcall printer form)))
               (count (hash-table-count ids))
               (markers (marker-positions marked count))
               (index (non-whitespace-index clean)))
          (values clean
                  (map 'vector
                       (lambda (object)
                         (let ((id (and (consp object) (gethash object ids))))
                           (when id
                             (destructuring-bind (&optional start end &rest more)
                                 (aref markers id)
                               (declare (ignore more))
                               (when (and start end
                                          (< start (length index))
                                          (<= 1 end (length index)))
                                 ;; START is the character the form
                                 ;; begins at; END is one past the last
                                 ;; character it occupies.
                                 (cons (aref index start)
                                       (1+ (aref index (1- end)))))))))
                       objects))))))

(provide :swank-tracking-printer)
