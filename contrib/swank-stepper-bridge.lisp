;;; swank-stepper-bridge.lisp -- reading code that uses custom reader macros
;;
;; Author: Luís Oliveira <luismbo@gmail.com>
;; License: Public Domain
;;
;;; Description:
;;
;; Eclector reads with its own readtable, which knows the standard
;; macro characters and nothing else.  A buffer that uses
;; named-readtables, cl-interpol, or an implementation's own syntax
;; extension would simply not read, and the stepper would have to refuse
;; to instrument it.
;;
;; So bridge the two: copy Eclector's readtable, and for every macro
;; character the host readtable defines that Eclector does not, install
;; a function that hands the stream to the host's reader macro.  Eclector
;; keeps reading the code it understands, with a source range for every
;; node; what the host reads comes back as one object whose range is
;; exactly the characters it consumed.
;;
;; The catch is that we learn nothing about the inside of that object --
;; there is no telling which parts of `#{...}' were subforms and which
;; were data.  Objects the host reader produced are therefore recorded,
;; and the walker treats them as opaque: one step point covering the
;; whole thing, like an unexpanded macro call.
;;
;; This file names the vendored packages, so it is loaded with them, on
;; demand -- never at Swank startup.

(defpackage swank/stepper-bridge
  (:use cl)
  (:export #:call-with-host-readtable
           #:make-readtable
           #:*character-limit*))

(in-package swank/stepper-bridge)

(defparameter *character-limit* 128
  "How far up the character codes to look for host macro characters.
Common Lisp offers no way to enumerate a readtable, so they have to be
found by asking about each character in turn; the interesting ones are
all ASCII.")

(defvar *bridged* nil
  "Objects produced by the host's reader macros during the current read.")

(defun record (object)
  ;; Only conses are worth recording: an atom is never a step point, so
  ;; the walker would treat it as opaque anyway, and EQ on atoms would
  ;; not be trustworthy if it did.
  (when (and *bridged* (consp object))
    (setf (gethash object *bridged*) t))
  object)

(defun read-with-host (host stream prefix)
  "Let the host reader read the object PREFIX begins, from STREAM.

Calling the reader macro directly does not work: a reader macro is
entitled to call READ or READ-DELIMITED-LIST with RECURSIVE-P true, and
that is an error outside a host read -- which is exactly where we would
be, since Eclector is doing the reading.  So put the characters Eclector
has already consumed back in front of the stream and let the host read
the whole object, reader macro and all.

The cost is that label state does not cross the boundary: a #1= in code
the host reads cannot refer to one Eclector read, or the other way
round."
  (let ((*readtable* host))
    (read (make-concatenated-stream (make-string-input-stream prefix) stream)
          t nil nil)))

(defun bridge-macro-function (host)
  "An Eclector reader macro that defers to the host's."
  (lambda (stream char)
    (record (read-with-host host stream (string char)))))

(defun bridge-dispatch-function (host disp-char)
  "An Eclector dispatch reader macro that defers to the host's.
Eclector has already read the dispatch character, the infix parameter
and the sub-character, so they go back in front of the stream."
  (lambda (stream sub-char parameter)
    (record (read-with-host
             host stream
             (format nil "~C~@[~D~]~C" disp-char parameter sub-char)))))

(defun eclector-defines-p (readtable char)
  (nth-value 0 (swank/eclector.readtable:get-macro-character readtable char)))

(defun eclector-defines-dispatch-p (readtable disp-char sub-char)
  (nth-value 0 (ignore-errors
                (swank/eclector.readtable:get-dispatch-macro-character
                 readtable disp-char sub-char))))

(defun bridge-dispatch-characters (readtable host disp-char)
  "Bridge the sub-characters of DISP-CHAR that only the host defines."
  (dotimes (code *character-limit*)
    (let ((sub-char (code-char code)))
      (when (and sub-char (not (digit-char-p sub-char)))
        (let ((function (ignore-errors
                         (get-dispatch-macro-character disp-char sub-char host))))
          (when (and function
                     (not (eclector-defines-dispatch-p readtable disp-char sub-char)))
            (swank/eclector.readtable:set-dispatch-macro-character
             readtable disp-char sub-char
             (bridge-dispatch-function host disp-char))))))))

(defun make-readtable (&optional (host *readtable*))
  "An Eclector readtable that falls back to HOST for what it does not know.
Where both define a character, Eclector wins: its version of `(', `''
and `#'' is what records source locations for the subforms."
  (let ((readtable (swank/eclector.readtable:copy-readtable
                    swank/eclector.reader:*readtable*)))
    (setf (swank/eclector.readtable:readtable-case readtable)
          (readtable-case host))
    (dotimes (code *character-limit*)
      (let ((char (code-char code)))
        (when char
          (multiple-value-bind (function non-terminating-p)
              (get-macro-character char host)
            (when (and function (not (eclector-defines-p readtable char)))
              (swank/eclector.readtable:set-macro-character
               readtable char (bridge-macro-function host)
               non-terminating-p))))))
    ;; A dispatching character the host added -- say `$' -- arrives as an
    ;; ordinary macro character above, and its own dispatcher sorts out
    ;; the sub-character.  Only `#' needs its sub-characters merged,
    ;; because Eclector has its own table for those.
    (bridge-dispatch-characters readtable host #\#)
    readtable))

(defun call-with-host-readtable (host thunk)
  "Call THUNK with Eclector reading through a bridge to HOST.
Returns the list of THUNK's values and a table of the objects the host's
reader macros produced.  The values come back as a list because the
reader returns a different number of them depending on which entry point
was called, and the table has to be findable either way."
  (let ((*bridged* (make-hash-table :test #'eq))
        (swank/eclector.reader:*readtable* (make-readtable host)))
    (values (multiple-value-list (funcall thunk)) *bridged*)))

(provide :swank-stepper-bridge)
