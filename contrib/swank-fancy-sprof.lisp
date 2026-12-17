;;; swank-fancy-sprof.lisp --- Every sampled stack, for slime-fancy-sprof
;;
;; License: MIT
;;
;;; Commentary:
;;
;; Rather than a call graph, as swank-sprof does, this sends Emacs
;; every stack that a statistical profiler sampled, so that it can build
;; trees, invert them and apply transforms (as the Firefox Profiler
;; does) without further round trips.
;;
;; Only the last section depends on the Lisp implementation.  See
;; "Interface to the profiler" for what it has to define.
;;
;;; Code:

(defpackage :swank-fancy-sprof
  (:use :cl)
  (:import-from :swank :defslimefun)
  (:export #:get-profile
           #:function-disassemble
           #:function-source-location
           #:function-source-locations
           #:profile-demo))

(in-package :swank-fancy-sprof)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (swank:swank-require :swank-sprof))

;;;; Interface to the profiler
;;;
;;; To support another implementation, define these functions for it in
;;; the last section, and the SWANK:SWANK-SPROF-START and
;;; SWANK:SWANK-SPROF-STOP that slime-sprof's commands call.  FRAME
;;; below is whatever the implementation likes to stand for a function
;;; in a sampled stack.
;;;
;;;   (PROFILE-INFO)
;;;     Stop profiling and return a plist about the last run, or NIL if
;;;     nothing was recorded:
;;;       :MODE        what was sampled: :CPU, :ALLOC or :TIME
;;;       :INTERVAL    the sampling interval, in seconds
;;;       :START-TIME  when profiling started, in milliseconds since the
;;;                    Unix epoch, or NIL if unknown
;;;
;;;   (MAP-SAMPLES FUNCTION)
;;;     Call FUNCTION with these arguments for the samples of that run:
;;;       THREAD     the thread sampled, compared with EQ
;;;       FRAMES     its stack, a list of FRAMEs, outermost first
;;;       COUNT      how many samples this stands for: 1, unless the
;;;                  profiler only has totals
;;;       WALL-TIME  when it was taken, in microseconds since profiling
;;;                  started, or NIL if unknown, as it must be if COUNT
;;;                  isn't 1
;;;       CPU-TIME   the CPU time that the thread had used by then, in
;;;                  microseconds, or NIL if unknown
;;;     Emacs needs WALL-TIME for the timeline and the stack chart; the
;;;     other views do without it.
;;;
;;;   (MARKERS-SUPPORTED-P)
;;;     Whether the profiler can record markers: GCs, calls to traced
;;;     functions and intervals that programs mark.  If not, MAP-MARKERS
;;;     is never called.
;;;
;;;   (MAP-MARKERS FUNCTION)
;;;     Call FUNCTION with these arguments for the markers of that run, in
;;;     the order in which they began:
;;;       KIND    :GC, :TRACE or :USER
;;;       THREAD  the thread that it happened in, or ran the GC
;;;       NAME    a string
;;;       START   when it began, as samples' WALL-TIME
;;;       END     when it ended, or NIL if profiling stopped before
;;;       DATA    a plist.  For GCs, :GENERATION, :USAGE-BEFORE and
;;;               :USAGE-AFTER (in bytes) if known; for traced calls,
;;;               :NON-LOCAL-EXIT, true if they did not return
;;;
;;;   (THREAD-NAME THREAD)
;;;     Return a string, or NIL.
;;;
;;;   (FRAME-DESCRIPTION FRAME)
;;;     Return its function's name, the name of the package it belongs
;;;     to, or NIL, and its kind: :LISP, :FOREIGN, :ASSEMBLY or :UNKNOWN.
;;;     Frames of the same name and kind are the same function.
;;;
;;;   (INTERNAL-PACKAGE-P NAME)
;;;     Whether the package NAME is part of the implementation.
;;;
;;;   (FRAME-SOURCE-LOCATION FRAME)
;;;     Return its function's source location, or (:ERROR MESSAGE).
;;;
;;;   (FRAME-DISASSEMBLY FRAME)
;;;     Return its function's disassembly, a string.

;;;; Profiles

(defvar *frames* (make-array 0 :adjustable t :fill-pointer t)
  "A frame of each function that GET-PROFILE last sent, indexed by its id.")

(defslimefun get-profile ()
  "Return every sampled stack of the last profiling run, or NIL if none.

The result is a plist:
  :IMPLEMENTATION  the name and version of this Lisp
  :MODE       the sampling mode (:CPU, :ALLOC or :TIME)
  :INTERVAL   the sampling interval, in seconds
  :THREADS    a list of thread names
  :FUNCTIONS  a list of (NAME PACKAGE KIND), indexed by function id;
              KIND is :LISP, :FOREIGN, :ASSEMBLY or :UNKNOWN
  :INTERNAL-PACKAGES  the names of those of the functions' packages that
              are part of the implementation
  :STACKS     a list of (FUNCTION-ID PREFIX), indexed by stack id, where
              PREFIX is the id of the stack of the caller, or NIL for
              an outermost frame
  :SAMPLES    a list of (STACK-ID THREAD-INDEX COUNT)
  :TIMELINE   the samples of each thread in the order they were taken,
              as a list of (STACK-ID THREAD-INDEX COUNT) where COUNT is
              the number of consecutive identical samples.  Only samples
              whose time is known are included.
  :WALL-TIMES when each sample of the timeline was taken, one by one, in
              microseconds since profiling started
  :CPU-TIMES  the CPU time that the sample's thread had used by then, in
              microseconds, or NIL if unknown
  :MARKERS    a list of (KIND THREAD-INDEX NAME START END DATA): see
              MAP-MARKERS above.  Times are in microseconds since
              profiling started.  A GC's THREAD-INDEX is NIL if its thread
              has no samples, and its DATA has the thread's name as :THREAD
  :RECORDS-MARKERS  whether this Lisp can record markers
  :START-TIME when profiling started, in milliseconds since the Unix
              epoch, or NIL if unknown"
  (let ((info (profile-info)))
    (unless info
      (return-from get-profile nil))
    (let ((function-ids (make-hash-table :test 'equal))
          (function-names (make-hash-table :test 'equal))
          (functions '())
          (stack-ids (make-hash-table :test 'equal))
          (stacks '())
          (thread-ids (make-hash-table :test 'eq))
          (threads '())
          (counts (make-hash-table :test 'equal))
          (order '())
          (timed '())
          (markers '())
          (records-markers (markers-supported-p)))
      (setf *frames* (make-array 64 :adjustable t :fill-pointer 0))
      (labels ((intern-function (frame)
                 (multiple-value-bind (name package kind)
                     (frame-description frame)
                   (let ((key (list kind name)))
                     (or (gethash key function-ids)
                         (let ((id (fill-pointer *frames*)))
                           ;; Keep displayed names unique.
                           (loop for n from 2
                                 for unique = name
                                   then (format nil "~A <~D>" name n)
                                 unless (gethash unique function-names)
                                   do (setf name unique)
                                      (return))
                           (setf (gethash name function-names) t)
                           (vector-push-extend frame *frames*)
                           (push (list name package kind) functions)
                           (setf (gethash key function-ids) id))))))
               (intern-stack (prefix function-id)
                 (let ((key (cons prefix function-id)))
                   (or (gethash key stack-ids)
                       (progn
                         (push (list function-id prefix) stacks)
                         (setf (gethash key stack-ids)
                               (hash-table-count stack-ids))))))
               (intern-thread (thread)
                 (or (gethash thread thread-ids)
                     (let ((name (or (thread-name thread)
                                     (format nil "Thread ~D"
                                             (1+ (hash-table-count
                                                  thread-ids))))))
                       (push name threads)
                       (setf (gethash thread thread-ids)
                             (hash-table-count thread-ids))))))
        (map-samples
         (lambda (thread frames count wall-time cpu-time)
           (let ((stack nil))
             (dolist (frame frames)
               (setf stack (intern-stack stack (intern-function frame))))
             (when stack
               (let* ((thread-index (intern-thread thread))
                      (key (cons stack thread-index)))
                 (unless (nth-value 1 (gethash key counts))
                   (push key order))
                 (incf (gethash key counts 0) count)
                 (when wall-time
                   (push (list wall-time thread-index stack cpu-time)
                         timed)))))))
        ;; Without times, there is nothing to show markers along with.
        (when (and records-markers timed)
          (map-markers
           (lambda (kind thread name start end data)
             (push (if (eq kind :gc)
                       (list kind (gethash thread thread-ids) name start end
                             (list* :thread (or (thread-name thread)
                                                "an unnamed thread")
                                    data))
                       (list kind (intern-thread thread) name start end data))
                   markers)))))
      (setf timed (stable-sort (nreverse timed)
                               (lambda (a b)
                                 (or (< (second a) (second b))
                                     (and (= (second a) (second b))
                                          (< (first a) (first b)))))))
      (list :implementation (format nil "~A ~A" (lisp-implementation-type)
                                    (lisp-implementation-version))
            :mode (getf info :mode)
            :interval (getf info :interval)
            :threads (reverse threads)
            :functions (reverse functions)
            :internal-packages (remove-if-not
                                #'internal-package-p
                                (remove-duplicates
                                 (remove nil (mapcar #'second functions))
                                 :test #'string=))
            :stacks (reverse stacks)
            :samples (loop for key in (reverse order)
                           collect (list (car key) (cdr key)
                                         (gethash key counts)))
            :timeline (samples-timeline timed)
            :wall-times (mapcar #'first timed)
            :cpu-times (mapcar #'fourth timed)
            :markers (nreverse markers)
            :records-markers (and records-markers t)
            :start-time (and timed (getf info :start-time))))))

(defun samples-timeline (timed)
  "Return the timeline of TIMED, a list of (TIME THREAD-INDEX STACK-ID
CPU-TIME) ordered by thread, then time.  Consecutive identical samples
are merged into (STACK-ID THREAD-INDEX COUNT)."
  (let ((timeline '()))
    (dolist (sample timed)
      (destructuring-bind (time thread-index stack cpu-time) sample
        (declare (ignore time cpu-time))
        (let ((last (first timeline)))
          (if (and last
                   (eql (first last) stack)
                   (eql (second last) thread-index))
              (incf (third last))
              (push (list stack thread-index 1) timeline)))))
    (nreverse timeline)))

(defun function-frame (id)
  (if (and (integerp id) (< -1 id (length *frames*)))
      (aref *frames* id)
      (error "No function ~S in the current profile." id)))

(defslimefun function-disassemble (id)
  (frame-disassembly (function-frame id)))

(defslimefun function-source-location (id)
  (frame-source-location (function-frame id)))

(defslimefun function-source-locations ()
  "Return the source location of every function of the current profile,
indexed by function id, for saving with it."
  (loop for frame across *frames*
        collect (handler-case (frame-source-location frame)
                  (error (e)
                    `(:error ,(princ-to-string e))))))

;;;; Demo

(defslimefun profile-demo ()
  "Profile the program in swank-sprof-demo.lisp, loading it if needed."
  (swank:swank-require :swank-sprof-demo)
  (funcall (find-symbol (string '#:profile) :sprof-demo))
  nil)

;;;; Implementations

#-sbcl
(macrolet ((define-unsupported (&rest names)
             `(progn
                ,@(loop for name in names
                        collect `(defun ,name (&rest arguments)
                                   (declare (ignore arguments))
                                   (error "Viewing profiles from ~A is ~
                                           not supported."
                                          (lisp-implementation-type)))))))
  (define-unsupported profile-info map-samples markers-supported-p
    map-markers thread-name
    frame-description internal-package-p frame-source-location
    frame-disassembly))

;;; SBCL's sb-sprof.  A frame is the debug info it records for a PC.

#+sbcl(progn

(defun sprof-function (name)
  "Return sb-sprof's function NAME, or NIL if this version lacks it."
  (let ((symbol (find-symbol name :sb-sprof)))
    (and symbol (fboundp symbol) (fdefinition symbol))))

(defun profile-info ()
  (unless (fboundp 'sb-sprof::map-traces)
    (error "This SBCL is too old: its sb-sprof lacks MAP-TRACES."))
  (when sb-sprof::*samples*
    ;; This aggregates the raw data, in every SBCL version that has
    ;; MAP-TRACES.
    (sb-sprof:report :type nil)
    (let ((samples sb-sprof::*samples*)
          (start-time (sprof-function "SAMPLES-START-TIME")))
      (list :mode (sb-sprof::samples-mode samples)
            :interval (sb-sprof::samples-sample-interval samples)
            :start-time (and start-time (funcall start-time samples))))))

(defun map-samples (function)
  (let ((wall-time (sprof-function "TRACE-WALL-TIME"))
        (cpu-time (sprof-function "TRACE-CPU-TIME")))
    (flet ((microseconds (reader trace)
             (let ((nanoseconds (and reader (funcall reader trace))))
               (and nanoseconds (round nanoseconds 1000)))))
      (sb-sprof::map-traces
       (lambda (thread trace)
         (let ((frames '()))
           ;; Locations come outermost frame first.
           (sb-sprof::map-trace-pc-locs
            (lambda (debug-info pc-or-offset)
              (declare (ignore pc-or-offset))
              (push debug-info frames))
            trace)
           (funcall function thread (nreverse frames) 1
                    (microseconds wall-time trace)
                    (microseconds cpu-time trace))))
       sb-sprof::*samples*))))

;;; Only some versions of sb-sprof have markers.
(defun markers-supported-p ()
  (and (sprof-function "MAP-MARKERS") t))

(defun map-markers (function)
  (flet ((microseconds (nanoseconds)
           (and nanoseconds (round nanoseconds 1000))))
    (funcall (sprof-function "MAP-MARKERS")
             (lambda (kind thread name start end data)
               (funcall function kind thread (marker-name kind name)
                        (microseconds start) (microseconds end) data)))))

(defun marker-name (kind name)
  "Return NAME, the name of a marker, as a string.
What was traced is named as its function is in samples."
  (cond ((stringp name) (coerce name 'simple-string))
        ((and (eq kind :trace) (typep name '(or symbol cons)))
         (swank::pretty-name name))
        (t (let ((*print-length* 5)
                 (*print-level* 3))
             (handler-case (princ-to-string name)
               (error () "#<error printing marker>"))))))

(defun thread-name (thread)
  (and thread (sb-thread:thread-name thread)))

(defparameter *name-wrappers*
  (loop for (name package) in '(("XEP" "SB-C") ("TL-XEP" "SB-C")
                                ("&MORE-PROCESSOR" "SB-C")
                                ("&OPTIONAL-PROCESSOR" "SB-C")
                                ("TOP-LEVEL-FORM" "SB-C")
                                ("VARARGS-ENTRY" "SB-C")
                                ("HAIRY-ARG-PROCESSOR" "SB-C")
                                ("FAST-METHOD" "SB-PCL")
                                ("SLOW-METHOD" "SB-PCL")
                                ("LAMBDA" "CL") ("FLET" "CL")
                                ("LABELS" "CL") ("SETF" "CL"))
        for symbol = (find-symbol name package)
        when symbol collect symbol))

(defun function-name-package (name)
  "Return the name of the package NAME, a function name, belongs to.
That is the package of the most relevant symbol in it: the function's
own name in a list such as (SETF FOO) or (FAST-METHOD FOO (T)), or the
name of the enclosing function in (LAMBDA () :IN FOO).  Symbols of the
COMMON-LISP package are only used when there are no others."
  (labels ((walk (x ignored)
             (typecase x
               (symbol
                (let ((package (symbol-package x)))
                  (when (and package (not (member package ignored)))
                    (return-from function-name-package
                      (package-name package)))))
               (cons
                (let ((in (member :in x)))
                  (when (and in (cdr in))
                    (walk (second in) ignored)))
                (cond ((not (member (car x) *name-wrappers*))
                       (walk (car x) ignored)
                       (walk (cdr x) ignored))
                      ;; Skip the lambda list.
                      ((not (eq (car x) 'lambda))
                       (walk (cdr x) ignored)))))))
    (walk name (list (find-package :cl) (find-package :keyword)))
    (walk name (list (find-package :keyword)))
    nil))

(defun frame-description (debug-info)
  (flet ((foreign-name (string)
           (let ((prefix "foreign function "))
             (if (and (> (length string) (length prefix))
                      (string= prefix string :end2 (length prefix)))
                 (subseq string (length prefix))
                 string))))
    (typecase debug-info
      (sb-di::debug-fun
       (let ((name (sb-di::debug-fun-name debug-info)))
         (values (swank::pretty-name name)
                 (function-name-package (swank::frame-name name))
                 :lisp)))
      (sb-kernel:code-component
       (values (princ-to-string debug-info) nil :lisp))
      (null
       (values "<unknown>" nil :unknown))
      (symbol
       (values (string debug-info)
               (let ((package (symbol-package debug-info)))
                 (and package (package-name package)))
               :assembly))
      (string
       (values (foreign-name debug-info) nil :foreign))
      (t
       (values (princ-to-string debug-info) nil :unknown)))))

(defun internal-package-p (name)
  (eql (mismatch "SB-" name) 3))

(defun component-source-location (debug-info)
  "Return where the code component of DEBUG-INFO starts, or NIL."
  (let* ((component (sb-di::compiled-debug-fun-component debug-info))
         (function #-#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                   (sb-kernel::%code-entry-points component)
                   #+#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                   (sb-kernel:%code-entry-point component 0)))
    (when function
      (swank/backend:find-source-location function))))

(defun frame-source-location (debug-info)
  "Return the source location of DEBUG-INFO's own definition.
For local functions and lambdas, that is their own form, rather than the
start of the top-level form they belong to.  Fall back to the latter."
  (or (when (typep debug-info 'sb-di::compiled-debug-fun)
        (let ((location
                (ignore-errors
                 (swank/sbcl::code-location-source-location
                  (sb-di:debug-fun-start-location debug-info)))))
          (if (and location (eq (car location) :location))
              location
              (component-source-location debug-info))))
      `(:error "No source location available")))

(defun frame-disassembly (debug-info)
  (with-output-to-string (s)
    (typecase debug-info
      (sb-impl::code-component
       (sb-disassem::disassemble-memory (sb-vm::code-instructions debug-info)
                                        (sb-vm::%code-code-size debug-info)
                                        :stream s))
      (sb-di::compiled-debug-fun
       (let ((component (sb-di::compiled-debug-fun-component debug-info)))
         (sb-disassem::disassemble-code-component component :stream s)))
      (t (write-string "No disassembly available" s)))))

)

(provide :swank-fancy-sprof)
