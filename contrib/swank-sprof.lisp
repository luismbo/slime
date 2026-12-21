;;; swank-sprof.lisp
;;
;; Authors: Juho Snellman
;;
;; License: MIT
;;

(in-package :swank)

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-sprof))

#+sbcl(progn

(defvar *call-graph* nil)
(defvar *node-numbers* nil)
(defvar *number-nodes* nil)

(defun frame-name (name)
  (if (consp name)
      (case (first name)
        (#.(loop for name in '(#:xep #:tl-xep #:&more-processor
                               #:top-level-form #:&optional-processor)
                 when (find-symbol (string name) :sb-c)
                 collect it)
         (second name))
        (sb-pcl::fast-method
         (cdr name))
        ((flet labels lambda)
         (let* ((in (member :in name)))
           (if (stringp (cadr in))
               (append (ldiff name in) (cddr in))
               name)))
        (t
         name))
      name))

(defun pretty-name (name)
  (let ((*package* (find-package :common-lisp-user))
        (*print-right-margin* most-positive-fixnum))
    (format nil "~S" (frame-name name))))

(defun samples-percent (count)
  (sb-sprof::samples-percent *call-graph* count))

(defun node-values (node)
  (values (pretty-name (sb-sprof::node-name node))
          (samples-percent (sb-sprof::node-count node))
          (samples-percent (sb-sprof::node-accrued-count node))))

(defun filter-swank-nodes (nodes)
  (let ((swank-packages (loop for package in (list-all-packages)
                              when (search "SWANK" (package-name package) :test #'char-equal)
                              collect package)))
    (remove-if (lambda (node)
                 (let ((name (sb-sprof::node-name node)))
                   (typecase name
                     (symbol
                      (member (symbol-package name) swank-packages
                              :test #'eq))
                     (cons name
                      (find-if (lambda (x)
                                 (and (symbolp x)
                                      (member (symbol-package x) swank-packages
                                              :test #'eq)))
                               name)))))
               nodes)))

(defun serialize-call-graph (&key exclude-swank (sort 'cumul))
  (let ((nodes (sb-sprof::call-graph-flat-nodes *call-graph*)))
    (when exclude-swank
      (setf nodes (filter-swank-nodes nodes)))
    (setf nodes (sort (copy-list nodes) #'>
                      :key (ecase sort
                             (swank-io-package::self #'sb-sprof::node-count)
                             (swank-io-package::cumul #'sb-sprof::node-accrued-count))))
    (setf *number-nodes* (make-hash-table))
    (setf *node-numbers* (make-hash-table))
    (loop for node in nodes
          for i from 1
          with total = 0
          collect (multiple-value-bind (name self cumulative)
                      (node-values node)
                    (setf (gethash node *node-numbers*) i
                          (gethash i *number-nodes*) node)
                    (incf total self)
                    (list i name self cumulative total)) into list
          finally (return
                    (let ((rest (- 100 total)))
                      (return (append list
                                      `((nil "Elsewhere" ,rest nil nil)))))))))

(defslimefun swank-sprof-get-call-graph (&key exclude-swank sort)
  (when (setf *call-graph* (sb-sprof:report :type nil))
    (serialize-call-graph :exclude-swank exclude-swank :sort sort)))

(defslimefun swank-sprof-expand-node (index)
  (let* ((node (gethash index *number-nodes*)))
    (labels ((caller-count (v)
               (loop for e in (sb-sprof::vertex-edges v) do
                     (when (eq (sb-sprof::edge-vertex e) node)
                       (return-from caller-count (sb-sprof::call-count e))))
               0)
             (serialize-node (node count)
               (etypecase node
                 (sb-sprof::cycle
                  (list (sb-sprof::cycle-index node)
                        (sb-sprof::cycle-name node)
                        (samples-percent count)))
                 (sb-sprof::node
                  (let ((name (node-values node)))
                    (list (gethash node *node-numbers*)
                          name
                          (samples-percent count)))))))
      (list :callers (loop for node in
                           (sort (copy-list (sb-sprof::node-callers node)) #'>
                                 :key #'caller-count)
                           collect (serialize-node node
                                                   (caller-count node)))
            :calls (let ((edges (sort (copy-list (sb-sprof::vertex-edges node))
                                      #'>
                                      :key #'sb-sprof::call-count)))
                     (loop for edge in edges
                           collect
                           (serialize-node (sb-sprof::edge-vertex edge)
                                           (sb-sprof::call-count edge))))))))

(defslimefun swank-sprof-disassemble (index)
  (let* ((node (gethash index *number-nodes*))
         (debug-info (sb-sprof::node-debug-info node)))
    (with-output-to-string (s)
      (typecase debug-info
        (sb-impl::code-component
         (sb-disassem::disassemble-memory (sb-vm::code-instructions debug-info)
                                          (sb-vm::%code-code-size debug-info)
                                          :stream s))
        (sb-di::compiled-debug-fun
         (let ((component (sb-di::compiled-debug-fun-component debug-info)))
           (sb-disassem::disassemble-code-component component :stream s)))
        (t `(:error "No disassembly available"))))))

(defslimefun swank-sprof-source-location (index)
  (let* ((node (gethash index *number-nodes*))
         (debug-info (sb-sprof::node-debug-info node)))
    (or (when (typep debug-info 'sb-di::compiled-debug-fun)
          (let* ((component (sb-di::compiled-debug-fun-component debug-info))
                 (function #-#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                           (sb-kernel::%code-entry-points component)
                           #+#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                           (sb-kernel:%code-entry-point component 0)))
            (when function
              (find-source-location function))))
        `(:error "No source location available"))))

(defun timeline-supported-p ()
  "Whether sb-sprof can record when samples are taken, which
the profile views use."
  (member (find-symbol "TIMELINE" :sb-sprof)
          (sb-kernel:%fun-lambda-list #'sb-sprof:start-profiling)
          :key (lambda (parameter)
                 (if (consp parameter) (first parameter) parameter))))

(defslimefun swank-sprof-start (&key (mode :cpu))
  (if (timeline-supported-p)
      (sb-sprof:start-profiling :mode mode :timeline t)
      (sb-sprof:start-profiling :mode mode)))

(defslimefun swank-sprof-stop ()
  (sb-sprof:stop-profiling))

)

;;;; Every sampled stack, for the profile views of eprof
;;
;; Rather than a call graph, as the code above makes, this sends Emacs
;; every stack that a statistical profiler sampled, so that eprof can
;; build trees, invert them and apply transforms (as the Firefox Profiler
;; does) without further round trips.
;;
;; Only the last section depends on the Lisp implementation.  See
;; "Interface to the profiler" for what it has to define.

(defpackage :swank-sprof
  (:use :cl)
  (:import-from :swank :defslimefun)
  (:export #:get-profile
           #:function-disassemble
           #:function-source-location
           #:function-source-locations
           #:profile-demo))

(in-package :swank-sprof)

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
;;;   (COUNTERS)
;;;     Return a list of what was counted over that run, such as the
;;;     memory in use, each a plist:
;;;       :NAME         a string
;;;       :DESCRIPTION  a string, or NIL
;;;       :KIND         :LEVEL if values are how much there was then, or
;;;                     :RATE if they are how much was added since the
;;;                     previous sample
;;;       :UNIT         :BYTES, :PERCENT or :NUMBER
;;;       :THREAD       the thread to show it with, or NIL for the main
;;;                     thread, as for something of the whole process
;;;       :SAMPLES      a list of (TIME VALUE), in order, TIME as
;;;                     samples' WALL-TIME
;;;
;;;   (THREAD-NAME THREAD)
;;;     Return a string, or NIL.
;;;
;;;   (THREAD-INFO THREAD)
;;;     Return a plist of what is known of it, any of these keys:
;;;       :PID      the id of its process, a number or a string
;;;       :PROCESS  the name of its process
;;;       :TID      its own id
;;;       :MAIN     true if it is its process's main thread
;;;     The Firefox Profiler shows threads by process, with the main
;;;     thread of each as the process.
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

The result is a plist, which the Emacs package eprof displays:
  :SOURCE     :SLIME, telling eprof where the profile came from
  :PRODUCT    the name and version of this Lisp
  :MODE       the sampling mode (:CPU, :ALLOC or :TIME)
  :INTERVAL   the sampling interval, in seconds
  :THREADS    a list of thread names
  :THREAD-INFO  a plist for each thread: see THREAD-INFO above
  :FUNCTIONS  a list of (NAME PACKAGE KIND), indexed by function id;
              KIND is :LISP, :FOREIGN, :ASSEMBLY or :UNKNOWN
  :GROUP-LABEL  \"package\", as functions are grouped by package
  :INTERNAL-GROUPS  the names of those of the functions' packages that
              are part of the implementation, or COMMON-LISP
  :HIDEABLE   (\"Swank\" . \"swank\"): eprof can hide the frames of
              packages whose names match \"swank\", ignoring case
  :CASE-FOLDED  T: the names of Lisp functions can be shown in lower case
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
  :COUNTERS   a plist for each counter, such as of the memory in use:
              :NAME, :DESCRIPTION, :KIND (:ACCUMULATED, if counts add up
              to a level, or :RATE), :UNIT (:BYTES, :PERCENT or
              :NUMBER), :THREAD (an index), :TIMES (microseconds since
              profiling started) and :COUNTS (what changed by then)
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
          (thread-infos '())
          (counts (make-hash-table :test 'equal))
          (order '())
          (timed '())
          (markers '())
          (records-markers (markers-supported-p))
          (counters '()))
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
                       (push (thread-info thread) thread-infos)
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
                   markers))))
        ;; Neither are counters.
        (when timed
          (let ((main (or (position-if (lambda (info) (getf info :main))
                                       (reverse thread-infos))
                          0)))
            (setf counters
                  (loop for counter in (counters)
                        for samples = (getf counter :samples)
                        when samples
                          collect (counter-plist
                                   counter
                                   (or (gethash (getf counter :thread)
                                                thread-ids)
                                       main)))))))
      (setf timed (stable-sort (nreverse timed)
                               (lambda (a b)
                                 (or (< (second a) (second b))
                                     (and (= (second a) (second b))
                                          (< (first a) (first b)))))))
      (list :source :slime
            :product (format nil "~A ~A" (lisp-implementation-type)
                             (lisp-implementation-version))
            :group-label "package"
            :hideable '("Swank" . "swank")
            :case-folded t
            :mode (getf info :mode)
            :interval (getf info :interval)
            :threads (reverse threads)
            :thread-info (reverse thread-infos)
            :functions (reverse functions)
            :internal-groups (remove-if-not
                              (lambda (package)
                                (or (string= package "COMMON-LISP")
                                    (internal-package-p package)))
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
            :counters counters
            :start-time (and timed (getf info :start-time))
            ;; Times are relative to it.
            :profiling-start (and timed 0)))))

(defun counter-plist (counter thread-index)
  "Return COUNTER, as COUNTERS returns it, as GET-PROFILE sends it."
  (destructuring-bind (&key name description kind unit samples
                       &allow-other-keys)
      counter
    (list :name name
          :description description
          :kind (if (eq kind :rate) :rate :accumulated)
          :unit unit
          :thread thread-index
          :times (mapcar #'first samples)
          :counts (if (eq kind :rate)
                      (mapcar #'second samples)
                      (loop for previous = 0 then value
                            for (nil value) in samples
                            collect (- value previous))))))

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
  ;; Nobody asked for these one by one, and for some of SBCL's own
  ;; functions, only the top-level form can be found, with a warning.
  (handler-bind ((warning #'muffle-warning))
    (loop for frame across *frames*
          collect (handler-case (frame-source-location frame)
                    (error (e)
                      `(:error ,(princ-to-string e)))))))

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
    map-markers counters thread-name thread-info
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

(defun counters ()
  (let ((heap-usage (sprof-function "TRACE-HEAP-USAGE"))
        (wall-time (sprof-function "TRACE-WALL-TIME")))
    (when heap-usage
      (let ((points (heap-points heap-usage wall-time)))
        (when points
          (list (list :name "Memory"
                      :description "The heap in use"
                      :kind :level
                      :unit :bytes
                      :samples (loop for (time bytes) in points
                                     collect (list time bytes)))
                (list :name "Allocation"
                      :description "Bytes allocated, per second"
                      :kind :rate
                      :unit :bytes
                      ;; What was allocated is what the heap grew by,
                      ;; plus what GCs freed.
                      :samples (loop with freed = 0
                                     for (time bytes gc-freed) in points
                                     for allocated = (+ bytes freed gc-freed)
                                     for previous = allocated then last
                                     for last = allocated
                                     do (incf freed gc-freed)
                                     collect (list time
                                                   (max 0 (- allocated
                                                             previous)))))))))))

(defun heap-points (heap-usage wall-time)
  "Return how much of the heap was in use over the last run: when each
sample was taken, and before and after each GC.  The result is a list of
(TIME BYTES FREED), in order, where TIME is in microseconds and FREED is
what a GC that ended then freed."
  (let ((points '()))
    (flet ((add (nanoseconds bytes &optional (freed 0))
             (push (list (round nanoseconds 1000) bytes freed) points)))
      (sb-sprof::map-traces
       (lambda (thread trace)
         (declare (ignore thread))
         (let ((time (funcall wall-time trace))
               (bytes (funcall heap-usage trace)))
           (when (and time bytes)
             (add time bytes))))
       sb-sprof::*samples*)
      (when (markers-supported-p)
        (funcall (sprof-function "MAP-MARKERS")
                 (lambda (kind thread name start end data)
                   (declare (ignore thread name))
                   (let ((before (getf data :usage-before))
                         (after (getf data :usage-after)))
                     (when (and (eq kind :gc) before)
                       (add start before)
                       (when (and end after)
                         (add end after (max 0 (- before after))))))))))
    ;; Keep one point at each time: the last, with what was freed.
    (let ((merged '()))
      (dolist (point (stable-sort (nreverse points) #'< :key #'first))
        (let ((last (first merged)))
          (if (and last (= (first last) (first point)))
              (setf (second last) (second point)
                    (third last) (+ (third last) (third point)))
              (push (copy-list point) merged))))
      (nreverse merged))))

(defun thread-name (thread)
  (and thread (sb-thread:thread-name thread)))

(defun thread-info (thread)
  (when thread
    (let ((tid (let ((reader (find-symbol (string '#:thread-os-tid)
                                          :sb-thread)))
                 ;; 0 if unknown, or NIL once the thread finished.
                 (and reader (fboundp reader)
                      (let ((tid (funcall reader thread)))
                        (and (integerp tid) (plusp tid) tid))))))
      (list* :pid (sb-unix:unix-getpid)
             :process (file-namestring
                       (sb-ext:parse-native-namestring
                        (first sb-ext:*posix-argv*)))
             :main (and (sb-thread:main-thread-p thread) t)
             (and tid (list :tid tid))))))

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

(provide :swank-sprof)

(provide :swank-sprof)
