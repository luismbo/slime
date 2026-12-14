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

(defun debug-info-disassembly (debug-info)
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

(defun debug-info-source-location (debug-info)
  (or (when (typep debug-info 'sb-di::compiled-debug-fun)
        (let* ((component (sb-di::compiled-debug-fun-component debug-info))
               (function #-#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                         (sb-kernel::%code-entry-points component)
                         #+#.(swank/backend:with-symbol '%code-entry-point 'sb-kernel)
                         (sb-kernel:%code-entry-point component 0)))
          (when function
            (find-source-location function))))
      `(:error "No source location available")))

(defslimefun swank-sprof-disassemble (index)
  (debug-info-disassembly
   (sb-sprof::node-debug-info (gethash index *number-nodes*))))

(defslimefun swank-sprof-source-location (index)
  (debug-fun-source-location
   (sb-sprof::node-debug-info (gethash index *number-nodes*))))

;;;; Raw samples, for the call tree, flame graph and sandwich views
;;;
;;; Rather than a call graph, these send Emacs every sampled stack,
;;; so that it can build trees, invert them and apply transforms (as
;;; the Firefox Profiler does) without further round trips.

;;; Debug info of each function sent by SWANK-SPROF-GET-PROFILE,
;;; indexed by function id.
(defvar *profile-debug-infos* (make-array 0 :adjustable t :fill-pointer t))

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
                      ((not (eq (car x) (find-symbol "LAMBDA" "CL")))
                       (walk (cdr x) ignored)))))))
    (walk name (list (find-package :cl) (find-package :keyword)))
    (walk name (list (find-package :keyword)))
    nil))

(defun profile-function-description (debug-info)
  "Return the name, package name and kind of DEBUG-INFO, a PC location's
debug info as recorded by sb-sprof."
  (flet ((foreign-name (string)
           (let ((prefix "foreign function "))
             (if (and (> (length string) (length prefix))
                      (string= prefix string :end2 (length prefix)))
                 (subseq string (length prefix))
                 string))))
    (typecase debug-info
      (sb-di::debug-fun
       (let ((name (sb-di::debug-fun-name debug-info)))
         (values (pretty-name name)
                 (function-name-package (frame-name name))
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

(defun ensure-samples ()
  "Stop profiling and return sb-sprof's samples, ready to be walked, or
NIL if nothing was recorded."
  (when sb-sprof::*samples*
    ;; This aggregates the raw data, in every SBCL version that has
    ;; MAP-TRACES.
    (setf *call-graph* (sb-sprof:report :type nil))
    sb-sprof::*samples*))

(defslimefun swank-sprof-get-profile ()
  "Return every sampled stack of the last profiling run.

The result is a plist:
  :MODE       the sampling mode (:CPU, :ALLOC or :TIME)
  :INTERVAL   the sampling interval, in seconds
  :THREADS    a list of thread names
  :FUNCTIONS  a list of (NAME PACKAGE KIND), indexed by function id;
              KIND is :LISP, :FOREIGN, :ASSEMBLY or :UNKNOWN
  :STACKS     a list of (FUNCTION-ID PREFIX), indexed by stack id, where
              PREFIX is the id of the stack of the caller, or NIL for
              an outermost frame
  :SAMPLES    a list of (STACK-ID THREAD-INDEX COUNT)
  :TIMELINE   the samples of each thread in the order they were taken,
              as a list of (STACK-ID THREAD-INDEX COUNT) where COUNT is
              the number of consecutive identical samples.  Only samples
              with timing information are included: sb-sprof does not
              record the order of the others.  See START-PROFILING's
              :RECORD-TIMING."
  (unless (fboundp 'sb-sprof::map-traces)
    (error "This SBCL is too old: its sb-sprof lacks MAP-TRACES."))
  (let ((samples (ensure-samples)))
    (unless samples
      (return-from swank-sprof-get-profile nil))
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
          (wall-time (let ((symbol (find-symbol "TRACE-WALL-TIME" :sb-sprof)))
                       (and symbol (fboundp symbol) (fdefinition symbol)))))
      (setf *profile-debug-infos*
            (make-array 64 :adjustable t :fill-pointer 0))
      (labels ((intern-function (debug-info)
                 (multiple-value-bind (name package kind)
                     (profile-function-description debug-info)
                   (let ((key (list kind name)))
                     (or (gethash key function-ids)
                         (let ((id (fill-pointer *profile-debug-infos*)))
                           ;; Keep displayed names unique.
                           (loop for n from 2
                                 for unique = name
                                   then (format nil "~A <~D>" name n)
                                 unless (gethash unique function-names)
                                   do (setf name unique)
                                      (return))
                           (setf (gethash name function-names) t)
                           (vector-push-extend debug-info *profile-debug-infos*)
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
                     (let ((name (or (and thread (sb-thread:thread-name thread))
                                     (format nil "Thread ~D"
                                             (1+ (hash-table-count thread-ids))))))
                       (push name threads)
                       (setf (gethash thread thread-ids)
                             (hash-table-count thread-ids))))))
        (sb-sprof::map-traces
         (lambda (thread trace)
           (let ((stack nil))
             ;; Locations come outermost frame first.
             (sb-sprof::map-trace-pc-locs
              (lambda (debug-info pc-or-offset)
                (declare (ignore pc-or-offset))
                (setf stack (intern-stack stack (intern-function debug-info))))
              trace)
             (when stack
               (let* ((thread-index (intern-thread thread))
                      (key (cons stack thread-index))
                      (time (and wall-time (funcall wall-time trace))))
                 (unless (nth-value 1 (gethash key counts))
                   (push key order))
                 (incf (gethash key counts 0))
                 (when time
                   (push (list time thread-index stack) timed))))))
         samples))
      (list :mode (sb-sprof::samples-mode samples)
            :interval (sb-sprof::samples-sample-interval samples)
            :threads (reverse threads)
            :functions (reverse functions)
            :stacks (reverse stacks)
            :samples (loop for key in (reverse order)
                           collect (list (car key) (cdr key)
                                         (gethash key counts)))
            :timeline (samples-timeline timed)))))

(defun samples-timeline (timed)
  "Return the timeline of TIMED, a list of (TIME THREAD-INDEX STACK-ID).
It is ordered by thread, then time, and consecutive identical samples
are merged into (STACK-ID THREAD-INDEX COUNT)."
  (let ((timeline '()))
    (dolist (sample (sort timed (lambda (a b)
                                  (or (< (second a) (second b))
                                      (and (= (second a) (second b))
                                           (< (first a) (first b)))))))
      (destructuring-bind (time thread-index stack) sample
        (declare (ignore time))
        (let ((last (first timeline)))
          (if (and last
                   (eql (first last) stack)
                   (eql (second last) thread-index))
              (incf (third last))
              (push (list stack thread-index 1) timeline)))))
    (nreverse timeline)))

(defun profile-debug-info (id)
  (if (and (integerp id) (< -1 id (length *profile-debug-infos*)))
      (aref *profile-debug-infos* id)
      (error "No function ~S in the current profile." id)))

(defslimefun swank-sprof-function-disassemble (id)
  (debug-info-disassembly (profile-debug-info id)))

(defun debug-fun-source-location (debug-info)
  "Return the source location of DEBUG-INFO's own definition.
For local functions and lambdas, that is their own form, rather than the
start of the top-level form they belong to.  Fall back to the latter."
  (or (when (typep debug-info 'sb-di::compiled-debug-fun)
        (let ((location
                (ignore-errors
                 (swank/sbcl::code-location-source-location
                  (sb-di:debug-fun-start-location debug-info)))))
          (when (and location (eq (car location) :location))
            location)))
      (debug-info-source-location debug-info)))

(defslimefun swank-sprof-function-source-location (id)
  (debug-fun-source-location (profile-debug-info id)))

(defslimefun swank-sprof-function-source-locations ()
  "Return the source location of every function of the current profile,
indexed by function id, for saving with it."
  (loop for debug-info across *profile-debug-infos*
        collect (handler-case (debug-fun-source-location debug-info)
                  (error (e)
                    `(:error ,(princ-to-string e))))))

(defun record-timing-supported-p ()
  "Whether sb-sprof can record when samples are taken, as the timeline
needs."
  (member (find-symbol "RECORD-TIMING" :sb-sprof)
          (sb-kernel:%fun-lambda-list #'sb-sprof:start-profiling)
          :key (lambda (parameter)
                 (if (consp parameter) (first parameter) parameter))))

(defslimefun swank-sprof-start (&key (mode :cpu))
  (if (record-timing-supported-p)
      (sb-sprof:start-profiling :mode mode :record-timing t)
      (sb-sprof:start-profiling :mode mode)))

(defslimefun swank-sprof-stop ()
  (sb-sprof:stop-profiling))

)

(provide :swank-sprof)
