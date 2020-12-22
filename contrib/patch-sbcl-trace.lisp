;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/debug-int.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DI")

(defun fun-debug-fun (fun &key local-name)
  (declare (type function fun))
  (let ((simple-fun (%fun-fun fun)))
    (let* ((name (or local-name (%simple-fun-name simple-fun)))
           (component (fun-code-header simple-fun))
           (res (loop for fmap-entry = (sb-c::compiled-debug-info-fun-map
                                        (%code-debug-info component))
                      then next
                      for next = (sb-c::compiled-debug-fun-next fmap-entry)
                      when (and (equal (sb-c::compiled-debug-fun-name fmap-entry) name)
                                (eq (sb-c::compiled-debug-fun-kind fmap-entry) nil))
                      return fmap-entry
                      while next)))
      (cond (res
             (make-compiled-debug-fun res component))
            ((null local-name)
             ;; KLUDGE: comment from CMU CL:
             ;;   This used to be the non-interpreted branch, but
             ;;   William wrote it to return the debug-fun of fun's XEP
             ;;   instead of fun's debug-fun. The above code does this
             ;;   more correctly, but it doesn't get or eliminate all
             ;;   appropriate cases. It mostly works, and probably
             ;;   works for all named functions anyway.
             ;; -- WHN 20000120
             (debug-fun-from-pc component
                                (function-start-pc-offset simple-fun)))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/early-ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defvar *trace-report-default* 'trace
  "the default value for the :REPORT option to TRACE")

(export '*trace-report-default*)


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/early-ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

;; (define-load-time-global *traced-funs*
;;     (make-hash-table :test 'equal :synchronized t))

(setq *traced-funs* (make-hash-table :test 'equal :synchronized t))

;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/early-ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(define-load-time-global *traced-locals*
    (make-hash-table :test 'equal :synchronized t))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/early-ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(deftype trace-report-type ()
  '(or symbol function))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/early-ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defstruct (trace-info
             (:print-object (lambda (x stream)
                              (print-unreadable-object (x stream :type t)
                                (prin1 (trace-info-what x) stream)))))
  ;; the original representation of the thing traced
  (what nil :type (or function cons symbol))
  ;; Is WHAT a function name whose definition we should track?
  (named nil)
  ;; Is tracing to be done by encapsulation rather than breakpoints?
  ;; T implies NAMED.
  (encapsulated *trace-encapsulate-default*)
  ;; Has this trace been untraced?
  (untraced nil)
  ;; breakpoints we set up to trigger tracing
  (start-breakpoint nil :type (or sb-di:breakpoint null))
  (end-breakpoint nil :type (or sb-di:breakpoint null))
  ;; the list of function names for WHEREIN, or NIL if unspecified
  (wherein nil :type list)
  ;; should we trace methods given a generic function to trace?
  (methods nil)

  ;; The following slots represent the forms that we are supposed to
  ;; evaluate on each iteration. Each form is represented by a cons
  ;; (Form . Function), where the Function is the cached result of
  ;; coercing Form to a function. Forms which use the current
  ;; environment are converted with PREPROCESS-FOR-EVAL, which gives
  ;; us a one-arg function. Null environment forms also have one-arg
  ;; functions, but the argument is ignored. NIL means unspecified
  ;; (the default.)

  ;; report type
  (report *trace-report-default* :type trace-report-type)
  ;; current environment forms
  (condition nil)
  (break nil)
  ;; List of current environment forms
  (print () :type list)
  ;; null environment forms
  (condition-after nil)
  (break-after nil)
  ;; list of null environment forms
  (print-after () :type list))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-fdefinition (x)
  (flet ((get-def (name)
           (if (valid-function-name-p name)
               (if (fboundp name)
                   (fdefinition name)
                   (warn "~/sb-ext:print-symbol-with-prefix/ is ~
                          undefined, not tracing." name))
               (warn "~S is not a valid function name, not tracing." name))))
    (multiple-value-bind (res named-p method local)
        (typecase x
          (symbol
           (cond ((special-operator-p x)
                  (warn "~S is a special operator, not tracing." x))
                 ((macro-function x))
                 (t
                  (values (get-def x) t))))
          (function
           x)
          ((cons (eql compiler-macro))
           (values (compiler-macro-function (second x)) nil))
          ((cons (member flet labels)) ; ({FLET,LABELS} name :IN outer-function)
           ;; TODO: validate syntax
           (multiple-value-bind (fun local-name)
               (let ((outer (car (last x))))
                 (typecase outer
                   ((cons (eql method))
                    (values (get-def `(sb-pcl::fast-method ,@(rest outer)))
                            `(,(first x) ,(second x) :in ,(second outer))))
                   (t
                    (values (get-def outer) x))))
             (when fun
               (if (sb-di:fun-debug-fun fun :local-name local-name)
                   (values fun nil nil x)
                   (warn "~S not found, not tracing." x)))))
          ((cons (eql method))        ; (METHOD name qualifiers (specializers*))
           ;; TODO: validate syntax
           (let ((gf (get-def (second x))))
             (when gf
               (if (find-method gf (butlast (cddr x)) (car (last x)) nil)
                   (values gf t x)
                   (warn "~S not found, not tracing." x)))))
          (t
           (values (get-def x) t)))
      (typecase res
        (closure
         (values (%closure-fun res) named-p :compiled-closure method local))
        (funcallable-instance
         (values res named-p :funcallable-instance method local))
        ;; FIXME: What about SB-KERNEL:INTERPRETED-FUNCTION -- it gets picked off
        ;; by the FIN above, is that right?
        (t
         (values res named-p :compiled method local))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun retrace-local-funs (fname &optional new-value)
  (dolist (local (gethash fname *traced-locals*))
    (untrace-1 local)
    (trace-1 local (gethash local *traced-funs*) new-value)))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-redefined-update (fname new-value)
  (when (fboundp fname)
    (let* ((fun (trace-fdefinition fname))
           (info (gethash fun *traced-funs*)))
      (when (and info (trace-info-named info))
        (untrace-1 fname)
        (trace-1 fname info new-value))
      (retrace-local-funs fname new-value))))

;; HACK
(setq *setf-fdefinition-hook* (list #'trace-redefined-update))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-wherein-p (encapsulated frame names)
  ;; When tracing without encapsulation (i.e. when using breakpoints), FRAME
  ;; points to the function being traced, so skip it.
  (let ((initial-frame (if encapsulated frame (sb-di:frame-down frame))))
    (do ((frame initial-frame (sb-di:frame-down frame)))
        ((not frame) nil)
      (when (member (sb-di:debug-fun-name (sb-di:frame-debug-fun frame))
                    names
                    :test #'equal)
        (return t)))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-start-breakpoint-fun (info)
  (let (conditionp)
    (values
     ;; HOOK-ARGS holds the function arguments when tracing via encapsulation
     ;; and but is NIL when tracing via breakpoints.
     (lambda (frame bpt &rest hook-args)
       (declare (ignore bpt))
       (discard-invalid-entries frame)
       (let ((condition (trace-info-condition info))
             (wherein (trace-info-wherein info)))
         (setq conditionp
               (and (not *in-trace*)
                    (or (not condition)
                        (apply (cdr condition) frame hook-args))
                    (or (not wherein)
                        (trace-wherein-p (trace-info-encapsulated info) frame wherein)))))
       (when conditionp
         (with-standard-io-syntax
           (let ((*print-readably* nil)
                 (*current-level-in-print* 0)
                 (*standard-output* (make-string-output-stream))
                 (*in-trace* t))
             (case (trace-info-report info)
               (trace
                (fresh-line)
                (print-trace-indentation)
                (if (trace-info-encapsulated info)
                    (prin1 `(,(trace-info-what info)
                             ,@(mapcar #'ensure-printable-object hook-args)))
                    (print-frame-call frame *standard-output*))
                (terpri)
                (apply #'trace-print frame (trace-info-print info) hook-args))
               ((nil)
                (apply #'trace-print-unadorned frame (trace-info-print info) hook-args))
               (t
                (funcall (trace-info-report info)
                         (count-if #'cdr *traced-entries*)
                         (trace-info-what info) :enter frame
                         (if (trace-info-encapsulated info)
                             hook-args
                             (nth-value 1 (frame-call frame))))
                (apply #'trace-print-unadorned frame (trace-info-print info) hook-args)))
             (write-sequence (get-output-stream-string *standard-output*)
                             *trace-output*)
             (finish-output *trace-output*))
           (apply #'trace-maybe-break info (trace-info-break info) "before"
                  frame hook-args))))
     (lambda (frame cookie)
       (declare (ignore frame))
       (push (cons cookie conditionp) *traced-entries*)))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-end-breakpoint-fun (info)
  (lambda (frame bpt-or-nle values cookie)
    (unless (eq cookie (caar *traced-entries*))
      (setf *traced-entries*
            (member cookie *traced-entries* :key #'car)))

    (let ((entry (pop *traced-entries*))
          (non-local-exit (eq bpt-or-nle :nle)))
      (when (and (not (trace-info-untraced info))
                 (or (cdr entry)
                     (let ((cond (trace-info-condition-after info)))
                       (and cond (apply #'funcall (cdr cond) frame values)))))
        (let ((*current-level-in-print* 0)
              (*standard-output* (make-string-output-stream))
              (*in-trace* t))
          (case (trace-info-report info)
            (trace
             (fresh-line)
             (let ((*print-pretty* t))
               (pprint-logical-block (*standard-output* nil)
                 (print-trace-indentation)
                 (pprint-indent :current 2)
                 (cond (non-local-exit
                        (format t "~S exited non-locally" (trace-info-what info)))
                       (t
                        (format t "~S returned" (trace-info-what info))
                        (dolist (v values)
                          (write-char #\space)
                          (pprint-newline :linear)
                          (prin1 (ensure-printable-object v))))))
               (terpri))
             (unless non-local-exit
               (apply #'trace-print frame (trace-info-print-after info) values)))
            ((nil)
             (unless non-local-exit
               (apply #'trace-print-unadorned frame (trace-info-print-after info) values)))
            (t
             (funcall (trace-info-report info)
                      (count-if #'cdr *traced-entries*)
                      (trace-info-what info)
                      (if non-local-exit :non-local-exit :exit)
                      frame
                      values)
             (apply #'trace-print-unadorned frame (trace-info-print-after info) values)))
          (write-sequence (get-output-stream-string *standard-output*)
                          *trace-output*)
          (finish-output *trace-output*))
        (apply #'trace-maybe-break info (trace-info-break-after info) "after"
               frame values)))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-1 (function-or-name info &optional definition)
  (multiple-value-bind (fun named kind method local)
      (if definition
          (multiple-value-bind (fun named kind)
              (trace-fdefinition definition)
            (declare (ignore named))
            (if (typep function-or-name '(cons (member flet labels)))
                (values fun t kind nil function-or-name)
                (values definition t kind)))
          (trace-fdefinition function-or-name))
    (when fun
      (let ((trace-key (or local method fun)))
        (when (gethash trace-key *traced-funs*)
          (warn "~S is already TRACE'd, untracing it first." function-or-name)
          (untrace-1 trace-key))
        (let* ((local-name (when local
                             (let ((outer (car (last local))))
                               (typecase outer
                                 ((cons (eql method))
                                  `(,(first local) ,(second local) :in ,(second outer)))
                                 (t local)))))
               (debug-fun (sb-di:fun-debug-fun fun :local-name local-name))
               (encapsulated
                 (and named
                      (if (eq (trace-info-encapsulated info) :default)
                          (ecase kind
                            (:compiled nil)
                            (:compiled-closure
                             (unless (functionp function-or-name)
                               (warn "tracing shared code for ~S:~%  ~S"
                                     function-or-name
                                     fun))
                             nil)
                            ((:interpreted :interpreted-closure :funcallable-instance)
                             t))
                          (trace-info-encapsulated info))))
               (loc (if encapsulated
                        :encapsulated
                        (sb-di:debug-fun-start-location debug-fun)))
               (info (make-trace-info
                      :what function-or-name
                      :named named
                      :encapsulated encapsulated
                      :wherein (trace-info-wherein info)
                      :methods (trace-info-methods info)
                      :condition (coerce-form (trace-info-condition info) loc)
                      :break (coerce-form (trace-info-break info) loc)
                      :report (trace-info-report info)
                      :print (coerce-form-list (trace-info-print info) loc)
                      :break-after (coerce-form (trace-info-break-after info) nil)
                      :condition-after
                      (coerce-form (trace-info-condition-after info) nil)
                      :print-after
                      (coerce-form-list (trace-info-print-after info) nil))))

          (dolist (wherein (trace-info-wherein info))
            (unless (or (stringp wherein)
                        (fboundp wherein))
              (warn ":WHEREIN name ~S is not a defined global function."
                    wherein)))

          (cond
            (encapsulated
             (if method
                 (reinitialize-instance fun)
                 (encapsulate function-or-name 'trace
                              (lambda (function &rest args)
                                (apply #'trace-call info function args)))))
            (t
             (multiple-value-bind (start-fun cookie-fun)
                 (trace-start-breakpoint-fun info)
               (let ((start (sb-di:make-breakpoint start-fun debug-fun
                                                   :kind :fun-start))
                     (end (sb-di:make-breakpoint
                           (trace-end-breakpoint-fun info)
                           debug-fun :kind :fun-end
                           :fun-end-cookie cookie-fun)))
                 (setf (trace-info-start-breakpoint info) start)
                 (setf (trace-info-end-breakpoint info) end)
                 ;; The next two forms must be in the order in which they
                 ;; appear, since the start breakpoint must run before the
                 ;; fun-end breakpoint's start helper (which calls the
                 ;; cookie function.) One reason is that cookie function
                 ;; requires that the CONDITIONP shared closure variable be
                 ;; initialized.
                 (sb-di:activate-breakpoint start)
                 (sb-di:activate-breakpoint end)))))

          (when local
            (push local (gethash (third local) *traced-locals*)))
          (setf (gethash trace-key *traced-funs*) info)))

      (when (and (typep fun 'generic-function)
                 (trace-info-methods info)
                 ;; we are going to trace the method functions directly.
                 (not (trace-info-encapsulated info)))
        (dolist (method (sb-mop:generic-function-methods fun))
          (let ((mf (sb-mop:method-function method)))
            ;; NOTE: this direct style of tracing methods -- tracing the
            ;; pcl-internal method functions -- is only one possible
            ;; alternative.  It fails (a) when encapsulation is
            ;; requested, because the function objects themselves are
            ;; stored in the method object; (b) when the method in
            ;; question is particularly simple, when the method
            ;; functionality is in the dfun.
            (trace-1 mf info)
            (when (typep mf 'sb-pcl::%method-function)
              (trace-1 (sb-pcl::%method-function-fast-function mf) info)))))

      function-or-name)))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun expand-trace (specs)
  (collect ((binds)
            (forms))
    (let* ((global-options (make-trace-info))
           (current (parse-trace-options specs global-options)))
      (loop
        (when (endp current) (return))
        (let ((name (pop current))
              (options (copy-trace-info global-options)))
          ;; parse options for the current spec.
          (setq current (parse-trace-options current options))
          (cond
           ((eq name :function)
            (let ((temp (gensym)))
              (binds `(,temp ,(pop current)))
              (forms `(trace-1 ,temp ',options))))
           ((and (keywordp name)
                 (not (or (fboundp name) (macro-function name))))
            (error "unknown TRACE option: ~S" name))
           ((stringp name)
            (let ((package (find-undeleted-package-or-lose name)))
              (do-all-symbols (symbol (find-package name))
                (when (eql package (symbol-package symbol))
                  (when (and (fboundp symbol)
                             (not (macro-function symbol))
                             (not (special-operator-p symbol)))
                    (forms `(trace-1 ',symbol ',options)))
                  (let ((setf-name `(setf ,symbol)))
                    (when (fboundp setf-name)
                      (forms `(trace-1 ',setf-name ',options))))))))
           ;; special-case METHOD (without encapsulation): it itself is not a
           ;; general function name symbol, but it (at least here) designates
           ;; one of a pair of such.
           ((and (consp name)
                 (eq (car name) 'method)
                 (not (trace-info-encapsulated options)))
            (when (fboundp (list* 'sb-pcl::slow-method (cdr name)))
              (forms `(trace-1 ',(list* 'sb-pcl::slow-method (cdr name))
                               ',options)))
            (when (fboundp (list* 'sb-pcl::fast-method (cdr name)))
              (forms `(trace-1 ',(list* 'sb-pcl::fast-method (cdr name))
                               ',options))))
           (t
            (forms `(trace-1 ',name ',options)))))))
    `(let ,(binds)
       (remove nil (list ,@(forms))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun untrace-1 (function-or-name)
  (multiple-value-bind (fun named kind method local)
      (trace-fdefinition function-or-name)
    (declare (ignore named kind))
    (let* ((trace-key (or local method fun))
           (info (when fun (gethash trace-key *traced-funs*))))
      (cond
        ((and fun (not info))
         (warn "Function is not TRACEd: ~S" function-or-name))
        ((not fun)
         ;; Someone has FMAKUNBOUND it.
         (let ((table *traced-funs*))
           (with-locked-system-table (table)
             (maphash (lambda (key info)
                        (when (equal function-or-name (trace-info-what info))
                          (remhash key table)))
                      table))))
        (t
         (cond
           ((trace-info-encapsulated info)
            (if method
                (reinitialize-instance fun)
                (unencapsulate (trace-info-what info) 'trace)))
           (t
            (sb-di:delete-breakpoint (trace-info-start-breakpoint info))
            (sb-di:delete-breakpoint (trace-info-end-breakpoint info))))
         (setf (trace-info-untraced info) t)
         (when local
           (let ((table *traced-locals*)
                 (outer (third local)))
             (with-locked-system-table (table)
               (let* ((locals (gethash outer table))
                      (remaining (remove local locals :test #'equal)))
                 (if remaining
                     (setf (gethash outer table) remaining)
                     (remhash outer table))))))
         (remhash trace-key *traced-funs*))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-call (info function &rest args)
  (multiple-value-bind (start cookie) (trace-start-breakpoint-fun info)
    (declare (type function start cookie))
    (let ((frame (sb-di:frame-down (sb-di:top-frame))))
      (apply #'funcall start frame nil args)
      (let ((*traced-entries* *traced-entries*))
        (funcall cookie frame nil)
        (let* ((non-local-exit '#:nle)
               (vals non-local-exit))
          (unwind-protect
               (setq vals (multiple-value-list (apply function args)))
            (funcall (trace-end-breakpoint-fun info)
                     frame
                     (if (eq vals non-local-exit) :nle nil)
                     (if (eq vals non-local-exit) nil vals)
                     nil))
          (values-list vals))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/code/ntrace.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-DEBUG")

(defun trace-method-call (info function fmf-p &rest args)
  (let ((transform (if fmf-p (lambda (x) (nthcdr 2 x)) #'car)))
    (multiple-value-bind (start cookie) (trace-start-breakpoint-fun info)
      (declare (type function start cookie))
      (let ((frame (sb-di:frame-down (sb-di:top-frame))))
        (apply #'funcall start frame nil (funcall transform args))
        (let ((*traced-entries* *traced-entries*))
          (funcall cookie frame nil)
          (let* ((non-local-exit '#:nle)
                 (vals non-local-exit))
            (unwind-protect
                 (setq vals (multiple-value-list (apply function args)))
              (funcall (trace-end-breakpoint-fun info)
                       frame
                       (if (eq vals non-local-exit) :nle nil)
                       (if (eq vals non-local-exit) nil vals)
                       nil))
            (values-list vals)))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/compiler/locall.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-C")

(defun declarations-suppress-let-conversion-p (clambda)
  ;; From the user's point of view, LET-converting something that
  ;; has a name is inlining it. (The user can't see what we're doing
  ;; with anonymous things, and suppressing inlining
  ;; for such things can easily give Python acute indigestion, so
  ;; we don't.)
  ;;
  ;; A functional that is already inline-expanded in this componsne definitely
  ;; deserves let-conversion -- and in case of main entry points for inline
  ;; expanded optional dispatch, the main-etry isn't explicitly marked INLINE
  ;; even if the function really is.
  (when (and (leaf-has-source-name-p clambda)
             (not (functional-inline-expanded clambda)))
    ;; ANSI requires that explicit NOTINLINE be respected.
    (or (eq (lambda-inlinep clambda) 'notinline)
        ;; If (= LET-CONVERSION 0) or (= DEBUG 3) we can guess that inlining
        ;; generally won't be appreciated, but if the user specifically requests
        ;; inlining, that takes precedence over our general guess.
        (and (or (policy clambda (or (= let-conversion 0) (= debug 3))))
             (not (eq (lambda-inlinep clambda) 'inline))))))


;;;-----------------------------------------------------------------------------
;;; File: sbcl/src/pcl/combin.lisp
;;;-----------------------------------------------------------------------------

(in-package "SB-PCL")

(defun maybe-trace-method (gf method fun fmf-p)
  (let ((m-name (when (or (plusp (hash-table-count sb-debug::*traced-funs*))
                          (plusp (hash-table-count sb-debug::*traced-locals*)))
                  ;; KLUDGE: testing if *TRACE-FUNS* or *TRACED-LOCALS* have
                  ;; anything to avoid calling METHOD-TRACE-NAME during PCL
                  ;; bootstrapping when the generic-function type is not yet
                  ;; defined.)
                  (method-trace-name gf method))))
    (when m-name
      (sb-debug::retrace-local-funs m-name))
    (let ((info (when m-name
                  (or (gethash m-name sb-debug::*traced-funs*)
                      (let ((gf-info (gethash gf sb-debug::*traced-funs*)))
                        (when (and gf-info (sb-debug::trace-info-methods gf-info))
                          (let ((copy (copy-structure gf-info)))
                            (setf (sb-debug::trace-info-what copy) m-name)
                            copy)))))))
      (if info
          (lambda (&rest args)
            (apply #'sb-debug::trace-method-call info fun fmf-p args))
          fun))))


(provide 'patch-sbcl-trace)
