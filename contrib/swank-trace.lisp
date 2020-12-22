(eval-when (:compile-toplevel :load-toplevel :execute)
  (swank:swank-require :swank-presentations)
  (swank:swank-require :swank-arglists)
  ;; TODO: remove after releasing new SBCL version
  #+sbcl
  (unless (find-symbol "*TRACE-REPORT-DEFAULT*" :sb-debug)
    (swank:swank-require :patch-sbcl-trace)))

(defpackage :swank-trace
  (:use :cl)
  (:import-from :swank
                #:defslimefun
                #:ed-rpc
                #:ed-rpc-no-wait
                #:save-presented-object
                #:lookup-presented-object*
                #:with-lock-held
                #:make-lock
                #:to-line
                #:current-thread
                #:thread-id
                #:thread-name)
  (:export #:clear-trace-calls
           #:trace-details
           #:trace-source-location
           #:backtrace-source-location
           #:call-for-repl))

(in-package :swank-trace)

;; TODO: make optional, use DEFINTERFACE
#+sbcl
(setq sb-debug:*trace-report-default* 'report)

(defvar *trace-lock* (make-lock :name "swank-trace lock"))
(defvar *calls*)

;; using non-weak hash-tables has the potential benefit that we can inspect the
;; thread object when displaying trace details.
(defvar *thread->current-call*)

;; FIXME: keeping a thread id cache since SBCL's THREAD-ID implementation is
;; rather inefficient.
(defvar *thread->id*)

(defstruct trace-value
  object
  as-string)

(defstruct trace-call
  id
  what
  depth
  thread
  backtrace
  raw-arguments
  arguments
  return-values
  entered
  exited
  parent)

(defmethod print-object ((call trace-call) stream)
  (print-unreadable-object (call stream :type t)
    (format stream "~a ~s"
            (trace-call-id call)
            (trace-call-what call))))

(defslimefun clear-trace-calls ()
  (with-lock-held *trace-lock*
    (setq *calls* (make-array 32 :fill-pointer 0 :adjustable t))
    (setq *thread->current-call* (make-hash-table))
    (setq *thread->id* (make-hash-table)))
  (values))

(defun cached-thread-id (thread)
  (with-lock-held *trace-lock*
    (let ((id (gethash thread *thread->id*)))
      (cond (id
             (values id t))
            (t
             (values (setf (gethash thread *thread->id*) (thread-id thread))
                     nil))))))

(defun ensure-known-thread (thread)
  (multiple-value-bind (id known)
      (cached-thread-id thread)
    (unless known
      (ed-rpc-no-wait '#:slime-trace--register-thread
                      id
                      (thread-name thread)))
    id))

(defun current-call ()
  (gethash (current-thread) *thread->current-call*))

(defun (setf current-call) (value)
  (setf (gethash (current-thread) *thread->current-call*) value))

(defun find-call (id)
  (when (< id (length *calls*))
    (aref *calls* id)))

(defmethod lookup-presented-object* ((kind (eql :trace-call-value)) info)
  (destructuring-bind (trace-call-id what nth) info
    (let ((call (find-call trace-call-id)))
      (if (null call)
          (values nil nil)
          (values (ecase what
                    (:argument
                     (nth nth (trace-call-raw-arguments call)))
                    (:return-value
                     (trace-value-object (nth nth (trace-call-return-values call)))))
                  t)))))

(defun pop-current-call (depth what)
  (loop for call = (current-call) then (trace-call-parent call)
        while (and call
                   (not (eq what (trace-call-what call)))
                   (not (eql depth (trace-call-depth call))))
        finally (setf (current-call)
                      (if call
                          (trace-call-parent call)
                          nil))
                (return call)))

(defun save-trace-values (values)
  (mapcar (lambda (value)
            (make-trace-value :object value
                              :as-string (to-line value)))
          values))

(defun current-depth ()
  (let ((call (current-call)))
    (cond ((null call)
           0)
          ((trace-call-exited call)
           (trace-call-depth call))
          (t
           (1+ (trace-call-depth call))))))

(defun find-or-make-trace-call (depth what when frame values)
  (with-lock-held *trace-lock*
    (ecase when
      (:enter
       (let* ((id (fill-pointer *calls*))
              (call (make-trace-call :id id
                                     :what what
                                     :depth (or depth (current-depth))
                                     :thread (current-thread)
                                     :backtrace (collect-backtrace frame)
                                     :raw-arguments values
                                     :arguments (save-trace-values values)
                                     :entered (get-internal-real-time)
                                     :parent (current-call))))
         (setf (current-call) call)
         (vector-push-extend call *calls*)
         call))
      ((:exit :non-local-exit)
       (let ((call (pop-current-call depth what)))
         (when call
           (setf (trace-call-exited call) (get-internal-real-time))
           (setf (trace-call-return-values call) (save-trace-values values))
           call))))))

(defun report (depth what when frame values)
  (let ((call (find-or-make-trace-call depth what when frame values)))
    (when call
      (let ((thread-id (ensure-known-thread (trace-call-thread call)))
            (trace-values (ecase when
                            (:enter (trace-call-arguments call))
                            (:exit (trace-call-return-values call))
                            (:non-local-exit nil))))
        (ed-rpc-no-wait '#:slime-trace--report
                        (trace-call-id call)
                        thread-id
                        depth
                        ;; FIXME: *PACKAGE* points to different places on :ENTER and
                        ;; :EXIT, for some reason.
                        (write-to-string what)
                        when
                        (mapcar #'trace-value-as-string trace-values))))))

;; borrowed from SBCL.
(defun proper-list-p (x)
  (unless (consp x)
    (return-from proper-list-p (null x)))
  (let ((rabbit (cdr x))
        (turtle x))
    (flet ((pop-rabbit ()
             (when (eql rabbit turtle)  ; circular
               (return-from proper-list-p nil))
             (when (atom rabbit)
               (return-from proper-list-p (null rabbit)))
             (pop rabbit)))
      (loop (pop-rabbit)
            (pop-rabbit)
            (pop turtle)))))

(defun valid-plist-p (x)
  (and (proper-list-p x)
       (evenp (length x))))

;; SPEC is (METHOD <NAME> <QUALIFIERS>* (<SPECIALIZERS>*))
(defun find-method-from-spec (spec)
  (find-method (fdefinition (second spec))
               (butlast (cddr spec))
               (car (last spec))
               nil))

(defun match-arglist-with-arguments (arglist arguments)
  (let ((named-arguments nil)
        (remaining-arguments (copy-list arguments)))
    ;; required arguments.
    (dolist (required (swank::arglist.required-args arglist))
      (push (cons required
                  (if remaining-arguments
                      (pop remaining-arguments)
                      'missing-argument))
            named-arguments))
    ;; &optional arguments.
    (loop for optional in (swank::arglist.optional-args arglist)
          while remaining-arguments
          do (push (cons (swank::optional-arg.arg-name optional)
                         (pop remaining-arguments))
                   named-arguments))
    ;; &rest argument.
    (when (swank::arglist.rest arglist)
      (push (cons (swank::arglist.rest arglist)
                  (copy-list remaining-arguments))
            named-arguments))
    ;; &key arguments, detecting duplicates and extras/&allow-other-keys.
    (when (swank::arglist.keyword-args arglist)
      (if (not (valid-plist-p remaining-arguments))
          (push (cons '#:invalid-plist remaining-arguments) named-arguments)
          (let ((not-found '#:not-found)
                (duplicate-keywords nil))
            (loop for kw-arg in (swank::arglist.keyword-args arglist)
                  for key = (swank::keyword-arg.keyword kw-arg)
                  while remaining-arguments
                  do (let ((value (getf remaining-arguments key not-found)))
                       (unless (eq value not-found)
                         (remf remaining-arguments key)
                         (push (cons (swank::keyword-arg.arg-name kw-arg)
                                     value)
                               named-arguments)
                         ;; lazily quadratic.
                         (loop for duplicate = (getf remaining-arguments key not-found)
                               until (eq duplicate not-found)
                               do (push key duplicate-keywords)
                                  (push duplicate duplicate-keywords)
                                  (remf remaining-arguments key)))))
            (when duplicate-keywords
              (push (cons '#:duplicate-keys (nreverse duplicate-keywords))
                    named-arguments))
            (when remaining-arguments
              (push (cons (if (swank::arglist.allow-other-keys-p arglist)
                              '#:allow-other-keys
                              '#:extra-keys)
                          remaining-arguments)
                    named-arguments)))))
    (nreverse named-arguments)))

(defun find-arglist (what)
  (typecase what
    (symbol
     (swank:arglist-dispatch what nil))
    ((cons (eql method))
     (let ((method (find-method-from-spec what)))
       (if method
           (swank::decode-arglist (swank-mop:method-lambda-list method))
           :not-available)))
    ;; TODO: look up local functions too
    (t
     :not-available)))

(defun maybe-name-arguments (sym arguments)
  (if (eq sym 'swank::trace-format) ; FIXME: HACK
      (values nil nil)
      (let ((arglist (find-arglist sym)))
        (if (eq arglist :not-available)
            (values nil nil)
            (values (match-arglist-with-arguments arglist arguments)
                    t)))))

(defun annotated-arguments (what arguments raw-arguments)
  (multiple-value-bind (named-arguments named)
      (maybe-name-arguments what raw-arguments)
    (if named
        (loop for (name . value) in named-arguments
              for i = (position value raw-arguments)
              collect (list (write-to-string name)
                            (if i
                                (trace-value-as-string (nth i arguments))
                                (to-line value))
                            i))
        (loop for i from 0 and value in arguments
              collect (list nil (trace-value-as-string value) i)))))

(defslimefun trace-source-location (trace-id)
  (let ((call (find-call trace-id)))
    (when call
      ;; FIXME: the spec syntax is likely to differ between Lisps. Either
      ;; homogenize the syntax or move the lookup to an interface.
      (let ((what (trace-call-what call)))
        (typecase what
          (symbol
           ;; on SBCL, tracing via encapsulation redefines the FDEFINITION so
           ;; we'd have to unpack that if we wanted to use FIND-SOURCE-LOCATION
           ;; here.
           ;;
           ;; FIXME: handle multiple definitions (e.g. methods) more gracefully.
           (let ((x (swank/backend:find-definitions what)))
             (second (or (find 'defun x :key #'caar)
                         (find 'define-compiler-macro x :key #'caar)
                         (find 'defmacro x :key #'caar)
                         (find 'defgeneric x :key #'caar)))))
          ((cons (eql method))
           (swank/backend:find-source-location (find-method-from-spec what)))
          ((cons (member flet labels))
           ;; FIXME: SBCL-specific assumption that when tracing local
           ;; functions, tracing is done via breakpoints so the last
           ;; frame points to the definition we're looking for.
           (swank:frame-source-location (cdr (first (trace-call-backtrace call))))))))))

(defslimefun call-for-repl (trace-id)
  (let ((call (find-call trace-id)))
    (when call
      (let* ((what (trace-call-what call))
             (fn (typecase what
                   (symbol what)
                   ;; if it's a method, produce a call to its generic function.
                   ((cons (eql method)) (second what)))))
        (when fn
          (list* :call
                 (write-to-string fn)
                 (loop for argument in (trace-call-raw-arguments call)
                       collect (cons (save-presented-object argument)
                                     (to-line argument)))))))))

(defslimefun trace-details (trace-id)
  (let ((call (find-call trace-id)))
    (when call                          ; TODO: signal error or something
      (list :id (trace-call-id call)
            :what (write-to-string (trace-call-what call))
            :depth (trace-call-depth call)
            :thread-id (thread-id (trace-call-thread call))
            :thread-name (thread-name (trace-call-thread call))
            :backtrace #+sbcl (mapcar (lambda (name+frame)
                                        (to-line (car name+frame)))
                                      (trace-call-backtrace call))
                       #-sbcl nil
            :arguments (annotated-arguments (trace-call-what call)
                                            (trace-call-arguments call)
                                            (trace-call-raw-arguments call))
            :return-values (if (null (trace-call-exited call))
                               :still-inside
                               (mapcar #'trace-value-as-string
                                       (trace-call-return-values call)))
            :ellapsed-time (when (trace-call-exited call)
                             (format nil "~,3f"
                                     (/ (- (trace-call-exited call)
                                           (trace-call-entered call))
                                        internal-time-units-per-second)))))))

(defslimefun backtrace-source-location (trace-id n)
  (let ((call (find-call trace-id)))
    (when call
      (swank:frame-source-location (cdr (nth n (trace-call-backtrace call)))))))

(defvar *backtrace-count* 40)

;; TODO: implement for other Lisps using new frame-down and frame-call
;; interfaces, maybe, and perhaps an interface to discard uninteresting frames,
;; such as trace-call. Or just use compute-backtrace?
;;
;; FIXME: `sb-debug::frame-call' collects frame arguments which we're not really
;; interested in.
(defun collect-backtrace (initial-frame)
  #+sbcl
  (loop with goal = *backtrace-count*
        for frame = initial-frame then (sb-di:frame-down frame)
        for name = (when frame
                     (let ((debug-fun (sb-di:frame-debug-fun frame)))
                       (or (sb-di:debug-fun-closure-name debug-fun frame)
                           (sb-di:debug-fun-name debug-fun))))
        while frame
        when (and name (plusp goal) (not (eq name 'sb-debug::trace-call)))
          collect (cons name frame)
          and do (decf goal)
        unless (plusp goal)
          do (loop-finish)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'swank::trace-format :swank))

(defun swank:trace-format (control-string &rest format-arguments)
  (if (null (or swank::*emacs-connection* (swank::default-connection)))
      (format *trace-output* "~&~?~%" control-string format-arguments)
      (let* ((frame (swank/backend:call-with-debugging-environment
                     (lambda ()
                       (first (swank/backend:compute-backtrace 1 2)))))
             (call (find-or-make-trace-call nil 'swank:trace-format
                                            :enter frame format-arguments))
             (depth (trace-call-depth call))
             (thread-id (ensure-known-thread (trace-call-thread call)))
             (message (format nil "~?" control-string format-arguments)))
        (find-or-make-trace-call depth 'swank:trace-format :exit frame
                                 (list message))
        (ed-rpc-no-wait '#:slime-trace--report
                        (trace-call-id call)
                        thread-id
                        depth
                        :swank-trace-format
                        :enter
                        message))))

(clear-trace-calls)

(provide 'swank-trace)
