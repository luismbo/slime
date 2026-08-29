;;; swank-macrostep.lisp -- fancy macro-expansion via macrostep.el
;;
;; Authors: Luis Oliveira <luismbo@gmail.com>
;;          Jon Oddie <j.j.oddie@gmail.com>
;;
;; License: Public Domain

(eval-when (:compile-toplevel :load-toplevel :execute)
  (swank:swank-require :swank-tracking-printer))

(defpackage swank-macrostep
  (:use cl swank)
  (:import-from swank
                #:*macroexpand-printer-bindings*
                #:with-buffer-syntax
                #:with-bindings
                #:to-string
                #:macroexpand-all
                #:compiler-macroexpand-1
                #:defslimefun
                #:collect-macro-forms)
  (:export #:macrostep-expand-1
           #:macro-form-p))

(in-package #:swank-macrostep)

(defslimefun macrostep-expand-1 (string compiler-macros? context)
  (with-buffer-syntax ()
    (let ((form (read-from-string string)))
      (multiple-value-bind (expansion error-message)
          (expand-form-once form compiler-macros? context)
        (if error-message
            `(:error ,error-message)
            (multiple-value-bind (macros compiler-macros)
                (collect-macro-forms-in-context expansion context)
              (let* ((all-macros (append macros compiler-macros))
                     (pretty-expansion (pprint-to-string expansion))
                     (positions (collect-form-positions expansion
                                                        pretty-expansion
                                                        all-macros))
                     (subform-info
                      (loop
                         for form in all-macros
                         for (start end) in positions
                         when (and start end)
                         collect (let ((op-name (to-string (first form)))
                                       (op-type
                                        (if (member form macros)
                                            :macro
                                            :compiler-macro)))
                                   (list op-name
                                         op-type
                                         start)))))
                `(:ok ,pretty-expansion ,subform-info))))))))

(defun expand-form-once (form compiler-macros? context)
  (multiple-value-bind (expansion expanded?)
      (macroexpand-1-in-context form context)
    (if expanded?
        (values expansion nil)
        (if (not compiler-macros?)
            (values nil "Not a macro form")
            (multiple-value-bind (expansion expanded?)
                (compiler-macroexpand-1 form)
              (if expanded?
                  (values expansion nil)
                  (values nil "Not a macro or compiler-macro form")))))))

(defslimefun macro-form-p (string compiler-macros? context)
  (with-buffer-syntax ()
    (let ((form
           (handler-case
               (read-from-string string)
             (error (condition)
               (unless (debug-on-swank-error)
                 (return-from macro-form-p
                   `(:error ,(format nil "Read error: ~A" condition))))))))
      `(:ok ,(macro-form-type form compiler-macros? context)))))

(defun macro-form-type (form compiler-macros? context)
  (cond
    ((or (not (consp form))
         (not (symbolp (car form))))
     nil)
    ((multiple-value-bind (expansion expanded?)
         (macroexpand-1-in-context form context)
       (declare (ignore expansion))
       expanded?)
     :macro)
    ((and compiler-macros?
          (multiple-value-bind (expansion expanded?)
              (compiler-macroexpand-1 form)
            (declare (ignore expansion))
            expanded?))
     :compiler-macro)
    (t
     nil)))


;;;; Hacks to support macro-expansion within local context

(defparameter *macrostep-tag* (gensym))

(defparameter *macrostep-placeholder* '*macrostep-placeholder*)

(define-condition expansion-in-context-failed (simple-error)
  ())

(defmacro throw-expansion (form &environment env)
  (throw *macrostep-tag* (macroexpand-1 form env)))

(defmacro throw-collected-macro-forms (form &environment env)
  (throw *macrostep-tag* (collect-macro-forms form env)))

(defun macroexpand-1-in-context (form context)
  (handler-case
      (macroexpand-and-catch
       `(throw-expansion ,form) context)
    (error ()
      (macroexpand-1 form))))

(defun collect-macro-forms-in-context (form context)
  (handler-case
      (macroexpand-and-catch
       `(throw-collected-macro-forms ,form) context)
    (error ()
      (collect-macro-forms form))))

(defun macroexpand-and-catch (form context)
  (catch *macrostep-tag*
    (macroexpand-all (enclose-form-in-context form context))
    (error 'expansion-in-context-failed)))

(defun enclose-form-in-context (form context)
  (with-buffer-syntax ()
    (destructuring-bind (prefix suffix) context
      (let* ((placeholder-form
              (read-from-string
               (concatenate
                'string
                prefix (prin1-to-string *macrostep-placeholder*) suffix)))
             (substituted-form (subst form *macrostep-placeholder*
                                      placeholder-form)))
        (if (not (equal placeholder-form substituted-form))
            substituted-form
            (error 'expansion-in-context-failed))))))


;;;; Tracking Pretty Printer
;;;
;;; The mechanism lives in swank-tracking-printer.lisp, which the
;;; stepper uses too; what is left here is the shape macrostep wants.

(defun pprint-to-string (object &optional pprint-dispatch)
  (let ((*print-pprint-dispatch* (or pprint-dispatch *print-pprint-dispatch*)))
    (with-bindings *macroexpand-printer-bindings*
      (to-string object))))

(defun collect-form-positions (expansion printed-expansion forms)
  "Where each of FORMS begins and ends in PRINTED-EXPANSION."
  (declare (ignore printed-expansion))
  (with-bindings *macroexpand-printer-bindings*
    (multiple-value-bind (string ranges)
        (swank/tracking-printer:print-tracking expansion forms
                                               :printer #'to-string)
      (declare (ignore string))
      (map 'list (lambda (range)
                   (when range
                     (list (car range) (cdr range))))
           ranges))))

(provide :swank-macrostep)
