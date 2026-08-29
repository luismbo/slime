(cl:in-package #:swank/eclector.concrete-syntax-tree)

;;; Fixup

(defmethod swank/eclector.reader:fixup ((client cst-client)
                                  (object swank/cst:atom-cst)
                                  (traversal-state t))
  nil)

(defmethod swank/eclector.reader:fixup ((client cst-client)
                                  (object swank/cst:cons-cst)
                                  (traversal-state t))
  (macrolet ((fixup-place (place)
               ;; Determine the labeled object state of the raw value
               ;; of the CST stored in PLACE.  For a finalized labeled
               ;; object, create a "reference" CST object (which may
               ;; just be the parse result for the circular object,
               ;; depending on the client) and replace the value of
               ;; PLACE with that reference CST object.
               `(let* ((current-value ,place)
                       (labeled-object (swank/cst:raw current-value)))
                  (swank/eclector.reader:fixup-case (client labeled-object)
                    (() ; not a labeled object
                     (swank/eclector.reader:fixup client current-value traversal-state))
                    ((final-value) ; finalized labeled object
                      (setf ,place (swank/eclector.reader:new-value-for-fixup
                                    client labeled-object current-value final-value)))))))
    (fixup-place (slot-value object 'swank/cst::%first))
    (fixup-place (slot-value object 'swank/cst::%rest))))

(defmethod swank/eclector.reader:new-value-for-fixup ((client         cst-client)
                                                (labeled-object t)
                                                (current-value  swank/cst:cst)
                                                (final-value    t))
  ;; LABELED-OBJECT is a finalized labeled object from which the
  ;; (circular) final raw value and a not-yet-finalized parse result
  ;; can be obtained.  CURRENT-VALUE is that not-yet-finalized parse
  ;; result.  FINAL-VALUE is the final raw value.
  ;;
  ;; From these ingredients, we have to construct a parse result that
  ;; will replace CURRENT-VALUE in order to make the parse result tree
  ;; circular.  We make a `reference' instance which contains
  ;; LABELED-OBJECT and call `make-expression-result' so that the
  ;; client can decide whether to simply add the contained parse
  ;; result to the parse result tree and form a back-edge or to insert
  ;; some kind of first-class representation of the back-edge.
  (let* ((source (swank/cst:source current-value))
         (reference (swank/eclector.parse-result:make-reference labeled-object)))
    (declare (dynamic-extent reference))
    (swank/eclector.parse-result:make-expression-result client reference '() source)))

;;; Explicit definition and reference CSTs
;;;
;;; These mixins allow clients to wrap CSTs for defined and referenced
;;; labeled objects in DEFINITION-CST and REFERENCE-CST instances
;;; respectively.

(defclass wrapper-cst (swank/cst:cst)
  ((%target :initarg :target
            :reader  target)))

(defclass definition-cst (wrapper-cst) ())

(defclass reference-cst (wrapper-cst) ())

(defclass definition-csts-mixin () ())

(defclass reference-csts-mixin () ())

(defmethod swank/eclector.reader:fixup ((client cst-client)
                                  (object definition-cst)
                                  (seen-objects t))
  (swank/eclector.reader:fixup client (target object) seen-objects))

(defmethod swank/eclector.reader:fixup ((client cst-client)
                                  (object reference-cst)
                                  (seen-objects t))
  nil) ; nothing to do

(macrolet ((labeled-object-result (client result source class)
             `(let ((labeled-object (swank/eclector.parse-result:labeled-object ,result)))
                (multiple-value-bind (state object parse-result)
                    (swank/eclector.reader:labeled-object-state ,client labeled-object)
                  (declare (ignore state))
                  (make-instance ',class :source ,source
                                         :raw object
                                         :target parse-result)))))

  (defmethod swank/eclector.parse-result:make-expression-result
      ((client definition-csts-mixin)
       (result swank/eclector.parse-result:definition)
       (children t)
       (source t))
    (labeled-object-result client result source definition-cst))

  (defmethod swank/eclector.parse-result:make-expression-result
      ((client reference-csts-mixin)
       (result swank/eclector.parse-result:reference)
       (children t)
       (source t))
    (labeled-object-result client result source reference-cst)))
