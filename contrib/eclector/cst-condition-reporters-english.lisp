(cl:in-package #:swank/concrete-syntax-tree)

(defmethod swank/acclimation:report-condition
    ((condition null-cst-required) stream (language swank/acclimation:english))
  (format stream "~@<Encountered ~S where a CST satisfying ~A is ~
                  required.~@:>"
          (cst condition) 'null))

(defmethod swank/acclimation:report-condition
    ((condition cons-cst-required) stream (language swank/acclimation:english))
  (format stream "~@<Encountered ~S where a ~A is required.~@:>"
          (cst condition) 'cons-cst))

(defmethod swank/acclimation:report-condition
    ((condition unquote-splicing-in-dotted-list) stream
     (language swank/acclimation:english))
  (format stream "Splicing unquote at end of list (like a . ,@b)."))

(defmethod swank/acclimation:report-condition
    ((condition unquote-splicing-at-top) stream (language swank/acclimation:english))
  (format stream "Splicing unquote as quasiquotation form (like `,@foo)."))
