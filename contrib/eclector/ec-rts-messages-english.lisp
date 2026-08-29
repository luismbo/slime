(cl:in-package #:swank/eclector.readtable.simple)

(defmethod recovery-description-using-language
    ((strategy (eql 'ignore-partial-dispatch-macro))
     (language swank/acclimation:english))
  "Ignore the incomplete dispatch macro.")

(defmethod recovery-description-using-language
    ((strategy (eql 'ignore-partial-macro))
     (language swank/acclimation:english))
  "Ignore the entire reader macro.")
