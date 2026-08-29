(cl:defpackage #:swank/eclector.readtable.simple
  (:use
   #:common-lisp)

  (:shadow
   . #1=(#:readtable))

  (:import-from #:swank/eclector.base
   #:recovery-description-using-language)

  (:export
   . #1#))
