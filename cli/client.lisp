;;;; client.lisp --- Load the swank-cli client, compiling it if necessary.
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.
;;;
;;; This is loaded as source each time, so keep it small.  The client
;;; doesn't load Swank, for the same reason.

(cl:defpackage :swank-cli-client
  (:use :cl)
  (:export #:main))

(cl:in-package :swank-cli-client)

#+sbcl (let ((*error-output* (make-broadcast-stream)))
         (require :sb-bsd-sockets))
#+miser (require "miser-socket")
#+(and miser win32) (require "miser-ffi")

(defvar *directory* *load-truename*
  "The directory of this file; the name doesn't matter.")

(let* ((source (merge-pathnames "swank-cli.lisp" *load-truename*))
       (version (substitute-if-not
                 #\_ (lambda (c) (or (alphanumericp c) (find c ".-")))
                 (format nil "~a-~a-~a-~a" (lisp-implementation-type)
                         (lisp-implementation-version) (machine-type)
                         #+miser (miser-ext:abi-fingerprint) #-miser 0)))
       (fasl (merge-pathnames
              (make-pathname
               :directory `(:relative ".slime" "cli" "fasl" ,version
                                      ,@(rest (pathname-directory source)))
               :name "swank-cli"
               :type (pathname-type (compile-file-pathname source)))
              (user-homedir-pathname))))
  (unless (and (probe-file fasl)
               (> (file-write-date fasl) (file-write-date source)))
    (ensure-directories-exist fasl)
    ;; Other clients may be doing the same, so don't let them see
    ;; incomplete files.
    (let* ((temporary (make-pathname
                       :name (format nil "tmp-~36r"
                                     (random (expt 36 8)
                                             (make-random-state t)))
                       :defaults fasl))
           (log (make-string-output-stream))
           (output (let ((*standard-output* log)
                         (*error-output* log))
                     (compile-file source :output-file temporary))))
      (unless output
        (format *error-output* "swank-cli: can't compile ~a~%~a" source
                (get-output-stream-string log))
        #+sbcl (sb-ext:exit :code 1 :abort t)
        #+miser (miser-sys:exit :code 1))
      #+win32 (when (probe-file fasl) (delete-file fasl))
      (rename-file output fasl)))
  (load fasl))

(funcall (intern "MAIN" :swank-cli-client))
