;;;; server.lisp --- Make this Lisp serve requests of swank-cli.
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.
;;;
;;; "swank-cli start" loads this into the new Lisp, before the
;;; application.  If the Lisp was started from a saved core, that may
;;; already contain the application and some version of Swank.

(cl:defpackage :swank-cli-boot
  (:use :cl))

(cl:in-package :swank-cli-boot)

(defvar *slime-directory*
  (merge-pathnames (make-pathname :directory '(:relative :up)
                                  :name nil :type nil :version nil)
                   (make-pathname :name nil :type nil :version nil
                                  :defaults *load-truename*)))

(defun find-function (name package)
  (let ((symbol (and (find-package package) (find-symbol name package))))
    (and symbol (fboundp symbol) symbol)))

(defun ensure-swank ()
  (unless (find-function "SERVE" :swank-cli)
    ;; Is there a Swank that's recent enough?
    (unless (find-function "CALL-IN-DEBUGGER" :swank)
      (load-swank))
    (let ((load-path (intern "*LOAD-PATH*" :swank)))
      ;; A saved core has the directories of the machine that built it.
      (set load-path
           (list (merge-pathnames "contrib/" (fasl-directory))
                 (merge-pathnames "contrib/" *slime-directory*))))
    (funcall (intern "SWANK-REQUIRE" :swank) :swank-cli)))

(defun fasl-directory ()
  (if (find-package :swank-loader)
      (symbol-value (intern "*FASL-DIRECTORY*" :swank-loader))
      *slime-directory*))

(defun load-swank ()
  (when (find-package :swank)
    (format t "~&;; This Lisp contains an old version of Swank.~%")
    (retire-old-swank))
  (load (merge-pathnames "swank-loader.lisp" *slime-directory*))
  (funcall (intern "INIT" :swank-loader) :setup nil))

(defun retire-old-swank ()
  "Rename the packages of the old Swank, so that a new one can be loaded.
Loading the new version into the old packages would cause conflicts.
This way, code that already refers to the old version still works."
  (flet ((swank-p (string)
           (let ((end (mismatch "SWANK" string :test #'char-equal)))
             (or (null end)
                 (and (= end 5) (find (char string 5) "-/"))))))
    (let* ((candidates (remove-if-not #'swank-p (list-all-packages)
                                      :key #'package-name))
           (core (remove-if-not
                  (lambda (package)
                    (let ((name (package-name package)))
                      (or (member name '("SWANK" "SWANK-LOADER" "SWANK-MOP"
                                         "SWANK-BACKEND" "SWANK-IO-PACKAGE")
                                  :test #'string=)
                          (eql 0 (search "SWANK/" name)))))
                  candidates)))
      (dolist (package candidates)
        ;; Leave unrelated packages with similar names alone.
        (when (or (member package core)
                  (intersection (package-use-list package) core)
                  (block nil
                    (do-symbols (symbol package)
                      (when (member (symbol-package symbol) core)
                        (return t)))))
          (rename-package package
                          (format nil "OLD-~a" (package-name package))))))
    ;; So that the new contribs can be loaded.
    (setf *modules* (remove-if #'swank-p *modules* :key #'string))))

(defvar *name* nil "The name of the session.")
(defvar *root* nil "The session's directory, a native name.")

(defun boot (&aux (name *name*) (root *root*))
  "Serve requests forever."
  (ensure-swank)
  ;; This is already the process's directory, but a saved core can have
  ;; another value here.
  (setf *default-pathname-defaults*
        (truename (funcall (intern "FILENAME-TO-PATHNAME" :swank/backend)
                           root)))
  (funcall (intern "SERVE" :swank-cli)
           :name name :root root :can-quit t :other-threads :always)
  (loop (sleep 3600)))
