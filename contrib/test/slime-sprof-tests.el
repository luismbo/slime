;; -*- lexical-binding: t; -*-
(require 'slime-sprof)
(require 'slime-tests)
(require 'eprof)

;;; The profile views are tested in eprof.  These are the tests of what
;;; SLIME adds: fetching profiles from Lisp, and the backend that finds
;;; the sources of their functions.

(defun slime-sprof-tests--profile ()
  "Return a small profile, as `swank-sprof:get-profile' sends it."
  (eprof-parse-profile
   '(:source :slime
     :product "SBCL 2.6.0"
     :group-label "package"
     :internal-groups ("COMMON-LISP")
     :hideable ("Swank" . "swank")
     :case-folded t
     :mode :cpu
     :interval 0.01
     :threads ("main thread" "worker")
     :functions (("MAIN" "CL-USER" :lisp)
                 ("FOO::A" "FOO" :lisp)
                 ("FOO::B" "FOO" :lisp)
                 ("BAR::C" "BAR" :lisp)
                 ("malloc" nil :foreign))
     :stacks ((0 nil) (1 0) (2 1) (3 1) (2 0) (1 2) (2 5) (4 0))
     :samples ((2 0 3) (3 0 2) (4 1 4) (6 0 1) (7 1 1))
     :timeline ((2 0 2) (4 1 2) (3 0 2) (2 0 1) (7 1 1) (4 1 2) (6 0 1))
     :wall-times (1000 2000 3000 4000 5000 6000 7000 8000 9000 10000 11000)
     :records-markers t)))

(defun slime-sprof-tests--kill-buffers ()
  "Kill every profile buffer, and the help buffer."
  (dolist (buffer (buffer-list))
    (when (or (string-prefix-p "*eprof: " (buffer-name buffer))
              (equal (buffer-name buffer) (help-buffer)))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-loaded-backend ()
  "Profiles from Lisp loaded from files get a backend without a
connection, and say how to record what they lack."
  (let* ((profile (slime-sprof-tests--profile))
         (state (eprof--make-state profile nil))
         (backend (eprof--backend state)))
    (should (slime-sprof-backend-p backend))
    (should-not (slime-sprof-backend-connection backend))
    (should (string-match-p "sb-sprof:with-marker"
                            (eprof--no-markers-text state)))
    (setf (eprof-profile-records-markers profile) nil)
    (should (string-match-p "MAP-MARKERS" (eprof--no-markers-text state)))
    (should (string-match-p ":timeline"
                            (eprof--no-times-text state "The timeline")))))

(define-slime-ert-test sprof-location-lines ()
  "Source locations are turned into lines."
  (let ((file (make-temp-file "eprof" nil ".lisp")))
    (unwind-protect
        (progn
          (with-temp-file file (insert "(defun a ())\n\n(defun b ())\n"))
          (should (equal (slime-sprof--location-lines
                          `[(:location (:file ,file) (:position 15)
                                       (:snippet "(defun b"))
                            (:location (:file ,file) (:position 1) nil)
                            (:location (:file "/no/such/file") (:position 9) nil)
                            (:error "none")])
                         [3 nil nil nil])))
      (delete-file file))))

(define-slime-ert-test sprof-definition-name ()
  "Frames are looked up by the name of the global function they are in."
  (should (equal (slime-sprof--definition-name "FOO::BAR") "FOO::BAR"))
  (should (equal (slime-sprof--definition-name "FOO::BAR <2>") "FOO::BAR"))
  (should (equal (slime-sprof--definition-name "(FLET HELPER :IN FOO::BAR)")
                 "FOO::BAR"))
  (should (equal (slime-sprof--definition-name
                  "(LAMBDA (X &KEY :Y) :IN (SETF FOO::BAR))")
                 "(SETF FOO::BAR)"))
  (should (equal (slime-sprof--definition-name "(SB-PCL::FAST-METHOD FOO (T))")
                 "(SB-PCL::FAST-METHOD FOO (T))")))

(define-slime-ert-test sprof-loaded-source-locations ()
  "Exports keep the functions' source locations, which a loaded profile
uses without a Lisp, unless their files are missing."
  (let* ((eprof--state (eprof--make-state
                              (slime-sprof-tests--profile) nil))
         (source (make-temp-file "eprof" nil ".lisp"))
         (missing (make-temp-name "/nonexistent/eprof-"))
         (file (make-temp-file "eprof" nil ".eprof"))
         (messages '()))
    (unwind-protect
        (progn
          (with-temp-file source (insert "(a)\n\n(defun b ())\n"))
          (setf (eprof-profile-locations (eprof--profile))
                (vector `(:location (:file ,source) (:position 1) nil)
                        `(:location (:file ,source) (:position 6) nil)
                        `(:location (:file ,missing) (:position 1) nil)
                        '(:error "No source location available")))
          (eprof-export file)
          (slime-sprof-load-profile file)
          (should-not (slime-sprof-backend-connection
                       (eprof--backend eprof--state)))
          (should (equal (append (eprof-backend-file-lines
                                  (eprof--backend eprof--state)
                                  (eprof--profile))
                                 nil)
                         `((,source) (,source . 3) (,missing) (nil) (nil))))
          (cl-letf (((symbol-function 'slime-connected-p) #'ignore))
            (save-window-excursion
              (save-current-buffer
                (eprof--show-source 1)
                (with-current-buffer (window-buffer)
                  (should (equal (buffer-file-name) source))
                  (should (= (line-number-at-pos) 3))
                  (kill-buffer))))
            (should-error (eprof--show-source 2) :type 'user-error)
            ;; malloc has none, nor a Lisp name to look up.
            (should-error (eprof--show-source 4) :type 'user-error))
          ;; With a Lisp, it looks up those whose files are missing.
          (cl-letf (((symbol-function 'slime-connected-p) (lambda () t))
                    ((symbol-function 'slime-connection-name)
                     (lambda (&rest _) "lisp"))
                    ((symbol-function 'slime-edit-definition)
                     (lambda (name &rest _) (push name messages))))
            (eprof--show-source 2)
            (should (equal messages '("FOO::B")))))
      (delete-file source)
      (delete-file file)
      (slime-sprof-tests--kill-buffers))))

(define-slime-ert-test sprof-missing-source-file ()
  "Source locations in files that do not exist are not visited."
  (let ((missing (make-temp-name "/nonexistent/eprof-")))
    (should (equal (slime-sprof--missing-source-file
                    `(:location (:file ,missing) (:position 1) nil))
                   missing))
    (should-not (slime-sprof--missing-source-file
                 `(:location (:file ,(locate-library "eprof"))
                             (:position 1) nil)))
    (should-not (slime-sprof--missing-source-file
                 '(:error "No source location available")))
    (let ((messages '()))
      (cl-letf (((symbol-function 'slime-show-source-location)
                 (lambda (&rest _) (error "Should not visit")))
                ((symbol-function 'ding) #'ignore)
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (slime-sprof--show-source-location
         `(:location (:file ,missing) (:position 1) nil)))
      (should (string-match-p "not found" (car messages))))))

(define-slime-ert-test sprof-slime-menu ()
  "SLIME's Profiling menu has the profiler's commands, once."
  ;; As when it is enabled twice.
  (slime-enable-contrib 'slime-sprof)
  (slime-enable-contrib 'slime-sprof)
  (let ((items (remove "--" (assoc "Profiling" slime-easy-menu))))
    (should (equal items (cl-remove-duplicates items :test #'equal)))
    (should (cl-find 'slime-sprof-call-tree (cdr items)
                     :key (lambda (item) (aref item 1)))))
  (let ((commands '()))
    (map-keymap (lambda (_key item)
                  (push (car (last (cl-remove-if-not
                                    #'commandp
                                    (and (listp (cdr-safe item)) (listp item)
                                         item))))
                        commands))
                (easy-menu-get-map (slime-sprof--slime-mode-menu)
                                   '("Profiling")))
    (dolist (command '(slime-profile-report slime-sprof-start
                       slime-sprof-report slime-sprof-call-tree
                       slime-sprof-load-profile))
      (should (= (cl-count command commands) 1)))))

(def-slime-test (sprof-fetch-profile (:fails-for "ccl" "ecl" "clisp" "abcl"
                                                 "allegro" "lispworks"))
    ()
    "Profile some code and check that its functions are in the call tree."
    '(())
  (slime-check-top-level)
  (slime-eval '(cl:progn
                (swank:swank-sprof-start :mode :cpu)
                (cl:let ((x 0))
                        (cl:dotimes (i 50000000 x)
                                    (cl:setq x (cl:logxor x (cl:* i 3)))))
                (swank:swank-sprof-stop)
                nil))
  (let ((done nil)
        (name (format "*eprof: %s*" (slime-connection-name))))
    (slime-sprof-call-tree t)
    (slime-wait-condition "profile fetched"
                          (lambda ()
                            (let ((buffer (get-buffer name)))
                              (and buffer
                                   (with-current-buffer buffer
                                     (> (buffer-size) 0)))))
                          10)
    (with-current-buffer name
      (slime-check "Call tree has samples"
        (> (eprof-node-total eprof--root) 0))
      (slime-check "The timeline has at most every sample"
        ;; It only has samples with timing, which some SBCLs lack.
        (let ((profile (eprof--profile)))
          (cl-flet ((total (samples)
                      (cl-loop for sample across (or samples [])
                               sum (aref sample 2))))
            (<= (total (eprof-profile-timeline profile))
                (total (eprof-profile-samples profile))))))
      (slime-check "Every sample of the timeline has a time"
        (let ((profile (eprof--profile)))
          (= (cl-loop for sample across (or (eprof-profile-timeline
                                             profile)
                                            [])
                      sum (aref sample 2))
             (length (eprof-profile-wall-times profile))
             (length (eprof-profile-cpu-times profile)))))
      (slime-check "Every thread is of the Lisp's process"
        (let* ((profile (eprof--profile))
               (info (eprof-profile-thread-info profile)))
          (and (= (length info) (length (eprof-profile-threads profile)))
               (cl-every (lambda (thread)
                           (and (eql (plist-get thread :pid) (slime-pid))
                                (stringp (plist-get thread :process))))
                         info))))
      (slime-check "Memory is counted if the Lisp records it"
        (let* ((profile (eprof--profile))
               (counters (append (eprof-profile-counters profile) nil))
               (memory (cl-find "Memory" counters
                                :key #'eprof-counter-name :test #'equal))
               (allocation (cl-find "Allocation" counters
                                    :key #'eprof-counter-name
                                    :test #'equal)))
          (if (slime-eval '(cl:and (cl:find-symbol "TRACE-HEAP-USAGE"
                                                   "SB-SPROF")
                                   t))
              (and memory allocation
                   (eq (eprof-counter-kind memory) :accumulated)
                   (eq (eprof-counter-kind allocation) :rate)
                   ;; In use all along.
                   (cl-every #'cl-plusp (eprof--counter-levels memory))
                   (cl-every (lambda (count) (>= count 0))
                             (eprof-counter-counts allocation))
                   (equal (eprof-counter-times memory)
                          (eprof-counter-times allocation))
                   (let ((times (eprof-counter-times memory)))
                     (cl-loop for i from 1 below (length times)
                              always (< (aref times (1- i))
                                        (aref times i)))))
            (null counters))))
      (slime-check "Every function has a source location or an error"
        (let ((locations (slime-eval
                          '(swank-sprof:function-source-locations)))
              (profile (eprof--profile)))
          (and (= (length locations)
                  (length (eprof-profile-functions profile)))
               (cl-every (lambda (location)
                           (memq (car location) '(:location :error)))
                         locations))))
      (slime-check "Exports save the source locations"
        (let ((file (make-temp-file "eprof" nil ".eprof")))
          (unwind-protect
              (progn
                (eprof-export file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (search-forward " :file \"" nil t)))
            (delete-file file))))
      (setq done t))
    (kill-buffer name)
    (slime-check "Done" done)))

(def-slime-test (sprof-demo (:fails-for "ccl" "ecl" "clisp" "abcl"
                                        "allegro" "lispworks"))
    ()
    "Profile the demo program and check that its threads are there."
    '(())
  (slime-check-top-level)
  (let ((name (format "*eprof: %s*" (slime-connection-name))))
    (slime-sprof-tests--kill-buffers)
    (unwind-protect
        (progn
          (slime-sprof-demo)
          (slime-wait-condition "demo profiled"
                                (lambda () (get-buffer name))
                                60)
          (with-current-buffer name
            (let ((profile (eprof--profile)))
              (should (eq (eprof-profile-mode profile) :time))
              (should (cl-subsetp '("server" "consumer")
                                  (append (eprof-profile-threads profile)
                                          nil)
                                  :test #'equal))
              (should (gethash "SPROF-DEMO::DEEP-WALK"
                               (eprof-profile-names profile))))))
      (slime-sprof-tests--kill-buffers))))

(provide 'slime-sprof-tests)
