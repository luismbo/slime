;; -*- lexical-binding: t; -*-
(require 'slime-fancy-sprof)
(require 'slime-tests)
(require 'let-alist nil t)              ; Emacs 25.1

(defvar slime-flamegraph--top)

;;; A small profile, as `swank-fancy-sprof:get-profile' would send it.
;;;
;;;   0 main   1 a   2 b   3 c   4 malloc (foreign)
;;;
;;; Stacks, outermost first, with their sample counts:
;;;   main a b      3   (thread 0)
;;;   main a c      2   (thread 0)
;;;   main b        4   (thread 1)
;;;   main a b a b  1   (thread 0)
;;;   main malloc   1   (thread 1)
;;;
;;; The timeline, in the order the samples were taken:
;;;   thread 0: main a b x2, main a c x2, main a b, main a b a b
;;;   thread 1: main b x2, main malloc, main b x2

(defun slime-sprof-tests--profile ()
  (slime-sprof--parse-profile
   '(:mode :cpu
     :interval 0.01
     :threads ("main thread" "worker")
     :functions (("MAIN" "CL-USER" :lisp)
                 ("FOO::A" "FOO" :lisp)
                 ("FOO::B" "FOO" :lisp)
                 ("BAR::C" "BAR" :lisp)
                 ("malloc" nil :foreign))
     ;; (FUNCTION-ID PREFIX), indexed by stack id
     :stacks ((0 nil)                   ; 0: main
              (1 0)                     ; 1: main a
              (2 1)                     ; 2: main a b
              (3 1)                     ; 3: main a c
              (2 0)                     ; 4: main b
              (1 2)                     ; 5: main a b a
              (2 5)                     ; 6: main a b a b
              (4 0))                    ; 7: main malloc
     :samples ((2 0 3) (3 0 2) (4 1 4) (6 0 1) (7 1 1))
     :timeline ((2 0 2) (4 1 2) (3 0 2) (2 0 1) (7 1 1) (4 1 2) (6 0 1)))))

(defun slime-sprof-tests--graph-buffer (view)
  "Return a scratch buffer for a flame graph or stack chart VIEW."
  (let ((buffer (get-buffer-create " *slime-sprof-test*")))
    (with-current-buffer buffer
      (setq slime-sprof--view view))
    buffer))

(defun slime-sprof-tests--kill-buffers ()
  "Kill every profile buffer, and the help buffer."
  (dolist (buffer (buffer-list))
    (when (or (string-prefix-p "*slime-sprof: " (buffer-name buffer))
              (equal (buffer-name buffer) (help-buffer)))
      (kill-buffer buffer))))

(defun slime-sprof-tests--stacks (samples)
  "Return SAMPLES as a sorted list of (STACK-AS-LIST . COUNT)."
  (sort (mapcar (lambda (s) (cons (append (car s) nil) (cdr s))) samples)
        (lambda (a b) (string< (format "%S" a) (format "%S" b)))))

(defun slime-sprof-tests--transform (&rest transforms)
  (slime-sprof-tests--stacks
   (slime-sprof--transform-samples (slime-sprof-tests--profile)
                                   :transforms transforms)))

(defun slime-sprof-tests--tree (node)
  "Return NODE's subtree as nested lists (FUNC TOTAL SELF CHILDREN...)."
  (cons (slime-sprof-node-func node)
        (cons (slime-sprof-node-total node)
              (cons (slime-sprof-node-self node)
                    (mapcar #'slime-sprof-tests--tree
                            (slime-sprof-node-children node))))))

(define-slime-ert-test sprof-parse-profile ()
  "Stacks are rebuilt from the prefix table, outermost frame first."
  (let ((profile (slime-sprof-tests--profile)))
    (should (equal (aref (slime-sprof-profile-samples profile) 3)
                   [[0 1 2 1 2] 0 1]))
    (should (equal (gethash "BAR::C" (slime-sprof-profile-names profile)) 3))))

(define-slime-ert-test sprof-transform-none ()
  (should (equal (slime-sprof-tests--transform)
                 '(((0 1 2 1 2) . 1) ((0 1 2) . 3) ((0 1 3) . 2)
                   ((0 2) . 4) ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-focus-subtree ()
  (should (equal (slime-sprof-tests--transform '(focus-subtree [0 1] nil))
                 '(((1 2 1 2) . 1) ((1 2) . 3) ((1 3) . 2)))))

(define-slime-ert-test sprof-transform-focus-subtree-inverted ()
  "In the inverted tree, the path starts from the innermost frame."
  (should (equal (slime-sprof-tests--transform '(focus-subtree [2 1] t))
                 '(((0 1 2 1) . 1) ((0 1) . 3)))))

(define-slime-ert-test sprof-transform-focus-function ()
  "Focusing on a function starts stacks at its outermost frame."
  (should (equal (slime-sprof-tests--transform '(focus-function 2))
                 '(((2 1 2) . 1) ((2) . 3) ((2) . 4)))))

(define-slime-ert-test sprof-transform-merge-function ()
  (should (equal (slime-sprof-tests--transform '(merge-function 1))
                 '(((0 2 2) . 1) ((0 2) . 3) ((0 2) . 4) ((0 3) . 2)
                   ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-merge-call-node ()
  "Merging a call node keeps other calls of its function."
  (should (equal (slime-sprof-tests--transform '(merge-call-node [0 1]))
                 '(((0 2 1 2) . 1) ((0 2) . 3) ((0 2) . 4) ((0 3) . 2)
                   ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-drop-function ()
  (should (equal (slime-sprof-tests--transform '(drop-function 1))
                 '(((0 2) . 4) ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-collapse-function-subtree ()
  (should (equal (slime-sprof-tests--transform
                  '(collapse-function-subtree 1))
                 '(((0 1) . 1) ((0 1) . 2) ((0 1) . 3) ((0 2) . 4)
                   ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-collapse-recursion ()
  "Indirect recursion collapses to the outermost call."
  (should (equal (slime-sprof-tests--transform '(collapse-recursion 1))
                 '(((0 1 2) . 1) ((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 4)
                   ((0 4) . 1)))))

(define-slime-ert-test sprof-transform-collapse-direct-recursion ()
  (let ((profile (slime-sprof--parse-profile
                  '(:functions (("F" nil :lisp) ("G" nil :lisp))
                    :threads ("t")
                    :stacks ((0 nil) (0 0) (0 1) (1 2) (0 3))
                    :samples ((4 0 1))))))
    (should (equal (slime-sprof-tests--stacks
                    (slime-sprof--transform-samples
                     profile :transforms '((collapse-direct-recursion 0))))
                   '(((0 1 0) . 1))))))

(define-slime-ert-test sprof-transform-collapse-package ()
  "Consecutive frames of a package become one pseudo-function."
  (let* ((profile (slime-sprof-tests--profile))
         (id (slime-sprof--package-function profile "FOO")))
    (should (= id 5))
    (should (equal (slime-sprof--function-name profile id) "FOO (package)"))
    (should (equal (slime-sprof-tests--stacks
                    (slime-sprof--transform-samples
                     profile :transforms `((collapse-package "FOO" ,id))))
                   '(((0 4) . 1) ((0 5 3) . 2) ((0 5) . 1) ((0 5) . 3)
                     ((0 5) . 4))))))

(define-slime-ert-test sprof-transform-stack ()
  "Transforms apply in order."
  (should (equal (slime-sprof-tests--transform '(focus-function 1)
                                               '(merge-function 2))
                 '(((1 1) . 1) ((1 3) . 2) ((1) . 3)))))

(define-slime-ert-test sprof-thread-and-filter ()
  (let ((profile (slime-sprof-tests--profile)))
    (should (equal (slime-sprof-tests--stacks
                    (slime-sprof--transform-samples profile :thread 1))
                   '(((0 2) . 4) ((0 4) . 1))))
    (should (equal (slime-sprof-tests--stacks
                    (slime-sprof--transform-samples profile
                                                    :filter "bar::, MALLOC"))
                   '(((0 1 3) . 2) ((0 4) . 1))))))

(define-slime-ert-test sprof-build-tree ()
  (let ((samples (slime-sprof--transform-samples (slime-sprof-tests--profile))))
    (should (equal (slime-sprof-tests--tree (slime-sprof--build-tree samples))
                   '(nil 11 0
                         (0 11 0
                            (1 6 0
                               (2 4 3 (1 1 0 (2 1 1)))
                               (3 2 2))
                            (2 4 4)
                            (4 1 1)))))))

(define-slime-ert-test sprof-build-inverted-tree ()
  "Only the roots of the inverted tree have self samples."
  (let ((samples (slime-sprof--transform-samples (slime-sprof-tests--profile))))
    (should (equal (slime-sprof-tests--tree
                    (slime-sprof--build-tree samples t))
                   '(nil 11 0
                         (2 8 8
                            (0 4 0)
                            (1 4 0 (0 3 0) (2 1 0 (1 1 0 (0 1 0)))))
                         (3 2 2 (1 2 0 (0 2 0)))
                         (4 1 1 (0 1 0)))))))

(define-slime-ert-test sprof-callers-and-callees ()
  "The trees of callers and callees merge every call of a function, counting from its
outermost frame."
  (let ((samples (slime-sprof--transform-samples (slime-sprof-tests--profile))))
    (should (equal (slime-sprof-tests--tree
                    (slime-sprof--callees-tree samples 1))
                   '(nil 6 0 (1 6 0 (2 4 3 (1 1 0 (2 1 1))) (3 2 2)))))
    (should (equal (slime-sprof-tests--tree
                    (slime-sprof--callers-tree samples 2))
                   '(nil 8 0 (2 8 8 (0 4 0) (1 4 0 (0 4 0))))))))

(define-slime-ert-test sprof-function-table ()
  "Total counts a sample once per function, however deep its recursion."
  (let* ((samples (slime-sprof--transform-samples (slime-sprof-tests--profile)))
         (table (slime-sprof--function-table samples 5)))
    (should (equal (car table) [0 0 8 2 1]))
    (should (equal (cdr table) [11 6 8 2 1]))))

(define-slime-ert-test sprof-breadcrumbs ()
  "Breadcrumbs elide the middle steps to fit, and lead back to a step."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil)))
    (setf (slime-sprof-state-transforms slime-sprof--state)
          '((drop-function 3) (merge-function 2) (focus-function 1)))
    (should (equal (substring-no-properties
                    (slime-sprof--breadcrumbs slime-sprof--state))
                   "CPU · all threads › Focus: FOO::A › Merge: FOO::B › Drop: BAR::C"))
    (let ((short (slime-sprof--breadcrumbs slime-sprof--state 50)))
      (should (equal (substring-no-properties short)
                     "CPU · all threads › … 2 more › Drop: BAR::C"))
      (should (eq (get-text-property (string-match "…" short)
                                     'slime-sprof-crumb short)
                  'menu)))
    (slime-sprof--pop-to 1)
    (should (equal (slime-sprof-state-transforms slime-sprof--state)
                   '((focus-function 1))))
    (should (equal (slime-sprof--abbreviate "(LAMBDA (X) :IN FOO::BAR)" 15)
                   "(LAMBDA…O::BAR)"))))

(define-slime-ert-test sprof-export-and-load ()
  "An exported profile starts with a report, and loads back with its
transforms; folded stacks have one line per stack shown."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (file (make-temp-file "slime-sprof" nil ".sprof"))
        (folded (make-temp-file "slime-sprof" nil ".folded")))
    (unwind-protect
        (progn
          ;; A collapsed package adds a pseudo-function to the profile.
          (setf (slime-sprof-state-transforms slime-sprof--state)
                (list (list 'collapse-package "FOO"
                            (slime-sprof--package-function
                             (slime-sprof--profile) "FOO"))))
          (slime-sprof-export file)
          (slime-sprof-export folded)
          (with-temp-buffer
            (insert-file-contents file)
            (should (looking-at ";;; -\\*- mode: lisp-data"))
            (should (search-forward ";;;         8  72.7%        10  90.9%  FOO (package)"
                                    nil t)))
          (with-temp-buffer
            (insert-file-contents folded)
            (should (equal (sort (split-string (buffer-string) "\n" t) #'string<)
                           '("MAIN;FOO_(package) 1" "MAIN;FOO_(package) 3"
                             "MAIN;FOO_(package) 4"
                             "MAIN;FOO_(package);BAR::C 2" "MAIN;malloc 1"))))
          (let ((old slime-sprof--state))
            (slime-sprof-load-profile file)
            (should-not (eq slime-sprof--state old))
            (should (equal (slime-sprof-state-transforms slime-sprof--state)
                           '((collapse-package "FOO" 5))))
            (should (equal (slime-sprof-tests--stacks
                            (slime-sprof--samples slime-sprof--state))
                           (slime-sprof-tests--stacks
                            (slime-sprof--samples old))))
            (should (equal (slime-sprof-profile-timeline
                            (slime-sprof-state-profile slime-sprof--state))
                           (slime-sprof-profile-timeline
                            (slime-sprof-state-profile old))))))
      (delete-file file)
      (delete-file folded)
      (slime-sprof-tests--kill-buffers))))

(defun slime-sprof-tests--firefox-stacks (profile thread)
  "Return the samples of THREAD of PROFILE, parsed from JSON, as lists of
function names, outermost first."
  (let-alist (aref (alist-get 'threads profile) thread)
    (let ((strings (let-alist profile .shared.stringArray)))
      (mapcar (lambda (stack)
                (let ((names '()))
                  (while stack
                    (push (aref strings
                                (aref .funcTable.name
                                      (aref .frameTable.func
                                            (aref .stackTable.frame stack))))
                          names)
                    (setq stack (aref .stackTable.prefix stack)))
                  names))
              .samples.stack))))

(defun slime-sprof-tests--parse-json (json)
  (let ((json-null nil) (json-false nil) (json-array-type 'vector))
    (json-read-from-string (decode-coding-string json 'utf-8))))

(define-slime-ert-test sprof-firefox-profile ()
  "The Firefox Profiler's format has every sample, in order, with its time."
  (skip-unless (featurep 'let-alist))
  (let* ((profile (slime-sprof-tests--profile))
         (state (slime-sprof--make-state profile nil)))
    (setf (slime-sprof-profile-timeline profile)
          (vconcat (cl-sort (append (slime-sprof-profile-timeline profile) nil)
                            #'< :key (lambda (sample) (aref sample 1)))))
    ;; Two samples of the first thread have the same time.
    (setf (slime-sprof-profile-wall-times profile)
          [1000 2000 2000 4000 5000 6000 1500 2500 3500 4500 5500]
          (slime-sprof-profile-cpu-times profile)
          [10 30 60 100 150 210 5 6 7 8 9]
          (slime-sprof-profile-locations profile)
          (vector '(:location (:file "/no/such/é.lisp") (:position 5) nil)
                  '(:error "none") '(:error "none") '(:error "none")
                  '(:error "none")))
    ;; What the views show makes no difference.
    (setf (slime-sprof-state-filter state) "malloc")
    (let* ((json (slime-sprof--firefox-json state))
           (parsed (slime-sprof-tests--parse-json json)))
      (should-not (multibyte-string-p json))
      (should (equal (slime-sprof-tests--firefox-stacks parsed 0)
                     '(("MAIN" "FOO::A" "FOO::B") ("MAIN" "FOO::A" "FOO::B")
                       ("MAIN" "FOO::A" "BAR::C") ("MAIN" "FOO::A" "BAR::C")
                       ("MAIN" "FOO::A" "FOO::B")
                       ("MAIN" "FOO::A" "FOO::B" "FOO::A" "FOO::B"))))
      (should (equal (nth 2 (slime-sprof-tests--firefox-stacks parsed 1))
                     '("MAIN" "malloc")))
      (let* ((strings (let-alist parsed .shared.stringArray))
             (string (lambda (i) (and i (aref strings i)))))
        (let-alist (aref (alist-get 'threads parsed) 0)
          (should (equal .name "main thread"))
          (should .isMainThread)
          (should (apply #'< (append .samples.time nil)))
          (should (= (aref .samples.time 5) 6))
          (should (equal .samples.threadCPUDelta [nil 20 30 40 50 60]))
          (should (equal (mapcar string .resourceTable.name)
                         '("CL-USER" "FOO" "BAR")))
          (should (equal .funcTable.resource [0 1 1 2]))
          (should (equal (mapcar string .funcTable.fileName)
                         '("/no/such/é.lisp" nil nil nil))))
        (let-alist (aref (alist-get 'threads parsed) 1)
          ;; Foreign functions have no package.
          (should (equal .funcTable.resource [0 1 -1]))
          (should (equal .frameTable.category [0 0 1])))))))

(define-slime-ert-test sprof-firefox-untimed ()
  "Without sample times, samples are exported at regular intervals."
  (skip-unless (featurep 'let-alist))
  (let* ((profile (slime-sprof-tests--profile))
         (state (slime-sprof--make-state profile nil)))
    (setf (slime-sprof-profile-timeline profile) nil)
    (let ((parsed (slime-sprof-tests--parse-json
                   (slime-sprof--firefox-json state))))
      (let-alist (aref (alist-get 'threads parsed) 0)
        (should (= .samples.length 6))
        (should (= (aref .samples.time 1) 10))
        (should-not .samples.threadCPUDelta)))))

(define-slime-ert-test sprof-location-lines ()
  "Source locations are turned into lines."
  (let ((file (make-temp-file "slime-sprof" nil ".lisp")))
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

(define-slime-ert-test sprof-firefox-server ()
  "The profile is served only at its own URL, to the profiler's pages."
  (let ((slime-sprof--firefox-server nil)
        (slime-sprof-firefox-profiler-url "https://example.org/profiler/"))
    (unwind-protect
        (let* ((url (slime-sprof--firefox-serve "{\"a\":1}"))
               (path (and (string-match "\\`http://127\\.0\\.0\\.1:[0-9]+\\(/.+\\)" url)
                          (match-string 1 url)))
               (port (process-contact slime-sprof--firefox-server :service)))
          (cl-flet ((request (&rest chunks)
                      (let* ((reply "")
                             (client (make-network-process
                                      :name "slime-sprof-test" :coding 'binary
                                      :host "127.0.0.1" :service port
                                      :sentinel #'ignore
                                      :filter (lambda (_ chunk)
                                                (setq reply
                                                      (concat reply chunk))))))
                        (dolist (chunk chunks)
                          (process-send-string client chunk)
                          (accept-process-output nil 0.05))
                        (with-timeout (5)
                          (while (process-live-p client)
                            (accept-process-output nil 0.05)))
                        reply)))
            ;; Requests may come in pieces, and more than once.
            (dotimes (_ 2)
              (let ((reply (request (format "GET %s HT" path)
                                    "TP/1.1\r\nHost: x\r\n\r\n")))
                (should (string-prefix-p "HTTP/1.1 200 " reply))
                (should (string-match-p
                         "^Access-Control-Allow-Origin: https://example.org\r$"
                         reply))
                (should (string-suffix-p "\r\n\r\n{\"a\":1}" reply))))
            (let ((reply (request "GET / HTTP/1.1\r\n\r\n")))
              (should (string-prefix-p "HTTP/1.1 404 " reply))
              (should-not (string-match-p "{" reply)))))
      (when slime-sprof--firefox-server
        (delete-process slime-sprof--firefox-server)))))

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
  (let* ((slime-sprof--state (slime-sprof--make-state
                              (slime-sprof-tests--profile) nil))
         (source (make-temp-file "slime-sprof" nil ".lisp"))
         (missing (make-temp-name "/nonexistent/slime-sprof-"))
         (file (make-temp-file "slime-sprof" nil ".sprof"))
         (shown '())
         (messages '()))
    (unwind-protect
        (progn
          (setf (slime-sprof-profile-locations (slime-sprof--profile))
                (vector `(:location (:file ,source) (:position 1) nil)
                        `(:location (:file ,source) (:position 1) nil)
                        `(:location (:file ,missing) (:position 1) nil)
                        '(:error "No source location available")))
          (slime-sprof-export file)
          (slime-sprof-load-profile file)
          (should-not (slime-sprof-state-connection slime-sprof--state))
          (should (equal (length (slime-sprof-profile-locations
                                  (slime-sprof--profile)))
                         4))
          (cl-letf (((symbol-function 'slime-show-source-location)
                     (lambda (location &rest _) (push location shown)))
                    ((symbol-function 'slime-connected-p) #'ignore)
                    ((symbol-function 'ding) #'ignore)
                    ((symbol-function 'message)
                     (lambda (format &rest args)
                       (push (apply #'format format args) messages))))
            (slime-sprof--show-source 1)
            (should (equal (car shown)
                           `(:location (:file ,source) (:position 1) nil)))
            (slime-sprof--show-source 2)
            (should (= (length shown) 1))
            (should (string-match-p "not found" (car messages)))
            ;; malloc has none, nor a Lisp name to look up.
            (should-error (slime-sprof--show-source 4) :type 'user-error)))
      (delete-file source)
      (delete-file file)
      (slime-sprof-tests--kill-buffers))))

(define-slime-ert-test sprof-menus ()
  "The transient menus can be defined."
  (when (require 'transient nil t)
    (slime-sprof--define-menus)
    (should (commandp 'slime-sprof--menu))
    (should (commandp 'slime-sprof--transform-menu))))

(define-slime-ert-test sprof-tree-shift ()
  "A shifted tree drops the indentation of the levels shifted, and marks
the lines of shallower nodes."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (buffer (get-buffer-create " *slime-sprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (slime-sprof-tree-mode)
          (setq slime-sprof--view 'tree)
          (slime-sprof--tree-refresh)
          (should (string-match-p "  ▾ MAIN\n +[0-9].*    ▾ FOO::A\n"
                                  (buffer-string)))
          (setq slime-sprof--tree-shift 1)
          (slime-sprof--tree-render)
          (should (string-match-p "shifted 1 levels" (slime-sprof--header-line)))
          (should (string-match-p "  ‹▾ MAIN\n +[0-9].*  ▾ FOO::A\n"
                                  (buffer-string))))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-flame-graph ()
  "The flame graph and stack chart are drawn with lib/slime-flamegraph.el,
and map their frames back to the profile's functions."
  (if (not (slime-sprof--flamegraph-available-p))
      (should (< emacs-major-version 30))
    (let ((slime-sprof--state (slime-sprof-tests--timed-state)))
      (dolist (view '(flamegraph stack-chart))
        (let ((buffer (slime-sprof-tests--graph-buffer view)))
          (unwind-protect
              (with-current-buffer buffer
                (slime-sprof--flamegraph-refresh)
                (should (derived-mode-p 'slime-flamegraph-mode))
                (should slime-sprof-flamegraph-mode)
                (should (eq slime-sprof--view view))
                (should (equal (plist-get (slime-sprof--context) :function)
                               0))
                (should (string-match-p "FOO::A" (buffer-string)))
                ;; The keys of the other views win over the flame graph's.
                (should (eq (key-binding "f") 'slime-sprof-focus-function))
                (should (eq (key-binding "d") 'slime-sprof-drop-function))
                (should (eq (key-binding "r") 'slime-sprof-collapse-recursion))
                (should (eq (key-binding "v") 'slime-sprof-view-source))
                (should (eq (key-binding "=") 'slime-sprof-describe-function))
                (should (eq (key-binding "]") 'slime-flamegraph-forward)))
            (kill-buffer buffer)))))))

(define-slime-ert-test sprof-tree-view ()
  "The call tree view expands the heaviest path and follows transforms."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (buffer (get-buffer-create " *slime-sprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (slime-sprof-tree-mode)
          (setq slime-sprof--view 'tree)
          (slime-sprof--tree-refresh)
          (should (equal (slime-sprof-node-func
                          (get-text-property (point) 'slime-sprof-node))
                         2))
          (should (string-match-p "^ +1   9\\.1% +1 +FOO::B$"
                                  (buffer-string)))
          (slime-sprof-merge-function)
          (should (equal (slime-sprof-state-transforms slime-sprof--state)
                         '((merge-function 2))))
          (should-not (string-match-p "FOO::B" (buffer-string)))
          (slime-sprof-pop-transform)
          (should (string-match-p "FOO::B" (buffer-string)))
          (slime-sprof-tree-toggle-inverted)
          (should (string-match-p "^ +8 +72\\.7% +8  ▾ FOO::B$"
                                  (buffer-string))))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-tree-cycle-global ()
  "S-TAB cycles the tree: collapsed, hot paths, all, and back."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (buffer (get-buffer-create " *slime-sprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (slime-sprof-tree-mode)
          (setq slime-sprof--view 'tree)
          (slime-sprof--tree-refresh)
          (cl-flet ((cycle ()
                      (let ((this-command 'slime-sprof-tree-cycle-global))
                        (slime-sprof-tree-cycle-global)
                        (setq last-command this-command)))
                    (lines () (count-lines (point-min) (point-max))))
            ;; Point is at the end of the heaviest path, MAIN A B A B.
            (should (equal (slime-sprof--tree-key-at-point) '(2 1 2 1 0)))
            (setq last-command nil)
            (cycle)
            (should (equal slime-sprof--tree-cycle 'collapsed))
            (should (= (lines) 1))
            (should (equal (slime-sprof--tree-key-at-point) '(0)))
            (cycle)
            (should (equal slime-sprof--tree-cycle 'hot))
            (cycle)
            (should (equal slime-sprof--tree-cycle 'all))
            ;; MAIN A B A B is the deepest node.
            (should (gethash '(1 2 1 0) slime-sprof--expanded))
            (should (= (lines) 8))
            (cycle)
            (should (equal slime-sprof--tree-cycle 'collapsed))
            ;; Another command in between starts over.
            (cycle)
            (setq last-command 'next-line)
            (cycle)
            (should (equal slime-sprof--tree-cycle 'collapsed))))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-tree-point-after-transform ()
  "Point and the expanded nodes follow transforms, and undoing them."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (buffer (get-buffer-create " *slime-sprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (slime-sprof-tree-mode)
          (setq slime-sprof--view 'tree)
          (slime-sprof--tree-refresh)
          ;; MAIN A B A B, the end of the heaviest path.
          (should (equal (slime-sprof--tree-key-at-point) '(2 1 2 1 0)))
          ;; Focusing on B goes to the same B, under the new root B.
          (slime-sprof-focus-function)
          (should (equal (slime-sprof--tree-key-at-point) '(2 1 2)))
          ;; Merging B goes to what B became: B A B -> A.
          (slime-sprof-merge-function)
          (should (equal (slime-sprof--tree-key-at-point) '(1)))
          ;; Undoing goes back to where point was before each step.
          (slime-sprof-pop-transform)
          (should (equal (slime-sprof--tree-key-at-point) '(2 1 2)))
          (slime-sprof-pop-transform)
          (should (equal (slime-sprof--tree-key-at-point) '(2 1 2 1 0)))
          ;; Dropping A goes to its nearest caller left, MAIN.
          (slime-sprof--tree-goto-key '(1 2 1 0))
          (slime-sprof-drop-function)
          (should (equal (slime-sprof--tree-key-at-point) '(0)))
          (slime-sprof-pop-transform)
          (should (equal (slime-sprof--tree-key-at-point) '(1 2 1 0)))
          ;; Merging the call node MAIN A keeps the expanded MAIN A C
          ;; as MAIN C, and point on MAIN A B as MAIN B.
          (slime-sprof--tree-goto-key '(1 0))
          (slime-sprof-tree-expand-all)
          (slime-sprof--tree-goto-key '(2 1 0))
          (slime-sprof--tree-goto-key '(1 0))
          (slime-sprof-merge-call-node)
          (should (equal (slime-sprof--tree-key-at-point) '(0)))
          (should (gethash '(2 0) slime-sprof--expanded))
          (should (gethash '(1 2 0) slime-sprof--expanded)))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-describe-callers-callees ()
  "The description's \"Callers and callees\" quits it and shows them,
from the profile view the description came from."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (slime-sprof--show 'tree state))
                   (origin (get-buffer-window main)))
              (select-window origin)
              (delete-other-windows)
              (with-current-buffer main
                (slime-sprof-describe-function 1))
              (let ((help (get-buffer-window (help-buffer))))
                (should help)
                (select-window help)
                (with-current-buffer (help-buffer)
                  (goto-char (point-min))
                  (search-forward "Callers and callees")
                  (push-button (1- (point))))
                (should-not (get-buffer-window (help-buffer)))
                (should (eq (selected-window) origin))
                (should (eq (window-buffer origin) main))
                (should (eq (buffer-local-value 'slime-sprof--view main)
                            'table))
                (should (get-buffer-window
                         (slime-sprof--buffer-name state 'callers)))
                (should (eql (slime-sprof-state-selected state) 1)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-column-titles ()
  "The column titles are in the header line, as wide as the profile needs."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (slime-sprof--show 'tree state)
            ;; 11 samples: the columns fit "Total".
            (should (= (slime-sprof--count-width) 5))
            (let ((header (substring-no-properties (slime-sprof--header-line))))
              (should (string-match-p
                       "\\` Total      %%  Self  Call tree · CPU · all threads"
                       header)))
            ;; Each line starts with its node, under the titles.
            (goto-char (point-min))
            (should (looking-at "   11 100\\.0%     0  ▾ MAIN$"))
            (slime-sprof--show 'table state)
            (let ((header (slime-sprof--header-line)))
              (should (string-match-p "\\`  Self      %% Total      %%  Function list"
                                      (substring-no-properties header)))
              (should (eq (get-text-property (string-match "Total" header)
                                             'slime-sprof-sort header)
                          'total))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-downcase-names ()
  "Names are downcased on request, but not |symbols|, C names or strings,
unless these are all in upper case."
  (should (equal (slime-sprof--downcase-name
                  "(LAMBDA (X) :IN \"/Tmp/Foo.LISP\")")
                 "(lambda (x) :in \"/Tmp/Foo.LISP\")"))
  (should (equal (slime-sprof--downcase-name "(FLET |Body| :IN FOO::BAR)")
                 "(flet |Body| :in foo::bar)"))
  (should (equal (slime-sprof--downcase-name "(FLET |BODY| :IN FOO::BAR)")
                 "(flet |BODY| :in foo::bar)"))
  (should (equal (slime-sprof--downcase-name
                  "(FLET \"WITHOUT-INTERRUPTS-BODY-\" :IN SB-THREAD::RUN)")
                 "(flet \"without-interrupts-body-\" :in sb-thread::run)"))
  (let ((profile (slime-sprof-tests--profile)))
    (let ((slime-sprof-downcase-names nil))
      (should (equal (slime-sprof--display-name profile 1) "FOO::A")))
    (let ((slime-sprof-downcase-names t))
      (should (equal (slime-sprof--display-name profile 1) "foo::a"))
      (should (equal (slime-sprof--display-name profile 4) "malloc"))
      (should (equal (slime-sprof--function-name profile 1) "FOO::A")))))

(define-slime-ert-test sprof-display-options ()
  "Downcased names, stripes and line highlighting in the call tree."
  (let ((slime-sprof--state (slime-sprof--make-state
                             (slime-sprof-tests--profile) nil))
        (slime-sprof-downcase-names t)
        (slime-sprof-stripes t)
        (slime-sprof-highlight-line t)
        (buffer (get-buffer-create " *slime-sprof-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (slime-sprof-tree-mode)
          (setq slime-sprof--view 'tree)
          (slime-sprof--tree-refresh)
          (should hl-line-mode)
          (let ((case-fold-search nil))
            (should (string-match-p "foo::b" (buffer-string)))
            (should-not (string-match-p "FOO::B" (buffer-string))))
          ;; Point is still on function 2, whatever its displayed name.
          (should (equal (slime-sprof-node-func
                          (get-text-property (point) 'slime-sprof-node))
                         2))
          ;; Every other line has a background.
          (let ((backgrounds
                 (cl-loop for line from 1 to 4
                          collect (save-excursion
                                    (goto-char (point-min))
                                    (forward-line (1- line))
                                    (let ((face (get-text-property
                                                 (point) 'face)))
                                      (and (consp face)
                                           (cl-some (lambda (f)
                                                      (and (consp f)
                                                           (plist-get
                                                            f :background)))
                                                    (if (keywordp (car face))
                                                        (list face)
                                                      face))))))))
            (should-not (nth 0 backgrounds))
            (should (nth 1 backgrounds))
            (should-not (nth 2 backgrounds))
            (should (nth 3 backgrounds)))
          (let ((slime-sprof-highlight-line nil)
                (slime-sprof-stripes nil))
            (slime-sprof--tree-refresh)
            (should-not hl-line-mode)))
      (kill-buffer buffer))))

(define-slime-ert-test sprof-flame-graph-orientation ()
  "The flame graph can be drawn bottom-up, with downcased names."
  (when (slime-sprof--flamegraph-available-p)
    (let ((slime-sprof--state (slime-sprof--make-state
                               (slime-sprof-tests--profile) nil))
          (slime-sprof-downcase-names t)
          (buffer (slime-sprof-tests--graph-buffer 'flamegraph)))
      (unwind-protect
          (with-current-buffer buffer
            (let ((slime-sprof-flame-graph-orientation 'top-down))
              (slime-sprof--flamegraph-refresh)
              (should (eq slime-flamegraph-orientation 'top-down)))
            (let ((slime-sprof-flame-graph-orientation 'bottom-up))
              (slime-sprof--flamegraph-refresh)
              (should (eq slime-flamegraph-orientation 'bottom-up)))
            (should (string-match-p "foo::a" (buffer-string)))
            ;; Frames still map back to functions.
            (goto-char (point-min))
            (should (search-forward "foo::a" nil t))
            (backward-char)
            (should (equal (plist-get (slime-sprof--context) :function) 1)))
        (kill-buffer buffer)))))

(define-slime-ert-test sprof-missing-source-file ()
  "Source locations in files that do not exist are not visited."
  (let ((missing (make-temp-name "/nonexistent/slime-sprof-")))
    (should (equal (slime-sprof--missing-source-file
                    `(:location (:file ,missing) (:position 1) nil))
                   missing))
    (should-not (slime-sprof--missing-source-file
                 `(:location (:file ,(locate-library "slime-sprof"))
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

(define-slime-ert-test sprof-view-from-callers ()
  "Switching views from the callers' window uses the profile's window,
and kills the buffers of callers and callees."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let ((main (slime-sprof--show 'tree state)))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (with-current-buffer main
                (slime-sprof-callers-and-callees))
              (let ((window (get-buffer-window main))
                    (callers (get-buffer (slime-sprof--buffer-name
                                          state 'callers))))
                (should callers)
                (select-window (get-buffer-window callers))
                (with-current-buffer callers
                  (slime-sprof-call-tree))
                (should (eq (selected-window) window))
                (should (eq (window-buffer) main))
                (should (eq (buffer-local-value 'slime-sprof--view main)
                            'tree))
                (should-not (buffer-live-p callers))
                (should-not (get-buffer (slime-sprof--buffer-name
                                         state 'callees)))
                (should (one-window-p)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-header-clear ()
  "The header line has buttons to clear the filter and the search."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (slime-sprof--show 'tree state)
            (cl-flet ((click (text)
                        (let* ((header (slime-sprof--header-line))
                               (pos (string-match (regexp-quote text) header)))
                          (should pos)
                          (should (lookup-key
                                   (get-text-property pos 'local-map header)
                                   [header-line mouse-1]))
                          (slime-sprof-breadcrumb-click
                           (list 'mouse-1
                                 (list (selected-window) 'header-line
                                       '(0 . 0) 0 (cons header pos)))))))
              (should-not (string-match-p "clear" (slime-sprof--header-line)))
              (slime-sprof-filter "B")
              (slime-sprof-search "A")
              (slime-sprof-toggle-swank-frames)
              ;; The filter comes first.
              (click "[clear]")
              (should-not (slime-sprof-state-filter state))
              (should (slime-sprof-state-search state))
              (click "[clear]")
              (should-not (slime-sprof-state-search state))
              (click "[show]")
              (should-not (slime-sprof-state-hide-swank state))
              ;; Clicking the text asks for another.
              (slime-sprof-filter "B")
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_ initial &rest _) (concat initial "2"))))
                (click "filter:"))
              (should (equal (slime-sprof-state-filter state) "B2"))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-hide-callers ()
  "The key that shows a function's callers and callees hides them too."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (slime-sprof-show-timeline nil)
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (let ((main (progn (delete-other-windows)
                             (slime-sprof--show 'table state))))
            (cl-flet ((press ()
                        (set-buffer (window-buffer))
                        (call-interactively (key-binding "S"))
                        (set-buffer (window-buffer)))
                      (shown ()
                        (and (get-buffer (slime-sprof--buffer-name
                                          state 'callers))
                             (slime-sprof-state-selected state))))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (let ((first (slime-sprof--function-at-point)))
                (press)
                (should (eql (shown) first))
                ;; Another function's replace them.
                (forward-line 1)
                (let ((second (slime-sprof--function-at-point)))
                  (should-not (eql first second))
                  (press)
                  (should (eql (shown) second))
                  (press)
                  (should-not (shown))
                  (should (one-window-p))
                  (should (eql (slime-sprof--function-at-point) second))
                  ;; From the callers too.
                  (press)
                  (select-window (get-buffer-window
                                  (slime-sprof--buffer-name state 'callers)))
                  (press)
                  (should-not (shown))
                  (should (eq (window-buffer) main))
                  (should (one-window-p))))))
        (slime-sprof-tests--kill-buffers)))))

;; FOO::A calls FOO::B on 4 of its 9 samples, the last line of its callees.
(define-slime-ert-test sprof-side-trees-start-at-top ()
  "The callers and callees of another function start at their first line."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (let* ((main (progn (delete-other-windows)
                              (slime-sprof--show 'table state)))
                 (names (slime-sprof-profile-names (slime-sprof-state-profile state)))
                 (a (gethash "FOO::A" names))
                 (b (gethash "FOO::B" names)))
            (select-window (get-buffer-window main))
            (delete-other-windows)
            (with-current-buffer main
              (slime-sprof--show-callers-callees a))
            (let ((callees (get-buffer (slime-sprof--buffer-name state 'callees))))
              (with-current-buffer callees
                (should (= (line-number-at-pos) 1))
                (goto-char (point-max))
                (forward-line -1)
                (set-window-point (get-buffer-window callees) (point)))
              ;; Refreshing the same function keeps the line...
              (with-current-buffer main
                (slime-sprof--show-callers-callees a))
              (with-current-buffer callees
                (should (> (line-number-at-pos) 1)))
              ;; ...and another function's tree starts at its root.
              (with-current-buffer main
                (slime-sprof--show-callers-callees b))
              (dolist (part '(callers callees))
                (with-current-buffer (slime-sprof--buffer-name state part)
                  (should (= (line-number-at-pos) 1))
                  (should (= slime-sprof--tree-shift 0))
                  (should (= (window-start (get-buffer-window)) (point-min)))
                  (should (looking-at-p "FOO::B$"))))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-profile-buffers ()
  "Each profile has one buffer, whose name it keeps across views, and
loaded profiles get buffers of their own."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (file (make-temp-file "slime-sprof" nil ".sprof"))
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (setf (slime-sprof-state-name state) "test")
            (let ((main (slime-sprof--show 'tree state)))
              (should (equal (buffer-name main) "*slime-sprof: test*"))
              (with-current-buffer main
                (slime-sprof-export file)
                (slime-sprof-callers-and-callees))
              (should (= (length (slime-sprof--buffers state)) 3))
              (with-current-buffer main
                (slime-sprof--show 'tree state))
              (should (equal (slime-sprof--buffers state) (list main)))
              ;; The tree's point survives other views.
              (with-current-buffer main
                (let ((key (slime-sprof--tree-key-at-point)))
                  (should key)
                  (slime-sprof--show 'table state)
                  (should (eq slime-sprof--view 'table))
                  (slime-sprof--show 'tree state)
                  (should (equal (slime-sprof--tree-key-at-point) key))))
              ;; Loading the file twice makes two more profiles.
              (slime-sprof-load-profile file)
              (slime-sprof-load-profile file)
              (let* ((name (file-name-nondirectory file))
                     (one (get-buffer (format "*slime-sprof: %s*" name)))
                     (two (get-buffer (format "*slime-sprof: %s<2>*" name))))
                (should one)
                (should two)
                (should (= (length (slime-sprof--buffers)) 3))
                ;; Transforms in one profile leave the others alone.
                (with-current-buffer one
                  (slime-sprof-drop-function))
                (should (slime-sprof-state-transforms
                         (buffer-local-value 'slime-sprof--state one)))
                (should-not (slime-sprof-state-transforms
                             (buffer-local-value 'slime-sprof--state two)))
                (should-not (slime-sprof-state-transforms state)))))
        (delete-file file)
        (slime-sprof-tests--kill-buffers)))))

(defun slime-sprof-tests--view-menu ()
  "Return the menu of views as Emacs shows it: (LABEL ENABLED MARKED)."
  (let ((items '()))
    (map-keymap
     (lambda (_key item)
       (when (eq (car-safe item) 'menu-item)
         (let* ((props (nthcdr 3 item))
                (enable (plist-member props :enable)))
           (when (nth 2 item)
             (push (list (nth 1 item)
                         (and (or (null enable)
                                  (eval (cadr enable) t))
                              t)
                         (and (eval (cdr (plist-get props :button)) t) t))
                   items)))))
     (easy-menu-create-menu "Views" (cdr (slime-sprof--view-menu))))
    (nreverse items)))

(define-slime-ert-test sprof-header-menus ()
  "The view and thread in the header line open menus when clicked."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil)))
    (save-window-excursion
      (unwind-protect
          (with-current-buffer (slime-sprof--show 'tree state)
            (let ((header (slime-sprof--header-line)))
              (should (eq (get-text-property (string-match "Call tree" header)
                                             'slime-sprof-crumb header)
                          'view))
              (should (eq (get-text-property (string-match "all threads"
                                                           header)
                                             'slime-sprof-crumb header)
                          'thread)))
            (should (equal (mapcar #'car (slime-sprof-tests--view-menu))
                           '("Call tree" "Inverted call tree" "Flame graph"
                             "Function list" "Stack chart" "Marker chart"
                             "Marker table" "Timeline" "Full frame")))
            (pcase-dolist (`(,label ,enabled ,marked)
                           (slime-sprof-tests--view-menu))
              (should (eq marked (equal label "Call tree")))
              ;; This profile has no sample times.
              (should (eq enabled
                          (pcase label
                            ("Flame graph"
                             (slime-sprof--flamegraph-available-p))
                            ((or "Stack chart" "Timeline") nil)
                            (_ t)))))
            ;; The call tree's entries show the keys that do the same.
            (cl-flet ((keys ()
                        (cl-loop for item in (cdr (slime-sprof--view-menu))
                                 repeat 2
                                 collect (plist-get (cddr (append item nil))
                                                    :keys))))
              (should (equal (keys) '("1" "i")))
              (setf (slime-sprof-state-inverted state) t)
              (should (equal (keys) '("i" "1")))
              (let ((slime-sprof--view 'table))
                (should (equal (keys) '(nil "1"))))
              (setf (slime-sprof-state-inverted state) nil))
            (should (equal (mapcar (lambda (item) (aref item 0))
                                   (cdr (slime-sprof--thread-menu)))
                           '("All threads" "0: main thread (6 samples)"
                             "1: worker (5 samples)")))
            (slime-sprof--set-thread 1)
            (should (eql (slime-sprof-state-thread state) 1))
            (slime-sprof--show-tree t)
            (should (slime-sprof-state-inverted state))
            (should (string-match-p "Inverted call tree"
                                    (slime-sprof--header-line))))
        (slime-sprof-tests--kill-buffers)))))

;;; A profile with the time of each sample, in microseconds:
;;;
;;;   busy   main a b at 10, 20, 30 ms, main a c at 40, 50 ms, all CPU
;;;   idle   main b at 10, 50 ms, with 4 ms of CPU time in between

(defun slime-sprof-tests--timed-state ()
  (let ((state (slime-sprof--make-state
                (slime-sprof--parse-profile
                 '(:mode :cpu
                   :interval 0.01
                   :threads ("idle" "busy")
                   :functions (("MAIN" "CL-USER" :lisp)
                               ("FOO::A" "FOO" :lisp)
                               ("FOO::B" "FOO" :lisp)
                               ("BAR::C" "BAR" :lisp))
                   :stacks ((0 nil) (1 0) (2 1) (3 1) (2 0))
                   :samples ((4 0 2) (2 1 3) (3 1 2))
                   :timeline ((4 0 2) (2 1 3) (3 1 2))
                   :wall-times (10000 50000 10000 20000 30000 40000 50000)
                   :cpu-times (70000 74000 10000 20000 30000 40000 50000)))
                nil)))
    (setf (slime-sprof-state-name state) "timed")
    state))

(define-slime-ert-test sprof-time-range ()
  "The views show only the samples taken in the time range selected."
  (let* ((state (slime-sprof-tests--timed-state))
         (profile (slime-sprof-state-profile state))
         (slime-sprof--state state))
    (cl-flet ((stacks ()
                (slime-sprof-tests--stacks (slime-sprof--samples state)))
              (forget ()
                (setf (slime-sprof-state-samples state) :none
                      (slime-sprof-state-chart state) :none)))
      (should (equal (slime-sprof--full-range profile) '(10000 . 50001)))
      (should (equal (stacks) '(((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 2))))
      ;; A sample stands for the time that led to it.
      (slime-sprof--set-ranges '((20000 . 50000)))
      (should (equal (stacks) '(((0 1 2) . 1) ((0 1 3) . 2) ((0 2) . 1))))
      (should (equal (slime-sprof--chart-samples state)
                     '(([0 1 2] 20000 30000 30000)
                       ([0 1 3] 30000 40000 40000)
                       ([0 1 3] 40000 50000 50000))))
      ;; The selection takes over from the zoomed range...
      (setf (slime-sprof-state-preview state) '(40000 . 45000))
      (forget)
      (should (equal (stacks) '(((0 1 3) . 1) ((0 2) . 1))))
      ;; Between two samples there is still one, and only the thread that
      ;; was running has it.
      (setf (slime-sprof-state-preview state) '(22000 . 23000))
      (forget)
      (should (equal (stacks) '(((0 1 2) . 1))))
      ;; ...and is undone first.
      (should (slime-sprof--pop-range))
      (should (equal (slime-sprof-state-ranges state) '((20000 . 50000))))
      (should (equal (stacks) '(((0 1 2) . 1) ((0 1 3) . 2) ((0 2) . 1))))
      (should (slime-sprof--pop-range))
      (should-not (slime-sprof--pop-range))
      (should (equal (stacks) '(((0 1 2) . 3) ((0 1 3) . 2) ((0 2) . 2))))
      (should (equal (slime-sprof--range-label profile '(20000 . 50000))
                     "10–40 ms"))
      (should (equal (slime-sprof--format-time 1250000 50000) "1.25 s")))))

(define-slime-ert-test sprof-cpu-usage ()
  "CPU time is spread over the time between a thread's samples."
  (let ((usage (slime-sprof--cpu-usage
                (slime-sprof-state-profile (slime-sprof-tests--timed-state))
                '(10000 . 50000) 4)))
    (cl-flet ((percent (thread)
                (mapcar (lambda (share) (round (* 100 share)))
                        (aref usage thread))))
      ;; The idle thread waited, and then used its 4 ms.
      (should (equal (percent 0) '(0 0 0 40)))
      (should (equal (percent 1) '(100 100 100 100))))))

(define-slime-ert-test sprof-timeline-strip ()
  "The strip selects threads and time ranges for the view under it."
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline t)
        (slime-sprof-use-flamegraph nil)
        (file (make-temp-file "slime-sprof" nil ".sprof")))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (slime-sprof--show 'tree state))
                   (strip (get-buffer (slime-sprof--buffer-name state
                                                                'timeline))))
              (should strip)
              (should (get-buffer-window strip))
              (should (eq (current-buffer) main))
              ;; It toggles.
              (let ((height (window-total-height)))
                (slime-sprof-timeline)
                (should-not (buffer-live-p strip))
                ;; The view gets the space back.
                (should (> (window-total-height) height)))
              (slime-sprof-timeline)
              (setq strip (window-buffer))
              (set-buffer strip)
              (should (eq slime-sprof--view 'timeline))
              ;; The thread with the most samples comes first.
              (goto-char (point-min))
              (forward-line 1)
              (should (looking-at-p "busy +▇+$"))
              (forward-line 1)
              (should (looking-at-p "idle +[▁-▇]+$"))
              (goto-char (point-min))
              (slime-sprof--strip-post-command)
              (should (equal (line-number-at-pos) 2))
              (should (equal (slime-sprof--strip-slice-at-point) 0))
              ;; Select a thread, and then all of them again.
              (slime-sprof-timeline-select-thread)
              (should (eql (slime-sprof-state-thread state) 1))
              (slime-sprof-timeline-select-thread)
              (should-not (slime-sprof-state-thread state))
              ;; Select the first half with the keyboard.
              (slime-sprof-timeline-mark)
              (forward-char (1- (/ slime-sprof--strip-columns 2)))
              (slime-sprof--strip-post-command)
              (should (slime-sprof-state-preview state))
              (should (= (length slime-sprof--strip-overlays) 2))
              (slime-sprof--strip-update-views strip)
              (should (= (slime-sprof--samples-total
                          (slime-sprof--samples state))
                         2))
              (slime-sprof-timeline-zoom)
              (should-not (slime-sprof-state-preview state))
              (should (= (length (slime-sprof-state-ranges state)) 1))
              (with-current-buffer main
                (should (= (slime-sprof-node-total slime-sprof--root) 2))
                (should (string-match-p "all threads · only 0[.0]*–[0-9.]+ ms"
                                        (slime-sprof--header-line)))
                ;; The range is exported and loaded.
                (slime-sprof-export file))
              (should (equal
                       (slime-sprof-state-ranges state)
                       (plist-get (plist-get (with-temp-buffer
                                               (insert-file-contents file)
                                               (read (current-buffer)))
                                             :view)
                                  :ranges)))
              ;; With no transforms left, Backspace undoes the range.
              (with-current-buffer main
                (slime-sprof-pop-transform)
                (should-not (slime-sprof-state-ranges state)))
              ;; The strip spans the windows of callers and callees too.
              (slime-sprof--strip-select-view)
              (slime-sprof--show-callers-callees 1)
              (let ((edges (window-edges (get-buffer-window strip))))
                (should (= (nth 0 edges) 0))
                (should (= (nth 2 edges) (frame-width))))
              ;; It goes away with the views.
              (slime-sprof--show 'tree state)
              (switch-to-buffer "*scratch*")
              (slime-sprof--strip-check strip)
              (should-not (buffer-live-p strip))))
        (delete-file file)
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-timeline-spot ()
  "The views go to what was running at the timeline's point."
  (let* ((state (slime-sprof-tests--timed-state))
         (profile (slime-sprof-state-profile state))
         (slime-sprof-show-timeline t)
         (slime-sprof-use-flamegraph nil))
    (should (equal (nth 1 (slime-sprof--sample-at profile 1 '(28000 . 29000)))
                   30000))
    (should-not (slime-sprof--sample-at profile 1 '(90000 . 91000)))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (let* ((main (slime-sprof--show 'tree state))
                   (strip (get-buffer (slime-sprof--buffer-name state
                                                                'timeline))))
              (cl-flet ((spot (line slice)
                          (with-current-buffer strip
                            (goto-char (point-min))
                            (forward-line line)
                            (move-to-column (+ slime-sprof--strip-label-width
                                               slice))
                            (slime-sprof--strip-follow strip)
                            slime-sprof--strip-spot-label))
                        (key ()
                          (with-current-buffer main
                            (slime-sprof--tree-key-at-point))))
                (should (equal (spot 1 0) "FOO::B"))
                (should (equal (key) '(2 1 0)))
                (let ((end (1- (buffer-local-value 'slime-sprof--strip-columns
                                                   strip))))
                  (should (equal (spot 1 end) "BAR::C"))
                  (should (equal (key) '(3 1 0)))
                  (should (equal (spot 2 end) "FOO::B"))
                  (should (equal (key) '(2 0)))
                  ;; Nothing was filtered.
                  (should (= (slime-sprof--samples-total
                              (slime-sprof--samples state))
                             7))
                  ;; If one thread is shown, moving does not change it,
                  ;; but clicking does.
                  (with-current-buffer main (slime-sprof--set-thread 1))
                  (should (equal (spot 2 end) "FOO::B (idle is not shown)"))
                  (should (eql (slime-sprof-state-thread state) 1))
                  (with-current-buffer strip
                    (should (string-match-p "busy.*\\[all threads\\]"
                                            (slime-sprof--strip-header-line)))
                    (slime-sprof--strip-switch-thread))
                  (should (eql (slime-sprof-state-thread state) 0))
                  (with-current-buffer main (slime-sprof--set-thread nil))
                  ;; The function table goes to the function.
                  (with-current-buffer main (slime-sprof--show 'table state))
                  (spot 1 end)
                  (with-current-buffer main
                    (should (eql (slime-sprof--function-at-point) 3)))
                  ;; The stack may be filtered out.
                  (with-current-buffer main (slime-sprof-filter "FOO::B"))
                  (should (equal (spot 1 end)
                                 "not among the samples shown"))))))
        (slime-sprof-tests--kill-buffers)))))

(defun slime-sprof-tests--chart (node)
  "Return NODE of a stack chart as (FUNCTION START END CHILDREN...)."
  (append (list (slime-sprof-node-func node)
                (slime-sprof-node-start node)
                (slime-sprof-node-end node))
          (mapcar #'slime-sprof-tests--chart
                  (slime-sprof-node-children node))))

(defun slime-sprof-tests--chart-state (mode wall-times cpu-times)
  "Return the state of a profile of one thread, sampled at WALL-TIMES.
Its stacks are m a b, m, m a, m a b, m b, m, m a."
  (slime-sprof--make-state
   (slime-sprof--parse-profile
    (list :mode mode :interval 1e-5 :threads '("t")
          :functions '(("M" nil :lisp) ("A" nil :lisp) ("B" nil :lisp))
          ;; m, m a, m a b, m b
          :stacks '((0 nil) (1 0) (2 1) (2 0))
          :samples '((0 0 2) (1 0 2) (2 0 2) (3 0 1))
          :timeline '((2 0 1) (0 0 1) (1 0 1) (2 0 1) (3 0 1) (0 0 1)
                      (1 0 1))
          :wall-times wall-times
          :cpu-times cpu-times))
   nil))

(define-slime-ert-test sprof-stack-chart ()
  "Calls are placed by time, with gaps where there are no samples."
  (cl-flet ((chart (state)
              (slime-sprof-tests--chart
               (car (slime-sprof--stack-chart-tree
                     (slime-sprof--chart-samples state)
                     (slime-sprof--chart-range state))))))
    ;; No time is lost, and m's own time is where it was: the first
    ;; sample's time is before the range.
    (should (equal (chart (slime-sprof-tests--chart-state
                           :cpu '(10 20 30 40 50 60 70)
                           '(10 20 30 40 50 60 70)))
                   '(nil 10 71
                         (0 10 70
                            (nil 10 20)
                            (1 20 40 (nil 20 30) (2 30 40))
                            (2 40 50)
                            (nil 50 60)
                            (1 60 70))
                         (nil 70 71))))
    ;; After a wait of 90, with 12 of CPU time, calls are split.
    (let ((waited '(10 20 30 120 130 140 150)))
      (should (equal (chart (slime-sprof-tests--chart-state
                             :cpu waited '(10 20 30 42 52 62 72)))
                     '(nil 10 151
                           (0 10 30 (nil 10 20) (1 20 30))
                           (nil 30 108)
                           (0 108 150
                              (1 108 120 (2 108 120))
                              (2 120 130)
                              (nil 130 140)
                              (1 140 150))
                           (nil 150 151))))
      ;; It was running, but could not be sampled: no gap.
      (should (equal (nth 3 (chart (slime-sprof-tests--chart-state
                                    :cpu waited '(10 20 30 120 130 140 150))))
                     '(0 10 150
                         (nil 10 20)
                         (1 20 120 (nil 20 30) (2 30 120))
                         (2 120 130)
                         (nil 130 140)
                         (1 140 150)))))
    ;; When sampling by wall-clock time, waits have samples.
    (should (equal (length (chart (slime-sprof-tests--chart-state
                                   :time '(10 20 30 120 130 140 150)
                                   '(10 20 30 42 52 62 72))))
                   5))
    ;; A range cuts calls, and samples filtered out leave gaps.
    (let ((state (slime-sprof-tests--chart-state
                  :time '(10 20 30 40 50 60 70) '(0 0 0 0 0 0 0))))
      (setf (slime-sprof-state-ranges state) '((25 . 55))
            (slime-sprof-state-filter state) "B")
      (should (equal (chart state)
                     '(nil 25 55
                           (nil 25 30)
                           (0 30 50 (1 30 40 (2 30 40)) (2 40 50))
                           (nil 50 55))))
      (setf (slime-sprof-state-filter state) "no such function"
            (slime-sprof-state-chart state) :none)
      (should (equal (chart state) '(nil 25 55 (nil 25 55)))))))

(define-slime-ert-test sprof-sample-at ()
  "A time belongs to the sample that the stack chart draws there."
  (let* ((state (slime-sprof-tests--chart-state
                 :cpu '(10 20 30 120 130 140 150) '(10 20 30 42 52 62 72)))
         (profile (slime-sprof-state-profile state)))
    (cl-flet ((at (start end)
                (nth 1 (slime-sprof--sample-at profile 0 (cons start end)))))
      ;; Not the nearest, which is the one at 20.
      (should (eql (at 21 23) 30))
      (should (eql (at 27 29) 30))
      ;; It was idle from 30 to 108.
      (should-not (at 31 33))
      (should-not (at 60 70))
      (should (eql (at 110 112) 120))
      ;; The middle was idle, but not all of it.
      (should (eql (at 26 40) 30))
      ;; Every time that the chart shows belongs to the sample drawn.
      (dolist (sample (slime-sprof--chart-samples state))
        (pcase-let ((`(,_ ,start ,end ,time) sample))
          (cl-loop for x from start below end
                   do (should (eql (at x (1+ x)) time))))))))

(define-slime-ert-test sprof-thread-menu-mark ()
  "The thread menu marks the thread that the view shows."
  (skip-unless (slime-sprof--flamegraph-available-p))
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline nil))
    (cl-flet ((marked ()
                (cl-loop for (_label . thread) in (slime-sprof--thread-choices)
                         for item in (cdr (slime-sprof--thread-menu))
                         when (plist-get (cddr (append item nil)) :selected)
                         collect thread)))
      (save-window-excursion
        (unwind-protect
            (let ((busiest (slime-sprof--timeline-thread state)))
              (with-current-buffer (slime-sprof--show 'stack-chart state)
                (should (equal (marked) (list busiest))))
              (with-current-buffer (slime-sprof--show 'flamegraph state)
                (should (equal (marked) '(nil))))
              (let ((other (if (eql busiest 0) 1 0)))
                (setf (slime-sprof-state-thread state) other)
                (with-current-buffer (slime-sprof--show 'stack-chart state)
                  (should (equal (marked) (list other))))))
          (slime-sprof-tests--kill-buffers))))))

(define-slime-ert-test sprof-timeline-clear ()
  "The timeline's spot follows point, but not scrolling, and is cleared."
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline t)
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (slime-sprof--show 'tree state)
            (with-current-buffer (slime-sprof--buffer-name state 'timeline)
              (cl-flet ((move (command line)
                          (goto-char (point-min))
                          (forward-line line)
                          (move-to-column slime-sprof--strip-label-width)
                          (let ((this-command command))
                            (slime-sprof--strip-post-command))
                          (when slime-sprof--strip-follow-timer
                            (slime-sprof--strip-follow (current-buffer))))
                        (header () (slime-sprof--strip-header-line)))
                (move nil 1)
                (should-not slime-sprof--strip-spot)
                (should-not (string-match-p "clear" (header)))
                (move 'next-line 2)
                (should (eql (car slime-sprof--strip-spot) 0))
                (should (overlay-buffer slime-sprof--strip-spot-overlay))
                (should (string-match-p "\\[clear\\] [0-9]+%% CPU, " (header)))
                (move 'mwheel-scroll 1)
                (should (eql (car slime-sprof--strip-spot) 0))
                (condition-case nil (slime-sprof-timeline-cancel) (quit nil))
                (should-not slime-sprof--strip-spot)
                (should-not slime-sprof--strip-spot-overlay)
                ;; Selecting a range clears it too.
                (move 'next-line 2)
                (slime-sprof--set-preview
                 (slime-sprof--strip-slices-range 0 3))
                (should-not slime-sprof--strip-spot)
                (should (string-match-p "selected .*%% CPU" (header)))
                ;; `l' goes back to the previous range.
                (slime-sprof-timeline-zoom)
                (should (slime-sprof-state-ranges state))
                (call-interactively
                 (lookup-key slime-sprof-timeline-mode-map "l"))
                (should-not (slime-sprof-state-ranges state)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-thread-lifetime ()
  "The timeline tells idle threads from those that did not exist."
  (cl-flet ((row (mode)
              ;; Both threads are idle, and the second one exits early.
              (let ((state (slime-sprof--make-state
                            (slime-sprof--parse-profile
                             (list :mode mode :interval 0.01
                                   :threads '("all" "early")
                                   :functions '(("F" "FOO" :lisp))
                                   :stacks '((0 nil))
                                   :samples '((0 0 100) (0 1 30))
                                   :timeline '((0 0 100) (0 1 30))
                                   :wall-times
                                   (append
                                    (number-sequence 10000 1000000 10000)
                                    (number-sequence 10000 300000 10000))
                                   :cpu-times (make-list 130 0)))
                            nil)))
                (with-temp-buffer
                  (slime-sprof-timeline-mode)
                  (setq slime-sprof--state state
                        slime-sprof--view 'timeline)
                  (slime-sprof--strip-refresh)
                  (mapcar
                   (lambda (thread)
                     (let ((start (+ (text-property-any
                                      (point-min) (point-max)
                                      'slime-sprof-thread thread)
                                     slime-sprof--strip-label-width)))
                       (cl-loop for i below slime-sprof--strip-columns
                                count (eq (get-text-property (+ start i) 'face)
                                          'slime-sprof-timeline-absent))))
                   '(0 1))))))
    (cl-destructuring-bind (all early) (row :time)
      (should (= all 0))
      ;; The last 70% of about 70 columns.
      (should (< 45 early 55)))
    ;; CPU time says nothing of idle threads.
    (should (equal (row :cpu) '(0 0)))))

(define-slime-ert-test sprof-timeline-other-view ()
  "`o' goes to the timeline, showing it, and back."
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline nil)
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (slime-sprof--show 'table state)
            (dotimes (_ 2)
              (call-interactively (key-binding "o"))
              (should (eq (buffer-local-value 'slime-sprof--view
                                              (window-buffer))
                          'timeline))
              (set-buffer (window-buffer))
              (call-interactively (key-binding "o"))
              (set-buffer (window-buffer))
              (should (eq slime-sprof--view 'table))))
        (slime-sprof-tests--kill-buffers)))))

(defun slime-sprof-tests--windows ()
  "Return the names of the buffers shown in the frame, sorted."
  (sort (mapcar (lambda (window)
                  (replace-regexp-in-string
                   "\\*slime-sprof: timed\\(?: · \\)?\\(.*\\)\\*" "<\\1>"
                   (buffer-name (window-buffer window))))
                (window-list nil 'no-minibuffer))
        #'string<))

(define-slime-ert-test sprof-full-frame ()
  "A profile fills the frame, and gives the windows back."
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline nil)
        (slime-sprof-full-frame nil)
        (slime-sprof-use-flamegraph nil)
        (one (get-buffer-create "a-source"))
        (two (get-buffer-create "a-repl"))
        (split-width-threshold nil)
        (split-height-threshold nil))
    (cl-flet ((windows () (slime-sprof-tests--windows))
              (setup ()
                (delete-other-windows)
                (switch-to-buffer one)
                (set-window-buffer (split-window nil nil 'right) two)))
      (save-window-excursion
        (unwind-protect
            (progn
              ;; Toggle it in a view.
              (setup)
              (slime-sprof--show 'tree state)
              (let ((before (windows)))
                (should (= (length before) 2))
                (should (member "<>" before))
                (slime-sprof-toggle-full-frame)
                (should (equal (windows) '("<>")))
                (slime-sprof-toggle-full-frame)
                (should (equal (windows) before))
                (should (equal (buffer-name) "*slime-sprof: timed*"))
                ;; Side windows opened meanwhile stay, and so does point.
                (slime-sprof-toggle-full-frame)
                (slime-sprof-timeline)
                (slime-sprof--strip-select-view)
                (should (equal (windows) '("<>" "<timeline>")))
                (goto-char (point-max))
                (let ((point (point)))
                  (slime-sprof-toggle-full-frame)
                  (should (= (window-point) point)))
                (should (member "<>" (windows)))
                (should (cl-subsetp before (windows) :test #'equal))
                ;; Those closed meanwhile do not come back.
                (slime-sprof-toggle-full-frame)
                (when (get-buffer "*slime-sprof: timed · timeline*")
                  (slime-sprof-timeline))
                (should (equal (windows) '("<>")))
                (slime-sprof-toggle-full-frame)
                (should (equal (windows) before))
                ;; Quitting brings back the windows, without the view.
                (slime-sprof-toggle-full-frame)
                (slime-sprof-quit)
                (should (equal (windows) '("a-repl" "a-source"))))
              ;; Open it that way.
              (setup)
              (let ((slime-sprof-full-frame t))
                (slime-sprof--show 'tree state)
                (should (equal (windows) '("<>")))
                (slime-sprof--show 'table state)
                (slime-sprof-quit)
                (should (equal (windows) '("a-repl" "a-source")))
                (should (eq (window-buffer) one))
                ;; The toggle keeps the profile on screen.
                (slime-sprof--show 'tree state)
                (slime-sprof-toggle-full-frame)
                (should (member "<>" (windows)))
                (should (= (length (windows)) 2))
                ;; Leave windows alone if others were opened.
                (setup)
                (slime-sprof--show 'tree state)
                (set-window-buffer (split-window) two)
                (should-not (slime-sprof--full-frame-p state))
                (slime-sprof-quit)
                (should (member "a-repl" (windows)))
                (should-not (member "<>" (windows))))
              ;; That layout is not for the next time.
              (slime-sprof--show 'tree state)
              (delete-other-windows)
              (should-not (slime-sprof--full-frame-p state)))
          (slime-sprof-tests--kill-buffers)
          (kill-buffer one)
          (kill-buffer two))))))

(define-slime-ert-test sprof-timeline-chart-thread ()
  "The timeline marks the single thread that the stack chart shows."
  (skip-unless (slime-sprof--flamegraph-available-p))
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline t)
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (slime-sprof--show 'tree state)
            (let ((strip (get-buffer (slime-sprof--buffer-name state
                                                               'timeline))))
              (cl-flet ((marked ()
                          (with-current-buffer strip
                            (save-excursion
                              (goto-char (point-min))
                              (cl-loop while (and (= (forward-line 1) 0)
                                                  (not (eobp)))
                                       when (eq (get-text-property (point)
                                                                   'face)
                                                'bold)
                                       collect (get-text-property
                                                (point)
                                                'slime-sprof-thread)))))
                        (select (line)
                          (with-current-buffer strip
                            (goto-char (point-min))
                            (forward-line line)
                            (slime-sprof-timeline-select-thread))))
                (should-not (marked))
                ;; The busiest thread, without selecting it elsewhere.
                (slime-sprof--show 'stack-chart state)
                (should (equal (marked) '(1)))
                (select 1)
                (should (equal (marked) '(1)))
                (should-not (slime-sprof-state-thread state))
                (slime-sprof--show 'tree state)
                (should-not (marked))
                ;; Another one; the chart cannot go back to all of them.
                (slime-sprof--show 'stack-chart state)
                (select 2)
                (should (equal (marked) '(0)))
                (select 2)
                (should (equal (marked) '(0)))
                (slime-sprof--show 'tree state)
                (should (equal (marked) '(0)))
                (select 2)
                (should-not (marked)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-chart-view ()
  "The chart has the timeline's width, and finds the calls of a sample."
  (skip-unless (slime-sprof--flamegraph-available-p))
  (let ((state (slime-sprof-tests--chart-state
                :cpu '(10000 20000 30000 120000 130000 140000 150000)
                '(10000 20000 30000 40000 50000 60000 70000)))
        (slime-sprof-show-timeline t))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (slime-sprof--show 'stack-chart state)
              (let* ((strip (get-buffer (slime-sprof--buffer-name
                                         state 'timeline)))
                     (margin (buffer-local-value 'slime-sprof--strip-label-width
                                                 strip))
                     (calls (profiler-calltree-children
                             slime-flamegraph--top)))
                (should (string-match-p "· 140 ms · " header-line-format))
                (should (string-match-p "gaps: no samples" header-line-format))
                (should (equal slime-sprof--chart-layout
                               (cons margin
                                     (buffer-local-value
                                      'slime-sprof--strip-columns strip))))
                (should (eql (car (window-margins)) margin))
                (should (equal (mapcar #'profiler-calltree-entry calls)
                               '("M" nil "M" nil)))
                (cl-flet ((names (time)
                            (mapcar #'profiler-calltree-entry
                                    (slime-sprof--chart-nodes time))))
                  (should (equal (names 20000) '("M")))
                  (should (equal (names 120000) '("M" "A" "B")))
                  (should (eq (car (slime-sprof--chart-nodes 120000))
                              (nth 2 calls)))
                  (should (equal (names 150000) '("M" "A"))))
                ;; Gaps are not frames.
                (goto-char (point-min))
                (should (equal (slime-sprof--function-at-point) 0))
                ;; Without the timeline, it takes the whole window.
                (slime-sprof--strip-delete state)
                (should-not slime-sprof--chart-layout)
                (should-not (car (window-margins)))
                (setq slime-sprof-show-timeline t)
                (slime-sprof--show 'stack-chart state)
                (should (car (window-margins)))
                (slime-sprof--show 'flamegraph state)
                (should-not (car (window-margins)))
                (should (string-match-p "· 7 samples · " header-line-format)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-graph-resize ()
  "Graphs follow the width of their window, keeping zoom and point."
  (skip-unless (slime-sprof--flamegraph-available-p))
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (dolist (view '(flamegraph stack-chart))
              (with-current-buffer (slime-sprof--show view state)
                (let ((window (get-buffer-window)))
                  (select-window window)
                  (delete-other-windows)
                  (slime-sprof--graph-resized window)
                  (let* ((main (car (profiler-calltree-children
                                     slime-flamegraph--top)))
                         (node (car (profiler-calltree-children main)))
                         (text (buffer-string)))
                    (slime-flamegraph--goto-root main)
                    (slime-sprof--graph-show-node (list main node))
                    (goto-char (cl-find node slime-flamegraph--frame-positions
                                        :key (lambda (pos)
                                               (goto-char pos)
                                               (slime-flamegraph-node-at-point))))
                    (split-window-right)
                    (slime-sprof--graph-resized window)
                    (should (eql slime-sprof--graph-width
                                 (window-body-width window t)))
                    (should (eq slime-flamegraph--root main))
                    (should (eq (slime-flamegraph-node-at-point) node))
                    (should (= (window-point window) (point)))
                    (should (cl-some #'overlay-buffer
                                     slime-sprof--spot-overlays))
                    ;; Nothing happens if the width is the same.
                    (let ((tick (buffer-chars-modified-tick)))
                      (slime-sprof--graph-resized window)
                      (should (= tick (buffer-chars-modified-tick))))
                    (slime-flamegraph--goto-root nil)
                    (delete-other-windows)
                    (slime-sprof--graph-resized window)
                    (should (equal (buffer-string) text)))))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-function-list ()
  "The function list shows callers and callees only when asked to."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--profile) nil))
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (slime-sprof--show 'tree state)
              (select-window (get-buffer-window))
              (delete-other-windows)
              (slime-sprof--tree-goto-key '(3 1 0))
              (dotimes (_ 2)
                (slime-sprof-function-list)
                (should (eq slime-sprof--view 'table))
                (should (one-window-p))
                (should (= (length (slime-sprof--buffers state)) 1))
                (should-not (slime-sprof-state-selected state))
                ;; It goes to the function that was at point.
                (should (eql (slime-sprof--function-at-point) 3))
                (slime-sprof-table-select)
                (should (eql (slime-sprof-state-selected state) 3))
                (should (= (length (window-list)) 3)))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-quit ()
  "Quitting a view also removes the windows that came with it."
  (let ((state (slime-sprof-tests--timed-state))
        (slime-sprof-show-timeline nil)
        (slime-sprof-use-flamegraph nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (let ((main (slime-sprof--show 'tree state)))
              (select-window (get-buffer-window main))
              (delete-other-windows)
              (slime-sprof--show-callers-callees 1)
              (should (= (length (slime-sprof--buffers state)) 3))
              ;; From the callers, back to the function list.
              (select-window (get-buffer-window
                              (slime-sprof--buffer-name state 'callers)))
              (slime-sprof-quit)
              (should (eq (window-buffer) main))
              (should (eq slime-sprof--view 'table))
              (should (equal (slime-sprof--buffers state) (list main)))
              ;; And from there, everything.
              (slime-sprof-table-select)
              (slime-sprof-describe-function 1)
              (select-window (get-buffer-window main))
              (slime-sprof-quit)
              (should (equal (slime-sprof--buffers state) (list main)))
              (should-not (get-buffer "*Help*"))
              (should-not (get-buffer-window main))
              (should (one-window-p))
              ;; The timeline too.
              (setq slime-sprof-show-timeline t)
              (slime-sprof--show 'tree state)
              (select-window (get-buffer-window main))
              (should (= (length (slime-sprof--buffers state)) 2))
              (slime-sprof-quit)
              (should (equal (slime-sprof--buffers state) (list main)))
              (should-not (get-buffer-window main))))
        (slime-sprof-tests--kill-buffers)))))

;;; Markers.  Thread 0 runs main for 100 ms, with a sample every 10 ms,
;;; but for a GC from 32 to 68 ms, which it runs, and which stops thread 1.

(defun slime-sprof-tests--marked-profile (&rest properties)
  "Return a profile with markers, with PROPERTIES overriding its data."
  (slime-sprof--parse-profile
   (append
    properties
    '(:mode :time
      :interval 0.01
      :threads ("main thread" "worker")
      :functions (("MAIN" "CL-USER" :lisp) ("WAIT" "CL-USER" :lisp))
      :stacks ((0 nil) (1 nil))
      :samples ((0 0 7) (1 1 7))
      :timeline ((0 0 7) (1 1 7))
      :wall-times (10000 20000 30000 70000 80000 90000 100000
                   10000 20000 30000 70000 80000 90000 100000)
      :cpu-times (10000 20000 30000 70000 80000 90000 100000
                  0 0 0 0 0 0 0)
      :records-markers t
      :markers ((:user 0 "phase" 5000 95000 nil)
                (:trace 0 "FOO" 12000 28000 nil)
                (:trace 0 "FOO" 14000 20000 (:non-local-exit t))
                (:gc 0 "GC" 32000 68000
                     (:thread "main thread" :generation 1
                      :usage-before 5000000 :usage-after 2000000))
                (:trace 1 "BAR" 75000 nil nil))))))

(define-slime-ert-test sprof-gc-pauses ()
  "GC pauses are left out of samples' time, and not counted twice."
  (let ((profile (slime-sprof-tests--marked-profile)))
    (should (equal (slime-sprof--pauses-between profile 0 50000)
                   '((32000 . 50000))))
    (should (null (slime-sprof--pauses-between profile 68000 90000)))
    (should (equal (slime-sprof--running-ranges profile 30000 70000)
                   '((30000 . 32000) (68000 . 70000))))
    ;; The sample at 70 ms is there twice, but counts once.
    (should (equal (mapcar (lambda (sample) (cons (nth 1 sample) (nth 2 sample)))
                           (slime-sprof--thread-samples-between
                            profile 0 '(30000 . 80000)))
                   '((30000 . 32000) (68000 . 70000) (70000 . 80000))))
    (should (equal (slime-sprof--samples-between profile '(30000 . 80000))
                   [[[0] 0 2] [[1] 1 2]]))
    (should (null (slime-sprof--sample-at profile 0 '(40000 . 42000))))
    (should (equal (nth 1 (slime-sprof--sample-at profile 0 '(68000 . 69000)))
                   70000))
    ;; The thread that ran the GC used the CPU for it, and the other didn't.
    (let ((usage (slime-sprof--cpu-usage profile '(32000 . 68000) 1)))
      (should (> (aref (aref usage 0) 0) 0.95))
      (should (= (aref (aref usage 1) 0) 0.0)))
    (should (equal (slime-sprof--paused-shares profile '(0 . 100000) 4)
                   [0.0 0.72 0.72 0.0]))
    (should (string-match-p
             "GC 36.0 ms (40%)"
             (slime-sprof--breadcrumbs
              (slime-sprof--make-state profile nil))))))

(define-slime-ert-test sprof-chart-gc ()
  "The stack chart has a box for a GC, which ends the calls before it."
  (let* ((profile (slime-sprof-tests--marked-profile))
         (root (car (slime-sprof--stack-chart-tree
                     (slime-sprof--transform-samples
                      profile
                      :samples (vconcat
                                (mapcar (lambda (sample)
                                          (vector (car sample) 0 (cdr sample)))
                                        (slime-sprof--thread-samples-between
                                         profile 0 '(0 . 120000)))))
                     '(0 . 120000)
                     (slime-sprof--pauses-between profile 0 120000)))))
    (should (equal (mapcar (lambda (node)
                             (list (slime-sprof-node-func node)
                                   (slime-sprof-node-start node)
                                   (slime-sprof-node-end node)))
                           (slime-sprof-node-children root))
                   '((0 0 32000) (:gc 32000 68000) (0 68000 100000)
                     (nil 100000 120000))))))

(define-slime-ert-test sprof-marker-rows ()
  "Markers inside others go in rows below them."
  (let* ((profile (slime-sprof-tests--marked-profile))
         (state (slime-sprof--make-state profile nil)))
    (should (equal (mapcar (lambda (row) (mapcar #'cl-third row))
                           (slime-sprof--marker-rows
                            profile (slime-sprof--markers state 0)))
                   '(("phase") ("FOO" "GC") ("FOO"))))
    ;; GCs are in every thread.
    (should (equal (mapcar #'cl-third (slime-sprof--markers state 1))
                   '("GC" "BAR")))
    (setf (slime-sprof-state-search state) "ba, ph")
    (should (equal (mapcar #'cl-third (slime-sprof--markers state))
                   '("phase" "BAR")))
    (setf (slime-sprof-state-search state) nil
          (slime-sprof-state-ranges state) '((0 . 13000)))
    (should (equal (mapcar #'cl-third (slime-sprof--markers state))
                   '("phase" "FOO")))
    (let ((line (slime-sprof--marker-line
                 profile (slime-sprof--markers state) '(0 . 100000) 50)))
      (should (= (length line) 50))
      (should (equal (cl-third (get-text-property 20 'slime-sprof-marker line))
                     "phase")))))

(define-slime-ert-test sprof-marker-views ()
  "The marker chart and table show markers, and zoom into them."
  (let ((state (slime-sprof--make-state (slime-sprof-tests--marked-profile)
                                        nil))
        (slime-sprof-show-timeline t)
        (slime-sprof-downcase-names nil))
    (save-window-excursion
      (unwind-protect
          (progn
            (delete-other-windows)
            (with-current-buffer (slime-sprof--show 'marker-chart state)
              (should (derived-mode-p 'slime-sprof-marker-chart-mode))
              (should (equal (cl-loop for line in (split-string
                                                   (buffer-string) "\n" t)
                                      collect (car (split-string line)))
                             ;; The inner call of FOO has its own line.
                             '("╷0" "GC" "phase" "FOO" "FOO" "BAR")))
              (goto-char (point-min))
              (slime-sprof-next-marker)
              (should (eq (car (slime-sprof--marker-at-point)) :gc))
              (slime-sprof-next-marker)
              (should (equal (nth 2 (slime-sprof--marker-at-point)) "phase"))
              (slime-sprof-previous-marker)
              (should (eq (car (slime-sprof--marker-at-point)) :gc))
              (slime-sprof-marker-zoom)
              (should (equal (slime-sprof--range state) '(32000 . 68000)))
              (slime-sprof-marker-zoom-out)
              (should (null (slime-sprof--range state))))
            (with-current-buffer (slime-sprof--show 'marker-table state)
              (should (derived-mode-p 'slime-sprof-marker-table-mode))
              (should (= (count-lines (point-min) (point-max)) 5))
              (goto-char (point-min))
              (should (search-forward "freed 3.0 MB (5.0 MB → 2.0 MB)" nil t))
              (should (search-forward "still going when profiling stopped"
                                      nil t))
              (slime-sprof-marker-cycle-sort)
              (goto-char (point-min))
              (should (equal (nth 2 (slime-sprof--marker-at-point)) "phase"))
              (should (string-match-p "Duration" (slime-sprof--header-line))))
            ;; And back.
            (with-current-buffer (slime-sprof--show 'table state)
              (should (derived-mode-p 'slime-sprof-table-mode))))
        (slime-sprof-tests--kill-buffers)))))

(define-slime-ert-test sprof-no-markers ()
  "Profiles from a Lisp that records no markers say so, and otherwise work."
  (dolist (case '((nil "does not record markers")
                  (t "recorded while profiling")))
    (let* ((profile (slime-sprof-tests--marked-profile
                     :markers nil :records-markers (car case)))
           (state (slime-sprof--make-state profile nil)))
      (should (null (slime-sprof--pauses-between profile 0 100000)))
      (should-not (string-match-p "GC" (slime-sprof--breadcrumbs state)))
      (save-window-excursion
        (unwind-protect
            (dolist (view '(marker-chart marker-table))
              (with-current-buffer (slime-sprof--show view state)
                (should (string-match-p (cadr case) (buffer-string)))
                (should-error (slime-sprof-marker-zoom) :type 'user-error)))
          (slime-sprof-tests--kill-buffers))))))

(define-slime-ert-test sprof-chart-markers ()
  "Traced calls and marked code are above the stack chart's stacks."
  (skip-unless (slime-sprof--flamegraph-available-p))
  (let ((state (slime-sprof--make-state (slime-sprof-tests--marked-profile)
                                        nil))
        (slime-sprof-show-timeline nil)
        (slime-sprof-chart-markers t))
    (cl-flet ((text ()
                (let ((overlay slime-sprof--chart-marker-overlay))
                  (and overlay
                       (substring-no-properties
                        (overlay-get overlay 'before-string))))))
      (save-window-excursion
        (unwind-protect
            (with-current-buffer (slime-sprof--show 'stack-chart state)
              (should (string-match-p "phase" (text)))
              (should (string-match-p "FOO" (text)))
              (should-not (string-match-p "GC" (text)))
              (should-not (string-match-p "BAR" (text)))
              (goto-char (point-min))
              (should (string-match-p "GC" (buffer-string)))
              (slime-sprof-toggle-chart-markers)
              (should-not (text))
              (slime-sprof-toggle-chart-markers)
              (should (text))
              (dolist (view '(flamegraph marker-chart table))
                (slime-sprof--show 'stack-chart state)
                (should (text))
                (slime-sprof--show view state)
                (should-not (text))
                (should-not (cl-some (lambda (overlay)
                                       (overlay-get overlay 'before-string))
                                     (overlays-in (point-min) (point-max))))))
          (set-default 'slime-sprof-chart-markers t)
          (slime-sprof-tests--kill-buffers))))))

(define-slime-ert-test sprof-export-markers ()
  "Exports keep markers."
  (let* ((profile (slime-sprof-tests--marked-profile))
         (again (slime-sprof--parse-profile
                 (read (format "%S" (slime-sprof--profile-data profile))))))
    (should (equal (slime-sprof-profile-markers again)
                   (slime-sprof-profile-markers profile)))
    (should (slime-sprof-profile-records-markers again))
    (should (= (length (slime-sprof--pauses again)) 1))))

(define-slime-ert-test sprof-firefox-markers ()
  "The Firefox Profiler gets markers, and no stacks during GC."
  (skip-unless (fboundp 'let-alist))
  (let* ((state (slime-sprof--make-state (slime-sprof-tests--marked-profile)
                                         nil))
         (object (slime-sprof--firefox-profile state))
         (strings (cdr (assq 'stringArray (cdr (assq 'shared object)))))
         (threads (cdr (assq 'threads object))))
    (cl-flet ((names (thread)
                (let ((markers (cdr (assq 'markers (aref threads thread)))))
                  (mapcar (lambda (i) (aref strings i))
                          (cdr (assq 'name markers))))))
      (should (equal (names 0) '("phase" "FOO" "FOO" "GC")))
      (should (equal (names 1) '("GC" "BAR"))))
    (let* ((markers (cdr (assq 'markers (aref threads 1))))
           (samples (cdr (assq 'samples (aref threads 0)))))
      (should (equal (cdr (assq 'phase markers)) [1 2]))
      (should (equal (cdr (assq 'endTime markers)) [68.0 :null]))
      (should (equal (cdr (assq 'type (aref (cdr (assq 'data markers)) 0)))
                     "GC"))
      (should (equal (cdr (assq 'time samples))
                     [10.0 20.0 30.0 32.0 70.0 80.0 90.0 100.0]))
      (should (eq (aref (cdr (assq 'stack samples)) 3) :null))
      ;; The GC's CPU time is in the sample after it.
      (should (equal (cdr (assq 'threadCPUDelta samples))
                     [:null 10000 10000 2000 38000 10000 10000 10000])))))

(define-slime-ert-test sprof-slime-menu ()
  "SLIME's Profiling menu has the profile's main view, once."
  ;; As when `slime-contribs' has slime-sprof too.
  (slime-enable-contrib 'slime-sprof)
  (slime-enable-contrib 'slime-fancy-sprof)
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
                       slime-sprof-call-tree slime-sprof-load-profile))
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
        (name (format "*slime-sprof: %s*" (slime-connection-name))))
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
        (> (slime-sprof-node-total slime-sprof--root) 0))
      (slime-check "The timeline has at most every sample"
        ;; It only has samples with timing, which some SBCLs lack.
        (let ((profile (slime-sprof--profile)))
          (cl-flet ((total (samples)
                      (cl-loop for sample across (or samples [])
                               sum (aref sample 2))))
            (<= (total (slime-sprof-profile-timeline profile))
                (total (slime-sprof-profile-samples profile))))))
      (slime-check "Every sample of the timeline has a time"
        (let ((profile (slime-sprof--profile)))
          (= (cl-loop for sample across (or (slime-sprof-profile-timeline
                                             profile)
                                            [])
                      sum (aref sample 2))
             (length (slime-sprof-profile-wall-times profile))
             (length (slime-sprof-profile-cpu-times profile)))))
      (slime-check "Every function has a source location or an error"
        (let ((locations (slime-eval
                          '(swank-fancy-sprof:function-source-locations)))
              (profile (slime-sprof--profile)))
          (and (= (length locations)
                  (length (slime-sprof-profile-functions profile)))
               (cl-every (lambda (location)
                           (memq (car location) '(:location :error)))
                         locations))))
      (slime-check "Exports save the source locations"
        (let ((file (make-temp-file "slime-sprof" nil ".sprof")))
          (unwind-protect
              (progn
                (slime-sprof-export file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (let ((data (read (current-buffer))))
                    (assq :location (plist-get data :locations)))))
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
  (let ((name (format "*slime-sprof: %s*" (slime-connection-name))))
    (slime-sprof-tests--kill-buffers)
    (unwind-protect
        (progn
          (slime-sprof-demo)
          (slime-wait-condition "demo profiled"
                                (lambda () (get-buffer name))
                                60)
          (with-current-buffer name
            (let ((profile (slime-sprof--profile)))
              (should (eq (slime-sprof-profile-mode profile) :time))
              (should (cl-subsetp '("server" "consumer")
                                  (append (slime-sprof-profile-threads profile)
                                          nil)
                                  :test #'equal))
              (should (gethash "SPROF-DEMO::DEEP-WALK"
                               (slime-sprof-profile-names profile))))))
      (slime-sprof-tests--kill-buffers))))

(provide 'slime-fancy-sprof-tests)
