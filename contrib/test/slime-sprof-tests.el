;; -*- lexical-binding: t; -*-
(require 'slime-sprof)
(require 'slime-tests)

;;; A small profile, as `swank:swank-sprof-get-profile' would send it.
;;;
;;;   0 main   1 a   2 b   3 c   4 malloc (foreign)
;;;
;;; Stacks, outermost first, with their sample counts:
;;;   main a b      3   (thread 0)
;;;   main a c      2   (thread 0)
;;;   main b        4   (thread 1)
;;;   main a b a b  1   (thread 0)
;;;   main malloc   1   (thread 1)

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
     :samples ((2 0 3) (3 0 2) (4 1 4) (6 0 1) (7 1 1)))))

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
  "Sandwich trees merge every call of a function, counting from its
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
          (should (string-match-p "^ +1   9\\.1% +1 +FOO::B$" (buffer-string)))
          (slime-sprof-merge-function)
          (should (equal (slime-sprof-state-transforms slime-sprof--state)
                         '((merge-function 2))))
          (should-not (string-match-p "FOO::B" (buffer-string)))
          (slime-sprof-pop-transform)
          (should (string-match-p "FOO::B" (buffer-string)))
          (slime-sprof-tree-toggle-inverted)
          (goto-char (point-min))
          (forward-line 1)
          (should (looking-at " +8 +72\\.7% +8  ▾ FOO::B")))
      (kill-buffer buffer))))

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
  (let ((done nil))
    (slime-sprof-call-tree t)
    (slime-wait-condition "profile fetched"
                          (lambda ()
                            (let ((buffer (get-buffer "*slime-sprof call tree*")))
                              (and buffer
                                   (with-current-buffer buffer
                                     (> (buffer-size) 0)))))
                          10)
    (with-current-buffer "*slime-sprof call tree*"
      (slime-check "Call tree has samples"
        (> (slime-sprof-node-total slime-sprof--root) 0))
      (setq done t))
    (kill-buffer "*slime-sprof call tree*")
    (slime-check "Done" done)))

(provide 'slime-sprof-tests)
