;;; slime-fancy-sprof.el --- Views of statistical profiles -*- lexical-binding: t; -*-

(require 'slime)
(require 'slime-sprof)
(require 'cl-lib)
(require 'color)
(require 'hl-line)
(require 'subr-x)
(require 'url-util)

(define-slime-contrib slime-fancy-sprof
  "Call tree, flame graph and other views of slime-sprof's profiles."
  (:authors "Luís Oliveira")
  (:license "MIT")
  (:slime-dependencies slime-sprof)
  (:swank-dependencies swank-fancy-sprof)
  (:on-load
   (slime-sprof--add-to-slime-menu)))

(defun slime-sprof--add-to-slime-menu ()
  "Add the commands of the profile views to SLIME's Profiling menu."
  (let* ((C '(slime-connected-p))
         (menu (assoc "Profiling" slime-easy-menu))
         (sprof-p (lambda (item)
                    (and (vectorp item)
                         (string-prefix-p "slime-sprof-"
                                          (symbol-name (aref item 1))))))
         (others (cl-remove-if sprof-p (cdr menu)))
         (views `([ "Explore Profile" slime-sprof-call-tree ,C ]
                  [ "Load Profile..." slime-sprof-load-profile t ]))
         ;; slime-sprof adds its commands each time that it is enabled,
         ;; which is twice if `slime-contribs' has both contribs.  It
         ;; does so destructively, so copy VIEWS, a constant.
         (items (cl-remove-duplicates
                 (append (cl-remove-if-not sprof-p (cdr menu)) views nil)
                 :test #'equal :from-end t))
         (keymap (slime-sprof--slime-mode-menu)))
    (while (equal (car (last others)) "--")
      (setq others (butlast others)))
    (setcdr menu (append others '("--") items))
    ;; The REPL's menu is made from this list later, but `slime-mode''s
    ;; was made when slime.el was loaded.
    (unless (easy-menu-item-present-p keymap '("Profiling")
                                      "Explore Profile")
      (easy-menu-add-item keymap '("Profiling") "--"))
    (dolist (item items)
      (easy-menu-add-item keymap '("Profiling") item))))

(defun slime-sprof--slime-mode-menu ()
  "Return the keymap of SLIME's menu in `slime-mode'."
  ;; Emacs 28 and later name its key in lower case.
  (let ((menu (or (lookup-key slime-mode-map [menu-bar slime])
                  (lookup-key slime-mode-map [menu-bar SLIME]))))
    (if (keymapp menu) menu (indirect-function menu))))

;;;; Call tree, flame graph, function list and stack chart views
;;;
;;; These views are modeled on the Firefox Profiler (call tree, flame
;;; graph, call tree transforms and the stack filter) and on
;;; speedscope's sandwich view (function list).  Rather than
;;; slime-sprof's call graph, they work from every sampled stack, which
;;; Lisp sends once (see `swank-fancy-sprof:get-profile').  Trees,
;;; transforms and filters are then computed here, without further round
;;; trips.
;;;
;;; The data flow is:
;;;
;;;   samples --(thread, Swank frames, transforms, filter)--> stacks
;;;     --> call tree (top-down or inverted), flame graph, or
;;;         function table plus callers and callees of one function
;;;
;;; Each profile is shown in one buffer, whose view changes in place,
;;; plus the callers and callees of a function, on demand.  Those buffers
;;; share the profile's state (`slime-sprof--state'): a transform pushed
;;; in one is reflected in the others, as in the Firefox Profiler.
;;; Profiles loaded from files have buffers of their own.
;;;
;;; Flame graphs and stack charts are drawn by lib/slime-flamegraph.el,
;;; a copy of emacs-flamegraph's flamegraph.el with its definitions
;;; renamed, which needs Emacs 30.1 or later.  On older Emacsen, the
;;; callers and callees of a function are shown as trees.
;;;
;;; TODO: Use the flamegraph package from NonGNU ELPA instead of the
;;; copy, once it has the extension API this file needs (proposed to
;;; emacs-flamegraph): `flamegraph-show', with its :orientation,
;;; :sort, :color-function, :describe-function and :find-source-function
;;; arguments, and `flamegraph-node-at-point'.  That means renaming
;;; `slime-flamegraph-' back to `flamegraph-' here, and changing
;;; `slime-sprof--flamegraph-available-p' to require `flamegraph'.

(defgroup slime-sprof nil
  "Views of statistical profiles in SLIME."
  :prefix "slime-sprof-"
  :group 'slime)

(defcustom slime-sprof-use-flamegraph t
  "Whether to draw flame graphs, which needs Emacs 30.1 or later.
When nil, or in older Emacsen, the function list shows the callers and
callees of a function as trees, and \\[slime-sprof-flame-graph] and
\\[slime-sprof-stack-chart] are unavailable."
  :type 'boolean
  :group 'slime-sprof)

(defcustom slime-sprof-breadcrumb-name-width 30
  "Longest function name in a breadcrumb.
Longer names are shortened by eliding their middle."
  :type 'integer
  :group 'slime-sprof)

(defun slime-sprof--set-and-refresh (symbol value)
  "Set SYMBOL to VALUE and redisplay the profile views.
This is the :set function of the options that change how they look."
  (set-default symbol value)
  (when (fboundp 'slime-sprof--refresh-all)
    (slime-sprof--refresh-all t)))

(defcustom slime-sprof-downcase-names nil
  "Whether to show the names of Lisp functions in lower case.
Symbols between bars and strings in names keep their case, unless the
string is all in upper case, as do the names of foreign functions."
  :type 'boolean
  :set #'slime-sprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'slime-sprof)

(defcustom slime-sprof-flame-graph-orientation 'top-down
  "How the flame graph is drawn.
`top-down' puts the outermost frame on the top row, as the Firefox
Profiler does (an icicle graph); `bottom-up' puts it on the bottom row,
as classic flame graphs do.  In the function list, callers always grow
upward and callees downward from the selected function."
  :type '(choice (const :tag "Top-down (icicle)" top-down)
                 (const :tag "Bottom-up (flames)" bottom-up))
  :set #'slime-sprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'slime-sprof)

(defcustom slime-sprof-highlight-line t
  "Whether to highlight the line at point in call trees and the function
table, to make it easier to read the numbers of a deeply nested node."
  :type 'boolean
  :set #'slime-sprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'slime-sprof)

(defcustom slime-sprof-stripes t
  "Whether to draw every other line of call trees and the function table
with a different background, from face `slime-sprof-stripe-face'."
  :type 'boolean
  :set #'slime-sprof--set-and-refresh
  :initialize #'custom-initialize-default
  :group 'slime-sprof)

(defcustom slime-sprof-search-reveal-limit 500
  "How many matching call tree nodes a search expands the tree to reveal."
  :type 'integer
  :group 'slime-sprof)

(defface slime-sprof-number-face
  '((t :inherit shadow))
  "Face for sample counts and percentages."
  :group 'slime-sprof)

(defface slime-sprof-foreign-face
  '((t :inherit font-lock-constant-face))
  "Face for foreign and assembly functions."
  :group 'slime-sprof)

(defface slime-sprof-package-face
  '((t :inherit font-lock-type-face))
  "Face for collapsed packages."
  :group 'slime-sprof)

(defface slime-sprof-match-face
  '((t :inherit match))
  "Face for functions that match the current search."
  :group 'slime-sprof)

(defface slime-sprof-selected-face
  '((t :inherit highlight))
  "Face for the function whose callers and callees are shown."
  :group 'slime-sprof)

(defface slime-sprof-stripe-face
  '((t))
  "Face for every other line, when `slime-sprof-stripes' is on.
If it has no background, which is the default, the background is the
default face's, a little closer to its foreground, which suits light and
dark themes alike."
  :group 'slime-sprof)

(defface slime-sprof-column-title-face
  '((t :inherit bold))
  "Face for column titles."
  :group 'slime-sprof)

(declare-function slime-flamegraph-show "slime-flamegraph")
(declare-function slime-flamegraph-node-at-point "slime-flamegraph")
(eval-when-compile (require 'profiler))
(declare-function profiler-make-calltree "profiler")
(defvar slime-flamegraph-mode-map)
(defvar slime-flamegraph-orientation)

;;;;; Profile data

(cl-defstruct (slime-sprof-profile
               (:constructor slime-sprof--make-profile)
               (:copier nil))
  "Every sample of one profiling run, as sent by Lisp.
FUNCTIONS is a vector of (NAME PACKAGE KIND), indexed by function id.
SAMPLES is a vector of [STACK THREAD COUNT], where STACK is a vector of
function ids, outermost frame first, and THREAD indexes THREADS, a
vector of thread names.  TIMELINE holds the same samples in the order
they were taken, with runs of identical samples merged, or nil if Lisp
did not send it.  WALL-TIMES and CPU-TIMES are vectors with the times of
the timeline's samples, one by one, in microseconds, and START-TIME is
when profiling started, in milliseconds since the epoch; they are nil if
unknown.  NAMES maps names to function ids, and PACKAGES
package names to the ids of the pseudo-functions that stand for
collapsed packages.  LOCATIONS, if known, is a vector of the functions'
source locations, indexed by function id, as saved by
`slime-sprof-export'."
  mode interval threads functions samples timeline names packages locations
  wall-times cpu-times start-time implementation)

(defun slime-sprof--parse-profile (data)
  "Make a `slime-sprof-profile' from DATA, the plist that
`swank-fancy-sprof:get-profile' returns."
  (let* ((functions (vconcat (plist-get data :functions)))
         (stacks (vconcat (plist-get data :stacks)))
         (cache (make-vector (length stacks) nil))
         (names (make-hash-table :test 'equal))
         (packages (make-hash-table :test 'equal)))
    (dotimes (i (length functions))
      (puthash (car (aref functions i)) i names)
      (when (eq (nth 2 (aref functions i)) :package)
        (puthash (nth 1 (aref functions i)) i packages)))
    (cl-labels ((stack (id)
                (or (aref cache id)
                    (let ((frames '()) (j id))
                      (while j
                        (let ((entry (aref stacks j)))
                          (push (car entry) frames)
                          (setq j (cadr entry))))
                      (aset cache id (vconcat frames)))))
               (samples (list)
                 (vconcat
                  (mapcar (lambda (sample)
                            (vector (stack (nth 0 sample))
                                    (nth 1 sample)
                                    (nth 2 sample)))
                          list))))
      (slime-sprof--make-profile
       :mode (plist-get data :mode)
       :interval (plist-get data :interval)
       :threads (vconcat (plist-get data :threads))
       :functions functions
       :samples (samples (plist-get data :samples))
       :timeline (and (plist-get data :timeline)
                      (samples (plist-get data :timeline)))
       :names names
       :packages packages
       :locations (and (plist-get data :locations)
                       (vconcat (plist-get data :locations)))
       :wall-times (and (plist-get data :wall-times)
                        (vconcat (plist-get data :wall-times)))
       :cpu-times (and (plist-get data :cpu-times)
                       (vconcat (plist-get data :cpu-times)))
       :start-time (plist-get data :start-time)
       :implementation (plist-get data :implementation)))))

(defun slime-sprof--function-name (profile id)
  (car (aref (slime-sprof-profile-functions profile) id)))

(defun slime-sprof--downcase-name (name)
  "Return NAME, a Lisp function name, in lower case.
Symbols between bars keep their case, and so do strings, such as file
names, unless they are all in upper case, as those that SBCL makes from
symbols are."
  (let ((parts '()) (start 0))
    (while (string-match "\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\||[^|]*|"
                         name start)
      (push (downcase (substring name start (match-beginning 0))) parts)
      (let ((quoted (match-string 0 name)))
        (setq start (match-end 0))
        (push (if (and (eq (aref quoted 0) ?\")
                       (equal quoted (upcase quoted)))
                  (downcase quoted)
                quoted)
              parts)))
    (push (downcase (substring name start)) parts)
    (apply #'concat (nreverse parts))))

(defun slime-sprof--display-name (profile id)
  "Return the name of function ID of PROFILE, as the views show it.
See `slime-sprof-downcase-names'."
  (let ((name (slime-sprof--function-name profile id)))
    (if (and slime-sprof-downcase-names
             (not (eq (slime-sprof--function-kind profile id) :foreign)))
        (slime-sprof--downcase-name name)
      name)))

(defun slime-sprof--function-package (profile id)
  (nth 1 (aref (slime-sprof-profile-functions profile) id)))

(defun slime-sprof--function-kind (profile id)
  (nth 2 (aref (slime-sprof-profile-functions profile) id)))

(defun slime-sprof--package-function (profile package)
  "Return the id of the pseudo-function standing for PACKAGE.
It is made the first time it is needed."
  (or (gethash package (slime-sprof-profile-packages profile))
      (let* ((functions (slime-sprof-profile-functions profile))
             (id (length functions))
             (name (format "%s (package)" package)))
        (setf (slime-sprof-profile-functions profile)
              (vconcat functions (vector (list name package :package))))
        (puthash name id (slime-sprof-profile-names profile))
        (puthash package id (slime-sprof-profile-packages profile)))))

(defun slime-sprof--function-flags (profile predicate)
  "Return a bool vector telling which functions of PROFILE satisfy PREDICATE.
PREDICATE is called with each function's (NAME PACKAGE KIND)."
  (let* ((functions (slime-sprof-profile-functions profile))
         (flags (make-bool-vector (length functions) nil)))
    (dotimes (i (length functions))
      (when (funcall predicate (aref functions i))
        (aset flags i t)))
    flags))

(defun slime-sprof--flag (flags id)
  (and (< id (length flags)) (aref flags id)))

(defun slime-sprof--name-matcher (profile string)
  "Return the flags of the functions whose names match STRING.
STRING holds comma-separated terms; a name matches if it contains any of
them, ignoring case."
  (let ((terms (mapcar #'regexp-quote (split-string string "," t "[ \t]+")))
        (case-fold-search t))
    (slime-sprof--function-flags
     profile
     (lambda (function)
       (cl-some (lambda (term) (string-match-p term (car function))) terms)))))

(defun slime-sprof--swank-flags (profile)
  "Return the flags of the functions that belong to a Swank package."
  (let ((case-fold-search t))
    (slime-sprof--function-flags
     profile
     (lambda (function)
       (let ((package (nth 1 function)))
         (and package (string-match-p "swank" package)))))))

;;;;; Shared view state

(cl-defstruct (slime-sprof-state
               (:constructor slime-sprof--make-state (profile connection))
               (:copier nil))
  "What the profile views show.
THREAD is the index of the thread shown, or nil for all of them.
TRANSFORMS is the list of applied call tree transforms, most recent
first.  FILTER and SEARCH are strings or nil.  SELECTED is the function
whose callers and callees are shown.  SAMPLES and TIMELINE cache the
transformed samples and timeline.  NAME names the profile's buffers:
see `slime-sprof--buffer-name'.  TREE is the call tree's expanded nodes
and point, kept while other views are shown: see
`slime-sprof--set-view'."
  profile connection (name "profile") (tree nil)
  (thread nil) (transforms nil) (filter nil) (search nil)
  (hide-swank nil) (inverted nil) (selected nil)
  (samples :none) (timeline :none))

(defvar-local slime-sprof--state nil
  "The `slime-sprof-state' of the profile shown in the current buffer.
Its default value is used where no buffer has one, as in tests.")
;; Keep it when a buffer changes views, and so major modes.
(put 'slime-sprof--state 'permanent-local t)

(defvar-local slime-sprof--view nil
  "The kind of profile view in the current buffer, or nil.
One of `tree', `table', `callers', `callees', `flamegraph' or
`stack-chart'.")

(defun slime-sprof--state ()
  (or slime-sprof--state
      (error "No profile loaded")))

(defun slime-sprof--profile ()
  (slime-sprof-state-profile (slime-sprof--state)))

;;;;; Transforms
;;;
;;; As in the Firefox Profiler, a transform rewrites every sampled
;;; stack (a vector of function ids, outermost first), or drops the
;;; sample by returning nil.  PATH is a vector of function ids from the
;;; root of the (possibly inverted) call tree to a node.

(defun slime-sprof--prefix-p (path stack)
  "Whether STACK starts with PATH."
  (let ((n (length path)) (i 0))
    (and (<= n (length stack))
         (progn
           (while (and (< i n) (eql (aref path i) (aref stack i)))
             (setq i (1+ i)))
           (= i n)))))

(defun slime-sprof--inverted-prefix-p (path stack)
  "Whether STACK ends with PATH reversed."
  (let ((n (length path)) (m (length stack)) (i 0))
    (and (<= n m)
         (progn
           (while (and (< i n) (eql (aref path i) (aref stack (- m 1 i))))
             (setq i (1+ i)))
           (= i n)))))

(defun slime-sprof--collapse-package (stack package id profile)
  "Replace each run of frames from PACKAGE in STACK with function ID."
  (let ((frames '()))
    (cl-loop for f across stack
             do (if (equal (slime-sprof--function-package profile f) package)
                    (unless (eql (car frames) id)
                      (push id frames))
                  (push f frames)))
    (vconcat (nreverse frames))))

(defun slime-sprof--apply-transform (transform stack profile)
  "Apply TRANSFORM to STACK, returning a new stack or nil to drop it."
  (pcase transform
    (`(focus-subtree ,path nil)
     (when (slime-sprof--prefix-p path stack)
       (cl-subseq stack (1- (length path)))))
    (`(focus-subtree ,path t)
     (when (slime-sprof--inverted-prefix-p path stack)
       (cl-subseq stack 0 (- (length stack) (length path) -1))))
    (`(focus-function ,f)
     (let ((i (cl-position f stack)))
       (when i (cl-subseq stack i))))
    (`(merge-call-node ,path)
     (if (slime-sprof--prefix-p path stack)
         (let ((i (1- (length path))))
           (vconcat (cl-subseq stack 0 i) (cl-subseq stack (1+ i))))
       stack))
    (`(merge-function ,f)
     (if (cl-position f stack) (cl-remove f stack) stack))
    (`(drop-function ,f)
     (unless (cl-position f stack) stack))
    (`(collapse-function-subtree ,f)
     (let ((i (cl-position f stack)))
       (if i (cl-subseq stack 0 (1+ i)) stack)))
    (`(collapse-recursion ,f)
     (let ((i (cl-position f stack))
           (j (cl-position f stack :from-end t)))
       (if (and i (< i j))
           (vconcat (cl-subseq stack 0 (1+ i)) (cl-subseq stack (1+ j)))
         stack)))
    (`(collapse-direct-recursion ,f)
     (let ((frames '()))
       (cl-loop for g across stack
                do (unless (and (eql g f) (eql (car frames) f))
                     (push g frames)))
       (vconcat (nreverse frames))))
    (`(collapse-package ,package ,id)
     (slime-sprof--collapse-package stack package id profile))
    (_ (error "Unknown transform: %S" transform))))

(defun slime-sprof--abbreviate (string width)
  "Shorten STRING to WIDTH characters by eliding its middle.
Both ends of a Lisp function name tell the most: what it is, and what
it is in."
  (if (<= (length string) width)
      string
    (let ((head (/ (1- width) 2)))
      (concat (substring string 0 head)
              "…"
              (substring string (- (length string) (- width head 1)))))))

(defun slime-sprof--transform-label (transform profile)
  "Return a short description of TRANSFORM, for breadcrumbs.
Function names are shortened to `slime-sprof-breadcrumb-name-width'."
  (cl-flet* ((name (f)
               (slime-sprof--abbreviate (slime-sprof--display-name profile f)
                                        slime-sprof-breadcrumb-name-width))
             (last-name (path)
               (name (aref path (1- (length path))))))
    (pcase transform
      (`(focus-subtree ,path ,inverted)
       (format "Focus Node%s: %s" (if inverted " (inverted)" "")
               (last-name path)))
      (`(focus-function ,f) (format "Focus: %s" (name f)))
      (`(merge-call-node ,path) (format "Merge Node: %s" (last-name path)))
      (`(merge-function ,f) (format "Merge: %s" (name f)))
      (`(drop-function ,f) (format "Drop: %s" (name f)))
      (`(collapse-function-subtree ,f) (format "Collapse: %s" (name f)))
      (`(collapse-recursion ,f) (format "Collapse recursion: %s" (name f)))
      (`(collapse-direct-recursion ,f)
       (format "Collapse direct recursion only: %s" (name f)))
      (`(collapse-package ,package ,_) (format "Collapse: %s" package)))))

(defun slime-sprof--transform-samples (profile &rest args)
  "Return the samples of PROFILE that the view shows, as a list of
\(STACK . COUNT).
ARGS is a plist with :thread, :hide-swank, :transforms (oldest first)
and :filter, which `slime-sprof-state' documents, and :samples, a vector
of samples to use instead of PROFILE's, such as its timeline.  The
result keeps the order of the samples."
  (let* ((thread (plist-get args :thread))
         (transforms (plist-get args :transforms))
         (swank (and (plist-get args :hide-swank)
                     (slime-sprof--swank-flags profile)))
         (filter (and (plist-get args :filter)
                      (slime-sprof--name-matcher profile
                                                 (plist-get args :filter))))
         (result '()))
    (cl-loop
     for sample across (or (plist-get args :samples)
                           (slime-sprof-profile-samples profile))
     do (when (or (null thread) (eql thread (aref sample 1)))
          (let ((stack (aref sample 0)))
            (when swank
              (setq stack (cl-remove-if (lambda (f) (slime-sprof--flag swank f))
                                        stack)))
            (dolist (transform transforms)
              (when stack
                (setq stack (slime-sprof--apply-transform transform stack
                                                          profile))))
            (when (and stack
                       (> (length stack) 0)
                       (or (null filter)
                           (cl-some (lambda (f) (slime-sprof--flag filter f))
                                    stack)))
              (push (cons stack (aref sample 2)) result)))))
    (nreverse result)))

(defun slime-sprof--samples (&optional state)
  "Return the samples shown in STATE's views, as (STACK . COUNT) pairs."
  (let ((state (or state (slime-sprof--state))))
    (if (not (eq (slime-sprof-state-samples state) :none))
        (slime-sprof-state-samples state)
      (setf (slime-sprof-state-samples state)
            (slime-sprof--transform-samples
             (slime-sprof-state-profile state)
             :thread (slime-sprof-state-thread state)
             :hide-swank (slime-sprof-state-hide-swank state)
             :transforms (reverse (slime-sprof-state-transforms state))
             :filter (slime-sprof-state-filter state))))))

(defun slime-sprof--timeline-thread (state)
  "Return the thread whose timeline STATE's stack chart shows.
That is the thread selected, or else the one with the most samples."
  (or (slime-sprof-state-thread state)
      (let* ((profile (slime-sprof-state-profile state))
             (counts (make-vector (length (slime-sprof-profile-threads profile))
                                  0)))
        (cl-loop for sample across (slime-sprof-profile-samples profile)
                 do (cl-incf (aref counts (aref sample 1)) (aref sample 2)))
        (cl-loop with best = 0
                 for i from 0 below (length counts)
                 when (> (aref counts i) (aref counts best)) do (setq best i)
                 finally return best))))

(defun slime-sprof--timeline (&optional state)
  "Return the timeline shown in STATE's stack chart, as (STACK . COUNT)
pairs in the order the samples were taken.  Only the samples of
`slime-sprof--timeline-thread' are included."
  (let ((state (or state (slime-sprof--state))))
    (if (not (eq (slime-sprof-state-timeline state) :none))
        (slime-sprof-state-timeline state)
      (setf (slime-sprof-state-timeline state)
            (let ((profile (slime-sprof-state-profile state)))
              (and (slime-sprof-profile-timeline profile)
                   (slime-sprof--transform-samples
                    profile
                    :samples (slime-sprof-profile-timeline profile)
                    :thread (slime-sprof--timeline-thread state)
                    :hide-swank (slime-sprof-state-hide-swank state)
                    :transforms (reverse (slime-sprof-state-transforms state))
                    :filter (slime-sprof-state-filter state))))))))

(defun slime-sprof--samples-total (samples)
  (let ((total 0))
    (dolist (sample samples) (setq total (+ total (cdr sample))))
    total))

;;;;; Call trees

(cl-defstruct (slime-sprof-node
               (:constructor slime-sprof--make-node (func parent))
               (:copier nil))
  "A call tree node.  FUNC is a function id (nil at the root), TOTAL
the samples with the node on the stack, SELF those where it is the
innermost frame, and CHILDREN a list sorted by decreasing TOTAL."
  func parent (total 0) (self 0) children)

(defun slime-sprof--node-child (node f)
  "Return the child of NODE for function F, making it if needed.
While a tree is built, children are kept in an alist, or a hash table
for nodes with many children."
  (let ((children (slime-sprof-node-children node)))
    (if (hash-table-p children)
        (or (gethash f children)
            (puthash f (slime-sprof--make-node f node) children))
      (let ((cell (assq f children)))
        (if cell
            (cdr cell)
          (let ((child (slime-sprof--make-node f node)))
            (if (< (length children) 16)
                (setf (slime-sprof-node-children node)
                      (cons (cons f child) children))
              (let ((table (make-hash-table :test 'eql)))
                (dolist (cell children)
                  (puthash (car cell) (cdr cell) table))
                (puthash f child table)
                (setf (slime-sprof-node-children node) table)))
            child))))))

(defun slime-sprof--node> (a b)
  (let ((ta (slime-sprof-node-total a)) (tb (slime-sprof-node-total b)))
    (or (> ta tb)
        (and (= ta tb)
             (< (slime-sprof-node-func a) (slime-sprof-node-func b))))))

(defun slime-sprof--finish-tree (root)
  "Turn the children of every node under ROOT into sorted lists."
  (let ((todo (list root)))
    (while todo
      (let* ((node (pop todo))
             (children (slime-sprof-node-children node))
             (list '()))
        (if (hash-table-p children)
            (maphash (lambda (_f child) (push child list)) children)
          (setq list (mapcar #'cdr children)))
        (setq list (sort list #'slime-sprof--node>))
        (setf (slime-sprof-node-children node) list)
        (dolist (child list) (push child todo))))
    root))

(defun slime-sprof--build-tree (samples &optional inverted)
  "Build a call tree from SAMPLES, a list of (STACK . COUNT).
Return its root, a node with no function.  If INVERTED, the tree is
built from the innermost frames out, so its top-level nodes are the
functions that were running, and only they have self samples."
  (let ((root (slime-sprof--make-node nil nil)))
    (dolist (sample samples)
      (let* ((stack (car sample))
             (count (cdr sample))
             (n (length stack))
             (node root)
             (first nil))
        (setf (slime-sprof-node-total root) (+ (slime-sprof-node-total root)
                                               count))
        (dotimes (k n)
          (setq node (slime-sprof--node-child
                      node (aref stack (if inverted (- n 1 k) k))))
          (unless first (setq first node))
          (setf (slime-sprof-node-total node) (+ (slime-sprof-node-total node)
                                                 count)))
        (let ((self (if inverted first node)))
          (setf (slime-sprof-node-self self) (+ (slime-sprof-node-self self)
                                                count)))))
    (slime-sprof--finish-tree root)))

(defun slime-sprof--callees-tree (samples f)
  "Return a tree of what function F calls, merging all its calls.
Each sample with F on its stack is counted from F's outermost frame."
  (slime-sprof--build-tree
   (cl-loop for (stack . count) in samples
            for i = (cl-position f stack)
            when i collect (cons (cl-subseq stack i) count))))

(defun slime-sprof--callers-tree (samples f)
  "Return an inverted tree of what calls function F, merging all its calls.
Each sample with F on its stack is counted from F's outermost frame."
  (slime-sprof--build-tree
   (cl-loop for (stack . count) in samples
            for i = (cl-position f stack)
            when i collect (cons (cl-subseq stack 0 (1+ i)) count))
   t))

(defun slime-sprof--stack-chart-tree (samples)
  "Build the call tree of a stack chart from SAMPLES, in time order.
SAMPLES is a list of (STACK . COUNT).  Consecutive samples share the
nodes of the frames their stacks have in common, so each node is one
call, and children are kept in the order they were called."
  (let ((root (slime-sprof--make-node nil nil))
        (path (vector)))
    (dolist (sample samples)
      (let* ((stack (car sample))
             (count (cdr sample))
             (n (length stack))
             (common 0))
        (while (and (< common n) (< common (length path))
                    (eql (aref stack common)
                         (slime-sprof-node-func (aref path common))))
          (setq common (1+ common)))
        (when (< common n)
          (let ((nodes (make-vector n nil)))
            (dotimes (k common) (aset nodes k (aref path k)))
            (cl-loop for k from common below n
                     for parent = (if (zerop k) root (aref nodes (1- k)))
                     for node = (slime-sprof--make-node (aref stack k) parent)
                     do (push node (slime-sprof-node-children parent))
                        (aset nodes k node))
            (setq path nodes)))
        (when (< n (length path))
          (setq path (cl-subseq path 0 n)))
        (cl-incf (slime-sprof-node-total root) count)
        (cl-loop for node across path
                 do (cl-incf (slime-sprof-node-total node) count))
        (cl-incf (slime-sprof-node-self (aref path (1- n))) count)))
    (let ((todo (list root)))
      (while todo
        (let ((node (pop todo)))
          (setf (slime-sprof-node-children node)
                (nreverse (slime-sprof-node-children node)))
          (dolist (child (slime-sprof-node-children node))
            (push child todo)))))
    root))

(defun slime-sprof--function-table (samples nfunctions)
  "Return (SELF . TOTAL), two vectors of sample counts by function id.
TOTAL counts each sample once per function on its stack, however many
times it recurses."
  (let ((self (make-vector nfunctions 0))
        (total (make-vector nfunctions 0))
        (seen (make-vector nfunctions -1))
        (k 0))
    (dolist (sample samples)
      (let ((stack (car sample)) (count (cdr sample)))
        (let ((leaf (aref stack (1- (length stack)))))
          (aset self leaf (+ (aref self leaf) count)))
        (cl-loop for f across stack
                 do (unless (eql (aref seen f) k)
                      (aset seen f k)
                      (aset total f (+ (aref total f) count))))
        (setq k (1+ k))))
    (cons self total)))

(defun slime-sprof--node-key (node)
  "Return the path from the root to NODE, as a list, innermost first."
  (let ((key '()))
    (while (and node (slime-sprof-node-func node))
      (push (slime-sprof-node-func node) key)
      (setq node (slime-sprof-node-parent node)))
    (nreverse key)))

;;;;; Fetching

(defun slime-sprof--fetch (continuation)
  "Fetch the last profile from Lisp and call CONTINUATION with its state.
The profile is named after the connection, so that it replaces the last
one fetched from it."
  (let ((connection (slime-connection)))
    (message "Fetching profile...")
    (slime-eval-async '(swank-fancy-sprof:get-profile)
      (lambda (data)
        (if (null data)
            (message "No profiling data")
          (message "Fetching profile...done")
          (let ((state (slime-sprof--make-state
                        (slime-sprof--parse-profile data) connection)))
            (setf (slime-sprof-state-name state)
                  (slime-connection-name connection))
            (funcall continuation state)))))))

(defun slime-sprof--call-with-profile (reload continuation)
  "Call CONTINUATION with the state of a profile.
Fetch a new profile if RELOAD, or if called from outside a profile
view; otherwise use the current buffer's."
  (if (or reload (null slime-sprof--view) (null slime-sprof--state))
      (slime-sprof--fetch continuation)
    (funcall continuation slime-sprof--state)))

;;;;; Profile buffers
;;;
;;; A profile is shown in one buffer, whose view (call tree, function
;;; table, flame graph or stack chart) changes in place, as tabs would.
;;; Beside the function table, two more buffers show the callers and
;;; callees of a function when asked to; showing a view again kills them.

(defun slime-sprof--buffer-name (state &optional part)
  "Return the name of STATE's main buffer, or of its PART buffer.
PART is `callers' or `callees'."
  (if part
      (format "*slime-sprof: %s · %s*" (slime-sprof-state-name state) part)
    (format "*slime-sprof: %s*" (slime-sprof-state-name state))))

(defun slime-sprof--unique-name (name)
  "Return NAME, or NAME<N>, so that no profile buffer has that name."
  (let ((unique name) (n 1))
    (while (get-buffer (format "*slime-sprof: %s*" unique))
      (setq n (1+ n)
            unique (format "%s<%d>" name n)))
    unique))

(defun slime-sprof--buffers (&optional state)
  "Return the live profile view buffers, only STATE's if given."
  (cl-loop for buffer in (buffer-list)
           when (and (buffer-local-value 'slime-sprof--view buffer)
                     (or (null state)
                         (eq (buffer-local-value 'slime-sprof--state buffer)
                             state)))
           collect buffer))

(defun slime-sprof--state-buffer (state &optional part)
  "Return STATE's main buffer, or its PART buffer, creating it if needed.
A buffer of the same name that showed another profile, such as the one
fetched last time from the same Lisp, now shows STATE, from scratch."
  (let* ((buffer (get-buffer-create (slime-sprof--buffer-name state part)))
         (old (buffer-local-value 'slime-sprof--state buffer)))
    (with-current-buffer buffer
      (unless (eq old state)
        (when (and old (null part))
          (dolist (part '(callers callees))
            (let ((side (get-buffer (slime-sprof--buffer-name old part))))
              (when side (slime-sprof--kill-side side)))))
        ;; Forget the old profile's tree, zoom and so on.
        (unless (eq major-mode 'fundamental-mode)
          (let ((inhibit-read-only t))
            (fundamental-mode)
            (erase-buffer)))
        (setq slime-sprof--state state))
      (setq slime-buffer-connection (slime-sprof-state-connection state)))
    buffer))

(defun slime-sprof--kill-side (buffer)
  "Kill BUFFER, a function's callers or callees, and its windows."
  (dolist (window (get-buffer-window-list buffer nil t))
    (unless (one-window-p nil (window-frame window))
      (delete-window window)))
  (kill-buffer buffer))

(defvar slime-sprof--expanded)
(defvar slime-sprof--tree-target)

(defun slime-sprof--set-view (view)
  "Make the current buffer show VIEW, changing its major mode if needed.
VIEW is one of `tree', `table', `flamegraph' or `stack-chart', or for
the buffers beside the table, `callers' or `callees'.  The call tree's
expanded nodes and point are kept in the state while other views are
shown, and restored unless transforms changed in between."
  (let ((state (slime-sprof--state)))
    (when (and (eq slime-sprof--view 'tree) (not (eq view 'tree))
               slime-sprof--expanded)
      (setf (slime-sprof-state-tree state)
            (list (slime-sprof-state-transforms state)
                  (slime-sprof-state-inverted state)
                  (copy-hash-table slime-sprof--expanded)
                  (slime-sprof--tree-key-at-point))))
    (pcase view
      ((or `tree `callers `callees)
       (unless (and (derived-mode-p 'slime-sprof-tree-mode)
                    (eq slime-sprof--view view))
         (slime-sprof-tree-mode)
         (when (eq view 'tree)
           (let ((saved (slime-sprof-state-tree state)))
             (when (and saved
                        (eq (nth 0 saved) (slime-sprof-state-transforms state))
                        (eq (nth 1 saved) (slime-sprof-state-inverted state)))
               (setq slime-sprof--expanded (nth 2 saved)
                     slime-sprof--tree-target (nth 3 saved)))))))
      (`table
       (unless (derived-mode-p 'slime-sprof-table-mode)
         (slime-sprof-table-mode)))
      ;; `slime-sprof--flamegraph-refresh' sets the mode of graphs.
      (_ (when (derived-mode-p 'slime-sprof-view-mode)
           (let ((inhibit-read-only t))
             (fundamental-mode)
             (erase-buffer)))))
    (setq slime-sprof--view view
          slime-buffer-connection (slime-sprof-state-connection state))))

(defun slime-sprof--show (view state)
  "Show STATE's profile in VIEW, in its main buffer, and return the buffer.
From one of STATE's buffers, use the window of the main buffer, after
removing the buffers of callers and callees; from elsewhere, pop to
the main buffer."
  (let* ((buffer (slime-sprof--state-buffer state))
         (here (and slime-sprof--view (eq slime-sprof--state state)))
         (window (get-buffer-window buffer)))
    (dolist (part '(callers callees))
      (let ((side (get-buffer (slime-sprof--buffer-name state part))))
        (when side
          (when (and here (eq (window-buffer) side) window)
            (select-window window))
          (when (and here (eq (window-buffer) side))
            (switch-to-buffer buffer))
          (slime-sprof--kill-side side))))
    (if here
        (switch-to-buffer buffer)
      (pop-to-buffer buffer))
    (with-current-buffer buffer
      (slime-sprof--set-view view)
      (slime-sprof--refresh))
    buffer))

;;;;; Common view commands

(defun slime-sprof--escape (string)
  (replace-regexp-in-string "%" "%%" string t t))

(defvar slime-sprof-breadcrumb-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'slime-sprof-breadcrumb-click)
    (define-key map [header-line mouse-2] 'slime-sprof-breadcrumb-click)
    map)
  "Keymap of the breadcrumbs in header lines.")

(defun slime-sprof--header-menu (label menu)
  "Return LABEL, for the header line, as a button for MENU when clicked.
MENU is `view' or `thread'."
  (propertize label
              'slime-sprof-crumb menu
              'mouse-face 'highlight
              'help-echo (if (eq menu 'view)
                             "mouse-1: switch views"
                           "mouse-1: choose a thread")
              'local-map slime-sprof-breadcrumb-map))

(defun slime-sprof--view-menu ()
  "Return the menu of views, for the header line.
The current one is marked."
  (let* ((state (slime-sprof--state))
         (inverted (slime-sprof-state-inverted state))
         (graphs (slime-sprof--flamegraph-available-p))
         (timed (slime-sprof-profile-timeline
                 (slime-sprof-state-profile state))))
    (cl-labels ((item (label command current &optional (active t))
                  (vector label command
                          :style 'radio
                          :selected (and current t)
                          :active (and active t)))
                (tree (label inverted-p)
                  ;; Emacs finds no keys for these, as they aren't
                  ;; commands.  `slime-sprof-call-tree' shows the tree in
                  ;; its last direction.
                  (let* ((last (eq inverted-p (and inverted t)))
                         (shown (eq slime-sprof--view 'tree))
                         (command
                          (cond (last 'slime-sprof-call-tree)
                                (shown 'slime-sprof-tree-toggle-inverted)))
                         (key (and command (where-is-internal command nil t))))
                    (vconcat (item label `(slime-sprof--show-tree ,inverted-p)
                                   (and shown last))
                             (and key (list :keys (key-description key)))))))
      (list "Views"
            (tree "Call tree" nil)
            (tree "Inverted call tree" t)
            (item "Flame graph" 'slime-sprof-flame-graph
                  (eq slime-sprof--view 'flamegraph) graphs)
            (item "Function list" 'slime-sprof-function-list
                  (memq slime-sprof--view '(table callers callees)))
            (item "Stack chart" 'slime-sprof-stack-chart
                  (eq slime-sprof--view 'stack-chart) (and graphs timed))))))

(defun slime-sprof--show-tree (inverted)
  "Show the call tree, INVERTED or not."
  (let ((state (slime-sprof--state)))
    (if (and (eq slime-sprof--view 'tree)
             (not (eq inverted (slime-sprof-state-inverted state))))
        (slime-sprof-tree-toggle-inverted)
      (unless (eq inverted (slime-sprof-state-inverted state))
        (setf (slime-sprof-state-inverted state) inverted))
      (slime-sprof--show 'tree state))))

(defun slime-sprof--thread-choices ()
  "Return the choices of threads, as (LABEL . THREAD) pairs.
THREAD is nil for all of them."
  (let* ((profile (slime-sprof--profile))
         (threads (slime-sprof-profile-threads profile))
         (counts (make-vector (length threads) 0)))
    (cl-loop for sample across (slime-sprof-profile-samples profile)
             do (aset counts (aref sample 1)
                      (+ (aref counts (aref sample 1)) (aref sample 2))))
    (cons (cons "All threads" nil)
          (cl-loop for i below (length threads)
                   collect (cons (format "%d: %s (%d samples)" i
                                         (aref threads i) (aref counts i))
                                 i)))))

(defun slime-sprof--set-thread (thread)
  "Show THREAD's samples, or all threads' if THREAD is nil."
  (setf (slime-sprof-state-thread (slime-sprof--state)) thread)
  (slime-sprof--invalidate))

(defun slime-sprof--thread-menu ()
  "Return the menu of threads, for the header line.
The one shown is marked; a stack chart always shows a single thread."
  (let* ((state (slime-sprof--state))
         (current (if (eq slime-sprof--view 'stack-chart)
                      (slime-sprof--timeline-thread state)
                    (slime-sprof-state-thread state))))
    (cons "Threads"
          (mapcar (lambda (choice)
                    (vector (car choice)
                            `(slime-sprof--set-thread ,(cdr choice))
                            :style 'radio
                            :selected (eql (cdr choice) current)))
                  (slime-sprof--thread-choices)))))

(defun slime-sprof--header-setting (label change clear verb)
  "Return LABEL, a setting, for the header line, followed by a button.
Clicking LABEL does CHANGE, if not nil, and the button, which says VERB,
does CLEAR.  These are actions of `slime-sprof-breadcrumb-click'."
  (cl-flet ((button (text action help &optional face)
              (propertize text
                          'slime-sprof-crumb action
                          'face face
                          'mouse-face 'highlight
                          'help-echo (concat "mouse-1: " help)
                          'local-map slime-sprof-breadcrumb-map)))
    (concat (if change (button label change "change it") label)
            " "
            (button (format "[%s]" verb) clear (concat verb " it") 'link))))

(defun slime-sprof--crumb (label keep)
  "Return LABEL as a breadcrumb that goes back to its step when clicked.
KEEP is the number of transforms to keep, or `menu' to choose one."
  (propertize label
              'slime-sprof-crumb keep
              'mouse-face 'highlight
              'help-echo (if (eq keep 'menu)
                             "mouse-1: choose a step to go back to"
                           "mouse-1: go back to this step")
              'local-map slime-sprof-breadcrumb-map))

(defun slime-sprof--breadcrumbs (state &optional width thread)
  "Return the description of STATE's thread, transforms and filters.
Each transform is a breadcrumb that can be clicked to go back to it.
If WIDTH is given and the breadcrumbs are longer, the middle ones are
replaced by an ellipsis that offers them in a menu, as in the Firefox
Profiler.  THREAD, if given, is the thread to name instead of STATE's."
  (let* ((profile (slime-sprof-state-profile state))
         (thread (or thread (slime-sprof-state-thread state)))
         (root (concat
                (slime-sprof--crumb
                 (upcase (substring
                          (symbol-name
                           (or (slime-sprof-profile-mode profile) :cpu))
                          1))
                 0)
                " · "
                (slime-sprof--header-menu
                 (if thread
                     (aref (slime-sprof-profile-threads profile) thread)
                   "all threads")
                 'thread)))
         (crumbs (cl-loop for transform
                          in (reverse (slime-sprof-state-transforms state))
                          for keep from 1
                          collect (slime-sprof--crumb
                                   (slime-sprof--transform-label transform
                                                                 profile)
                                   keep)))
         (separator " › ")
         (settings
          (delq nil
                (list (and (slime-sprof-state-hide-swank state)
                           (slime-sprof--header-setting
                            "Swank hidden" nil 'swank "show"))
                      (and (slime-sprof-state-filter state)
                           (slime-sprof--header-setting
                            (format "filter: %S"
                                    (slime-sprof--abbreviate
                                     (slime-sprof-state-filter state) 24))
                            'filter 'clear-filter "clear"))
                      (and (slime-sprof-state-search state)
                           (slime-sprof--header-setting
                            (format "search: %S"
                                    (slime-sprof--abbreviate
                                     (slime-sprof-state-search state) 24))
                            'search 'clear-search "clear")))))
         (suffix (mapconcat (lambda (setting) (concat "  " setting))
                            settings ""))
         (all (mapconcat #'identity (cons root crumbs) separator)))
    (when (and width (> (+ (length all) (length suffix)) width) crumbs)
      ;; Keep the root and as many of the last crumbs as fit, and always
      ;; the last one.
      (let* ((tail (list (car (last crumbs))))
             (hidden (butlast crumbs))
             (ellipsis (lambda (n)
                         (slime-sprof--crumb (format "… %d more" n) 'menu)))
             (length-of
              (lambda (tail hidden)
                (+ (length root) (length suffix)
                   (cl-loop for crumb in tail
                            sum (+ (length separator) (length crumb)))
                   (if hidden
                       (+ (length separator)
                          (length (funcall ellipsis (length hidden))))
                     0)))))
        (while (and hidden
                    (<= (funcall length-of (cons (car (last hidden))
                                                 tail)
                                 (butlast hidden))
                        width))
          (push (car (last hidden)) tail)
          (setq hidden (butlast hidden)))
        (setq all (mapconcat #'identity
                             (append (list root)
                                     (and hidden
                                          (list (funcall ellipsis
                                                         (length hidden))))
                                     tail)
                             separator))))
    (concat all suffix)))

(defvar slime-sprof--table-sort)
(defvar slime-sprof--tree-shift)

(defvar slime-sprof-column-title-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'slime-sprof-table-header-click)
    (define-key map [header-line mouse-2] 'slime-sprof-table-header-click)
    map)
  "Keymap of the function table's column titles, which sort it.")

(defun slime-sprof--column-titles ()
  "Return the column titles of the call tree or function table.
They are in the header line, so that they stay in view when scrolling."
  (cl-flet ((title (label) (propertize label 'face
                                       'slime-sprof-column-title-face))
            (sort-title (label sort)
              (propertize label
                          'face (if (eq slime-sprof--table-sort sort)
                                    '(slime-sprof-column-title-face underline)
                                  'slime-sprof-column-title-face)
                          'slime-sprof-sort sort
                          'mouse-face 'highlight
                          'help-echo "mouse-1: sort by this column"
                          'local-map slime-sprof-column-title-map)))
    (if (eq slime-sprof--view 'table)
        (format (slime-sprof--table-columns)
                (sort-title "Self" 'self) (title "%")
                (sort-title "Total" 'total) (title "%"))
      (format (slime-sprof--tree-columns)
              (title "Total") (title "%")
              (if (eq slime-sprof--view 'callers) "" (title "Self"))))))

(defun slime-sprof--header-line ()
  "Return the header line of a call tree or function table.
It holds the column titles, then over the names, the view and the
breadcrumbs.  In the function table, it scrolls horizontally with the
text, as `tabulated-list-mode''s does."
  (if slime-sprof--state
      (let* ((label
              (pcase slime-sprof--view
                (`tree (concat
                        (slime-sprof--header-menu
                         (if (slime-sprof-state-inverted slime-sprof--state)
                             "Inverted call tree"
                           "Call tree")
                         'view)
                        (if (> slime-sprof--tree-shift 0)
                            (propertize (format " (shifted %d levels)"
                                                slime-sprof--tree-shift)
                                        'face 'shadow)
                          "")
                        " · "))
                (`table (concat (slime-sprof--header-menu "Function list" 'view)
                                " · "))
                (`callers (slime-sprof--selected-label "Callers"))
                (`callees (slime-sprof--selected-label "Callees"))
                (_ "")))
             (titles (slime-sprof--column-titles))
             (header (concat titles label
                             (slime-sprof--breadcrumbs
                              slime-sprof--state
                              (- (window-body-width) (length titles)
                                 (length label) 1))))
             (hscroll (window-hscroll)))
        (concat (propertize " " 'display '(space :align-to 0))
                (slime-sprof--escape
                 (substring header (min hscroll (length header))))))
    ""))

(defun slime-sprof-table-header-click (event)
  "Sort the function table by the column whose title was clicked."
  (interactive "e")
  (let* ((posn (event-start event))
         (string (posn-string posn))
         (sort (and string (get-text-property (cdr string) 'slime-sprof-sort
                                              (car string)))))
    (when sort
      (with-selected-window (posn-window posn)
        (setq slime-sprof--table-sort sort)
        (slime-sprof--table-refresh)))))

(defun slime-sprof--pop-to (keep)
  "Go back to the step of the transforms where only KEEP were applied."
  (let* ((state (slime-sprof--state))
         (transforms (slime-sprof-state-transforms state)))
    (when (< keep (length transforms))
      (setf (slime-sprof-state-transforms state)
            (nthcdr (- (length transforms) keep) transforms))
      (dolist (buffer (slime-sprof--buffers state))
        (when (eq (buffer-local-value 'slime-sprof--view buffer) 'tree)
          (with-current-buffer buffer
            (slime-sprof--tree-restore keep))))
      (slime-sprof--invalidate))))

(defun slime-sprof-pop-to-transform (keep)
  "Go back to a step of the transforms, chosen in the minibuffer.
The steps are the breadcrumbs of the header line, which can be clicked
too."
  (interactive
   (let* ((state (slime-sprof--state))
          (profile (slime-sprof-state-profile state))
          (choices (cons (cons "0: no transforms" 0)
                         (cl-loop for transform
                                  in (reverse (slime-sprof-state-transforms
                                               state))
                                  for keep from 1
                                  collect (cons (format "%d: %s" keep
                                                        (slime-sprof--transform-label
                                                         transform profile))
                                                keep)))))
     (when (null (cdr choices))
       (user-error "No transforms"))
     (list (cdr (assoc (completing-read "Go back to: " (reverse choices) nil t
                                        nil nil (car (car (last choices 2))))
                       choices)))))
  (slime-sprof--pop-to keep))

(defun slime-sprof-breadcrumb-click (event)
  "Do what was clicked on in the header line.
Go back to the step of a breadcrumb, open a menu, or change or clear the
filter or the search."
  (interactive "e")
  (let* ((posn (event-start event))
         (string (posn-string posn))
         (keep (and string
                    (get-text-property (cdr string) 'slime-sprof-crumb
                                       (car string)))))
    (with-selected-window (posn-window posn)
      (pcase keep
        (`menu (call-interactively 'slime-sprof-pop-to-transform))
        (`view (popup-menu (slime-sprof--view-menu) event))
        (`thread (popup-menu (slime-sprof--thread-menu) event))
        (`filter (call-interactively 'slime-sprof-filter))
        (`clear-filter (slime-sprof-filter ""))
        (`search (call-interactively 'slime-sprof-search))
        (`clear-search (slime-sprof-search ""))
        (`swank (slime-sprof-toggle-swank-frames))
        ((pred integerp) (slime-sprof--pop-to keep))))))

(defun slime-sprof--selected-label (label)
  (let ((selected (slime-sprof-state-selected slime-sprof--state)))
    (if selected
        (format "%s of %s · " label
                (slime-sprof--display-name
                 (slime-sprof-state-profile slime-sprof--state) selected))
      (format "%s · " label))))

(defun slime-sprof--invalidate ()
  "Forget the cached samples and update every profile view."
  (let ((state (slime-sprof--state)))
    (setf (slime-sprof-state-samples state) :none
          (slime-sprof-state-timeline state) :none))
  (slime-sprof--refresh-all))

(defun slime-sprof--refresh-all (&optional all)
  "Redisplay the buffers of the current profile, or with ALL, of every one."
  (dolist (buffer (slime-sprof--buffers (unless all (slime-sprof--state))))
    (with-current-buffer buffer
      (slime-sprof--refresh))))

(defun slime-sprof--refresh ()
  "Redisplay the profile view in the current buffer."
  (pcase slime-sprof--view
    (`tree (slime-sprof--tree-refresh))
    ((or `callers `callees) (slime-sprof--side-refresh))
    (`table (slime-sprof--table-refresh))
    ((or `flamegraph `stack-chart) (slime-sprof--flamegraph-refresh))))

(defun slime-sprof--context ()
  "Return what is at point in a profile view, as a plist.
:function is the function id, and :path the vector of function ids from
the root of the main call tree to the node at point, when there is one;
:inverted tells if that tree is inverted."
  (cond
   ((derived-mode-p 'slime-sprof-tree-mode)
    (let ((node (get-text-property (point) 'slime-sprof-node)))
      (when node
        (list :function (slime-sprof-node-func node)
              :path (and (eq slime-sprof--view 'tree)
                         (vconcat (reverse (slime-sprof--node-key node))))
              :inverted (and (eq slime-sprof--view 'tree)
                             (slime-sprof-state-inverted (slime-sprof--state)))))))
   ((derived-mode-p 'slime-sprof-table-mode)
    (let ((f (get-text-property (point) 'slime-sprof-function)))
      (when f (list :function f))))
   ((and (memq slime-sprof--view '(flamegraph stack-chart))
         (fboundp 'slime-flamegraph-node-at-point))
    (let ((node (slime-flamegraph-node-at-point)))
      (when node
        (let ((path '()))
          (while (and node (profiler-calltree-entry node))
            (push (slime-sprof--calltree-function node) path)
            (setq node (profiler-calltree-parent node)))
          (list :function (car (last path)) :path (vconcat path))))))
   ((fboundp 'slime-flamegraph-node-at-point)
    (let ((node (slime-flamegraph-node-at-point)))
      (when node
        (list :function (slime-sprof--calltree-function node)))))))

(defun slime-sprof--function-at-point ()
  (or (plist-get (slime-sprof--context) :function)
      (user-error "No function at point")))

(defun slime-sprof--path-at-point ()
  (let ((context (slime-sprof--context)))
    (unless (plist-get context :path)
      (user-error "No call node at point; use the call tree or flame graph"))
    context))

(defun slime-sprof--push-transform (transform)
  (let ((state (slime-sprof--state)))
    (push transform (slime-sprof-state-transforms state))
    ;; Keep the call trees' point and expanded nodes where they went.
    (dolist (buffer (slime-sprof--buffers state))
      (when (eq (buffer-local-value 'slime-sprof--view buffer) 'tree)
        (with-current-buffer buffer
          (slime-sprof--tree-remap transform))))
    (slime-sprof--invalidate)
    (let ((label (slime-sprof--transform-label transform
                                               (slime-sprof--profile))))
      (if (slime-sprof--samples state)
          (message "%s" label)
        (message "%s left no samples; %s goes back"
                 label
                 (substitute-command-keys
                  "\\<slime-sprof-view-common-map>\\[slime-sprof-pop-transform]"))))))

(defun slime-sprof-focus-subtree ()
  "Show only the call node at point and what it calls (\"Focus on subtree\").
In the inverted tree, show only the samples whose stacks end with the
node's path, from that node's function out."
  (interactive)
  (let ((context (slime-sprof--path-at-point)))
    (slime-sprof--push-transform
     (list 'focus-subtree (plist-get context :path)
           (and (plist-get context :inverted) t)))))

(defun slime-sprof-focus-function ()
  "Show only the function at point and its callees, merging all its calls."
  (interactive)
  (slime-sprof--push-transform
   (list 'focus-function (slime-sprof--function-at-point))))

(defun slime-sprof-merge-function ()
  "Remove the function at point from every stack, charging its self
time to its callers."
  (interactive)
  (slime-sprof--push-transform
   (list 'merge-function (slime-sprof--function-at-point))))

(defun slime-sprof-merge-call-node ()
  "Remove the call node at point, charging its self time to its caller.
Other calls of the same function are kept."
  (interactive)
  (let ((context (slime-sprof--path-at-point)))
    (when (plist-get context :inverted)
      (user-error "Cannot merge a call node of the inverted tree"))
    (slime-sprof--push-transform
     (list 'merge-call-node (plist-get context :path)))))

(defun slime-sprof-drop-function ()
  "Drop every sample with the function at point on its stack."
  (interactive)
  (slime-sprof--push-transform
   (list 'drop-function (slime-sprof--function-at-point))))

(defun slime-sprof-collapse-function-subtree ()
  "Charge everything the function at point calls to the function itself."
  (interactive)
  (slime-sprof--push-transform
   (list 'collapse-function-subtree (slime-sprof--function-at-point))))

(defun slime-sprof-collapse-recursion ()
  "Collapse recursive calls of the function at point into one, even
through other functions."
  (interactive)
  (slime-sprof--push-transform
   (list 'collapse-recursion (slime-sprof--function-at-point))))

(defun slime-sprof-collapse-direct-recursion ()
  "Collapse direct recursive calls of the function at point into one."
  (interactive)
  (slime-sprof--push-transform
   (list 'collapse-direct-recursion (slime-sprof--function-at-point))))

(defun slime-sprof-collapse-package ()
  "Collapse consecutive frames from the package of the function at point."
  (interactive)
  (let* ((profile (slime-sprof--profile))
         (package (slime-sprof--function-package
                   profile (slime-sprof--function-at-point))))
    (unless package
      (user-error "This function belongs to no package"))
    (slime-sprof--push-transform
     (list 'collapse-package package
           (slime-sprof--package-function profile package)))))

(defun slime-sprof-pop-transform (&optional all)
  "Undo the last call tree transform, or with prefix argument ALL, all."
  (interactive "P")
  (let ((state (slime-sprof--state)))
    (cond ((null (slime-sprof-state-transforms state))
           (message "No transforms"))
          (all (slime-sprof--pop-to 0))
          (t (slime-sprof--pop-to
              (1- (length (slime-sprof-state-transforms state))))))))

(defun slime-sprof-filter (string)
  "Show only the samples whose stack has a function matching STRING.
STRING holds comma-separated terms, matched ignoring case against the
function names.  An empty STRING removes the filter."
  (interactive
   (list (read-string "Filter stacks (empty to clear): "
                      (slime-sprof-state-filter (slime-sprof--state)))))
  (setf (slime-sprof-state-filter (slime-sprof--state))
        (if (equal string "") nil string))
  (slime-sprof--invalidate))

(defun slime-sprof-search (string)
  "Highlight the functions matching STRING in every profile view.
The call tree expands to reveal them, the flame graph dims other frames,
and the function table lists only matching functions.  STRING holds
comma-separated terms, matched ignoring case.  An empty STRING ends the
search."
  (interactive
   (list (read-string "Search functions (empty to clear): "
                      (slime-sprof-state-search (slime-sprof--state)))))
  (setf (slime-sprof-state-search (slime-sprof--state))
        (if (equal string "") nil string))
  (slime-sprof--refresh-all)
  (when (and (derived-mode-p 'slime-sprof-tree-mode)
             (slime-sprof-state-search (slime-sprof--state))
             (not (get-text-property (point) 'slime-sprof-match)))
    (slime-sprof-next-match)))

(defun slime-sprof--search-flags ()
  (let ((search (slime-sprof-state-search (slime-sprof--state))))
    (and search (slime-sprof--name-matcher (slime-sprof--profile) search))))

(defun slime-sprof-toggle-swank-frames ()
  "Toggle whether stacks include the frames of Swank functions."
  (interactive)
  (let ((state (slime-sprof--state)))
    (setf (slime-sprof-state-hide-swank state)
          (not (slime-sprof-state-hide-swank state)))
    (message "Swank frames %s"
             (if (slime-sprof-state-hide-swank state) "hidden" "shown"))
    (slime-sprof--invalidate)))

(defun slime-sprof-select-thread ()
  "Choose the thread whose samples the views show.
Clicking the thread in the header line does too."
  (interactive)
  (let* ((choices (slime-sprof--thread-choices))
         (choice (completing-read "Thread: " choices nil t)))
    (slime-sprof--set-thread (cdr (assoc choice choices)))))

(defun slime-sprof-reload ()
  "Fetch the latest profile from Lisp, dropping transforms and filters.
Show it in the current view, or from the callers and callees, the
function list."
  (interactive)
  (let ((view (pcase slime-sprof--view
                ((or `callers `callees `nil) 'table)
                (view view))))
    (slime-sprof--fetch
     (lambda (state)
       (slime-sprof--show
        (if (and (eq view 'stack-chart)
                 (null (slime-sprof-profile-timeline
                        (slime-sprof-state-profile state))))
            'tree
          view)
        state)))))

(defun slime-sprof-quit (&optional kill)
  "Quit the profile view, and the windows that came with it.
Those are a function's callers and callees, and the last function
description; their buffers are killed.  With prefix argument KILL, kill
the view's buffer too.

From the callers or callees, quit just those, for the function list."
  (interactive "P")
  (let ((state (slime-sprof--state))
        (help (get-buffer "*Help*")))
    (if (memq slime-sprof--view '(callers callees))
        (progn
          (setf (slime-sprof-state-selected state) nil)
          (slime-sprof--show 'table state))
      ;; First, as it may have taken the window of the callers or callees.
      (when (and help (eq (buffer-local-value 'slime-sprof--state help) state))
        (dolist (window (get-buffer-window-list help nil t))
          (quit-window nil window))
        (kill-buffer help))
      (dolist (part '(callers callees))
        (let ((side (get-buffer (slime-sprof--buffer-name state part))))
          (when side (slime-sprof--kill-side side))))
      (when (slime-sprof-state-selected state)
        (setf (slime-sprof-state-selected state) nil)
        (slime-sprof--refresh))
      (quit-window kill))))

(defun slime-sprof-copy-function-name ()
  "Copy the name of the function at point to the kill ring."
  (interactive)
  (let ((name (slime-sprof--function-name (slime-sprof--profile)
                                          (slime-sprof--function-at-point))))
    (kill-new name)
    (message "Copied %s" name)))

(defun slime-sprof--missing-source-file (location)
  "Return the file of source LOCATION if it does not exist, else nil."
  (slime-dcase location
    ((:location buffer _position _hints)
     (slime-dcase buffer
       ((:file filename)
        (let ((filename (slime-from-lisp-filename filename)))
          (unless (file-exists-p filename) filename)))
       ((:buffer-and-file buffer-name filename)
        (let ((filename (slime-from-lisp-filename filename)))
          (unless (or (get-buffer buffer-name) (file-exists-p filename))
            filename)))
       (t nil)))
    (t nil)))

(defun slime-sprof--show-source-location (location)
  "Show source LOCATION, unless it is an error or its file is missing.
Lisp knows where functions were compiled from, but those files may be
gone, or never have been on this machine, as for the functions of
the Lisp implementation itself."
  (let ((missing (slime-sprof--missing-source-file location)))
    (cond ((eq (car-safe location) :error)
           (message "%s" (cadr location))
           (ding))
          (missing
           (message "Source file not found: %s" missing)
           (ding))
          (t
           (slime-show-source-location location)))))

(defun slime-sprof-view-source ()
  "Show the source of the function at point.
For a profile fetched from Lisp, ask it where the function is defined.
For a profile loaded from a file, use the location saved with it, if
its file is on this machine; otherwise, if connected to a Lisp, look up
the definition of the function by name, or for a local function or
lambda, that of the function it is in."
  (interactive)
  (slime-sprof--show-source (slime-sprof--function-at-point)))

(defun slime-sprof--definition-name (name)
  "Return the name to look up the definition of NAME, a profile frame.
Drop the suffix that tells functions with the same name apart, and for
a local function or lambda, \"(FLET F :IN G)\", return G's name."
  (let ((name (replace-regexp-in-string " <[0-9]+>\\'" "" name)))
    (if (string-match "\\`(.* :IN \\(.*\\))\\'" name)
        (match-string 1 name)
      name)))

(defun slime-sprof--find-definition-by-name (f)
  "Look up the definition of function F by name, in the current Lisp.
Return nil if F has no name to look up or there is no Lisp."
  (let ((profile (slime-sprof--profile)))
    (when (and (slime-connected-p)
               (eq (slime-sprof--function-kind profile f) :lisp))
      (let ((name (slime-sprof--definition-name
                   (slime-sprof--function-name profile f))))
        (message "Looking up %s in %s" name (slime-connection-name))
        (slime-edit-definition name 'window)
        t))))

(defun slime-sprof--profile-connection ()
  "Return the connection the profile was fetched from."
  (or (slime-sprof-state-connection (slime-sprof--state))
      (user-error "This profile was loaded from a file: \
its functions are not in a Lisp")))

(defun slime-sprof--show-source (id)
  (let* ((state (slime-sprof--state))
         (connection (slime-sprof-state-connection state))
         (locations (slime-sprof-profile-locations
                     (slime-sprof-state-profile state)))
         (location (and locations (< id (length locations))
                        (aref locations id))))
    (cond (connection
           (let ((slime-buffer-connection connection))
             (slime-eval-async
                 `(swank-fancy-sprof:function-source-location ,id)
               #'slime-sprof--show-source-location)))
          ((and (eq (car-safe location) :location)
                (not (slime-sprof--missing-source-file location)))
           (slime-show-source-location location))
          ((slime-sprof--find-definition-by-name id))
          (location
           (slime-sprof--show-source-location location))
          (t
           (user-error "No source location saved for this function, \
and no Lisp to ask")))))

(defun slime-sprof-disassemble ()
  "Disassemble the function at point."
  (interactive)
  (let ((slime-buffer-connection (slime-sprof--profile-connection)))
    (slime-eval-describe `(swank-fancy-sprof:function-disassemble
                           ,(slime-sprof--function-at-point)))))

;;;;; Menus
;;;
;;; With transient (built into Emacs 28 and later), `?' and `x' open
;;; menus of the profile views' commands.  The menus are defined the
;;; first time they are used, so that this file compiles and loads
;;; without transient.

(defvar slime-sprof-transform-map)

(defun slime-sprof--menu-buffer ()
  "Return the buffer a menu was opened from."
  (or (bound-and-true-p transient--original-buffer) (current-buffer)))

(defun slime-sprof--menu-tree-p ()
  (with-current-buffer (slime-sprof--menu-buffer)
    (derived-mode-p 'slime-sprof-tree-mode)))

(defun slime-sprof--menu-table-p ()
  (with-current-buffer (slime-sprof--menu-buffer)
    (derived-mode-p 'slime-sprof-table-mode)))

(defun slime-sprof--menu-flamegraph-p ()
  (with-current-buffer (slime-sprof--menu-buffer)
    (bound-and-true-p slime-sprof-flamegraph-mode)))

(defun slime-sprof--menu-inverted-p ()
  (with-current-buffer (slime-sprof--menu-buffer)
    (and (eq slime-sprof--view 'tree)
         (slime-sprof-state-inverted (slime-sprof--state)))))

(defconst slime-sprof--transform-menu-group
  '["Transform the function or call node at point"
    ["Focus"
     ("f" "on function" slime-sprof-focus-function)
     ("F" "on call node" slime-sprof-focus-subtree)]
    ["Merge"
     ("m" "function" slime-sprof-merge-function)
     ("M" "call node" slime-sprof-merge-call-node)]
    ["Drop and collapse"
     ("d" "drop samples with function" slime-sprof-drop-function)
     ("c" "collapse function's subtree" slime-sprof-collapse-function-subtree)
     ("r" "collapse recursion" slime-sprof-collapse-recursion)
     ("R" "collapse direct recursion" slime-sprof-collapse-direct-recursion)
     ("C" "collapse package" slime-sprof-collapse-package)]
    ["Undo"
     ("DEL" "last transform" slime-sprof-pop-transform)
     ("b" "back to a step..." slime-sprof-pop-to-transform)]]
  "The transforms, as a transient group.")

(defun slime-sprof--define-menus ()
  "Define the transient menus, unless they are."
  (unless (fboundp 'slime-sprof--transform-menu)
    (require 'transient)
    (eval
     `(progn
        (transient-define-prefix slime-sprof--transform-menu ()
          "Transform the stacks shown by the profile views."
          ,slime-sprof--transform-menu-group)
        (transient-define-prefix slime-sprof--menu ()
          "Commands of the profile views."
          [["Views"
            ("1" "call tree" slime-sprof-call-tree)
            ("2" "flame graph" slime-sprof-flame-graph)
            ("3" "function list" slime-sprof-function-list)
            ("4" "stack chart" slime-sprof-stack-chart)]
           ["Stacks shown"
            ("/" "filter..." slime-sprof-filter)
            ("s" "search..." slime-sprof-search)
            ("T" "thread..." slime-sprof-select-thread)
            ("H" "hide or show Swank" slime-sprof-toggle-swank-frames)]
           ["Function at point"
            ("=" "describe" slime-sprof-describe-function)
            ("S" "callers/callees on or off" slime-sprof-callers-and-callees)
            ("v" "source" slime-sprof-view-source)
            ("D" "disassemble" slime-sprof-disassemble)
            ("w" "copy name" slime-sprof-copy-function-name)]
           ["Transforms"
            ("x" "transform..." slime-sprof--transform-menu)
            ("DEL" "undo last" slime-sprof-pop-transform)
            ("B" "back to a step..." slime-sprof-pop-to-transform)]]
          [["Profile"
            ("G" "fetch again" slime-sprof-reload)
            ("E" "export..." slime-sprof-export)
            ("P" "Firefox Profiler" slime-sprof-firefox-profiler)
            ("L" "load..." slime-sprof-load-profile)]
           ["Call tree"
            :if slime-sprof--menu-tree-p
            ("TAB" "expand or collapse" slime-sprof-tree-toggle)
            ("*" "expand all below" slime-sprof-tree-expand-all)
            ("<backtab>" "collapse/hot paths/all" slime-sprof-tree-cycle-global)
            ("i" slime-sprof-tree-toggle-inverted
             :description
             (lambda () (if (slime-sprof--menu-inverted-p)
                            "top-down tree"
                          "inverted tree")))
            ("M-n" "next match" slime-sprof-next-match :transient t)
            ("M-p" "previous match" slime-sprof-previous-match :transient t)]
           ["Function list"
            :if slime-sprof--menu-table-p
            ("RET" "callers and callees" slime-sprof-table-select)
            ("o" "sort by next column" slime-sprof-table-cycle-sort)]
           ["Flame graph: zoom"
            :if slime-sprof--menu-flamegraph-p
            ("RET" "into frame" slime-flamegraph-zoom)
            ("u" "out" slime-flamegraph-zoom-out)
            ("t" "reset" slime-flamegraph-zoom-reset)
            ("[" "back" slime-flamegraph-back)
            ("]" "forward" slime-flamegraph-forward)
            ("o" "top-down/bottom-up" slime-sprof-flame-graph-toggle-orientation)]
           ["Flame graph: frames"
            :if slime-sprof--menu-flamegraph-p
            ("n" "next" slime-flamegraph-next :transient t)
            ("p" "previous" slime-flamegraph-previous :transient t)]]))
     t)))

(defun slime-sprof-menu ()
  "Show a menu of the commands of the profile views.
Without transient, describe the mode instead."
  (interactive)
  (if (require 'transient nil t)
      (progn (slime-sprof--define-menus)
             (call-interactively 'slime-sprof--menu))
    (describe-mode)))

(defun slime-sprof-transform-menu ()
  "Choose a transform to apply to the function or call node at point.
Use a transient menu if available, otherwise read one key of
`slime-sprof-transform-map'."
  (interactive)
  (if (require 'transient nil t)
      (progn (slime-sprof--define-menus)
             (call-interactively 'slime-sprof--transform-menu))
    (message "Transform: f/F focus, m/M merge, d drop, c/r/R/C collapse, DEL undo, b back")
    (set-transient-map slime-sprof-transform-map)))

(defvar slime-sprof-transform-map
  (let ((map (make-sparse-keymap)))
    (define-key map "f" 'slime-sprof-focus-function)
    (define-key map "F" 'slime-sprof-focus-subtree)
    (define-key map "m" 'slime-sprof-merge-function)
    (define-key map "M" 'slime-sprof-merge-call-node)
    (define-key map "d" 'slime-sprof-drop-function)
    (define-key map "c" 'slime-sprof-collapse-function-subtree)
    (define-key map "r" 'slime-sprof-collapse-recursion)
    (define-key map "R" 'slime-sprof-collapse-direct-recursion)
    (define-key map "C" 'slime-sprof-collapse-package)
    (define-key map (kbd "DEL") 'slime-sprof-pop-transform)
    (define-key map "b" 'slime-sprof-pop-to-transform)
    map)
  "Keymap of the call tree transforms, with the Firefox Profiler's keys.")

(defvar slime-sprof-view-common-map
  (let ((map (make-sparse-keymap)))
    (define-key map "x" 'slime-sprof-transform-menu)
    (define-key map "?" 'slime-sprof-menu)
    ;; Backspace undoes a transform, as in the Firefox Profiler.  Bind
    ;; the Delete key too, lest it try to delete text.
    (define-key map (kbd "DEL") 'slime-sprof-pop-transform)
    (define-key map [backspace] 'slime-sprof-pop-transform)
    (define-key map [delete] 'slime-sprof-pop-transform)
    (define-key map [deletechar] 'slime-sprof-pop-transform)
    (define-key map "B" 'slime-sprof-pop-to-transform)
    (define-key map "1" 'slime-sprof-call-tree)
    (define-key map "2" 'slime-sprof-flame-graph)
    (define-key map "3" 'slime-sprof-function-list)
    (define-key map "4" 'slime-sprof-stack-chart)
    (define-key map "|" 'slime-sprof-toggle-callers-callees-graphs)
    (define-key map "E" 'slime-sprof-export)
    (define-key map "P" 'slime-sprof-firefox-profiler)
    (define-key map "=" 'slime-sprof-describe-function)
    (define-key map "/" 'slime-sprof-filter)
    (define-key map "s" 'slime-sprof-search)
    (define-key map "T" 'slime-sprof-select-thread)
    (define-key map "H" 'slime-sprof-toggle-swank-frames)
    (define-key map "S" 'slime-sprof-callers-and-callees)
    (define-key map "w" 'slime-sprof-copy-function-name)
    (define-key map "v" 'slime-sprof-view-source)
    (define-key map (kbd "M-.") 'slime-sprof-view-source)
    (define-key map "D" 'slime-sprof-disassemble)
    (define-key map "G" 'slime-sprof-reload)
    (define-key map "h" 'describe-mode)
    ;; The transforms, on the Firefox Profiler's keys.
    (cl-loop for key in '("f" "F" "m" "M" "d" "c" "r" "R" "C")
             do (define-key map key (lookup-key slime-sprof-transform-map key)))
    (define-key map "q" 'slime-sprof-quit)
    map)
  "Keys shared by every profile view, flame graphs and stack charts included.
In flame graphs, they take precedence over `slime-flamegraph-mode''s:
source is on \\`v' and \\`M-.', and descriptions on \\`=', as in the
other views, while zooming forward moves to \\`]'.")

(defvar slime-sprof-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap slime-sprof-view-common-map
                                                 special-mode-map))
    (define-key map "n" 'next-line)
    (define-key map "p" 'previous-line)
    map))

(define-derived-mode slime-sprof-view-mode special-mode "slprof"
  "Parent mode of the profile views."
  (setq truncate-lines t
        buffer-undo-list t
        header-line-format '(:eval (slime-sprof--header-line)))
  ;; A flame graph that the buffer showed took its windows' left fringe.
  (dolist (window (get-buffer-window-list nil nil t))
    (when (eql (car (window-fringes window)) 0)
      (set-window-fringes window nil nil))))

(defun slime-sprof--stripe-face ()
  "Return the face of every other line, or nil if there are no stripes.
See `slime-sprof-stripes' and `slime-sprof-stripe-face'."
  (when slime-sprof-stripes
    (let ((extend (and (>= emacs-major-version 27) '(:extend t))))
      (if (face-background 'slime-sprof-stripe-face nil t)
          (append '(:inherit slime-sprof-stripe-face) extend)
        ;; Move the default background 6% of the way to the foreground.
        (let ((bg (color-name-to-rgb (face-background 'default nil t)))
              (fg (color-name-to-rgb (face-foreground 'default nil t))))
          (append
           (list :background
                 (if (and bg fg)
                     (apply #'color-rgb-to-hex
                            (append (cl-mapcar (lambda (b f)
                                                 (+ b (* 0.06 (- f b))))
                                               bg fg)
                                    (and (>= emacs-major-version 27) '(2))))
                   ;; The colors are unknown, as in some terminals.
                   (if (eq (frame-parameter nil 'background-mode) 'dark)
                       "gray15"
                     "gray93")))
           extend))))))

(defun slime-sprof--setup-lines ()
  "Turn line highlighting on or off, as `slime-sprof-highlight-line' says."
  (hl-line-mode (if slime-sprof-highlight-line 1 -1)))

(defun slime-sprof--name-face (profile id)
  (pcase (slime-sprof--function-kind profile id)
    ((or `:foreign `:assembly) 'slime-sprof-foreign-face)
    (`:unknown 'shadow)
    (`:package 'slime-sprof-package-face)
    (_ nil)))

(defun slime-sprof--percent (count total)
  (if (zerop total) 0.0 (/ (* 100.0 count) total)))

;;;;; Call tree view

(defvar-local slime-sprof--root nil
  "Root of the call tree shown in the buffer.")

(defvar-local slime-sprof--expanded nil
  "Hash table whose keys are the keys of the expanded nodes.
See `slime-sprof--node-key'.")

(defvar-local slime-sprof--positions nil
  "Hash table mapping node keys to the positions of their lines.")

(defvar slime-sprof--count-widths (make-hash-table :test 'eq :weakness 'key)
  "Cache of `slime-sprof--count-width', by profile.")

(defun slime-sprof--count-width (&optional profile)
  "Return the width of the sample count columns for PROFILE.
It fits its total sample count, and the column titles."
  (let ((profile (or profile (slime-sprof--profile))))
    (or (gethash profile slime-sprof--count-widths)
        (puthash profile
                 (max 5 (length (number-to-string
                                 (cl-loop for sample
                                          across (slime-sprof-profile-samples
                                                  profile)
                                          sum (aref sample 2)))))
                 slime-sprof--count-widths))))

(defun slime-sprof--tree-columns ()
  "Return the format of the call tree's columns: total, %, self."
  (let ((w (slime-sprof--count-width)))
    (format "%%%ds %%6s %%%ds  " w w)))

(defvar-local slime-sprof--tree-target nil
  "Key of the node to put point on at the next refresh, if any.")

(defvar-local slime-sprof--tree-history nil
  "The tree's state before each transform, for undoing them.
A list of (STEP INVERTED KEY EXPANDED), most recent first: before the
transform that made STEP transforms STEP + 1, the tree was inverted or
not, point was on the node with KEY, and EXPANDED was the table of
expanded nodes.")

(defvar-local slime-sprof--tree-shift 0
  "Number of tree levels whose indentation is not shown.
Rather than scrolling deep trees horizontally, which would hide the
numbers, the tree is shifted left to keep the node at point in view.
Lines of nodes shallower than the shift begin with `‹'.")

(defvar slime-sprof-tree-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'slime-sprof-tree-toggle)
    (define-key map (kbd "RET") 'slime-sprof-tree-toggle)
    (define-key map [mouse-2] 'slime-sprof-tree-mouse-toggle)
    (define-key map "*" 'slime-sprof-tree-expand-all)
    (define-key map [backtab] 'slime-sprof-tree-cycle-global)
    (define-key map (kbd "S-TAB") 'slime-sprof-tree-cycle-global)
    (define-key map "+" 'slime-sprof-tree-expand)
    (define-key map "-" 'slime-sprof-tree-collapse)
    (define-key map [right] 'slime-sprof-tree-expand-or-next)
    (define-key map [left] 'slime-sprof-tree-collapse-or-parent)
    (define-key map "u" 'slime-sprof-tree-parent)
    (define-key map "^" 'slime-sprof-tree-parent)
    (define-key map "i" 'slime-sprof-tree-toggle-inverted)
    (define-key map (kbd "M-n") 'slime-sprof-next-match)
    (define-key map (kbd "M-p") 'slime-sprof-previous-match)
    (define-key map "g" 'slime-sprof-tree-redisplay)
    map))

(define-derived-mode slime-sprof-tree-mode slime-sprof-view-mode
  "slprof-tree"
  "Mode for a profile's call tree, as in the Firefox Profiler.

Each line shows the samples with a function on the stack (Total, also
as a percentage of every sample shown), the samples where it was the
innermost frame (Self), and the function, indented under its caller.
The column titles are in the header line, followed by the view and the
transforms.  \\[slime-sprof-tree-toggle-inverted] inverts the tree, showing first the functions that
were running, then their callers.

Transforms (Firefox Profiler keys) rewrite the stacks shown by all
views, and stack up; \\[slime-sprof-pop-transform] undoes the last one:
  \\[slime-sprof-focus-subtree]  focus on the call node at point
  \\[slime-sprof-focus-function]  focus on the function at point
  \\[slime-sprof-merge-function]  merge the function at point into its callers
  \\[slime-sprof-merge-call-node]  merge just the call node at point
  \\[slime-sprof-drop-function]  drop samples with the function at point
  \\[slime-sprof-collapse-function-subtree]  collapse the function's subtree into it
  \\[slime-sprof-collapse-recursion]  collapse recursion
  \\[slime-sprof-collapse-direct-recursion]  collapse direct recursion only
  \\[slime-sprof-collapse-package]  collapse the function's package

\\{slime-sprof-tree-mode-map}"
  (setq slime-sprof--expanded (make-hash-table :test 'equal)
        slime-sprof--positions (make-hash-table :test 'equal))
  (add-hook 'post-command-hook #'slime-sprof--tree-follow-point nil t))

(defun slime-sprof--tree-node-at-point ()
  (get-text-property (point) 'slime-sprof-node))

(defun slime-sprof--tree-key-at-point ()
  (get-text-property (point) 'slime-sprof-key))

(defun slime-sprof--tree-build ()
  "Build the tree for the buffer's view."
  (let* ((state (slime-sprof--state))
         (samples (slime-sprof--samples state))
         (selected (slime-sprof-state-selected state)))
    (pcase slime-sprof--view
      (`tree (slime-sprof--build-tree samples (slime-sprof-state-inverted state)))
      (`callers (if selected
                    (slime-sprof--callers-tree samples selected)
                  (slime-sprof--make-node nil nil)))
      (`callees (if selected
                    (slime-sprof--callees-tree samples selected)
                  (slime-sprof--make-node nil nil))))))

(defun slime-sprof--tree-refresh ()
  "Rebuild and redisplay the call tree."
  ;; `slime-sprof--tree-follow-point' shifts the new tree if needed.
  (setq slime-sprof--root (slime-sprof--tree-build)
        slime-sprof--tree-shift 0)
  (let* ((matches (slime-sprof--tree-reveal-matches))
         (heaviest (unless (slime-sprof--tree-any-expanded-p)
                     (slime-sprof--tree-expand-heaviest)))
         (target slime-sprof--tree-target))
    (setq slime-sprof--tree-target nil)
    (slime-sprof--tree-render)
    ;; Go to the target, or if it is gone, its nearest caller shown.
    (while (and target (not (gethash target slime-sprof--positions)))
      (setq target (cdr target)))
    (let ((pos (gethash (or target heaviest (car matches))
                        slime-sprof--positions)))
      (when pos
        (goto-char pos)
        (slime-sprof--tree-goto-name))
      (let ((windows (get-buffer-window-list nil nil t)))
        (when windows
          (slime-sprof--tree-follow-point (car windows)))
        (dolist (window windows)
          ;; The tree shifts rather than scroll horizontally.
          (set-window-hscroll window 0)
          (set-window-point window (point)))))))

(defun slime-sprof--tree-remap-key (transform key inverted)
  "Return KEY, a node key of the tree, after TRANSFORM, or nil.
The key of a node of the top-down tree is the beginning of the stacks
through it, reversed; that of the inverted tree, their end.  Either
way, TRANSFORM applies to the stack fragment as to whole stacks.  In
the inverted tree, a fragment without a function that TRANSFORM looks
for may still be part of a stack with it, and is kept."
  (let* ((fragment (vconcat (if inverted key (reverse key))))
         (result (if (and inverted
                          (memq (car transform)
                                '(focus-function drop-function))
                          (not (cl-position (cadr transform) fragment)))
                     fragment
                   (slime-sprof--apply-transform transform fragment
                                                 (slime-sprof--profile)))))
    (when (and result (> (length result) 0))
      (if inverted
          (append result nil)
        (nreverse (append result nil))))))

(defun slime-sprof--tree-remap (transform)
  "Make the tree's expanded nodes and point follow TRANSFORM.
Map each through it, as the Firefox Profiler does with its selected
call node.  Point goes to where its node went, or if TRANSFORM drops
it, to the nearest caller it keeps."
  (when (and slime-sprof--expanded slime-sprof--root)
    (let* ((inverted (and (eq slime-sprof--view 'tree)
                          (slime-sprof-state-inverted (slime-sprof--state))))
           (key (slime-sprof--tree-key-at-point))
           (target nil)
           (expanded (make-hash-table :test 'equal)))
      (maphash (lambda (k _)
                 (let ((new (slime-sprof--tree-remap-key transform k inverted)))
                   (when new (puthash new t expanded))))
               slime-sprof--expanded)
      (while (and key (not target))
        (setq target (slime-sprof--tree-remap-key transform key inverted)
              key (cdr key)))
      (when target
        (let ((ancestor (cdr target)))
          (while ancestor
            (puthash ancestor t expanded)
            (setq ancestor (cdr ancestor)))))
      (push (list (1- (length (slime-sprof-state-transforms
                               (slime-sprof--state))))
                  inverted
                  (slime-sprof--tree-key-at-point)
                  slime-sprof--expanded)
            slime-sprof--tree-history)
      (setq slime-sprof--expanded expanded
            slime-sprof--tree-target target))))

(defun slime-sprof--tree-restore (step)
  "Restore point and the expanded nodes from before transform STEP + 1.
See `slime-sprof--tree-history'."
  (let ((inverted (slime-sprof-state-inverted (slime-sprof--state)))
        (entry nil))
    (while (and slime-sprof--tree-history
                (>= (car (car slime-sprof--tree-history)) step))
      (setq entry (pop slime-sprof--tree-history)))
    (when (and entry
               (= (nth 0 entry) step)
               (eq (nth 1 entry) inverted))
      (setq slime-sprof--expanded (nth 3 entry)
            slime-sprof--tree-target (nth 2 entry)))))

(defun slime-sprof--tree-any-expanded-p ()
  "Whether any top-level node of the tree is expanded."
  (cl-some (lambda (child)
             (gethash (list (slime-sprof-node-func child)) slime-sprof--expanded))
           (slime-sprof-node-children slime-sprof--root)))

(defun slime-sprof--tree-expand-heaviest ()
  "Expand the heaviest path of the tree, as the Firefox Profiler does.
Stop at nodes with less than 1% of the samples.  Return the key of the
last node of the path."
  (let* ((root slime-sprof--root)
         (limit (* 0.01 (slime-sprof-node-total root)))
         (node (car (slime-sprof-node-children root)))
         (key nil))
    (while node
      (setq key (cons (slime-sprof-node-func node) key))
      (let ((child (car (slime-sprof-node-children node))))
        (if (and child (>= (slime-sprof-node-total child) limit))
            (progn (puthash key t slime-sprof--expanded)
                   (setq node child))
          (setq node nil))))
    key))

(defun slime-sprof--tree-reveal-matches ()
  "Expand the tree to show the nodes of functions matching the search.
Return their keys, in tree order."
  (let ((flags (slime-sprof--search-flags))
        (matches '())
        (count 0))
    (when flags
      (let ((todo (mapcar (lambda (child)
                            (cons child (list (slime-sprof-node-func child))))
                          (slime-sprof-node-children slime-sprof--root))))
        (while (and todo (< count slime-sprof-search-reveal-limit))
          (let* ((item (pop todo)) (node (car item)) (key (cdr item)))
            (when (slime-sprof--flag flags (slime-sprof-node-func node))
              (setq count (1+ count))
              (push key matches)
              (let ((ancestor (cdr key)))
                (while ancestor
                  (puthash ancestor t slime-sprof--expanded)
                  (setq ancestor (cdr ancestor)))))
            (dolist (child (reverse (slime-sprof-node-children node)))
              (push (cons child (cons (slime-sprof-node-func child) key))
                    todo))))))
    (nreverse matches)))


(defun slime-sprof--tree-render ()
  "Redisplay the tree, keeping point on the same node if possible."
  (let* ((inhibit-read-only t)
         (old-key (slime-sprof--tree-key-at-point))
         (old-line (line-number-at-pos))
         (old-column (current-column))
         (profile (slime-sprof--profile))
         (root slime-sprof--root)
         (total (slime-sprof-node-total root))
         (show-self (not (eq slime-sprof--view 'callers)))
         (flags (slime-sprof--search-flags))
         (stripe (slime-sprof--stripe-face))
         (columns (slime-sprof--tree-columns))
         (line 0)
         (todo (mapcar (lambda (child)
                         (list child 0 (list (slime-sprof-node-func child))))
                       (slime-sprof-node-children root))))
    (slime-sprof--setup-lines)
    (clrhash slime-sprof--positions)
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null todo)
      (insert "  No samples\n"))
    (while todo
      (let* ((item (pop todo))
             (node (nth 0 item))
             (depth (nth 1 item))
             (key (nth 2 item))
             (children (slime-sprof-node-children node))
             (expanded (and children (gethash key slime-sprof--expanded))))
        (puthash key (point) slime-sprof--positions)
        (slime-sprof--tree-insert-line profile node depth key expanded total
                                       show-self flags columns)
        (setq line (1+ line))
        (when (and stripe (cl-evenp line))
          (add-face-text-property (gethash key slime-sprof--positions) (point)
                                  stripe t))
        (when expanded
          (dolist (child (reverse children))
            (push (list child (1+ depth)
                        (cons (slime-sprof-node-func child) key))
                  todo)))))
    (let ((pos (and old-key (gethash old-key slime-sprof--positions))))
      (if pos
          (progn (goto-char pos) (move-to-column old-column))
        (goto-char (point-min))
        (forward-line (1- old-line))
        (slime-sprof--tree-goto-name)))))

(defun slime-sprof--tree-insert-line (profile node depth key expanded total
                                              show-self flags columns)
  (let* ((start (point))
         (f (slime-sprof-node-func node))
         (count (slime-sprof-node-total node))
         (match (and flags (slime-sprof--flag flags f)))
         (face (slime-sprof--name-face profile f)))
    (insert (propertize
             (format columns
                     count
                     (format "%5.1f%%" (slime-sprof--percent count total))
                     (if show-self (slime-sprof-node-self node) ""))
             'face 'slime-sprof-number-face)
            (if (< depth slime-sprof--tree-shift)
                (propertize "‹" 'face 'shadow)
              (make-string (* 2 (- depth slime-sprof--tree-shift)) ?\s))
            (cond ((null (slime-sprof-node-children node)) "  ")
                  (expanded "▾ ")
                  (t "▸ "))
            (propertize (slime-sprof--display-name profile f)
                        'face (if match
                                  (if face
                                      (list 'slime-sprof-match-face face)
                                    'slime-sprof-match-face)
                                face)
                        'mouse-face 'highlight
                        'help-echo "mouse-2: expand or collapse"
                        'slime-sprof-name t)
            "\n")
    (add-text-properties start (point)
                         (list 'slime-sprof-node node
                               'slime-sprof-key key
                               'slime-sprof-match match))))

(defun slime-sprof--tree-follow-point (&optional window)
  "Shift the tree so that the name of the node at point is in view.
Use the width of WINDOW, by default the selected one if it shows the
buffer.  See `slime-sprof--tree-shift'."
  (let ((key (slime-sprof--tree-key-at-point))
        (window (or window
                    (and (eq (window-buffer) (current-buffer))
                         (selected-window)))))
    (when (and key window)
      (let* ((depth (1- (length key)))
             (name (slime-sprof--display-name (slime-sprof--profile) (car key)))
             (width (- (window-body-width window)
                       (length (format (slime-sprof--tree-columns) "" "" ""))
                       4))
             (end (+ (* 2 (- depth slime-sprof--tree-shift)) (length name))))
        (when (or (< depth slime-sprof--tree-shift)
                  (> end width))
          ;; Put the node a third of the way into the tree's width.
          (let ((shift (max 0 (- depth (/ (max 0 (min (/ width 3)
                                                      (- width (length name))))
                                          2)))))
            (unless (= shift slime-sprof--tree-shift)
              (setq slime-sprof--tree-shift shift)
              (slime-sprof--tree-render)
              (slime-sprof--tree-goto-name))))))))

(defun slime-sprof--tree-goto-name ()
  "Move point to the function name on the current line."
  (let ((pos (next-single-property-change (line-beginning-position)
                                          'slime-sprof-name nil
                                          (line-end-position))))
    (goto-char pos)))

(defun slime-sprof--tree-goto-key (key)
  (let ((pos (gethash key slime-sprof--positions)))
    (when pos
      (goto-char pos)
      (slime-sprof--tree-goto-name))))

(defun slime-sprof-tree-redisplay ()
  "Redisplay the call tree."
  (interactive)
  (slime-sprof--tree-render))

(defun slime-sprof--tree-set-expanded (expanded)
  (let ((node (slime-sprof--tree-node-at-point))
        (key (slime-sprof--tree-key-at-point)))
    (when (and node (slime-sprof-node-children node))
      (if expanded
          (puthash key t slime-sprof--expanded)
        (remhash key slime-sprof--expanded))
      (slime-sprof--tree-render))))

(defun slime-sprof-tree-toggle ()
  "Expand or collapse the node at point."
  (interactive)
  (let ((key (slime-sprof--tree-key-at-point)))
    (when key
      (slime-sprof--tree-set-expanded
       (not (gethash key slime-sprof--expanded))))))

(defun slime-sprof-tree-mouse-toggle (event)
  "Expand or collapse the node clicked on."
  (interactive "e")
  (mouse-set-point event)
  (slime-sprof-tree-toggle))

(defun slime-sprof-tree-expand ()
  "Expand the node at point."
  (interactive)
  (slime-sprof--tree-set-expanded t))

(defun slime-sprof-tree-collapse ()
  "Collapse the node at point."
  (interactive)
  (slime-sprof--tree-set-expanded nil))

(defconst slime-sprof--expand-limit 10000
  "Most nodes that expanding a whole tree or subtree expands.")

(defun slime-sprof--tree-expand-below (items &optional limit)
  "Expand the nodes of ITEMS, (NODE . KEY) pairs, and their descendants.
With LIMIT, a sample count, expand only nodes with a child that has at
least LIMIT samples.  Expand at most `slime-sprof--expand-limit' nodes,
saying so if there were more."
  (let ((todo items) (count 0))
    (while (and todo (< count slime-sprof--expand-limit))
      (let* ((item (pop todo)) (node (car item)) (key (cdr item))
             (children (slime-sprof-node-children node)))
        (when (and children
                   (or (null limit)
                       (cl-some (lambda (child)
                                  (>= (slime-sprof-node-total child) limit))
                                children)))
          (setq count (1+ count))
          (puthash key t slime-sprof--expanded)
          (dolist (child children)
            (push (cons child (cons (slime-sprof-node-func child) key))
                  todo)))))
    (when todo
      (message "Expanded the first %d nodes" count))))

(defun slime-sprof-tree-expand-all ()
  "Expand the node at point and all its descendants."
  (interactive)
  (let ((node (slime-sprof--tree-node-at-point)))
    (when node
      (slime-sprof--tree-expand-below
       (list (cons node (slime-sprof--tree-key-at-point))))
      (slime-sprof--tree-render))))

(defvar-local slime-sprof--tree-cycle nil
  "The tree's state after the last \\[slime-sprof-tree-cycle-global].
One of `collapsed', `hot' or `all'.")

(defun slime-sprof-tree-cycle-global ()
  "Cycle the whole tree's visibility, as \\`S-TAB' does in Org mode.
Collapse it to the top-level nodes; then show its hot paths, expanding
every node with a child that has at least 1% of the samples; then
expand all of it.  Point stays on its node, or else moves to the
nearest of its callers still shown."
  (interactive)
  (let* ((key (slime-sprof--tree-key-at-point))
         (state (if (eq last-command this-command)
                    (pcase slime-sprof--tree-cycle
                      (`collapsed 'hot)
                      (`hot 'all)
                      (_ 'collapsed))
                  'collapsed))
         (root slime-sprof--root)
         (top (mapcar (lambda (child)
                        (cons child (list (slime-sprof-node-func child))))
                      (slime-sprof-node-children root))))
    (clrhash slime-sprof--expanded)
    (pcase state
      (`hot (slime-sprof--tree-expand-below
             top (* 0.01 (slime-sprof-node-total root))))
      (`all (slime-sprof--tree-expand-below top)))
    (setq slime-sprof--tree-cycle state)
    ;; Move to the node at point or its nearest shown caller.
    (when key
      (let ((shown key))
        (let ((ancestor (cdr key)))
          (while ancestor
            (unless (gethash ancestor slime-sprof--expanded)
              (setq shown ancestor))
            (setq ancestor (cdr ancestor))))
        (slime-sprof--tree-render)
        (slime-sprof--tree-goto-key shown)))
    (unless key
      (slime-sprof--tree-render))
    (message "%s" (pcase state
                    (`collapsed "Collapsed")
                    (`hot "Hot paths (callees with 1% or more)")
                    (`all "Expanded all")))))

(defun slime-sprof-tree-parent ()
  "Move to the caller of the node at point."
  (interactive)
  (let ((key (slime-sprof--tree-key-at-point)))
    (when (cdr key)
      (slime-sprof--tree-goto-key (cdr key)))))

(defun slime-sprof-tree-expand-or-next ()
  "Expand the node at point, or if it is expanded, move to its first child."
  (interactive)
  (let ((node (slime-sprof--tree-node-at-point))
        (key (slime-sprof--tree-key-at-point)))
    (cond ((null node) (forward-line 1) (slime-sprof--tree-goto-name))
          ((null (slime-sprof-node-children node)))
          ((gethash key slime-sprof--expanded)
           (forward-line 1)
           (slime-sprof--tree-goto-name))
          (t (slime-sprof-tree-expand)))))

(defun slime-sprof-tree-collapse-or-parent ()
  "Collapse the node at point, or if it is collapsed, move to its caller."
  (interactive)
  (let ((node (slime-sprof--tree-node-at-point))
        (key (slime-sprof--tree-key-at-point)))
    (if (and node (slime-sprof-node-children node)
             (gethash key slime-sprof--expanded))
        (slime-sprof-tree-collapse)
      (slime-sprof-tree-parent))))

(defun slime-sprof-tree-toggle-inverted ()
  "Invert the call tree, or turn it back to top-down."
  (interactive)
  (unless (eq slime-sprof--view 'tree)
    (user-error "Only the main call tree can be inverted"))
  (let ((state (slime-sprof--state)))
    (setf (slime-sprof-state-inverted state)
          (not (slime-sprof-state-inverted state)))
    (clrhash slime-sprof--expanded)
    (slime-sprof--tree-refresh)))

(defun slime-sprof-next-match ()
  "Move to the next function that matches the search."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'slime-sprof-match)
      (setq pos (or (next-single-property-change pos 'slime-sprof-match)
                    (point-max))))
    (setq pos (text-property-any pos (point-max) 'slime-sprof-match t))
    (if pos
        (progn (goto-char pos) (slime-sprof--tree-goto-name))
      (message "No more matches"))))

(defun slime-sprof-previous-match ()
  "Move to the previous function that matches the search."
  (interactive)
  (let ((pos (line-beginning-position))
        (found nil))
    (while (and (not found) (> pos (point-min)))
      (setq pos (previous-single-property-change pos 'slime-sprof-match nil
                                                 (point-min)))
      (when (get-text-property pos 'slime-sprof-match)
        (setq found pos)))
    (if found
        (progn (goto-char found) (slime-sprof--tree-goto-name))
      (message "No previous match"))))

(defun slime-sprof-call-tree (&optional reload)
  "Show the call tree of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first."
  (interactive "P")
  (slime-sprof--call-with-profile
   reload (lambda (state) (slime-sprof--show 'tree state))))

;;;;; Flame graph view

(defun slime-sprof--flamegraph-available-p ()
  "Whether flame graphs can be drawn, loading lib/slime-flamegraph.el."
  (and slime-sprof-use-flamegraph
       (>= emacs-major-version 30)
       (require 'slime-flamegraph "lib/slime-flamegraph" t)
       t))

(defvar slime-sprof-flamegraph-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slime-sprof-view-common-map)
    ;; `slime-flamegraph-mode' has `r' for this, which is a transform
    ;; here.
    (define-key map "[" 'slime-flamegraph-back)
    (define-key map "]" 'slime-flamegraph-forward)
    (define-key map "^" 'slime-flamegraph-zoom-out)
    (define-key map "o" 'slime-sprof-flame-graph-toggle-orientation)
    map)
  "Keymap of `slime-sprof-flamegraph-mode'.
It adds the keys shared by the profile views to flame graphs and stack
charts, overriding some of `slime-flamegraph-mode''s.")

(define-minor-mode slime-sprof-flamegraph-mode
  "Minor mode for the flame graphs and stack charts of the profile views.
The keys of the other views apply, transforms included.  To zoom,
\\`RET' or \\`mouse-1' zooms into a frame, \\`u' or \\`^' zooms out, \\`t' resets
the zoom, and \\`[' (or \\`l') and \\`]' go back and forward through
zooms.  \\`n' and \\`p' move between frames.

\\{slime-sprof-flamegraph-mode-map}"
  :lighter " slprof"
  :keymap slime-sprof-flamegraph-mode-map)

(defun slime-sprof--calltree-function (node)
  "Return the function id of NODE, a `profiler-calltree' node."
  (slime-sprof--entry-function (profiler-calltree-entry node)))

(defun slime-sprof--entry-function (entry)
  "Return the function id of ENTRY, the name of a `profiler-calltree' node.
`slime-sprof--calltree' records it in a text property, as the names
shown may not be the functions' own."
  (or (get-text-property 0 'slime-sprof-function entry)
      (gethash entry (slime-sprof-profile-names (slime-sprof--profile)))))

(defun slime-sprof--calltree (root)
  "Convert the call tree ROOT into a `profiler-calltree', for flame graphs."
  (require 'profiler)
  (let* ((profile (slime-sprof--profile))
         (top (profiler-make-calltree))
         (todo (list (cons root top))))
    (while todo
      (let* ((item (pop todo)) (node (car item)) (calltree (cdr item))
             (children '()))
        (dolist (child (slime-sprof-node-children node))
          (let ((c (profiler-make-calltree
                    :entry (let ((f (slime-sprof-node-func child)))
                             (propertize (slime-sprof--display-name profile f)
                                         'slime-sprof-function f))
                    :count (slime-sprof-node-total child)
                    :parent calltree)))
            (push c children)
            (push (cons child c) todo)))
        (setf (profiler-calltree-children calltree) (nreverse children))))
    top))

(defun slime-sprof--hash-color (name low high)
  "Return a color for NAME, with each channel between LOW and HIGH.
LOW and HIGH are lists of red, green and blue values."
  (let ((h (abs (sxhash name))))
    (apply #'format "#%02x%02x%02x"
           (cl-mapcar (lambda (lo hi)
                        (prog1 (+ lo (% h (1+ (- hi lo))))
                          (setq h (/ h 7))))
                      low high))))

(defun slime-sprof--flamegraph-color-function ()
  "Return a `slime-flamegraph-color-function' for the profile views.
Foreign and assembly frames are purple, as in the Firefox Profiler, and
frames that do not match the search, if any, are grey."
  (let ((profile (slime-sprof--profile))
        (flags (slime-sprof--search-flags)))
    (lambda (_node name)
      (let ((f (slime-sprof--entry-function name)))
        (cond ((null f) nil)
              ((and flags (not (slime-sprof--flag flags f)))
               "#d0d0d0")
              ((memq (slime-sprof--function-kind profile f)
                     '(:foreign :assembly))
               (slime-sprof--hash-color name '(170 140 225) '(200 175 255)))
              ((eq (slime-sprof--function-kind profile f) :package)
               (slime-sprof--hash-color name '(120 190 230) '(160 220 255)))
              ((eq (slime-sprof--function-kind profile f) :unknown)
               "#b8b8b8"))))))

(defun slime-sprof--flamegraph-refresh ()
  "Rebuild and redraw the flame graph or stack chart in the current buffer."
  (let* ((state (slime-sprof--state))
         (selected (slime-sprof-state-selected state))
         (view slime-sprof--view)
         (profile (slime-sprof--profile))
         (root (pcase view
                 (`flamegraph (slime-sprof--build-tree
                               (slime-sprof--samples state)))
                 (`stack-chart (slime-sprof--stack-chart-tree
                                (slime-sprof--timeline state)))
                 (`callers (if selected
                               (slime-sprof--callers-tree
                                (slime-sprof--samples state) selected)
                             (slime-sprof--make-node nil nil)))
                 (`callees (if selected
                               (slime-sprof--callees-tree
                                (slime-sprof--samples state) selected)
                             (slime-sprof--make-node nil nil)))))
         (selected-name (and selected
                             (slime-sprof--display-name profile selected)))
         (window (get-buffer-window (current-buffer)))
         ;; Leave room for what slime-flamegraph adds to the title.
         (width (and window (- (window-total-width window) 36))))
    (slime-flamegraph-show
     (slime-sprof--calltree root)
     :buffer (current-buffer)
     :display nil
     :sort (not (eq view 'stack-chart))
     :title (pcase view
              (`flamegraph
               (concat (slime-sprof--header-menu "Flame graph" 'view) " · "
                       (slime-sprof--breadcrumbs
                        state (and width (- width 14)))))
              (`stack-chart
               (concat (slime-sprof--header-menu "Stack chart" 'view) " · "
                       (slime-sprof--breadcrumbs
                        state (and width (- width 14))
                        (slime-sprof--timeline-thread state))))
              (`callers (format "Callers of %s" selected-name))
              (`callees (format "Callees of %s" selected-name)))
     :orientation (pcase view
                    (`callers 'bottom-up)
                    (`flamegraph slime-sprof-flame-graph-orientation)
                    (_ 'top-down))
     :color-function (slime-sprof--flamegraph-color-function)
     :describe-function
     (lambda (node)
       (slime-sprof-describe-function (slime-sprof--calltree-function node)))
     :find-source-function
     (lambda (node)
       (slime-sprof--show-source (slime-sprof--calltree-function node))))
    ;; The first `slime-flamegraph-show' in a buffer sets its major mode,
    ;; killing local variables.
    (setq slime-sprof--view view
          slime-buffer-connection (slime-sprof-state-connection state))
    (slime-sprof-flamegraph-mode 1)
    (when (eq slime-flamegraph-orientation 'bottom-up)
      (let ((window (get-buffer-window (current-buffer))))
        (when window
          (with-selected-window window
            (recenter -1)))))))

(defun slime-sprof-flame-graph-toggle-orientation ()
  "Draw the flame graph top-down or bottom-up.
See `slime-sprof-flame-graph-orientation'."
  (interactive)
  (setq slime-sprof-flame-graph-orientation
        (if (eq slime-sprof-flame-graph-orientation 'bottom-up)
            'top-down
          'bottom-up))
  (message "Flame graph drawn %s" slime-sprof-flame-graph-orientation)
  (dolist (buffer (slime-sprof--buffers))
    (when (eq (buffer-local-value 'slime-sprof--view buffer) 'flamegraph)
      (with-current-buffer buffer
        (slime-sprof--flamegraph-refresh)))))

(defun slime-sprof-flame-graph (&optional reload)
  "Show the flame graph of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  This needs Emacs 30.1 or later."
  (interactive "P")
  (unless (slime-sprof--flamegraph-available-p)
    (user-error "The flame graph needs Emacs 30.1 or later"))
  (slime-sprof--call-with-profile
   reload (lambda (state) (slime-sprof--show 'flamegraph state))))

;;;;; Stack chart view

(defun slime-sprof-stack-chart (&optional reload)
  "Show the stack chart of the last profile, as in the Firefox Profiler.
The stack chart is a timeline of one thread: each box is a call, as wide
as the samples it lasted, under its caller.  It shows the selected
thread (see `slime-sprof-select-thread'), or else the one with the most
samples.  The x-axis counts samples, not time.

The stack chart needs to know when each sample was taken, which SBCL's
sb-sprof records only if profiling started with :record-timing, as
`slime-sprof-start' does if it supports that.

Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  This needs Emacs 30.1 or later."
  (interactive "P")
  (unless (slime-sprof--flamegraph-available-p)
    (user-error "The stack chart needs Emacs 30.1 or later"))
  (slime-sprof--call-with-profile
   reload
   (lambda (state)
     (unless (slime-sprof-profile-timeline (slime-sprof-state-profile state))
       (user-error "%s" (substitute-command-keys "\
The stack chart needs to know when samples were taken: profile with \
\\[slime-sprof-start] (or sb-sprof's :record-timing), in a Lisp that \
supports it")))
     (slime-sprof--show 'stack-chart state))))

;;;;; Function descriptions

(defvar slime-sprof--describe-origin nil
  "The window of the profile view from which a function was last described.")

(defun slime-sprof--describe-callers-callees (f)
  "Leave the description of F for its callers and callees.
Quit the help window, and show them from the profile view
that the description came from, as \\[slime-sprof-callers-and-callees] would there."
  (let* ((state (slime-sprof--state))
         (help (get-buffer-window (help-buffer)))
         (ours (lambda (window)
                 (and (window-live-p window)
                      (buffer-local-value 'slime-sprof--view
                                          (window-buffer window))
                      (eq (buffer-local-value 'slime-sprof--state
                                              (window-buffer window))
                          state)))))
    (when help
      (quit-window nil help))
    (let ((window (if (funcall ours slime-sprof--describe-origin)
                      slime-sprof--describe-origin
                    (cl-find-if ours (window-list)))))
      (if window
          (select-window window)
        (pop-to-buffer (slime-sprof--state-buffer state)))
      (with-current-buffer (window-buffer)
        (slime-sprof--show-callers-callees f)))))

(defun slime-sprof-describe-function (f)
  "Describe function F of the profile: where it is and what it costs.
Interactively, describe the function at point."
  (interactive (list (slime-sprof--function-at-point)))
  ;; Links in the description describe other functions from the help
  ;; window: remember the profile view they all came from.
  (when slime-sprof--view
    (setq slime-sprof--describe-origin (selected-window)))
  (let* ((state (slime-sprof--state))
         (profile (slime-sprof-state-profile state))
         (samples (slime-sprof--samples state))
         (grand-total (slime-sprof--samples-total samples))
         (table (slime-sprof--function-table
                 samples (length (slime-sprof-profile-functions profile))))
         (self (aref (car table) f))
         (total (aref (cdr table) f)))
    (cl-flet ((top (tree)
                ;; The top-level node of TREE is F itself.
                (cl-loop for child in (let ((node (car (slime-sprof-node-children
                                                        tree))))
                                        (and node
                                             (slime-sprof-node-children node)))
                         repeat 10
                         do (insert (format "  %9d %6.1f%%  "
                                            (slime-sprof-node-total child)
                                            (slime-sprof--percent
                                             (slime-sprof-node-total child)
                                             (max 1 total))))
                            (insert-text-button
                             (slime-sprof--display-name
                              profile (slime-sprof-node-func child))
                             'action (let ((g (slime-sprof-node-func child)))
                                       (lambda (_)
                                         (slime-sprof-describe-function g)))
                             'follow-link t)
                            (insert "\n"))))
      (with-help-window (help-buffer)
        (with-current-buffer standard-output
          (insert (propertize (slime-sprof--display-name profile f)
                              'face 'bold)
                  "\n\n")
          (insert (format "Package: %s\nKind:    %s\n\n"
                          (or (slime-sprof--function-package profile f) "none")
                          (substring (symbol-name
                                      (slime-sprof--function-kind profile f))
                                     1)))
          (insert (format "Total: %d samples (%.1f%%)\nSelf:  %d samples (%.1f%%)\n"
                          total (slime-sprof--percent total grand-total)
                          self (slime-sprof--percent self grand-total)))
          (when (slime-sprof-state-transforms state)
            (insert "\nThese counts are after the transforms: "
                    (slime-sprof--breadcrumbs state) "\n"))
          (insert "\nCallers, as a share of its total samples:\n")
          (top (slime-sprof--callers-tree samples f))
          (insert "\nCallees:\n")
          (top (slime-sprof--callees-tree samples f))
          (insert "\n")
          (insert-text-button "Callers and callees"
                              'action (lambda (_) (slime-sprof--describe-callers-callees f))
                              'follow-link t)
          (insert "   ")
          (insert-text-button "Source"
                              'action (lambda (_) (slime-sprof--show-source f))
                              'follow-link t)
          (insert "\n")))
      ;; Its buttons need the profile.
      (with-current-buffer (help-buffer)
        (setq slime-sprof--state state)))))

;;;;; Function list view

(defvar-local slime-sprof--table-sort 'self
  "Column the function table is sorted by: `self', `total' or `name'.")

(defvar slime-sprof-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'slime-sprof-table-select)
    (define-key map (kbd "SPC") 'slime-sprof-table-select)
    (define-key map [mouse-2] 'slime-sprof-table-mouse-select)
    (define-key map "o" 'slime-sprof-table-cycle-sort)
    (define-key map (kbd "TAB") 'next-line)
    (define-key map [backtab] 'previous-line)
    (define-key map "g" 'slime-sprof-table-redisplay)
    map))

(define-derived-mode slime-sprof-table-mode slime-sprof-view-mode
  "slprof-functions"
  "Mode for the function list, as in speedscope's sandwich view.

Each line shows a function's self samples, where it was the innermost
frame, and its total samples, with it anywhere on the stack.
\\[slime-sprof-table-select] shows a function's callers above its callees, all calls
merged, and \\[slime-sprof-function-list] removes them.  In Emacs 30.1 or later, these are flame graphs,
or call trees after \\[slime-sprof-toggle-callers-callees-graphs]; in either, \\[slime-sprof-callers-and-callees] selects the function at
point in turn.

The transforms of the call tree apply to the function at point too.

\\{slime-sprof-table-mode-map}")

(defun slime-sprof--table-columns ()
  "Return the format of the function table's columns: self, %, total, %."
  (let ((w (slime-sprof--count-width)))
    (format "%%%ds %%6s %%%ds %%6s  " w w)))

(defun slime-sprof--table-refresh ()
  "Redisplay the function table, keeping point on the same function."
  (let* ((inhibit-read-only t)
         (state (slime-sprof--state))
         (profile (slime-sprof-state-profile state))
         (samples (slime-sprof--samples state))
         (grand-total (slime-sprof--samples-total samples))
         (nfunctions (length (slime-sprof-profile-functions profile)))
         (table (slime-sprof--function-table samples nfunctions))
         (self (car table))
         (total (cdr table))
         (flags (slime-sprof--search-flags))
         (selected (slime-sprof-state-selected state))
         (stripe (slime-sprof--stripe-face))
         (columns (slime-sprof--table-columns))
         (old-function (get-text-property (point) 'slime-sprof-function))
         (old-line (line-number-at-pos))
         (ids '()))
    (dotimes (f nfunctions)
      (when (and (> (aref total f) 0)
                 (or (null flags) (slime-sprof--flag flags f)))
        (push f ids)))
    (setq ids
          (sort ids
                (pcase slime-sprof--table-sort
                  (`self (lambda (a b)
                           (or (> (aref self a) (aref self b))
                               (and (= (aref self a) (aref self b))
                                    (> (aref total a) (aref total b))))))
                  (`total (lambda (a b) (> (aref total a) (aref total b))))
                  (`name (lambda (a b)
                           (string< (slime-sprof--function-name profile a)
                                    (slime-sprof--function-name profile b)))))))
    (erase-buffer)
    ;; The column titles are in the header line.
    (when (null ids)
      (insert "  No samples\n"))
    (slime-sprof--setup-lines)
    (cl-loop
     for f in ids
     for line from 1
     do
      (let ((start (point))
            (face (slime-sprof--name-face profile f)))
        (insert (propertize
                 (format columns
                         (aref self f)
                         (format "%5.1f%%" (slime-sprof--percent (aref self f)
                                                                 grand-total))
                         (aref total f)
                         (format "%5.1f%%" (slime-sprof--percent (aref total f)
                                                                 grand-total)))
                 'face 'slime-sprof-number-face)
                (propertize (slime-sprof--display-name profile f)
                            'face face
                            'mouse-face 'highlight
                            'help-echo "mouse-2: show callers and callees")
                "\n")
        (add-text-properties start (point) (list 'slime-sprof-function f))
        (when (and stripe (cl-evenp line))
          (add-face-text-property start (point) stripe t))
        (when (eql f selected)
          (let ((overlay (make-overlay start (point))))
            (overlay-put overlay 'face 'slime-sprof-selected-face)
            (overlay-put overlay 'evaporate t)))))
    (let ((pos (and old-function
                    (text-property-any (point-min) (point-max)
                                       'slime-sprof-function old-function))))
      (goto-char (point-min))
      (if pos
          (goto-char pos)
        (forward-line (1- old-line))))))

(defun slime-sprof--show-point ()
  "Show point in the current buffer's windows, in the middle."
  (when (bound-and-true-p hl-line-mode)
    (hl-line-highlight))
  (let ((pos (point)))
    (dolist (window (get-buffer-window-list nil nil t))
      (with-selected-window window
        (goto-char pos)
        (recenter)))))

(defun slime-sprof--table-goto-function (f)
  "Go to function F's line in the function table, if it has one."
  (let ((pos (text-property-any (point-min) (point-max)
                                'slime-sprof-function f)))
    (when pos
      (goto-char pos)
      (slime-sprof--show-point))))

(defun slime-sprof-table-redisplay ()
  "Redisplay the function table."
  (interactive)
  (slime-sprof--table-refresh))

(defun slime-sprof-table-cycle-sort ()
  "Sort the function table by the next column."
  (interactive)
  (setq slime-sprof--table-sort
        (pcase slime-sprof--table-sort
          (`self 'total) (`total 'name) (_ 'self)))
  (message "Sorted by %s" slime-sprof--table-sort)
  (slime-sprof--table-refresh))

(defun slime-sprof-table-select ()
  "Show the callers and callees of the function at point."
  (interactive)
  (slime-sprof--show-callers-callees (slime-sprof--function-at-point)))

(defun slime-sprof-table-mouse-select (event)
  "Show the callers and callees of the function clicked on."
  (interactive "e")
  (mouse-set-point event)
  (slime-sprof-table-select))

(defvar slime-sprof--side-trees nil
  "Whether to show callers and callees as call trees, not flame graphs.")

(defun slime-sprof--callers-callees-buffers (state)
  "Return STATE's buffers for a function's callers and callees.
They are (TABLE CALLERS CALLEES).
TABLE is STATE's main buffer, which this makes show the function table."
  (let ((table (slime-sprof--state-buffer state)))
    (with-current-buffer table
      (slime-sprof--set-view 'table))
    (cons table
          (mapcar (lambda (part)
                    (let ((buffer (slime-sprof--state-buffer state part)))
                      (with-current-buffer buffer
                        (setq slime-sprof--view part))
                      buffer))
                  '(callers callees)))))

(defun slime-sprof--callers-callees-layout (table callers callees)
  "Show the TABLE buffer next to the CALLERS buffer above CALLEES.
Use the selected window for TABLE, splitting it as needed, unless the
three are already displayed.  Return TABLE's window."
  (let ((table-window (get-buffer-window table)))
    (unless (and table-window
                 (get-buffer-window callers)
                 (get-buffer-window callees))
      (setq table-window (selected-window))
      (dolist (buffer (list callers callees))
        (let ((window (get-buffer-window buffer)))
          (when (and window (not (eq window table-window)))
            (delete-window window))))
      (switch-to-buffer table)
      (condition-case nil
          (let* ((side (if (>= (window-total-width table-window) 160)
                           'right
                         'below))
                 (graphs (split-window table-window nil side))
                 (below (split-window graphs nil 'below)))
            (set-window-buffer graphs callers)
            (set-window-buffer below callees))
        (error
         (display-buffer callers)
         (display-buffer callees))))
    table-window))

(defun slime-sprof--show-callers-callees (f)
  "Show the callers and callees of function F beside the function list.
From the callers or callees, or another view of the profile, use the
main buffer's window."
  (when f
    (let* ((state (slime-sprof--state))
           (main (get-buffer-window (slime-sprof--state-buffer state))))
      (setf (slime-sprof-state-selected state) f)
      (when (and main (eq slime-sprof--state state)
                 (memq slime-sprof--view '(callers callees)))
        (select-window main)))
    (cl-destructuring-bind (table callers callees)
        (slime-sprof--callers-callees-buffers (slime-sprof--state))
      (let ((window (slime-sprof--callers-callees-layout table callers callees)))
        (dolist (buffer (list table callers callees))
          (with-current-buffer buffer
            (slime-sprof--refresh)))
        (with-current-buffer table
          (let ((pos (text-property-any (point-min) (point-max)
                                        'slime-sprof-function f)))
            (when pos
              (goto-char pos)
              (set-window-point window pos))))))))

(defun slime-sprof--side-graphs-p ()
  "Whether callers and callees are shown as flame graphs."
  (and (not slime-sprof--side-trees)
       (slime-sprof--flamegraph-available-p)))

(defvar-local slime-sprof--side-shown nil
  "The function whose callers or callees the buffer's tree shows.")

(defun slime-sprof--side-refresh ()
  "Redisplay the callers or callees in the current buffer.
Draw them as `slime-sprof--side-graphs-p' says, changing the
buffer's mode if needed.  A tree of another function, or one replacing
a flame graph, starts at its first line."
  (let ((view slime-sprof--view)
        (selected (slime-sprof-state-selected (slime-sprof--state))))
    (if (slime-sprof--side-graphs-p)
        (slime-sprof--flamegraph-refresh)
      (unless (derived-mode-p 'slime-sprof-tree-mode)
        (slime-sprof-tree-mode)
        (setq slime-sprof--view view
              slime-buffer-connection (slime-sprof-state-connection
                                       (slime-sprof--state))))
      (unless (eq selected slime-sprof--side-shown)
        (goto-char (point-min)))
      (slime-sprof--tree-refresh)
      (unless (eq selected slime-sprof--side-shown)
        (setq slime-sprof--side-shown selected)
        (goto-char (point-min))
        (when (get-text-property (point) 'slime-sprof-key)
          (slime-sprof--tree-goto-name)
          ;; Undo the shift to the hot path's end that refreshing made.
          (let ((window (get-buffer-window nil t)))
            (when window
              (slime-sprof--tree-follow-point window))))
        (dolist (window (get-buffer-window-list nil nil t))
          (set-window-start window (point-min))
          (set-window-point window (point)))))))

(defun slime-sprof-toggle-callers-callees-graphs ()
  "Show the callers and callees of functions as trees or flame graphs."
  (interactive)
  (when (and slime-sprof--side-trees
             (not (slime-sprof--flamegraph-available-p)))
    (user-error "Flame graphs need Emacs 30.1 or later"))
  (setq slime-sprof--side-trees (not slime-sprof--side-trees))
  (message "Callers and callees are shown as %s"
           (if slime-sprof--side-trees "call trees" "flame graphs"))
  (dolist (state (delete-dups
                  (mapcar (lambda (buffer)
                            (buffer-local-value 'slime-sprof--state buffer))
                          (slime-sprof--buffers))))
    (let ((selected (slime-sprof-state-selected state))
          (table (get-buffer (slime-sprof--buffer-name state)))
          (callers (get-buffer (slime-sprof--buffer-name state 'callers))))
      (when (and selected table callers (get-buffer-window table))
        (with-selected-window (get-buffer-window table)
          (with-current-buffer table
            (slime-sprof--show-callers-callees selected)))))))

(defun slime-sprof-callers-and-callees ()
  "Show the callers and callees of the function at point, or hide them.
They appear beside the function list.  Hide them if they are already
those of the function at point, or if there is none there."
  (interactive)
  (let* ((state (slime-sprof--state))
         (shown (and (get-buffer (slime-sprof--buffer-name state 'callers))
                     (slime-sprof-state-selected state)))
         (f (plist-get (slime-sprof--context) :function)))
    (if (and shown (or (null f) (eql f shown)))
        (progn
          (setf (slime-sprof-state-selected state) nil)
          (slime-sprof--show 'table state))
      (slime-sprof--show-callers-callees (slime-sprof--function-at-point)))))

(defun slime-sprof-function-list (&optional reload)
  "Show the functions of the last profile, with their self and total samples.
\\<slime-sprof-table-mode-map>\\[slime-sprof-table-select] there shows a function's callers and callees, and this
command removes them.  From another view, go to the function at point.

Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first."
  (interactive "P")
  (let ((f (and slime-sprof--view slime-sprof--state (not reload)
                (let ((context (slime-sprof--context)))
                  ;; Graphs start with point on the outermost frame.
                  (unless (equal (length (plist-get context :path)) 1)
                    (plist-get context :function))))))
    (slime-sprof--call-with-profile
     reload
     (lambda (state)
       (setf (slime-sprof-state-selected state) nil)
       (with-current-buffer (slime-sprof--show 'table state)
         (when f
           (slime-sprof--table-goto-function f)))))))

;;;;; Menu bar

(defun slime-sprof--toggle-option (symbol)
  "Toggle the boolean option SYMBOL, redisplaying the profile views."
  (slime-sprof--set-and-refresh symbol (not (symbol-value symbol)))
  (message "%s %s" symbol (if (symbol-value symbol) "on" "off")))

(defun slime-sprof-toggle-downcase-names ()
  "Toggle `slime-sprof-downcase-names'."
  (interactive)
  (slime-sprof--toggle-option 'slime-sprof-downcase-names))

(defun slime-sprof-toggle-highlight-line ()
  "Toggle `slime-sprof-highlight-line'."
  (interactive)
  (slime-sprof--toggle-option 'slime-sprof-highlight-line))

(defun slime-sprof-toggle-stripes ()
  "Toggle `slime-sprof-stripes'."
  (interactive)
  (slime-sprof--toggle-option 'slime-sprof-stripes))

(defun slime-sprof--menu-transforms-p ()
  (and slime-sprof--state (slime-sprof-state-transforms slime-sprof--state) t))

(easy-menu-define slime-sprof-view-menu
  (list slime-sprof-view-mode-map slime-sprof-flamegraph-mode-map)
  "Menu of the profile views."
  '("Profile"
    ["Call tree" slime-sprof-call-tree]
    ["Flame graph" slime-sprof-flame-graph
     :active (slime-sprof--flamegraph-available-p)]
    ["Function list" slime-sprof-function-list]
    ["Stack chart" slime-sprof-stack-chart
     :active (slime-sprof--flamegraph-available-p)]
    "--"
    ("Transform"
     ["Focus on function" slime-sprof-focus-function]
     ["Focus on call node" slime-sprof-focus-subtree]
     ["Merge function" slime-sprof-merge-function]
     ["Merge call node" slime-sprof-merge-call-node]
     ["Drop samples with function" slime-sprof-drop-function]
     ["Collapse function's subtree" slime-sprof-collapse-function-subtree]
     ["Collapse recursion" slime-sprof-collapse-recursion]
     ["Collapse direct recursion" slime-sprof-collapse-direct-recursion]
     ["Collapse package" slime-sprof-collapse-package])
    ["Undo last transform" slime-sprof-pop-transform
     :active (slime-sprof--menu-transforms-p)]
    ["Go back to a step..." slime-sprof-pop-to-transform
     :active (slime-sprof--menu-transforms-p)]
    "--"
    ["Filter stacks..." slime-sprof-filter]
    ["Search..." slime-sprof-search]
    ["Thread..." slime-sprof-select-thread]
    ["Hide Swank frames" slime-sprof-toggle-swank-frames
     :style toggle
     :selected (and slime-sprof--state
                    (slime-sprof-state-hide-swank slime-sprof--state))]
    "--"
    ["Describe function" slime-sprof-describe-function]
    ["Callers and callees" slime-sprof-callers-and-callees]
    ["Source" slime-sprof-view-source]
    ["Disassemble" slime-sprof-disassemble]
    ["Copy name" slime-sprof-copy-function-name]
    "--"
    ("Call tree"
     :visible (derived-mode-p 'slime-sprof-tree-mode)
     ["Expand or collapse" slime-sprof-tree-toggle]
     ["Expand all below" slime-sprof-tree-expand-all]
     ["Collapse, hot paths, expand all" slime-sprof-tree-cycle-global]
     ["Go to caller" slime-sprof-tree-parent]
     ["Inverted" slime-sprof-tree-toggle-inverted
      :style toggle
      :active (eq slime-sprof--view 'tree)
      :selected (and slime-sprof--state
                     (slime-sprof-state-inverted slime-sprof--state))]
     ["Next match" slime-sprof-next-match]
     ["Previous match" slime-sprof-previous-match])
    ("Function list"
     :visible (derived-mode-p 'slime-sprof-table-mode)
     ["Callers and callees" slime-sprof-table-select]
     ["Sort by next column" slime-sprof-table-cycle-sort])
    ("Flame graph"
     :visible (bound-and-true-p slime-sprof-flamegraph-mode)
     ["Zoom into frame" slime-flamegraph-zoom]
     ["Zoom out" slime-flamegraph-zoom-out]
     ["Reset zoom" slime-flamegraph-zoom-reset]
     ["Back" slime-flamegraph-back]
     ["Forward" slime-flamegraph-forward])
    ("Display"
     ["Flame graph bottom-up" slime-sprof-flame-graph-toggle-orientation
      :style toggle
      :selected (eq slime-sprof-flame-graph-orientation 'bottom-up)]
     ["Callers and callees as flame graphs" slime-sprof-toggle-callers-callees-graphs
      :style toggle
      :active (slime-sprof--flamegraph-available-p)
      :selected (slime-sprof--side-graphs-p)]
     ["Lower-case names" slime-sprof-toggle-downcase-names
      :style toggle :selected slime-sprof-downcase-names]
     ["Highlight line" slime-sprof-toggle-highlight-line
      :style toggle :selected slime-sprof-highlight-line]
     ["Stripes" slime-sprof-toggle-stripes
      :style toggle :selected slime-sprof-stripes]
     "--"
     ["Customize..." (customize-group 'slime-sprof)])
    "--"
    ["Fetch again" slime-sprof-reload]
    ["Export..." slime-sprof-export]
    ["Open in Firefox Profiler" slime-sprof-firefox-profiler]
    ["Load..." slime-sprof-load-profile]
    ["All commands..." slime-sprof-menu]
    "--"
    ["Quit" slime-sprof-quit]))

;;;;; Export and import

(defun slime-sprof--profile-data (profile)
  "Return PROFILE as the plist that `swank-fancy-sprof:get-profile' returns."
  (let ((stack-ids (make-hash-table :test 'equal))
        (stacks '()))
    (cl-flet ((stack-id (stack)
                (let ((prefix nil))
                  (cl-loop for f across stack
                           for key = (cons prefix f)
                           do (setq prefix
                                    (or (gethash key stack-ids)
                                        (progn
                                          (push (list f prefix) stacks)
                                          (puthash key (hash-table-count
                                                        stack-ids)
                                                   stack-ids)))))
                  prefix)))
      (let ((samples (cl-loop for sample across (slime-sprof-profile-samples
                                                 profile)
                              collect (list (stack-id (aref sample 0))
                                            (aref sample 1) (aref sample 2))))
            (timeline (cl-loop for sample
                               across (or (slime-sprof-profile-timeline profile)
                                          [])
                               collect (list (stack-id (aref sample 0))
                                             (aref sample 1) (aref sample 2)))))
        (list :mode (slime-sprof-profile-mode profile)
              :interval (slime-sprof-profile-interval profile)
              :threads (append (slime-sprof-profile-threads profile) nil)
              :functions (append (slime-sprof-profile-functions profile) nil)
              :stacks (nreverse stacks)
              :samples samples
              :timeline timeline
              :locations (append (slime-sprof-profile-locations profile) nil)
              :wall-times (append (slime-sprof-profile-wall-times profile) nil)
              :cpu-times (append (slime-sprof-profile-cpu-times profile) nil)
              :start-time (slime-sprof-profile-start-time profile)
              :implementation (slime-sprof-profile-implementation profile))))))

(defun slime-sprof--report (state &optional limit min-percent)
  "Return a human readable report of what STATE's views show.
It lists the LIMIT functions with the most self samples, and the call
tree's nodes with at least MIN-PERCENT of the samples."
  (let* ((limit (or limit 30))
         (min-percent (or min-percent 1.0))
         (profile (slime-sprof-state-profile state))
         (samples (slime-sprof--samples state))
         (grand-total (slime-sprof--samples-total samples))
         (nfunctions (length (slime-sprof-profile-functions profile)))
         (table (slime-sprof--function-table samples nfunctions))
         (self (car table))
         (total (cdr table))
         (ids (sort (cl-loop for f below nfunctions
                             when (> (aref total f) 0) collect f)
                    (lambda (a b) (> (aref self a) (aref self b))))))
    (with-temp-buffer
      (insert (format "Mode: %s, sampling every %s s, %d samples shown\n"
                      (upcase
                       (substring (symbol-name (or (slime-sprof-profile-mode
                                                   profile)
                                                  :cpu))
                                 1))
                      (slime-sprof-profile-interval profile)
                      grand-total)
              (format "Shown: %s\n\n" (substring-no-properties
                                       (slime-sprof--breadcrumbs state))))
      (insert "Functions with the most self samples:\n\n"
              (format "%9s %6s %9s %6s  %s\n"
                      "Self" "%" "Total" "%" "Function"))
      (cl-loop for f in ids
               repeat limit
               do (insert (format "%9d %5.1f%% %9d %5.1f%%  %s\n"
                                  (aref self f)
                                  (slime-sprof--percent (aref self f)
                                                        grand-total)
                                  (aref total f)
                                  (slime-sprof--percent (aref total f)
                                                        grand-total)
                                  (slime-sprof--function-name profile f))))
      (insert (format "\nCall tree, down to nodes with %s%% of the samples:\n\n"
                      min-percent)
              (format "%9s %6s %9s  %s\n" "Total" "%" "Self" "Function"))
      (let ((todo (mapcar (lambda (child) (cons child 0))
                          (slime-sprof-node-children
                           (slime-sprof--build-tree samples))))
            (limit (* grand-total (/ min-percent 100.0))))
        (while todo
          (let* ((item (pop todo)) (node (car item)) (depth (cdr item)))
            (when (>= (slime-sprof-node-total node) limit)
              (insert (format "%9d %5.1f%% %9d  %s%s\n"
                              (slime-sprof-node-total node)
                              (slime-sprof--percent (slime-sprof-node-total node)
                                                    grand-total)
                              (slime-sprof-node-self node)
                              (make-string (* 2 depth) ?\s)
                              (slime-sprof--function-name
                               profile (slime-sprof-node-func node))))
              (dolist (child (reverse (slime-sprof-node-children node)))
                (push (cons child (1+ depth)) todo))))))
      (buffer-string))))

(defun slime-sprof--folded-stacks (state)
  "Return the stacks STATE's views show in the folded stacks format."
  (let ((profile (slime-sprof-state-profile state)))
    (mapconcat
     (lambda (sample)
       (format "%s %d"
               (mapconcat (lambda (f)
                            (replace-regexp-in-string
                             "[; \n]" "_"
                             (slime-sprof--function-name profile f)))
                          (car sample) ";")
               (cdr sample)))
     (slime-sprof--samples state)
     "\n")))

(defun slime-sprof-export (file)
  "Write the profile to FILE, to load it later or share it.
The file begins with a report of what the views show, as comments, and
holds the whole profile, with the views' transforms and filters: load it
with \\[slime-sprof-load-profile].

If FILE ends in \".folded\", write instead the stacks the views show, in
the folded stacks format of flame graph tools (one line per stack:
frames separated by semicolons, then a sample count).

If FILE ends in \".json\" or \".json.gz\", write the whole profile in the
Firefox Profiler's format, without the views' transforms and filters.
To open it there directly, use \\[slime-sprof-firefox-profiler]."
  (interactive
   (list (read-file-name "Export profile to (.sprof, .folded or .json): "
                         nil nil nil "profile.sprof")))
  (if (string-match-p "\\.json\\(?:\\.gz\\)?\\'" file)
      (let ((json (slime-sprof--firefox-json (slime-sprof--state)))
            (coding-system-for-write 'no-conversion))
        (with-temp-file file
          (set-buffer-multibyte nil)
          (insert json))
        (message "Exported the profile to %s" file))
    (slime-sprof--export-text file)))

(defun slime-sprof--export-text (file)
  "Write the profile, or its folded stacks, to FILE.
See `slime-sprof-export'."
  (let* ((state (slime-sprof--state))
         (profile (slime-sprof-state-profile state))
         (connection (slime-sprof-state-connection state)))
    (unless (string-match-p "\\.folded\\'" file)
      (slime-sprof--fetch-locations profile connection))
    (with-temp-file file
      (if (string-match-p "\\.folded\\'" file)
          (insert (slime-sprof--folded-stacks state) "\n")
        (insert ";;; -*- mode: lisp-data; coding: utf-8 -*-\n"
                ";;; SLIME statistical profile, exported "
                (format-time-string "%Y-%m-%d %H:%M")
                (if (and connection (process-live-p connection))
                    (format " from %s %s"
                            (slime-lisp-implementation-type connection)
                            (slime-lisp-implementation-version connection))
                  "")
                "\n;;;\n")
        (dolist (line (split-string (slime-sprof--report state) "\n"))
          (insert (if (equal line "") ";;;" ";;; ") line "\n"))
        (insert ";;; Load this profile with M-x slime-sprof-load-profile.\n\n")
        (let ((print-length nil) (print-level nil) (print-circle nil)
              (data (slime-sprof--profile-data profile)))
          (insert "(:format 1\n")
          (cl-loop for (key value) on data by #'cddr
                   do (insert (format " %S %S\n" key value)))
          (insert (format " :view %S)\n"
                          (list :thread (slime-sprof-state-thread state)
                                :hide-swank (slime-sprof-state-hide-swank state)
                                :transforms (slime-sprof-state-transforms state)
                                :filter (slime-sprof-state-filter state)
                                :inverted (slime-sprof-state-inverted state)))))))
    (message "Exported the profile to %s" file)))

(defun slime-sprof--fetch-locations (profile connection)
  "Ask Lisp, through CONNECTION, for the source locations of PROFILE's
functions, unless they are known, so that exports keep them."
  (when (and (null (slime-sprof-profile-locations profile))
             connection (process-live-p connection))
    (condition-case err
        (let ((slime-buffer-connection connection))
          (message "Fetching source locations...")
          (setf (slime-sprof-profile-locations profile)
                (vconcat (slime-eval
                          '(swank-fancy-sprof:function-source-locations))))
          (message "Fetching source locations...done"))
      (error
       (message "Saving the profile without source locations: %s"
                (error-message-string err))))))

(defun slime-sprof-load-profile (file)
  "Load a profile written by `slime-sprof-export' from FILE, and show it.
Its transforms and filters are restored.  As it is not in a Lisp, the
disassembly of its functions is not available, but their sources are:
see `slime-sprof-view-source'."
  (interactive (list (read-file-name "Load profile: " nil nil t)))
  (let ((data (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (read (current-buffer)))))
    (unless (and (consp data) (eql (plist-get data :format) 1))
      (user-error "%s is not a profile exported by slime-sprof" file))
    (let ((state (slime-sprof--make-state (slime-sprof--parse-profile data)
                                          nil))
          (view (plist-get data :view)))
      (setf (slime-sprof-state-thread state) (plist-get view :thread)
            (slime-sprof-state-hide-swank state) (plist-get view :hide-swank)
            (slime-sprof-state-transforms state) (plist-get view :transforms)
            (slime-sprof-state-filter state) (plist-get view :filter)
            (slime-sprof-state-inverted state) (plist-get view :inverted))
      (setf (slime-sprof-state-name state)
            (slime-sprof--unique-name (file-name-nondirectory file)))
      (slime-sprof--show 'tree state))))

;;;;; Firefox Profiler
;;;
;;; The Firefox Profiler is a web application, which also displays
;;; profiles that don't come from Firefox.  Its processed profile format
;;; is described in <https://github.com/firefox-devtools/profiler>, in
;;; docs-developer and src/types/profile.ts.  It upgrades profiles in
;;; older versions of the format, so there is no need to follow it.

(defcustom slime-sprof-firefox-profiler-url "https://profiler.firefox.com"
  "Where `slime-sprof-firefox-profiler' finds the Firefox Profiler.
The profiler runs in the browser: it reads the profile from Emacs, and
sends it nowhere unless told to upload it."
  :type 'string
  :group 'slime-sprof)

(defconst slime-sprof--firefox-categories
  '((:lisp "Lisp" "yellow")
    (:foreign "Foreign" "purple")
    (:assembly "Assembly" "lightblue")
    (:unknown "Other" "grey"))
  "The categories of the kinds of functions: (KIND NAME COLOR).")

(defun slime-sprof--location-file (location)
  "Return the file of source LOCATION, as Lisp names it, or nil."
  (pcase location
    (`(:location (:file ,file) . ,_) file)
    (`(:location (:buffer-and-file ,_ ,file) . ,_) file)))

(defun slime-sprof--location-lines (locations)
  "Return a vector with the line of each of LOCATIONS in its file, or nil.
Lines are only known for the files on this machine."
  (let ((lines (make-vector (length locations) nil))
        (files (make-hash-table :test 'equal)))
    (dotimes (i (length locations))
      (let ((file (slime-sprof--location-file (aref locations i))))
        (when file (push i (gethash file files)))))
    (maphash
     (lambda (file ids)
       (let ((file (ignore-errors (slime-from-lisp-filename file))))
         (when (and file
                    (not (file-remote-p file))
                    (file-readable-p file)
                    (file-regular-p file))
           (with-temp-buffer
             (insert-file-contents file)
             (dolist (i ids)
               (let ((position (ignore-errors
                                 (slime-location-offset (aref locations i)))))
                 ;; Lisp says 1 when it only knows the file.
                 (when (and position (> position 1))
                   (aset lines i (line-number-at-pos position)))))))))
     files)
    lines))

(defun slime-sprof--firefox-samples (profile)
  "Return the samples of each thread of PROFILE, one by one.
The result is a vector, indexed by thread, of lists of (STACK TIME
CPU-TIME) in the order they were taken; times are in microseconds.  If
Lisp did not record when they were taken, pretend that each thread was
sampled at regular intervals, with equal stacks together."
  (let* ((timeline (slime-sprof-profile-timeline profile))
         (wall-times (and timeline (slime-sprof-profile-wall-times profile)))
         (cpu-times (and wall-times (slime-sprof-profile-cpu-times profile)))
         (interval (* 1e6 (or (slime-sprof-profile-interval profile) 0.01)))
         (nthreads (length (slime-sprof-profile-threads profile)))
         (threads (make-vector nthreads nil))
         (previous (make-vector nthreads nil))
         (i 0))
    (cl-loop
     for sample across (or timeline (slime-sprof-profile-samples profile))
     for thread = (aref sample 1)
     do (dotimes (_ (aref sample 2))
          (let ((last (aref previous thread))
                (time (and wall-times (aref wall-times i))))
            (cond ((null time)
                   (setq time (if last (+ last interval) 0)))
                  ;; The profiler needs increasing times.
                  ((and last (<= time last))
                   (setq time (+ last 0.001))))
            (aset previous thread time)
            (push (list (aref sample 0) time
                        (and cpu-times (aref cpu-times i)))
                  (aref threads thread)))
          (cl-incf i)))
    (dotimes (thread nthreads)
      (aset threads thread (nreverse (aref threads thread))))
    threads))

(defun slime-sprof--implementation (profile)
  "Return the name and version of the Lisp that PROFILE is from."
  (or (slime-sprof-profile-implementation profile) "Lisp"))

(defun slime-sprof--firefox-thread (profile index samples intern lines)
  "Return thread INDEX of PROFILE in the Firefox Profiler's format.
SAMPLES are its samples: see `slime-sprof--firefox-samples'.  INTERN is
a function that returns the index of a string in the profile's string
table.  LINES are the lines of the functions' sources."
  (let ((func-ids (make-hash-table))
        (funcs '())
        (resource-ids (make-hash-table :test 'equal))
        (resources '())
        (stack-ids (make-hash-table :test 'equal))
        (stacks '())
        (sample-stacks '())
        (name (aref (slime-sprof-profile-threads profile) index))
        (locations (slime-sprof-profile-locations profile)))
    (cl-flet ((func-id (f)
                (or (gethash f func-ids)
                    (progn (push f funcs)
                           (puthash f (hash-table-count func-ids) func-ids))))
              (resource-id (f)
                (let ((package (slime-sprof--function-package profile f)))
                  (cond ((null package) -1)
                        ((gethash package resource-ids))
                        (t (push package resources)
                           (puthash package (hash-table-count resource-ids)
                                    resource-ids)))))
              (category (f)
                (or (cl-position (slime-sprof--function-kind profile f)
                                 slime-sprof--firefox-categories :key #'car)
                    (1- (length slime-sprof--firefox-categories)))))
      (dolist (sample samples)
        (let ((id nil))
          (cl-loop for f across (car sample)
                   for key = (cons id (func-id f))
                   do (setq id (or (gethash key stack-ids)
                                   (progn
                                     (push key stacks)
                                     (puthash key (hash-table-count stack-ids)
                                              stack-ids)))))
          (push (or id :null) sample-stacks)))
      (setq funcs (nreverse funcs)
            stacks (nreverse stacks))
      (let* ((n (length funcs))
             (nulls (make-vector n :null))
             (zeros (make-vector n 0))
             (falses (make-vector n :false))
             (func-resources (vconcat (mapcar #'resource-id funcs)))
             (func-lines (vconcat (mapcar (lambda (f)
                                            (or (and (< f (length lines))
                                                     (aref lines f))
                                                :null))
                                          funcs)))
             (no-markers '((data . []) (name . []) (startTime . [])
                           (endTime . []) (phase . []) (category . [])
                           (length . 0))))
        (setq resources (nreverse resources))
        `((processType . "default")
          (processStartupTime . 0)
          (processShutdownTime . :null)
          (registerTime . 0)
          (unregisterTime . :null)
          (pausedRanges . [])
          (name . ,name)
          (isMainThread . ,(if (equal name "main thread") t :false))
          (processName . ,(slime-sprof--implementation profile))
          (pid . "1")
          (tid . ,(1+ index))
          (nativeSymbols . ((libIndex . []) (address . []) (name . [])
                            (functionSize . []) (length . 0)))
          ;; Frames are functions: there is nothing to tell apart the
          ;; calls in one.
          (frameTable . ((address . ,(make-vector n -1))
                         (inlineDepth . ,zeros)
                         (category . ,(vconcat (mapcar #'category funcs)))
                         (subcategory . ,zeros)
                         (func . ,(vconcat (number-sequence 0 (1- n))))
                         (nativeSymbol . ,nulls)
                         (innerWindowID . ,zeros)
                         (line . ,nulls)
                         (column . ,nulls)
                         (length . ,n)))
          (funcTable
           . ((isJS . ,falses)
              (relevantForJS . ,falses)
              (name . ,(vconcat
                        (mapcar (lambda (f)
                                  (funcall intern (slime-sprof--display-name
                                                   profile f)))
                                funcs)))
              (resource . ,func-resources)
              (fileName . ,(vconcat
                            (mapcar (lambda (f)
                                      (let ((file (and (< f (length locations))
                                                       (slime-sprof--location-file
                                                        (aref locations f)))))
                                        (if file (funcall intern file) :null)))
                                    funcs)))
              (lineNumber . ,func-lines)
              (columnNumber . ,nulls)
              (length . ,n)))
          ;; Packages are resources, which can be collapsed.
          (resourceTable
           . ((lib . ,(make-vector (length resources) :null))
              (name . ,(vconcat (mapcar intern resources)))
              (host . ,(make-vector (length resources) :null))
              ;; 1 is a library.
              (type . ,(make-vector (length resources) 1))
              (length . ,(length resources))))
          (stackTable
           . ((frame . ,(vconcat (mapcar #'cdr stacks)))
              (prefix . ,(vconcat (mapcar (lambda (stack)
                                            (or (car stack) :null))
                                          stacks)))
              (length . ,(length stacks))))
          (markers . ,no-markers)
          (samples
           . ((stack . ,(vconcat (nreverse sample-stacks)))
              (time . ,(vconcat (mapcar (lambda (sample)
                                          (/ (nth 1 sample) 1000.0))
                                        samples)))
              (weight . :null)
              (weightType . "samples")
              ,@(when (cl-some #'cl-third samples)
                  `((threadCPUDelta
                     . ,(vconcat
                         (cl-loop for last = nil then cpu
                                  for (_ _ cpu) in samples
                                  collect (if (and cpu last)
                                              (max 0 (- cpu last))
                                            :null))))))
              (length . ,(length samples)))))))))

(defun slime-sprof--firefox-profile (state)
  "Return STATE's profile in the Firefox Profiler's format.
It is an object as `json-serialize' takes it.  It holds every sample,
whatever the views show."
  (let* ((profile (slime-sprof-state-profile state))
         (strings '())
         (string-ids (make-hash-table :test 'equal))
         (lines (slime-sprof--location-lines
                 (or (slime-sprof-profile-locations profile) [])))
         (intern (lambda (string)
                   (or (gethash string string-ids)
                       (progn
                         (push string strings)
                         (puthash string (hash-table-count string-ids)
                                  string-ids)))))
         (samples (slime-sprof--firefox-samples profile))
         ;; Leave out threads without samples.
         (threads (cl-loop for i from 0 below (length samples)
                           when (aref samples i) collect i)))
    `((meta
       . ((interval . ,(* 1000.0 (or (slime-sprof-profile-interval profile)
                                     0.01)))
          (startTime . ,(or (slime-sprof-profile-start-time profile) 0))
          (processType . 0)
          (product . ,(slime-sprof--implementation profile))
          (stackwalk . 0)
          (version . 31)
          (preprocessedProfileVersion . 57)
          (categories . ,(vconcat
                          (mapcar (lambda (category)
                                    `((name . ,(nth 1 category))
                                      (color . ,(nth 2 category))
                                      (subcategories . ["Other"])))
                                  slime-sprof--firefox-categories)))
          (markerSchema . [])
          (sampleUnits . ((time . "ms") (eventDelay . "ms")
                          (threadCPUDelta . "µs")))
          (symbolicationNotSupported . t)
          (usesOnlyOneStackType . t)
          (sourceCodeIsNotOnSearchfox . t)
          ,@(let ((selected (cl-position (slime-sprof--timeline-thread state)
                                         threads)))
              (when selected
                `((initialSelectedThreads . [,selected]))))))
      (libs . [])
      (threads . ,(vconcat (mapcar (lambda (i)
                                     (slime-sprof--firefox-thread
                                      profile i (aref samples i) intern lines))
                                   threads)))
      ;; After the threads, which add to it.
      (shared . ((stringArray . ,(vconcat (nreverse strings))))))))

(defun slime-sprof--firefox-json (state)
  "Return STATE's profile as JSON for the Firefox Profiler, in UTF-8.
Tell the user if sample times are missing."
  (let* ((profile (slime-sprof-state-profile state))
         (timeline (slime-sprof-profile-timeline profile)))
    (slime-sprof--fetch-locations profile
                                  (slime-sprof-state-connection state))
    (let* ((object (slime-sprof--firefox-profile state))
           (json (if (fboundp 'json-serialize)
                     (json-serialize object)
                   (require 'json)
                   (defvar json-null)
                   (defvar json-false)
                   (let ((json-null :null) (json-false :false))
                     (json-encode object)))))
      (cl-flet ((total (samples)
                  (cl-loop for sample across samples sum (aref sample 2))))
        (if (null timeline)
            (message "Lisp did not record when samples were taken: their \
order in the Firefox Profiler is made up")
          (let ((skipped (- (total (slime-sprof-profile-samples profile))
                            (total timeline))))
            (when (> skipped 0)
              (message "Left out %d samples whose time is unknown" skipped)))))
      (if (multibyte-string-p json)
          (encode-coding-string json 'utf-8 t)
        json))))

(defvar slime-sprof--firefox-server nil
  "The process that serves the last profile opened in the Firefox Profiler.")

(defun slime-sprof--firefox-reply (process request path origin json)
  "Reply to REQUEST, received by PROCESS, with JSON if it asks for PATH.
Only let pages from ORIGIN read it."
  (let* ((found (string-match-p (format "\\`\\(?:GET\\|HEAD\\|OPTIONS\\) %s "
                                        (regexp-quote path))
                                request))
         (body (if (and found (string-prefix-p "GET " request)) json "")))
    (process-send-string
     process
     (concat (if found "HTTP/1.1 200 OK\r\n" "HTTP/1.1 404 Not Found\r\n")
             (format "Access-Control-Allow-Origin: %s\r\n" origin)
             ;; Chrome may ask before letting public pages fetch from
             ;; this machine.
             "Access-Control-Allow-Private-Network: true\r\n"
             "Content-Type: application/json\r\n"
             "Cache-Control: no-store\r\n"
             (format "Content-Length: %d\r\n" (string-bytes body))
             "Connection: close\r\n\r\n"
             body))
    (process-send-eof process)))

(defun slime-sprof--firefox-serve (json)
  "Serve JSON on this machine, and return its URL.
It replaces the last one served, and is there until Emacs exits, so that
the page can be reloaded.  The URL can't be guessed by other pages."
  (when (process-live-p slime-sprof--firefox-server)
    (delete-process slime-sprof--firefox-server))
  (let* ((path (format "/%s.json"
                       (mapconcat (lambda (_) (format "%04x" (random 65536)))
                                  (number-sequence 1 8) "")))
         (origin (if (string-match "\\`[^:/]+://[^/]+"
                                   slime-sprof-firefox-profiler-url)
                     (match-string 0 slime-sprof-firefox-profiler-url)
                   (user-error "`slime-sprof-firefox-profiler-url' is not a \
URL"))))
    (setq slime-sprof--firefox-server
          (make-network-process
           :name "slime-sprof-firefox"
           :server t
           :host "127.0.0.1"
           :service t
           :family 'ipv4
           :coding 'binary
           :noquery t
           :filter (lambda (process chunk)
                     (let ((request (concat (process-get process 'request)
                                            chunk)))
                       (process-put process 'request request)
                       (when (string-match-p "\r\n\r\n" request)
                         (process-put process 'request nil)
                         (slime-sprof--firefox-reply process request path
                                                     origin json))))))
    (format "http://127.0.0.1:%d%s"
            (process-contact slime-sprof--firefox-server :service)
            path)))

(defun slime-sprof-firefox-profiler (&optional reload)
  "Open the profile in the Firefox Profiler, in a web browser.
Fetch the last profile from Lisp if called from outside a profile view,
or with a prefix argument RELOAD.

The browser gets every sample from Emacs, without the transforms and
filters of the views, as the Firefox Profiler has its own.  The profile
stays on this machine unless you upload it from there.

See `slime-sprof-firefox-profiler-url', and to use a browser other than
the default one, `browse-url-browser-function'.  To write a file for the
Firefox Profiler instead, export the profile to a .json file with
\\[slime-sprof-export]."
  (interactive "P")
  (slime-sprof--call-with-profile
   reload
   (lambda (state)
     (browse-url
      (format "%s/from-url/%s"
              (string-remove-suffix "/" slime-sprof-firefox-profiler-url)
              (url-hexify-string
               (slime-sprof--firefox-serve
                (slime-sprof--firefox-json state))))))))

(provide 'slime-fancy-sprof)
