;;;; -*- lexical-binding: t -*-

(require 'slime)
(require 'cl-lib)

(define-slime-contrib slime-sprof
  "Integration with SBCL's sb-sprof."
  (:authors "Juho Snellman"
            "Stas Boukarev")
  (:license "MIT")
  (:swank-dependencies swank-sprof)
  (:on-load
   (let ((C '(and (slime-connected-p)
              (equal (slime-lisp-implementation-type) "SBCL"))))
     (setf (cdr (last (assoc "Profiling" slime-easy-menu)))
           `("--"
             [ "Start sb-sprof"  slime-sprof-start ,C ]
             [ "Stop sb-sprof"   slime-sprof-stop ,C ]
             [ "Report sb-sprof" slime-sprof-report ,C ]
             [ "Call tree"       slime-sprof-call-tree ,C ]
             [ "Flame graph"     slime-sprof-flame-graph ,C ]
             [ "Sandwich"        slime-sprof-sandwich ,C ])))))

(defvar slime-sprof-exclude-swank nil
  "*Display swank functions in the report.")

(defvar slime-sprof-sort 'cumul)

(define-derived-mode slime-sprof-browser-mode fundamental-mode
  "slprof"
  "Mode for browsing profiler data\
\\<slime-sprof-browser-mode-map>\
\\{slime-sprof-browser-mode-map}"
  :syntax-table lisp-mode-syntax-table
  (setq buffer-read-only t))

(set-keymap-parent slime-sprof-browser-mode-map slime-parent-map)

(slime-define-keys slime-sprof-browser-mode-map
  ("h" 'describe-mode)
  ("d" 'slime-sprof-browser-disassemble-function)
  ("g" 'slime-sprof-browser-go-to)
  ("v" 'slime-sprof-browser-view-source)
  ("s" 'slime-sprof-toggle-swank-exclusion)
  ("1" 'slime-sprof-call-tree)
  ("2" 'slime-sprof-flame-graph)
  ("3" 'slime-sprof-sandwich)
  ((kbd "RET") 'slime-sprof-browser-toggle))

;; Start / stop profiling

(cl-defun slime-sprof-start (&optional (mode :cpu))
  (interactive)
  (slime-eval `(swank:swank-sprof-start :mode ,mode)))

(defun slime-sprof-start-alloc ()
  (interactive)
  (slime-sprof-start :alloc))

(defun slime-sprof-start-time ()
  (interactive)
  (slime-sprof-start :time))

(defun slime-sprof-stop ()
  (interactive)
  (slime-eval `(swank:swank-sprof-stop)))

;; Reporting

(defun slime-sprof-format (graph)
  (with-current-buffer (slime-buffer-name :sprof)
    (let ((line (line-number-at-pos))
          (point (point)))
      (save-excursion
       (let ((inhibit-read-only t))
         (erase-buffer)
         (insert (format "%4s %-56s"
                         "Rank"
                         "Name"))
         (cl-loop for (label name) in '(("Self%" self) ("Cumul%" cumul))
                  do
                  (insert-text-button
                   label
                   'button t
                   'sort name
                   'action 'slime-sprof-sort)
                  (insert " "))
         (insert "Total%\n")
         (dolist (data graph)
           (slime-sprof-browser-insert-line data 54))))
      (if (= line 1)
          (goto-char point)
          (slime-goto-line 2)))))

(defun slime-sprof-sort (arg)
  (let* ((pos (if (markerp arg) arg (point)))
         (sort (get-text-property pos 'sort)))
    (setf slime-sprof-sort sort)
    (slime-sprof-update)))

(cl-defun slime-sprof-update (&optional (exclude-swank slime-sprof-exclude-swank))
  (slime-eval-async `(swank:swank-sprof-get-call-graph
                      :exclude-swank ,exclude-swank
                      :sort ',slime-sprof-sort)
                    'slime-sprof-format))

(defalias 'slime-sprof-browser 'slime-sprof-report)

(defun slime-sprof-report ()
  (interactive)
  (slime-with-popup-buffer ((slime-buffer-name :sprof)
                            :connection t
                            :select t
                            :mode 'slime-sprof-browser-mode)
    (slime-sprof-update)))

(defun slime-sprof-toggle-swank-exclusion ()
  (interactive)
  (setq slime-sprof-exclude-swank
        (not slime-sprof-exclude-swank))
  (slime-sprof-update))

(defun slime-sprof-browser-insert-line (data name-length)
  (cl-destructuring-bind (index name self cumul total)
      data
    (if index
        (insert (format "%-4d " index))
      (insert "     "))
    (slime-insert-propertized
     (slime-sprof-browser-name-properties)
     (format (format "%%-%ds " name-length)
             (slime-sprof-abbreviate-name name name-length)))
    (insert (format "%6.2f " self))
    (when cumul
      (insert (format "%6.2f " cumul))
      (when total
        (insert (format "%6.2f" total))))
    (when index
      (slime-sprof-browser-add-line-text-properties
       `(profile-index ,index expanded nil)))
    (insert "\n")))

(defun slime-sprof-abbreviate-name (name max-length)
  (cl-subseq name 0 (min (length name) max-length)))

;; Expanding / collapsing

(defun slime-sprof-browser-toggle ()
  (interactive)
  (let ((index (get-text-property (point) 'profile-index)))
    (when index
      (save-excursion
        (if (slime-sprof-browser-line-expanded-p)
            (slime-sprof-browser-collapse)
            (slime-sprof-browser-expand))))))

(defun slime-sprof-browser-collapse ()
  (let ((inhibit-read-only t))
    (slime-sprof-browser-add-line-text-properties '(expanded nil))
    (forward-line)
    (cl-loop until (or (eobp)
                       (get-text-property (point) 'profile-index))
             do
             (delete-region (point-at-bol) (point-at-eol))
             (unless (eobp)
               (delete-char 1)))))

(defun slime-sprof-browser-expand ()
  (let* ((buffer (current-buffer))
         (point (point))
         (index (get-text-property point 'profile-index)))
    (slime-eval-async `(swank:swank-sprof-expand-node ,index)
                      (lambda (data)
                        (with-current-buffer buffer
                          (save-excursion
                            (cl-destructuring-bind (&key callers calls)
                                data
                              (slime-sprof-browser-add-expansion callers
                                                                   "Callers"
                                                                   0)
                              (slime-sprof-browser-add-expansion calls
                                                                   "Calls"
                                                                   0))))))))

(defun slime-sprof-browser-add-expansion (data type nesting)
  (when data
    (let ((inhibit-read-only t))
      (slime-sprof-browser-add-line-text-properties '(expanded t))
      (end-of-line)
      (insert (format "\n     %s" type))
      (dolist (node data)
        (cl-destructuring-bind (index name cumul) node
          (insert (format (format "\n%%%ds" (+ 7 (* 2 nesting))) ""))
          (slime-insert-propertized
           (slime-sprof-browser-name-properties)
           (let ((len (- 59 (* 2 nesting))))
             (format (format "%%-%ds " len)
                     (slime-sprof-abbreviate-name name len))))
          (slime-sprof-browser-add-line-text-properties
           `(profile-sub-index ,index))
          (insert (format "%6.2f" cumul)))))))

(defun slime-sprof-browser-line-expanded-p ()
  (get-text-property (point) 'expanded))

(defun slime-sprof-browser-add-line-text-properties (properties)
  (add-text-properties (point-at-bol)
                       (point-at-eol)
                       properties))

(defun slime-sprof-browser-name-properties ()
  '(face sldb-restart-number-face))

;; "Go to function"

(defun slime-sprof-browser-go-to ()                                           
  (interactive)
  (let ((sub-index (get-text-property (point) 'profile-sub-index)))
    (when sub-index
      (let ((pos (text-property-any
                  (point-min) (point-max) 'profile-index sub-index)))
        (when pos (goto-char pos))))))

;; Disassembly

(defun slime-sprof-browser-disassemble-function ()
  (interactive)
  (let ((index (or (get-text-property (point) 'profile-index)
                   (get-text-property (point) 'profile-sub-index))))
    (when index
      (slime-eval-describe `(swank:swank-sprof-disassemble
                             ,index)))))

;; View source

(defun slime-sprof-browser-view-source ()
  (interactive)
  (let ((index (or (get-text-property (point) 'profile-index)
                   (get-text-property (point) 'profile-sub-index))))
    (when index
      (slime-eval-async
       `(swank:swank-sprof-source-location ,index)
       (lambda (source-location)
         (slime-dcase source-location
           ((:error message)
            (message "%s" message)
            (ding))
           (t
            (slime-show-source-location source-location))))))))

;;;; Call tree, flame graph and sandwich views
;;;
;;; These views are modeled on the Firefox Profiler (call tree, flame
;;; graph, call tree transforms and the stack filter) and on
;;; speedscope's sandwich view.  Rather than sb-sprof's call graph,
;;; they work from every sampled stack, which Lisp sends once (see
;;; `swank:swank-sprof-get-profile').  Trees, transforms and filters
;;; are then computed here, without further round trips.
;;;
;;; The data flow is:
;;;
;;;   samples --(thread, Swank frames, transforms, filter)--> stacks
;;;     --> call tree (top-down or inverted), flame graph, or
;;;         function table plus callers and callees of one function
;;;
;;; All views share one state (`slime-sprof--state'): a transform
;;; pushed in one is reflected in the others, as in the Firefox
;;; Profiler.
;;;
;;; Flame graphs are drawn by the flamegraph package (from NonGNU
;;; ELPA, Emacs 30.1 or later), when it is installed.  Without it, the
;;; sandwich view shows callers and callees as trees.

(defgroup slime-sprof nil
  "SLIME's interface to SBCL's statistical profiler."
  :prefix "slime-sprof-"
  :group 'slime)

(defcustom slime-sprof-use-flamegraph t
  "Whether to draw flame graphs with the flamegraph package.
This needs the flamegraph package, from NonGNU ELPA, which itself needs
Emacs 30.1 or later.  When nil, or when the package is missing, the
sandwich view shows the callers and callees of a function as trees,
and \\[slime-sprof-flame-graph] is unavailable."
  :type 'boolean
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
  "Face for the function selected in the sandwich view."
  :group 'slime-sprof)

(defface slime-sprof-column-title-face
  '((t :inherit bold))
  "Face for column titles."
  :group 'slime-sprof)

(declare-function flamegraph-show "flamegraph")
(declare-function flamegraph-node-at-point "flamegraph")
(eval-when-compile (require 'profiler))
(declare-function profiler-make-calltree "profiler")
(defvar flamegraph-mode-map)

;;;;; Profile data

(cl-defstruct (slime-sprof-profile
               (:constructor slime-sprof--make-profile)
               (:copier nil))
  "Every sample of one profiling run, as sent by Lisp.
FUNCTIONS is a vector of (NAME PACKAGE KIND), indexed by function id.
SAMPLES is a vector of [STACK THREAD COUNT], where STACK is a vector of
function ids, outermost frame first, and THREAD indexes THREADS, a
vector of thread names.  NAMES maps names to function ids, and PACKAGES
package names to the ids of the pseudo-functions that stand for
collapsed packages."
  mode interval threads functions samples names packages)

(defun slime-sprof--parse-profile (data)
  "Make a `slime-sprof-profile' from DATA, the plist that
`swank:swank-sprof-get-profile' returns."
  (let* ((functions (vconcat (plist-get data :functions)))
         (stacks (vconcat (plist-get data :stacks)))
         (cache (make-vector (length stacks) nil))
         (names (make-hash-table :test 'equal)))
    (dotimes (i (length functions))
      (puthash (car (aref functions i)) i names))
    (cl-flet ((stack (id)
                (or (aref cache id)
                    (let ((frames '()) (j id))
                      (while j
                        (let ((entry (aref stacks j)))
                          (push (car entry) frames)
                          (setq j (cadr entry))))
                      (aset cache id (vconcat frames))))))
      (slime-sprof--make-profile
       :mode (plist-get data :mode)
       :interval (plist-get data :interval)
       :threads (vconcat (plist-get data :threads))
       :functions functions
       :samples (vconcat
                 (mapcar (lambda (sample)
                           (vector (stack (nth 0 sample))
                                   (nth 1 sample)
                                   (nth 2 sample)))
                         (plist-get data :samples)))
       :names names
       :packages (make-hash-table :test 'equal)))))

(defun slime-sprof--function-name (profile id)
  (car (aref (slime-sprof-profile-functions profile) id)))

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
selected in the sandwich view.  SAMPLES caches the transformed samples."
  profile connection
  (thread nil) (transforms nil) (filter nil) (search nil)
  (hide-swank nil) (inverted nil) (selected nil)
  (samples :none))

(defvar slime-sprof--state nil
  "The `slime-sprof-state' shared by all profile views.")

(defvar-local slime-sprof--view nil
  "The kind of profile view in the current buffer, or nil.
One of `tree', `table', `callers', `callees' or `flamegraph'.")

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

(defun slime-sprof--transform-label (transform profile)
  "Return a short description of TRANSFORM, for breadcrumbs."
  (cl-flet ((name (f)
              (truncate-string-to-width
               (slime-sprof--function-name profile f) 40 nil nil "…"))
            (last-name (path)
              (truncate-string-to-width
               (slime-sprof--function-name profile
                                           (aref path (1- (length path))))
               40 nil nil "…")))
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
and :filter, which `slime-sprof-state' documents."
  (let* ((thread (plist-get args :thread))
         (transforms (plist-get args :transforms))
         (swank (and (plist-get args :hide-swank)
                     (slime-sprof--swank-flags profile)))
         (filter (and (plist-get args :filter)
                      (slime-sprof--name-matcher profile
                                                 (plist-get args :filter))))
         (result '()))
    (cl-loop
     for sample across (slime-sprof-profile-samples profile)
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
  "Fetch the last profile from Lisp, make it current and call CONTINUATION."
  (let ((connection (slime-connection)))
    (message "Fetching profile...")
    (slime-eval-async '(swank:swank-sprof-get-profile)
      (lambda (data)
        (if (null data)
            (message "No profiling data")
          (message "Fetching profile...done")
          (setq slime-sprof--state
                (slime-sprof--make-state (slime-sprof--parse-profile data)
                                         connection))
          (funcall continuation))))))

(defun slime-sprof--call-with-profile (reload continuation)
  "Call CONTINUATION with a profile loaded.
Fetch a new profile if RELOAD, if none is loaded, or if called from
outside a profile view."
  (if (or reload (null slime-sprof--state) (null slime-sprof--view))
      (slime-sprof--fetch continuation)
    (funcall continuation)))

;;;;; Common view commands

(defun slime-sprof--escape (string)
  (replace-regexp-in-string "%" "%%" string t t))

(defun slime-sprof--breadcrumbs (state)
  "Return the description of STATE's thread, transforms and filters."
  (let* ((profile (slime-sprof-state-profile state))
         (thread (slime-sprof-state-thread state))
         (parts (list (format "%s · %s"
                              (upcase (substring
                                       (symbol-name
                                        (or (slime-sprof-profile-mode profile)
                                            :cpu))
                                       1))
                              (if thread
                                  (aref (slime-sprof-profile-threads profile)
                                        thread)
                                "all threads")))))
    (dolist (transform (reverse (slime-sprof-state-transforms state)))
      (push (slime-sprof--transform-label transform profile) parts))
    (let ((crumbs (mapconcat #'identity (nreverse parts) " › "))
          (flags (delq nil
                       (list (and (slime-sprof-state-hide-swank state)
                                  "Swank hidden")
                             (and (slime-sprof-state-filter state)
                                  (format "filter: %S"
                                          (slime-sprof-state-filter state)))
                             (and (slime-sprof-state-search state)
                                  (format "search: %S"
                                          (slime-sprof-state-search state)))))))
      (if flags
          (format "%s  [%s]" crumbs (mapconcat #'identity flags ", "))
        crumbs))))

(defun slime-sprof--header-line ()
  (if slime-sprof--state
      (slime-sprof--escape
       (concat " "
               (pcase slime-sprof--view
                 (`tree (if (slime-sprof-state-inverted slime-sprof--state)
                            "Inverted call tree · "
                          "Call tree · "))
                 (`table "Functions · ")
                 (`callers (slime-sprof--selected-label "Callers"))
                 (`callees (slime-sprof--selected-label "Callees"))
                 (_ ""))
               (slime-sprof--breadcrumbs slime-sprof--state)))
    ""))

(defun slime-sprof--selected-label (label)
  (let ((selected (slime-sprof-state-selected slime-sprof--state)))
    (if selected
        (format "%s of %s · " label
                (slime-sprof--function-name
                 (slime-sprof-state-profile slime-sprof--state) selected))
      (format "%s · " label))))

(defun slime-sprof--invalidate ()
  "Forget the cached samples and update every profile view."
  (setf (slime-sprof-state-samples (slime-sprof--state)) :none)
  (slime-sprof--refresh-all))

(defun slime-sprof--refresh-all ()
  "Redisplay every live profile view buffer."
  (dolist (buffer (buffer-list))
    (when (buffer-local-value 'slime-sprof--view buffer)
      (with-current-buffer buffer
        (slime-sprof--refresh)))))

(defun slime-sprof--refresh ()
  "Redisplay the profile view in the current buffer."
  (pcase slime-sprof--view
    (`tree (slime-sprof--tree-refresh))
    ((or `callers `callees)
     (if (derived-mode-p 'slime-sprof-tree-mode)
         (slime-sprof--tree-refresh)
       (slime-sprof--flamegraph-refresh)))
    (`table (slime-sprof--table-refresh))
    (`flamegraph (slime-sprof--flamegraph-refresh))))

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
   ((and (eq slime-sprof--view 'flamegraph) (fboundp 'flamegraph-node-at-point))
    (let ((node (flamegraph-node-at-point)))
      (when node
        (let ((path '()))
          (while (and node (profiler-calltree-entry node))
            (push (slime-sprof--calltree-function node) path)
            (setq node (profiler-calltree-parent node)))
          (list :function (car (last path)) :path (vconcat path))))))
   ((fboundp 'flamegraph-node-at-point)
    (let ((node (flamegraph-node-at-point)))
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
  (push transform (slime-sprof-state-transforms (slime-sprof--state)))
  (message "%s" (slime-sprof--transform-label transform (slime-sprof--profile)))
  (slime-sprof--invalidate))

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
          (all
           (setf (slime-sprof-state-transforms state) nil)
           (slime-sprof--invalidate))
          (t
           (pop (slime-sprof-state-transforms state))
           (slime-sprof--invalidate)))))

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
  "Choose the thread whose samples the views show."
  (interactive)
  (let* ((profile (slime-sprof--profile))
         (threads (slime-sprof-profile-threads profile))
         (counts (make-vector (length threads) 0))
         (choices '()))
    (cl-loop for sample across (slime-sprof-profile-samples profile)
             do (aset counts (aref sample 1)
                      (+ (aref counts (aref sample 1)) (aref sample 2))))
    (dotimes (i (length threads))
      (push (cons (format "%d: %s (%d samples)" i (aref threads i)
                          (aref counts i))
                  i)
            choices))
    (push (cons "All threads" nil) choices)
    (let ((choice (completing-read "Thread: " choices nil t)))
      (setf (slime-sprof-state-thread (slime-sprof--state))
            (cdr (assoc choice choices)))
      (slime-sprof--invalidate))))

(defun slime-sprof-reload ()
  "Fetch the latest profile from Lisp, dropping transforms and filters."
  (interactive)
  (slime-sprof--fetch #'slime-sprof--refresh-all))

(defun slime-sprof-copy-function-name ()
  "Copy the name of the function at point to the kill ring."
  (interactive)
  (let ((name (slime-sprof--function-name (slime-sprof--profile)
                                          (slime-sprof--function-at-point))))
    (kill-new name)
    (message "Copied %s" name)))

(defun slime-sprof-view-source ()
  "Show the source of the function at point."
  (interactive)
  (slime-sprof--show-source (slime-sprof--function-at-point)))

(defun slime-sprof--show-source (id)
  (let ((slime-buffer-connection (slime-sprof-state-connection
                                  (slime-sprof--state))))
    (slime-eval-async `(swank:swank-sprof-function-source-location ,id)
      (lambda (source-location)
        (slime-dcase source-location
          ((:error message)
           (message "%s" message)
           (ding))
          (t
           (slime-show-source-location source-location)))))))

(defun slime-sprof-disassemble ()
  "Disassemble the function at point."
  (interactive)
  (let ((slime-buffer-connection (slime-sprof-state-connection
                                  (slime-sprof--state))))
    (slime-eval-describe `(swank:swank-sprof-function-disassemble
                           ,(slime-sprof--function-at-point)))))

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
    map)
  "Keymap of the call tree transforms, with the Firefox Profiler's keys.")

(defvar slime-sprof-view-common-map
  (let ((map (make-sparse-keymap)))
    (define-key map "x" slime-sprof-transform-map)
    (define-key map (kbd "DEL") 'slime-sprof-pop-transform)
    (define-key map "1" 'slime-sprof-call-tree)
    (define-key map "2" 'slime-sprof-flame-graph)
    (define-key map "3" 'slime-sprof-sandwich)
    (define-key map "/" 'slime-sprof-filter)
    (define-key map "s" 'slime-sprof-search)
    (define-key map "T" 'slime-sprof-select-thread)
    (define-key map "H" 'slime-sprof-toggle-swank-frames)
    (define-key map "S" 'slime-sprof-sandwich-function)
    (define-key map "w" 'slime-sprof-copy-function-name)
    (define-key map "v" 'slime-sprof-view-source)
    (define-key map (kbd "M-.") 'slime-sprof-view-source)
    (define-key map "D" 'slime-sprof-disassemble)
    (define-key map "G" 'slime-sprof-reload)
    map)
  "Keys shared by every profile view, flame graphs included.")

(defvar slime-sprof-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap slime-sprof-view-common-map
                                                 special-mode-map))
    (cl-loop for key in '("f" "F" "m" "M" "d" "c" "r" "R" "C")
             do (define-key map key (lookup-key slime-sprof-transform-map key)))
    (define-key map "n" 'next-line)
    (define-key map "p" 'previous-line)
    (define-key map "h" 'describe-mode)
    map))

(define-derived-mode slime-sprof-view-mode special-mode "slprof"
  "Parent mode of the profile views."
  (setq truncate-lines t
        buffer-undo-list t
        header-line-format '(:eval (slime-sprof--header-line))))

(defun slime-sprof--view-buffer (name mode view)
  "Return the profile view buffer NAME, in MODE and showing VIEW."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (eq major-mode mode)
        (funcall mode))
      (setq slime-sprof--view view
            slime-buffer-connection (slime-sprof-state-connection
                                     (slime-sprof--state))))
    buffer))

(defun slime-sprof--show-view (buffer)
  "Display BUFFER, a profile view, as the views were tabs.
If called from a profile view, use its window and drop the sandwich
view's windows; otherwise pop to BUFFER."
  (if slime-sprof--view
      (progn
        (dolist (name '("*slime-sprof callers*" "*slime-sprof callees*"))
          (let ((window (get-buffer-window name)))
            (when (and window (not (eq window (selected-window)))
                       (not (one-window-p)))
              (delete-window window))))
        (switch-to-buffer buffer))
    (pop-to-buffer buffer)))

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

(defvar slime-sprof-tree-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'slime-sprof-tree-toggle)
    (define-key map (kbd "RET") 'slime-sprof-tree-toggle)
    (define-key map [mouse-2] 'slime-sprof-tree-mouse-toggle)
    (define-key map "*" 'slime-sprof-tree-expand-all)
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

Each line shows the samples with a function on the stack (running time,
also as a percentage of every sample shown), the samples where it was
the innermost frame (self time), and the function, indented under its
caller.  \\[slime-sprof-tree-toggle-inverted] inverts the tree, showing first the functions that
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
        slime-sprof--positions (make-hash-table :test 'equal)))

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
  (setq slime-sprof--root (slime-sprof--tree-build))
  (let ((matches (slime-sprof--tree-reveal-matches))
        (heaviest (unless (slime-sprof--tree-any-expanded-p)
                    (slime-sprof--tree-expand-heaviest))))
    (slime-sprof--tree-render)
    (let ((pos (gethash (or heaviest (car matches)) slime-sprof--positions)))
      (when pos
        (goto-char pos)
        (slime-sprof--tree-goto-name)
        (let ((window (get-buffer-window (current-buffer))))
          (when window
            (set-window-point window (point))))))))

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

(defconst slime-sprof--tree-columns "%9s %6s %9s  ")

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
         (todo (mapcar (lambda (child)
                         (list child 0 (list (slime-sprof-node-func child))))
                       (slime-sprof-node-children root))))
    (clrhash slime-sprof--positions)
    (erase-buffer)
    (insert (propertize (format slime-sprof--tree-columns
                                "Running" "%" (if show-self "Self" ""))
                        'face 'slime-sprof-column-title-face)
            (propertize (if (eq slime-sprof--view 'callers) "Caller" "Function")
                        'face 'slime-sprof-column-title-face)
            "\n")
    (when (null todo)
      (insert "\n  No samples\n"))
    (while todo
      (let* ((item (pop todo))
             (node (nth 0 item))
             (depth (nth 1 item))
             (key (nth 2 item))
             (children (slime-sprof-node-children node))
             (expanded (and children (gethash key slime-sprof--expanded))))
        (puthash key (point) slime-sprof--positions)
        (slime-sprof--tree-insert-line profile node depth key expanded total
                                       show-self flags)
        (when expanded
          (dolist (child (reverse children))
            (push (list child (1+ depth)
                        (cons (slime-sprof-node-func child) key))
                  todo)))))
    (let ((pos (and old-key (gethash old-key slime-sprof--positions))))
      (if pos
          (progn (goto-char pos) (move-to-column old-column))
        (goto-char (point-min))
        (forward-line (1- (max 2 old-line)))
        (slime-sprof--tree-goto-name)))))

(defun slime-sprof--tree-insert-line (profile node depth key expanded total
                                              show-self flags)
  (let* ((start (point))
         (f (slime-sprof-node-func node))
         (count (slime-sprof-node-total node))
         (match (and flags (slime-sprof--flag flags f)))
         (face (slime-sprof--name-face profile f)))
    (insert (propertize
             (format slime-sprof--tree-columns
                     count
                     (format "%5.1f%%" (slime-sprof--percent count total))
                     (if show-self (slime-sprof-node-self node) ""))
             'face 'slime-sprof-number-face)
            (make-string (* 2 depth) ?\s)
            (cond ((null (slime-sprof-node-children node)) "  ")
                  (expanded "▾ ")
                  (t "▸ "))
            (propertize (slime-sprof--function-name profile f)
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

(defun slime-sprof-tree-expand-all ()
  "Expand the node at point and all its descendants."
  (interactive)
  (let ((node (slime-sprof--tree-node-at-point))
        (count 0))
    (when node
      (let ((todo (list (cons node (slime-sprof--tree-key-at-point)))))
        (while (and todo (< count 10000))
          (let* ((item (pop todo)) (node (car item)) (key (cdr item)))
            (when (slime-sprof-node-children node)
              (setq count (1+ count))
              (puthash key t slime-sprof--expanded)
              (dolist (child (slime-sprof-node-children node))
                (push (cons child (cons (slime-sprof-node-func child) key))
                      todo))))))
      (when (>= count 10000)
        (message "Expanded the first 10000 nodes"))
      (slime-sprof--tree-render))))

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
   reload
   (lambda ()
     (let ((buffer (slime-sprof--view-buffer "*slime-sprof call tree*"
                                             'slime-sprof-tree-mode 'tree)))
       (slime-sprof--show-view buffer)
       (with-current-buffer buffer
         (slime-sprof--tree-refresh))))))

;;;;; Flame graph view

(defun slime-sprof--flamegraph-available-p ()
  (and slime-sprof-use-flamegraph
       (require 'flamegraph nil t)
       (fboundp 'flamegraph-show)))

(defvar slime-sprof-flamegraph-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slime-sprof-view-common-map)
    map)
  "Keymap of `slime-sprof-flamegraph-mode'.
It adds the keys shared by the profile views to flame graphs, with
the transforms under \\`x'.")

(define-minor-mode slime-sprof-flamegraph-mode
  "Minor mode for the flame graphs of the profile views.
\\{slime-sprof-flamegraph-mode-map}"
  :lighter " slprof"
  :keymap slime-sprof-flamegraph-mode-map)

(defun slime-sprof--calltree-function (node)
  "Return the function id of NODE, a `profiler-calltree' node."
  (gethash (profiler-calltree-entry node)
           (slime-sprof-profile-names (slime-sprof--profile))))

(defun slime-sprof--calltree (root)
  "Convert the call tree ROOT into a `profiler-calltree', for flamegraph."
  (require 'profiler)
  (let* ((profile (slime-sprof--profile))
         (top (profiler-make-calltree))
         (todo (list (cons root top))))
    (while todo
      (let* ((item (pop todo)) (node (car item)) (calltree (cdr item))
             (children '()))
        (dolist (child (slime-sprof-node-children node))
          (let ((c (profiler-make-calltree
                    :entry (slime-sprof--function-name
                            profile (slime-sprof-node-func child))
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
  "Return a `flamegraph-color-function' for the profile views.
Foreign and assembly frames are purple, as in the Firefox Profiler, and
frames that do not match the search, if any, are grey."
  (let ((profile (slime-sprof--profile))
        (flags (slime-sprof--search-flags)))
    (lambda (_node name)
      (let ((f (gethash name (slime-sprof-profile-names profile))))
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
  "Rebuild and redraw the flame graph in the current buffer."
  (let* ((state (slime-sprof--state))
         (samples (slime-sprof--samples state))
         (selected (slime-sprof-state-selected state))
         (view slime-sprof--view)
         (profile (slime-sprof--profile))
         (root (pcase view
                 (`flamegraph (slime-sprof--build-tree samples))
                 (`callers (if selected
                               (slime-sprof--callers-tree samples selected)
                             (slime-sprof--make-node nil nil)))
                 (`callees (if selected
                               (slime-sprof--callees-tree samples selected)
                             (slime-sprof--make-node nil nil)))))
         (selected-name (and selected
                             (slime-sprof--function-name profile selected))))
    (flamegraph-show
     (slime-sprof--calltree root)
     :buffer (current-buffer)
     :display nil
     :title (pcase view
              (`flamegraph (slime-sprof--breadcrumbs state))
              (`callers (format "Callers of %s" selected-name))
              (`callees (format "Callees of %s" selected-name)))
     :orientation (and (eq view 'callers) 'bottom-up)
     :color-function (slime-sprof--flamegraph-color-function)
     :describe-function
     (lambda (node)
       (slime-sprof--sandwich-select (slime-sprof--calltree-function node)))
     :find-source-function
     (lambda (node)
       (slime-sprof--show-source (slime-sprof--calltree-function node))))
    ;; The first `flamegraph-show' in a buffer sets its major mode,
    ;; killing local variables.
    (setq slime-sprof--view view
          slime-buffer-connection (slime-sprof-state-connection state))
    (slime-sprof-flamegraph-mode 1)
    (when (eq view 'callers)
      (let ((window (get-buffer-window (current-buffer))))
        (when window
          (with-selected-window window
            (recenter -1)))))))

(defun slime-sprof--flamegraph-buffer (name view)
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (setq slime-sprof--view view))
    buffer))

(defun slime-sprof-flame-graph (&optional reload)
  "Show the flame graph of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  This needs the flamegraph package."
  (interactive "P")
  (unless (slime-sprof--flamegraph-available-p)
    (user-error "The flame graph needs the flamegraph package (Emacs 30.1+)"))
  (slime-sprof--call-with-profile
   reload
   (lambda ()
     (let ((buffer (slime-sprof--flamegraph-buffer
                    "*slime-sprof flame graph*" 'flamegraph)))
       (slime-sprof--show-view buffer)
       (with-current-buffer buffer
         (slime-sprof--flamegraph-refresh))))))

;;;;; Sandwich view

(defvar-local slime-sprof--table-sort 'self
  "Column the function table is sorted by: `self', `total' or `name'.")

(defvar slime-sprof-table-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'slime-sprof-table-select)
    (define-key map (kbd "SPC") 'slime-sprof-table-select)
    (define-key map [mouse-2] 'slime-sprof-table-mouse-select)
    (define-key map "o" 'slime-sprof-table-cycle-sort)
    (define-key map "g" 'slime-sprof-table-redisplay)
    map))

(define-derived-mode slime-sprof-table-mode slime-sprof-view-mode
  "slprof-functions"
  "Mode for the function table of the sandwich view, as in speedscope.

Each line shows a function's self samples, where it was the innermost
frame, and its total samples, with it anywhere on the stack.
\\[slime-sprof-table-select] selects a function, showing its callers above its callees, all
calls merged.  With the flamegraph package, these are flame graphs
whose \\`d' selects the frame at point in turn.

The transforms of the call tree apply to the function at point too.

\\{slime-sprof-table-mode-map}")

(defconst slime-sprof--table-columns "%9s %6s %9s %6s  ")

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
    (cl-flet ((title (label sort)
                (propertize label
                            'face (if (eq slime-sprof--table-sort sort)
                                      '(slime-sprof-column-title-face underline)
                                    'slime-sprof-column-title-face))))
      (insert (format slime-sprof--table-columns
                      (title "Self" 'self) "%" (title "Total" 'total) "%")
              (title "Function" 'name)
              "\n"))
    (when (null ids)
      (insert "\n  No samples\n"))
    (dolist (f ids)
      (let ((start (point))
            (face (slime-sprof--name-face profile f)))
        (insert (propertize
                 (format slime-sprof--table-columns
                         (aref self f)
                         (format "%5.1f%%" (slime-sprof--percent (aref self f)
                                                                 grand-total))
                         (aref total f)
                         (format "%5.1f%%" (slime-sprof--percent (aref total f)
                                                                 grand-total)))
                 'face 'slime-sprof-number-face)
                (propertize (slime-sprof--function-name profile f)
                            'face face
                            'mouse-face 'highlight
                            'help-echo "mouse-2: show callers and callees")
                "\n")
        (add-text-properties start (point) (list 'slime-sprof-function f))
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
        (forward-line (1- (max 2 old-line)))))))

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
  (slime-sprof--sandwich-select (slime-sprof--function-at-point)))

(defun slime-sprof-table-mouse-select (event)
  "Show the callers and callees of the function clicked on."
  (interactive "e")
  (mouse-set-point event)
  (slime-sprof-table-select))

(defun slime-sprof--sandwich-buffers ()
  "Return the buffers of the sandwich view: (TABLE CALLERS CALLEES)."
  (let ((graphs (slime-sprof--flamegraph-available-p)))
    (list (slime-sprof--view-buffer "*slime-sprof sandwich*"
                                    'slime-sprof-table-mode 'table)
          (if graphs
              (slime-sprof--flamegraph-buffer "*slime-sprof callers*" 'callers)
            (slime-sprof--view-buffer "*slime-sprof callers*"
                                      'slime-sprof-tree-mode 'callers))
          (if graphs
              (slime-sprof--flamegraph-buffer "*slime-sprof callees*" 'callees)
            (slime-sprof--view-buffer "*slime-sprof callees*"
                                      'slime-sprof-tree-mode 'callees)))))

(defun slime-sprof--sandwich-layout (table callers callees)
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

(defun slime-sprof--sandwich-select (f)
  "Select function F in the sandwich view, showing it if needed."
  (when f
    (setf (slime-sprof-state-selected (slime-sprof--state)) f)
    (cl-destructuring-bind (table callers callees) (slime-sprof--sandwich-buffers)
      (let ((window (slime-sprof--sandwich-layout table callers callees)))
        (dolist (buffer (list table callers callees))
          (with-current-buffer buffer
            (slime-sprof--refresh)))
        (with-current-buffer table
          (let ((pos (text-property-any (point-min) (point-max)
                                        'slime-sprof-function f)))
            (when pos
              (goto-char pos)
              (set-window-point window pos))))))))

(defun slime-sprof-sandwich-function ()
  "Show the sandwich view of the function at point."
  (interactive)
  (slime-sprof--sandwich-select (slime-sprof--function-at-point)))

(defun slime-sprof-sandwich (&optional reload)
  "Show the function table of the last profile, as speedscope's sandwich view.
Selecting a function shows its callers and callees.  Called from outside
the profile views, or with prefix argument RELOAD, fetch the profile from
Lisp first."
  (interactive "P")
  (let ((f (and slime-sprof--view slime-sprof--state (not reload)
                (plist-get (slime-sprof--context) :function))))
    (slime-sprof--call-with-profile
     reload
     (lambda ()
       (let ((state (slime-sprof--state)))
         (cond (f (slime-sprof--sandwich-select f))
               ((slime-sprof-state-selected state)
                (slime-sprof--sandwich-select (slime-sprof-state-selected state)))
               (t
                (let ((table (car (slime-sprof--sandwich-buffers))))
                  (slime-sprof--show-view table)
                  (with-current-buffer table
                    (slime-sprof--table-refresh))))))))))

(provide 'slime-sprof)
