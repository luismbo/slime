;;; slime-stepper-tests.el --- tests for slime-stepper  -*- lexical-binding: t; -*-

;; The Lisp side is tested on its own by
;; contrib/test/swank-stepper-tests.lisp, which needs no Emacs.  What is
;; left to check here is the part that only exists when the two are
;; connected: that instrumenting from a buffer works, that a call made
;; from Emacs stops with the right text highlighted, and that the
;; commands move the stepper along.

(require 'slime-stepper)
(require 'slime-tests)
(require 'cl-lib)

(defvar slime-stepper-tests--definition
  "(defun stepper-test-fib (n)
  (if (< n 2)
      n
      (+ (stepper-test-fib (- n 1)) (stepper-test-fib (- n 2)))))")

(defun slime-stepper-tests--release ()
  "Let go of a stopped thread, so a failed check cannot wedge the Lisp."
  (when slime-stepper--hit
    (ignore-errors (slime-stepper-finish))
    (ignore-errors (slime-sync-to-top-level 10))))

(defun slime-stepper-tests--squeeze (string)
  "STRING with runs of whitespace reduced to one space.
Text spliced into a buffer is indented to where it was spliced, so
comparing it with what Lisp printed has to ignore that."
  (and string
       (string-trim (replace-regexp-in-string "[ \t\n]+" " " string))))

(defun slime-stepper-tests--wait-for-hit (&optional timeout)
  (slime-wait-condition "the stepper to stop"
                        (lambda () slime-stepper--hit)
                        (or timeout 10)))

(defun slime-stepper-tests--step-to (text &optional limit)
  "Step until TEXT is what the stepper is highlighting.
Every stop is after its form, so a form containing others is reached
only once they are done; how many stops that takes is not worth writing
into a test."
  (let ((left (or limit 8)))
    (while (and (> left 0)
                (not (equal text (slime-stepper-tests--current-text))))
      (setq left (1- left))
      (slime-stepper-step)
      (slime-stepper-tests--wait-for-hit))
    (equal text (slime-stepper-tests--current-text))))

(defun slime-stepper-tests--current-text ()
  "The text the stepper is highlighting."
  (and (overlayp slime-stepper--overlay)
       (with-current-buffer (overlay-buffer slime-stepper--overlay)
         (buffer-substring-no-properties (overlay-start slime-stepper--overlay)
                                         (overlay-end slime-stepper--overlay)))))

(defmacro slime-stepper-tests--with-instrumented (&rest body)
  "Run BODY in a buffer holding an instrumented definition."
  (declare (indent 0))
  `(let ((buffer (generate-new-buffer " *slime-stepper-test*")))
     (unwind-protect
         (with-current-buffer buffer
           (lisp-mode)
           (setq slime-buffer-package "COMMON-LISP-USER")
           (insert slime-stepper-tests--definition)
           (goto-char (point-min))
           (slime-stepper-instrument-defun)
           (slime-sync-to-top-level 10)
           ,@body)
       (slime-stepper-tests--release)
       (ignore-errors
         (slime-eval '(swank-stepper:uninstrument-all)))
       (setq slime-stepper--definitions '())
       (slime-stepper--hide)
       (kill-buffer buffer))))

(def-slime-test (slime-stepper-instrument)
    ()
    "Instrumenting a definition from a buffer registers its step points."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (let ((definition (cdr (car slime-stepper--definitions))))
      (slime-check "the definition is registered"
        definition)
      (slime-check "its name came back from Lisp"
        (equal "STEPPER-TEST-FIB" (slime-stepper-definition-name definition)))
      (slime-check "it has the step points the walker found"
        ;; Seven forms, and the four variable references among them.
        (= 11 (length (slime-stepper-definition-nodes definition))))
      (slime-check "and the buffer shows it is instrumented"
        (cl-find-if (lambda (overlay) (overlay-get overlay 'slime-stepper))
                    (overlays-in (point-min) (point-max))))
      (slime-check "with the mark on the name, not the whole definition"
        (let ((overlay (slime-stepper-definition-name-overlay definition)))
          (and (overlayp overlay)
               (equal "stepper-test-fib"
                      (buffer-substring-no-properties
                       (overlay-start overlay) (overlay-end overlay)))))))))

(def-slime-test (slime-stepper-stops-in-the-buffer)
    ()
    "Calling an instrumented function stops with the form highlighted."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (slime-check "the stepper stopped in the source buffer"
      (eq (current-buffer) (overlay-buffer slime-stepper--overlay)))
    (slime-check "on the first form that finished evaluating"
      ;; Every stop is after its form, so the innermost one comes first.
      (equal "n" (slime-stepper-tests--current-text)))
    (slime-check "with point on it"
      (= (point) (overlay-start slime-stepper--overlay)))
    (slime-check "showing what it produced"
      (equal "3" (cl-getf slime-stepper--hit :value)))
    (slime-check "and the local variables reported"
      (equal '(("N" "3")) (cl-getf slime-stepper--hit :locals)))
    (slime-check "the stepper minor mode is on"
      slime-stepper-mode)
    ;; Step into the test, then let the computation finish.
    (slime-stepper-step)
    (slime-stepper-tests--wait-for-hit)
    (slime-check "stepping moves to the next form"
      (equal "(< n 2)" (slime-stepper-tests--current-text)))
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)
    (slime-check "and the highlight is gone afterwards"
      (null slime-stepper--hit))))

(def-slime-test (slime-stepper-step-over)
    ()
    "Stepping over a call does not stop inside it."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (slime-stepper-step)                ; into the IF
    (slime-stepper-tests--wait-for-hit)
    (slime-stepper-next)                ; over (< n 2)
    (slime-stepper-tests--wait-for-hit)
    (slime-check "step over lands on the next form, not inside the last"
      (string-prefix-p "(+ (stepper-test-fib"
                       (slime-stepper-tests--current-text)))
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)))

(def-slime-test (slime-stepper-eval-in-scope)
    ()
    "Evaluating at a step point sees the local variables."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (let ((result nil)
          (thread (cl-getf slime-stepper--hit :thread)))
      (slime-eval-async '(swank-stepper:stepper-eval "(* n 100)")
        (lambda (value) (setq result value))
        nil
        thread)
      (slime-wait-condition "the evaluation to come back"
                            (lambda () result) 10)
      (slime-check "N is in scope at the step point"
        (equal "300" result)))
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)))

(def-slime-test (slime-stepper-breakpoints)
    ()
    "Continue runs to a breakpoint and stops there."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    ;; Put a breakpoint on (- n 1), which only a recursive call reaches.
    (goto-char (point-min))
    (search-forward "(- n 1)")
    (goto-char (match-beginning 0))
    (slime-stepper-toggle-breakpoint)
    (slime-sync-to-top-level 10)
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (slime-stepper-continue)
    (slime-stepper-tests--wait-for-hit)
    (slime-check "continue stopped at the breakpoint"
      (equal "(- n 1)" (slime-stepper-tests--current-text)))
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)))

(def-slime-test (slime-stepper-sldb-on-request)
    ()
    "SLDB opens at the step point and quitting it comes back to the stepper."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (slime-stepper-debugger)
    (slime-wait-condition "SLDB to open"
                          (lambda () (sldb-get-default-buffer))
                          10)
    (with-current-buffer (sldb-get-default-buffer)
      (slime-check "SLDB says what is being stepped"
        (save-excursion
          (goto-char (point-min))
          (search-forward "Stepping" nil t)))
      ;; The first restart is the one SWANK-STEPPER:STEPPER-DEBUGGER
      ;; establishes to get back here.
      (sldb-invoke-restart 0))
    (slime-wait-condition "SLDB to close"
                          (lambda () (null (sldb-get-default-buffer)))
                          10)
    (slime-check "the stepper is still stopped where it was"
      slime-stepper--hit)
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)))

(defvar slime-stepper-tests--macro-definition
  "(defun stepper-test-user (n)
  (stepper-test-outer (* n 10)))")

(def-slime-test (slime-stepper-expand-macro)
    ()
    "Expanding a macro call shows it and lets the stepper walk into it."
  '(())
  (slime-check-top-level)
  (slime-eval `(cl:eval
                (cl:read-from-string
                 ,(concat "(defmacro stepper-test-twice (form)"
                          "  (let ((value (gensym)))"
                          "    (list 'let (list (list value form))"
                          "          (list 'list value value))))"))))
  (slime-eval `(cl:eval
                (cl:read-from-string
                 ,(concat "(defmacro stepper-test-outer (form)"
                          "  (list 'stepper-test-twice form))"))))
  (slime-sync-to-top-level 10)
  (let ((buffer (generate-new-buffer " *slime-stepper-macro-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (lisp-mode)
          (setq slime-buffer-package "COMMON-LISP-USER")
          (insert slime-stepper-tests--macro-definition)
          (goto-char (point-min))
          (slime-stepper-instrument-defun)
          (slime-sync-to-top-level 10)
          (macrostep-slime-mode-hook)
          (slime-stepper--macrostep-hook)
          (let ((definition (cdr (car slime-stepper--definitions))))
            (slime-check "the macro call and the form inside it are step points"
              (equal '("(stepper-test-outer (* n 10))" "(* n 10)" "n")
                     (mapcar (lambda (node)
                               (cl-destructuring-bind (layer start end)
                                   (slime-stepper--node-range definition node)
                                 (buffer-substring-no-properties
                                  (slime-stepper--position definition layer start)
                                  (slime-stepper--position definition layer end))))
                             (slime-stepper-definition-nodes definition)))))
          ;; Expand it, the way macrostep would.
          (goto-char (point-min))
          (search-forward "(stepper-test-outer")
          (goto-char (match-beginning 0))
          (slime-stepper-expand-macro)
          (slime-sync-to-top-level 10)
          (slime-check "the expansion is spliced into the buffer"
            (save-excursion
              (goto-char (point-min))
              (search-forward "STEPPER-TEST-TWICE" nil t)))
          (let* ((definition (cdr (car slime-stepper--definitions)))
                 (layers (slime-stepper-definition-layers definition)))
            (slime-check "the expansions were instrumented along with it"
              (> (length layers) 1))
            (slime-check "and the layer is on screen"
              (slime-stepper--layer-displayed-p (cl-second layers)))
            (slime-check "a step point in the expansion maps onto its text"
              ;; A node whose text is all on one line: a multi-line one
              ;; would differ by the indentation macrostep applies when
              ;; it splices the expansion in.
              (let* ((layer (cl-second layers))
                     (node (cl-find-if
                            (lambda (node)
                              (let ((text (substring
                                           (slime-stepper-layer-text layer)
                                           (cl-getf node :start)
                                           (cl-getf node :end))))
                                (not (string-match-p "\n" text))))
                            (slime-stepper-layer-nodes layer)))
                     (start (slime-stepper--position
                             definition layer (cl-getf node :start)))
                     (end (slime-stepper--position
                           definition layer (cl-getf node :end))))
                (equal (buffer-substring-no-properties start end)
                       (substring (slime-stepper-layer-text layer)
                                  (cl-getf node :start)
                                  (cl-getf node :end))))))
          ;; And stepping goes through the expanded code.
          (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-user") 2))
          (slime-stepper-tests--wait-for-hit)
          (slime-stepper-step)
          (slime-stepper-tests--wait-for-hit)
          (slime-check "stepping stops inside the expansion"
            (let ((layer (cl-getf slime-stepper--hit :layer)))
              (and layer (> layer 0))))
          (slime-check "with the highlight on text that is really there"
            ;; Case-insensitively: a form the user wrote inside an
            ;; expansion is on screen as the printer rendered it, in
            ;; upper case, while Lisp reports it as the user wrote it.
            (let ((shown (slime-stepper-tests--current-text))
                  (reported (cl-getf slime-stepper--hit :text)))
              (and shown
                   (eq t (compare-strings
                          (slime-stepper-tests--squeeze shown) nil nil
                          (slime-stepper-tests--squeeze reported) nil nil
                          t)))))
          (slime-stepper-finish)
          (slime-sync-to-top-level 10)
          ;; The expansion contains another macro call -- the usual case
          ;; -- and expanding that one has to work too.
          (goto-char (point-min))
          (when (search-forward "STEPPER-TEST-TWICE" nil t)
            (goto-char (match-beginning 0))
            (backward-char 1)
            (slime-stepper-expand-macro)
            (slime-sync-to-top-level 10)
            (let ((layers (slime-stepper-definition-layers
                           (cdr (car slime-stepper--definitions)))))
              (slime-check "expanding a call inside an expansion adds a layer"
                (= 3 (length layers)))
              (slime-check "and the layers are chained"
                (equal (mapcar #'slime-stepper-layer-chain layers)
                       (list nil
                             (slime-stepper-layer-chain (cl-second layers))
                             (append (slime-stepper-layer-chain (cl-second layers))
                                     (list (car (last (slime-stepper-layer-chain
                                                       (cl-third layers))))))))))))
      (slime-stepper-tests--release)
      (ignore-errors (slime-eval '(swank-stepper:uninstrument-all)))
      (setq slime-stepper--definitions '())
      (slime-stepper--hide)
      (kill-buffer buffer))))

(def-slime-test (slime-stepper-expand-while-stopped)
    ()
    "Showing an expansion mid-step makes the stepper step through it."
  '(())
  (slime-check-top-level)
  (slime-eval `(cl:eval
                (cl:read-from-string
                 ,(concat "(defmacro stepper-test-twice (form)"
                          "  (let ((value (gensym)))"
                          "    (list 'let (list (list value form))"
                          "          (list 'list value value))))"))))
  (slime-sync-to-top-level 10)
  (let ((buffer (generate-new-buffer " *slime-stepper-live-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (lisp-mode)
          (setq slime-buffer-package "COMMON-LISP-USER")
          (insert "(defun live-demo (n)\n  (stepper-test-twice (* n 10)))")
          (goto-char (point-min))
          (slime-stepper-instrument-defun)
          (slime-sync-to-top-level 10)
          (macrostep-slime-mode-hook)
          (slime-stepper--macrostep-hook)
          (cl-flet ((expansions-shown ()
                      (cl-some #'slime-stepper--layer-displayed-p
                               (cdr (slime-stepper-definition-layers
                                     (cdr (car slime-stepper--definitions)))))))
            (slime-eval-async '(cl:funcall (cl:read-from-string "live-demo") 2))
            (slime-stepper-tests--wait-for-hit)
            (slime-check "stopped inside the definition, nothing expanded"
              (and slime-stepper--hit (not (expansions-shown))))
            ;; Show it, without leaving the stepper.  No syncing to top
            ;; level here: the thread is stopped, which is the point.
            ;; Every stop is after its form, so this has to happen while
            ;; the expansion's own forms are still to come.
            (save-excursion
              (goto-char (point-min))
              (search-forward "(stepper-test-twice")
              (goto-char (match-beginning 0))
              (slime-stepper-expand-macro))
            (slime-check "the expansion is on screen while still stopped"
              (and slime-stepper--hit (expansions-shown)))
            ;; And now stepping goes through it.
            (slime-check "stepping reaches the expansion"
              (let ((left 8) (found nil))
                (while (and (> left 0) (not found) slime-stepper--hit)
                  (setq left (1- left))
                  (slime-stepper-step)
                  (ignore-errors (slime-stepper-tests--wait-for-hit 2))
                  (let ((text (slime-stepper-tests--current-text)))
                    (when (and text (string-prefix-p "(LET" text))
                      (setq found t))))
                found))
            ;; Put it away again: the machinery stops being stepped.
            (slime-stepper-collapse-macro)
            (slime-check "collapsing takes it off screen"
              (not (expansions-shown)))
            (slime-check "so the stops that remain are forms the user wrote"
              (let ((left 8) (machinery nil))
                (while (and (> left 0) slime-stepper--hit)
                  (setq left (1- left))
                  (let ((text (slime-stepper-tests--current-text)))
                    (when (and text (string-prefix-p "(LET" text))
                      (setq machinery t)))
                  (when slime-stepper--hit
                    (slime-stepper-step)
                    (ignore-errors (slime-stepper-tests--wait-for-hit 2))))
                (not machinery)))
            ;; The loop above steps to the end, so there may be nothing
            ;; left to let go of.
            (when slime-stepper--hit (slime-stepper-finish))
            (slime-sync-to-top-level 10)))
      (slime-stepper-tests--release)
      (ignore-errors (slime-eval '(swank-stepper:uninstrument-all)))
      (setq slime-stepper--definitions '())
      (slime-stepper--hide)
      (kill-buffer buffer))))

(def-slime-test (slime-stepper-holds-only-the-definition)
    ()
    "Stepping holds the definition still and leaves the rest of the buffer alone."
  '(())
  (slime-check-top-level)
  (let ((file (make-temp-file "slime-stepper" nil ".lisp")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (unwind-protect
              (with-current-buffer buffer
                (setq slime-buffer-package "COMMON-LISP-USER")
                (insert ";; a comment before\n"
                        "(defun held-demo (n) (* n 2))\n"
                        ";; a comment after\n")
                (save-buffer)
                (goto-char (point-min))
                (search-forward "(defun")
                (goto-char (match-beginning 0))
                (slime-stepper-instrument-defun)
                (slime-sync-to-top-level 10)
                (slime-eval-async
                 '(cl:funcall (cl:read-from-string "held-demo") 3))
                (slime-stepper-tests--wait-for-hit)
                (slime-check "the definition is held still"
                  (get-text-property (overlay-start slime-stepper--overlay)
                                     'read-only))
                (slime-check "and the rest of the buffer is not"
                  (and (not (get-text-property (point-min) 'read-only))
                       (not (get-text-property (1- (point-max)) 'read-only))
                       (not buffer-read-only)))
                (slime-stepper-finish)
                (slime-sync-to-top-level 10)
                (slime-check "and it is given back when the stepper is done"
                  (not (text-property-any (point-min) (point-max)
                                          'read-only 'slime-stepper))))
            (kill-buffer buffer)))
      (delete-file file))))

(def-slime-test (slime-stepper-survives-reopening)
    ()
    "Killing the buffer and visiting the file again keeps the definition."
  '(())
  (slime-check-top-level)
  (let ((file (make-temp-file "slime-stepper" nil ".lisp")))
    (unwind-protect
        (progn
          (let ((buffer (find-file-noselect file)))
            (with-current-buffer buffer
              (setq slime-buffer-package "COMMON-LISP-USER")
              (insert "(defun reopen-demo (n)\n  (* n 2))\n")
              (save-buffer)
              (goto-char (point-min))
              (slime-stepper-instrument-defun)
              (slime-sync-to-top-level 10))
            (kill-buffer buffer))
          ;; Visiting it afresh: the marker died with the old buffer.
          (let ((buffer (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buffer
                  (setq slime-buffer-package "COMMON-LISP-USER")
                  (let ((definition (cdr (car slime-stepper--definitions))))
                    (slime-check "the definition finds its way back"
                      (eq buffer (slime-stepper--buffer definition)))
                    (slime-check "and says so in the buffer again"
                      (cl-find-if (lambda (overlay)
                                    (overlay-get overlay 'slime-stepper))
                                  (overlays-in (point-min) (point-max)))))
                  ;; And stepping still works.
                  (slime-eval-async
                   '(cl:funcall (cl:read-from-string "reopen-demo") 4))
                  (slime-stepper-tests--wait-for-hit)
                  (slime-check "stepping stops in the reopened buffer"
                    ;; On N, the first form to finish evaluating.
                    (and (eq (current-buffer)
                             (overlay-buffer slime-stepper--overlay))
                         (equal "n" (slime-stepper-tests--current-text))))
                  (slime-stepper-finish)
                  (slime-sync-to-top-level 10))
              (slime-stepper-tests--release)
              (ignore-errors (slime-eval '(swank-stepper:uninstrument-all)))
              (setq slime-stepper--definitions '())
              (slime-stepper--hide)
              (kill-buffer buffer))))
      (delete-file file))))

(def-slime-test (slime-stepper-notices-editing)
    ()
    "Editing an instrumented definition is noticed and said."
  '(())
  (slime-check-top-level)
  (let ((buffer (generate-new-buffer " *slime-stepper-stale-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (lisp-mode)
          (setq slime-buffer-package "COMMON-LISP-USER")
          (insert "(defun stale-demo (n) (* n 2))")
          (goto-char (point-min))
          (slime-stepper-instrument-defun)
          (slime-sync-to-top-level 10)
          (let ((definition (cdr (car slime-stepper--definitions))))
            (slime-check "it starts out matching what was instrumented"
              (not (slime-stepper-definition-stale definition)))
            ;; Edit it, without instrumenting again.
            (goto-char (point-min))
            (search-forward "* n 2")
            (replace-match "* n 3")
            (slime-check "editing it is noticed"
              (slime-stepper-definition-stale definition))
            (slime-check "and the buffer says so, on the name"
              (eq 'slime-stepper-stale-face
                  (overlay-get
                   (slime-stepper-definition-name-overlay definition)
                   'face)))
            ;; Stepping it now happens in a buffer holding the text
            ;; that was instrumented, not the edited one.
            (slime-eval-async
             '(cl:funcall (cl:read-from-string "stale-demo") 4))
            (slime-stepper-tests--wait-for-hit)
            (let ((shown (overlay-buffer slime-stepper--overlay)))
              (slime-check "stepping moved to a stand-in buffer"
                (and (buffer-live-p shown) (not (eq shown buffer))))
              (slime-check "holding the code as it was instrumented"
                (equal "(defun stale-demo (n) (* n 2))"
                       (with-current-buffer shown
                         (buffer-substring-no-properties (point-min)
                                                         (point-max)))))
              (slime-check "and the highlight is inside it"
                (equal "n" (slime-stepper-tests--current-text))))
            (slime-stepper-finish)
            (slime-sync-to-top-level 10)
            ;; Instrumenting again makes it current, and it is the new
            ;; code that runs.
            (goto-char (point-min))
            (slime-stepper-instrument-defun)
            (slime-sync-to-top-level 10)
            (let ((fresh (cdr (car slime-stepper--definitions))))
              (slime-check "instrumenting again clears it"
                (not (slime-stepper-definition-stale fresh)))
              (slime-check "and retires the stand-in"
                (not (buffer-live-p
                      (slime-stepper-definition-source-buffer fresh)))))))
      (slime-stepper-tests--release)
      (ignore-errors (slime-eval '(swank-stepper:uninstrument-all)))
      (setq slime-stepper--definitions '())
      (slime-stepper--hide)
      (kill-buffer buffer))))

(def-slime-test (slime-stepper-notices-redefinition)
    ()
    "Recompiling an instrumented definition takes its marks with it."
  '(())
  (slime-check-top-level)
  (let ((buffer (generate-new-buffer " *slime-stepper-redefine-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (lisp-mode)
          (setq slime-buffer-package "COMMON-LISP-USER")
          (insert "(defun redefine-demo (n) (* n 2))")
          (goto-char (point-min))
          (slime-stepper-instrument-defun)
          (slime-sync-to-top-level 10)
          (let ((definition (cdr (car slime-stepper--definitions))))
            (slime-check "it is instrumented to begin with"
              (overlayp (slime-stepper-definition-overlay definition)))
            ;; C-c C-c: the instrumentation goes with the old definition,
            ;; and nothing about this went through the stepper.
            (goto-char (point-min))
            (slime-compile-defun)
            (slime-sync-to-top-level 10)
            ;; The report rides on the reply to the next request.
            (slime-eval '(cl:+ 1 1))
            (slime-sync-to-top-level 10)
            (slime-check "the definition is forgotten"
              (null slime-stepper--definitions))
            (slime-check "and its overlay is gone from the buffer"
              (not (overlay-buffer
                    (slime-stepper-definition-overlay definition))))
            (slime-check "Lisp agrees nothing is instrumented"
              (null (slime-eval '(swank-stepper:instrumented))))))
      (slime-stepper-tests--release)
      (ignore-errors (slime-eval '(swank-stepper:uninstrument-all)))
      (setq slime-stepper--definitions '())
      (slime-stepper--hide)
      (kill-buffer buffer))))

(defun slime-stepper-tests--go-to-recursive-branch ()
  "Run on to the addition in STEPPER-TEST-FIB, without stepping there."
  (goto-char (point-min))
  (search-forward "(+ (stepper-test-fib")
  (goto-char (match-beginning 0))
  (slime-stepper-here)
  (slime-stepper-tests--wait-for-hit))

(def-slime-test (slime-stepper-here)
    ()
    "Running on to the form at point, skipping the stops in between."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (slime-check "the first stop is not the form we are after"
      (equal "n" (slime-stepper-tests--current-text)))
    (slime-stepper-tests--go-to-recursive-branch)
    (slime-check "the stepper ran on to the form at point"
      (string-prefix-p "(+ (stepper-test-fib"
                       (slime-stepper-tests--current-text)))
    (slime-stepper-finish)
    (slime-sync-to-top-level 10)))

(def-slime-test (slime-stepper-inject)
    ()
    "Replacing the value a form produced with one of your own."
  '(())
  (slime-check-top-level)
  (slime-stepper-tests--with-instrumented
    (let ((result nil))
      (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3)
        (lambda (value) (setq result value)))
      (slime-stepper-tests--wait-for-hit)
      (slime-stepper-tests--go-to-recursive-branch)
      (slime-stepper-inject "42")
      ;; Injecting stops again where it was, so the new value can be
      ;; seen before deciding what to do with it.
      (slime-wait-condition "the injected value to be shown"
                            (lambda ()
                              (equal "42"
                                     (cl-getf slime-stepper--hit :value)))
                            10)
      (slime-check "the injected value is what is shown now"
        (equal "42" (cl-getf slime-stepper--hit :value)))
      (slime-stepper-finish)
      (slime-wait-condition "the call to come back" (lambda () result) 10)
      ;; The first frame to finish an addition is the inner (fib 2), so
      ;; that call returns 42 and the outer one adds (fib 1) to it.
      (slime-check "and the rest of the computation used it"
        (equal 43 result)))))

(def-slime-test (slime-stepper-prompt)
    ()
    "The keys above the definition: coloured, and steady between stops."
  '(())
  (slime-check-top-level)
  (slime-check "every key is coloured where it occurs in its word"
    (let ((prompt (slime-stepper--prompt)))
      (cl-every
       (lambda (entry)
         (let* ((word (cdr entry))
                (at (cl-search word prompt))
                (in (cl-position (car entry) word)))
           (and at in
                (eq 'slime-stepper-prompt-face
                    (get-text-property (+ at in) 'face prompt)))))
       slime-stepper-prompt-commands)))
  (slime-check "and the rest of the line carries a face of its own"
    ;; Or it would inherit the face of the code it sits above.
    (let ((prompt (slime-stepper--prompt)))
      (cl-loop for i below (length prompt)
               always (get-text-property i 'face prompt))))
  (slime-stepper-tests--with-instrumented
    (slime-eval-async '(cl:funcall (cl:read-from-string "stepper-test-fib") 3))
    (slime-stepper-tests--wait-for-hit)
    (let ((overlay slime-stepper--prompt-overlay))
      (slime-check "the keys are listed above the definition"
        (and (overlayp overlay) (overlay-buffer overlay)))
      (slime-stepper-step)
      ;; The command has gone but the answer has not come back.  Taking
      ;; the line down here and putting it back at the next stop is what
      ;; reads as a flicker.
      (slime-check "and stay put while the next stop is on its way"
        (and (eq overlay slime-stepper--prompt-overlay)
             (overlay-buffer overlay)))
      (slime-stepper-tests--wait-for-hit)
      (slime-check "the next stop moves that same overlay"
        (and (eq overlay slime-stepper--prompt-overlay)
             (overlay-buffer overlay)))
      (slime-stepper-finish)
      (slime-sync-to-top-level 10)
      (slime-check "and the end of the session takes it away"
        (not (and (overlayp slime-stepper--prompt-overlay)
                  (overlay-buffer slime-stepper--prompt-overlay)))))))

(provide 'slime-stepper-tests)

;;; slime-stepper-tests.el ends here
