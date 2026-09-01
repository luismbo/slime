;;; slime-stepper.el --- step through Lisp code in the source buffer  -*- lexical-binding: t; -*-

;; Author: Luís Oliveira <luismbo@gmail.com>
;;
;; License: GNU GPL (same license as Emacs)

;;; Description:

;; A stepper that works the way Edebug does: instrument a definition
;; with `C-c M-s' and the next call to it stops in the source buffer,
;; with the form about to be evaluated highlighted and point on it.
;; Then

;;   SPC   step into the form
;;   n     step over it
;;   o     run until this function returns
;;   c     continue to the next breakpoint
;;   f     finish without stepping
;;   q     abandon the computation
;;   e     evaluate a form in the lexical scope of the step point
;;   l     show the local variables
;;   b     set or clear a breakpoint on the form at point
;;   d     open SLDB here, for a backtrace and the rest of the debugger
;;   ?     describe these keys

;; Unlike SLDB, the stepper does not take over a buffer of its own: the
;; source is the interface.  SLDB is one keystroke away when the whole
;; debugger is what you want.

;;; Code:

(require 'slime)
(require 'cl-lib)
(eval-and-compile
  (require 'macrostep nil t)
  ;; Use the bundled copy if macrostep is not separately installed.
  (require 'macrostep "../lib/macrostep"))

(define-slime-contrib slime-stepper
  "Step through code in the source buffer, Edebug style."
  (:authors "Luís Oliveira       <luismbo@gmail.com>")
  (:license "GPL")
  (:slime-dependencies slime-macrostep)
  (:swank-dependencies swank-tracking-printer swank-stepper-reader
                       swank-stepper-run swank-stepper-walk swank-stepper)
  (:on-load
   (add-hook 'slime-event-hooks 'slime-stepper-event-hook)
   (add-hook 'find-file-hook 'slime-stepper--reattach-buffer)
   ;; After macrostep's own hook, which sets the same variables.
   (add-hook 'slime-mode-hook 'slime-stepper--macrostep-hook t)
   ;; Not C-c C-s: slime-c-p-c has that for `slime-complete-form'.
   (define-key slime-mode-map (kbd "C-c M-s") 'slime-stepper-instrument-defun)
   ;; C-u C-M-x instruments, as it does in Edebug and in CIDER.  Plain
   ;; C-M-x goes on evaluating, and that is also how you take the
   ;; instrumentation off again.
   (setq slime-eval-defun-prefix-function 'slime-stepper-instrument-defun)
   (easy-menu-add-item slime-mode-map '(menu-bar SLIME Debugging)
                       ["Instrument definition for stepping"
                        slime-stepper-instrument-defun (slime-connected-p)]
                       "Create Trace Buffer"))
  (:on-unload
   (remove-hook 'slime-event-hooks 'slime-stepper-event-hook)
   (remove-hook 'find-file-hook 'slime-stepper--reattach-buffer)
   (remove-hook 'slime-mode-hook 'slime-stepper--macrostep-hook)
   (define-key slime-mode-map (kbd "C-c M-s") nil)
   (when (eq slime-eval-defun-prefix-function
             'slime-stepper-instrument-defun)
     (setq slime-eval-defun-prefix-function nil))))


;;;; Faces

(defgroup slime-stepper nil
  "Stepping through Lisp code in the source buffer."
  :prefix "slime-stepper-"
  :group 'slime)

(defface slime-stepper-current-face
  '((((background light)) :background "#dbe7f5" :extend nil)
    (((background dark)) :background "#28394f" :extend nil))
  "Face for the form the stepper is about to evaluate."
  :group 'slime-stepper)

(defface slime-stepper-instrumented-face
  '((((type graphic)) :box (:color "#c00" :line-width -1))
    (t :underline t :background "#800"))
  "Face for the name of a definition that has been instrumented.
Only the name: underlining the whole definition says the same thing far
more loudly, and an instrumented definition is one you are reading."
  :group 'slime-stepper)

(defface slime-stepper-stale-face
  '((((type graphic)) :box (:color "orange3" :line-width -1))
    (t :underline t :background "#630"))
  "Face for the name of an instrumented definition whose text has changed.
What runs is still the code as it was instrumented, and the stepper's
idea of where things are is the old text's."
  :group 'slime-stepper)

(defface slime-stepper-value-face
  '((((background light)) :background "grey90" :box (:line-width -1 :color "grey70"))
    (((background dark)) :background "grey20" :box (:line-width -1 :color "grey40")))
  "Face for the value shown beside the form the stepper stopped after."
  :group 'slime-stepper)

(defface slime-stepper-prompt-face
  '((t :underline t :inherit font-lock-builtin-face))
  "Face for the key of each command in the prompt above the definition."
  :group 'slime-stepper)

(defface slime-stepper-local-name-face
  '((t :inherit font-lock-variable-name-face))
  "Face for the name of a local variable the stepper shows."
  :group 'slime-stepper)

(defcustom slime-stepper-display-locals nil
  "Whether to show local variables at every stop.
Off, because most stops are about one value and the locals crowd it out.
Toggle it while stepping with \\[slime-stepper-toggle-locals], or ask for
them once with \\[slime-stepper-locals]."
  :type 'boolean
  :group 'slime-stepper)

(defcustom slime-stepper-prompt 'overlay
  "Where to list the stepper\='s keys while it is stopped.
`overlay\=' puts them above the definition, `minibuffer\=' beside the
value, t does both, and nil lists them nowhere."
  :type '(choice (const :tag "Above the definition" overlay)
                 (const :tag "In the minibuffer" minibuffer)
                 (const :tag "Both" t)
                 (const :tag "Nowhere" nil))
  :group 'slime-stepper)

(defcustom slime-stepper-use-overlays t
  "Whether to show the value beside the form that produced it.
When nil the value only goes to the minibuffer."
  :type 'boolean
  :group 'slime-stepper)

(defface slime-stepper-breakpoint-face
  '((((background light)) :background "#f6dcd6")
    (((background dark)) :background "#4a2a24"))
  "Face for a form carrying a breakpoint."
  :group 'slime-stepper)


;;;; Instrumented definitions
;;;
;;; A marker at the start of the text we sent to Lisp is all we need to
;;; turn the character offsets Lisp reports back into buffer positions.
;;; Using a marker means the mapping survives editing above the defun.

(cl-defstruct (slime-stepper-definition
               (:constructor slime-stepper-make-definition)
               (:conc-name slime-stepper-definition-))
  id name marker nodes overlay layers
  ;; Where to find it again when the buffer holding the marker has been
  ;; killed: the file, roughly where it was, and the text to look for.
  file position source
  ;; True once the text has been edited: what runs is no longer what is
  ;; on the screen, and the offsets are the old text's.
  stale
  ;; The overlay on the name, which is the visible half of OVERLAY.
  name-overlay
  ;; A buffer holding the definition as it was instrumented, made when
  ;; the file has been edited since.  See SLIME-STEPPER--SOURCE-BUFFER.
  source-buffer)

(cl-defstruct (slime-stepper-layer
               (:constructor slime-stepper-make-layer)
               (:conc-name slime-stepper-layer-))
  "One piece of text a definition's step points have offsets into: the
definition as written, or a macro expansion spliced into it."
  id chain text call parent nodes
  ;; While the layer is on screen, an overlay over the text it occupies
  ;; and the column it was indented to.  macrostep's collapse deletes
  ;; that text, which leaves the overlay empty -- that is how we know.
  overlay column)

(defvar slime-stepper--definitions '()
  "All instrumented definitions, keyed by the id Lisp gave them.")

(defvar slime-stepper--nodes (make-hash-table :test #'eql)
  "Step point id to the (DEFINITION . LAYER) it belongs to.")

(defun slime-stepper--definition (id)
  (cdr (assoc id slime-stepper--definitions)))

(defun slime-stepper--layer (definition id)
  (cl-find id (slime-stepper-definition-layers definition)
           :key #'slime-stepper-layer-id))

(defun slime-stepper--home-buffer (definition)
  "The buffer DEFINITION was instrumented from, reopening it if need be."
  (or (marker-buffer (slime-stepper-definition-marker definition))
      (slime-stepper--reattach definition)))

(defun slime-stepper--buffer (definition)
  "Where DEFINITION is to be stepped.
Its own buffer, unless the text there has been edited since it was
instrumented -- then a buffer holding the text that was."
  (let ((source (slime-stepper-definition-source-buffer definition)))
    (if (buffer-live-p source)
        source
      (slime-stepper--home-buffer definition))))

(defun slime-stepper--source-buffer (definition)
  "A buffer holding DEFINITION as it read when it was instrumented.

The file has been edited since, so the offsets Lisp reports are the old
text\='s and the highlight would land on whatever now occupies those
characters.  What runs is still the old code, so showing the old code is
not a consolation prize -- it is the only text the stepper\='s positions
mean anything in.  CIDER does the same.

Instrument the definition again to go back to stepping in the file."
  (let ((existing (slime-stepper-definition-source-buffer definition))
        (source (slime-stepper-definition-source definition)))
    (cond ((buffer-live-p existing) existing)
          ((null source) nil)
          (t
           (let ((package (let ((home (slime-stepper--home-buffer definition)))
                            (and (buffer-live-p home)
                                 (buffer-local-value 'slime-buffer-package
                                                     home))))
                 (buffer (generate-new-buffer
                          (format "*slime-stepper %s*"
                                  (slime-stepper-definition-name definition)))))
             (with-current-buffer buffer
               (delay-mode-hooks (lisp-mode))
               (when package (setq slime-buffer-package package))
               (insert source)
               (font-lock-ensure)
               (goto-char (point-min))
               (setq buffer-undo-list t))
             (setf (slime-stepper-definition-source-buffer definition) buffer)
             buffer)))))

(defun slime-stepper--drop-source-buffer (definition)
  "Let go of DEFINITION's stand-in buffer, if it has one."
  (let ((buffer (slime-stepper-definition-source-buffer definition)))
    (setf (slime-stepper-definition-source-buffer definition) nil)
    (when (buffer-live-p buffer) (kill-buffer buffer))))

(defun slime-stepper--reattach (definition)
  "Find DEFINITION again after its buffer was killed and visited afresh.
The marker died with the buffer; the file, the text, and roughly where
it was outlive it."
  (let* ((file (slime-stepper-definition-file definition))
         (buffer (and file (find-buffer-visiting file))))
    (when buffer
      (with-current-buffer buffer
        (let* ((source (slime-stepper-definition-source definition))
               (found t)
               (start (save-excursion
                        (goto-char (min (or (slime-stepper-definition-position
                                             definition)
                                            (point-min))
                                        (point-max)))
                        (beginning-of-line)
                        (or (and source
                                 (or (save-excursion
                                       (search-forward source nil t)
                                       (match-beginning 0))
                                     (save-excursion
                                       (goto-char (point-min))
                                       (search-forward source nil t)
                                       (match-beginning 0))))
                            (progn (setq found nil) (point))))))
          (when start
            (setf (slime-stepper-definition-marker definition)
                  (copy-marker start))
            (slime-stepper--mark definition)
            ;; The file changed while the buffer was closed: this is
            ;; roughly where it was, not where it is.
            (unless found (slime-stepper--mark-stale definition))
            buffer))))))

(defun slime-stepper--reattach-buffer ()
  "Mark up any instrumented definitions in the buffer just visited."
  (dolist (entry slime-stepper--definitions)
    (let ((definition (cdr entry)))
      (when (and (equal (slime-stepper-definition-file definition)
                        (buffer-file-name))
                 (not (marker-buffer (slime-stepper-definition-marker
                                      definition))))
        (slime-stepper--reattach definition)))))

(defun slime-stepper--layer-displayed-p (layer)
  "True while LAYER's text is in the buffer.
The outermost layer always is: it is the definition itself.

Whether an expansion is showing is macrostep's business, and its own
overlay is the thing to ask: collapsing puts the original text back
where the expansion was -- inside the region our overlay covers -- and
deletes only its own."
  (or (zerop (slime-stepper-layer-id layer))
      (let ((overlay (slime-stepper-layer-overlay layer)))
        (and (overlayp overlay)
             (buffer-live-p (overlay-buffer overlay))
             (with-current-buffer (overlay-buffer overlay)
               (cl-find-if (lambda (other)
                             (and (overlay-get other 'macrostep-original-text)
                                  (= (overlay-start other)
                                     (overlay-start overlay))))
                           (overlays-at (overlay-start overlay))))
             t))))

(defun slime-stepper--layer-length (layer)
  "How many characters LAYER's text occupies in the buffer."
  (let ((overlay (slime-stepper-layer-overlay layer)))
    (and (overlayp overlay) (- (overlay-end overlay) (overlay-start overlay)))))

(defun slime-stepper--node-in (layer id)
  (cl-find id (slime-stepper-layer-nodes layer)
           :key (lambda (node) (cl-getf node :id))))

(defun slime-stepper--expanded-call-p (definition node)
  "True if NODE's expansion is on screen, so NODE's own text is not."
  (cl-some (lambda (layer)
             (and (eql (slime-stepper-layer-call layer) (cl-getf node :id))
                  (slime-stepper--layer-displayed-p layer)))
           (slime-stepper-definition-layers definition)))

(defun slime-stepper--shift (definition layer offset)
  "How far OFFSET in LAYER's text has moved along.
Expansions on screen replace a macro call with text of another length,
so everything after them in the same layer sits further along than its
offset says."
  (let ((shift 0))
    (dolist (child (slime-stepper-definition-layers definition) shift)
      (when (and (eql (slime-stepper-layer-parent child)
                      (slime-stepper-layer-id layer))
                 (slime-stepper--layer-displayed-p child))
        (let ((call (slime-stepper--node-in layer (slime-stepper-layer-call child)))
              (length (slime-stepper--layer-length child)))
          (when (and call length (cl-getf call :end)
                     (<= (cl-getf call :end) offset))
            (cl-incf shift (- length (- (cl-getf call :end)
                                        (cl-getf call :start))))))))))

(defun slime-stepper--enclosing-range (definition node)
  "Where to point when NODE itself has nowhere to point.
Collapsing an expansion while stopped inside it leaves the stepper
somewhere the buffer no longer shows; the call whose expansion it is
does show, and is where the stepper is as far as the source goes."
  (let* ((entry (gethash (cl-getf node :id) slime-stepper--nodes))
         (layer (cdr entry)))
    (catch 'found
      (while (and layer (not (zerop (slime-stepper-layer-id layer))))
        (let* ((call-id (slime-stepper-layer-call layer))
               (parent (slime-stepper--layer
                        definition (or (slime-stepper-layer-parent layer) 0)))
               (call (and call-id parent
                          (slime-stepper--node-in parent call-id))))
          (unless call (throw 'found nil))
          (let ((range (slime-stepper--node-range definition call)))
            (when range (throw 'found range)))
          (setq layer parent)))
      nil)))

(defun slime-stepper--node-range (definition node)
  "Where NODE is, in the text that is on screen for it.
Returns the layer it is shown in and the two offsets into that layer's
text -- the expansion's own while the expansion is showing, the
definition's while it is not."
  (let* ((entry (gethash (cl-getf node :id) slime-stepper--nodes))
         (layer (cdr entry)))
    (cond
     ((and layer (slime-stepper--layer-displayed-p layer) (cl-getf node :start))
      (list layer (cl-getf node :start) (cl-getf node :end)))
     ((cl-getf node :source-start)
      (list (slime-stepper--layer definition 0)
            (cl-getf node :source-start) (cl-getf node :source-end)))
     (t nil))))

(defun slime-stepper--base (definition)
  "Where DEFINITION's text starts in the buffer it is being stepped in.
A stand-in buffer holds the definition and nothing else, so its text
starts at the beginning."
  (if (buffer-live-p (slime-stepper-definition-source-buffer definition))
      1
    (marker-position (slime-stepper-definition-marker definition))))

(defun slime-stepper--position (definition layer offset)
  "The buffer position OFFSET characters into LAYER's text.
Returns nil if the layer is not on screen."
  (let ((base (if (zerop (slime-stepper-layer-id layer))
                  (slime-stepper--base definition)
                (and (slime-stepper--layer-displayed-p layer)
                     (overlay-start (slime-stepper-layer-overlay layer)))))
        ;; Spliced text is indented to the column it was spliced at, so
        ;; every line of it after the first gained that many characters.
        (indent (let ((text (slime-stepper-layer-text layer))
                      (column (or (slime-stepper-layer-column layer) 0)))
                  (if (or (zerop column) (null text))
                      0
                    (* column (cl-count ?\n text
                                        :end (min offset (length text))))))))
    (when base
      (+ base offset indent (slime-stepper--shift definition layer offset)))))


;;;; Instrumenting

(defun slime-stepper-instrument-defun (&optional no-break)
  "Instrument the definition at point so that calling it steps.
With a prefix argument, instrument it without stopping on entry: the
definition then steps only where you set a breakpoint with \\[slime-stepper-toggle-breakpoint]."
  (interactive "P")
  (cl-destructuring-bind (start end) (slime-region-for-defun-at-point)
    (let ((string (buffer-substring-no-properties start end))
          (marker (copy-marker start))
          (buffer (current-buffer)))
      (slime-eval-async
          `(swank-stepper:instrument ,string
                                     ,(buffer-name)
                                     ,start
                                     ,(if no-break nil t))
        (lambda (result)
          (slime-dcase result
            ((:error message)
             (message "Cannot instrument this definition: %s" message))
            (t
             (with-current-buffer buffer
               (slime-stepper--register result marker)
               (message "%s instrumented, %d step point%s%s"
                        (cl-getf result :name)
                        (length (cl-getf result :nodes))
                        (if (= 1 (length (cl-getf result :nodes))) "" "s")
                        (if no-break "" "; the next call will stop"))))))))))

(defun slime-stepper--register (description marker &optional keep-layers)
  "Record what Lisp said about a definition it just instrumented.
KEEP-LAYERS carries over the display state of layers that are already on
screen, for when a definition is instrumented again to expand one more
macro call."
  (let* ((id (cl-getf description :id))
         (existing (slime-stepper--definition id))
         (layers (mapcar (lambda (plist)
                           (slime-stepper-make-layer
                            :id (cl-getf plist :id)
                            :chain (cl-getf plist :chain)
                            :text (cl-getf plist :text)
                            :call (cl-getf plist :call)
                            :parent (cl-getf plist :parent)
                            :nodes (cl-getf plist :nodes)))
                         (cl-getf description :layers)))
         (definition (slime-stepper-make-definition
                      :id id
                      :name (cl-getf description :name)
                      :marker marker
                      :nodes (cl-getf description :nodes)
                      :layers layers
                      :file (buffer-file-name (marker-buffer marker))
                      :position (marker-position marker)
                      :source (cl-getf description :source))))
    (when existing (slime-stepper--unmark existing))
    (dolist (layer layers)
      (let ((old (and keep-layers
                      ;; By chain, not by number: adding an expansion in
                      ;; the middle renumbers the ones after it.
                      (cl-find (slime-stepper-layer-chain layer) keep-layers
                               :key #'slime-stepper-layer-chain
                               :test #'equal))))
        (when old
          (setf (slime-stepper-layer-overlay layer)
                (slime-stepper-layer-overlay old)
                (slime-stepper-layer-column layer)
                (slime-stepper-layer-column old))))
      (dolist (node (slime-stepper-layer-nodes layer))
        (puthash (cl-getf node :id) (cons definition layer)
                 slime-stepper--nodes)))
    (setq slime-stepper--definitions
          (cons (cons id definition)
                (assq-delete-all id slime-stepper--definitions)))
    (slime-stepper--mark definition)
    definition))

(defun slime-stepper--mark (definition)
  "Underline an instrumented definition, so its state is visible."
  (let* ((nodes (slime-stepper-definition-nodes definition))
         (layer (slime-stepper--layer definition 0))
         (start (slime-stepper--position definition layer 0))
         ;; The definition's own coordinates: a node inside an expansion
         ;; has no place in the layer text unless the printer put it
         ;; there, but it does have one here if the user wrote it.
         (ends (delq nil (mapcar (lambda (n) (cl-getf n :source-end)) nodes)))
         (end (if ends
                  (slime-stepper--position definition layer (apply #'max ends))
                start))
         (overlay (make-overlay start end
                                (slime-stepper--home-buffer definition))))
    ;; The extent overlay carries no face: it is what holds the text
    ;; still while stepping and what notices an edit.  What the user
    ;; sees is the name, below.
    (overlay-put overlay 'slime-stepper t)
    (overlay-put overlay 'slime-stepper-definition definition)
    (overlay-put overlay 'modification-hooks
                 (list #'slime-stepper--note-edit))
    (overlay-put overlay 'help-echo
                 (format "%s is instrumented for stepping"
                         (slime-stepper-definition-name definition)))
    (setf (slime-stepper-definition-overlay definition) overlay)
    (slime-stepper--mark-name definition 'slime-stepper-instrumented-face)
    ;; Marking it afresh is the point at which it matches again.
    (setf (slime-stepper-definition-stale definition) nil)))

(defun slime-stepper--name-range (definition)
  "Where DEFINITION's name is in the buffer, as (START . END).
The second thing in the form: the name of a DEFUN, DEFMACRO or
DEFMETHOD, including a (SETF ...) name, which FORWARD-SEXP reads whole."
  (let* ((overlay (slime-stepper-definition-overlay definition))
         (start (and (overlayp overlay) (overlay-start overlay))))
    (when start
      (ignore-errors
        (save-excursion
          (goto-char start)
          (skip-chars-forward " \t\n")
          (when (eq (char-after) ?\()
            (forward-char 1)
            (forward-sexp 2)            ; the operator, then the name
            (let ((end (point)))
              (forward-sexp -1)
              (and (< (point) end) (cons (point) end)))))))))

(defun slime-stepper--mark-name (definition face)
  "Put FACE on DEFINITION's name, so its state shows without shouting."
  (let ((old (slime-stepper-definition-name-overlay definition))
        (range (slime-stepper--name-range definition)))
    (when (overlayp old) (delete-overlay old))
    (when range
      (let ((overlay (make-overlay (car range) (cdr range)
                                   (slime-stepper--home-buffer definition))))
        (overlay-put overlay 'face face)
        (overlay-put overlay 'slime-stepper t)
        (overlay-put overlay 'help-echo
                     (format "%s is instrumented for stepping"
                             (slime-stepper-definition-name definition)))
        (setf (slime-stepper-definition-name-overlay definition) overlay)))))

(defun slime-stepper--note-edit (overlay after-p _beg _end &optional _len)
  "Notice that an instrumented definition has been edited.
Macrostep's expanding and the stepper's own marking are silent
modifications, so neither of them lands here."
  (when after-p
    (let ((definition (overlay-get overlay 'slime-stepper-definition)))
      (when definition (slime-stepper--mark-stale definition)))))

(defun slime-stepper--mark-stale (definition)
  "Say that DEFINITION no longer matches the code that was instrumented."
  (unless (slime-stepper-definition-stale definition)
    (setf (slime-stepper-definition-stale definition) t)
    (slime-stepper--mark-name definition 'slime-stepper-stale-face)
    (let ((overlay (slime-stepper-definition-name-overlay definition)))
      (when (overlayp overlay)
        (overlay-put overlay 'help-echo
                     (format "%s was instrumented before this edit -- %s"
                             (slime-stepper-definition-name definition)
                             "instrument it again with C-c M-s"))))))

(defun slime-stepper--unmark (definition)
  (slime-stepper--drop-source-buffer definition)
  (dolist (overlay (list (slime-stepper-definition-overlay definition)
                         (slime-stepper-definition-name-overlay definition)))
    (when (overlayp overlay) (delete-overlay overlay))))

(defun slime-stepper--forget (definition)
  "Take DEFINITION's marks out of the buffer and off the books."
  (slime-stepper--unmark definition)
  (dolist (layer (slime-stepper-definition-layers definition))
    (let ((overlay (slime-stepper-layer-overlay layer)))
      (when (overlayp overlay) (delete-overlay overlay)))
    (dolist (node (slime-stepper-layer-nodes layer))
      (remhash (cl-getf node :id) slime-stepper--nodes)))
  (setq slime-stepper--definitions
        (assq-delete-all (slime-stepper-definition-id definition)
                         slime-stepper--definitions)))

(defun slime-stepper--lost (ids names)
  "Forget definitions whose instrumentation Lisp says is no longer installed.
Something redefined them -- C-c C-c, C-M-x, compiling the file, LOAD --
and took the instrumentation with it.  Stepping them would never stop,
so the marks come out rather than promise something that will not
happen."
  (let ((forgotten '()))
    (dolist (id ids)
      (let ((definition (slime-stepper--definition id)))
        (when definition
          (push definition forgotten)
          (slime-stepper--forget definition))))
    (when forgotten
      (message "%s no longer instrumented: %s"
               (if (cdr names) "Redefined, so" "Redefined, so it is")
               (mapconcat #'identity names ", ")))))

(defun slime-stepper-uninstrument-all ()
  "Put every instrumented definition back the way it was."
  (interactive)
  (slime-eval-async '(swank-stepper:uninstrument-all)
    (lambda (_)
      (mapc (lambda (entry) (slime-stepper--unmark (cdr entry)))
            slime-stepper--definitions)
      (setq slime-stepper--definitions '())
      (message "Nothing is instrumented any more."))))


;;;; Where the stepper is now

(defvar slime-stepper--overlay nil
  "Overlay on the form the stepper stopped at.")

(defvar slime-stepper--hit nil
  "The plist Lisp sent describing where it stopped.")

(defun slime-stepper--show (hit)
  "Highlight where Lisp stopped and hand the buffer to the stepper."
  (let* ((definition (slime-stepper--definition (cl-getf hit :definition)))
         ;; Edited since it was instrumented: step the text that was
         ;; instrumented, which is the only one the offsets fit.
         (_ (when (and definition
                       (slime-stepper-definition-stale definition))
              (slime-stepper--source-buffer definition)))
         (buffer (and definition (slime-stepper--buffer definition)))
         (layer (and definition
                     (slime-stepper--layer definition (or (cl-getf hit :layer) 0)))))
    (setq slime-stepper--hit hit)
    (cond
     ((or (not (buffer-live-p buffer)) (null layer))
      ;; The source is gone; say where we are and let the user drive on.
      (message "Stepping %s: %s" (cl-getf hit :name) (cl-getf hit :text)))
     (t
      (let* ((node (list :id (cl-getf hit :node)
                         :start (cl-getf hit :start)
                         :end (cl-getf hit :end)
                         :source-start (cl-getf hit :source-start)
                         :source-end (cl-getf hit :source-end)))
             (range (or (slime-stepper--node-range definition node)
                        ;; Nothing on screen for it: point at the call
                        ;; whose expansion it is in.
                        (slime-stepper--enclosing-range definition node)))
             (start (and range (slime-stepper--position
                                definition (nth 0 range) (nth 1 range))))
             (end (and range (slime-stepper--position
                              definition (nth 0 range) (nth 2 range)))))
        (if (not (and start end))
            (message "Stepping %s: %s" (cl-getf hit :name) (cl-getf hit :text))
          (pop-to-buffer buffer '(display-buffer-reuse-window))
          (goto-char start)
          (slime-stepper--move-overlay buffer start end)
          (slime-stepper--protect definition)
          (slime-stepper-mode 1)
          (slime-stepper--show-value (cl-getf hit :value))
          (slime-stepper--show-prompt definition)
          (if (slime-stepper-definition-stale definition)
              (message "%s has changed since it was instrumented: %s"
                       (slime-stepper-definition-name definition)
                       "stepping the code that was; C-u C-M-x to instrument again")
            (slime-stepper--echo hit))))))))

(defconst slime-stepper--fringe-arrow
  #(" " 0 1 (display (left-fringe right-triangle)))
  "Put in the fringe beside the form the stepper stopped after.")

(defun slime-stepper--move-overlay (buffer start end)
  (unless (overlayp slime-stepper--overlay)
    (setq slime-stepper--overlay (make-overlay 1 1)))
  (move-overlay slime-stepper--overlay start end buffer)
  (overlay-put slime-stepper--overlay 'face 'slime-stepper-current-face)
  (overlay-put slime-stepper--overlay 'before-string
               slime-stepper--fringe-arrow)
  (overlay-put slime-stepper--overlay 'priority 100))


;;;; What the stop looks like
;;;
;;; Three overlays, following CIDER: the form itself, the value beside
;;; it, and the keys above the definition.  The value is the reason to
;;; stop at all, so it goes where the eye already is rather than in the
;;; minibuffer, which the next message would take away.

(defvar slime-stepper--value-overlay nil
  "Overlay showing the value of the form the stepper stopped after.")

(defvar slime-stepper--prompt-overlay nil
  "Overlay listing the stepper's keys above the definition.")

(defcustom slime-stepper-prompt-commands
  '((?s . "step") (?n . "next") (?u . "up") (?i . "in") (?o . "out")
    (?h . "here") (?c . "continue") (?e . "eval") (?p . "inspect")
    (?l . "locals") (?m . "macroexpand") (?f . "finish") (?q . "quit"))
  "The commands the prompt lists, in the order it lists them.

Each is a key and the word standing for it, and the key is coloured
where it occurs in that word, so the list reads as words rather than as
a table of bindings.  A word that does not contain its own key is listed
without anything coloured, which tells the reader nothing -- pick a word
that has the letter in it.

Not every command is here.  The list sits above the definition and is
worth keeping to one line; \\[slime-stepper-help] has the rest."
  :type '(alist :key-type character :value-type (string :tag "word"))
  :group 'slime-stepper)

(defun slime-stepper--prompt ()
  "The keys, as one line of text, each key coloured in its word.

The whole line is given the `default\=' face first, because an overlay
string with no face of its own inherits the face of the text it sits
against -- here, the code below it.  The key\='s own face goes on after
that, one character at a time, so it wins where it applies.  Doing it
the other way round, which is the obvious way, paints over every key."
  (mapconcat
   (lambda (entry)
     (let* ((key (car entry))
            (word (propertize (copy-sequence (cdr entry)) 'face 'default))
            (at (cl-position key word)))
       (when at
         (put-text-property at (1+ at) 'face 'slime-stepper-prompt-face word))
       word))
   slime-stepper-prompt-commands (propertize " " 'face 'default)))

(defun slime-stepper--show-prompt (definition)
  "Put the keys above DEFINITION, where the eye is.

The overlay is moved rather than replaced.  Deleting it between one stop
and the next and making a new one leaves the line empty for as long as
the round trip takes, which reads as a flicker on every keystroke."
  (if (not (memq slime-stepper-prompt '(t overlay)))
      (slime-stepper--clear-prompt)
    (let* ((overlay (slime-stepper-definition-overlay definition))
           (start (and (overlayp overlay) (overlay-start overlay))))
      (when start
        (with-current-buffer (overlay-buffer overlay)
          (let ((line (save-excursion (goto-char start)
                                      (line-beginning-position))))
            (if (and (overlayp slime-stepper--prompt-overlay)
                     (overlay-buffer slime-stepper--prompt-overlay))
                (move-overlay slime-stepper--prompt-overlay line start
                              (current-buffer))
              (setq slime-stepper--prompt-overlay
                    (make-overlay line start))))
          (overlay-put slime-stepper--prompt-overlay 'before-string
                       (concat (slime-stepper--prompt)
                               (propertize "\n" 'face 'default))))))))

(defun slime-stepper--clear-prompt ()
  (when (overlayp slime-stepper--prompt-overlay)
    (delete-overlay slime-stepper--prompt-overlay))
  (setq slime-stepper--prompt-overlay nil))

(defun slime-stepper--show-value (value)
  "Show VALUE at the end of the line the stepper stopped on."
  (slime-stepper--clear-value)
  (when (and value slime-stepper-use-overlays
             (overlayp slime-stepper--overlay)
             (overlay-buffer slime-stepper--overlay))
    (with-current-buffer (overlay-buffer slime-stepper--overlay)
      (save-excursion
        (goto-char (overlay-end slime-stepper--overlay))
        (let* ((text (concat " => " (slime-stepper--fontify-value value) " "))
               (end (line-end-position)))
          (font-lock-prepend-text-property 0 (length text) 'face
                                           'slime-stepper-value-face text)
          ;; So point does not appear to sit inside the overlay text.
          (put-text-property 0 1 'cursor 0 text)
          (setq slime-stepper--value-overlay (make-overlay end end))
          (overlay-put slime-stepper--value-overlay 'after-string text)
          (overlay-put slime-stepper--value-overlay 'priority 100))))))

(defun slime-stepper--clear-value ()
  (when (overlayp slime-stepper--value-overlay)
    (delete-overlay slime-stepper--value-overlay))
  (setq slime-stepper--value-overlay nil))

(defun slime-stepper--fontify-value (value)
  "VALUE, coloured as Lisp would be."
  (or (ignore-errors (slime-font-lock-as-lisp value))
      value))

(defun slime-font-lock-as-lisp (string)
  "STRING with Lisp syntax highlighting applied."
  (with-temp-buffer
    (delay-mode-hooks (lisp-mode))
    (insert string)
    (font-lock-ensure)
    (buffer-string)))

(defun slime-stepper--format-locals (locals)
  "LOCALS as lines, names right-aligned and coloured."
  (if (null locals)
      "no locals"
    (let ((width (apply #'max (mapcar (lambda (l) (string-width (car l)))
                                      locals))))
      (mapconcat
       (lambda (local)
         (format (format "%%%ds = %%s" width)
                 (propertize (car local) 'face 'slime-stepper-local-name-face)
                 (slime-stepper--fontify-value (cadr local))))
       locals "\n"))))

(defun slime-stepper--echo (hit)
  (let* ((locals (cl-getf hit :locals))
         (value (cl-getf hit :value))
         (parts (delq nil
                      (list (when slime-stepper-display-locals
                              (slime-stepper--format-locals locals))
                            (when (memq slime-stepper-prompt '(t minibuffer))
                              (slime-stepper--prompt))
                            ;; The value is beside the form already
                            ;; unless overlays are off.
                            (when (and value (not slime-stepper-use-overlays))
                              (concat "=> " value))))))
    (if parts
        (message "%s" (mapconcat #'identity parts "\n"))
      (message "%s" (if value (concat "=> " value) "")))))

(defun slime-stepper--protect (definition)
  "Hold DEFINITION's text still while the stepper is stopped in it.
Editing it would only put the highlight in the wrong place -- but the
rest of the buffer is none of the stepper's business."
  (let ((overlay (slime-stepper-definition-overlay definition)))
    (when (and (overlayp overlay) (buffer-live-p (overlay-buffer overlay)))
      (with-current-buffer (overlay-buffer overlay)
        (with-silent-modifications
          (put-text-property (overlay-start overlay) (overlay-end overlay)
                             'read-only 'slime-stepper))))))

(defun slime-stepper--unprotect ()
  "Give back the text the stepper was holding still."
  (dolist (entry slime-stepper--definitions)
    (let* ((definition (cdr entry))
           (overlay (slime-stepper-definition-overlay definition)))
      (when (and (overlayp overlay) (buffer-live-p (overlay-buffer overlay)))
        (with-current-buffer (overlay-buffer overlay)
          (with-silent-modifications
            (remove-text-properties (overlay-start overlay)
                                    (overlay-end overlay)
                                    '(read-only nil))))))))

(defun slime-stepper--unhighlight ()
  "Forget where we were stopped, but stay in charge of the buffer.
Between one stop and the next the stepper is still running: its keys
have to keep working, and the definition stays held still.

The marks are deliberately left where they are.  Taking them down here
and putting them back at the next stop leaves the buffer bare for as
long as the round trip takes, which reads as a flicker on every
keystroke; the next stop moves them, and the end of the session takes
them away.  Until then, showing where the stepper last was is better
than showing nothing.  CIDER arrives at the same rule from the other
direction, removing its overlays only after redisplaying the new ones."
  (setq slime-stepper--hit nil))

(defun slime-stepper--clear-marks ()
  "Take down everything the stepper drew."
  (slime-stepper--clear-value)
  (slime-stepper--clear-prompt)
  (when (overlayp slime-stepper--overlay)
    (delete-overlay slime-stepper--overlay)))

(defun slime-stepper--hide ()
  "Hand the buffer back: the call being stepped is over."
  (slime-stepper--clear-marks)
  (slime-stepper--unhighlight)
  (slime-stepper--unprotect)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p slime-stepper-mode)
        (slime-stepper-mode -1)))))


;;;; Macro expansions
;;;
;;; Expanding a macro call inside an instrumented definition means
;;; instrumenting that definition again with the expansion compiled in --
;;; showing it alone would not let the stepper enter it.  The text Lisp
;;; sends back is the text the step points inside it were measured
;;; against, so what is on screen is what is running.
;;;
;;; Putting that text on screen is macrostep's job, through its own
;;; hooks: `e' expands, `c' collapses, and the expansion is highlighted
;;; the way macrostep highlights everything else.

(defvar-local slime-stepper--expanding nil
  "The layer being spliced in, while macrostep is doing the splicing.")

(defun slime-stepper--macrostep-hook ()
  "Take over macrostep's expansion inside instrumented definitions.
Installed after `macrostep-slime-mode-hook', which sets the same two
variables; outside an instrumented definition ours defer to it."
  (setq-local macrostep-expand-1-function #'slime-stepper--macrostep-expand-1)
  (setq-local macrostep-print-function #'slime-stepper--macrostep-print))

(defun slime-stepper--macrostep-expand-1 (sexp context)
  "What macrostep should show for the macro call at point.
Inside an instrumented definition that is the expansion the stepper has,
or one it asks Lisp to instrument; anywhere else, whatever macrostep
would have shown."
  (setq slime-stepper--expanding nil)
  (let ((node (slime-stepper--node-at-point)))
    (if (not (and node (eq (cl-getf node :kind) :macro)))
        (macrostep-slime-expand-1 sexp context)
      (let* ((entry (gethash (cl-getf node :id) slime-stepper--nodes))
             (definition (car entry))
             (layer (and definition
                         (slime-stepper--expansion-of definition
                                                      (cl-getf node :id)))))
        (unless (or layer (null definition))
          (setq layer (slime-stepper--request-expansion definition node)))
        (if (null layer)
            (macrostep-slime-expand-1 sexp context)
          (setq slime-stepper--expanding layer)
          (slime-stepper-layer-text layer))))))

(defun slime-stepper--expansion-of (definition node-id)
  "The layer holding the expansion of the step point NODE-ID, if any."
  (cl-find-if (lambda (layer)
                (eql (slime-stepper-layer-call layer) node-id))
              (slime-stepper-definition-layers definition)))

(defun slime-stepper--request-expansion (definition node)
  "Have Lisp instrument DEFINITION again, with NODE's call expanded."
  (let ((result (slime-eval `(swank-stepper:expand-node
                              ,(slime-stepper-definition-id definition)
                              ,(cl-getf node :id))))
        (marker (slime-stepper-definition-marker definition))
        (layers (slime-stepper-definition-layers definition)))
    (slime-dcase result
      ((:error message) (error "%s" message))
      (t
       (let* ((new (slime-stepper--register result marker layers))
              (layer (cl-find-if-not #'slime-stepper--layer-displayed-p
                                     (cdr (slime-stepper-definition-layers new)))))
         (unless layer (error "Lisp expanded nothing"))
         layer)))))

(defun slime-stepper--macrostep-print (result env)
  "Insert a stepper layer where macrostep asked, and note where it went.
Anything the stepper did not produce is macrostep's to insert."
  (let ((layer slime-stepper--expanding))
    (if (null layer)
        (macrostep-slime-insert result env)
      (let ((start (point))
            (column (current-column)))
        (insert result)
        (indent-rigidly start (point) column)
        (let ((overlay (make-overlay start (point) nil nil t)))
          (setf (slime-stepper-layer-overlay layer) overlay
                (slime-stepper-layer-column layer) column))
        (setq slime-stepper--expanding nil)))))

(defun slime-stepper--ensure-displayed (definition layer)
  "Put LAYER's text on screen if it is not there already."
  (unless (slime-stepper--layer-displayed-p layer)
    (let ((parent (slime-stepper--layer definition
                                        (or (slime-stepper-layer-parent layer) 0)))
          (call (slime-stepper-layer-call layer)))
      (when (and parent call)
        (slime-stepper--ensure-displayed definition parent)
        (let* ((node (cl-find call (slime-stepper-layer-nodes parent)
                              :key (lambda (n) (cl-getf n :id))))
               (start (and node (slime-stepper--position
                                 definition parent (cl-getf node :start)))))
          (when start
            (save-excursion
              (goto-char start)
              (let ((slime-stepper--expanding layer))
                (macrostep-expand)))))))))

(defun slime-stepper-expand-macro ()
  "Show the expansion of the macro call at point, and step through it.

Works in the middle of stepping.  The expansion was instrumented along
with the definition, so showing it is all it takes for the stepper to
start stopping inside it -- nothing is compiled, and the call on the
stack is the one you are already in.

Put it away again with \[slime-stepper-collapse-macro], and the stepper
stops stepping through what is no longer on screen."
  (interactive)
  (macrostep-expand)
  (slime-stepper--reshow))

(defun slime-stepper--reshow ()
  "Put the highlight back where the stepper is, in the text now on screen."
  (when slime-stepper--hit
    (let ((hit slime-stepper--hit))
      (slime-stepper--show hit))))

(defun slime-stepper-collapse-macro ()
  "Put away the macro expansion at point.
What is not on screen is not stepped through, so the stepper goes back
to stopping only at the forms you wrote."
  (interactive)
  (macrostep-collapse)
  (when (slime-connected-p)
    (slime-eval-async `(swank-stepper:set-visible
                        ',(slime-stepper--visible-layers))))
  (slime-stepper--reshow))


;;;; Events

(defun slime-stepper-event-hook (event)
  (slime-dcase event
    ((:stepper-hit hit)
     (slime-stepper--show hit)
     t)
    ((:stepper-done _level)
     ;; One stop is over; the session may not be.
     (slime-stepper--unhighlight)
     t)
    ((:stepper-finished)
     (slime-stepper--hide)
     t)
    ((:stepper-lost ids names)
     (slime-stepper--lost ids names)
     t)
    ((:stepper-message text)
     (message "%s" text)
     t)
    (t nil)))


;;;; Commands

(defun slime-stepper--visible-layers ()
  "Every expansion currently on screen, as (DEFINITION-ID LAYER-ID)."
  (let ((visible '()))
    (dolist (entry slime-stepper--definitions visible)
      (let ((definition (cdr entry)))
        (dolist (layer (slime-stepper-definition-layers definition))
          (when (and (not (zerop (slime-stepper-layer-id layer)))
                     (slime-stepper--layer-displayed-p layer))
            (push (list (slime-stepper-definition-id definition)
                        (slime-stepper-layer-id layer))
                  visible)))))))

(defun slime-stepper--send (command)
  "Answer the stopped thread with COMMAND and let it run on."
  (unless slime-stepper--hit
    (user-error "The stepper is not stopped anywhere"))
  (let ((thread (cl-getf slime-stepper--hit :thread)))
    (if (memq command '(:off :quit))
        (slime-stepper--hide)
      (slime-stepper--unhighlight))
    (slime-eval-async `(swank-stepper:stepper-command
                        ',command ',(slime-stepper--visible-layers))
      #'ignore
      nil
      thread)))

(defun slime-stepper-step () "Step into the current form."
  (interactive) (slime-stepper--send :into))

(defun slime-stepper-next () "Step over the current form."
  (interactive) (slime-stepper--send :next))

(defun slime-stepper-up () "Run until the form we are in is done."
  (interactive) (slime-stepper--send :up))

(defun slime-stepper-in () "Run until the next instrumented function is entered.
Behaves like `slime-stepper-next\=' if nothing instrumented is called."
  (interactive) (slime-stepper--send :in))

(defun slime-stepper-out () "Run until the current function returns."
  (interactive) (slime-stepper--send :out))

(defun slime-stepper-continue () "Run to the next breakpoint."
  (interactive) (slime-stepper--send :continue))

(defun slime-stepper-finish () "Finish the computation without stepping."
  (interactive) (slime-stepper--send :off))

(defun slime-stepper-quit () "Abandon the computation being stepped."
  (interactive) (slime-stepper--send :quit))

(defun slime-stepper-eval (string)
  "Evaluate STRING with the local variables of the step point in scope."
  (interactive (list (slime-read-from-minibuffer "Eval in this scope: ")))
  (slime-eval-async `(swank-stepper:stepper-eval ,string)
    (lambda (result) (message "=> %s" result))
    nil
    (cl-getf slime-stepper--hit :thread)))

(defun slime-stepper-eval-last-expression ()
  "Evaluate the form before point, in the scope of the step point.
Falls back to `slime-eval-last-expression\=' between stops, when there is
no scope to evaluate in."
  (interactive)
  (if slime-stepper--hit
      (slime-stepper-eval (slime-last-expression))
    (call-interactively 'slime-eval-last-expression)))

(defun slime-stepper-interactive-eval (string)
  "Evaluate STRING in the scope of the step point.
Falls back to `slime-interactive-eval\=' between stops."
  (interactive (list (slime-read-from-minibuffer "Eval in this scope: ")))
  (if slime-stepper--hit
      (slime-stepper-eval string)
    (slime-interactive-eval string)))

(defun slime-stepper-inspect (&optional prompt)
  "Open the inspector on the value the stepper is showing.
With a prefix argument, on the value of a form you type, evaluated in
the scope of the step point."
  (interactive "P")
  (unless slime-stepper--hit
    (user-error "The stepper is not stopped anywhere"))
  (let ((form (when prompt
                (slime-read-from-minibuffer "Inspect in this scope: "))))
    (slime-eval-async `(swank-stepper:stepper-inspect ,form)
      #'ignore
      nil
      (cl-getf slime-stepper--hit :thread))))

(defun slime-stepper-toggle-locals ()
  "Show or stop showing the local variables at every stop."
  (interactive)
  (setq slime-stepper-display-locals (not slime-stepper-display-locals))
  (if slime-stepper--hit
      (slime-stepper--echo slime-stepper--hit)
    (message "Locals will %sbe shown at each stop."
             (if slime-stepper-display-locals "" "not "))))

(defun slime-stepper-locals ()
  "Show the local variables at the step point in a buffer."
  (interactive)
  (slime-eval-async '(swank-stepper:stepper-locals)
    (lambda (locals)
      (slime-with-popup-buffer ((slime-buffer-name :stepper-locals)
                                :connection t)
        (if (null locals)
            (insert "No local variables here.\n")
          (dolist (local locals)
            (insert (format "%s = %s\n" (car local) (cadr local)))))
        (goto-char (point-min))))
    nil
    (cl-getf slime-stepper--hit :thread)))

(defun slime-stepper-debugger ()
  "Open SLDB at the step point, for a backtrace and the rest of SLIME's
debugger.  Quitting SLDB comes back here."
  (interactive)
  (slime-eval-async '(swank-stepper:stepper-debugger)
    #'ignore
    nil
    (cl-getf slime-stepper--hit :thread)))

(defun slime-stepper-here ()
  "Run on until the form at point, skipping the stops in between.
CIDER\='s @kbd{h}: put point where you want to be next and press this,
instead of stepping there.  It costs nothing here that the stepper does
not already do -- point already resolves to a step point, which is the
hard half of it."
  (interactive)
  (unless slime-stepper--hit
    (user-error "The stepper is not stopped anywhere"))
  (let ((node (slime-stepper--node-at-point)))
    (unless node
      (user-error "No instrumented form here"))
    (slime-stepper--send (list :here (cl-getf node :id)))))

(defun slime-stepper-inject (form)
  "Replace the value the stepper is showing with the value of FORM.
The form is evaluated in the scope of the step point, and what the
stepped form produced is thrown away: the rest of the computation sees
what you typed instead."
  (interactive
   (list (slime-read-from-minibuffer "Value to inject: ")))
  (unless slime-stepper--hit
    (user-error "The stepper is not stopped anywhere"))
  (slime-stepper--send (list :inject form)))

(defun slime-stepper-trace ()
  "Run on without stopping, printing each form and its value to the REPL."
  (interactive)
  (slime-stepper--send :trace))

(defun slime-stepper-toggle-breakpoint ()
  "Set or clear a breakpoint on the innermost step point at point."
  (interactive)
  (let ((node (slime-stepper--node-at-point)))
    (unless node
      (user-error "No instrumented form here"))
    (slime-eval-async `(swank-stepper:toggle-breakpoint ,(cl-getf node :id))
      (lambda (onp)
        (message (if onp "Breakpoint set." "Breakpoint cleared."))))))

(defun slime-stepper--node-at-point ()
  "The innermost step point covering point, if any.
Looks in every layer that is on screen, so a form inside a displayed
macro expansion counts."
  (let ((best nil))
    (dolist (entry slime-stepper--definitions)
      (let ((definition (cdr entry)))
        (when (eq (slime-stepper--buffer definition) (current-buffer))
          (dolist (layer (slime-stepper-definition-layers definition))
            (when (slime-stepper--layer-displayed-p layer)
              (dolist (node (slime-stepper-layer-nodes layer))
                ;; A call whose expansion is showing has no text of its
                ;; own in the buffer any more.  A result stop covers the
                ;; same characters as the form that produced the value,
                ;; and is not a form you can act on.
                (unless (or (eq (cl-getf node :kind) :result)
                            (slime-stepper--expanded-call-p definition node))
                (let* ((range (slime-stepper--node-range definition node))
                       (start (and range (slime-stepper--position
                                          definition (nth 0 range) (nth 1 range))))
                       (end (and range (slime-stepper--position
                                        definition (nth 0 range) (nth 2 range)))))
                  (when (and start end
                             (<= start (point)) (< (point) end)
                             (or (null best) (< (- end start) (cdr best))))
                    (setq best (cons node (- end start))))))))))))
    (car best)))

;;; The `?' menu
;;;
;;; transient ships with Emacs 28, but SLIME supports older ones and has
;;; no business acquiring a dependency for one keystroke.  So the menu
;;; is defined only if transient is there, and `slime-stepper-help'
;;; picks whichever exists.  EVAL keeps `transient-define-prefix' out of
;;; the byte-compiler's way on an Emacs that does not have it.

(require 'transient nil t)

(when (fboundp 'transient-define-prefix)
  (eval
   '(transient-define-prefix slime-stepper-menu ()
      "The stepper's commands."
      [:description
       (lambda ()
         (format "Stepping %s"
                 (or (cl-getf slime-stepper--hit :name) "")))
       ["Step by form"
        ("SPC" "on to the next stop" slime-stepper-step)
        ("n" "over this level" slime-stepper-next)
        ("u" "up out of this form" slime-stepper-up)
        ("h" "to point" slime-stepper-here)]
       ["Step by frame"
        ("i" "in to the next call" slime-stepper-in)
        ("o" "out of this function" slime-stepper-out)]
       ["Run"
        ("c" "to next breakpoint" slime-stepper-continue)
        ("t" "on, tracing" slime-stepper-trace)
        ("f" "to the end" slime-stepper-finish)
        ("q" "no further" slime-stepper-quit)]
       ["Look"
        ("e" "eval here" slime-stepper-eval)
        ("p" "inspect the value" slime-stepper-inspect)
        ("l" "show locals" slime-stepper-locals)
        ("L" "locals at every stop" slime-stepper-toggle-locals)
        ("d" "open SLDB" slime-stepper-debugger)]
       ["Change"
        ("j" "inject a value" slime-stepper-inject)
        ("b" "breakpoint here" slime-stepper-toggle-breakpoint)
        ("m" "expand macro" slime-stepper-expand-macro)
        ("M" "collapse macro" slime-stepper-collapse-macro)]])
   t))

(defun slime-stepper-help ()
  "Show the stepper's commands.
As a `transient\=' menu where transient is available -- it ships with
Emacs 28 -- and otherwise as a description of the keymap, which says the
same thing in the shape Emacs already uses for it."
  (interactive)
  (cond ((fboundp 'slime-stepper-menu) (call-interactively 'slime-stepper-menu))
        ((fboundp 'describe-keymap) (describe-keymap 'slime-stepper-mode-map))
        (t
         (message
          (concat "forms: SPC step  n next  u up  h here\n"
                  "frames: i in  o out\n"
                  "run: c continue  t trace  f finish  q quit\n"
                  "look: e eval  j inject  p inspect  l locals  L toggle locals\n"
                  "and: b breakpoint  m/M expand/collapse macro  d SLDB")))))


;;;; The minor mode
;;;
;;; The source buffer becomes the stepper's interface while it is
;;; stopped, so the keys have to win over whatever else is bound.  The
;;; buffer is read-only meanwhile: editing the text under the stepper
;;; would only put the highlight in the wrong place.

(defvar slime-stepper-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC") 'slime-stepper-step)
    (define-key map (kbd "s") 'slime-stepper-step)
    (define-key map (kbd "n") 'slime-stepper-next)
    (define-key map (kbd "u") 'slime-stepper-up)
    (define-key map (kbd "i") 'slime-stepper-in)
    (define-key map (kbd "o") 'slime-stepper-out)
    (define-key map (kbd "c") 'slime-stepper-continue)
    (define-key map (kbd "g") 'slime-stepper-continue)
    (define-key map (kbd "f") 'slime-stepper-finish)
    (define-key map (kbd "q") 'slime-stepper-quit)
    (define-key map (kbd "e") 'slime-stepper-eval)
    (define-key map (kbd "l") 'slime-stepper-locals)
    (define-key map (kbd "L") 'slime-stepper-toggle-locals)
    (define-key map (kbd "p") 'slime-stepper-inspect)
    (define-key map (kbd "h") 'slime-stepper-here)
    (define-key map (kbd "j") 'slime-stepper-inject)
    (define-key map (kbd "t") 'slime-stepper-trace)
    ;; The usual evaluation keys, scoped to the step point while it is
    ;; stopped.  CIDER does this with an override variable; a keymap
    ;; that is only active here does as well and leaves SLIME alone.
    (define-key map (kbd "C-x C-e") 'slime-stepper-eval-last-expression)
    (define-key map (kbd "C-c :") 'slime-stepper-interactive-eval)
    (define-key map (kbd "b") 'slime-stepper-toggle-breakpoint)
    (define-key map (kbd "d") 'slime-stepper-debugger)
    (define-key map (kbd "m") 'slime-stepper-expand-macro)
    (define-key map (kbd "M") 'slime-stepper-collapse-macro)
    (define-key map (kbd "?") 'slime-stepper-help)
    map)
  "Keymap in effect while the stepper is stopped in this buffer.")

(define-minor-mode slime-stepper-mode
  "Minor mode in a source buffer the stepper has stopped in.

The stepper's keys take over while it is on.  The definition being
stepped is held still (see `slime-stepper--protect'), but the rest of
the buffer is yours to edit.

\\{slime-stepper-mode-map}"
  :lighter " Step"
  :keymap slime-stepper-mode-map)

(provide 'slime-stepper)

;;; slime-stepper.el ends here
