;;; slime-stepper.el --- step through Lisp code in the source buffer  -*- lexical-binding: t; -*-

;; Author: Luís Oliveira <luismbo@gmail.com>
;;
;; License: GNU GPL (same license as Emacs)

;;; Description:

;; A stepper that works the way Edebug does: instrument a definition
;; with `C-c C-s' and the next call to it stops in the source buffer,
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

(define-slime-contrib slime-stepper
  "Step through code in the source buffer, Edebug style."
  (:authors "Luís Oliveira       <luismbo@gmail.com>")
  (:license "GPL")
  (:swank-dependencies swank-stepper-reader swank-stepper-run
                       swank-stepper-walk swank-stepper)
  (:on-load
   (add-hook 'slime-event-hooks 'slime-stepper-event-hook)
   (define-key slime-mode-map (kbd "C-c C-s") 'slime-stepper-instrument-defun)
   (easy-menu-add-item slime-mode-map '(menu-bar SLIME Debugging)
                       ["Instrument definition for stepping"
                        slime-stepper-instrument-defun (slime-connected-p)]
                       "Create Trace Buffer"))
  (:on-unload
   (remove-hook 'slime-event-hooks 'slime-stepper-event-hook)))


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
  '((t :underline (:style wave :color "grey60")))
  "Face for a definition that has been instrumented."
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
  id name marker nodes overlay)

(defvar slime-stepper--definitions '()
  "All instrumented definitions, keyed by the id Lisp gave them.")

(defun slime-stepper--definition (id)
  (cdr (assoc id slime-stepper--definitions)))

(defun slime-stepper--position (definition offset)
  "The buffer position OFFSET characters into DEFINITION's source."
  (let ((marker (slime-stepper-definition-marker definition)))
    (+ (marker-position marker) offset)))

(defun slime-stepper--buffer (definition)
  (marker-buffer (slime-stepper-definition-marker definition)))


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

(defun slime-stepper--register (description marker)
  (let* ((id (cl-getf description :id))
         (existing (slime-stepper--definition id))
         (definition (slime-stepper-make-definition
                      :id id
                      :name (cl-getf description :name)
                      :marker marker
                      :nodes (cl-getf description :nodes))))
    (when existing (slime-stepper--unmark existing))
    (setq slime-stepper--definitions
          (cons (cons id definition)
                (assq-delete-all id slime-stepper--definitions)))
    (slime-stepper--mark definition)
    definition))

(defun slime-stepper--mark (definition)
  "Underline an instrumented definition, so its state is visible."
  (let* ((nodes (slime-stepper-definition-nodes definition))
         (start (slime-stepper--position definition 0))
         (end (if nodes
                  (slime-stepper--position
                   definition
                   (apply #'max (mapcar (lambda (n) (cl-getf n :end)) nodes)))
                start))
         (overlay (make-overlay start end (slime-stepper--buffer definition))))
    (overlay-put overlay 'face 'slime-stepper-instrumented-face)
    (overlay-put overlay 'slime-stepper t)
    (overlay-put overlay 'help-echo
                 (format "%s is instrumented for stepping"
                         (slime-stepper-definition-name definition)))
    (setf (slime-stepper-definition-overlay definition) overlay)))

(defun slime-stepper--unmark (definition)
  (let ((overlay (slime-stepper-definition-overlay definition)))
    (when (overlayp overlay) (delete-overlay overlay))))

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
         (buffer (and definition (slime-stepper--buffer definition))))
    (setq slime-stepper--hit hit)
    (cond
     ((not (buffer-live-p buffer))
      ;; The source is gone; say where we are and let the user drive on.
      (message "Stepping %s: %s" (cl-getf hit :name) (cl-getf hit :text)))
     (t
      (let ((start (slime-stepper--position definition (cl-getf hit :start)))
            (end (slime-stepper--position definition (cl-getf hit :end))))
        (pop-to-buffer buffer '(display-buffer-reuse-window))
        (goto-char start)
        (slime-stepper--move-overlay buffer start end)
        (slime-stepper-mode 1)
        (slime-stepper--echo hit))))))

(defun slime-stepper--move-overlay (buffer start end)
  (unless (overlayp slime-stepper--overlay)
    (setq slime-stepper--overlay (make-overlay 1 1)))
  (move-overlay slime-stepper--overlay start end buffer)
  (overlay-put slime-stepper--overlay 'face 'slime-stepper-current-face)
  (overlay-put slime-stepper--overlay 'priority 100))

(defun slime-stepper--echo (hit)
  (let ((locals (cl-getf hit :locals)))
    (message "%s  [SPC step, n next, o out, c continue, ? help]"
             (if locals
                 (mapconcat (lambda (local)
                              (format "%s = %s" (car local) (cadr local)))
                            locals "  ")
               "no locals"))))

(defun slime-stepper--hide ()
  (when (overlayp slime-stepper--overlay)
    (delete-overlay slime-stepper--overlay))
  (setq slime-stepper--hit nil)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p slime-stepper-mode)
        (slime-stepper-mode -1)))))


;;;; Events

(defun slime-stepper-event-hook (event)
  (slime-dcase event
    ((:stepper-hit hit)
     (slime-stepper--show hit)
     t)
    ((:stepper-done _level)
     (slime-stepper--hide)
     t)
    ((:stepper-return _node text)
     (when slime-stepper--hit (message "=> %s" text))
     t)
    ((:stepper-message text)
     (message "%s" text)
     t)
    (t nil)))


;;;; Commands

(defun slime-stepper--send (command)
  "Answer the stopped thread with COMMAND and let it run on."
  (unless slime-stepper--hit
    (user-error "The stepper is not stopped anywhere"))
  (let ((thread (cl-getf slime-stepper--hit :thread)))
    (slime-stepper--hide)
    (slime-eval-async `(swank-stepper:stepper-command ,command)
      #'ignore
      nil
      thread)))

(defun slime-stepper-step () "Step into the current form."
  (interactive) (slime-stepper--send :into))

(defun slime-stepper-next () "Step over the current form."
  (interactive) (slime-stepper--send :next))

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
  "The innermost step point covering point, if any."
  (let ((best nil))
    (dolist (entry slime-stepper--definitions best)
      (let ((definition (cdr entry)))
        (when (eq (slime-stepper--buffer definition) (current-buffer))
          (dolist (node (slime-stepper-definition-nodes definition))
            (let ((start (slime-stepper--position definition (cl-getf node :start)))
                  (end (slime-stepper--position definition (cl-getf node :end))))
              (when (and (<= start (point)) (< (point) end)
                         (or (null best)
                             (< (- end start) (cdr best))))
                (setq best (cons node (- end start)))))))))
    (car best)))

(defun slime-stepper-help ()
  "Describe the stepper's keys."
  (interactive)
  (message
   (concat "SPC step into  n step over  o out  c continue  f finish  q quit  "
           "e eval  l locals  b breakpoint  d SLDB")))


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
    (define-key map (kbd "o") 'slime-stepper-out)
    (define-key map (kbd "c") 'slime-stepper-continue)
    (define-key map (kbd "g") 'slime-stepper-continue)
    (define-key map (kbd "f") 'slime-stepper-finish)
    (define-key map (kbd "q") 'slime-stepper-quit)
    (define-key map (kbd "e") 'slime-stepper-eval)
    (define-key map (kbd "l") 'slime-stepper-locals)
    (define-key map (kbd "b") 'slime-stepper-toggle-breakpoint)
    (define-key map (kbd "d") 'slime-stepper-debugger)
    (define-key map (kbd "?") 'slime-stepper-help)
    (define-key map (kbd "h") 'slime-stepper-help)
    map)
  "Keymap in effect while the stepper is stopped in this buffer.")

(defvar-local slime-stepper--was-read-only nil
  "What `buffer-read-only' was before the stepper stopped here.")

(define-minor-mode slime-stepper-mode
  "Minor mode in a source buffer the stepper has stopped in.

\\{slime-stepper-mode-map}"
  :lighter " Step"
  :keymap slime-stepper-mode-map
  ;; Editing the text under the stepper would only put the highlight in
  ;; the wrong place, so hold the buffer still -- but give it back the
  ;; way we found it.
  (if slime-stepper-mode
      (setq slime-stepper--was-read-only buffer-read-only
            buffer-read-only t)
    (setq buffer-read-only slime-stepper--was-read-only)))

(provide 'slime-stepper)

;;; slime-stepper.el ends here
