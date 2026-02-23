(eval-and-compile
  (require 'slime))
(require 'cl-lib)

(define-slime-contrib slime-browse-class
  "SLIME class browser."
  (:authors "Luís Oliveira <lbo@siscog.pt>")
  (:license "GPL"))

(defvar slime-browse-class-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "q" 'quit-window)
    (define-key map (kbd "RET") 'slime-browse-class-inspect)
    (define-key map "n" 'slime-browse-class-next)
    (define-key map "p" 'slime-browse-class-prev)
    (define-key map (kbd "M-n") 'slime-browse-class-next-and-inspect)
    (define-key map (kbd "M-p") 'slime-browse-class-prev-and-inspect)
    (define-key map (kbd "TAB") 'slime-browse-class-toggle)
    map))

(define-derived-mode slime-browse-class-mode fundamental-mode
  "Class Browser" "SLIME mode for browsing classes hierarchies."
  (set-syntax-table lisp-mode-syntax-table)
  (read-only-mode 1)
  (setq-local truncate-lines t))

;; TODO: use defcustom
;; "▸ "
;; "▾ "
;; "• "

(defun slime-browse-class-next ()
  (interactive)
  (text-property-search-forward 'slime-browse-class-string t nil))

(defun slime-browse-class-prev ()
  (interactive)
  (text-property-search-backward 'slime-browse-class-string t nil)
  (text-property-search-backward 'slime-browse-class-string nil))

;; TODO: don't select inspector window
(defun slime-browse-class-next-and-inspect ()
  (interactive)
  (slime-browse-class-next)
  (slime-browse-class-inspect))

;; TODO: don't select inspector window
(defun slime-browse-class-prev-and-inspect ()
  (interactive)
  (slime-browse-class-prev)
  (slime-browse-class-inspect))

(defun slime-browse-class-inspect ()
  (interactive)
  (let ((class-name (get-text-property (point) 'slime-browse-class-name)))
    (when class-name
      (slime-eval-async `(swank:inspect-class ,class-name)
        (lambda (result)
          (switch-to-buffer-other-window (slime-inspector-buffer))
          (slime-open-inspector result))))))

(defun slime-browse-class-toggle ()
  (interactive)
  (cl-case (get-text-property (point) 'slime-browse-class-state)
    (:expanded
     (slime-browse-class--collapse))
    (:collapsed
     (slime-browse-class--expand nil))
    (:semi-expanded
     (slime-browse-class--expand t))))

(defvar slime-browse-class-leaf-icon "• ")
(defvar slime-browse-class-collapsed-icon "▸ ")
(defvar slime-browse-class-expanded-icon "▾ ")

;; TODO: refactor insertion.
(defun slime-browse-class--update-handle (icon)
  (beginning-of-line)
  (unless (get-text-property (point) 'slime-browse-class-handle)
    (text-property-search-forward 'slime-browse-class-handle t))
  (let ((properties (text-properties-at (point))))
    (delete-char (length icon))
    (insert-before-markers (apply #'propertize icon properties))))

(defun slime-browse-class--property (property)
  (or (get-text-property (point) property)
      (error "Failed to find %s" property)))

(defun slime-browse-class--collapse ()
  (let ((inhibit-read-only t)
        (depth (slime-browse-class--property 'slime-browse-class-depth)))
    (save-excursion
      (slime-browse-class--update-handle slime-browse-class-collapsed-icon)
      (put-text-property (line-beginning-position) (1+ (line-end-position))
                         'slime-browse-class-state :collapsed)
      (forward-line)
      (while (> (or (get-text-property (point) 'slime-browse-class-depth) -1)
                depth)
        (delete-region (line-beginning-position) (1+ (line-end-position)))))))

(defun slime-browse-class--expand (semi-expanded)
  (let* ((inhibit-read-only t)
         (depth (slime-browse-class--property 'slime-browse-class-depth))
         (parent-name (slime-browse-class--property 'slime-browse-class-name))
         (markers (get-text-property (point) 'slime-browse-class-markers))
         ;; FIXME: make this async; but take multiple keystrokes into account.
         (subclasses (slime-dcase (slime-eval `(swank:subclasses ,parent-name))
                       ((:error message) (user-error "%s" message))
                       ((:ok result) result))))
    (save-excursion
      (slime-browse-class--update-handle slime-browse-class-expanded-icon)
      (put-text-property (line-beginning-position) (1+ (line-end-position))
                         'slime-browse-class-state :expanded)
      (put-text-property (line-beginning-position) (1+ (line-end-position))
                         'slime-browse-class-markers nil)
      (end-of-line)
      (cl-loop for (class-name n-superclasses n-subclasses) in subclasses
               for marker = (cdr (assoc class-name markers))
               do (cond (marker
                         (goto-char (1- (marker-position marker)))
                         (set-marker marker nil))
                        (t
                         (let ((state (if (zerop n-subclasses) :leaf :collapsed)))
                           (slime-browse-class--insert-class
                            class-name (1+ depth) state n-superclasses))))))))

(defun slime-browse-class--insert-class (name depth state n-superclasses &optional markers)
  (slime-propertize-region (list 'slime-browse-class-depth depth
                                 'slime-browse-class-state state
                                 'slime-browse-class-name name
                                 'slime-browse-class-markers markers)
    (insert "\n")
    (insert (make-string (* 2 depth) ?\s))
    (insert (propertize (cl-ecase state
                          (:leaf slime-browse-class-leaf-icon)
                          (:collapsed slime-browse-class-collapsed-icon)
                          (:expanded slime-browse-class-expanded-icon)
                          (:semi-expanded slime-browse-class-collapsed-icon))
                        'face 'font-lock-keyword-face
                        'slime-browse-class-handle t))
    (insert (propertize name 'slime-browse-class-string t))
    (when (> n-superclasses 1)
      (insert (propertize (format " (%d)" n-superclasses)
                          'face 'font-lock-comment-face)))))

(defun slime-browse-class--insert-class-hierarchy (node depth &optional marker)
  (cl-destructuring-bind (name n-superclasses n-subclasses subclasses)
      node
    (let* ((state (cond ((zerop n-subclasses) :leaf)
                        ((/= n-subclasses (length subclasses)) :collapsed)
                        (t :expanded)))
           (markers (mapcar (lambda (_) (make-marker)) subclasses))
           (subclass->marker (cl-loop for subclass in subclasses
                                      for marker in markers
                                      collect (cons (cl-first subclass) marker))))
      (slime-browse-class--insert-class name depth state n-superclasses subclass->marker)
      (cl-loop for subclass in subclasses
               for marker in markers
               do (slime-browse-class--insert-class-hierarchy subclass (1+ depth) marker))
      (when marker
        (set-marker marker (1+ (point)))))))

(defun slime-browse-class--show-hierarchy (tree)
  (slime-browse-class--setup
   (slime-buffer-name :class-browser) (slime-current-package) "Class Browser"
   (lambda ()
     (save-excursion (insert "\n")) ; leave room for markers
     (slime-browse-class--insert-class-hierarchy tree 0))))

(defun slime-browse-class (class-name)
  "Browse the class hierarchy."
  (interactive (list (slime-read-symbol-name "Class Name: " t)))
  (slime-eval-async `(swank:superclass-hierarchy ,class-name)
    (lambda (result)
      (slime-dcase result
        ((:error message)
         (message "%s" message))
        ((:ok hierarchy)
         (slime-browse-class--show-hierarchy hierarchy)
         (goto-char (point-max))
         (slime-browse-class-prev))))))

(defun slime-browse-class--setup (buffer package title fn)
  (pop-to-buffer buffer)
  (slime-browse-class-mode)
  (setq-local slime-buffer-package package)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert title "\n")
    (save-excursion
      (funcall fn))))

(provide 'slime-browse-class)
