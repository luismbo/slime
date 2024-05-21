;;;; -*- coding: utf-8-unix; lexical-binding: t -*-

(eval-and-compile
  (require 'slime))
(require 'cl-lib)

(define-slime-contrib slime-trace
  "Interactive trace."
  (:authors "António Leitão <antonio.menezes.leitao@gmail.com>"
            "Luís Oliveira <lbo@siscog.pt>")
  (:license "GPL")
  (:slime-dependencies slime-repl slime-presentations)
  (:swank-dependencies swank-trace))

;;;; Faces

(defgroup slime-trace nil
  "slime-trace options and faces."
  :prefix "slime-trace-"
  :group 'slime)

(defface slime-trace-depth-face
  '((t (:inherit shadow)))
  "Face for trace depth labels in trace entries, e.g. \"2:\"."
  :group 'slime-trace)

(defface slime-trace-traced-function-face
  '((t (:inherit font-lock-function-name-face)))
  "Face for function names in trace entries."
  :group 'slime-trace)

(defface slime-trace-return-face
  '((t (:inherit default)))
  "Face for the \"returned\" label in trace entries."
  :group 'slime-trace)

(defface slime-trace-thread-section-face
  '((t (:inherit sldb-section-face)))
  "Face for the thread name section header grouping trace entries
originating from the same thread."
  :group 'slime-trace)

(defface slime-trace-details-section-face
  '((t (:inherit sldb-section-face)))
  "Face for the thread name section header grouping trace entries
originating from the same thread."
  :group 'slime-trace)

(defface slime-trace-details-argument-name-face
  '((t (:inherit sldb-local-name-face)))
  "Face for the thread name section header grouping trace entries
originating from the same thread."
  :group 'slime-trace)

(defface slime-trace-details-return-value-number-face
  '((t (:inherit shadow)))
  "Face for the thread name section header grouping trace entries
originating from the same thread."
  :group 'slime-trace)

;;;; Custom variables

(defcustom slime-trace-scroll-to-bottom 'eob
  "Whether trace buffer should automatically scroll to the bottom
when new traces are displayed."
  :group 'slime-trace
  :type '(choice (const :tag "When point at end of buffer" eob)
                 (const :tag "Always" t)
                 (const :tag "Unless trace window is selected" unselected)
                 (const :tag "Never" nil)))

(defcustom slime-trace-display 'once
  "When should new traces cause the trace buffer to be displayed."
  :group 'slime-trace
  :type '(choice (const :tag "When the buffer is created" once)
                 (const :tag "Always" t)
                 (const :tag "Never" nil)))

;;;; slime-trace Mode

(defvar slime-trace-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slime-parent-map)
    (define-key map (kbd "C-k") 'slime-trace-clear-buffer)
    ;; (define-key map (kbd "M-RET") 'slime-trace-dialog-copy-down-to-repl)
    (define-key map (kbd "q") 'slime-trace-quit-window)
    (define-key map (kbd "TAB") 'slime-trace-toggle-trace-entry)
    (define-key map (kbd "<backtab>") 'slime-expand-trace-entries-below)
    (define-key map (kbd "<C-tab>") 'slime-expand-all-trace-entries)
    (define-key map (kbd "n") 'slime-trace-goto-next-trace-entry)
    (define-key map (kbd "p") 'slime-trace-goto-prev-trace-entry)
    (define-key map (kbd "M-n") 'slime-trace-goto-next-trace-entry-and-show-details)
    (define-key map (kbd "M-p") 'slime-trace-goto-prev-trace-entry-and-show-details)
    (define-key map (kbd "M-.") 'slime-trace-find-definition)
    (define-key map (kbd "v") 'slime-trace-find-definition)
    (define-key map (kbd "RET") 'slime-trace-details-at-point)
    (define-key map (kbd "M-RET") 'slime-trace-copy-call-to-repl)
    (define-key map (kbd "t") 'slime-trace-details-at-point)
    (define-key map (kbd "h") 'describe-mode)
    map))

(defvar-local slime-trace--thread-id->name 'unset)
(defvar-local slime-trace--thread-id->marker 'unset)
(defvar-local slime-trace--unseen-traces 'unset)

(define-derived-mode slime-trace-mode fundamental-mode
  "SLIME Trace" "Mode for displaying and interacting with TRACE output."
  (set-syntax-table lisp-mode-syntax-table)
  (read-only-mode 1)
  (setq-local slime-buffer-connection (slime-current-connection))
  ;; We could use `slime-set-truncate-lines' here, but we'd have to disable the
  ;; trace guide lines so that non-truncated lines would look acceptable.
  (setq-local truncate-lines t)
  (add-hook 'kill-buffer-hook 'slime-trace--clear-on-kill 0 t)
  (slime-trace--init))

;; Clear trace data when a slime-trace-mode buffer is killed, taking into
;; account that new traces may come in between sending the
;; swank-trace:clear-trace-call request and getting its response.
(defun slime-trace--clear-on-kill ()
  (when (slime-connection-open-p (slime-current-connection))
    (slime-trace--kill-details)
    ;; `slime-eval-async' unconditionally selects the current buffer when
    ;; processing the response, which we don't want since the current buffer is
    ;; about to killed, so use the lower-level `slime-rex' instead.
    (slime-rex () ('(swank-trace:clear-trace-calls))
      ((:ok _result)
       (let ((buffer (get-buffer (slime-trace--buffer-name))))
         ;; if a new trace buffer was created in the meantime, kill it since it
         ;; now contains stale data. (An alternative approach would be to set a
         ;; flag while we're clearing and ignore incoming traces in
         ;; `slime-trace--report'; this approach perhaps has the virtue of
         ;; containing this bit of complexity within this hook.)
         (when buffer
           (with-current-buffer buffer
             (remove-hook 'kill-buffer-hook 'slime-trace--clear-on-kill t)
             (kill-buffer buffer)))))
      ((:abort _condition)
       (message "Failed to clear trace calls in `slime-trace--clear-on-kill'.")))))

(defun slime-trace--init (&optional _result)
  (let ((inhibit-read-only t))
    (erase-buffer))
  (setq-local slime-trace--thread-id->name (make-hash-table :size 7))
  (setq-local slime-trace--thread-id->marker (make-hash-table :size 7))
  (setq-local slime-trace--unseen-traces 0))

(defun slime-trace--buffer-name (&optional kind)
  (format "*slime-trace%s %s*"
          (if (eq kind 'details)
              "-details"
            "")
          (slime-connection-name (slime-connection))))

;; TODO: associate buffers to connection objects (with an hashtable, for
;; instance) instead of mapping by name, which means they go stale when a
;; reconnect yields a new connection with the same name as previous connection.
(defun slime-trace--ensure-buffer (&optional kind)
  (let* ((name (slime-trace--buffer-name kind))
         (existing-buffer (get-buffer name)))
    (if existing-buffer
        (let ((connection (slime-current-connection)))
          (with-current-buffer existing-buffer
            (setq slime-buffer-connection connection))
          (cl-values existing-buffer nil))
      (with-current-buffer (get-buffer-create name)
        (cl-case kind
          (details (slime-trace-details-mode))
          (t (slime-trace-mode)))
        (cl-values (current-buffer) t)))))

;; TODO: review this kind argument
(defun slime-trace--ensure-visible (&optional kind)
  (cl-multiple-value-bind (buffer newly-created)
      (slime-trace--ensure-buffer kind)
    (when (and (or (eq kind 'details)
                   (cl-ecase slime-trace-display
                     ((t) t)
                     ((nil) nil)
                     (once newly-created)))
               (not (get-buffer-window buffer 'visible)))
      (display-buffer buffer))
    buffer))

(defun slime-trace ()
  (interactive)
  (pop-to-buffer (cl-nth-value 0 (slime-trace--ensure-buffer))))

(defun slime-trace--kill-details ()
  (let ((details (get-buffer (slime-trace--buffer-name 'details))))
    (when details
      (kill-buffer details))))

(defun slime-trace-quit-window ()
  (interactive)
  (slime-trace--kill-details)
  (quit-window))

(defun slime-trace-clear-buffer ()
  (interactive)
  (unless (derived-mode-p 'slime-trace-mode)
    (user-error "Not a SLIME Trace buffer"))
  (when (or (not (called-interactively-p 'any))
            (y-or-n-p "Clear trace buffer?"))
    (slime-trace--kill-details)
    (slime-eval-async '(swank-trace:clear-trace-calls)
      #'slime-trace--init)))

(defun slime-trace--delete-overlay (_overlay)
  (slime-trace--delete-overlays nil))

(defun slime-trace--delete-overlays (recursively)
  (dolist (o (overlays-at (point)))
    (when (eq (overlay-get o 'invisible) 'slime-trace)
      (when recursively
        (remove-overlays (overlay-start o) (overlay-end o) 'invisible 'slime-trace))
      (delete-overlay o))))

(defun slime-trace-toggle-trace-entry (&optional recursively)
  (interactive "P")
  (save-excursion
    (let ((depth (get-text-property (line-beginning-position) 'slime-trace-depth)))
      (when depth
        (if (invisible-p (point))
            (slime-trace--delete-overlays recursively)
          (let ((start (line-end-position))
                (next-match (text-property-search-forward 'slime-trace-depth nil nil t)))
            (when (and next-match (> (prop-match-value next-match) depth))
              (if (invisible-p (point))
                  (slime-trace--delete-overlays recursively)
                ;; FIXME: handle incomplete trees
                (let ((_end-match (text-property-search-forward 'slime-trace-depth depth))
                      (end (1- (point))))
                  (when recursively
                    (remove-overlays start end 'invisible 'slime-trace))
                  (let ((o (make-overlay start end)))
                    (overlay-put o 'evaporate t)
                    (overlay-put o 'invisible 'slime-trace)
                    (overlay-put o 'isearch-open-invisible t)
                    (overlay-put o 'after-string
                                 (format "\n%s···"
                                         (propertize (with-output-to-string
                                                       (dotimes (i depth)
                                                         (write-char (elt "· " (mod i 2)))
                                                         (write-char ?\s)))
                                                     'face 'slime-trace-depth-face)))
                    (overlay-put o 'isearch-open-invisible
                                 'slime-trace--delete-overlay)))))))))))

(defun slime-expand-all-trace-entries ()
  (interactive)
  (remove-overlays nil nil 'invisible 'slime-trace))

(defun slime-expand-trace-entries-below ()
  (interactive)
  (slime-trace-toggle-trace-entry t))

(defun slime-trace-goto-next-trace-entry (&optional details)
  (interactive)
  (cl-loop for match = (text-property-search-forward 'slime-trace-depth nil nil t)
           while (and match (invisible-p (point))))
  (when details
    (slime-trace-details-at-point)))

(defun slime-trace-goto-prev-trace-entry (&optional details)
  (interactive)
  (cl-loop for match = (text-property-search-backward 'slime-trace-depth nil nil t)
           while (and match (invisible-p (prop-match-end match)))
           finally (when match (goto-char (prop-match-end match))))
  (when details
    (slime-trace-details-at-point)))

(defun slime-trace-goto-next-trace-entry-and-show-details ()
  (interactive)
  (slime-trace-goto-next-trace-entry t))

(defun slime-trace-goto-prev-trace-entry-and-show-details ()
  (interactive)
  (slime-trace-goto-prev-trace-entry t))

;;;;

(defun slime-trace-insert-values (trace-id when values)
  (cl-loop for i from 0
           for value in values
           for presentation-id = (list :trace-call-value
                                       trace-id
                                       (cl-ecase when
                                         (:enter :argument)
                                         (:exit :return-value))
                                       i)
           do (progn
                (insert " ")
                (slime-insert-presentation value presentation-id))))

(defslimefun slime-trace--register-thread (tid name)
  (with-current-buffer (slime-trace--ensure-visible)
    (setf (gethash tid slime-trace--thread-id->name) name)
    (setf (gethash tid slime-trace--thread-id->marker) (make-marker))))

(defun slime-trace--indentation (depth)
  (with-output-to-string
    (dotimes (i depth)
      (write-char (elt "│ ┆ " (mod i 4))) ; ╎╲
      (write-char ?\s))))

(defun slime-trace--insert-thread-section-header (tid)
  (unless (eql (point) (point-min))
    (insert "\n"))
  (insert (propertize (format "%s (#%d)"
                              (gethash tid slime-trace--thread-id->name)
                              tid)
                      'face 'slime-trace-thread-section-face))
  (insert "\n"))

;; Determines whether we should scroll to the bottom of the slime trace buffer
;; according to the criterion chosen in `slime-trace-scroll-to-bottom'. Expects
;; the trace buffer to be the current-buffer.
(defun slime-trace--scroll-to-bottom-p ()
  (cl-ecase slime-trace-scroll-to-bottom
    ((t) t)
    ((nil) nil)
    (eob (eobp))
    (unselected (not (eq (current-buffer) (window-buffer))))))

;; Move point to the bottom and recenter its window.
(defun slime-trace--scroll-to-bottom ()
  (goto-char (point-max))
  (let ((win (get-buffer-window (current-buffer))))
    (when win
      (with-selected-window win
        (set-window-point win (point-max))
        (recenter -1)))))

(defun slime-trace--swank-trace-format (depth message)
  (cl-loop for lines = (split-string message "\n") then (cl-rest lines)
           while lines
           do (insert (cl-first lines))
           when (cl-rest lines)
           do (progn
                (insert "\n")
                (insert (format "%s%s"
                                (propertize (slime-trace--indentation depth)
                                            'face 'slime-trace-depth-face)
                                (make-string (+ 2 (cl-loop for i from 1
		                                           for n = depth then (/ n 10)
		                                           when (zerop n)
		                                           return i))
                                             ? ))))
           finally (insert "\n")))

(defslimefun slime-trace--report (trace-id thread-id depth what when value-strings)
  (with-current-buffer (slime-trace--ensure-visible)
    (unless (eq (current-buffer) (window-buffer))
      (cl-incf slime-trace--unseen-traces))
    (let ((scroll-to-bottom (slime-trace--scroll-to-bottom-p)))
      (save-excursion
        (let ((inhibit-read-only t)
              (marker (gethash thread-id slime-trace--thread-id->marker)))
          ;; TODO: robustify against unknown threads.
          (cond ((or (null (marker-position marker))
                     (and (zerop depth)
                          (eq when :enter)
                          (not (eql (point-max) (marker-position marker)))))
                 (goto-char (point-max))
                 (slime-trace--insert-thread-section-header thread-id))
                (t
                 (goto-char (marker-position marker))))
          (slime-propertize-region `(slime-trace-id ,trace-id)
            (insert
             (propertize (format "%s%d: " (slime-trace--indentation depth) depth)
                         'slime-trace-depth depth
                         'face 'slime-trace-depth-face))
            (cond ((eq what :swank-trace-format)
                   (slime-trace--swank-trace-format depth value-strings))
                  (t
                   (cl-ecase when
                     (:enter
                      (insert "(")
                      (insert (propertize what 'face 'slime-trace-traced-function-face)))
                     (:exit
                      (insert (propertize "returned" 'face 'slime-trace-return-face)))
                     (:non-local-exit
                      (insert (propertize "exited non-locally" 'face 'slime-trace-return-face))))
                   (slime-trace-insert-values trace-id when value-strings)
                   (when (eq when :enter)
                     (insert ")"))
                   (insert "\n"))))
          (move-marker marker (point))))
      (when scroll-to-bottom
        (slime-trace--scroll-to-bottom)))))

;; TODO: refactor against `sldb-show-frame-source'.
(defun slime-trace-find-definition ()
  (interactive)
  (let ((trace-id (get-text-property (point) 'slime-trace-id)))
    (unless trace-id
      (user-error "No trace at point"))
    (slime-eval-async
        `(swank-trace:trace-source-location ,trace-id)
      (lambda (source-location)
        (slime-dcase source-location
          ((:error message)
           (message "%s" message)
           (ding))
          (t
           (if source-location
               (slime-show-source-location source-location t nil)
               (user-error "Definition not found"))))))))

(defun slime-trace-copy-call-to-repl ()
  (interactive)
  (let ((trace-id (get-text-property (point) 'slime-trace-id)))
    (unless trace-id
      (user-error "No trace at point"))
    (slime-eval-async `(swank-trace:call-for-repl ,trace-id)
      (lambda (result)
        (slime-dcase result
          ((:call fn &rest arguments)
           (unless (eql major-mode 'slime-repl-mode)
             (slime-switch-to-output-buffer))
           (unless (>= (point) slime-repl-prompt-start-mark)
             (goto-char (point-max)))
           (insert "(")
           (insert fn)
           (cl-loop for (presentation-id . value) in arguments
                    do (progn
                         (insert " ")
                         (slime-insert-presentation value presentation-id)))
           (insert ")"))
          (t
           (user-error "Unable to copy call to REPL.")))))))

;;;; Trace details

(defun slime-trace-details-at-point ()
  (interactive)
  (let ((trace-id (get-text-property (point) 'slime-trace-id)))
    (unless trace-id
      (user-error "No trace at point"))
    (slime-eval-async `(swank-trace:trace-details ,trace-id)
      #'slime-trace--show-details)))

(defvar slime-trace-details-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map slime-parent-map)
    (define-key map (kbd "v") 'slime-trace-details-show-backtrace-source)
    (define-key map (kbd "q") 'quit-window)
    (define-key map (kbd "h") 'describe-mode)
    (define-key map (kbd "M-.") 'slime-trace-details-find-definition)
    map))

(defvar-local slime-trace-details--trace-id 'unset)

(define-derived-mode slime-trace-details-mode fundamental-mode
  "SLIME Trace Details" "Mode for displaying and interacting with TRACE calls."
  (setq-local slime-buffer-connection (slime-current-connection))
  (set-syntax-table lisp-mode-syntax-table)
  (read-only-mode 1)
  (slime-set-truncate-lines))

(defun slime-trace--insert-section (name &optional first)
  (unless first
    (insert "\n"))
  (slime-propertize-region '(face slime-trace-details-section-face)
    (insert name))
  (insert "\n"))

(defun slime-trace--show-details (info)
  (with-current-buffer (slime-trace--ensure-visible 'details)
    (let ((inhibit-read-only t)
          (trace-id (plist-get info :id)))
      (erase-buffer)
      (save-excursion
       (setq-local slime-trace-details--trace-id trace-id)
       (slime-trace--insert-section "Call" t)
       (let ((ellapsed-time (plist-get info :ellapsed-time))
             (what (propertize (plist-get info :what)
                               'face 'slime-trace-traced-function-face)))
         (if ellapsed-time
             (insert (format "  %s took %s seconds.\n" what ellapsed-time))
           (insert (format "  %s has not yet returned.\n" what))))
       (slime-trace--insert-section "Arguments")
       (let ((arguments (plist-get info :arguments)))
         (if arguments
             (cl-loop for (name value argument-id) in arguments
                      for pid = (list :trace-call-value trace-id :argument argument-id)
                      do (progn
                           (insert "  ")
                           (when name
                             (insert (format "%s = " (propertize name 'face 'slime-trace-details-argument-name-face))))
                           (slime-insert-presentation value pid)
                           (insert "\n")))
           (insert "  none\n")))
       (let ((return-values (plist-get info :return-values)))
         (unless (eq return-values :still-inside)
           (slime-trace--insert-section "Return values")
           (if return-values
               (cl-loop for n from 0
                        for value in return-values
                        for pid = (list :trace-call-value trace-id :return-value n)
                        do (progn
                             (insert (propertize (format "  %d: " n)
                                                 'face 'slime-trace-details-return-value-number-face))
                             (slime-insert-presentation value pid)
                             (insert "\n")))
             (insert "  none\n"))))
       (slime-trace--insert-section (format "Backtrace: %s (#%d)"
                                            (plist-get info :thread-name)
                                            (plist-get info :thread-id)))
       (cl-loop for i from 0
                for fn in (plist-get info :backtrace)
                do (slime-propertize-region `(slime-trace-frame-number ,i)
                     (insert (format "  %s\n" fn))))))))

;; TODO: refactor against `sldb-show-frame-source'.
(defun slime-trace-details-show-backtrace-source (&optional frame-number)
  (interactive (list (get-text-property (point) 'slime-trace-frame-number)))
  (unless frame-number
    (user-error "No backtrace at point."))
  (slime-eval-async
      `(swank-trace:backtrace-source-location ,slime-trace-details--trace-id
                                              ,frame-number)
    (lambda (source-location)
      (slime-dcase source-location
        ((:error message)
         (message "%s" message)
         (ding))
        (t
         (slime-show-source-location source-location t nil))))))

;; TODO: refactor against `sldb-show-frame-source'.
(defun slime-trace-details-find-definition ()
  (interactive)
  (slime-eval-async
      `(swank-trace:trace-source-location ,slime-trace-details--trace-id)
    (lambda (source-location)
      (slime-dcase source-location
        ((:error message)
         (message "%s" message)
         (ding))
        (t
         (if source-location
             (slime-show-source-location source-location t nil)
           (user-error "Definition not found")))))))

;; (easy-menu-define slime-trace-dialog--menubar (list slime-trace-dialog-minor-mode-map
;;                                                     slime-trace-dialog-mode-map)
;;   "A menu for accessing some features of SLIME's Trace Dialog"
;;   (let* ((in-dialog '(eq major-mode 'slime-trace-dialog-mode))
;;          (dialog-live `(and ,in-dialog
;;                             (memq slime-buffer-connection slime-net-processes)))
;;          (connected '(slime-connected-p)))
;;     `("Trace"
;;       ["Toggle trace" slime-trace-dialog-toggle-trace ,connected]
;;       ["Trace complex spec" slime-trace-dialog-toggle-complex-trace ,connected]
;;       ["Trace all methods" slime-trace-dialog-toggle-trace-all-methods
;;        :active ,connected :style toggle :selected (slime-trace-dialog-trace-all-methods-p)]
;;       ["Include backtrace" slime-trace-dialog-toggle-include-backtrace
;;        :active ,connected :style toggle :selected (slime-trace-dialog-include-backtrace-p)]
;;       ["Open Trace dialog" slime-trace-dialog (and ,connected (not ,in-dialog))]
;;       "--"
;;       [ "Refresh traces and progress" slime-trace-dialog-fetch-status ,dialog-live]
;;       [ "Fetch next batch" slime-trace-dialog-fetch-traces ,dialog-live]
;;       [ "Clear all fetched traces" slime-trace-dialog-clear-fetched-traces ,dialog-live]
;;       [ "Toggle details" slime-trace-dialog-hide-details-mode ,in-dialog]
;;       [ "Toggle autofollow" slime-trace-dialog-autofollow-mode ,in-dialog])))

;;;; Mode line

(defface slime-trace-mode-line
  '((t (:inherit font-lock-function-name-face)))
  "Face for displaying unseen trace count in SLIME's mode line."
  :group 'slime-trace)

(defvar slime-trace--mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] 'slime-trace)
    map))

(defvar slime-trace--mode-line-help
  "mouse-1: go to trace buffer")

(defun slime-trace--mode-line-unseen-traces ()
  (let ((trace-buffer (get-buffer (slime-trace--buffer-name))))
    (when trace-buffer
      (with-current-buffer trace-buffer
        (when (cl-plusp slime-trace--unseen-traces)
          `(" "
            (:propertize ,(number-to-string slime-trace--unseen-traces)
                         face slime-trace-mode-line
                         help-echo ,slime-trace--mode-line-help
                         mouse-face mode-line-highlight
                         keymap ,slime-trace--mode-line-map)))))))

(add-to-list 'slime-mode-line-extra
             '(:eval (slime-trace--mode-line-unseen-traces)))

(defun slime-trace--maybe-mark-traces-seen ()
  (with-current-buffer (window-buffer)
    (unless (eq slime-trace--unseen-traces 'unset)
      (setq-local slime-trace--unseen-traces 0))))

(add-to-list 'buffer-list-update-hook 'slime-trace--maybe-mark-traces-seen)

(provide 'slime-trace)
