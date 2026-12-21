;;;; -*- lexical-binding: t -*-

;;; Commentary:

;; Integration with SBCL's sb-sprof: start and stop profiling, and see
;; the profile in a report of its call graph, or in the call tree, flame
;; graph and other views of the eprof package.  For those, this fetches
;; every sampled stack from Lisp, through `swank-sprof:get-profile', and
;; gives it to eprof with a backend that asks Lisp for the sources and
;; disassemblies of functions.
;;
;; eprof is a package of its own: install it from
;; <https://github.com/luismbo/eprof>, or put it in `load-path'.  Without
;; it, this contrib loads, but its views say that it is missing.

;;; Code:

(require 'slime)
(require 'cl-lib)
(require 'eprof nil t)

(define-slime-contrib slime-sprof
  "Integration with SBCL's sb-sprof, and views of its profiles."
  (:authors "Juho Snellman"
            "Stas Boukarev"
            "Luís Oliveira")
  (:license "MIT")
  (:swank-dependencies swank-sprof)
  (:on-load
   (slime-sprof--add-to-slime-menu)))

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

;;;; Profile views, with eprof

(declare-function eprof-add-profile "eprof")
(declare-function eprof-parse-profile "eprof")
(declare-function eprof-call-tree "eprof")
(declare-function eprof-function-list "eprof")
(declare-function eprof-flame-graph "eprof")
(declare-function eprof-stack-chart "eprof")
(declare-function eprof-marker-chart "eprof")
(declare-function eprof-marker-table "eprof")
(declare-function eprof-firefox-profiler "eprof")
(declare-function eprof-speedscope "eprof")
(declare-function eprof-find-file "eprof")
(declare-function eprof-profile-locations "eprof")
(declare-function eprof-profile-functions "eprof")
(defvar eprof-source-backends)
(defvar eprof--view)

;;;; SLIME's menu

(defun slime-sprof--add-to-slime-menu ()
  "Add the profiler's commands to SLIME's Profiling menu, once."
  (let* ((sbcl '(and (slime-connected-p)
                     (equal (slime-lisp-implementation-type) "SBCL")))
         (items `([ "Start sb-sprof" slime-sprof-start ,sbcl ]
                  [ "Stop sb-sprof" slime-sprof-stop ,sbcl ]
                  [ "Report sb-sprof" slime-sprof-report ,sbcl ]
                  [ "Explore Profile" slime-sprof-call-tree ,sbcl ]
                  [ "Load Profile..." slime-sprof-load-profile t ]))
         (menu (assoc "Profiling" slime-easy-menu))
         (others (cl-remove-if (lambda (item)
                                 (and (vectorp item)
                                      (string-prefix-p
                                       "slime-sprof-"
                                       (symbol-name (aref item 1)))))
                               (cdr menu)))
         (keymap (slime-sprof--slime-mode-menu)))
    (while (equal (car (last others)) "--")
      (setq others (butlast others)))
    ;; Copy ITEMS, which may be changed destructively.
    (setcdr menu (append others '("--") (copy-sequence items)))
    ;; The REPL's menu is made from this list later, but `slime-mode''s
    ;; was made when slime.el was loaded.
    (unless (easy-menu-item-present-p keymap '("Profiling")
                                      "Start sb-sprof")
      (easy-menu-add-item keymap '("Profiling") "--"))
    (dolist (item items)
      (easy-menu-add-item keymap '("Profiling") item))))

(defun slime-sprof--slime-mode-menu ()
  "Return the keymap of SLIME's menu in `slime-mode'."
  ;; Emacs 28 and later name its key in lower case.
  (let ((menu (or (lookup-key slime-mode-map [menu-bar slime])
                  (lookup-key slime-mode-map [menu-bar SLIME]))))
    (if (keymapp menu) menu (indirect-function menu))))

;;;; Fetching profiles

(defun slime-sprof--need-eprof ()
  "Signal an error unless eprof is loaded or can be."
  (unless (require 'eprof nil t)
    (user-error "The profile views need the eprof package: \
see https://github.com/luismbo/eprof")))

(cl-defstruct (slime-sprof-backend
               (:constructor slime-sprof--make-backend (connection))
               (:copier nil))
  "Where a profile fetched from Lisp came from, for eprof.
CONNECTION is the SLIME connection, or nil for a profile loaded from a
file."
  connection)

(defun slime-sprof--fetch (continuation)
  "Fetch the last profile from Lisp and call CONTINUATION with it.
CONTINUATION takes an eprof profile."
  (slime-sprof--need-eprof)
  (message "Fetching profile...")
  (slime-eval-async '(swank-sprof:get-profile)
    (lambda (data)
      (if (null data)
          (message "No profiling data")
        (message "Fetching profile...done")
        (funcall continuation (eprof-parse-profile data))))))

(defun slime-sprof--call-view (command reload)
  "Call COMMAND, an eprof view command, on the last profile from Lisp.
Fetch it from Lisp first, unless RELOAD is nil and the current buffer
is a profile view, where COMMAND shows its profile.  The profile is
named after the connection, so that it replaces the last one fetched
from it."
  (slime-sprof--need-eprof)
  (if (and (not reload) eprof--view)
      (call-interactively command)
    (let ((connection (slime-connection)))
      (slime-sprof--fetch
       (lambda (profile)
         (eprof-add-profile profile
                            :name (slime-connection-name connection)
                            :backend (slime-sprof--make-backend connection))
         ;; Outside the views, the commands show the profile just added.
         (with-temp-buffer
           (call-interactively command)))))))

(defun slime-sprof-call-tree (&optional reload)
  "Show the call tree of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-call-tree'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-call-tree reload))

(defun slime-sprof-function-list (&optional reload)
  "Show the functions of the last profile, with their samples.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-function-list'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-function-list reload))

(defun slime-sprof-flame-graph (&optional reload)
  "Show the flame graph of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-flame-graph'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-flame-graph reload))

(defun slime-sprof-stack-chart (&optional reload)
  "Show the stack chart of the last profile.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-stack-chart'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-stack-chart reload))

(defun slime-sprof-marker-chart (&optional reload)
  "Show the marker chart of the last profile.
Markers are garbage collections, calls to functions traced with TRACE,
and the WITH-MARKER forms of sb-sprof.  They need an SBCL whose sb-sprof
records them.  Called from outside the profile views, or with prefix
argument RELOAD, fetch the profile from Lisp first.  See
`eprof-marker-chart'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-marker-chart reload))

(defun slime-sprof-marker-table (&optional reload)
  "Show the markers of the last profile in a table.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-marker-table'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-marker-table reload))

(defun slime-sprof-firefox-profiler (&optional reload)
  "Open the last profile in the Firefox Profiler, in a web browser.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-firefox-profiler'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-firefox-profiler reload))

(defun slime-sprof-speedscope (&optional reload)
  "Open the last profile in speedscope, in a web browser.
Called from outside the profile views, or with prefix argument RELOAD,
fetch the profile from Lisp first.  See `eprof-speedscope'."
  (interactive "P")
  (slime-sprof--call-view #'eprof-speedscope reload))

(defun slime-sprof-load-profile (file)
  "Load a profile saved with `eprof-export' from FILE, and show it.
See `eprof-find-file'."
  (interactive (progn (slime-sprof--need-eprof)
                      (list (read-file-name "Load profile: " nil nil t))))
  (slime-sprof--need-eprof)
  (eprof-find-file file))

(defun slime-sprof-demo ()
  "Profile a demo program in Lisp, and show its call tree.
The program runs for a few seconds, with three threads that compute,
sleep and wait for each other, so that every view has something to show.
It is profiled by wall-clock time, as by \\[slime-sprof-start-time].
This replaces the last profile in Lisp, and needs SBCL."
  (interactive)
  (slime-sprof--need-eprof)
  (message "Profiling the demo program...")
  (slime-eval-async '(swank-sprof:profile-demo)
    (lambda (_)
      (slime-sprof-call-tree t))))

;;;; The backend
;;;
;;; Profiles fetched from Lisp have a backend with their connection, which
;;; asks Lisp for sources and disassemblies.  Those loaded from files have
;;; one without, which uses the files and lines saved with them, or looks
;;; up definitions by name in the current Lisp.  The source locations that
;;; Lisp gives are as Swank describes them: (:location BUFFER POSITION
;;; HINTS) or (:error MESSAGE).  Those in files are (:file FILE :line LINE).

(defun slime-sprof--live-connection (backend)
  "Return BACKEND's connection if it is still open, else nil."
  (let ((connection (slime-sprof-backend-connection backend)))
    (and connection (process-live-p connection) connection)))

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

(defun slime-sprof--definition-name (name)
  "Return the name to look up the definition of NAME, a profile frame.
Drop the suffix that tells functions with the same name apart, and for
a local function or lambda, \"(FLET F :IN G)\", return G's name."
  (let ((name (replace-regexp-in-string " <[0-9]+>\\'" "" name)))
    (if (string-match "\\`(.* :IN \\(.*\\))\\'" name)
        (match-string 1 name)
      name)))

(defun slime-sprof--find-definition-by-name (profile f)
  "Look up the definition of function F of PROFILE by name, in the
current Lisp.  Return nil if F has no name to look up or there is no
Lisp."
  (cl-destructuring-bind (name _package kind)
      (aref (eprof-profile-functions profile) f)
    (when (and (slime-connected-p) (eq kind :lisp))
      (setq name (slime-sprof--definition-name name))
      (message "Looking up %s in %s" name (slime-connection-name))
      (slime-edit-definition name 'window)
      t)))

(defun slime-sprof--location-file (location)
  "Return the file of source LOCATION, as Lisp names it, or nil."
  (pcase location
    (`(:file ,file . ,_) file)
    (`(:location (:file ,file) . ,_) file)
    (`(:location (:buffer-and-file ,_ ,file) . ,_) file)))

(defun slime-sprof--location-lines (locations)
  "Return a vector with the line of each of LOCATIONS in its file, or nil.
Lines are only known for the files on this machine, or if they were saved
with the profile."
  (let ((lines (make-vector (length locations) nil))
        (files (make-hash-table :test 'equal)))
    (dotimes (i (length locations))
      (let ((file (slime-sprof--location-file (aref locations i))))
        (if (eq (car-safe (aref locations i)) :file)
            (aset lines i (plist-get (aref locations i) :line))
          (when file (push i (gethash file files))))))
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

(defun slime-sprof--file-backend (_profile)
  "Return the backend of a profile from Lisp, loaded from a file."
  (slime-sprof--make-backend nil))

;; eprof's generic functions lose their methods if it is loaded after
;; them, so define them after it.
(with-eval-after-load 'eprof
  (add-to-list 'eprof-source-backends
               (cons :slime #'slime-sprof--file-backend))

  (cl-defmethod eprof-backend-fetch ((backend slime-sprof-backend)
                                     continuation)
    (let ((slime-buffer-connection (or (slime-sprof--live-connection backend)
                                       slime-buffer-connection)))
      (slime-sprof--fetch continuation)))

  (cl-defmethod eprof-backend-setup-buffer ((backend slime-sprof-backend))
    (setq slime-buffer-connection (slime-sprof-backend-connection backend)))

  (cl-defmethod eprof-backend-locations ((backend slime-sprof-backend)
                                         _profile)
    (let ((connection (slime-sprof--live-connection backend)))
      (when connection
        (let ((slime-buffer-connection connection))
          (message "Fetching source locations...")
          (prog1 (slime-eval '(swank-sprof:function-source-locations))
            (message "Fetching source locations...done"))))))

  (cl-defmethod eprof-backend-show-source ((backend slime-sprof-backend)
                                           profile id)
    "For a profile fetched from Lisp, ask it where the function is defined.
For one loaded from a file, go to the line saved with it, if its file is
on this machine; otherwise, if connected to a Lisp, look up the definition
of the function by name, or for a local function or lambda, that of the
function it is in."
    (let* ((connection (slime-sprof-backend-connection backend))
           (locations (eprof-profile-locations profile))
           (location (and locations (< id (length locations))
                          (aref locations id))))
      (cond (connection
             (let ((slime-buffer-connection connection))
               (slime-eval-async
                   `(swank-sprof:function-source-location ,id)
                 #'slime-sprof--show-source-location)))
            ((and (plist-get location :line)
                  (file-exists-p (plist-get location :file)))
             (cl-call-next-method))
            ((slime-sprof--find-definition-by-name profile id))
            ;; Say that it is missing, or go to the start of the file.
            (location
             (cl-call-next-method))
            (t
             (user-error "No source location saved for this function, \
and no Lisp to ask")))))

  (cl-defmethod eprof-backend-disassemble ((backend slime-sprof-backend)
                                           _profile id)
    (let ((slime-buffer-connection
           (or (slime-sprof-backend-connection backend)
               (user-error "This profile was loaded from a file: \
its functions are not in a Lisp"))))
      (slime-eval-describe `(swank-sprof:function-disassemble ,id))))

  (cl-defmethod eprof-backend-file-lines ((_backend slime-sprof-backend)
                                          profile)
    (let* ((locations (or (eprof-profile-locations profile) []))
           (lines (slime-sprof--location-lines locations)))
      (vconcat (cl-loop for location across locations
                        for line across lines
                        collect (cons (slime-sprof--location-file location)
                                      line)))))

  (cl-defmethod eprof-backend-help ((_backend slime-sprof-backend) topic)
    (pcase topic
      (`no-times
       (substitute-command-keys "Profile with \\[slime-sprof-start] \
\(or sb-sprof's :record-timing), in a Lisp that supports it."))
      (`no-markers
       "This Lisp does not record markers (GCs, traced calls and such).
They need a version of SBCL whose sb-sprof has MAP-MARKERS.")
      (`markers
       "No markers.  These are recorded while profiling:
- garbage collections;
- calls to functions traced with TRACE: (trace foo :report nil) does not
  print them;
- (sb-sprof:with-marker (\"name\") ...) forms."))))

(provide 'slime-sprof)

;;; slime-sprof.el ends here
