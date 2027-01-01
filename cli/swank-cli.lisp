;;;; swank-cli.lisp --- The client of contrib/swank-cli.lisp
;;;
;;; This code has been placed in the Public Domain.  All warranties
;;; are disclaimed.
;;;
;;; Each run sends one request to a Lisp that has called
;;; (swank-cli:serve) and prints the reply.  See contrib/swank-cli.lisp
;;; for the protocol.

(in-package :swank-cli-client)

(defparameter *usage* "Usage: swank-cli COMMAND [ARGUMENT...] [OPTION...]

Evaluate and debug code in a running Lisp.

Sessions:
  list                       List the Lisps that can be used.
  start                      Start a Lisp in the background and load an
                             application. See below.
  stop                       Make a Lisp that was started by swank-cli quit.

Evaluation:
  eval [FORM]                Evaluate FORM in a new job and wait for it.
  compile FILE               Compile FILE, print warnings, and load it unless
                             there was a failure.
                             --debug: preserve variables for the debugger.
                             --no-load: only compile. --notes: print all.
  jobs                       List the jobs.
  wait JOB                   Wait until JOB is finished or stopped, but not
                             while it's open in the user's Emacs.
  output JOB                 Print the output of JOB.
  values JOB                 Print the complete values of JOB.
  interrupt JOB              Stop JOB in the debugger.
  abort JOB                  Abort JOB.

Looking things up:
  describe SYMBOL            Describe SYMBOL.
  apropos STRING             List symbols that contain STRING, everywhere or
                             in --package. --external: only exported ones.
  source NAME                Print the source code of the definitions of NAME.
  who-calls NAME             List the functions that call NAME. There are also
                             calls-who, who-references, who-binds, who-sets,
                             who-macroexpands, and who-specializes.

Debugging. THREAD is a stopped job, like j7, or other thread, like d3:
  backtrace THREAD           Print the condition, restarts, and frames.
  frame THREAD N             Print the source and variables of frame N.
  eval --frame THREAD:N [FORM]
                             Evaluate FORM in frame N.
  restart THREAD R [VALUE]   Invoke restart R, a number or name. VALUE is
                             a form.
  return THREAD N [FORM]     Return the value of FORM from frame N.
  abort THREAD               Abort what the thread is doing.
  handoff THREAD [-m TEXT]   Open the debugger in the user's Emacs, to ask
                             for help. TEXT is displayed there. Afterwards,
                             use wait to find out when the user is done.

The user's REPL in Emacs, if they have shared it with M-x slime-cli-share:
  repl                       Print the last interactions. --last N: how many.
                             Default: 5. In eval, the variables *, **, and ***
                             have the values of the last results there.
  repl propose [FORM] [-m TEXT]
                             Insert FORM at the prompt, for the user to edit
                             and submit, or not. TEXT is displayed above it.

  guide                      Print advice for LLM agents.

Forms are read from standard input if they are omitted or \"-\". That
avoids problems with quoting:

  swank-cli eval <<'EOF'
  (format t \"it's ~a%\" 100)
  EOF

VALUE isn't read from standard input unless it is \"-\".

Starting a Lisp:

  swank-cli start --core app.core
  swank-cli start --system my-app --eval '(my-app:init)'

      --core FILE            Start from this saved SBCL core or executable or
                             Miser world.
      --lisp PROGRAM         Use this sbcl or miser.
      --lisp-arg ARGUMENT    Pass this to the Lisp. Can be repeated, as in
                             --lisp-arg --dynamic-space-size --lisp-arg 8GB
      --load FILE, --system NAME, --eval FORM
                             Load a file, load a system with Quicklisp or
                             ASDF, or evaluate a form. These can be combined
                             and are executed in order, as the first job.
      --asdf-tree DIR        Let ASDF find systems in DIR and all directories
                             below it, for example --asdf-tree ~/src
      --asdf-dir DIR         Let ASDF find systems in DIR only. Both can be
                             repeated; the first match wins. They come before
                             ASDF's usual configuration and apply to all
                             steps, regardless of the order.
      --name NAME            Name the session. Default: the directory's name.
      --root DIRECTORY       The session is for this directory and everything
                             below. Default: the current directory.
      --new                  Start a Lisp even if the directory has one.
      --start-timeout SECONDS
                             Give up if the Lisp isn't ready by then, not
                             counting the first job. Default: 120.

  A core that was saved with its own :toplevel function ignores these
  options. It works if that function calls (swank-cli:serve :can-quit t).

Options:
  -s, --session NAME         Use the session with this name or id. Default:
                             $SWANK_CLI_SESSION, or else the session whose
                             root contains the current directory.
  -p, --package NAME         Evaluate in this package. Default: CL-USER, or
                             the package of the frame.
  -f, --file FILE            Read the form from FILE, encoded in UTF-8 or
                             UTF-16.
  -t, --timeout SECONDS      Don't wait longer for jobs. They continue to
                             run. Default: 30.
  -l, --limit N              Print at most N characters of the output and of
                             each value. 0 means no limit. Default: 4000.
      --start N, --end N     The range of characters or frames to print.
      --stop N               Fail if the thread isn't at stop N any more.
      --take-over N          Resume a thread that is open in the user's
                             Emacs. Only use this with the user's permission.
      --                     The rest are arguments, not options.

Exit status:
  0  Success; the job is finished.
  1  Error.
  2  The job is stopped in the debugger.
  3  The job is still running.
")

(define-condition client-error (simple-error) ())

(defun fail (control &rest args)
  (error 'client-error :format-control control :format-arguments args))


;;;; The operating system

(defun arguments ()
  (rest (member "--swank-cli-arguments"
                #+sbcl sb-ext:*posix-argv* #+miser miser-sys:*command-line*
                :test #'string=)))

(defun getenv (name)
  (let ((value #+sbcl (sb-ext:posix-getenv name)
               #+miser (miser-sys:getenv name)))
    (and (plusp (length value)) value)))

(defun exit (code)
  (finish-output *standard-output*)
  (finish-output *error-output*)
  #+sbcl (sb-ext:exit :code code :abort t)
  #+miser (miser-sys:exit :code code :abort t))

(defun current-directory ()
  #+sbcl (sb-unix:posix-getcwd)
  #+miser (miser-sys:native-namestring (miser-sys:current-directory)))

(defun native-pathname (name)
  #+sbcl (sb-ext:parse-native-namestring name)
  #+miser (miser-sys:parse-native-namestring name))

(defun make-fd-stream (fd direction)
  "Return a binary stream for FD."
  #+sbcl
  (let ((standard-stream (ecase direction
                           (:input sb-sys:*stdin*)
                           (:output sb-sys:*stdout*))))
    (declare (ignorable standard-stream))
    ;; On Windows, SBCL needs a handle here.
    #+win32 (when (typep standard-stream 'sb-sys:fd-stream)
              (setf fd (sb-sys:fd-stream-fd standard-stream)))
    (sb-sys:make-fd-stream fd direction t :buffering :full
                                          :element-type '(unsigned-byte 8)))
  #+miser (miser-sys:make-fd-stream fd :direction (ecase direction
                                                    (:input :input)
                                                    (:output :output))
                                       :element-type '(unsigned-byte 8)))

(defun connect (port timeout)
  "Return a binary stream, or nil if nobody listens on PORT."
  #+sbcl
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp)))
    (handler-case (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
      (sb-bsd-sockets:connection-refused-error ()
        (return-from connect nil)))
    (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                              :element-type '(unsigned-byte 8)
                                              :buffering :full
                                              :timeout timeout))
  #+miser
  (handler-case
      (miser-socket:socket-stream
       (miser-socket:tcp-connect "127.0.0.1" port
                                 :element-type '(unsigned-byte 8)
                                 :receive-timeout timeout))
    (miser-socket:connection-refused-error () nil)))

(defmacro with-timeout-handler (form &body body)
  "Return the value of FORM or, if reading times out, of BODY."
  `(handler-case ,form
     (#+sbcl sb-sys:io-timeout #+miser miser-socket:socket-timeout-error ()
       ,@body)))


;;;; Character encoding

(defun encode-utf8 (string)
  (let ((octets (make-array (length string) :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0)))
    (flet ((out (octet) (vector-push-extend octet octets (1+ (length octets)))))
      (loop for char across string
            for code = (char-code char)
            do (cond ((< code #x80) (out code))
                     (t (let ((n (cond ((< code #x800) 1)
                                       ((< code #x10000) 2)
                                       (t 3))))
                          (out (logior (aref #(#xC0 #xE0 #xF0) (1- n))
                                       (ash code (* -6 n))))
                          (loop for i from (1- n) downto 0
                                do (out (logior #x80 (ldb (byte 6 (* 6 i))
                                                          code)))))))))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun decode-utf8 (octets &optional (start 0))
  "Signal an error if OCTETS is invalid."
  (let ((i start)
        (end (length octets)))
    (flet ((bad () (fail "This isn't valid UTF-8, at octet ~d." i)))
      (with-output-to-string (out)
        (loop while (< i end)
              do (let* ((first (aref octets i))
                        (n (cond ((< first #x80) 0)
                                 ((<= #xC2 first #xDF) 1)
                                 ((<= #xE0 first #xEF) 2)
                                 ((<= #xF0 first #xF4) 3)
                                 (t (bad))))
                        (code (if (zerop n)
                                  first
                                  (ldb (byte (- 6 n) 0) first))))
                   (when (>= (+ i n) end)
                     (bad))
                   (loop for j from (1+ i) to (+ i n)
                         for octet = (aref octets j)
                         do (unless (= (ldb (byte 2 6) octet) #b10)
                              (bad))
                            (setf code (logior (ash code 6)
                                               (ldb (byte 6 0) octet))))
                   (when (or (< code (aref #(0 #x80 #x800 #x10000) n))
                             (<= #xD800 code #xDFFF)
                             (> code #x10FFFF))
                     (bad))
                   (write-char (code-char code) out)
                   (incf i (1+ n))))))))

(defun decode-utf16 (octets start big-endian)
  (let ((i start))
    (labels ((bad () (fail "This isn't valid UTF-16, at octet ~d." i))
             (unit ()
               (when (>= (1+ i) (length octets))
                 (bad))
               (let ((a (aref octets i)) (b (aref octets (1+ i))))
                 (incf i 2)
                 (if big-endian (+ (* 256 a) b) (+ a (* 256 b))))))
      (with-output-to-string (out)
        (loop while (< i (length octets))
              do (let ((code (unit)))
                   (when (<= #xD800 code #xDBFF)
                     (let ((low (unit)))
                       (unless (<= #xDC00 low #xDFFF)
                         (bad))
                       (setf code (+ #x10000 (ash (- code #xD800) 10)
                                     (- low #xDC00)))))
                   (when (<= #xD800 code #xDFFF)
                     (bad))
                   (write-char (code-char code) out)))))))

(defun decode-text (octets)
  "Decode the contents of a file, dealing with the ways of Windows."
  (flet ((bom-p (&rest bom)
           (and (>= (length octets) (length bom))
                (every #'= bom octets))))
    (let ((string (cond ((bom-p #xEF #xBB #xBF) (decode-utf8 octets 3))
                        ((bom-p #xFF #xFE) (decode-utf16 octets 2 nil))
                        ((bom-p #xFE #xFF) (decode-utf16 octets 2 t))
                        (t (decode-utf8 octets)))))
      (with-output-to-string (out)
        (loop for (char next) on (coerce string 'list)
              unless (and (eql char #\Return) (eql next #\Newline))
                do (write-char char out))))))

(defun read-octets (stream)
  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (fill 0))
    (loop
      (let ((end (read-sequence buffer stream :start fill)))
        (when (< end (length buffer))
          (return (subseq buffer 0 end)))
        (setf fill end
              buffer (replace (make-array (* 2 end)
                                          :element-type '(unsigned-byte 8))
                              buffer))))))

(defvar *output* (make-string-output-stream)
  "Replies are collected here to be written as UTF-8 in any locale.")

(defun flush-output ()
  (let ((stream (make-fd-stream 1 :output)))
    (write-sequence (encode-utf8 (get-output-stream-string *output*)) stream)
    (finish-output stream)))

(defun out (control &rest args)
  (apply #'format *output* control args))


;;;; Command line

(defparameter *options*
  '((:session "-s" "--session")
    (:package "-p" "--package")
    (:file "-f" "--file")
    (:timeout "-t" "--timeout" number)
    (:limit "-l" "--limit" integer)
    (:frame nil "--frame")
    (:message "-m" "--message")
    (:start nil "--start" integer)
    (:end nil "--end" integer)
    (:stop nil "--stop" integer)
    (:last nil "--last" integer)
    (:take-over nil "--take-over" integer)
    (:core nil "--core")
    (:lisp nil "--lisp")
    (:lisp-args nil "--lisp-arg" list)
    (:load nil "--load" step)
    (:system nil "--system" step)
    (:eval nil "--eval" step)
    (:tree nil "--asdf-tree" registry)
    (:directory nil "--asdf-dir" registry)
    (:name nil "--name")
    (:root nil "--root")
    (:new nil "--new" flag)
    (:start-timeout nil "--start-timeout" number)
    (:debug nil "--debug" flag)
    (:no-load nil "--no-load" flag)
    (:notes nil "--notes" flag)
    (:external nil "--external" flag))
  "List of (KEY SHORT LONG [TYPE]).
Values of type LIST are collected in a list. Those of type STEP are
collected in the list :STEPS, as (KEY VALUE), and those of type REGISTRY
likewise in :REGISTRY.")

(defun parse-number (string type what)
  "Parse a non-negative number. TYPE is INTEGER or NUMBER."
  (let* ((dot (and (eq type 'number) (position #\. string)))
         (digits (remove #\. string :count (if dot 1 0))))
    (unless (and (plusp (length digits)) (every #'digit-char-p digits))
      (fail "~a should be a number, not ~s." what string))
    (/ (parse-integer digits)
       (if dot (expt 10 (- (length string) dot 1)) 1))))

(defun parse-arguments (arguments)
  "Return the list of positional arguments and the plist of options."
  (let ((positional '())
        (options '()))
    (loop while arguments
          do (let* ((argument (pop arguments))
                    (equals (and (eql 0 (search "--" argument))
                                 (position #\= argument)))
                    (name (subseq argument 0 equals))
                    (option (find-if (lambda (option)
                                       (member name (subseq option 1 3)
                                               :test #'equal))
                                     *options*)))
               (cond (option
                      (destructuring-bind (key short long &optional type) option
                        (declare (ignore short))
                        (unless (or equals arguments (eq type 'flag))
                          (fail "~a needs a value." long))
                        (let ((value (cond (equals
                                            (subseq argument (1+ equals)))
                                           ((eq type 'flag) t)
                                           (t (pop arguments)))))
                          (case type
                            ((nil flag) (setf (getf options key) value))
                            (list (setf (getf options key)
                                        (append (getf options key)
                                                (list value))))
                            (step (setf (getf options :steps)
                                        (append (getf options :steps)
                                                (list (list key value)))))
                            (registry (setf (getf options :registry)
                                            (append (getf options :registry)
                                                    (list (list key value)))))
                            (t (setf (getf options key)
                                     (parse-number value type long)))))))
                     ((string= argument "--")
                      (setf positional (append (reverse arguments) positional)
                            arguments '()))
                     ((member argument '("-h" "--help") :test #'string=)
                      (setf (getf options :help) t))
                     ((and (> (length argument) 1)
                           (char= (char argument 0) #\-)
                           ;; Not a negative number.
                           (not (digit-char-p (char argument 1))))
                      (fail "Unknown option: ~a. See swank-cli help." argument))
                     (t (push argument positional)))))
    (values (nreverse positional) options)))

(defun read-source (argument options)
  "Return the form in ARGUMENT, the file from OPTIONS, or standard input."
  (let* ((file (getf options :file))
         (source
           (cond ((and argument file)
                  (fail "Give either a form or --file, not both."))
                 (file
                  (with-open-file (stream (native-pathname file)
                                          :element-type '(unsigned-byte 8)
                                          :if-does-not-exist nil)
                    (unless stream
                      (fail "There is no file ~a." file))
                    (decode-text (read-octets stream))))
                 ((and argument (string/= argument "-"))
                  argument)
                 (t
                  (let ((stream (make-fd-stream 0 :input)))
                    (decode-text (read-octets stream)))))))
    (when (every (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return)))
                 source)
      (fail "There is nothing to evaluate. Pass a form as argument, on ~
             standard input, or with --file."))
    source))


;;;; Sessions

(defun sessions-directory ()
  (merge-pathnames (make-pathname :directory '(:relative ".slime" "cli"
                                               "sessions"))
                   (user-homedir-pathname)))

(defun read-data (string)
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          (*read-default-float-format* 'double-float))
      (read-from-string string))))

(defun session-files ()
  ;; DIRECTORY can fail if some file is deleted at the same time.
  (loop for tries from 20 downto 1
        do (handler-case
               (return (directory (merge-pathnames "*.sexp"
                                                   (sessions-directory))))
             (file-error (c)
               (when (= tries 1)
                 (error c))
               (sleep 1/100)))))

(defun read-sessions ()
  "Return the sessions on this machine, dead or alive."
  (loop for file in (session-files)
        ;; Files can be deleted at any time.
        for session = (ignore-errors
                       (with-open-file (stream file :element-type '(unsigned-byte 8))
                         (read-data (decode-utf8 (read-octets stream)))))
        when (and session (equal (getf session :host) (machine-instance)))
          collect (list* :file file session)))

(defun directory-form (name)
  (format nil "~a/" (string-right-trim "/" #+win32 (substitute #\/ #\\ name)
                                           #-win32 name)))

(defun normalize-directory (name)
  "Make directory names comparable."
  #+win32 (string-downcase (directory-form name))
  #-win32 (directory-form name))

(defun root-depth (session directory)
  "Return a number, if DIRECTORY is inside of SESSION's root."
  (let ((root (normalize-directory (getf session :root)))
        (directory (normalize-directory directory)))
    (and (eql (length root) (or (mismatch root directory) (length root)))
         (length root))))

(defun matching-sessions (options)
  "Return the sessions that the user could mean and a description."
  (let ((sessions (read-sessions))
        (name (or (getf options :session) (getenv "SWANK_CLI_SESSION"))))
    (if name
        (values (or (remove name sessions :test-not #'equal
                                          :key (lambda (s) (getf s :id)))
                    (remove name sessions :test-not #'equal
                                          :key (lambda (s) (getf s :name))))
                (format nil "named ~a" name))
        (let* ((directory (current-directory))
               (depths (loop for session in sessions
                             collect (root-depth session directory)))
               (deepest (reduce #'max (remove nil depths) :initial-value 0)))
          (values (loop for session in sessions
                        for depth in depths
                        when (eql depth deepest)
                          collect session)
                  (format nil "for ~a" directory))))))

(defun alive-p (session)
  "Ask SESSION if it's there."
  (handler-case
      (let ((reply (send-request session '(:info) 5)))
        (and (eq (first reply) :ok)
             (equal (getf (rest reply) :id) (getf session :id))))
    (error () nil)))

(defun choose-session (options)
  (multiple-value-bind (sessions description) (matching-sessions options)
    ;; With a single candidate, save the time to ask.
    (let ((alive (if (rest sessions)
                     (remove-if-not #'alive-p sessions)
                     sessions)))
      (cond ((null alive)
             (fail "There is no session ~a.~%~a" description
                   (sessions-hint)))
            ((rest alive)
             (fail "There are several sessions ~a. Choose one with ~
                    --session ID:~%~a"
                   description (format-sessions alive)))
            (t (first alive))))))

(defun sessions-hint ()
  (let ((alive (remove-if-not #'alive-p (read-sessions))))
    (if alive
        (format nil "Others can be chosen with --session NAME:~%~a"
                (format-sessions alive))
        "To make a running Lisp available, evaluate there:
  (swank:swank-require :swank-cli) (swank-cli:serve)")))

(defun format-sessions (sessions)
  (format nil "~{~a~^~%~}"
          (loop for s in sessions
                collect (format nil "  ~a  ~a  pid ~d  ~a  ~a" (getf s :id)
                                (getf s :name) (getf s :pid)
                                (getf s :lisp) (getf s :root)))))


;;;; Requests

(defun write-packet (stream string)
  (let ((octets (encode-utf8 string)))
    (when (> (length octets) #xFFFFFF)
      (fail "The form is too long."))
    (write-sequence (encode-utf8 (format nil "~6,'0x" (length octets))) stream)
    (write-sequence octets stream)))

(defun read-chunk (stream length)
  (let ((octets (make-array length :element-type '(unsigned-byte 8))))
    (unless (= (read-sequence octets stream) length)
      (fail "The Lisp closed the connection."))
    octets))

(defun read-packet (stream)
  (let ((length (parse-integer (decode-utf8 (read-chunk stream 6)) :radix 16)))
    (decode-utf8 (read-chunk stream length))))

#+(and sbcl win32)
(defun wait-for-reply (stream timeout)
  "On Windows, SBCL ignores the timeout of the stream for input."
  (loop with end = (+ (get-internal-real-time)
                      (* timeout internal-time-units-per-second))
        until (sb-win32:handle-listen (sb-sys:fd-stream-fd stream))
        do (when (> (get-internal-real-time) end)
             (error 'sb-sys:io-timeout :stream stream :direction :input))
           (sleep 0.01)))

(defun send-request (session request timeout)
  "Return the reply.  Signal an error after TIMEOUT seconds."
  (let ((stream (connect (getf session :port) timeout)))
    (unless stream
      ;; The Lisp has crashed, or it would have deleted the file.
      (ignore-errors (delete-file (getf session :file)))
      (fail "Session ~a isn't running any more." (getf session :name)))
    (unwind-protect
         (with-timeout-handler
             (progn
               (write-packet stream (format nil ":swank-cli ~a"
                                            (getf session :secret)))
               (write-packet stream
                             (with-standard-io-syntax
                               (let ((*print-readably* nil))
                                 (prin1-to-string request))))
               (finish-output stream)
               #+(and sbcl win32) (wait-for-reply stream timeout)
               (read-data (read-packet stream)))
           (fail "Session ~a doesn't answer." (getf session :name)))
      (ignore-errors (close stream :abort t)))))

(defun request (options operation &rest args)
  "Return the plist of the reply."
  (apply #'request-session (choose-session options) options operation args))

(defun request-session (session options operation &rest args)
  (unless (eql (getf session :version) 1)
    (fail "Session ~a has another version of swank-cli." (getf session :name)))
  (let ((reply (send-request
                session
                (cons operation (loop for (key value) on args by #'cddr
                                      when value
                                        append (list key value)))
                ;; The Lisp doesn't always answer in time.
                (+ 60 (wait-time options)))))
    (if (eq (first reply) :ok)
        (rest reply)
        (fail "~a" (second reply)))))

(defun wait-time (options)
  (getf options :timeout 30))

(defun limit (options)
  (let ((limit (getf options :limit 4000)))
    (and (plusp limit) limit)))


;;;; Printing replies

(defun print-text (text)
  (out "~a~:[~%~;~]" text
       (or (string= text "")
           (char= (char text (1- (length text))) #\Newline))))

(defun print-output (reply name)
  (let* ((output (getf reply :output ""))
         (start (getf reply :output-start 0))
         (total (getf reply :output-total 0)))
    (when (plusp start)
      (out "[~d of ~d characters of output omitted~@[; to see them: ~
            swank-cli output ~a --start 0~]]~%"
           start total name))
    (print-text output)))

(defun print-values (reply name)
  (let ((values (getf reply :values)))
    (out "~:[; No values~%~;~:*~{=> ~a~%~}~]" values)
    (when (> (getf reply :values-total 0) (reduce #'+ values :key #'length))
      (out "[values truncated~:[; see --limit~;~:*; to see them: swank-cli ~
            values ~a~]]~%"
           name))))

(defun print-stop (reply name)
  "Print the debugger's state."
  (out "~a stopped~:[~; (open in the user's Emacs)~]: ~a~%" name
       (getf reply :in-emacs)
       (or (getf reply :condition) "the thread is busy"))
  (when (getf reply :condition)
    (out "   [Condition of type ~a]~%" (getf reply :condition-type)))
  (out "stop ~d, level ~d, thread ~s~%" (getf reply :stop)
       (getf reply :level) (getf reply :thread))
  (out "restarts:~%")
  (loop for (restart description) in (getf reply :restarts)
        for i from 0
        do (out "  ~d: [~a] ~a~%" i (string-left-trim "*" restart) description))
  (out "frames:~%~:{  ~d: ~a~%~}" (getf reply :frames))
  (out "[see: swank-cli backtrace ~a | frame ~:*~a N | eval --frame ~:*~a:N ~
        | restart ~:*~a R | abort ~:*~a]~%"
       name))

(defun print-others (reply)
  (dolist (other (getf reply :others))
    (out "note: thread ~s is stopped~:[~; in the user's Emacs~]: ~a ~a~%"
         (getf other :thread) (getf other :in-emacs)
         (getf other :name) (getf other :condition-type))))

(defun print-job (reply)
  "Print the state of a job and return the exit status."
  (let ((name (or (getf reply :job) (getf reply :name))))
    (when (getf reply :output)
      (print-output reply name))
    (ecase (getf reply :state)
      (:done (print-values reply name) 0)
      (:failed (out "~a~%" (getf reply :message)) 1)
      (:aborted (out "~a aborted~%" name) 1)
      (:running (out "~a still running [to go on waiting: swank-cli wait ~
                      ~:*~a]~%"
                     name)
       3)
      (:stopped (if (getf reply :stop)
                    (print-stop reply name)
                    (out "~a still stopped~%" name))
       2)
      (:resumed (out "~a resumed~%" name) 0))))


;;;; Starting a Lisp

(defun wait-until (predicate seconds)
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for result = (funcall predicate)
        when (or result (> (get-internal-real-time) deadline))
          return result
        do (sleep 1/20)))

(defun absolute-name (name)
  "Make the native file NAME absolute."
  (if (or (find (char name 0) "/\\")
          ;; Windows
          (eql 1 (position #\: name)))
      name
      (format nil "~a/~a" (string-right-trim "/\\" (current-directory)) name)))

;;; The rest of the program uses these functions to deal with processes:
;;; FULL-NAME, DIRECTORY-EXISTS-P, FIND-PROGRAM, SPAWN, PROCESS-PID,
;;; PROCESS-ALIVE-P, and KILL-PROCESS. Names of files are native strings.

#-win32
(progn

(defun run-shell (script &rest args)
  "Run SCRIPT with ARGS as $1 etc. Return true if it succeeds."
  (let ((command (list* "-c" script "swank-cli" args)))
    #+sbcl
    (eql 0 (sb-ext:process-exit-code (sb-ext:run-program "/bin/sh" command)))
    #+miser
    (eql 0 (miser-sys:process-exit-code
            (miser-sys:run-program (cons "/bin/sh" command))))))

(defun without-dots (name)
  "Resolve . and .. in the absolute NAME like the shell's cd does."
  (let ((parts '()))
    (loop for start = 0 then (1+ end)
          for end = (position #\/ name :start start)
          for part = (subseq name start end)
          do (cond ((member part '("" ".") :test #'string=))
                   ((string= part "..") (pop parts))
                   (t (push part parts)))
          while end)
    (format nil "/~{~a~^/~}" (reverse parts))))

(defun full-name (name)
  (without-dots (absolute-name name)))

(defun directory-exists-p (name)
  (run-shell "test -d \"$1\"" name))

(defun find-program (name)
  "Return what to use as the program's name, or nil."
  (and (run-shell "command -v \"$1\"" name)
       name))

(defparameter *launch-script* "
# $1: root  $2: log  $3: file for the PID  Others: the command
cd \"$1\" || exit 1
log=$2 pid=$3
shift 3
# Survive the terminal and the process group of whoever started us.
if command -v setsid >/dev/null 2>&1; then
    detach=setsid
else
    detach=nohup
fi
$detach /bin/sh -c 'echo $$ >\"$0\"; exec \"$@\"' \"$pid\" \"$@\" \\
    </dev/null >\"$log\" 2>&1 &
")

(defun spawn (command root log)
  "Run COMMAND, a list, in the directory ROOT. Return the process or nil.
It doesn't depend on the terminal. Its output goes to the file LOG."
  (let ((pid-file (format nil "~a.pid" log)))
    (unwind-protect
         (and (apply #'run-shell *launch-script* root log pid-file command)
              (wait-until (lambda ()
                            (ignore-errors
                             (parse-integer (file-contents pid-file))))
                          60))
      (ignore-errors (delete-file (native-pathname pid-file))))))

(defun process-pid (process)
  process)

(defun process-alive-p (process)
  (run-shell "kill -0 \"$1\" 2>/dev/null" (princ-to-string process)))

(defun kill-process (process)
  (run-shell "kill \"$1\"" (princ-to-string process)))

) ; #-win32


;;; Windows. RUN-PROGRAM would attach the new Lisp to our console, and it
;;; would be killed when that is closed. So call the system directly.
;;;
;;; Foreign memory is never freed here, since this program exits soon.

#+win32
(progn

(defmacro call-windows (name &rest arguments)
  "Call the function NAME of kernel32.dll.
ARGUMENTS are integers, preceded by their type: :POINTER, which includes
handles and sizes, or :INT. The result is an integer, too. Its type is :INT
unless NAME is a list of the name and the type."
  (let ((result (if (consp name) (second name) :int))
        (name (if (consp name) (first name) name))
        (types (loop for (type) on arguments by #'cddr collect type))
        (values (loop for (nil value) on arguments by #'cddr collect value)))
    #+sbcl
    (flet ((alien-type (type)
             (ecase type
               (:pointer '(sb-alien:unsigned 64))
               (:int '(sb-alien:unsigned 32)))))
      `(sb-alien:alien-funcall
        (sb-alien:extern-alien ,name (function ,(alien-type result)
                                               ,@(mapcar #'alien-type types)))
        ,@values))
    #+miser
    (flet ((ffi-type (type)
             (ecase type (:pointer :uint64) (:int :uint32))))
      `(miser-ffi:foreign-call
        (miser-ffi:foreign-symbol-pointer ,name)
        (miser-ffi:make-foreign-signature
         ,(ffi-type result) ',(mapcar #'ffi-type types))
        ,@values))))

(defun last-error ()
  #+sbcl (sb-win32:get-last-error)
  #+miser (miser-ffi:foreign-last-error))

(defun octet-at (address)
  #+sbcl (sb-sys:sap-ref-8 (sb-sys:int-sap address) 0)
  #+miser (miser-ffi:foreign-ref (miser-ffi:make-foreign-pointer address)
                                 :uint8))

(defun (setf octet-at) (octet address)
  #+sbcl (setf (sb-sys:sap-ref-8 (sb-sys:int-sap address) 0) octet)
  #+miser (setf (miser-ffi:foreign-ref (miser-ffi:make-foreign-pointer address)
                                       :uint8)
                octet))

(defun peek (address size)
  "Return the unsigned integer of SIZE octets at ADDRESS."
  (loop for i below size
        sum (ash (octet-at (+ address i)) (* 8 i))))

(defun poke (address size integer)
  (dotimes (i size)
    (setf (octet-at (+ address i)) (ldb (byte 8 (* 8 i)) integer))))

(defun allocate (size)
  "Return the address of SIZE octets, which are 0."
  (let ((address #+sbcl (sb-sys:sap-int
                         (sb-alien:alien-sap
                          (sb-alien:make-alien (sb-alien:unsigned 8) size)))
                 #+miser (miser-ffi:foreign-pointer-address
                          (miser-ffi:foreign-alloc size))))
    (dotimes (i size address)
      (setf (octet-at (+ address i)) 0))))

(defun foreign-struct (size &rest fields)
  "Return the address of a struct.
FIELDS are lists of an offset, a size, and the value."
  (let ((address (allocate size)))
    (loop for (offset size value) in fields
          do (poke (+ address offset) size value))
    address))

(defun foreign-string (string)
  "Return the address of STRING in UTF-16."
  (let* ((units (loop for char across string
                      for code = (char-code char)
                      if (< code #x10000)
                        collect code
                      else
                        collect (+ #xD800 (ash (- code #x10000) -10))
                        and collect (+ #xDC00 (ldb (byte 10 0) code))))
         (address (allocate (* 2 (1+ (length units))))))
    (loop for unit in units
          for i from address by 2
          do (poke i 2 unit))
    address))

(defun lisp-string (address length)
  (let ((octets (make-array (* 2 length) :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets))
      (setf (aref octets i) (octet-at (+ address i))))
    (decode-utf16 octets 0 nil)))

(defun full-name (name)
  "Make NAME absolute and resolve . and .. in it. Use / as the separator."
  (let* ((size 32768)
         (buffer (allocate (* 2 size)))
         (length (call-windows "GetFullPathNameW"
                               :pointer (foreign-string name) :int size
                               :pointer buffer :pointer 0)))
    (unless (< 0 length size)
      (fail "~a isn't a valid name." name))
    (substitute #\/ #\\ (lisp-string buffer length))))

(defun file-attributes (name)
  "Return an integer, or nil if there is no such file."
  (let ((attributes (call-windows "GetFileAttributesW"
                                  :pointer (foreign-string name))))
    (and (/= attributes #xFFFFFFFF) attributes)))

(defun directory-exists-p (name)
  (let ((attributes (file-attributes name)))
    (and attributes (logtest attributes #x10))))

(defun find-program (name)
  "Return the absolute name of the program, or nil."
  (let ((directories (if (find-if (lambda (c) (find c "/\\:")) name)
                         '(nil)
                         (split-path (or (getenv "PATH") "")))))
    (loop for directory in directories
          do (loop for type in '("" ".exe")
                   for file = (full-name (format nil "~@[~a/~]~a~a" directory
                                                 name type))
                   when (and (eql (mismatch ".exe" file :from-end t
                                                        :test #'char-equal)
                                  0)
                             (file-attributes file)
                             (not (directory-exists-p file)))
                     do (return-from find-program file)))))

(defun split-path (path)
  (loop for start = 0 then (1+ end)
        for end = (position #\; path :start start)
        for directory = (string-trim "\" " (subseq path start end))
        unless (string= directory "")
          collect directory
        while end))

(defun quote-argument (argument)
  "Quote ARGUMENT such that the C library of the new process understands it."
  (with-output-to-string (out)
    (let ((backslashes 0))
      (flet ((backslashes (count)
               (dotimes (i count) (write-char #\\ out))))
        (write-char #\" out)
        (loop for char across argument
              do (case char
                   (#\\ (incf backslashes))
                   (t
                    ;; They are only special before double quotes.
                    (backslashes (if (char= char #\")
                                     (1+ (* 2 backslashes))
                                     backslashes))
                    (setf backslashes 0)
                    (write-char char out))))
        (backslashes (* 2 backslashes))
        (write-char #\" out)))))

(defun open-inheritable (name access disposition)
  "Return a handle that child processes can use."
  (let ((handle (call-windows
                 ("CreateFileW" :pointer)
                 :pointer (foreign-string name) :int access
                 :int 7                 ; others can read, write, and delete
                 ;; SECURITY_ATTRIBUTES
                 :pointer (foreign-struct 24 '(0 4 24) '(16 4 1))
                 :int disposition :int #x80 :pointer 0)))
    (when (= handle #xFFFFFFFFFFFFFFFF)
      (fail "Can't open ~a (error ~d)." name (last-error)))
    handle))

(defun handle-list (&rest handles)
  "Return a PROC_THREAD_ATTRIBUTE_LIST, so that only HANDLES are inherited.
Otherwise, someone who reads our output from a pipe would wait for the
new process, too."
  (let ((size (allocate 8))
        (array (allocate (* 8 (length handles)))))
    (loop for handle in handles
          for address from array by 8
          do (poke address 8 handle))
    (call-windows "InitializeProcThreadAttributeList"
                  :pointer 0 :int 1 :int 0 :pointer size)
    (let ((list (allocate (peek size 8))))
      (when (or (zerop (call-windows "InitializeProcThreadAttributeList"
                                     :pointer list :int 1 :int 0
                                     :pointer size))
                (zerop (call-windows "UpdateProcThreadAttribute"
                                     :pointer list :int 0
                                     :pointer #x20002 ; HANDLE_LIST
                                     :pointer array
                                     :pointer (* 8 (length handles))
                                     :pointer 0 :pointer 0)))
        (fail "Can't start a process (error ~d)." (last-error)))
      list)))

(defun spawn (command root log)
  "Run COMMAND, a list, in the directory ROOT. Return the process or nil.
It doesn't depend on the terminal. Its output goes to the file LOG."
  (let* ((input (open-inheritable "NUL" #x80000000 3))
         (output (open-inheritable log #x40000000 2))
         (startup-info (foreign-struct
                        112             ; STARTUPINFOEXW
                        '(0 4 112)
                        '(60 4 #x100)   ; STARTF_USESTDHANDLES
                        (list 80 8 input)
                        (list 88 8 output)
                        (list 96 8 output)
                        (list 104 8 (handle-list input output))))
         (process-information (allocate 24)))
    (flet ((create (flags)
             (/= 0 (call-windows
                    "CreateProcessW"
                    :pointer (foreign-string (first command))
                    :pointer (foreign-string
                              (format nil "~{~a~^ ~}"
                                      (mapcar #'quote-argument command)))
                    :pointer 0 :pointer 0 :int 1
                    ;; A console of its own, without a window.
                    :int (logior #x08000000
                                 #x00080000 ; STARTUPINFOEXW
                                 flags)
                    :pointer 0
                    :pointer (foreign-string (substitute #\\ #\/ root))
                    :pointer startup-info
                    :pointer process-information))))
      ;; Terminals and agents can put their processes in a job that is
      ;; killed as a whole. Leave it, if that's allowed.
      (and (or (create #x01000000)
               (create 0))
           (cons (peek (+ process-information 16) 4)
                 (peek process-information 8))))))

(defun process-pid (process)
  (car process))

(defun process-alive-p (process)
  ;; It's still running if waiting for it times out.
  (= #x102 (call-windows "WaitForSingleObject"
                         :pointer (cdr process) :int 0)))

(defun kill-process (process)
  (call-windows "TerminateProcess" :pointer (cdr process) :int 1))

) ; #+win32


(defun existing-file (name)
  (let ((name (absolute-name name)))
    (with-open-file (stream (native-pathname name) :if-does-not-exist nil
                                                   :element-type '(unsigned-byte 8))
      (unless stream
        (fail "There is no file ~a." name)))
    name))

(defun lisp-kind (program)
  (let ((name (string-downcase
               (subseq program (1+ (or (position #\/ program :from-end t)
                                       -1))))))
    (cond ((search "sbcl" name) :sbcl)
          ((search "miser" name) :miser)
          (t (fail "Don't know how to run ~a. The name should contain sbcl or ~
                    miser. For an executable that was saved by SBCL, use ~
                    --core." program)))))

(defun find-lisp (options)
  "Return the program."
  (let* ((lisp (getf options :lisp))
         (core (getf options :core))
         (candidates (cond (lisp (list lisp))
                           ((null core) '("sbcl" "miser"))
                           ((eql (search ".mir" core :from-end t)
                                 (- (length core) 4))
                            '("miser"))
                           (t '("sbcl")))))
    (or (some #'find-program candidates)
        (fail "Can't find ~{~a~^ or ~}; see --lisp." candidates))))

(defun lisp-command (options boot-file)
  "Return the command line for the new Lisp as a list."
  (let ((lisp (find-lisp options))
        (core (and (getf options :core)
                   (existing-file (getf options :core))))
        (args (getf options :lisp-args))
        (boot "(swank-cli-boot::boot)"))
    (ecase (lisp-kind lisp)
      ;; All runtime options must precede the toplevel options.
      (:sbcl `(,lisp "--noinform" ,@(and core (list "--core" core))
                     ,@args "--load" ,boot-file "--eval" ,boot))
      (:miser `(,lisp ,@(and core (list core))
                      ,@args "-l" ,boot-file "-e" ,boot)))))

(defun portable-string (string)
  "Return a Lisp expression, as a string, that evaluates to STRING.
It's plain ASCII, so it doesn't depend on the Lisp's default encoding."
  (format nil "(cl:map 'cl:string 'cl:code-char '(~{~d~^ ~}))"
          (map 'list #'char-code string)))

(defun write-boot-file (file name root)
  (with-open-file (stream (native-pathname file) :direction :output)
    (format stream "~
\(cl:let ((cl:*readtable* (cl:copy-readtable cl:nil))
         (cl:*package* (cl:find-package :cl-user)))
  (cl:load (cl:funcall #+sbcl 'sb-ext:parse-native-namestring
                       #+miser 'miser-sys:parse-native-namestring
                       ~a)))
\(cl:setf (cl:symbol-value (cl:intern \"*NAME*\" :swank-cli-boot)) ~a
         (cl:symbol-value (cl:intern \"*ROOT*\" :swank-cli-boot)) ~a)~%"
            (portable-string (native-name (merge-pathnames "server.lisp"
                                                        *directory*)))
            (portable-string name)
            (portable-string root))))

(defun native-name (pathname)
  #+sbcl (sb-ext:native-namestring pathname)
  #+miser (miser-sys:native-namestring pathname))

(defun file-contents (name)
  "Return the contents of the file or nil."
  (with-open-file (stream (native-pathname name)
                          :element-type '(unsigned-byte 8)
                          :if-does-not-exist nil)
    (and stream
         ;; Logs aren't necessarily valid UTF-8.
         (let ((octets (read-octets stream)))
           (handler-case (decode-utf8 octets)
             (client-error () (map 'string #'code-char octets)))))))

(defun last-lines (string count)
  (let ((position (length string)))
    (loop repeat (1+ count)
          while position
          do (setf position (position #\Newline string :end position
                                                       :from-end t)))
    (if position (subseq string (1+ position)) string)))

(defun launch (options name root)
  "Start a Lisp. Return its session and the name of the log."
  (let* ((directory (merge-pathnames
                     (make-pathname :directory '(:relative ".slime" "cli"
                                                 "log"))
                     (user-homedir-pathname)))
         (base (format nil "~a~(~36r~)" (native-name directory)
                       (random (expt 36 8) (make-random-state t))))
         (log (format nil "~a.log" base))
         (boot-file (format nil "~a.lisp" base))
         (command (lisp-command options boot-file))
         (known (mapcar (lambda (s) (getf s :id)) (read-sessions)))
         (process nil)
         (exited nil)
         (session nil))
    (ensure-directories-exist directory)
    ;; The log could contain anything.
    #-win32 (run-shell "chmod 700 \"$1\"" (native-name directory))
    (write-boot-file boot-file name root)
    (unwind-protect
         (progn
           (setf process (spawn command root log))
           (unless process
             (fail "Can't start ~a in ~a." (first command) root))
           (wait-until
            (let ((next-check 0))
              (lambda ()
                (setf session (find-if (lambda (s)
                                         (started-session-p s process name
                                                            root known))
                                       (read-sessions)))
                (when (and (null session)
                           (> (get-internal-real-time) next-check))
                  (setf next-check (+ (get-internal-real-time)
                                      internal-time-units-per-second)
                        exited (not (process-alive-p process))))
                (or session exited)))
            (getf options :start-timeout 120))
           (unless session
             (unless exited
               (kill-process process))
             (fail "The Lisp ~:[wasn't ready in time, so it was killed~;exited ~
                    before it was ready~].~@[ Was ~a saved with its own ~
                    :toplevel? Then that must call (swank-cli:serve).~]~%~
                    End of the log, ~a:~%~a"
                   exited (getf options :core) log
                   (last-lines (or (file-contents log) "") 20)))
           (values session log))
      (ignore-errors (delete-file (native-pathname boot-file))))))

(defun started-session-p (session process name root known)
  "Is SESSION the one of the PROCESS that we've started?"
  (declare (ignorable name root known))
  (or (eql (getf session :pid) (process-pid process))
      ;; On Windows, the program in $PATH could be a small one that starts
      ;; the real Lisp.
      #+win32
      (and (not (member (getf session :id) known :test #'equal))
           (equal (getf session :name) name)
           (equal (normalize-directory (getf session :root))
                  (normalize-directory root)))))

(defun existing-directory (name)
  "Return the absolute name of a directory that must exist."
  (let* ((home (getenv #+win32 "USERPROFILE" #-win32 "HOME"))
         (name (full-name
                ;; Shells don't expand this in --asdf-tree=~/src.
                (if (and home (eql 0 (search "~/" (directory-form name))))
                    (format nil "~a~a" home (subseq name 1))
                    name))))
    (unless (directory-exists-p name)
      (fail "There is no directory ~a." name))
    name))

(defun registry-source (entries)
  "Return the source code that configures ASDF."
  (format nil "(swank-cli:add-source-registry~{ '(:~(~a~) ~a)~})~%"
          (loop for (kind name) in entries
                collect kind
                collect (quoted (existing-directory name)))))

(defun steps-source (steps registry)
  "Return the source code for the first job."
  (format nil "~@[~a~]~{~a~%~}"
          (and registry (registry-source registry))
          (loop for (kind value) in steps
                collect (ecase kind
                          (:eval value)
                          (:load (format nil "(swank-cli:load-file ~a)"
                                         (quoted (existing-file value))))
                          (:system (format nil "(swank-cli:load-system ~a)"
                                           (quoted value)))))))

(defun quoted (string)
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (prin1-to-string string))))

(defun start (options)
  (let* ((root (directory-form
                (full-name (getf options :root (current-directory)))))
         (sessions (remove-if-not #'alive-p (read-sessions)))
         (same-root (remove (normalize-directory root) sessions
                            :test-not #'equal
                            :key (lambda (s)
                                   (normalize-directory (getf s :root)))))
         (names (loop for s in sessions collect (getf s :name)))
         (name (getf options :name))
         (steps (getf options :steps))
         ;; Notice mistakes before starting anything.
         (registry (getf options :registry))
         (source (and (or steps registry) (steps-source steps registry))))
    (when (and same-root (not (getf options :new)))
      (fail "There is already a session for ~a:~%~a~%Use it, stop it, or ~
             start another one with --new."
            root (format-sessions same-root)))
    (cond ((null name)
           (let ((base (subseq root (1+ (or (position #\/ root :from-end t
                                                               :end (1- (length root)))
                                            -1))
                               (max 0 (1- (length root))))))
             (setf name (loop for i from 1
                              for name = (if (= i 1)
                                             base
                                             (format nil "~a-~d" base i))
                              unless (member name names :test #'equal)
                                return name))))
          ((member name names :test #'equal)
           (fail "There is already a session named ~a." name)))
    (multiple-value-bind (session log) (launch options name root)
      (out "started session ~a (~a): ~a, pid ~d~%log: ~a~%"
           (getf session :name) (getf session :id) (getf session :lisp)
           (getf session :pid) log)
      (cond (source
             (let ((reply (request-session session options :eval
                                           :source source
                                           :wait (wait-time options)
                                           :limit (limit options))))
               (prog1 (print-job reply)
                 (print-others reply))))
            (t 0)))))


;;;; Commands

(defvar *commands* '()
  "List of (NAME MIN MAX FUNCTION).")

(defmacro define-command (name (options &rest args) &body body)
  "Define a command. BODY returns the exit status."
  (let* ((optional (position '&optional args))
         (required (or optional (length args))))
    `(push (list ,name ,required
                 ,(if optional (1- (length args)) required)
                 (lambda (,options ,@args)
                   (declare (ignorable ,options))
                   ,@body))
           *commands*)))

(define-command "list" (options)
  (let ((sessions (remove-if-not #'alive-p (read-sessions))))
    (cond (sessions (out "~a~%" (format-sessions sessions)))
          (t (out "~a~%" (concatenate 'string "There are no sessions. "
                                      (sessions-hint)))))
    0))

(define-command "start" (options)
  (start options))

(define-command "stop" (options)
  (let ((session (choose-session options)))
    (request-session session options :quit)
    (cond ((wait-until (lambda ()
                         (not (find (getf session :id) (read-sessions)
                                    :key (lambda (s) (getf s :id))
                                    :test #'equal)))
                       20)
           (out "~a stopped~%" (getf session :name))
           0)
          (t (fail "~a doesn't stop; its PID is ~d." (getf session :name)
                   (getf session :pid))))))

(defun parse-frame (string)
  "Parse THREAD:N."
  (let ((colon (position #\: string)))
    (unless colon
      (fail "--frame should be like j7:0, not ~a." string))
    (values (subseq string 0 colon)
            (parse-number (subseq string (1+ colon)) 'integer "The frame"))))

(define-command "eval" (options &optional form)
  (let ((source (read-source form options))
        (frame (getf options :frame)))
    (if frame
        (multiple-value-bind (name n) (parse-frame frame)
          (let ((reply (request options :eval-in-frame
                                :name name :frame n :source source
                                :package (getf options :package)
                                :stop (getf options :stop)
                                :limit (limit options))))
            (print-output reply nil)
            (prog1 (cond ((getf reply :state) (out "~a resumed~%" name) 0)
                         (t (print-values reply nil) 0))
              (print-others (remove-other reply name)))))
        (let ((reply (request options :eval
                              :source source
                              :package (getf options :package)
                              :wait (wait-time options)
                              :limit (limit options))))
          (prog1 (print-job reply)
            (print-others reply))))))

(defun remove-other (reply name)
  (list :others (remove name (getf reply :others)
                        :key (lambda (other) (getf other :name))
                        :test #'equal)))

(define-command "repl" (options &optional action form)
  (cond ((null action) (read-repl options))
        ((string= action "propose")
         (request options :propose :source (read-source form options)
                                   :message (getf options :message))
         (out "The form is at the user's prompt. They decide whether to run ~
               it; \"swank-cli repl\" shows what happened.~%")
         0)
        (t (fail "Unknown action: repl ~a. See swank-cli help." action))))

(defun read-repl (options)
  (let* ((reply (request options :read-repl :last (getf options :last)
                                            :limit (limit options)))
         (omitted (getf reply :omitted)))
    (when (plusp omitted)
      (out "[~d characters omitted; see --limit]~%" omitted))
    (print-text (getf reply :text))
    (out "[package: ~a~a]~%" (getf reply :package)
         (ecase (getf reply :state)
           (:ready "")
           (:busy "; the last form is still being evaluated")
           (:reading "; the program is waiting for input")))
    0))

(define-command "jobs" (options)
  (let ((reply (request options :jobs)))
    (dolist (job (getf reply :jobs))
      (out "~a  ~(~a~)  ~,1fs  ~a~%" (getf job :job) (getf job :state)
           (getf job :seconds)
           (substitute #\Space #\Newline (getf job :source))))
    (loop for other in (getf reply :others)
          when (char= (char (getf other :name) 0) #\d)
            do (print-others (list :others (list other))))
    0))

(define-command "wait" (options name)
  (let ((reply (request options :wait :name name :wait (wait-time options)
                                      :limit (limit options))))
    (prog1 (print-job reply)
      (print-others reply))))

(define-command "output" (options name)
  (let* ((start (or (getf options :start) (and (getf options :end) 0)))
         (end (getf options :end))
         (limit (if end (max 0 (- end start)) (limit options)))
         (reply (request options :output :name name :start start
                                         :limit limit))
         (next (+ (getf reply :output-start) (length (getf reply :output)))))
    (when (and start (> (getf reply :output-start) start))
      (out "[only the end of the output was kept, from ~d]~%"
           (getf reply :output-start)))
    (cond (start (print-text (getf reply :output)))
          (t (print-output reply name)))
    (when (< next (getf reply :output-total))
      (out "[~d more characters: swank-cli output ~a --start ~d]~%"
           (- (getf reply :output-total) next) name next))
    0))

(define-command "values" (options name)
  (print-values (request options :values :name name) name)
  0)

(define-command "backtrace" (options name)
  (let ((start (getf options :start 0)))
    (print-stop (request options :backtrace
                         :name name :stop (getf options :stop)
                         :start start
                         :end (getf options :end (+ start 20)))
                name)
    0))

(define-command "frame" (options name n)
  (let* ((reply (request options :frame
                         :name name :stop (getf options :stop)
                         :frame (parse-number n 'integer "The frame")))
         (location (getf reply :location)))
    (out "~d: ~a~%package: ~a~%" (getf reply :frame) (getf reply :call)
         (getf reply :package))
    (when (getf location :file)
      (out "source: ~a~@[:~d~]~%" (getf location :file) (getf location :line)))
    (when (getf location :snippet)
      (print-text (getf location :snippet)))
    (out "variables:~:[ none available~%~;~:*~%~:{  ~a = ~a~%~}~]"
         (getf reply :locals))
    0))

(define-command "restart" (options name restart &optional value)
  (let ((reply (request options :restart
                        :name name :stop (getf options :stop)
                        :take-over (getf options :take-over)
                        :restart (if (every #'digit-char-p restart)
                                     (parse-integer restart)
                                     restart)
                        :arguments (and (or value (getf options :file))
                                        (list (read-source value options)))
                        :package (getf options :package)
                        :wait (wait-time options)
                        :limit (limit options))))
    (prog1 (print-job reply)
      (print-others reply))))

(define-command "return" (options name n &optional form)
  (let ((reply (request options :return-from-frame
                        :name name :stop (getf options :stop)
                        :take-over (getf options :take-over)
                        :frame (parse-number n 'integer "The frame")
                        :source (read-source form options)
                        :package (getf options :package)
                        :wait (wait-time options)
                        :limit (limit options))))
    (prog1 (print-job reply)
      (print-others reply))))

(define-command "interrupt" (options name)
  (let ((reply (request options :interrupt
                        :name name :wait (wait-time options)
                        :limit (limit options))))
    (prog1 (print-job reply)
      (print-others reply))))

(define-command "abort" (options name)
  (let ((reply (request options :abort
                        :name name :stop (getf options :stop)
                        :take-over (getf options :take-over)
                        :wait (wait-time options) :limit (limit options))))
    (prog1 (let ((status (print-job reply)))
             ;; That's what we wanted.
             (if (eq (getf reply :state) :aborted) 0 status))
      (print-others reply))))

(define-command "compile" (options file)
  (let ((reply (request options :compile
                        :file (existing-file file)
                        :debug (getf options :debug)
                        :no-load (getf options :no-load)
                        :notes (getf options :notes)
                        :wait (wait-time options)
                        :limit (limit options))))
    (prog1 (cond ((eq (getf reply :state) :done)
                  (print-output reply (getf reply :job))
                  (if (equal (getf reply :values) '("T")) 0 1))
                 (t (print-job reply)))
      (print-others reply))))

(defun print-query (options &rest request)
  "Print the text that is the reply."
  (let* ((text (getf (apply #'request options request) :text))
         (limit (limit options)))
    (cond ((and limit (> (length text) limit))
           (print-text (subseq text 0 limit))
           (out "[~d more characters; see --limit]~%" (- (length text) limit)))
          (t (print-text text)))
    0))

(define-command "describe" (options symbol)
  (print-query options :describe :symbol symbol
                                 :package (getf options :package)))

(define-command "apropos" (options string)
  (print-query options :apropos :string string
                                :package (getf options :package)
                                :external (getf options :external)))

(define-command "source" (options name)
  (print-query options :source :name name :package (getf options :package)))

(macrolet ((define (&rest types)
             `(progn
                ,@(loop for (name type) in types
                        collect `(define-command ,name (options name)
                                   (print-query options :xref
                                                :type ,type :name name
                                                :package (getf options
                                                               :package)))))))
  (define ("who-calls" :calls)
          ("calls-who" :calls-who)
          ("who-references" :references)
          ("who-binds" :binds)
          ("who-sets" :sets)
          ("who-macroexpands" :macroexpands)
          ("who-specializes" :specializes)))

(define-command "handoff" (options name)
  (let ((reply (request options :handoff
                        :name name :stop (getf options :stop)
                        :message (getf options :message))))
    (out "~a is open in the user's Emacs now, at stop ~d~%~
          [to wait for the user: swank-cli wait ~a]~%"
         (getf reply :name) (getf reply :stop) (getf reply :name))
    (print-others (remove-other reply (getf reply :name)))
    0))

(define-command "guide" (options)
  (out "~a" (file-contents (native-name (merge-pathnames "guide.md"
                                                         *directory*))))
  0)

(define-command "help" (options)
  (out "~a" *usage*)
  0)

(defun run (arguments)
  "Return the exit status."
  (multiple-value-bind (positional options) (parse-arguments arguments)
    (let ((name (first positional))
          (args (rest positional)))
      (cond ((or (null name) (getf options :help))
             (out "~a" *usage*)
             (if (getf options :help) 0 1))
            (t
             (destructuring-bind (&optional found min max function)
                 (assoc name *commands* :test #'string=)
               (unless found
                 (fail "Unknown command: ~a. See swank-cli help." name))
               (when (< (length args) min)
                 (fail "~a needs more arguments. See swank-cli help." name))
               (when (> (length args) max)
                 (fail "~a has too many arguments. A form should be a single ~
                        one; use quotes or standard input."
                       name))
               (apply function options args)))))))

(defun main ()
  (exit (handler-case (prog1 (run (arguments))
                        (flush-output))
          (client-error (c)
            (format *error-output* "swank-cli: ~a~%" c)
            1)
          (error (c)
            (format *error-output* "swank-cli: ~a~%   [Condition of type ~a]~%"
                    c (type-of c))
            1))))
