#!/bin/sh
# swank-cli-client-tests.sh --- End-to-end tests for cli/swank-cli.
#
# Usage: swank-cli-client-tests.sh SERVER-LISP [CLIENT-LISP]
# Exits with status 0 if all tests pass, else 1.

here=$(cd "$(dirname "$0")" && pwd -P)
. "$here/util.sh"

## Without a server

check 1 '^Usage:'                             </dev/null
check 0 '^Usage:' help
check 0 '^Usage:' --help
check 0 'There are no sessions' list
check 1 'There is no session for' eval 1
check 1 'Unknown command' bogus
check 1 'Unknown option' eval --bogus 1
check 1 'needs more arguments' wait
check 1 'too many arguments' eval '(+' 1 '2)'
check 1 'should be a number' eval -t soon 1
check 1 'nothing to evaluate' eval </dev/null

check 0 '^# Using swank-cli' guide

## Start a server

cat > "$tmp/server.lisp" <<EOF
(load "$here/../swank-loader.lisp")
(funcall (read-from-string "swank-loader:init") :setup nil)
(funcall (read-from-string "swank:swank-require") :swank-cli)
(funcall (read-from-string "swank-cli:serve") :name "app" :can-quit t)
(defun buggy (x)
  (declare (optimize (debug 3) (speed 0)))
  (let ((y (* x 2)))
    (1+ (restart-case (error "bad ~a" y)
          (use-value (v) v)))))
(compile 'buggy)
(defvar *ready* t)
(loop (sleep 1))
EOF
"$server_lisp" --load "$tmp/server.lisp" </dev/null >"$tmp/server.log" 2>&1 &
server=$!
i=0
until [ "$(swank_cli eval '(boundp (quote cl-user::*ready*))' 2>/dev/null)" = '=> T' ]; do
    i=$((i + 1))
    if [ $i -gt 300 ] || ! kill -0 "$server" 2>/dev/null; then
        echo "FAILED: the server doesn't start"
        cat "$tmp/server.log"
        exit 1
    fi
    sleep 0.2
done

## Sessions

check 0 '  app  pid' list
check 1 "isn't connected to this Lisp" repl
check 1 "isn't connected to this Lisp" repl propose '(+ 1 2)'
check 1 'Unknown action: repl bogus' repl bogus
ln -s "$here/../cli/swank-cli" "$tmp/link"
[ "$("$tmp/link" eval 5)" = "=> 5" ] ||
    { echo "FAILED: calling a symbolic link"; failures=1; }
cd "$tmp/app/sub dir" && check 0 '=> 3' eval '(+ 1 2)'
cd "$tmp/other"
check 1 'There is no session for .*other' eval 1
check 1 '  app  pid' eval 1
check 0 '=> 1' eval -s app 1
check 0 '=> 1' eval 1 --session=app
SWANK_CLI_SESSION=app check 0 '=> 1' eval 1
check 1 'no session named nope' eval -s nope 1
cd "$tmp/app"

## Input

check 0 "^=> \"it's 100% \\\\\\\\ ok\"" eval <<'EOF'
"it's 100% \\ ok"
EOF
check 0 '=> 7' eval - <<'EOF'
(defvar *a* 3) ; comment
(+ *a* 4)
EOF
printf '\357\273\277(length "h\303\251")\r\n' > bom.lisp
check 0 '=> 2' eval -f bom.lisp
printf '\377\376"\000\351\000\r\000\n\000"\000' > utf16.lisp
check 0 '^é' eval '(progn (write-line (read-from-string "\"é\"")) 1)'
check 0 '^é' eval '(write-line "é")'
LC_ALL=C check 0 '^é' eval <<'EOF'
(write-line "é")
EOF
check 0 '=> "é$' eval -f utf16.lisp
printf '"\351"' > latin1.lisp
check 1 'valid UTF-8' eval -f latin1.lisp
check 1 'There is no file' eval -f no-such-file
check 1 'not both' eval -f bom.lisp 1
check 0 '=> -1' eval -1
check 0 '=> -A' eval -- "'-a"

## Evaluation

check 0 '; No values' eval '(values)'
check 0 '^=> 2$' eval '(values 1 2)'
check 0 '=> FOO' eval -p swank-cli "'swank-cli::foo"
check 1 'no package' eval -p nope 1
check 1 'line 2, column 3' eval '1
  (list'
check 0 '10 of 20 characters of output omitted' \
      eval -l 10 '(dotimes (i 20) (write-char #\x))'
check 0 '5 more characters: swank-cli output j[0-9]* --start 15' \
      output "$(swank_cli jobs | sed -n '1s/ .*//p')" --start 5 --end 15
check 0 '^x\{20\}$' output "$(swank_cli jobs | sed -n '1s/ .*//p')" -l 0
check 0 'values truncated' eval -l 10 '(make-string 20)'

check 3 'still running' eval -t 0.1 '(progn (sleep 1) :slept)'
job=$(printf '%s\n' "$output" | sed -n 's/^\(j[0-9]*\) still running.*/\1/p')
check 0 '=> :SLEPT' wait "$job"
check 3 'still running' eval -t 0 '(loop (sleep 0.01))'
job=$(printf '%s\n' "$output" | sed -n 's/^\(j[0-9]*\) still running.*/\1/p')
check 2 'stopped: Interrupted' interrupt "$job"
check 0 'aborted' abort "$job"
check 1 'already finished' abort "$job"

## Compiling and looking things up

cat > code.lisp <<'EOF'
(defpackage :code (:use :cl) (:export #:callee))
(in-package :code)
;; ééé: characters aren't octets
(defun callee (x)
  "Add one to X, naïvely."
  (+ x 1))

(defun caller (y)
  (let ((unused 1))
    (callee 2)))
EOF
cp code.lisp crlf.lisp
sed -i 's/$/\r/; s/:code/:crlf/' crlf.lisp
check 0 'code.lisp:\(8\|9\): style-warning: .*UNUSED.* never used' compile code.lisp
check 0 'compiled, not loaded; 2 style-warnings' compile code.lisp --no-load
check 0 'crlf.lisp:\(8\|9\): style-warning: .*UNUSED' compile crlf.lisp
[ -z "$(ls | grep 'code\.[^l]')" ] ||
    { echo "FAILED: compiled files in source directory"; failures=$((failures + 1)); }
check 0 'code.lisp:4$' source code:callee
check 0 '^  (+ x 1))$' source code:callee
check 0 'crlf.lisp:8$' source -p crlf caller
check 1 'no definitions' source no-such-function
check 0 'CALLER.*code.lisp:\(8\|10\)$' who-calls callee -p code
check 0 'None known' who-calls caller -p code
check 1 'no symbol' who-calls calle -p code
check 0 'naïvely' describe code:callee
check 1 'Unknown symbol' describe code:nope
check 0 '^CODE:CALLEE$' apropos calle -p code
check 0 'function: Add one' apropos calle -p code --external
check 0 'Nothing found' apropos no-such-thing-at-all
cat > vars.lisp <<'EOF'
(in-package :cl-user)
(defun keeps-variables (list)
  (let ((total (reduce #'+ list)))
    (/ total (- total total))))
EOF
check 0 '^compiled' compile vars.lisp --debug
check 2 'stopped' eval '(list (keeps-variables (list 1 2 3)))'
vars_job=$(stopped_job)
vars_frame=$(swank_cli backtrace "$vars_job" |
                 sed -n 's/^ *\([0-9]*\): (KEEPS-VARIABLES.*/\1/p' | head -n 1)
check 0 '=> 6' eval --frame "$vars_job:$vars_frame" total
check 0 'aborted' abort "$vars_job"
cat > notes.lisp <<'EOF'
(defun cl-user::noted (x) (declare (optimize (speed 3))) (+ x 1))
EOF
check 0 '^compiled' compile notes.lisp --notes
printf '(in-package :cl-user)\n(defun broken (x)\n  (list x)\n' > broken.lisp
check 1 'broken.lisp:[23]: .*error' compile broken.lisp
check 1 'failed, not loaded' compile broken.lisp
check 1 'There is no file' compile no-such-file.lisp
echo '(eval-when (:compile-toplevel) (error "at compile time"))' > ct.lisp
swank_cli compile ct.lisp >/dev/null 2>&1; [ $? != 0 ] ||
    { echo "FAILED: compile-time error"; failures=$((failures + 1)); }
swank_cli jobs | sed -n 's/^\(j[0-9]*\)  stopped.*/\1/p' |
    while read -r job; do swank_cli abort "$job" >/dev/null; done
echo '(defvar cl-user::*x* (error "at load time"))' > lt.lisp
check 2 'at load time' compile lt.lisp
check 0 'aborted' abort "$(stopped_job)"

## Debugging

buggy_frame () { printf '%s\n' "$output" | sed -n 's/^ *\([0-9]*\): (.*BUGGY.*/\1/p' | head -n 1; }
stop_number () { printf '%s\n' "$output" | sed -n 's/^stop \([0-9]*\).*/\1/p'; }

check 2 'stopped: bad 10' eval '(buggy 5)'
job=$(stopped_job)
check 0 '\[USE-VALUE\]' backtrace "$job"
stop=$(stop_number)
frame=$(buggy_frame)
check 0 '  Y = 10' frame "$job" "$frame"
check 0 'server.lisp:[0-9]' frame "$job" "$frame"
check 0 '=> 15' eval --frame "$job:$frame" <<'EOF'
(+ x y)
EOF
check 1 'oops' eval --frame "$job:$frame" '(error "oops")'
check 1 'no frame' frame "$job" 999
check 0 "note: thread .* $job " eval 1
check 1 'moved on' restart "$job" 0 1 --stop 0
check 1 'needs a value' restart "$job" 0
check 0 '=> 100' restart "$job" use-value 99 --stop "$stop"
check 1 "isn't stopped" backtrace "$job"

check 1 'M-x slime-connect-session RET app RET' handoff "$(swank_cli eval '(buggy 1)' | sed -n 's/^\(j[0-9]*\) stopped.*/\1/p')" -m 'help'
check 2 'stopped' eval '(list (buggy 5))'
check 0 '=> ("a%b")' return "$(stopped_job)" "$(buggy_frame)" <<'EOF'
"a%b"
EOF

swank_cli eval '(funcall (quote swank/backend:spawn) (lambda () (buggy 1)) :name "app-thread")' >/dev/null
sleep 0.5
check 0 'note: thread "app-thread" is stopped: d[0-9]* ' jobs
thread=$(printf '%s\n' "$output" | sed -n 's/^note.*: \(d[0-9]*\) .*/\1/p')
check 0 'bad 2' backtrace "$thread"
check 0 'resumed' restart "$thread" 0 1

## The end

check 0 'stopped' stop
i=0
while kill -0 "$server" 2>/dev/null && [ $i -lt 50 ]; do
    sleep 0.2
    i=$((i + 1))
done
[ $i = 50 ] || server=
check 0 'There are no sessions' list

echo "$tests checks, $failures failures"
[ $failures = 0 ]
