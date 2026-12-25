#!/bin/sh
# swank-cli-client-tests.sh --- End-to-end tests for cli/swank-cli.
#
# Usage: swank-cli-client-tests.sh SERVER-LISP [CLIENT-LISP]
# Exits with status 0 if all tests pass, else 1.

here=$(cd "$(dirname "$0")" && pwd -P)
server_lisp=$1
SWANK_CLI_LISP=${2:-$1}
export SWANK_CLI_LISP
unset SWANK_CLI_SESSION

# Stay away from real sessions. Everything happens below this directory.
tmp=$(mktemp -d "${TMPDIR:-/tmp}/swank-cli-tests.XXXXXX") || exit 1
tmp=$(cd "$tmp" && pwd -P)
HOME=$tmp/home
export HOME
mkdir -p "$HOME" "$tmp/app/sub dir" "$tmp/other"
cd "$tmp/app" || exit 1

server=
cleanup () {
    [ -n "$server" ] && kill "$server" 2>/dev/null
    rm -rf "$tmp"
}
trap cleanup EXIT
trap 'exit 1' INT TERM

swank_cli () { "$here/../cli/swank-cli" "$@"; }

failures=0
tests=0
# check STATUS PATTERN ARGUMENT...
# Run swank-cli and check its exit status and that PATTERN, a basic regular
# expression, matches some line of the output.
check () {
    status=$1 pattern=$2
    shift 2
    output=$(swank_cli "$@" 2>&1)
    actual=$?
    tests=$((tests + 1))
    if [ $actual != "$status" ] ||
           ! printf '%s\n' "$output" | grep -q -e "$pattern"; then
        failures=$((failures + 1))
        printf 'FAILED: swank-cli %s\n' "$*"
        printf '  expected status %s and "%s"; status %s:\n' \
               "$status" "$pattern" "$actual"
        printf '%s\n' "$output" | sed 's/^/  | /'
    fi
}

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

## Debugging

stopped_job () { printf '%s\n' "$output" | sed -n 's/^\(j[0-9]*\) stopped.*/\1/p'; }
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
