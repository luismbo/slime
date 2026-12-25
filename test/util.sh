# util.sh --- Support for tests of cli/swank-cli.  To be sourced.
# The variable "here" must be the directory of this file.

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

# Extract things from $output.
stopped_job () { printf '%s\n' "$output" | sed -n 's/^\(j[0-9]*\) stopped.*/\1/p'; }
