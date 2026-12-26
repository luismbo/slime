#!/bin/sh
# swank-cli-start-tests.sh --- Tests for "swank-cli start".
#
# Usage: swank-cli-start-tests.sh SERVER-LISP [CLIENT-LISP]
# Exits with status 0 if all tests pass, else 1.

here=$(cd "$(dirname "$0")" && pwd -P)
. "$here/util.sh"

# Don't leave anything behind, even after failures.
stop_all () {
    for id in $(swank_cli list | sed -n 's/^  \([0-9a-f]\{8\}\) .*/\1/p'); do
        swank_cli stop -s "$id" >/dev/null 2>&1
    done
}
trap 'stop_all; cleanup' EXIT

case $server_lisp in
    *miser*) kind=miser core=app.mir ;;
    *) kind=sbcl core=app.core ;;
esac

cat > app.lisp <<'EOF'
(defpackage :shop (:use :cl))
(in-package :shop)
(defun average (items)
  (declare (optimize (debug 3)))
  (/ (reduce #'+ items) (length items)))
(compile 'average)
(defvar *directory* nil)
EOF

# save_core FILE OPTIONS FORM...
# Load app.lisp, evaluate FORMs, and save a core.
save_core () {
    file=$1 options=$2
    shift 2
    {
        echo '(load "app.lisp")'
        for form; do printf '%s\n' "$form"; done
        case $kind in
            sbcl) echo "(sb-ext:save-lisp-and-die \"$PWD/$file\" $options)" ;;
            miser) echo "(miser-exe:save-the-world \"$PWD/$file\" :exit t $options)" ;;
        esac
    } > "save-$file.lisp"
    case $kind in
        sbcl) sbcl --noinform --non-interactive --no-userinit \
                   --load "save-$file.lisp" ;;
        miser) "$server_lisp" -l "save-$file.lisp" ;;
    esac </dev/null >"save-$file.log" 2>&1
    if [ ! -s "$file" ]; then
        echo "FAILED: can't save $file"
        cat "save-$file.log"
        failures=$((failures + 1))
    fi
}

## Without a core

check 1 'Can.t find no-such-sbcl' start --lisp no-such-sbcl
check 1 "Don't know how to run" start --lisp cat
check 1 'There is no file' start --lisp "$server_lisp" --load no-such-file
check 1 'There is no file' start --lisp "$server_lisp" --core no-such-core
check 0 '=> "SHOP"' start --lisp "$server_lisp" --load app.lisp \
      --eval '(package-name :shop)'
check 0 '^started session app' eval '(format t "started session app")'
check 0 "=> \"$tmp/app/\"" eval '(namestring (truename *default-pathname-defaults*))'
check 1 'already a session for' start --lisp "$server_lisp"
check 1 'already a session for' start --lisp "$server_lisp" --root .
check 0 'started session app-2 ' start --lisp "$server_lisp" --new --root ../app/.
check 1 'several sessions' eval 1
check 0 'app-2 stopped' stop -s app-2
check 0 'app stopped' stop
check 0 'There are no sessions' list

# A broken application can be debugged. Also try difficult names.
odd="$tmp/app/o'dd [dir] é"
mkdir "$odd"
echo '(defvar *x* (car 1))' > "$odd/bro ken*.lisp"
check 2 '^j1 stopped' start --lisp "$server_lisp" --root "$odd" \
      --load "$odd/bro ken*.lisp" --name odd
check 0 'aborted' abort j1 -s odd
(cd "$odd" && swank_cli eval 5) | grep -q '=> 5' ||
    { echo "FAILED: session in odd directory"; failures=$((failures + 1)); }
check 0 'odd stopped' stop -s odd

# The process must survive its process group.
if command -v setsid >/dev/null 2>&1; then
    (setsid sh -c '"$0" start --lisp "$1" --name group >/dev/null; kill -TERM 0' \
            "$here/../cli/swank-cli" "$server_lisp" &
     wait $!) >/dev/null 2>&1
    check 0 '=> 1' eval -s group 1
    check 0 'stopped' stop -s group
fi

# Two at once, neither of which finds compiled files. Also load a system.
rm -rf "$HOME/.slime"
mkdir one two
cat > tiny.asd <<'EOF'
(asdf:defsystem "tiny" :components ((:file "tiny")))
EOF
echo '(defvar cl-user::*tiny* :loaded)' > tiny.lisp
for name in one two; do
    swank_cli start --lisp "$server_lisp" --root "$name" \
              --eval '(require :asdf)' \
              --eval "(funcall (read-from-string \"asdf:load-asd\") \"$tmp/app/tiny.asd\")" \
              --system tiny --eval '*tiny*' > "$name.out" 2>&1 &
done
wait
for name in one two; do
    grep -q '=> :LOADED' "$name.out" ||
        { echo "FAILED: simultaneous start"; cat "$name.out"
          failures=$((failures + 1)); }
    check 0 'stopped' stop -s "$name"
done

## Where ASDF searches

system () { # DIRECTORY NAME DEPENDENCIES VALUE
    mkdir -p "$1"
    echo "(asdf:defsystem \"$2\" :depends-on ($3) :components ((:file \"$2\")))" > "$1/$2.asd"
    echo "(defparameter cl-user::*$2* $4)" > "$1/$2.lisp"
}
system "tree/deep/a [b] é/main" main '"dep"' '(list :main cl-user::*dep*)'
system tree/x/dep dep '' :dep-in-tree
system flat dep '' :dep-in-flat
system flat/below hidden '' :hidden
system env fromenv '' :fromenv
check 0 '=> (:MAIN :DEP-IN-TREE)' start --lisp "$server_lisp" \
      --system main --eval '*main*' --asdf-tree tree
check 0 'stopped' stop
check 0 '=> (:MAIN :DEP-IN-FLAT)' start --lisp "$server_lisp" \
      --asdf-dir=flat --asdf-tree=tree --eval '(asdf:load-system "main")' --eval '*main*'
check 0 '=> NIL' eval '(asdf:find-system "hidden" nil)'
check 0 '' eval "(swank-cli:add-source-registry '(:tree \"$tmp/app/flat\"))"
check 0 '=> :HIDDEN' eval '(asdf:load-system "hidden") *hidden*'
check 0 '#<.*main' eval '(asdf:find-system "main" nil)'
check 2 'no directory /nope' eval "(swank-cli:add-source-registry '(:tree \"/nope\"))"
check 0 'stopped' stop
export CL_SOURCE_REGISTRY="$tmp/app/env"
mkdir -p "$HOME/src"
cp -r tree "$HOME/src/tree"
check 0 '=> (:FROMENV (:MAIN :DEP-IN-TREE))' start --lisp "$server_lisp" \
      --asdf-tree=~/src --system fromenv --system main --eval '(list *fromenv* *main*)'
check 0 'stopped' stop
unset CL_SOURCE_REGISTRY
check 0 'started session' start --lisp "$server_lisp" --asdf-tree tree
check 0 '=> :DEP-IN-TREE' eval '(asdf:load-system "dep") *dep*'
check 0 'stopped' stop
check 1 'There is no directory' start --lisp "$server_lisp" --asdf-tree nope

## With a core

save_core "$core" ''
mkdir "$tmp/app/work"
check 0 'started session app ' start --lisp "$server_lisp" --core "$core"
check 0 '=> 2' eval -p shop '(average (list 1 2 3))'
check 2 'DIVISION-BY-ZERO' eval -p shop '(average nil)'
check 0 'app.lisp:[345]' frame "$(stopped_job)" \
      "$(printf '%s\n' "$output" | sed -n 's/^ *\([0-9]*\): (.*AVERAGE.*/\1/p' | head -n 1)"
check 0 'stopped' stop

# A core that was built elsewhere, by another user, with Swank.
save_core "swank-$core" '' \
          "(load \"$here/../swank-loader.lisp\")" \
          '(swank-loader:init :setup nil)' \
          '(swank:swank-require :swank-cli)' \
          '(setq *default-pathname-defaults* #p"/")'
real_home=$HOME
HOME=$tmp/home2
mkdir "$HOME"
check 0 '=> 6' start --lisp "$server_lisp" --core "swank-$core" \
      --root "$tmp/app/work" --eval '(* 2 3)'
check 0 "  work  .*$tmp/app/work/" list
check 0 'work stopped' stop -s work
[ -d "$HOME/.slime/cli/sessions" ] ||
    { echo "FAILED: wrong home directory"; failures=$((failures + 1)); }
HOME=$real_home

# A core that served before it was saved.
save_core "served-$core" '' \
          "(load \"$here/../swank-loader.lisp\")" \
          '(swank-loader:init :setup nil)' \
          '(swank:swank-require :swank-cli)' \
          '(funcall (read-from-string "swank-cli:serve") :name "stale")' \
          '(funcall (read-from-string "swank-cli:stop-serving"))' \
          '(sleep 0.5)'
check 0 'started session app ' start --lisp "$server_lisp" --core "served-$core"
check 0 '=> 1' eval 1
check 0 'app stopped' stop

# A core with its own toplevel function.
save_core "toplevel-$core" ":toplevel (lambda () (loop (sleep 1)))"
check 1 'killed. Was .* saved with its own :toplevel' \
      start --lisp "$server_lisp" --core "toplevel-$core" --start-timeout 3
save_core "good-toplevel-$core" \
          ":toplevel (lambda () (funcall (read-from-string \"swank-cli:serve\") :name \"mine\" :can-quit t) (loop (sleep 1)))" \
          "(load \"$here/../swank-loader.lisp\")" \
          '(swank-loader:init :setup nil)' \
          '(swank:swank-require :swank-cli)'
check 0 'started session mine ' start --lisp "$server_lisp" --core "good-toplevel-$core"
check 0 '=> "SHOP"' eval '(package-name :shop)'
check 0 'mine stopped' stop

if [ $kind = sbcl ]; then
    save_core app ':executable t :save-runtime-options t'
    check 0 '=> "SHOP"' start --core app --eval '(package-name :shop)'
    check 0 'stopped' stop
fi

# A core with an old Swank. OLD_SLIME can name a directory with one.
if [ -n "$OLD_SLIME" ]; then
    save_core "old-$core" '' "(load \"$OLD_SLIME/swank-loader.lisp\")" \
              '(swank-loader:init :load-contribs t)'
    check 0 'started session app ' start --lisp "$server_lisp" --core "old-$core"
    check 2 'DIVISION-BY-ZERO' eval -p shop '(average nil)'
    # Emacs needs these.
    check 0 '=>' eval "(swank:swank-require '(:swank-repl :swank-arglists
                         :swank-trace-dialog :swank-fancy-inspector))"
    check 0 'stopped' stop
fi

check 0 'There are no sessions' list

echo "$tests checks, $failures failures"
[ $failures = 0 ]
