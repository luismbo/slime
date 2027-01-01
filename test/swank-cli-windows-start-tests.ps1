# swank-cli-windows-start-tests.ps1 --- Tests for "swank-cli start" on Windows.
#
# Usage: swank-cli-windows-start-tests.ps1 SERVER-LISP [CLIENT-LISP]
# Exits with status 0 if all tests pass, else 1.
#
# This uses the real home directory, but only touches its own sessions.

param([Parameter(Mandatory)][string]$Server, [string]$Client = $Server)

. (Join-Path $PSScriptRoot 'util.ps1')

Add-Type -Namespace Native -Name Console -MemberDefinition @'
[DllImport("kernel32.dll")]
public static extern uint GetConsoleProcessList(uint[] processes, uint count);
'@

$script:started = @()

# Like Check, for commands that should start a Lisp.
function CheckStart($status, $pattern, [string[]]$arguments) {
    Check $status $pattern (@('start', '--lisp', $Server) + $arguments)
    $script:started += @([regex]::Matches($script:output, ', pid (\d+)') |
        ForEach-Object { [int]$_.Groups[1].Value })
}

# Make sure that the Lisps that were started are gone.
function CheckGone {
    $script:tests++
    foreach ($id in $script:started) {
        $process = Get-Process -Id $id -ErrorAction SilentlyContinue
        if ($process -and !$process.WaitForExit(15000)) {
            $script:failures++
            "FAILED: process $id is still running"
            $process.Kill()
        }
    }
    $script:started = @()
}

function WriteFile($name, $text) {
    New-Item -ItemType Directory -Force (Split-Path "$app\$name") | Out-Null
    [IO.File]::WriteAllText("$app\$name", $text)
}

# Load app.lisp, evaluate $forms, and save a core with $options.
# SBCL can't save to a directory with a name like "App é", so move it there.
function SaveCore($file, $options, $forms = '') {
    $path = "$tmp\$file" -replace '\\', '/'
    $save = if ($Server -match 'miser') { "(miser-exe:save-the-world `"$path`" :exit t $options)" }
            else { "(sb-ext:save-lisp-and-die `"$path`" $options)" }
    WriteFile 'save.lisp' "(load `"app.lisp`")`n$forms`n$save`n"
    $log = if ($Server -match 'miser') { $null | & $Server -l save.lisp 2>&1 }
           else { $null | & $Server --noinform --non-interactive --no-userinit --load save.lisp 2>&1 }
    if (Test-Path "$tmp\$file") {
        Move-Item "$tmp\$file" "$app\$file"
    } else {
        $script:failures++
        "FAILED: can't save $file"
        $log | Select-Object -Last 30
    }
}

Push-Location $app
try {
    WriteFile 'app.lisp' @'
(defpackage :shop (:use :cl))
(in-package :shop)
(defun average (items)
  (declare (optimize (debug 3)))
  (/ (reduce #'+ items) (length items)))
(compile 'average)
'@

    # Mistakes
    Check 1 "Can't find no-such-sbcl" @('start', '--lisp', 'no-such-sbcl')
    Check 1 "Don't know how to run" @('start', '--lisp', 'cmd')
    CheckStart 1 'There is no file' @('--load', 'no-such-file')
    CheckStart 1 'There is no file' @('--core', 'no-such-core')
    CheckStart 1 'There is no directory' @('--asdf-tree', 'nope')
    CheckStart 1 'exited before' @('--lisp-arg', '--version')

    # Without a core. Since Check reads the output from a pipe, this also
    # makes sure that the new Lisp doesn't keep that open.
    CheckStart 0 'SHOP' @('--load', 'app.lisp', '--eval', '(find-package :shop)')
    $script:tests++
    $list = [uint32[]]::new(1000)
    $count = [Native.Console]::GetConsoleProcessList($list, 1000)
    if (!$script:started -or $list[0..$count] -contains $script:started[0]) {
        $script:failures++
        "FAILED: the Lisp uses our console"
    }
    Check 0 '/App é/"$' @('eval', '(substitute #\/ #\\ (namestring (truename *default-pathname-defaults*)))')
    Push-Location 'sub dir'
    Check 0 '^=> 3$' @('eval', '(+ 1 2)')
    Pop-Location
    CheckStart 1 'already a session for' @()
    CheckStart 1 'already a session for' @('--root', '..\APP é\.')
    CheckStart 0 'started session App é-2 ' @('--new')
    Check 1 'several sessions' @('eval', '1')
    Check 0 'App é-2 stopped' @('stop', '-s', 'App é-2')
    Check 0 'App é stopped' @('stop')
    CheckGone
    Check 1 'There is no session' @('eval', '1')

    # A broken application can be debugged.
    WriteFile "odd [dir] é\bro ken.lisp" '(defvar *x* (car 1))'
    CheckStart 2 '^j1 stopped' @('--root', "odd [dir] é", '--load', "odd [dir] é\bro ken.lisp", '--name', 'odd')
    Check 0 'aborted' @('abort', 'j1', '-s', 'odd')
    Push-Location -LiteralPath "odd [dir] é"
    Check 0 '^=> 5$' @('eval', '5')
    Pop-Location
    Check 0 'odd stopped' @('stop', '-s', 'odd')

    # Where ASDF searches
    WriteFile 'tree\deep\a [b] é\main.asd' '(asdf:defsystem "main" :depends-on ("dep") :components ((:file "main")))'
    WriteFile 'tree\deep\a [b] é\main.lisp' '(defparameter cl-user::*main* (list :main cl-user::*dep*))'
    WriteFile 'tree\x\dep.asd' '(asdf:defsystem "dep" :components ((:file "dep")))'
    WriteFile 'tree\x\dep.lisp' '(defparameter cl-user::*dep* :in-tree)'
    WriteFile 'flat\dep.asd' '(asdf:defsystem "dep" :components ((:file "dep")))'
    WriteFile 'flat\dep.lisp' '(defparameter cl-user::*dep* :in-flat)'
    CheckStart 0 '^=> \(:MAIN :IN-TREE\)$' @('--asdf-tree', 'tree', '--system', 'main', '--eval', '*main*')
    Check 0 'stopped' @('stop')
    CheckStart 0 '^=> \(:MAIN :IN-FLAT\)$' @('--asdf-dir', "$app\flat", '--asdf-tree', "$app\tree", '--system', 'main', '--eval', '*main*')
    Check 0 'stopped' @('stop')

    # With a core
    $type = if ($Server -match 'miser') { 'mir' } else { 'core' }
    SaveCore "my app.$type" ''
    CheckStart 0 'started session App é ' @('--core', "my app.$type")
    Check 0 '^=> 2$' @('eval', '-p', 'shop', '(average (list 1 2 3))')
    Check 2 'DIVISION-BY-ZERO' @('eval', '-p', 'shop', '(average nil)')
    Check 0 'stopped' @('stop')
    SaveCore "toplevel.$type" ':toplevel (lambda () (loop (sleep 1)))'
    CheckStart 1 'killed\. Was .* saved with its own :toplevel' @('--core', "toplevel.$type", '--start-timeout', '4')
    $lisp = $repository -replace '\\', '/'
    SaveCore "good.$type" ':toplevel (lambda () (funcall (read-from-string "swank-cli:serve") :name "mine" :can-quit t) (loop (sleep 1)))' @"
(load "$lisp/swank-loader.lisp")
(funcall (read-from-string "swank-loader:init") :setup nil)
(funcall (read-from-string "swank:swank-require") :swank-cli)
"@
    CheckStart 0 'started session mine ' @('--core', "good.$type")
    Check 0 'SHOP' @('eval', '(find-package :shop)')
    Check 0 'mine stopped' @('stop')
    if ($type -eq 'core') {
        SaveCore 'shop.exe' ':executable t :save-runtime-options t'
        CheckStart 0 'SHOP' @('--core', 'shop.exe', '--eval', '(find-package :shop)')
        Check 0 'stopped' @('stop')
    }
    CheckGone
} finally {
    foreach ($id in $script:started) { Stop-Process -Id $id -ErrorAction SilentlyContinue }
    Pop-Location
    Remove-Item -Recurse -Force $tmp -ErrorAction SilentlyContinue
    "$script:tests checks, $script:failures failures"
}
exit [int]($script:failures -gt 0)
