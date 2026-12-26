# swank-cli-windows-tests.ps1 --- End-to-end tests for cli/swank-cli.cmd.
#
# Usage: swank-cli-windows-tests.ps1 SERVER-LISP [CLIENT-LISP]
# Exits with status 0 if all tests pass, else 1.
#
# This uses the real home directory, but only touches its own session.

param([Parameter(Mandatory)][string]$Server, [string]$Client = $Server)

[Console]::OutputEncoding = $OutputEncoding = [Text.UTF8Encoding]::new($false)
$env:SWANK_CLI_LISP = (Get-Command $Client -CommandType Application)[0].Source
$env:SWANK_CLI_SESSION = $null
$repository = Split-Path $PSScriptRoot
$cli = Join-Path $repository 'cli\swank-cli.cmd'
$tmp = Join-Path ([IO.Path]::GetTempPath()) "swank-cli tests $PID"
$app = Join-Path $tmp 'App é'
New-Item -ItemType Directory "$app\sub dir" | Out-Null
$script:failures = 0
$script:tests = 0
$script:output = ''

function Report($what, $status, $pattern, $actual, $output) {
    $script:tests++
    $script:output = ($output | ForEach-Object { "$_" }) -join "`n"
    if ($actual -ne $status -or $script:output -notmatch "(?m)$pattern") {
        $script:failures++
        "FAILED: $what"
        "  expected status $status and `"$pattern`"; status ${actual}:"
        $script:output -replace '(?m)^', '  | '
    }
}

# Check the exit status and that a regular expression matches the output.
function Check($status, $pattern, [string[]]$arguments, $stdin) {
    $output = if ($null -ne $stdin) { $stdin | & $cli @arguments 2>&1 }
              else { & $cli @arguments 2>&1 }
    Report "swank-cli $arguments" $status $pattern $LASTEXITCODE $output
}

# The same with a command line for cmd.
function CheckCmd($status, $pattern, $line) {
    [IO.File]::WriteAllText("$tmp\test.cmd", "@echo off`r`n$line`r`n")
    $output = cmd /d /c "`"$tmp\test.cmd`"" 2>&1
    Report "cmd: $line" $status $pattern $LASTEXITCODE $output
}

function StoppedJob { if ($script:output -match '(?m)^(j\d+) stopped') { $Matches[1] } }

Push-Location $app
$process = $null
try {
    Check 0 '^Usage:' @('help')
    Check 0 '^# Using swank-cli' @('guide')
    Check 1 'Unknown command' @('bogus')
    Check 1 'There is no session' @('eval', '1')
    Check 1 "doesn't work on Windows yet" @('start')

    $lisp = $repository -replace '\\', '/'
    [IO.File]::WriteAllText("$tmp\server.lisp", @"
(load "$lisp/swank-loader.lisp")
(funcall (read-from-string "swank-loader:init") :setup nil)
(funcall (read-from-string "swank:swank-require") :swank-cli)
(funcall (read-from-string "swank-cli:serve") :name "win-app" :can-quit t)
(defun buggy (x)
  (declare (optimize (debug 3) (speed 0)))
  (let ((y (* x 2)))
    (1+ (restart-case (error "bad ~a" y)
          (use-value (v) v)))))
(compile 'buggy)
(defvar *ready* t)
(loop (sleep 1))
"@)
    $process = Start-Process (Get-Command $Server -CommandType Application)[0].Source `
        -ArgumentList '--load', "`"$tmp\server.lisp`"" -WorkingDirectory $app `
        -NoNewWindow -PassThru -RedirectStandardOutput "$tmp\server.log" `
        -RedirectStandardError "$tmp\server.err"
    $ready = $false
    foreach ($i in 1..120) {
        if ((& $cli eval '(boundp (quote cl-user::*ready*))' 2>&1) -eq '=> T') {
            $ready = $true
            break
        }
        if ($process.HasExited) { break }
        Start-Sleep -Milliseconds 500
    }
    if (!$ready) {
        "FAILED: the server doesn't start, or can't be reached"
        & $cli list 2>&1 | ForEach-Object { "  list: $_" }
        & $cli eval 1 2>&1 | ForEach-Object { "  eval: $_" }
        Get-Content "$tmp\server.log", "$tmp\server.err" -Tail 60
        $script:failures++
        return
    }

    # Sessions
    Check 0 '  win-app  pid' @('list')
    Check 0 'App é' @('list')
    Push-Location 'sub dir'
    Check 0 '^=> 3$' @('eval', '(+ 1 2)')
    Pop-Location
    Push-Location $tmp
    Check 1 'There is no session for' @('eval', '1')
    Check 0 '^=> 3$' @('eval', '-s', 'win-app', '(+ 1 2)')
    Pop-Location
    Push-Location $app.ToUpper()
    Check 0 '^=> 3$' @('eval', '(+ 1 2)')
    Pop-Location

    # Input and output
    Check 0 "^it's 100% naïve €😀$" @('eval') "(format t `"it's 100% naïve €😀~%`")"
    Check 0 '^=> 42$' @('eval') "(defun answer ()`r`n  42)`r`n(answer)"
    Check 0 '^=> \(13\)$' @('eval') "(list (length `"a`r`nb€`" ) )`n(list (+ 6 7))"
    [IO.File]::WriteAllText("$app\utf 16.lisp", '(length "é€")', [Text.Encoding]::Unicode)
    Check 0 '^=> 2$' @('eval', '-f', 'utf 16.lisp')
    Check 0 '^=> 2$' @('eval', '--file', "$app\utf 16.lisp")
    CheckCmd 0 '^=> 7$' "echo (+ 3 4) | `"$cli`" eval"
    CheckCmd 0 '^=> 7$' "`"$cli`" eval `"(+ 3 4)`""
    CheckCmd 0 '^=> 5$' "`"$cli`" eval `"(length '(1 2 3 4 5))`""
    CheckCmd 2 '^j\d+ stopped' "`"$cli`" eval `"(buggy 1)`""
    Check 0 'aborted' @('abort', (StoppedJob))
    # The older PowerShell, with default settings
    $output = powershell -NoProfile -Command "'(+ 3 4)' | & '$cli' eval; exit `$LASTEXITCODE" 2>&1
    Report 'Windows PowerShell' 0 '^=> 7$' $LASTEXITCODE $output
    Check 3 'running' @('eval', '-t', '0.3', '(progn (sleep 2) 77)')
    Check 0 '^=> 77$' @('wait', ([regex]::Match($script:output, 'j\d+').Value))

    # Debugging
    Check 2 'bad 10' @('eval', '(list (buggy 5) 1)')
    $job = StoppedJob
    $frame = [regex]::Match($script:output, '(?m)^\s*(\d+): \(?BUGGY').Groups[1].Value
    Check 0 'bad 10' @('backtrace', $job)
    Check 0 '10' @('frame', $job, $frame)
    Check 0 '^=> 11$' @('eval', '--frame', "${job}:$frame", '(1+ y)')
    Check 0 '^=> \(100 1\)$' @('restart', $job, 'use-value', '99')
    Check 2 'stopped' @('eval', '(list (buggy 5) 1)')
    Check 0 '^=> \(8 1\)$' @('return', (StoppedJob), $frame, '8')
    Check 3 'running' @('eval', '-t', '0.3', '(loop (sleep 0.1))')
    $job = [regex]::Match($script:output, 'j\d+').Value
    Check 2 'stopped' @('interrupt', $job)
    Check 0 'aborted' @('abort', $job)

    # Compiling and looking things up
    [IO.File]::WriteAllText("$app\code.lisp", (@'
(defpackage :code (:use :cl) (:export #:callee))
(in-package :code)
;; ééé: characters aren't octets
(defun callee (x)
  (+ x 1))

(defun caller (y)
  (let ((unused 1))
    (callee 2)))
'@ -replace "`r?`n", "`r`n"))
    Check 0 'code\.lisp:[78]: style-warning: .*UNUSED' @('compile', 'code.lisp')
    Check 0 '^compiled' @('compile', "$app\code.lisp", '--debug')
    Check 0 'code\.lisp:4$' @('source', 'code:callee')
    Check 0 '^  \(\+ x 1\)\)$' @('source', 'code:callee')
    Check 0 'CALLER.*code\.lisp' @('who-calls', 'callee', '-p', 'code')
    Check 1 'There is no file' @('compile', 'nope.lisp')
    [IO.File]::WriteAllText("$app\broken.lisp", "(defun broken (x)`r`n  (list x)`r`n")
    Check 1 'failed, not loaded' @('compile', 'broken.lisp')
    Check 1 'broken\.lisp:[123]: .*error' @('compile', 'broken.lisp')

    Check 0 'win-app stopped' @('stop')
    if (!$process.WaitForExit(15000)) { $script:failures++; 'FAILED: the server is still running' }
    Check 1 'There is no session' @('eval', '1')
} finally {
    if ($process -and !$process.HasExited) { $process.Kill() }
    Pop-Location
    Remove-Item -Recurse -Force $tmp -ErrorAction SilentlyContinue
    "$script:tests checks, $script:failures failures"
}
exit [int]($script:failures -gt 0)
