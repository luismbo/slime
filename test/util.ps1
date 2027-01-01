# util.ps1 --- Support for tests of cli/swank-cli.cmd.  To be dot-sourced.
# $Server and $Client must be the names of the Lisps.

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
