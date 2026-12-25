@echo off
rem swank-cli --- Evaluate and debug code in a running Lisp.
rem See the file swank-cli, without extension, for how the Lisp is chosen.
rem
rem cmd interprets some characters in arguments, for instance percent signs,
rem so it's best to pass code by standard input or with --file.
setlocal DisableDelayedExpansion

set "LISP=%SWANK_CLI_LISP%"
if not defined LISP if exist "%USERPROFILE%\.slime\cli\lisp" set /p LISP=<"%USERPROFILE%\.slime\cli\lisp"
if not defined LISP for %%L in (miser.exe sbcl.exe) do if not defined LISP if not "%%~$PATH:L"=="" set "LISP=%%~$PATH:L"
if not defined LISP (
    echo swank-cli: can't find miser or sbcl; set SWANK_CLI_LISP 1>&2
    exit /b 1
)

for %%L in ("%LISP%") do set "NAME=%%~nL"
if /i not "%NAME:miser=%"=="%NAME%" goto miser
if /i not "%NAME:sbcl=%"=="%NAME%" goto sbcl
echo swank-cli: don't know how to run "%LISP%"; use miser or sbcl 1>&2
exit /b 1

:miser
"%LISP%" "%~dp0client.lisp" --swank-cli-arguments %*
exit /b %ERRORLEVEL%

:sbcl
"%LISP%" --script "%~dp0client.lisp" --swank-cli-arguments %*
exit /b %ERRORLEVEL%
