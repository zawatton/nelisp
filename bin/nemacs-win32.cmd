@echo off
setlocal DisableDelayedExpansion

rem Resolve the launcher directory before SHIFT changes the script argument.
set "NEMACS_SCRIPT_DIR=%~dp0"
set "NEMACS_STARTUP_FILE=%NEMACS_SCRIPT_DIR%nemacs-win32-start.el"
set "NEMACS_STARTUP_FILE=%NEMACS_STARTUP_FILE:\=/%"

rem Native Windows launcher for the Win32 GUI image.  The PE, dump and GUI
rem module are deployed beside this script; the environment variables allow
rem callers to select equivalent paths without going through Bash or WSL.
if not defined NEMACS_NELISP set "NEMACS_NELISP=%NEMACS_SCRIPT_DIR%nelisp.exe"
if not defined NEMACS_RUNTIME_IMAGE set "NEMACS_RUNTIME_IMAGE=%NEMACS_SCRIPT_DIR%nemacs-win32.dump"
if not defined NELISP_HOME set "NELISP_HOME=%NEMACS_SCRIPT_DIR%.."
for %%I in ("%NEMACS_NELISP%") do set "NEMACS_NELISP=%%~fI"
for %%I in ("%NEMACS_RUNTIME_IMAGE%") do set "NEMACS_RUNTIME_IMAGE=%%~fI"
for %%I in ("%NELISP_HOME%") do set "NELISP_HOME=%%~fI"

if not exist "%NEMACS_NELISP%" (
  echo nemacs-win32: executable not found: "%NEMACS_NELISP%" 1>&2
  exit /b 2
)
if not exist "%NEMACS_RUNTIME_IMAGE%" (
  echo nemacs-win32: runtime image not found: "%NEMACS_RUNTIME_IMAGE%" 1>&2
  exit /b 2
)
if not exist "%NEMACS_STARTUP_FILE%" (
  echo nemacs-win32: startup file not found: "%NEMACS_STARTUP_FILE%" 1>&2
  exit /b 2
)

set "NEMACS_WIN32_NO_INIT="
if /i "%~1"=="-Q" goto no_init
goto check_file

:no_init
set "NEMACS_WIN32_NO_INIT=1"
if not defined NEMACS_USER_EMACS_DIRECTORY if not defined LOCALAPPDATA (
  echo nemacs-win32: LOCALAPPDATA is required for the default -Q directory 1>&2
  exit /b 2
)
if not defined NEMACS_USER_EMACS_DIRECTORY set "NEMACS_USER_EMACS_DIRECTORY=%LOCALAPPDATA%\NeLisp"
if not exist "%NEMACS_USER_EMACS_DIRECTORY%\." mkdir "%NEMACS_USER_EMACS_DIRECTORY%" >nul 2>&1
if not exist "%NEMACS_USER_EMACS_DIRECTORY%\." (
  echo nemacs-win32: cannot create -Q directory: "%NEMACS_USER_EMACS_DIRECTORY%" 1>&2
  exit /b 2
)
shift

:check_file
if not "%~2"=="" (
  echo Usage: nemacs-win32.cmd [-Q] [FILE] 1>&2
  exit /b 2
)
set "NEMACS_WIN32_FILE="
if not "%~1"=="" set "NEMACS_WIN32_FILE=%~f1"

echo nemacs-win32: loading startup file "%NEMACS_STARTUP_FILE%"

pushd "%NEMACS_SCRIPT_DIR%" >nul || (
  echo nemacs-win32: cannot enter launcher directory: "%NEMACS_SCRIPT_DIR%" 1>&2
  exit /b 2
)
"%NEMACS_NELISP%" --cold-load-from "%NEMACS_RUNTIME_IMAGE%" --load "%NEMACS_STARTUP_FILE%"
set "NEMACS_EXIT_CODE=%ERRORLEVEL%"
popd
exit /b %NEMACS_EXIT_CODE%
