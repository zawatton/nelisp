@echo off
setlocal DisableDelayedExpansion

rem Native Windows launcher for the Win32 GUI image.  The PE, dump and GUI
rem module are deployed beside this script; the environment variables allow
rem callers to select equivalent paths without going through Bash or WSL.
if not defined NEMACS_NELISP set "NEMACS_NELISP=%~dp0nelisp.exe"
if not defined NEMACS_RUNTIME_IMAGE set "NEMACS_RUNTIME_IMAGE=%~dp0nemacs-win32.dump"
if not defined NELISP_HOME set "NELISP_HOME=%~dp0.."

if not exist "%NEMACS_NELISP%" (
  echo nemacs-win32: executable not found: "%NEMACS_NELISP%" 1>&2
  exit /b 2
)
if not exist "%NEMACS_RUNTIME_IMAGE%" (
  echo nemacs-win32: runtime image not found: "%NEMACS_RUNTIME_IMAGE%" 1>&2
  exit /b 2
)
if not exist "%~dp0nemacs-win32-start.el" (
  echo nemacs-win32: startup file not found: "%~dp0nemacs-win32-start.el" 1>&2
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
if not exist "%NEMACS_USER_EMACS_DIRECTORY%\NUL" mkdir "%NEMACS_USER_EMACS_DIRECTORY%" >nul 2>&1
if not exist "%NEMACS_USER_EMACS_DIRECTORY%\NUL" (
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

"%NEMACS_NELISP%" --cold-load-from "%NEMACS_RUNTIME_IMAGE%" --load "%~dp0nemacs-win32-start.el"
exit /b %ERRORLEVEL%
