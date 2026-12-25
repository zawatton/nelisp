@echo off
setlocal DisableDelayedExpansion

echo Starting NeLisp.
if not defined TEMP goto no_temp
set "NEMACS_STARTUP_LOG=%TEMP%\NeLisp-startup-%RANDOM%-%RANDOM%.log"
echo Startup output: "%NEMACS_STARTUP_LOG%"
>"%NEMACS_STARTUP_LOG%" echo Starting NeLisp from "%~dp0"
if errorlevel 1 goto log_unavailable

if not exist "%~dp0bin\nemacs-win32.cmd" (
  set "FAIL_MESSAGE=The inner launcher is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)
if not exist "%~dp0bin\nelisp.exe" (
  set "FAIL_MESSAGE=The NeLisp executable is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)
if not exist "%~dp0bin\nemacs-win32.dump" (
  set "FAIL_MESSAGE=The runtime image is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)
if not exist "%~dp0bin\nemacs-win32-start.el" (
  set "FAIL_MESSAGE=The inner startup file is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)
if not exist "%~dp0bin\nelisp-win32-gui.dll" (
  set "FAIL_MESSAGE=The Win32 GUI library is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)
for %%D in (lisp packages scripts src vendor) do (
  if not exist "%~dp0%%D\." (
    set "FAIL_MESSAGE=A required extracted directory is missing: %%D"
    set "FAIL_CODE=2"
    goto report_failure
  )
)
if not exist "%~dp0vendor\emacs-etc\." (
  set "FAIL_MESSAGE=The bundled Emacs data directory is missing. The ZIP may not be fully extracted."
  set "FAIL_CODE=2"
  goto report_failure
)

pushd "%~dp0" >nul
if errorlevel 1 (
  set "FAIL_MESSAGE=Cannot enter the extracted NeLisp folder."
  set "FAIL_CODE=2"
  goto report_failure
)
call "bin\nemacs-win32.cmd" -Q >>"%NEMACS_STARTUP_LOG%" 2>&1
set "NEMACS_EXIT_CODE=%ERRORLEVEL%"
popd
if not "%NEMACS_EXIT_CODE%"=="0" goto child_failed

findstr /L /C:"WIN32-GUI-READY|backend=win32|shared-loop=t" "%NEMACS_STARTUP_LOG%" >nul
if errorlevel 1 goto missing_ready

echo NeLisp closed normally. Startup output: "%NEMACS_STARTUP_LOG%"
>>"%NEMACS_STARTUP_LOG%" echo NeLisp closed normally with status 0.
exit /b 0

:child_failed
set "FAIL_MESSAGE=NeLisp exited with status %NEMACS_EXIT_CODE%. See the startup log."
set "FAIL_CODE=%NEMACS_EXIT_CODE%"
goto report_failure

:missing_ready
set "FAIL_MESSAGE=NeLisp exited before the Win32 GUI became ready. See the startup log."
set "FAIL_CODE=1"
goto report_failure

:report_failure
echo ERROR: %FAIL_MESSAGE%
if defined NEMACS_STARTUP_LOG echo Startup output: "%NEMACS_STARTUP_LOG%"
if defined NEMACS_STARTUP_LOG >>"%NEMACS_STARTUP_LOG%" echo ERROR: %FAIL_MESSAGE%
pause
exit /b %FAIL_CODE%

:no_temp
echo ERROR: The TEMP environment variable is not set; cannot create the startup log.
pause
exit /b 2

:log_unavailable
echo ERROR: Cannot write "%NEMACS_STARTUP_LOG%". Check the TEMP folder permissions.
pause
exit /b 2
