@echo off
rem ============================================================================
rem  build.bat - compile the DBGp listener demo (dbgpserver_demo) with FPC.
rem
rem  Requirements:
rem    * fpc.exe on PATH
rem    * minilib built: socket/lib units present under
rem      ..\..\..\lib\units\x86_64-win64  (adjust the folder for other targets)
rem
rem  Unit paths are attached (-FU<dir>, no space) and relative to this demo's
rem  folder; the source file is listed last. Run from anywhere - the script cds
rem  to its own directory first. The exe and any intermediates go to .\bin, so
rem  the shared minilib unit folder is only ever read, never written.
rem ============================================================================
cd /d "%~dp0"
if not exist bin mkdir bin
fpc -MobjFPC -FEbin -FUbin -FU..\..\..\lib\units\x86_64-win64 dbgpserver_demo.lpr
if errorlevel 1 (
  echo.
  echo Build FAILED. Is fpc on PATH, and is minilib built
  echo ^(lib\units\x86_64-win64 present^)?
  exit /b 1
)
echo.
echo Build OK: bin\dbgpserver_demo.exe
exit /b 0
