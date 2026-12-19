@echo off
setlocal
rem Alloy's MiniSat prover and MiniSat built with optimization for this CPU, each if it is installed
rem next to clafersg in lib\windows-<arch>\; otherwise Alloy uses its own solvers. The prover gives the
rem first solve and the unsat cores; MiniSat check, next, fork and config.
set "CLAFERSG_LIB="
if /i "%PROCESSOR_ARCHITECTURE%"=="AMD64" set "CLAFERSG_LIB=%~dp0lib\windows-x86_64"
if /i "%PROCESSOR_ARCHITECTURE%"=="ARM64" set "CLAFERSG_LIB=%~dp0lib\windows-arm64"
set "CLAFERSG_SOLVERS="
if defined CLAFERSG_LIB if exist "%CLAFERSG_LIB%\minisatprover.dll" set CLAFERSG_SOLVERS="-Dalloy.native.lib.minisatprover=%CLAFERSG_LIB%\minisatprover.dll"
if defined CLAFERSG_LIB if exist "%CLAFERSG_LIB%\minisat.dll" set CLAFERSG_SOLVERS=%CLAFERSG_SOLVERS% "-Dalloy.native.lib.minisat=%CLAFERSG_LIB%\minisat.dll"
java --enable-native-access=ALL-UNNAMED %CLAFERSG_SOLVERS% -jar "%~dp0clafersg.jar" %*
exit /b %errorlevel%
