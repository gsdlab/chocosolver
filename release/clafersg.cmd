@echo off
setlocal
rem The MiniSat prover built with optimization for this CPU, if it is installed next to clafersg in
rem lib\windows-<arch>\; otherwise Alloy uses its own solvers.
set "CLAFERSG_PROVER="
if /i "%PROCESSOR_ARCHITECTURE%"=="AMD64" set "CLAFERSG_PROVER=%~dp0lib\windows-x86_64\minisatprover.dll"
if /i "%PROCESSOR_ARCHITECTURE%"=="ARM64" set "CLAFERSG_PROVER=%~dp0lib\windows-arm64\minisatprover.dll"
if not defined CLAFERSG_PROVER goto alloy
if not exist "%CLAFERSG_PROVER%" goto alloy
java --enable-native-access=ALL-UNNAMED "-Dalloy.native.lib.minisatprover=%CLAFERSG_PROVER%" -jar "%~dp0clafersg.jar" %*
exit /b %errorlevel%
:alloy
java --enable-native-access=ALL-UNNAMED -jar "%~dp0clafersg.jar" %*
exit /b %errorlevel%
