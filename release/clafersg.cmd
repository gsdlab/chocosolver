@echo off
java --enable-native-access=ALL-UNNAMED -jar "%~dp0clafersg.jar" %*
exit /b %errorlevel%
