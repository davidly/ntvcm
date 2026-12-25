@echo off
setlocal
pushd "%~dp0.."
if not exist ntvcm.exe call .\m.bat
if not exist ntvcm.exe goto failed
if not defined VCToolsInstallDir call .\msvcenv.bat
if errorlevel 1 goto failed
cd kaypro
powershell.exe -NoProfile -ExecutionPolicy Bypass -File font.ps1
if errorlevel 1 goto failed
rc /nologo kaypro.rc
if errorlevel 1 goto failed
cl /nologo /utf-8 /std:c++17 /O2 /W4 /EHsc /DUNICODE /D_UNICODE kaypro.cxx kaypro.res user32.lib gdi32.lib
if errorlevel 1 goto failed
popd
exit /b 0
:failed
popd
exit /b 1
