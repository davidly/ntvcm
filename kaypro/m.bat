@echo off
setlocal
pushd "%~dp0"
if not defined VCToolsInstallDir call ..\msvcenv.bat
if errorlevel 1 goto failed
if not defined SDL2_DIR set "SDL2_DIR=%LOCALAPPDATA%\ntvcm\SDL2-2.32.10"
if not defined VTERM_DIR set "VTERM_DIR=%LOCALAPPDATA%\ntvcm\libvterm-0.3.3"
powershell.exe -NoProfile -ExecutionPolicy Bypass -File deps.ps1
if errorlevel 1 goto failed
set "out=%CD%"
set "mode=/DNDEBUG"
if /i "%~1"=="--smoke" (
    set "mode=/DKAYPRO_SMOKE"
    set "out=%~2"
)
set "sdllib=%SDL2_DIR%\lib\%VSCMD_ARG_TGT_ARCH%"
if not exist "%sdllib%\SDL2.lib" goto failed
cl /nologo /std:c11 /O2 /D_CRT_SECURE_NO_WARNINGS /I"%VTERM_DIR%\include" /c "%VTERM_DIR%\src\*.c"
if errorlevel 1 goto failed
cl /nologo /utf-8 /std:c++17 /O2 /EHsc /D_CRT_SECURE_NO_WARNINGS /DNTVCM_KAYPRO %mode% /I.. /I"%SDL2_DIR%\include" /I"%VTERM_DIR%\include" ^
    kaypro.cxx ..\ntvcm.cxx ..\x80.cxx encoding.obj keyboard.obj mouse.obj parser.obj pen.obj screen.obj state.obj unicode.obj vterm.obj ^
    /Fe:"%out%\kaypro.exe" /link /LIBPATH:"%sdllib%" SDL2.lib user32.lib ntdll.lib
if errorlevel 1 goto failed
copy /y "%sdllib%\SDL2.dll" "%out%\" >nul
if errorlevel 1 goto failed
popd
exit /b 0
:failed
popd
exit /b 1
