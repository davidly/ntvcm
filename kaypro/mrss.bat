@echo off
setlocal
set "CL=%CL% /DNTVCM_RSS_SUPPORT /openmp"
call "%~dp0m.bat" %*
exit /b %errorlevel%
