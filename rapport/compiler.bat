@echo off
cd /d "%~dp0"
set "XE="
for %%P in ("%LOCALAPPDATA%\Programs\MiKTeX\miktex\bin\x64\xelatex.exe" "%ProgramFiles%\MiKTeX\miktex\bin\x64\xelatex.exe" "%APPDATA%\TinyTeX\bin\windows\xelatex.exe" "%APPDATA%\TinyTeX\bin\win32\xelatex.exe") do if exist %%P set "XE=%%~P"
if not defined XE for /d %%D in (C:\texlive\*) do if exist "%%D\bin\windows\xelatex.exe" set "XE=%%D\bin\windows\xelatex.exe"
if not defined XE for /d %%D in (C:\texlive\*) do if exist "%%D\bin\win64\xelatex.exe" set "XE=%%D\bin\win64\xelatex.exe"
if not defined XE (echo XELATEX INTROUVABLE > compiler_log.txt & echo Termine : code 1 >> compiler_log.txt & goto :eof)
echo XELATEX : %XE% > compiler_log.txt
echo Compilation du rapport...
"%XE%" -interaction=nonstopmode rapport.tex >> compiler_log.txt 2>&1
"%XE%" -interaction=nonstopmode rapport.tex >> compiler_log.txt 2>&1
echo Termine : code %ERRORLEVEL% >> compiler_log.txt
timeout /t 3 >nul
